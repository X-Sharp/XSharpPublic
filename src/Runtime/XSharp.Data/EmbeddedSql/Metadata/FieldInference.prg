//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// An operand can have a different width in an expression and in a DBF.
// Keep this value local to inference. Only its output field is stored in a binding.
INTERNAL STRUCTURE SqlExpressionDefinition
    INTERNAL INITONLY Expression AS SqlExpressionContext
    INTERNAL INITONLY Field AS SqlFieldDefinition
    INTERNAL INITONLY IntegerResult AS LOGIC

    INTERNAL CONSTRUCTOR(expression AS SqlExpressionContext, field AS SqlFieldDefinition, integerResult := FALSE AS LOGIC)
        SELF:Expression := expression
        SELF:IntegerResult := integerResult
        SELF:Field := field
        RETURN

    INTERNAL PROPERTY NaturalWidth AS INT
        GET
            SWITCH SELF:Field:FieldType
            CASE DbFieldType.Integer
                RETURN IIF(SELF:Expression IS SqlAggregateExpressionContext, 10, 11)
            CASE DbFieldType.Double
            CASE DbFieldType.Currency
                RETURN 20
            END SWITCH
            RETURN SELF:Field:Width
        END GET
    END PROPERTY

    INTERNAL STATIC METHOD OutputField(field AS SqlFieldDefinition) AS SqlFieldDefinition
        IF field?:FieldType == DbFieldType.Character .OR. field?:FieldType == DbFieldType.VarChar
            VAR width := Math.Max(1, Math.Min(254, field:Width))
            IF width != field:Width
                RETURN SqlFieldDefinition{field:Name, field:Descriptor, width, 0, field:Alias, (LONG)field:Flags}
            ENDIF
        ENDIF
        RETURN field
END STRUCTURE

INTERNAL STATIC CLASS SqlFieldInference
    INTERNAL STATIC METHOD IsCurrencyAggregate(functionType AS XTokenType, argument AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore) AS LOGIC
        IF !SqlAggregateState.IsTotal(functionType)
            RETURN FALSE
        ENDIF
        VAR definition := InferScalarProjectionFieldDefinition(argument, aliases, derivedTables, subqueryResults)
        RETURN definition != NULL .AND. definition:FieldType == DbFieldType.Currency

    INTERNAL STATIC METHOD InferScalarProjectionFieldDefinition(expression AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, ;
        derivedTables := NULL AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        schemaCache := NULL AS Dictionary<STRING, SqlFieldDefinition[]>, asOperand := FALSE AS LOGIC) AS SqlFieldDefinition
        VAR inference := SqlFunctionInference{aliases, derivedTables, subqueryResults, schemaCache}
        RETURN SqlExpressionDefinition.OutputField(inference:Argument(expression, asOperand))

    // Start a context only at a query boundary. Nested operands share the
    // projection's sample record and callback observations.
    INTERNAL STATIC METHOD InferExpressionField(expression AS SqlExpressionContext, inference AS SqlFunctionInference, ;
        asOperand AS LOGIC, integerResult OUT LOGIC) AS SqlFieldDefinition
        integerResult := FALSE
        // A constant subtree has one operand boundary. Its children retain
        // their literal scales, even when the enclosing calculation needs more.
        IF !inference:InsideConstant .AND. RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
           (expression IS SqlBinaryExpressionContext .OR. expression IS SqlPrefixExpressionContext) .AND. ;
           SqlExpressionAnalysis.IsConstantArithmetic(expression)
            inference:InsideConstant := TRUE
            IF asOperand
                VAR field := InferExpressionField(expression, inference, FALSE, OUT integerResult)
                RETURN SqlVfpDialectMetadata.ConstantOperand(expression, field, integerResult)
            ENDIF
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            IF inference:SubqueryResults != NULL .AND. inference:SubqueryResults:TryGet(scalarExpression, OUT VAR scalarResult)
                RETURN scalarResult:ResultFieldDefinition
            ENDIF
            RETURN SqlFieldDefinition.FromLegacy(scalarExpression:ResultFieldDefinition)
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            IF inference:DerivedTables != NULL .AND. !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               inference:DerivedTables:TryGetValue(nameExpression:Table, OUT VAR derivedQuery)
                // During parent SELECT execution the materialized derived
                // source is open and carries the authoritative expanded schema.
                LOCAL derivedSource := SqlFieldBinding.ResolveSourceTable(nameExpression:Table, inference:Aliases) AS STRING
                VAR derivedRdd := SqlWorkarea.TryGetRdd(derivedSource)
                IF derivedRdd != NULL
                    VAR derivedFieldPosition := derivedRdd:FieldIndex(nameExpression:Name)
                    IF derivedFieldPosition > 0
                        RETURN SqlSchemaReader.GetTableStructField(derivedSource, derivedFieldPosition, inference:SchemaCache)
                    ENDIF
                ENDIF
                RETURN InferDerivedTableFieldDefinition(derivedQuery, nameExpression:Name, inference:SubqueryResults, inference:SchemaCache)
            ENDIF
            IF nameExpression:IsMemoryVariable(inference:Aliases)
                IF XSharp.MemVar.TryGet(nameExpression:Name, OUT VAR memVal)
                    RETURN InferFieldDefinitionFromRuntimeValue(memVal)
                ENDIF
                RETURN NULL
            ENDIF
            VAR sourceRdd := SqlFieldBinding.ResolveFieldSource(nameExpression, inference:Aliases, OUT VAR sourceTable)
            IF sourceRdd != NULL
                VAR fieldPosition := sourceRdd:FieldIndex(nameExpression:Name)
                IF fieldPosition > 0
                    RETURN SqlSchemaReader.GetTableStructField(sourceTable, fieldPosition, inference:SchemaCache)
                ENDIF
            ELSEIF String.IsNullOrEmpty(nameExpression:Table) .AND. ;
                   nameExpression:TryResolveVariableOrConstant(OUT VAR value, OUT VAR _)
                RETURN InferFieldDefinitionFromRuntimeValue(value)
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            VAR token := literalExpression:Token
            SWITCH token:Type
            CASE XTokenType.DOLLAR
                RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.NUMERIC_CONST
                VAR numberText := token:Text:Trim()
                IF numberText:IndexOf("e", StringComparison.OrdinalIgnoreCase) >= 0
                    RETURN SqlFieldDefinition{NULL, "B", 8, 8, NULL, (LONG)DBFFieldFlags.Nullable}
                ENDIF
                VAR decimalPoint := numberText:IndexOf(".")
                // DBF Numeric width includes the decimal point character.
                LOCAL numericWidth := numberText:Length AS INT
                LOCAL numericDecimals := 0 AS INT
                IF decimalPoint >= 0
                    numericDecimals := numberText:Length - decimalPoint - 1
                ENDIF
                RETURN SqlFieldDefinition{NULL, "N", Math.Min(20, Math.Max(1, numericWidth)), numericDecimals, NULL, ;
                    (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.STRING_CONST
                VAR stringText := literalExpression:DecodeString() ?? token:Text
                VAR width := IIF(RuntimeState.Dialect == XSharpDialect.FoxPro, stringText:Length, Math.Min(254, Math.Max(1, stringText:Length)))
                RETURN SqlFieldDefinition{NULL, "C", width, 0, NULL, ;
                    (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.TRUE_CONST
            CASE XTokenType.FALSE_CONST
                RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.DATE_CONST
                RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.DATETIME_CONST
                RETURN SqlFieldDefinition{NULL, "T", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.NULL
                RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            OTHERWISE
                RETURN NULL
            END SWITCH
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            VAR kind := aggregateExpression:FunctionToken:Type
            IF SqlAggregateState.IsCount(kind)
                RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            VAR arg := inference:Argument(aggregateExpression:Argument, asOperand)
            IF asOperand
                VAR nested := SqlDialectMetadata.Current:AggregateOperand(arg)
                IF nested != NULL
                    RETURN nested
                ENDIF
            ENDIF
            IF kind == XTokenType.MIN .OR. kind == XTokenType.MAX .OR. ;
               (arg != NULL .AND. !SqlKeySemantics.IsNumeric(arg:TypeCode))
                RETURN arg
            ENDIF
            IF arg != NULL
                SWITCH arg:FieldType
                CASE DbFieldType.Currency
                    RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
                CASE DbFieldType.Integer
                    // A direct Integer or CAST keeps its storage type. Negation and
                    // function results are numeric expressions, including for AVG.
                    VAR operand := SqlExpressionContext.Unwrap(aggregateExpression:Argument)
                    IF operand IS SqlFunctionCallExpressionContext .OR. ;
                       (operand IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.MINUS)
                        RETURN SqlFunctionInference.NumericAggregate(kind, "N", 16, 0)
                    ENDIF
                    RETURN SqlFieldDefinition{NULL, "I", 4, 0, NULL, (LONG)DBFFieldFlags.Nullable}
                CASE DbFieldType.Double
                CASE DbFieldType.Number
                CASE DbFieldType.Float
                    RETURN SqlFunctionInference.NumericAggregate(kind, arg:TypeCode, arg:Width, arg:Decimals)
                END SWITCH
            ENDIF
            RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlCompareExpressionContext .OR. expression IS SqlLogicExpressionContext .OR. ;
               expression IS SqlIsNullExpressionContext .OR. expression IS SqlLikeExpressionContext .OR. ;
               expression IS SqlBetweenExpressionContext
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlCastExpressionContext VAR castExpression
            RETURN InferCastFieldDefinition(castExpression)
        ELSEIF expression IS SqlInListExpressionContext .OR. ;
               (expression IS SqlSubqueryExpressionContext VAR membershipSchemaExpression .AND. ;
                (membershipSchemaExpression:IsIn() .OR. membershipSchemaExpression:IsQuantified()))
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF SqlExpressionAnalysis.CanonicalOperator(prefixExpression:Op:Type) == XTokenType.NOT
                RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            VAR operandDef := inference:Operand(prefixExpression:Expr)
            integerResult := operandDef:IntegerResult
            VAR innerDef := operandDef:Field
            IF innerDef != NULL .AND. prefixExpression:Op:Type == XTokenType.MINUS
                VAR negated := SqlDialectMetadata.Current:NegatedField(operandDef)
                IF negated != NULL
                    RETURN negated
                ENDIF
                VAR innerType := SqlFieldDefinition.FieldTypeCode(innerDef)
                IF innerType == "N"
                    LOCAL w := Math.Min(20, (INT)innerDef:Width + 1) AS INT
                    RETURN SqlFieldDefinition{NULL, "N", w, innerDef:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
                ENDIF
            ENDIF
            RETURN innerDef
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            RETURN inference:Infer(functionCall, OUT VAR _, OUT integerResult)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN SqlArithmeticInference.Infer(binaryExpression, inference, OUT integerResult)
        ELSEIF expression IS SqlCompositeExpressionContext
            // Chained comparison syntax is retained as a composite node.
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        RETURN NULL

    INTERNAL STATIC METHOD InferFieldDefinitionFromRuntimeValue(val AS USUAL, ;
        flags := (LONG)DBFFieldFlags.Nullable AS LONG) AS SqlFieldDefinition
        IF IsNil(val) .OR. val:IsNull
            RETURN NULL
        ENDIF
        SWITCH UsualType(val)
        CASE __UsualType.Byte
        CASE __UsualType.ShortInt
        CASE __UsualType.Word
        CASE __UsualType.Long
            RETURN SqlFieldDefinition{NULL, "I", 4, 0, NULL, flags}
        CASE __UsualType.DWord
            RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, flags}
        CASE __UsualType.Int64
        CASE __UsualType.UInt64
            RETURN SqlFieldDefinition{NULL, "N", 20, 0, NULL, flags}
        CASE __UsualType.Float
        CASE __UsualType.Real4
        CASE __UsualType.Real8
            RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, flags}
        CASE __UsualType.Decimal
            VAR bits := System.Decimal.GetBits((System.Decimal)val)
            LOCAL scale := (bits[4] >> 16) & 0xFF AS INT
            LOCAL decimals := Math.Min(10, Math.Max(4, scale)) AS INT
            RETURN SqlFieldDefinition{NULL, "N", 20, decimals, NULL, flags}
        CASE __UsualType.Currency
            RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, flags}
        CASE __UsualType.Logic
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, flags}
        CASE __UsualType.Date
            RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, flags}
        CASE __UsualType.DateTime
            RETURN SqlFieldDefinition{NULL, "T", 8, 0, NULL, flags}
        CASE __UsualType.String
        CASE __UsualType.Memo
            LOCAL textLen := val:ToString():Length AS INT
            IF textLen > 254
                IF RuntimeState.Dialect != XSharpDialect.FoxPro .OR. UsualType(val) == __UsualType.Memo
                    RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, flags}
                ENDIF
                textLen := 254
            ENDIF
            RETURN SqlFieldDefinition{NULL, "C", Math.Max(1, textLen), 0, NULL, flags}
        CASE __UsualType.Binary
            VAR binVal := (BINARY)val
            LOCAL binLen := IIF(binVal:Value != NULL, binVal:Value:Length, 0) AS INT
            IF binLen > 254
                RETURN SqlFieldDefinition{NULL, "W", 4, 0, NULL, flags}
            ENDIF
            RETURN SqlFieldDefinition{NULL, "Q", Math.Max(1, binLen), 0, NULL, flags}
        END SWITCH
        RETURN NULL

    INTERNAL STATIC METHOD InferCastFieldDefinition(castExpr AS SqlCastExpressionContext) AS SqlFieldDefinition
        LOCAL width := 0 AS INT
        LOCAL precision := 0 AS INT
        VAR valid := TRUE
        SWITCH castExpr:TargetTypeToken
        CASE XTokenType.TYPE_CHAR
        CASE XTokenType.TYPE_VARCHAR
            width := IIF(castExpr:HasWidth, castExpr:Width, 1)
            valid := width >= 1 .AND. width <= 254 .AND. (!castExpr:HasPrecision .OR. castExpr:Precision == 0)
        CASE XTokenType.TYPE_MEMO
            width := 4
        CASE XTokenType.TYPE_INTEGER
            width := 4
        CASE XTokenType.TYPE_CURRENCY
            width := 8
            precision := 4
        CASE XTokenType.TYPE_DATE
        CASE XTokenType.TYPE_DATETIME
            width := 8
        CASE XTokenType.TYPE_LOGICAL
            width := 1
        CASE XTokenType.TYPE_NUMERIC
        CASE XTokenType.TYPE_FLOAT
            width := IIF(castExpr:HasWidth, castExpr:Width, 10)
            precision := IIF(castExpr:HasPrecision, castExpr:Precision, 0)
            valid := width >= 1 .AND. width <= 20 .AND. precision >= 0 .AND. precision < width
        CASE XTokenType.TYPE_DOUBLE
            IF castExpr:HasPrecision
                THROW SqlErrors.Create(SqlErrorCode.SyntaxError, ;
                    "CAST to Double accepts only the number of decimal places")
            ENDIF
            width := 8
            precision := IIF(castExpr:HasWidth, castExpr:Width, (INT)RuntimeState.Decimals)
            valid := precision >= 0 .AND. precision <= 18
        OTHERWISE
            RETURN NULL
        END SWITCH
        IF !valid
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldWidthOrDecimals, ;
                "Field width or number of decimal places is invalid")
        ENDIF
        LOCAL flags := IIF(!castExpr:Nullable:HasValue .OR. castExpr:Nullable:Value, ;
            (LONG)DBFFieldFlags.Nullable, 0) AS LONG
        RETURN SqlFieldDefinition{NULL, castExpr:TargetType, width, precision, NULL, flags}

    // A divisor below one can require more integer digits than the dividend.
    INTERNAL STATIC METHOD InferDerivedTableFieldDefinition(query AS FoxSelectContext, fieldName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        schemaCache := NULL AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        IF query == NULL .OR. query:SelectList == NULL .OR. query:SelectList:Count == 0
            RETURN NULL
        ENDIF
        FOREACH VAR projection IN query:SelectList
            IF projection IS SqlWildcardExpressionContext
                // The actual derived cursor has the expanded schema. Without
                // that source context, a wildcard cannot be inferred here.
                RETURN NULL
            ENDIF
        NEXT
        LOCAL projectionAliases := List<STRING>{} AS List<STRING>
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            IF query:FieldSelectionList != NULL .AND. i < query:FieldSelectionList:Count .AND. ;
               !String.IsNullOrWhiteSpace(query:FieldSelectionList[i]:Alias)
                projectionAliases:Add(query:FieldSelectionList[i]:Alias)
            ELSE
                projectionAliases:Add(NULL)
            ENDIF
        NEXT
        VAR outputNames := SqlProjectionNames.ResolveSelectProjectionNames(query:SelectList, projectionAliases, 0)
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            VAR outputName := outputNames[i]
            IF outputName:Equals(fieldName, StringComparison.OrdinalIgnoreCase)
                RETURN InferScalarProjectionFieldDefinition(query:SelectList[i], ;
                    query:TableAliases, query:DerivedTables, subqueryResults, schemaCache)
            ENDIF
        NEXT
        RETURN NULL
END CLASS

END NAMESPACE
