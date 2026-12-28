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

INTERNAL PARTIAL STATIC CLASS SqlFieldInference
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
            RETURN NameField(nameExpression, inference)
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            RETURN LiteralField(literalExpression)
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN AggregateField(aggregateExpression, inference, asOperand)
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

END CLASS

END NAMESPACE
