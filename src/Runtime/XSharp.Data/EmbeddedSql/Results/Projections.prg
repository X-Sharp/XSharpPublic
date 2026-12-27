//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlProjectionType
    MEMBER Known
    MEMBER Unknown
    MEMBER Incompatible
END ENUM

// One binding per output expression, shared by cursor and direct execution.
INTERNAL STRUCTURE SqlProjectionBinding
    INTERNAL Column AS SqlFieldDefinition
    INTERNAL TypeState AS SqlProjectionType
    INTERNAL MembershipType AS STRING
    INTERNAL CheckValues AS LOGIC
    INTERNAL RejectNull AS LOGIC
    PRIVATE _conversion AS SqlFieldDefinition
    PRIVATE _checkLength AS LOGIC

    INTERNAL CONSTRUCTOR(expression AS SqlExpressionContext, column AS SqlFieldDefinition, ;
        membership := FALSE AS LOGIC, incompatible := FALSE AS LOGIC)
        SELF:Column := column
        VAR item := SqlExpressionContext.Unwrap(expression)
        IF column == NULL
            IF !(item IS SqlAggregateExpressionContext VAR agg .AND. ;
               (SqlAggregateState.IsCount(agg:FunctionToken:Type) .OR. SqlAggregateState.IsTotal(agg:FunctionToken:Type)))
                SELF:TypeState := IIF(incompatible, SqlProjectionType.Incompatible, SqlProjectionType.Unknown)
            ENDIF
        ENDIF
        SELF:_checkLength := !membership .AND. RuntimeState.Dialect == XSharpDialect.FoxPro .AND. ;
            (item IS SqlFunctionCallExpressionContext .OR. item IS SqlBinaryExpressionContext)
        SELF:_conversion := IIF(membership, SqlSelectProjection.NumericConversion(expression, column), ;
            SqlSelectProjection.ProjectionConversion(expression, column))
        RETURN

    INTERNAL METHOD Project(value AS USUAL) AS USUAL
        IF SELF:RejectNull .AND. SqlExpressionPlan.IsUnknown(value)
            THROW SqlErrors.Create(SqlErrorCode.FieldDoesNotAcceptNull, "Field does not accept null values.")
        ENDIF
        // A buffered row can be discarded by DISTINCT or TOP before the
        // destination opens. Establish its conversion when the value is seen.
        IF SELF:Column == NULL .AND. (SELF:CheckValues .OR. ;
           (SELF:TypeState == SqlProjectionType.Unknown .AND. RuntimeState.Dialect == XSharpDialect.FoxPro))
            IF !SqlExpressionPlan.IsUnknown(value)
                SELF:Column := SqlExpressionDefinition.OutputField(SqlEngine.InferFieldDefinitionFromRuntimeValue(value))
                SELF:_conversion := SELF:Column
            ENDIF
        ELSEIF SELF:CheckValues .AND. !SqlExpressionPlan.IsUnknown(value)
            value := SqlVfpDialectEvaluator.ConditionalValue(value, SELF:Column)
        ENDIF
        IF SELF:_checkLength .AND. value:IsString .AND. ((STRING)value):Length > 255 .AND. ;
           (SELF:Column?:FieldType == DbFieldType.Character .OR. SELF:Column?:FieldType == DbFieldType.VarChar)
            THROW SqlErrors.Create(SqlErrorCode.StringTooLong, "String is too long to fit.")
        ENDIF
        RETURN SqlSelectProjection.ConvertValue(value, SELF:_conversion)
END STRUCTURE

INTERNAL CLASS SqlSelectProjection
    INTERNAL Expression AS SqlExpressionContext
    INTERNAL Alias AS STRING
    INTERNAL OutputName AS STRING
    INTERNAL LongOutputName AS STRING
    INTERNAL Binding AS SqlProjectionBinding
    INTERNAL Evaluator AS SqlExpressionPlan
    INTERNAL HasCorrelatedSubquery AS LOGIC
    INTERNAL PROPERTY NeedsDynamicType AS LOGIC GET SELF:Binding:TypeState != SqlProjectionType.Known
    INTERNAL IsNullable AS LOGIC

    INTERNAL CONSTRUCTOR(expression AS SqlExpressionContext, alias AS STRING, fieldDefinition AS SqlFieldDefinition)
        SELF:Expression := expression
        SELF:Alias := alias
        SELF:Binding:Column := fieldDefinition
        RETURN

    // Apply the column's precision only at the projection boundary. Arithmetic and
    // HAVING must still see the unrounded aggregate or CAST operand.
    INTERNAL STATIC METHOD NumericConversion(expression AS SqlExpressionContext, column AS SqlFieldDefinition) AS SqlFieldDefinition
        IF column == NULL
            RETURN NULL
        ENDIF
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF operand IS SqlAggregateExpressionContext VAR agg
            IF SqlAggregateState.IsCount(agg:FunctionToken:Type)
                RETURN NULL
            ENDIF
            IF agg:FunctionToken:Type == XTokenType.AVG .AND. column:FieldType == DbFieldType.Integer
                RETURN column
            ENDIF
        ELSEIF !(operand IS SqlCastExpressionContext .OR. operand IS SqlBinaryExpressionContext .OR. ;
                 operand IS SqlPrefixExpressionContext .OR. operand IS SqlFunctionCallExpressionContext)
            RETURN NULL
        ENDIF
        IF column:FieldType == DbFieldType.Currency .AND. operand IS SqlFunctionCallExpressionContext .AND. ;
           RuntimeState.Dialect == XSharpDialect.FoxPro
            RETURN column
        ENDIF
        IF column:FieldType == DbFieldType.Number .OR. column:FieldType == DbFieldType.Float
            RETURN column
        ENDIF
        RETURN NULL

    // DISTINCT and ORDER BY aliases see the projected width. Variable text in a
    // scalar subquery uses a Varchar definition so shorter values stay unpadded.
    INTERNAL STATIC METHOD ProjectionConversion(expression AS SqlExpressionContext, column AS SqlFieldDefinition) AS SqlFieldDefinition
        IF SqlExpressionContext.Unwrap(expression) IS SqlNameExpressionContext
            RETURN NULL
        ENDIF
        IF column?:FieldType == DbFieldType.VarChar .OR. column?:FieldType == DbFieldType.Character
            RETURN column
        ENDIF
        RETURN NumericConversion(expression, column)

    INTERNAL STATIC METHOD ConvertValue(value AS USUAL, column AS SqlFieldDefinition) AS USUAL
        IF column == NULL
            RETURN value
        ENDIF
        IF column:FieldType == DbFieldType.VarChar .OR. column:FieldType == DbFieldType.Character
            IF value:IsString .AND. ((STRING)value):Length > column:Width
                RETURN ((STRING)value):Substring(0, column:Width)
            ENDIF
            IF column:FieldType == DbFieldType.Character
                RETURN PadCharacter(value, column:Width)
            ENDIF
        ELSEIF value:IsNumeric
            IF column:FieldType == DbFieldType.Currency
                RETURN IIF(value:IsCurrency, value, SqlCurrency.FromNumber(value))
            ENDIF
            IF column:FieldType == DbFieldType.Integer
                RETURN Math.Truncate((REAL8)value)
            ENDIF
            IF column:Decimals <= 15
                RETURN SqlDialectEvaluator.Current:ProjectNumber((REAL8)value, column:Decimals)
            ENDIF
        ENDIF
        RETURN value

    // Each UNION arm has already projected its values. Widening can change the final storage type.
    INTERNAL STATIC METHOD UnionValue(value AS USUAL, column AS SqlFieldDefinition) AS USUAL
        IF column?:FieldType == DbFieldType.Character
            RETURN PadCharacter(value, column:Width)
        ENDIF
        IF column?:FieldType == DbFieldType.VarChar .AND. value:IsString .AND. RuntimeState.Dialect != XSharpDialect.FoxPro
            RETURN ((STRING)value):TrimEnd(c' ')
        ENDIF
        IF column?:FieldType == DbFieldType.Number .OR. column?:FieldType == DbFieldType.Float .OR. column?:FieldType == DbFieldType.Currency
            RETURN ConvertValue(value, column)
        ENDIF
        RETURN value

    PRIVATE STATIC METHOD PadCharacter(value AS USUAL, width AS INT) AS USUAL
        IF width > 0 .AND. (value:IsString .OR. UsualType(value) == __UsualType.Memo)
            VAR text := value:ToString()
            IF text:Length < width
                RETURN text:PadRight(width)
            ENDIF
        ENDIF
        RETURN value

    INTERNAL METHOD Value() AS USUAL
        RETURN SELF:Binding:Project(SELF:Evaluator:Value())
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD GetCachedTableStruct(tableName AS STRING, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition[]
        IF !schemaCache:TryGetValue(tableName, OUT VAR structure)
            structure := SqlCursorSchema.Read(SqlWorkarea.GetRddRequired(tableName, "schema inspection"))
            schemaCache[tableName] := structure
        ENDIF
        RETURN structure

    PRIVATE STATIC METHOD BindProjection(expression AS SqlExpressionContext, column AS SqlFieldDefinition, ;
        inference AS SqlFunctionInference, subquery := FALSE AS LOGIC, membership := FALSE AS LOGIC) AS SqlProjectionBinding
        VAR incompatible := FALSE
        VAR checkValues := FALSE
        IF column == NULL
            column := inference:ProjectionField(expression, OUT incompatible, OUT checkValues, membership)
        ENDIF
        IF inference:Samples != NULL
            column := inference:Samples:ResultField(expression, column)
        ENDIF
        IF subquery
            column := SubqueryOutputField(expression, column, inference, ;
                IIF(membership, SqlInMemorySubqueryKind.ValueList, SqlInMemorySubqueryKind.Scalar))
        ENDIF
        VAR binding := SqlProjectionBinding{expression, column, membership, incompatible}
        binding:CheckValues := checkValues
        IF membership .AND. column == NULL
            binding:MembershipType := inference:MembershipType(expression)
        ENDIF
        RETURN binding

    PRIVATE STATIC METHOD PrepareSelectProjections(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        fieldList OUT SqlFieldDefinition[], subqueryResults AS SqlSubqueryResultStore, ;
        effectiveAliases AS SqlAliasScope, projectionRefresh AS LOGIC[], ;
        nullExtendedTables AS Dictionary<STRING,LOGIC>, subquery AS SqlSubqueryCursorExecution, ;
        outerScope AS SqlCorrelationScope) AS List<SqlSelectProjection>
        IF selectCtx:SelectList:Count == 0
            THROW Error{"No columns specified in SELECT list"}
        ENDIF

        VAR schemaCache := Dictionary<STRING, SqlFieldDefinition[]>{StringComparer.OrdinalIgnoreCase}
        VAR projections := ExpandSelectWildcards(selectCtx, tableNames, schemaCache, projectionRefresh)

        LOCAL expressions := List<SqlExpressionContext>{projections:Count} AS List<SqlExpressionContext>
        LOCAL aliases := List<STRING>{projections:Count} AS List<STRING>
        LOCAL longAliases := NULL AS List<STRING>
        FOREACH VAR projection IN projections
            expressions:Add(projection:Expression)
            LOCAL longAlias := projection:Alias AS STRING
            IF String.IsNullOrWhiteSpace(longAlias) .AND. projection:Binding:Column != NULL .AND. ;
               !String.IsNullOrWhiteSpace(projection:Binding:Column:Alias) .AND. ;
               !String.Equals(projection:Binding:Column:Alias, projection:Binding:Column:Alias:Trim(), StringComparison.Ordinal)
                // Wildcard expressions already use the field alias. Only explicit aliases trim whitespace.
                longAlias := projection:Binding:Column:Alias
                longAliases ??= List<STRING>{aliases}
            ENDIF
            aliases:Add(projection:Alias)
            longAliases?:Add(longAlias)
        NEXT
        VAR longOutputNames := ResolveSelectProjectionNames(expressions, longAliases ?? aliases, 0)
        VAR outputNames := longOutputNames
        IF longAliases != NULL .OR. longOutputNames:Exists({ name => name:Length > 10 })
            outputNames := ResolveSelectProjectionNames(expressions, aliases)
        ENDIF
        fieldList := SqlFieldDefinition[]{projections:Count}

        VAR membership := subquery?:Kind == SqlInMemorySubqueryKind.ValueList
        VAR sampleBlank := !membership .AND. outerScope != NULL .AND. ;
            (subquery != NULL .OR. HasSingleBranchExternalReference(selectCtx, outerScope, selectCtx:WhereClause))
        VAR inference := SqlFunctionInference{effectiveAliases, selectCtx:DerivedTables, subqueryResults, schemaCache, sampleBlank}
        FOR LOCAL projectionIndex := 0 AS INT TO projections:Count - 1
            VAR projection := projections[projectionIndex]
            VAR expression := projection:Expression
            projection:OutputName := outputNames[projectionIndex]
            projection:LongOutputName := longOutputNames[projectionIndex]

            LOCAL fieldInfo := projection:Binding:Column AS SqlFieldDefinition
            LOCAL sourceTable := NULL AS STRING
            IF fieldInfo == NULL
                fieldInfo := ResolveSourceFieldDefinition(expression, schemaCache, effectiveAliases, OUT sourceTable)
            ENDIF
            // Correlated cursors reopen for each outer row, but their metadata
            // belongs to the enclosing execution. Never retain the sample values.
            VAR result := subquery?:Result
            inference:Samples := NULL
            IF result?:SampledBinding:HasValue == TRUE
                projection:Binding := result:SampledBinding:Value
            ELSE
                IF fieldInfo == NULL
                    inference:Samples := SqlDialectEvaluator.Current:ProjectionSamples(expression, inference)
                ENDIF
                projection:Binding := BindProjection(expression, fieldInfo, inference, subquery != NULL, membership)
            ENDIF
            fieldInfo := projection:Binding:Column
            IF membership
                subquery:Result:MembershipType := projection:Binding:MembershipType
            ENDIF

            LOCAL projectionNullable AS LOGIC
            IF sourceTable != NULL .AND. fieldInfo != NULL .AND. expression IS SqlNameExpressionContext
                projectionNullable := nullExtendedTables?:ContainsKey(sourceTable) == TRUE .OR. fieldInfo:Flags:HasFlag(DBFFieldFlags.Nullable)
            ELSEIF result?:SampledBinding:HasValue == TRUE
                projectionNullable := result:SampledNullable
            ELSEIF inference:Samples != NULL
                projectionNullable := inference:Samples:Nullable(expression, effectiveAliases, nullExtendedTables)
                IF inference:Samples:InvalidType
                    THROW UnknownColumnType()
                ENDIF
                projection:Binding:RejectNull := !projectionNullable
                IF result != NULL .AND. projections:Count == 1 .AND. fieldInfo != NULL
                    result:SampledBinding := projection:Binding
                    result:SampledNullable := projectionNullable
                ENDIF
            ELSE
                projectionNullable := IsSelectProjectionNullable(expression, effectiveAliases, nullExtendedTables)
            ENDIF
            projection:IsNullable := projectionNullable
            fieldList[projectionIndex + 1] := BuildProjectionOutputField(projection, fieldInfo, projectionNullable)
        NEXT
        RETURN projections

    PRIVATE STATIC METHOD ExpandSelectWildcards(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, projectionRefresh := NULL AS LOGIC[]) AS List<SqlSelectProjection>
        VAR projections := List<SqlSelectProjection>{}
        // Expand wildcards in place so output ordering matches the SELECT list.
        FOR LOCAL itemIndex := 0 AS INT TO selectCtx:SelectList:Count - 1
            VAR selection := selectCtx:SelectList[itemIndex]
            IF selection IS SqlWildcardExpressionContext VAR wildcard
                LOCAL firstSource := 1 AS DWORD
                LOCAL lastSource := (DWORD)tableNames:Count AS DWORD
                IF !String.IsNullOrWhiteSpace(wildcard:Table)
                    IF !selectCtx:TableAliases:TryGetValue(wildcard:Table, OUT VAR wildcardSource)
                        THROW Error{"Invalid alias specification: " + wildcard:Table}
                    ENDIF
                    LOCAL foundSource := FALSE AS LOGIC
                    FOR LOCAL sourceIndex := 1 AS DWORD TO tableNames:Count
                        IF (tableNames[(INT)sourceIndex - 1]):Equals(wildcardSource, StringComparison.OrdinalIgnoreCase)
                            firstSource := sourceIndex
                            lastSource := sourceIndex
                            foundSource := TRUE
                            EXIT
                        ENDIF
                    NEXT
                    IF !foundSource
                        THROW Error{"Invalid alias specification: " + wildcard:Table}
                    ENDIF
                ENDIF
                FOR LOCAL sourceIndex := firstSource AS DWORD TO lastSource
                    LOCAL currentTable := tableNames[(INT)sourceIndex - 1] AS STRING
                    VAR sourceStruct := GetCachedTableStruct(currentTable, schemaCache)
                    VAR qualifier := SqlSourceBinding.SourceAlias(selectCtx, (INT)sourceIndex - 1)
                    FOR LOCAL fieldIndex := 1 AS DWORD TO sourceStruct:Length
                        LOCAL fieldInfo := sourceStruct[fieldIndex] AS SqlFieldDefinition
                        LOCAL fieldName := IIF(String.IsNullOrEmpty(fieldInfo:Alias), fieldInfo:Name, fieldInfo:Alias) AS STRING
                        LOCAL fieldExpression := SqlNameExpressionContext{} AS SqlNameExpressionContext
                        fieldExpression:Table := qualifier
                        fieldExpression:Name := fieldName
                        fieldExpression:Tokens := List<XToken>{}
                        projections:Add(SqlSelectProjection{fieldExpression, NULL, fieldInfo})
                    NEXT
                NEXT
            ELSE
                LOCAL projectionAlias := NULL AS STRING
                IF selectCtx:FieldSelectionList != NULL .AND. itemIndex < selectCtx:FieldSelectionList:Count
                    projectionAlias := selectCtx:FieldSelectionList[itemIndex]:Alias
                ENDIF
                projections:Add(SqlSelectProjection{selection, projectionAlias, NULL}{ ;
                    HasCorrelatedSubquery := projectionRefresh != NULL .AND. projectionRefresh[itemIndex + 1]})
            ENDIF
        NEXT
        RETURN projections

    PRIVATE STATIC METHOD ResolveSourceFieldDefinition(expression AS SqlExpressionContext, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, aliases AS SqlAliasScope, table OUT STRING) AS SqlFieldDefinition
        table := NULL
        // Prefer physical source metadata for direct fields and MIN/MAX fields.
        LOCAL targetName := NULL AS SqlNameExpressionContext
        IF expression IS SqlNameExpressionContext VAR nameExpression
            targetName := nameExpression
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression .AND. ;
               (aggregateExpression:FunctionToken:Type == XTokenType.MIN .OR. ;
                aggregateExpression:FunctionToken:Type == XTokenType.MAX) .AND. ;
               aggregateExpression:Argument IS SqlNameExpressionContext VAR aggregateField
            targetName := aggregateField
        ELSE
            RETURN NULL
        ENDIF

        IF aliases:TryResolveField(targetName, OUT VAR resolved, OUT VAR _, FALSE)
            VAR rdd := SqlWorkarea.TryGetRdd(resolved)
            VAR pos := IIF(rdd != NULL, rdd:FieldIndex(targetName:Name), 0)
            IF pos > 0
                table := resolved
                RETURN GetTableStructField(resolved, pos, schemaCache)
            ENDIF
        ENDIF
        RETURN NULL

    INTERNAL STATIC METHOD BuildProjectionOutputField(projection AS SqlSelectProjection, ;
        fieldInfo AS SqlFieldDefinition, projectionNullable AS LOGIC) AS SqlFieldDefinition
        LOCAL outputAlias := IIF(!String.IsNullOrEmpty(projection:LongOutputName), ;
            projection:LongOutputName, projection:OutputName) AS STRING
        IF fieldInfo != NULL
            LOCAL outputFlags := ((LONG)fieldInfo:Flags) & _NOT((LONG)(DBFFieldFlags.Nullable | DBFFieldFlags.AutoIncrement)) AS LONG
            IF projectionNullable
                outputFlags := outputFlags | (LONG)DBFFieldFlags.Nullable
            ENDIF
            RETURN SqlFieldDefinition{projection:OutputName, fieldInfo:Descriptor, fieldInfo:Width, fieldInfo:Decimals, ;
                outputAlias, outputFlags}
        ENDIF

        LOCAL defaultFlags := IIF(projectionNullable, (LONG)DBFFieldFlags.Nullable, 0) AS LONG
        VAR unwrapped := SqlExpressionContext.Unwrap(projection:Expression)
        IF unwrapped IS SqlAggregateExpressionContext VAR topAggregate
            VAR aggregateType := topAggregate:FunctionToken:Type
            IF aggregateType == XTokenType.COUNT .OR. aggregateType == XTokenType.CNT
                RETURN SqlFieldDefinition{projection:OutputName, "N", 10, 0, outputAlias, defaultFlags}
            ELSEIF aggregateType == XTokenType.SUM .OR. aggregateType == XTokenType.AVG
                RETURN SqlFieldDefinition{projection:OutputName, "N", 20, 4, outputAlias, defaultFlags}
            ENDIF
        ENDIF
        RETURN SqlFieldDefinition{projection:OutputName, "C", 50, 0, outputAlias, defaultFlags}

    PRIVATE STATIC METHOD CompileProjectionEvaluators(projections AS IList<SqlSelectProjection>, ;
        context AS SqlExpressionEvaluationContext) AS VOID
        FOREACH VAR projection IN projections
            projection:Evaluator := SqlExpressionExecutor.CompileValue(projection:Expression, context)
            projection:Evaluator:ValidateProjection()
        NEXT
        RETURN
END CLASS

END NAMESPACE
