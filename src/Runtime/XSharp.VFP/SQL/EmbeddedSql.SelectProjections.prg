//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING System.Text.RegularExpressions
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlSelectProjection
    INTERNAL Expression AS SqlExpressionContext
    INTERNAL Alias AS STRING
    INTERNAL OutputName AS STRING
    INTERNAL FieldDefinition AS ARRAY
    INTERNAL ResolvedExpression AS STRING
    INTERNAL Evaluator AS SqlExpressionPlan
    INTERNAL HasCorrelatedSubquery AS LOGIC

    INTERNAL CONSTRUCTOR(expression AS SqlExpressionContext, alias AS STRING, fieldDefinition AS ARRAY)
        SELF:Expression := expression
        SELF:Alias := alias
        SELF:FieldDefinition := fieldDefinition
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD GetCachedTableStruct(tableName AS STRING, ;
        schemaCache AS Dictionary<STRING, ARRAY>) AS ARRAY
        IF !schemaCache:TryGetValue(tableName, OUT VAR structure)
            IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR scope, OUT VAR _)
                THROW Error{"Work area is not open for schema inspection: " + tableName}
            ENDIF
            TRY
                structure := DbStruct()
            FINALLY
                scope:Restore()
            END TRY
            schemaCache[tableName] := structure
        ENDIF
        RETURN structure

    PRIVATE STATIC METHOD PrepareSelectProjections(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        fieldList OUT ARRAY, subqueryResults := NULL AS SqlSubqueryResultStore) AS List<SqlSelectProjection>
        IF selectCtx:SelectList:Count == 0
            THROW Error{"No columns specified in SELECT list"}
        ENDIF

        VAR schemaCache := Dictionary<STRING, ARRAY>{StringComparer.OrdinalIgnoreCase}
        VAR projections := ExpandSelectWildcards(selectCtx, tableNames, schemaCache)

        LOCAL expressions := List<SqlExpressionContext>{projections:Count} AS List<SqlExpressionContext>
        LOCAL aliases := List<STRING>{projections:Count} AS List<STRING>
        FOREACH VAR projection IN projections
            expressions:Add(projection:Expression)
            aliases:Add(projection:Alias)
        NEXT
        VAR outputNames := ResolveSelectProjectionNames(expressions, aliases)
        fieldList := {}

        FOR LOCAL projectionIndex := 0 AS INT TO projections:Count - 1
            VAR projection := projections[projectionIndex]
            VAR expression := projection:Expression
            projection:OutputName := outputNames[projectionIndex]
            VAR expressionFacts := SqlExpressionAnalysis.Analyze(expression)
            IF !expressionFacts:ContainsSubquery
                projection:ResolvedExpression := expression:ToResolvedString(selectCtx:TableAliases)
            ELSE
                projection:HasCorrelatedSubquery := ExpressionNeedsSubqueryRefresh(expression, selectCtx:TableAliases, subqueryResults)
            ENDIF

            LOCAL fieldInfo := projection:FieldDefinition AS ARRAY
            IF fieldInfo == NULL
                fieldInfo := ResolveSourceFieldDefinition(expression, selectCtx, tableNames, schemaCache)
            ENDIF
            IF fieldInfo == NULL
                fieldInfo := InferScalarProjectionFieldDefinition(expression, selectCtx:TableAliases, ;
                    selectCtx:DerivedTables, subqueryResults, schemaCache)
                IF fieldInfo == NULL .AND. expressionFacts:ContainsScalarOrQuantifiedSubquery
                    THROW Error{"Could not infer the result type of SELECT expression containing a scalar subquery: " + ;
                                (projection:ResolvedExpression ?? projection:OutputName)}
                ENDIF
            ENDIF
            projection:FieldDefinition := fieldInfo

            LOCAL projectionNullable := IsSelectProjectionNullable(expression, selectCtx, schemaCache) AS LOGIC
            AAdd(fieldList, BuildProjectionOutputField(projection, fieldInfo, projectionNullable))
        NEXT
        RETURN projections

    PRIVATE STATIC METHOD ExpressionNeedsSubqueryRefresh(expression AS SqlExpressionContext, ;
        outerAliases AS Dictionary<STRING,STRING>, subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. subqueryExpression:Subquery != NULL
            IF ExpressionNeedsSubqueryRefresh(subqueryExpression:ValueExpression, outerAliases, subqueryResults)
                RETURN TRUE
            ENDIF
            IF HasExternalSubqueryReference(subqueryExpression:Subquery, outerAliases)
                IF subqueryResults != NULL .AND. subqueryResults:TryGet(subqueryExpression, OUT VAR result) .AND. ;
                   result:HasDecorrelatedEvaluator .AND. ;
                   (result:ScalarEvaluator == NULL .OR. result:ScalarEvaluator:IsCardinalitySafe)
                    RETURN FALSE
                ENDIF
                RETURN TRUE
            ENDIF
            RETURN FALSE
        ENDIF
        LOCAL needs := FALSE AS LOGIC
        expression:ForEachChild({ child => needs := needs .OR. ExpressionNeedsSubqueryRefresh(child, outerAliases, subqueryResults) })
        RETURN needs

    PRIVATE STATIC METHOD ExpandSelectWildcards(selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        schemaCache AS Dictionary<STRING, ARRAY>) AS List<SqlSelectProjection>
        VAR projections := List<SqlSelectProjection>{}
        // Expand wildcards in place so output ordering matches the SELECT list.
        FOR LOCAL itemIndex := 0 AS INT TO selectCtx:SelectList:Count - 1
            VAR selection := selectCtx:SelectList[itemIndex]
            IF selection IS SqlWildcardExpressionContext VAR wildcard
                LOCAL firstSource := 1 AS DWORD
                LOCAL lastSource := ALen(tableNames) AS DWORD
                IF !String.IsNullOrWhiteSpace(wildcard:Table)
                    IF !selectCtx:TableAliases:TryGetValue(wildcard:Table, OUT VAR wildcardSource)
                        THROW Error{"Invalid alias specification: " + wildcard:Table}
                    ENDIF
                    LOCAL foundSource := FALSE AS LOGIC
                    FOR LOCAL sourceIndex := 1 AS DWORD TO ALen(tableNames)
                        IF ((STRING)tableNames[sourceIndex]):Equals(wildcardSource, StringComparison.OrdinalIgnoreCase)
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
                    LOCAL currentTable := (STRING)tableNames[sourceIndex] AS STRING
                    VAR sourceStruct := GetCachedTableStruct(currentTable, schemaCache)
                    FOR LOCAL fieldIndex := 1 AS DWORD TO ALen(sourceStruct)
                        LOCAL fieldInfo := sourceStruct[fieldIndex] AS ARRAY
                        LOCAL fieldName := (STRING)fieldInfo[1] AS STRING
                        LOCAL fieldExpression := SqlNameExpressionContext{} AS SqlNameExpressionContext
                        fieldExpression:Table := currentTable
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
                projections:Add(SqlSelectProjection{selection, projectionAlias, NULL})
            ENDIF
        NEXT
        RETURN projections

    PRIVATE STATIC METHOD ResolveSourceFieldDefinition(expression AS SqlExpressionContext, ;
        selectCtx AS FoxSelectContext, tableNames AS ARRAY, ;
        schemaCache AS Dictionary<STRING, ARRAY>) AS ARRAY
        // Prefer physical source metadata for direct fields and MIN/MAX fields.
        LOCAL expressionTable := NULL AS STRING
        LOCAL expressionField := NULL AS STRING
        IF expression IS SqlNameExpressionContext VAR nameExpression
            expressionTable := nameExpression:Table
            expressionField := nameExpression:Name
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression .AND. ;
               (aggregateExpression:FunctionToken:Type == XTokenType.MIN .OR. ;
                aggregateExpression:FunctionToken:Type == XTokenType.MAX) .AND. ;
               aggregateExpression:Argument IS SqlNameExpressionContext VAR aggregateField
            expressionTable := aggregateField:Table
            expressionField := aggregateField:Name
        ELSE
            RETURN NULL
        ENDIF

        IF !String.IsNullOrEmpty(expressionTable)
            LOCAL sourceTable := ResolveSourceTable(expressionTable, selectCtx:TableAliases) AS STRING
            VAR sourceRdd := SqlWorkarea.TryGetRdd(sourceTable)
            IF sourceRdd != NULL
                VAR fieldPosition := sourceRdd:FieldIndex(expressionField)
                IF fieldPosition > 0
                    RETURN GetCachedTableStruct(sourceTable, schemaCache)[fieldPosition]
                ENDIF
            ENDIF
            RETURN NULL
        ENDIF

        IF !String.IsNullOrEmpty(expressionField)
            FOR LOCAL tableIndex := 1 AS DWORD TO ALen(tableNames)
                LOCAL currentTable := (STRING)tableNames[tableIndex] AS STRING
                VAR currentRdd := SqlWorkarea.TryGetRdd(currentTable)
                IF currentRdd != NULL
                    VAR fieldPosition := currentRdd:FieldIndex(expressionField)
                    IF fieldPosition > 0
                        RETURN GetCachedTableStruct(currentTable, schemaCache)[fieldPosition]
                    ENDIF
                ENDIF
            NEXT
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD UnwrapParens(expression AS SqlExpressionContext) AS SqlExpressionContext
        DO WHILE expression IS SqlParenExpressionContext VAR paren
            expression := paren:Expr
        ENDDO
        RETURN expression

    PRIVATE STATIC METHOD BuildProjectionOutputField(projection AS SqlSelectProjection, ;
        fieldInfo AS ARRAY, projectionNullable AS LOGIC) AS ARRAY
        IF fieldInfo != NULL
            LOCAL outputFlags := ((LONG)fieldInfo[6]) & _NOT((LONG)DBFFieldFlags.Nullable) AS LONG
            IF projectionNullable
                outputFlags := outputFlags | (LONG)DBFFieldFlags.Nullable
            ENDIF
            RETURN {projection:OutputName, fieldInfo[2], fieldInfo[3], fieldInfo[4], ;
                projection:OutputName, outputFlags}
        ENDIF

        LOCAL defaultFlags := IIF(projectionNullable, (LONG)DBFFieldFlags.Nullable, 0) AS LONG
        VAR unwrapped := UnwrapParens(projection:Expression)
        IF unwrapped IS SqlAggregateExpressionContext VAR topAggregate
            VAR aggregateType := topAggregate:FunctionToken:Type
            IF aggregateType == XTokenType.COUNT .OR. aggregateType == XTokenType.CNT
                RETURN {projection:OutputName, "N", 10, 0, projection:OutputName, defaultFlags}
            ENDIF
            RETURN {projection:OutputName, "N", 20, 4, projection:OutputName, defaultFlags}
        ENDIF
        RETURN {projection:OutputName, "C", 50, 0, projection:OutputName, defaultFlags}

    PRIVATE STATIC METHOD CompileProjectionEvaluators(projections AS IList<SqlSelectProjection>, ;
        aggregateMode AS LOGIC, context AS SqlExpressionEvaluationContext) AS VOID
        IF aggregateMode
            RETURN
        ENDIF
        FOREACH VAR projection IN projections
            projection:Evaluator := SqlExpressionExecutor.CompileValue(projection:Expression, context)
        NEXT
        RETURN

    PRIVATE STATIC METHOD IsSelectProjectionNullable(expression AS SqlExpressionContext, ;
        selectCtx AS FoxSelectContext, schemaCache AS Dictionary<STRING, ARRAY>) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            RETURN IsSelectFieldNullable(nameExpression, selectCtx, schemaCache)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsExists()
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ELSEIF expression IS SqlIsNullExpressionContext
            RETURN FALSE
        ELSEIF expression IS SqlLikeExpressionContext VAR likeExpression
            RETURN IsSelectProjectionNullable(likeExpression:ValueExpression, selectCtx, schemaCache) .OR. ;
                   IsSelectProjectionNullable(likeExpression:PatternExpression, selectCtx, schemaCache)
        ELSEIF expression IS SqlBetweenExpressionContext VAR betweenExpression
            RETURN IsSelectProjectionNullable(betweenExpression:ValueExpression, selectCtx, schemaCache) .OR. ;
                   IsSelectProjectionNullable(betweenExpression:LowerExpression, selectCtx, schemaCache) .OR. ;
                   IsSelectProjectionNullable(betweenExpression:UpperExpression, selectCtx, schemaCache)
        ELSEIF expression IS SqlCastExpressionContext VAR castExpression
            IF castExpression:Nullable:HasValue
                RETURN castExpression:Nullable:Value
            ENDIF
            RETURN IsSelectProjectionNullable(castExpression:Expr, selectCtx, schemaCache)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF IsSelectProjectionNullable(inListExpression:ValueExpression, selectCtx, schemaCache)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF IsSelectProjectionNullable(item, selectCtx, schemaCache)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN aggregateExpression:FunctionToken:Type != XTokenType.COUNT .AND. ;
                   aggregateExpression:FunctionToken:Type != XTokenType.CNT
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsSelectProjectionNullable(parenExpression:Expr, selectCtx, schemaCache)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN IsSelectProjectionNullable(prefixExpression:Expr, selectCtx, schemaCache)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN IsSelectProjectionNullable(binaryExpression:Left, selectCtx, schemaCache) .OR. ;
                   IsSelectProjectionNullable(binaryExpression:Right, selectCtx, schemaCache)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL
                RETURN FALSE
            ELSEIF functionCall:FunctionToken:Type == XTokenType.INLIST
                FOREACH VAR argument IN functionCall:Exprs
                    IF IsSelectProjectionNullable(argument, selectCtx, schemaCache)
                        RETURN TRUE
                    ENDIF
                NEXT
                RETURN FALSE
            ENDIF
            IF TemporalProjectionType(functionCall) != NULL
                RETURN functionCall:Exprs:Count == 1 .AND. ;
                    IsSelectProjectionNullable(functionCall:Exprs[0], selectCtx, schemaCache)
            ENDIF
            RETURN TRUE
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF IsSelectProjectionNullable(child, selectCtx, schemaCache)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            RETURN literalExpression:Token:Type == XTokenType.NULL
        ELSEIF expression IS SqlSimpleExpressionContext
            // Opaque macro expressions have no parser-level nullability model.
            RETURN TRUE
        ENDIF
        // Subquery predicates and expression forms without established NULL
        // rules retain conservative nullable metadata.
        RETURN TRUE

    PRIVATE STATIC METHOD IsTableOuterJoinNullable(selectCtx AS FoxSelectContext, resolvedTable AS STRING) AS LOGIC
        IF selectCtx == NULL .OR. String.IsNullOrEmpty(resolvedTable) .OR. selectCtx:Joins:Count == 0
            RETURN FALSE
        ENDIF
        LOCAL nullableSources := ComputeNullableJoinSources(selectCtx) AS LOGIC[]
        FOR LOCAL sourceIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            IF nullableSources[sourceIndex + 1] .AND. ;
               String.Equals((STRING)selectCtx:TableList[sourceIndex], resolvedTable, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsSelectFieldNullable(expression AS SqlNameExpressionContext, ;
        selectCtx AS FoxSelectContext, schemaCache AS Dictionary<STRING, ARRAY>) AS LOGIC
        LOCAL sourceTable := expression:Table AS STRING
        IF !String.IsNullOrEmpty(sourceTable)
            LOCAL resolvedTable := ResolveSourceTable(sourceTable, selectCtx:TableAliases) AS STRING
            IF IsTableOuterJoinNullable(selectCtx, resolvedTable)
                RETURN TRUE
            ENDIF
            VAR resolvedRdd := SqlWorkarea.TryGetRdd(resolvedTable)
            IF resolvedRdd != NULL
                VAR fieldPos := resolvedRdd:FieldIndex(expression:Name)
                IF fieldPos > 0
                    VAR fieldInfo := resolvedRdd:GetField(fieldPos)
                    RETURN fieldInfo != NULL .AND. ((LONG)fieldInfo:Flags & (LONG)DBFFieldFlags.Nullable) != 0
                ENDIF
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL foundField := FALSE AS LOGIC
        LOCAL nullable := TRUE AS LOGIC
        FOREACH VAR tableName IN selectCtx:TableList
            LOCAL currentTable := (STRING)tableName AS STRING
            VAR currentRdd := SqlWorkarea.TryGetRdd(currentTable)
            IF currentRdd != NULL
                VAR fieldPos := currentRdd:FieldIndex(expression:Name)
                IF fieldPos > 0
                    IF foundField
                        // Ambiguous names are rejected by normal resolution;
                        // stay conservative if metadata is requested first.
                        RETURN TRUE
                    ENDIF
                    IF IsTableOuterJoinNullable(selectCtx, currentTable)
                        nullable := TRUE
                    ELSE
                        VAR fieldInfo := currentRdd:GetField(fieldPos)
                        nullable := fieldInfo != NULL .AND. ((LONG)fieldInfo:Flags & (LONG)DBFFieldFlags.Nullable) != 0
                    ENDIF
                    foundField := TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN IIF(foundField, nullable, TRUE)

    PRIVATE STATIC METHOD GetTableStructField(tableName AS STRING, fieldPosition AS LONG, ;
        schemaCache AS Dictionary<STRING, ARRAY>) AS ARRAY
        IF schemaCache != NULL
            RETURN GetCachedTableStruct(tableName, schemaCache)[fieldPosition]
        ENDIF
        IF !SqlWorkAreaScope.TryEnter(tableName, OUT VAR scope, OUT VAR _)
            RETURN NULL
        ENDIF
        TRY
            RETURN DbStruct()[fieldPosition]
        FINALLY
            scope:Restore()
        END TRY

    PRIVATE STATIC METHOD IsCurrencyAggregate(functionType AS XTokenType, argument AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        schemaCache := NULL AS Dictionary<STRING,ARRAY>) AS LOGIC
        IF (functionType != XTokenType.SUM .AND. functionType != XTokenType.AVG) .OR. ;
           !(UnwrapParens(argument) IS SqlNameExpressionContext)
            RETURN FALSE
        ENDIF
        VAR definition := InferScalarProjectionFieldDefinition(argument, aliases, derivedTables, NULL, schemaCache)
        RETURN definition != NULL .AND. ((STRING)definition[2]):StartsWith("Y", StringComparison.Ordinal)

    PRIVATE STATIC METHOD InferScalarProjectionFieldDefinition(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, ;
        derivedTables := NULL AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        schemaCache := NULL AS Dictionary<STRING, ARRAY>) AS ARRAY
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            IF subqueryResults != NULL .AND. subqueryResults:TryGet(scalarExpression, OUT VAR scalarResult)
                RETURN scalarResult:ResultFieldDefinition
            ENDIF
            RETURN scalarExpression:ResultFieldDefinition
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN InferScalarProjectionFieldDefinition(parenExpression:Expr, aliases, derivedTables, subqueryResults, schemaCache)
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            IF derivedTables != NULL .AND. !String.IsNullOrEmpty(nameExpression:Table) .AND. ;
               derivedTables:TryGetValue(nameExpression:Table, OUT VAR derivedQuery)
                // During parent SELECT execution the materialized derived
                // source is open and carries the authoritative expanded schema.
                LOCAL derivedSource := ResolveSourceTable(nameExpression:Table, aliases) AS STRING
                VAR derivedRdd := SqlWorkarea.TryGetRdd(derivedSource)
                IF derivedRdd != NULL
                    VAR derivedFieldPosition := derivedRdd:FieldIndex(nameExpression:Name)
                    IF derivedFieldPosition > 0
                        RETURN GetTableStructField(derivedSource, derivedFieldPosition, schemaCache)
                    ENDIF
                ENDIF
                RETURN InferDerivedTableFieldDefinition(derivedQuery, nameExpression:Name, subqueryResults, schemaCache)
            ENDIF
            LOCAL sourceTable := nameExpression:Table AS STRING
            LOCAL sourceRdd := NULL AS IRdd
            IF String.IsNullOrEmpty(sourceTable)
                FOREACH VAR tableAlias IN aliases
                    VAR candidateTable := tableAlias:Value
                    VAR candidateRdd := SqlWorkarea.TryGetRdd(candidateTable)
                    IF candidateRdd != NULL .AND. candidateRdd:FieldIndex(nameExpression:Name) > 0
                        sourceTable := candidateTable
                        sourceRdd := candidateRdd
                        EXIT
                    ENDIF
                NEXT
            ELSE
                sourceTable := ResolveSourceTable(sourceTable, aliases)
                sourceRdd := SqlWorkarea.TryGetRdd(sourceTable)
            ENDIF
            IF sourceRdd != NULL
                VAR fieldPosition := sourceRdd:FieldIndex(nameExpression:Name)
                IF fieldPosition > 0
                    RETURN GetTableStructField(sourceTable, fieldPosition, schemaCache)
                ENDIF
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            VAR token := literalExpression:Token
            SWITCH token:Type
            CASE XTokenType.NUMERIC_CONST
                VAR numberText := token:Text:Trim()
                VAR decimalPoint := numberText:IndexOf(".")
                // DBF Numeric width includes the decimal point character.
                LOCAL numericWidth := numberText:Length AS INT
                LOCAL numericDecimals := 0 AS INT
                IF decimalPoint >= 0
                    numericDecimals := numberText:Length - decimalPoint - 1
                ENDIF
                RETURN {NULL, "N", Math.Min(20, Math.Max(1, numericWidth)), numericDecimals, NULL, ;
                    (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.STRING_CONST
                VAR stringText := token:Text
                IF stringText:Length >= 2 .AND. ;
                   ((stringText:StartsWith("'") .AND. stringText:EndsWith("'")) .OR. ;
                    (stringText:StartsWith(Chr(34)) .AND. stringText:EndsWith(Chr(34))))
                    stringText := stringText:Substring(1, stringText:Length - 2)
                ENDIF
                stringText := stringText:Replace("''", "'"):Replace(Chr(34) + Chr(34), Chr(34))
                RETURN {NULL, "C", Math.Min(254, Math.Max(1, stringText:Length)), 0, NULL, ;
                    (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.TRUE_CONST
            CASE XTokenType.FALSE_CONST
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.DATE_CONST
                RETURN {NULL, "D", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            CASE XTokenType.DATETIME_CONST
                RETURN {NULL, "T", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            OTHERWISE
                RETURN NULL
            END SWITCH
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            IF aggregateExpression:FunctionToken:Type == XTokenType.COUNT .OR. ;
               aggregateExpression:FunctionToken:Type == XTokenType.CNT
                RETURN {NULL, "N", 10, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF aggregateExpression:FunctionToken:Type == XTokenType.MIN .OR. ;
                   aggregateExpression:FunctionToken:Type == XTokenType.MAX
                IF aggregateExpression:Argument IS SqlNameExpressionContext
                    RETURN InferScalarProjectionFieldDefinition(aggregateExpression:Argument, aliases, derivedTables, subqueryResults, schemaCache)
                ENDIF
            ELSEIF IsCurrencyAggregate(aggregateExpression:FunctionToken:Type, aggregateExpression:Argument, ;
                aliases, derivedTables, schemaCache)
                RETURN {NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSE
                RETURN {NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlCompareExpressionContext .OR. expression IS SqlLogicExpressionContext .OR. ;
               expression IS SqlIsNullExpressionContext .OR. expression IS SqlLikeExpressionContext .OR. ;
               expression IS SqlBetweenExpressionContext
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlCastExpressionContext VAR castExpression
            RETURN InferCastFieldDefinition(castExpression)
        ELSEIF expression IS SqlInListExpressionContext .OR. ;
               (expression IS SqlSubqueryExpressionContext VAR membershipSchemaExpression .AND. ;
                (membershipSchemaExpression:IsIn() .OR. membershipSchemaExpression:IsQuantified()))
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            IF prefixExpression:Op:Type == XTokenType.NOT
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            VAR innerDef := InferScalarProjectionFieldDefinition(prefixExpression:Expr, aliases, derivedTables, subqueryResults, schemaCache)
            IF innerDef != NULL .AND. prefixExpression:Op:Type == XTokenType.MINUS
                VAR innerType := ((STRING)innerDef[2]):ToUpperInvariant():Substring(0, 1)
                IF innerType == "N"
                    LOCAL w := Math.Min(20, (INT)innerDef[3] + 1) AS INT
                    RETURN {NULL, "N", w, innerDef[4], NULL, (LONG)DBFFieldFlags.Nullable}
                ENDIF
            ENDIF
            RETURN innerDef
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            IF functionCall:FunctionToken:Type == XTokenType.ISNULL .OR. ;
               functionCall:FunctionToken:Type == XTokenType.INLIST
                RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            VAR temporalType := TemporalProjectionType(functionCall)
            IF temporalType != NULL
                RETURN {NULL, temporalType, 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN InferArithmeticFieldDefinition(binaryExpression, aliases, derivedTables, subqueryResults, schemaCache)
        ELSEIF expression IS SqlCompositeExpressionContext
            // Chained comparison syntax is retained as a composite node.
            RETURN {NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD TemporalProjectionType(callExpression AS SqlFunctionCallExpressionContext) AS STRING
        VAR name := callExpression:FunctionToken:Text:ToUpperInvariant()
        SWITCH callExpression:Exprs:Count
        CASE 0
            IF name == "DATE"
                RETURN "D"
            ELSEIF name == "DATETIME"
                RETURN "T"
            ENDIF
        END SWITCH
        RETURN SqlExpressionExecutor.TemporalConversionType(callExpression:FunctionToken, callExpression:Exprs:Count)

    PRIVATE STATIC METHOD InferCastFieldDefinition(castExpr AS SqlCastExpressionContext) AS ARRAY
        LOCAL targetType := castExpr:TargetType AS STRING
        LOCAL width := 0 AS INT
        LOCAL precision := 0 AS INT
        SWITCH targetType
        CASE "C"
        CASE "V"
            width := IIF(castExpr:HasWidth, Math.Min(254, Math.Max(1, castExpr:Width)), 10)
        CASE "M"
            width := 4
        CASE "I"
            width := 4
        CASE "Y"
            width := 8
            precision := 4
        CASE "D"
        CASE "T"
            width := 8
        CASE "L"
            width := 1
        CASE "N"
        CASE "F"
            width := IIF(castExpr:HasWidth, Math.Min(20, Math.Max(1, castExpr:Width)), 10)
            precision := IIF(castExpr:HasPrecision, Math.Min(width - 1, Math.Max(0, castExpr:Precision)), 0)
        CASE "B"
            width := 8
            precision := IIF(castExpr:HasWidth, Math.Max(0, castExpr:Width), IIF(castExpr:HasPrecision, Math.Max(0, castExpr:Precision), 2))
        OTHERWISE
            RETURN NULL
        END SWITCH
        LOCAL flags := IIF(!castExpr:Nullable:HasValue .OR. castExpr:Nullable:Value, ;
            (LONG)DBFFieldFlags.Nullable, 0) AS LONG
        RETURN {NULL, targetType, width, precision, NULL, flags}

    PRIVATE STATIC METHOD InferArithmeticFieldDefinition(expression AS SqlBinaryExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        schemaCache := NULL AS Dictionary<STRING, ARRAY>) AS ARRAY
        VAR leftDefinition := InferScalarProjectionFieldDefinition(expression:Left, aliases, derivedTables, subqueryResults, schemaCache)
        VAR rightDefinition := InferScalarProjectionFieldDefinition(expression:Right, aliases, derivedTables, subqueryResults, schemaCache)
        IF leftDefinition == NULL .OR. rightDefinition == NULL
            RETURN NULL
        ENDIF
        VAR leftType := ((STRING)leftDefinition[2]):ToUpperInvariant():Substring(0, 1)
        VAR rightType := ((STRING)rightDefinition[2]):ToUpperInvariant():Substring(0, 1)
        LOCAL leftNumeric := IsNumericSqlFieldType(leftType) AS LOGIC
        LOCAL rightNumeric := IsNumericSqlFieldType(rightType) AS LOGIC
        IF leftNumeric .AND. rightNumeric
            LOCAL leftWidth := (INT)leftDefinition[3] AS INT
            LOCAL rightWidth := (INT)rightDefinition[3] AS INT
            LOCAL leftDecimals := (INT)leftDefinition[4] AS INT
            LOCAL rightDecimals := (INT)rightDefinition[4] AS INT
            IF leftType == "I"
                leftWidth := 11
            ENDIF
            IF rightType == "I"
                rightWidth := 11
            ENDIF
            LOCAL numericWidth := Math.Max(leftWidth, rightWidth) AS INT
            LOCAL numericDecimals := Math.Max(leftDecimals, rightDecimals) AS INT
            IF (leftType != "N" .AND. leftType != "I") .OR. ;
               (rightType != "N" .AND. rightType != "I")
                RETURN {NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            IF expression:Op:Type == XTokenType.PLUS .OR. expression:Op:Type == XTokenType.MINUS
                numericWidth++
            ELSEIF expression:Op:Type == XTokenType.MULT
                numericWidth := leftWidth + rightWidth
                numericDecimals := Math.Min(10, leftDecimals + rightDecimals)
            ELSEIF expression:Op:Type == XTokenType.DIV
                numericDecimals := Math.Max(4, Math.Max(leftDecimals, rightDecimals))
                numericWidth := Math.Max(numericWidth, leftWidth + numericDecimals + 1)
            ENDIF
            numericWidth := Math.Min(20, Math.Max(numericDecimals + IIF(numericDecimals > 0, 2, 1), numericWidth))
            RETURN {NULL, "N", numericWidth, numericDecimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        IF leftType == "C" .AND. rightType == "C" .AND. expression:Op:Type == XTokenType.PLUS
            VAR characterLength := (INT)leftDefinition[3] + (INT)rightDefinition[3]
            RETURN {NULL, "C", Math.Min(254, Math.Max(1, characterLength)), 0, NULL, ;
                (LONG)DBFFieldFlags.Nullable}
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD InferDerivedTableFieldDefinition(query AS FoxSelectContext, fieldName AS STRING, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        schemaCache := NULL AS Dictionary<STRING, ARRAY>) AS ARRAY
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
        VAR outputNames := ResolveSelectProjectionNames(query:SelectList, projectionAliases)
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            VAR outputName := outputNames[i]
            IF outputName:Equals(fieldName, StringComparison.OrdinalIgnoreCase)
                RETURN InferScalarProjectionFieldDefinition(query:SelectList[i], ;
                    query:TableAliases, query:DerivedTables, subqueryResults, schemaCache)
            ENDIF
        NEXT
        RETURN NULL

    STATIC METHOD SqlExpressionToFieldName(expr AS SqlExpressionContext) AS STRING
        LOCAL result AS STRING
        result := ""

        IF expr IS SqlNameExpressionContext VAR nameCtx
            result := nameCtx:Name
        ELSEIF expr IS SqlAggregateExpressionContext VAR aggregate
            VAR functionName := IIF(aggregate:FunctionToken:Type == XTokenType.COUNT, ;
                "CNT", aggregate:FunctionToken:Text)
            VAR argumentName := "ROWS"
            IF aggregate:Argument IS SqlNameExpressionContext VAR aggregateName
                argumentName := aggregateName:Name
            ENDIF
            result := functionName + "_" + argumentName
        ELSEIF expr IS SqlBetweenExpressionContext VAR rangeExpression .AND. rangeExpression:IsFunctionCall
            result := "BETWEEN"
        ELSEIF expr IS SqlFunctionCallExpressionContext VAR functionCall
            result := functionCall:FunctionToken:Text
        ELSEIF expr IS SqlCompositeExpressionContext VAR compCtx
            VAR expressionAggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(expr, expressionAggregates)
            IF expressionAggregates:Count > 0
                result := "EXP"
            ELSEIF compCtx:Names:Count > 0
                result := compCtx:Names[0]:Name
            ELSE
                result := compCtx:ToString()
            ENDIF
        ELSEIF expr IS SqlParenExpressionContext .OR. expr IS SqlBinaryExpressionContext .OR. ;
               expr IS SqlPrefixExpressionContext .OR. expr IS SqlSubqueryExpressionContext
            result := "EXPR"
        ELSE
            result := expr:ToString()
        ENDIF

        result := Regex.Replace(result, "[^a-zA-Z0-9_]", "_")
        IF result:Length > 0 .AND. !Char.IsLetter(result[0]) .AND. result[0] != c'_'
            result := "_" + result
        ENDIF
        IF result:Length > 10
            result := result:Substring(0, 10)
        ENDIF
        RETURN result

    PRIVATE STATIC METHOD ResolveSelectProjectionNames(expressions AS IList<SqlExpressionContext>, ;
        aliases AS IList<STRING>) AS List<STRING>
        LOCAL baseNames := List<STRING>{} AS List<STRING>
        LOCAL occurrenceCounts := Dictionary<STRING,INT>{StringComparer.OrdinalIgnoreCase} ;
            AS Dictionary<STRING,INT>
        FOR LOCAL i := 0 AS INT TO expressions:Count - 1
            LOCAL baseName AS STRING
            IF i < aliases:Count .AND. !String.IsNullOrWhiteSpace(aliases[i])
                baseName := aliases[i]:Trim()
            ELSE
                baseName := SqlExpressionToFieldName(expressions[i])
            ENDIF
            IF baseName:Length > 10
                baseName := baseName:Substring(0, 10)
            ENDIF
            baseNames:Add(baseName)
            IF occurrenceCounts:TryGetValue(baseName, OUT VAR occurrenceCount)
                occurrenceCounts[baseName] := occurrenceCount + 1
            ELSE
                occurrenceCounts[baseName] := 1
            ENDIF
        NEXT

        // Reserve unique names first so a generated duplicate suffix cannot
        // collide with a separate projection that already has that name.
        LOCAL usedNames := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
        FOREACH VAR baseName IN baseNames
            IF occurrenceCounts[baseName] == 1
                usedNames:Add(baseName)
            ENDIF
        NEXT
        LOCAL duplicateOrdinals := Dictionary<STRING,INT>{StringComparer.OrdinalIgnoreCase} ;
            AS Dictionary<STRING,INT>
        LOCAL result := List<STRING>{} AS List<STRING>
        FOREACH VAR baseName IN baseNames
            IF occurrenceCounts[baseName] == 1
                result:Add(baseName)
                LOOP
            ENDIF
            duplicateOrdinals:TryGetValue(baseName, OUT VAR ordinal)
            LOCAL candidate := SelectDuplicateProjectionName(baseName, ordinal) AS STRING
            DO WHILE usedNames:Contains(candidate)
                ordinal++
                candidate := SelectDuplicateProjectionName(baseName, ordinal)
            ENDDO
            duplicateOrdinals[baseName] := ordinal + 1
            usedNames:Add(candidate)
            result:Add(candidate)
        NEXT
        RETURN result

    PRIVATE STATIC METHOD SelectDuplicateProjectionName(baseName AS STRING, ordinal AS INT) AS STRING
        LOCAL suffixLetters := "ABCDEFGHIJKLMNOPQRSTUVWXYZ" AS STRING
        LOCAL value := ordinal AS INT
        LOCAL alphaSuffix := "" AS STRING
        DO WHILE value >= 0
            VAR remainder := value % 26
            alphaSuffix := suffixLetters:Substring(remainder, 1) + alphaSuffix
            value := (INT)(value / 26) - 1
        ENDDO
        VAR suffix := "_" + alphaSuffix
        VAR prefixLength := Math.Max(0, 10 - suffix:Length)
        RETURN baseName:Substring(0, Math.Min(baseName:Length, prefixLength)) + suffix

    INTERNAL STATIC METHOD ResolveCreateViewFieldNames(context AS FoxSelectContext) AS List<STRING>
        LOCAL fields := List<STRING>{} AS List<STRING>
        IF context == NULL
            RETURN fields
        ENDIF
        IF !ContainsWildcardSelection(context:SelectList)
            IF context:FieldSelectionList != NULL
                FOREACH VAR selection IN context:FieldSelectionList
                    IF !String.IsNullOrWhiteSpace(selection:Alias)
                        fields:Add(selection:Alias)
                    ELSEIF selection:Expression IS SqlNameExpressionContext VAR nameExpression .AND. ;
                           !String.IsNullOrWhiteSpace(nameExpression:Name) .AND. nameExpression:Name != "*"
                        fields:Add(nameExpression:Name)
                    ELSE
                        fields:Add(SqlExpressionToFieldName(selection:Expression))
                    ENDIF
                NEXT
            ENDIF
            RETURN fields
        ENDIF

        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR derivedScope := SqlDerivedTableScope{context}
        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{context}
        VAR openedTables := List<STRING>{}
        TRY
            derivedScope:Materialize("CVDT", TRUE)
            sourceWorkAreaScope:OpenDuplicateSources()
            LOCAL tableNames := {} AS ARRAY
            VAR activeDbc := XSharp.RDD.DbcManager.ActiveDatabase
            FOREACH VAR tableName IN context:TableList
                IF !Used(tableName)
                    LOCAL opened := FALSE AS LOGIC
                    IF activeDbc != NULL_OBJECT
                        VAR dbcTable := activeDbc:FindTable(tableName)
                        IF dbcTable != NULL_OBJECT .AND. !String.IsNullOrEmpty(dbcTable:Path) .AND. ;
                           File.Exists(dbcTable:Path)
                            opened := DbUseArea(TRUE, "DBFVFP", dbcTable:Path, tableName, TRUE, TRUE) .AND. ;
                                      Used(tableName)
                        ENDIF
                    ENDIF
                    IF !opened .AND. !OpenArea(tableName)
                        THROW Error{"Could not open CREATE VIEW source table: " + tableName}
                    ENDIF
                    openedTables:Add(tableName)
                ENDIF
                AAdd(tableNames, tableName)
            NEXT

            VAR schemaCache := Dictionary<STRING, ARRAY>{StringComparer.OrdinalIgnoreCase}
            VAR projections := ExpandSelectWildcards(context, tableNames, schemaCache)
            VAR expressions := List<SqlExpressionContext>{projections:Count}
            VAR aliases := List<STRING>{projections:Count}
            FOREACH VAR projection IN projections
                expressions:Add(projection:Expression)
                aliases:Add(projection:Alias)
            NEXT
            RETURN ResolveSelectProjectionNames(expressions, aliases)
        FINALLY
            FOR LOCAL i := openedTables:Count - 1 AS INT DOWNTO 0
                VAR rdd := SqlWorkarea.TryGetRdd(openedTables[i])
                IF rdd != NULL
                    RuntimeState.Workareas:CloseArea(rdd:Area)
                ENDIF
            NEXT
            sourceWorkAreaScope:Dispose()
            derivedScope:Dispose()
            areaScope:Restore()
        END TRY
END CLASS

END NAMESPACE
