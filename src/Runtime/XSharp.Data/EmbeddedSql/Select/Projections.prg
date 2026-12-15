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

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlSelectProjection
    INTERNAL Expression AS SqlExpressionContext
    INTERNAL Alias AS STRING
    INTERNAL OutputName AS STRING
    INTERNAL LongOutputName AS STRING
    INTERNAL FieldDefinition AS SqlFieldDefinition
    INTERNAL ResolvedExpression AS STRING
    INTERNAL Evaluator AS SqlExpressionPlan
    INTERNAL HasCorrelatedSubquery AS LOGIC
    INTERNAL NeedsDynamicType AS LOGIC
    INTERNAL IsNullable AS LOGIC

    INTERNAL CONSTRUCTOR(expression AS SqlExpressionContext, alias AS STRING, fieldDefinition AS SqlFieldDefinition)
        SELF:Expression := expression
        SELF:Alias := alias
        SELF:FieldDefinition := fieldDefinition
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD GetCachedTableStruct(tableName AS STRING, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition[]
        IF !schemaCache:TryGetValue(tableName, OUT VAR structure)
            structure := ReadSqlSchema(SqlWorkarea.GetRddRequired(tableName, "schema inspection"))
            schemaCache[tableName] := structure
        ENDIF
        RETURN structure

    PRIVATE STATIC METHOD PrepareSelectProjections(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        fieldList OUT SqlFieldDefinition[], subqueryResults := NULL AS SqlSubqueryResultStore, ;
        aliasScope := NULL AS IDictionary<STRING,STRING>, ;
        childCorrelationScope := NULL AS SqlCorrelationScope, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS List<SqlSelectProjection>
        IF selectCtx:SelectList:Count == 0
            THROW Error{"No columns specified in SELECT list"}
        ENDIF

        LOCAL effectiveAliases := IIF(aliasScope != NULL, aliasScope, ;
            (IDictionary<STRING,STRING>)selectCtx:TableAliases) AS IDictionary<STRING,STRING>
        VAR schemaCache := Dictionary<STRING, SqlFieldDefinition[]>{StringComparer.OrdinalIgnoreCase}
        VAR projections := ExpandSelectWildcards(selectCtx, tableNames, schemaCache)

        LOCAL expressions := List<SqlExpressionContext>{projections:Count} AS List<SqlExpressionContext>
        LOCAL aliases := List<STRING>{projections:Count} AS List<STRING>
        VAR longAliases := List<STRING>{projections:Count}
        FOREACH VAR projection IN projections
            expressions:Add(projection:Expression)
            aliases:Add(projection:Alias)
            LOCAL longAlias := projection:Alias AS STRING
            IF String.IsNullOrWhiteSpace(longAlias) .AND. projection:FieldDefinition != NULL .AND. ;
               !String.IsNullOrWhiteSpace(projection:FieldDefinition:Alias)
                longAlias := projection:FieldDefinition:Alias
            ENDIF
            longAliases:Add(longAlias)
        NEXT
        VAR outputNames := ResolveSelectProjectionNames(expressions, aliases)
        VAR longOutputNames := ResolveSelectProjectionNames(expressions, longAliases, 0)
        fieldList := SqlFieldDefinition[]{projections:Count}

        FOR LOCAL projectionIndex := 0 AS INT TO projections:Count - 1
            VAR projection := projections[projectionIndex]
            VAR expression := projection:Expression
            projection:OutputName := outputNames[projectionIndex]
            projection:LongOutputName := longOutputNames[projectionIndex]
            VAR expressionFacts := SqlExpressionAnalysis.Analyze(expression)
            IF !expressionFacts:ContainsSubquery
                projection:ResolvedExpression := expression:ToResolvedString(effectiveAliases)
            ELSE
                projection:HasCorrelatedSubquery := ExpressionNeedsSubqueryRefresh(expression, childCorrelationScope, subqueryResults)
            ENDIF

            LOCAL fieldInfo := projection:FieldDefinition AS SqlFieldDefinition
            IF fieldInfo == NULL
                fieldInfo := ResolveSourceFieldDefinition(expression, selectCtx, tableNames, schemaCache, effectiveAliases)
            ENDIF
            IF fieldInfo == NULL
                fieldInfo := InferScalarProjectionFieldDefinition(expression, effectiveAliases, ;
                    selectCtx:DerivedTables, subqueryResults, schemaCache)
            ENDIF
            projection:FieldDefinition := fieldInfo

            LOCAL projectionNullable := IsSelectProjectionNullable(expression, selectCtx, schemaCache, effectiveAliases, nullExtendedTables) AS LOGIC
            projection:IsNullable := projectionNullable
            IF fieldInfo == NULL
                VAR unwrapped := UnwrapParens(expression)
                LOCAL isFixedNumericAggregate := unwrapped IS SqlAggregateExpressionContext VAR agg .AND. ;
                    (agg:FunctionToken:Type == XTokenType.COUNT .OR. agg:FunctionToken:Type == XTokenType.CNT .OR. ;
                     agg:FunctionToken:Type == XTokenType.SUM .OR. agg:FunctionToken:Type == XTokenType.AVG) AS LOGIC
                IF !isFixedNumericAggregate
                    projection:NeedsDynamicType := TRUE
                ENDIF
            ENDIF
            fieldList[projectionIndex + 1] := BuildProjectionOutputField(projection, fieldInfo, projectionNullable)
        NEXT
        RETURN projections

    PRIVATE STATIC METHOD ExpressionNeedsSubqueryRefresh(expression AS SqlExpressionContext, ;
        outerScope AS SqlCorrelationScope, subqueryResults AS SqlSubqueryResultStore) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. subqueryExpression:Subquery != NULL
            IF ExpressionNeedsSubqueryRefresh(subqueryExpression:ValueExpression, outerScope, subqueryResults)
                RETURN TRUE
            ENDIF
            IF HasExternalSubqueryReference(subqueryExpression:Subquery, outerScope)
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
        expression:ForEachChild({ child => needs := needs .OR. ExpressionNeedsSubqueryRefresh(child, outerScope, subqueryResults) })
        RETURN needs

    PRIVATE STATIC METHOD ExpandSelectWildcards(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS List<SqlSelectProjection>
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
                    FOR LOCAL fieldIndex := 1 AS DWORD TO sourceStruct:Length
                        LOCAL fieldInfo := sourceStruct[fieldIndex] AS SqlFieldDefinition
                        LOCAL fieldName := IIF(String.IsNullOrEmpty(fieldInfo:Alias), fieldInfo:Name, fieldInfo:Alias) AS STRING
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
        selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, aliases AS IDictionary<STRING,STRING>) AS SqlFieldDefinition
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

        IF targetName:IsMemoryVariable(aliases)
            RETURN NULL
        ENDIF
        IF aliases IS SqlAliasScope VAR scopedAliases
            IF scopedAliases:TryResolveField(targetName, OUT VAR scopedTable, OUT VAR _, FALSE)
                VAR scopedRdd := SqlWorkarea.TryGetRdd(scopedTable)
                IF scopedRdd != NULL
                    VAR scopedPos := scopedRdd:FieldIndex(targetName:Name)
                    IF scopedPos > 0
                        RETURN GetCachedTableStruct(scopedTable, schemaCache)[scopedPos]
                    ENDIF
                ENDIF
            ENDIF
            RETURN NULL
        ENDIF

        IF !String.IsNullOrEmpty(targetName:Table)
            LOCAL sourceTable := ResolveSourceTable(targetName:Table, aliases) AS STRING
            VAR sourceRdd := SqlWorkarea.TryGetRdd(sourceTable)
            IF sourceRdd != NULL
                VAR fieldPosition := sourceRdd:FieldIndex(targetName:Name)
                IF fieldPosition > 0
                    RETURN GetCachedTableStruct(sourceTable, schemaCache)[fieldPosition]
                ENDIF
            ENDIF
            RETURN NULL
        ENDIF

        IF !String.IsNullOrEmpty(targetName:Name)
            FOR LOCAL tableIndex := 1 AS DWORD TO tableNames:Count
                LOCAL currentTable := tableNames[(INT)tableIndex - 1] AS STRING
                VAR currentRdd := SqlWorkarea.TryGetRdd(currentTable)
                IF currentRdd != NULL
                    VAR fieldPosition := currentRdd:FieldIndex(targetName:Name)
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
        VAR unwrapped := UnwrapParens(projection:Expression)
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
        aggregateMode AS LOGIC, context AS SqlExpressionEvaluationContext) AS VOID
        IF aggregateMode
            RETURN
        ENDIF
        FOREACH VAR projection IN projections
            projection:Evaluator := SqlExpressionExecutor.CompileValue(projection:Expression, context)
        NEXT
        RETURN

    PRIVATE STATIC METHOD IsSelectProjectionNullable(expression AS SqlExpressionContext, ;
        selectCtx AS FoxSelectContext, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, ;
        aliases := NULL AS IDictionary<STRING,STRING>, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF expression == NULL
            RETURN TRUE
        ELSEIF expression IS SqlNameExpressionContext VAR nameExpression
            RETURN IsSelectFieldNullable(nameExpression, selectCtx, schemaCache, aliases, nullExtendedTables)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR subqueryExpression
            IF subqueryExpression:IsExists()
                RETURN FALSE
            ENDIF
            RETURN TRUE
        ELSEIF expression IS SqlIsNullExpressionContext
            RETURN FALSE
        ELSEIF expression IS SqlLikeExpressionContext VAR likeExpression
            RETURN IsSelectProjectionNullable(likeExpression:ValueExpression, selectCtx, schemaCache, aliases, nullExtendedTables) .OR. ;
                   IsSelectProjectionNullable(likeExpression:PatternExpression, selectCtx, schemaCache, aliases, nullExtendedTables)
        ELSEIF expression IS SqlBetweenExpressionContext VAR betweenExpression
            RETURN IsSelectProjectionNullable(betweenExpression:ValueExpression, selectCtx, schemaCache, aliases, nullExtendedTables) .OR. ;
                   IsSelectProjectionNullable(betweenExpression:LowerExpression, selectCtx, schemaCache, aliases, nullExtendedTables) .OR. ;
                   IsSelectProjectionNullable(betweenExpression:UpperExpression, selectCtx, schemaCache, aliases, nullExtendedTables)
        ELSEIF expression IS SqlCastExpressionContext VAR castExpression
            IF castExpression:Nullable:HasValue
                RETURN castExpression:Nullable:Value
            ENDIF
            RETURN IsSelectProjectionNullable(castExpression:Expr, selectCtx, schemaCache, aliases, nullExtendedTables)
        ELSEIF expression IS SqlInListExpressionContext VAR inListExpression
            IF IsSelectProjectionNullable(inListExpression:ValueExpression, selectCtx, schemaCache, aliases, nullExtendedTables)
                RETURN TRUE
            ENDIF
            FOREACH VAR item IN inListExpression:Items
                IF IsSelectProjectionNullable(item, selectCtx, schemaCache, aliases, nullExtendedTables)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE
        ELSEIF expression IS SqlAggregateExpressionContext VAR aggregateExpression
            RETURN aggregateExpression:FunctionToken:Type != XTokenType.COUNT .AND. ;
                   aggregateExpression:FunctionToken:Type != XTokenType.CNT
        ELSEIF expression IS SqlParenExpressionContext VAR parenExpression
            RETURN IsSelectProjectionNullable(parenExpression:Expr, selectCtx, schemaCache, aliases, nullExtendedTables)
        ELSEIF expression IS SqlPrefixExpressionContext VAR prefixExpression
            RETURN IsSelectProjectionNullable(prefixExpression:Expr, selectCtx, schemaCache, aliases, nullExtendedTables)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN IsSelectProjectionNullable(binaryExpression:Left, selectCtx, schemaCache, aliases, nullExtendedTables) .OR. ;
                   IsSelectProjectionNullable(binaryExpression:Right, selectCtx, schemaCache, aliases, nullExtendedTables)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            RETURN IsFunctionCallNullable(functionCall, selectCtx, schemaCache, aliases, nullExtendedTables)
        ELSEIF expression IS SqlCompositeExpressionContext VAR compositeExpression
            FOREACH VAR child IN compositeExpression:Exprs
                IF IsSelectProjectionNullable(child, selectCtx, schemaCache, aliases, nullExtendedTables)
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
        selectCtx AS FoxSelectContext, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, ;
        aliases := NULL AS IDictionary<STRING,STRING>, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>) AS LOGIC
        LOCAL effectiveAliases := IIF(aliases != NULL, aliases, ;
            (IDictionary<STRING,STRING>)selectCtx:TableAliases) AS IDictionary<STRING,STRING>
        IF expression:IsMemoryVariable(effectiveAliases)
            IF XSharp.MemVar.TryGet(expression:Name, OUT VAR memVal)
                RETURN IsNil(memVal) .OR. memVal:IsNull
            ENDIF
            RETURN TRUE
        ENDIF
        IF effectiveAliases IS SqlAliasScope VAR scopedAliases
            IF scopedAliases:TryResolveField(expression, OUT VAR resolvedTable, OUT VAR _, FALSE)
                IF IsTableOuterJoinNullable(selectCtx, resolvedTable) .OR. ;
                   (nullExtendedTables != NULL .AND. nullExtendedTables:ContainsKey(resolvedTable))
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
            ENDIF
            RETURN TRUE
        ENDIF
        LOCAL sourceTable := expression:Table AS STRING
        IF !String.IsNullOrEmpty(sourceTable)
            LOCAL resolvedTable := ResolveSourceTable(sourceTable, effectiveAliases) AS STRING
            IF IsTableOuterJoinNullable(selectCtx, resolvedTable) .OR. ;
               (nullExtendedTables != NULL .AND. nullExtendedTables:ContainsKey(resolvedTable))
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
        schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        IF schemaCache != NULL
            RETURN GetCachedTableStruct(tableName, schemaCache)[fieldPosition]
        ENDIF
        VAR rdd := SqlWorkarea.TryGetRdd(tableName)
        IF rdd == NULL
            RETURN NULL
        ENDIF
        RETURN ReadSqlField(rdd, fieldPosition)

    // Resolve fixed numeric operands once, before the aggregate scan. Dynamic
    // expressions keep their existing fallback until a type can be inferred.
    PRIVATE STATIC METHOD AggregateOperand(argument AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        derivedTables AS Dictionary<STRING,FoxSelectContext>, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        VAR operand := UnwrapParens(argument)
        IF operand IS SqlNameExpressionContext .OR. operand IS SqlBinaryExpressionContext .OR. operand IS SqlLiteralExpressionContext
            RETURN InferScalarProjectionFieldDefinition(operand, aliases, derivedTables, NULL, schemaCache)
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD IsCurrencyAggregate(functionType AS XTokenType, argument AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        schemaCache := NULL AS Dictionary<STRING, SqlFieldDefinition[]>) AS LOGIC
        IF functionType != XTokenType.SUM .AND. functionType != XTokenType.AVG
            RETURN FALSE
        ENDIF
        VAR definition := AggregateOperand(argument, aliases, derivedTables, schemaCache)
        RETURN definition != NULL .AND. definition:FieldType == DbFieldType.Currency

    PRIVATE STATIC METHOD InferScalarProjectionFieldDefinition(expression AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, ;
        derivedTables := NULL AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        schemaCache := NULL AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        IF expression IS SqlSubqueryExpressionContext VAR scalarExpression .AND. scalarExpression:IsScalar()
            IF subqueryResults != NULL .AND. subqueryResults:TryGet(scalarExpression, OUT VAR scalarResult)
                RETURN scalarResult:ResultFieldDefinition
            ENDIF
            RETURN SqlFieldDefinition.FromLegacy(scalarExpression:ResultFieldDefinition)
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
            IF nameExpression:IsMemoryVariable(aliases)
                IF XSharp.MemVar.TryGet(nameExpression:Name, OUT VAR memVal)
                    RETURN InferFieldDefinitionFromRuntimeValue(memVal)
                ENDIF
                RETURN NULL
            ENDIF
            LOCAL sourceTable := nameExpression:Table AS STRING
            LOCAL sourceRdd := NULL AS IRdd
            IF aliases IS SqlAliasScope VAR scopedAliases
                IF scopedAliases:TryResolveField(nameExpression, OUT sourceTable, OUT VAR _, FALSE)
                    sourceRdd := SqlWorkarea.TryGetRdd(sourceTable)
                ENDIF
            ELSEIF String.IsNullOrEmpty(sourceTable)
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
            ELSEIF String.IsNullOrEmpty(nameExpression:Table) .AND. ;
                   XSharp.MemVar.TryGet(nameExpression:Name, OUT VAR unqualifiedMemVal)
                RETURN InferFieldDefinitionFromRuntimeValue(unqualifiedMemVal)
            ENDIF
            RETURN NULL
        ELSEIF expression IS SqlLiteralExpressionContext VAR literalExpression
            VAR token := literalExpression:Token
            SWITCH token:Type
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
                VAR stringText := token:Text
                IF stringText:Length >= 2 .AND. ;
                   ((stringText:StartsWith("'") .AND. stringText:EndsWith("'")) .OR. ;
                    (stringText:StartsWith(Chr(34)) .AND. stringText:EndsWith(Chr(34))))
                    stringText := stringText:Substring(1, stringText:Length - 2)
                ENDIF
                stringText := stringText:Replace("''", "'"):Replace(Chr(34) + Chr(34), Chr(34))
                RETURN SqlFieldDefinition{NULL, "C", Math.Min(254, Math.Max(1, stringText:Length)), 0, NULL, ;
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
            IF aggregateExpression:FunctionToken:Type == XTokenType.COUNT .OR. ;
               aggregateExpression:FunctionToken:Type == XTokenType.CNT
                RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF aggregateExpression:FunctionToken:Type == XTokenType.MIN .OR. ;
                   aggregateExpression:FunctionToken:Type == XTokenType.MAX
                RETURN InferScalarProjectionFieldDefinition(aggregateExpression:Argument, aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            VAR arg := AggregateOperand(aggregateExpression:Argument, aliases, derivedTables, schemaCache)
            IF arg != NULL
                SWITCH arg:FieldType
                CASE DbFieldType.Currency
                    RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
                CASE DbFieldType.Integer
                    RETURN SqlFieldDefinition{NULL, "I", 4, 0, NULL, (LONG)DBFFieldFlags.Nullable}
                CASE DbFieldType.Double
                    RETURN SqlFieldDefinition{NULL, "B", 8, arg:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
                CASE DbFieldType.Number
                CASE DbFieldType.Float
                    VAR scale := IIF(aggregateExpression:FunctionToken:Type == XTokenType.AVG, Math.Max(2, arg:Decimals), arg:Decimals)
                    RETURN SqlFieldDefinition{NULL, arg:TypeCode, Math.Max(16, arg:Width), scale, NULL, (LONG)DBFFieldFlags.Nullable}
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
            IF prefixExpression:Op:Type == XTokenType.NOT
                RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            VAR innerDef := InferScalarProjectionFieldDefinition(prefixExpression:Expr, aliases, derivedTables, subqueryResults, schemaCache)
            IF innerDef != NULL .AND. prefixExpression:Op:Type == XTokenType.MINUS
                VAR innerType := FieldTypeCode(innerDef)
                IF innerType == "N"
                    LOCAL w := Math.Min(20, (INT)innerDef:Width + 1) AS INT
                    RETURN SqlFieldDefinition{NULL, "N", w, innerDef:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
                ENDIF
            ENDIF
            RETURN innerDef
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            RETURN InferFunctionFieldDefinition(functionCall, aliases, derivedTables, subqueryResults, schemaCache)
        ELSEIF expression IS SqlBinaryExpressionContext VAR binaryExpression
            RETURN InferArithmeticFieldDefinition(binaryExpression, aliases, derivedTables, subqueryResults, schemaCache)
        ELSEIF expression IS SqlCompositeExpressionContext
            // Chained comparison syntax is retained as a composite node.
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD IsNullLiteralExpression(expression AS SqlExpressionContext) AS LOGIC
        VAR unwrapped := UnwrapParens(expression)
        RETURN unwrapped IS SqlLiteralExpressionContext VAR literal .AND. ;
               literal:Token != NULL .AND. literal:Token:Type == XTokenType.NULL

    PRIVATE STATIC METHOD TryExtractIntLiteral(expression AS SqlExpressionContext, value OUT INT) AS LOGIC
        value := 0
        VAR unwrapped := UnwrapParens(expression)
        LOCAL negative := FALSE AS LOGIC
        IF unwrapped IS SqlPrefixExpressionContext VAR prefix
            IF prefix:Op:Type == XTokenType.MINUS
                negative := TRUE
                unwrapped := UnwrapParens(prefix:Expr)
            ELSEIF prefix:Op:Type == XTokenType.PLUS
                unwrapped := UnwrapParens(prefix:Expr)
            ELSE
                RETURN FALSE
            ENDIF
        ENDIF
        IF !(unwrapped IS SqlLiteralExpressionContext VAR literal) .OR. ;
           literal:Token == NULL .OR. literal:Token:Type != XTokenType.NUMERIC_CONST
            RETURN FALSE
        ENDIF
        IF !Int32.TryParse(literal:Token:Text:Trim(), System.Globalization.NumberStyles.Integer, ;
            System.Globalization.CultureInfo.InvariantCulture, OUT value)
            RETURN FALSE
        ENDIF
        IF negative
            value := -value
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD AnyArgumentNullable(args AS IList<SqlExpressionContext>, ;
        selectCtx AS FoxSelectContext, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, ;
        aliases AS IDictionary<STRING,STRING>, nullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF args == NULL
            RETURN FALSE
        ENDIF
        FOREACH VAR arg IN args
            IF IsSelectProjectionNullable(arg, selectCtx, schemaCache, aliases, nullExtendedTables)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsFunctionCallNullable(functionCall AS SqlFunctionCallExpressionContext, ;
        selectCtx AS FoxSelectContext, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>, ;
        aliases AS IDictionary<STRING,STRING>, nullExtendedTables AS Dictionary<STRING,LOGIC>) AS LOGIC
        IF functionCall:FunctionToken == NULL
            RETURN TRUE
        ENDIF
        VAR tokenType := functionCall:FunctionToken:Type
        VAR args := functionCall:Exprs
        LOCAL argCount := IIF(args != NULL, args:Count, 0) AS INT
        SWITCH tokenType
        CASE XTokenType.ISNULL
        CASE XTokenType.FN_EMPTY
        CASE XTokenType.FN_DELETED
        CASE XTokenType.FN_RECNO
        CASE XTokenType.FN_RECCOUNT
        CASE XTokenType.FN_BOF
        CASE XTokenType.FN_EOF
        CASE XTokenType.FN_FOUND
        CASE XTokenType.FN_VARTYPE
        CASE XTokenType.FN_TYPE
            RETURN FALSE
        CASE XTokenType.INLIST
            RETURN AnyArgumentNullable(args, selectCtx, schemaCache, aliases, nullExtendedTables)
        CASE XTokenType.FN_NVL
            IF argCount == 2
                RETURN IsSelectProjectionNullable(args[0], selectCtx, schemaCache, aliases, nullExtendedTables) .AND. ;
                       IsSelectProjectionNullable(args[1], selectCtx, schemaCache, aliases, nullExtendedTables)
            ENDIF
            RETURN TRUE
        CASE XTokenType.FN_EVL
            IF argCount == 2
                RETURN IsSelectProjectionNullable(args[0], selectCtx, schemaCache, aliases, nullExtendedTables) .OR. ;
                       IsSelectProjectionNullable(args[1], selectCtx, schemaCache, aliases, nullExtendedTables)
            ENDIF
            RETURN TRUE
        CASE XTokenType.FN_IIF
            IF argCount == 3
                RETURN IsSelectProjectionNullable(args[1], selectCtx, schemaCache, aliases, nullExtendedTables) .OR. ;
                       IsSelectProjectionNullable(args[2], selectCtx, schemaCache, aliases, nullExtendedTables)
            ENDIF
            RETURN TRUE
        CASE XTokenType.FN_ICASE
            IF argCount < 2 .OR. (argCount % 2) == 0
                // Even argument count has no default value -> returns NULL when no condition matches.
                RETURN TRUE
            ENDIF
            FOR LOCAL i := 1 AS INT TO argCount - 1 STEP 2
                IF IsSelectProjectionNullable(args[i], selectCtx, schemaCache, aliases, nullExtendedTables)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN IsSelectProjectionNullable(args[argCount - 1], selectCtx, schemaCache, aliases, nullExtendedTables)
        END SWITCH

        IF TemporalProjectionType(functionCall) != NULL .OR. IsKnownNullPropagatingFunction(tokenType)
            RETURN AnyArgumentNullable(args, selectCtx, schemaCache, aliases, nullExtendedTables)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD IsKnownNullPropagatingFunction(tokenType AS XTokenType) AS LOGIC
        SWITCH tokenType
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
        CASE XTokenType.FN_SUBSTR
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
        CASE XTokenType.FN_SPACE
        CASE XTokenType.FN_REPLICATE
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_STR
        CASE XTokenType.FN_DTOS
        CASE XTokenType.FN_DTOC
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
        CASE XTokenType.FN_CTOT
        CASE XTokenType.FN_GOMONTH
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_VAL
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_ROUND
        CASE XTokenType.FN_ABS
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
        CASE XTokenType.FN_MOD
        CASE XTokenType.FN_SIGN
        CASE XTokenType.FN_YEAR
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_AT
        CASE XTokenType.FN_ATC
        CASE XTokenType.FN_RAT
        CASE XTokenType.FN_OCCURS
        CASE XTokenType.BETWEEN
        CASE XTokenType.FN_ISALPHA
        CASE XTokenType.FN_ISDIGIT
        CASE XTokenType.FN_ISLOWER
        CASE XTokenType.FN_ISUPPER
        CASE XTokenType.FN_ISBLANK
        CASE XTokenType.FN_LIKE
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            RETURN TRUE
        END SWITCH
        RETURN FALSE

    PRIVATE STATIC METHOD InferWidenedBranchExpressions(branches AS IList<SqlExpressionContext>, ;
        aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults AS SqlSubqueryResultStore, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        LOCAL merged := NULL AS SqlFieldDefinition
        LOCAL sawNull := FALSE AS LOGIC
        FOREACH VAR branch IN branches
            IF IsNullLiteralExpression(branch)
                sawNull := TRUE
                LOOP
            ENDIF
            VAR branchDef := InferScalarProjectionFieldDefinition(branch, aliases, derivedTables, subqueryResults, schemaCache)
            IF branchDef == NULL
                RETURN NULL
            ENDIF
            IF merged == NULL
                merged := SqlFieldDefinition{NULL, FieldTypeCode(branchDef), branchDef:Width, branchDef:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF !TryWidenFieldDefinitions(merged, branchDef, OUT merged)
                RETURN NULL
            ENDIF
        NEXT
        IF merged == NULL
            RETURN IIF(sawNull, SqlFieldDefinition{NULL, "L", 1, 0, NULL, (LONG)DBFFieldFlags.Nullable}, NULL)
        ENDIF
        RETURN merged

    PRIVATE STATIC METHOD InferFunctionFieldDefinition(functionCall AS SqlFunctionCallExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults AS SqlSubqueryResultStore, schemaCache AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        IF functionCall:FunctionToken == NULL
            RETURN NULL
        ENDIF
        VAR temporalType := TemporalProjectionType(functionCall)
        IF temporalType != NULL
            RETURN SqlFieldDefinition{NULL, temporalType, 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF

        VAR tokenType := functionCall:FunctionToken:Type
        VAR args := functionCall:Exprs
        LOCAL argCount := IIF(args != NULL, args:Count, 0) AS INT
        LOCAL defaultFlags := (LONG)DBFFieldFlags.Nullable AS LONG

        SWITCH tokenType
        // Logical functions
        CASE XTokenType.ISNULL
        CASE XTokenType.INLIST
        CASE XTokenType.FN_EMPTY
        CASE XTokenType.FN_DELETED
        CASE XTokenType.BETWEEN
        CASE XTokenType.FN_BOF
        CASE XTokenType.FN_EOF
        CASE XTokenType.FN_FOUND
        CASE XTokenType.FN_ISALPHA
        CASE XTokenType.FN_ISDIGIT
        CASE XTokenType.FN_ISLOWER
        CASE XTokenType.FN_ISUPPER
        CASE XTokenType.FN_ISBLANK
        CASE XTokenType.FN_LIKE
            RETURN SqlFieldDefinition{NULL, "L", 1, 0, NULL, defaultFlags}

        // Additional temporal functions
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_CTOT
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "T", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_GOMONTH
            IF argCount == 2
                RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL

        // Character width-preserving functions
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
            IF argCount >= 1
                VAR argDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF argDef != NULL
                    VAR argCode := FieldTypeCode(argDef)
                    IF argCode == "C" .OR. argCode == "V" .OR. argCode == "M"
                        RETURN SqlFieldDefinition{NULL, argCode, argDef:Width, 0, NULL, defaultFlags}
                    ENDIF
                ENDIF
            ENDIF
            RETURN NULL

        // Fixed-width character functions
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
            IF argCount == 2 .AND. TryExtractIntLiteral(args[1], OUT VAR sliceWidth) .AND. ;
               sliceWidth > 0 .AND. sliceWidth <= 254
                VAR srcDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF srcDef != NULL .AND. FieldTypeCode(srcDef) == "C"
                    sliceWidth := Math.Min(sliceWidth, Math.Max(1, (INT)srcDef:Width))
                ENDIF
                RETURN SqlFieldDefinition{NULL, "C", sliceWidth, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_PADR
        CASE XTokenType.FN_PADL
        CASE XTokenType.FN_PADC
            IF (argCount == 2 .OR. argCount == 3) .AND. TryExtractIntLiteral(args[1], OUT VAR padWidth) .AND. ;
               padWidth > 0 .AND. padWidth <= 254
                RETURN SqlFieldDefinition{NULL, "C", padWidth, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_SPACE
            IF argCount == 1 .AND. TryExtractIntLiteral(args[0], OUT VAR spaceWidth) .AND. ;
               spaceWidth > 0 .AND. spaceWidth <= 254
                RETURN SqlFieldDefinition{NULL, "C", spaceWidth, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_SUBSTR
            IF argCount == 3 .AND. TryExtractIntLiteral(args[2], OUT VAR subWidth) .AND. ;
               subWidth > 0 .AND. subWidth <= 254
                RETURN SqlFieldDefinition{NULL, "C", subWidth, 0, NULL, defaultFlags}
            ELSEIF argCount == 2 .AND. TryExtractIntLiteral(args[1], OUT VAR startPos) .AND. startPos >= 1
                VAR srcDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF srcDef != NULL .AND. FieldTypeCode(srcDef) == "C"
                    LOCAL remain := Math.Max(1, (INT)srcDef:Width - startPos + 1) AS INT
                    RETURN SqlFieldDefinition{NULL, "C", Math.Min(254, remain), 0, NULL, defaultFlags}
                ENDIF
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_REPLICATE
            IF argCount == 2 .AND. TryExtractIntLiteral(args[1], OUT VAR repCount) .AND. repCount > 0
                VAR srcDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF srcDef != NULL .AND. FieldTypeCode(srcDef) == "C"
                    LOCAL totalWidth := (INT)srcDef:Width * repCount AS INT
                    IF totalWidth > 254
                        RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, defaultFlags}
                    ENDIF
                    RETURN SqlFieldDefinition{NULL, "C", Math.Max(1, totalWidth), 0, NULL, defaultFlags}
                ENDIF
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_VARTYPE
        CASE XTokenType.FN_TYPE
            IF argCount >= 1
                RETURN SqlFieldDefinition{NULL, "C", 1, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_DTOS
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "C", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_DTOC
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "C", 10, 0, NULL, defaultFlags}
            ELSEIF argCount == 2 .AND. TryExtractIntLiteral(args[1], OUT VAR dtocMode) .AND. dtocMode == 1
                RETURN SqlFieldDefinition{NULL, "C", 8, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_STR
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "C", 10, 0, NULL, defaultFlags}
            ELSEIF (argCount == 2 .OR. argCount == 3) .AND. TryExtractIntLiteral(args[1], OUT VAR strWidth) .AND. ;
                   strWidth > 0 .AND. strWidth <= 254
                RETURN SqlFieldDefinition{NULL, "C", strWidth, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL

        // Numeric functions
        CASE XTokenType.FN_YEAR
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "N", 4, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
            IF argCount >= 1
                RETURN SqlFieldDefinition{NULL, "N", 2, 0, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_RECNO
        CASE XTokenType.FN_RECCOUNT
        CASE XTokenType.FN_AT
        CASE XTokenType.FN_ATC
        CASE XTokenType.FN_RAT
        CASE XTokenType.FN_OCCURS
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_SIGN
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
            RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, defaultFlags}
        CASE XTokenType.FN_VAL
            IF argCount == 1
                RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_ABS
            IF argCount == 1
                VAR numDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF numDef != NULL .AND. IsNumericSqlFieldType(FieldTypeCode(numDef))
                    RETURN SqlFieldDefinition{NULL, FieldTypeCode(numDef), numDef:Width, numDef:Decimals, NULL, defaultFlags}
                ENDIF
                RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_ROUND
            IF argCount == 2
                VAR numDef := InferScalarProjectionFieldDefinition(args[0], aliases, derivedTables, subqueryResults, schemaCache)
                IF numDef != NULL .AND. FieldTypeCode(numDef) == "Y"
                    RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, defaultFlags}
                ENDIF
                LOCAL decimals := 4 AS INT
                IF TryExtractIntLiteral(args[1], OUT VAR roundDec)
                    decimals := Math.Min(10, Math.Max(0, roundDec))
                ENDIF
                LOCAL width := IIF(numDef != NULL .AND. FieldTypeCode(numDef) == "N", (INT)numDef:Width + 1, 20) AS INT
                width := Math.Min(20, Math.Max(width, decimals + IIF(decimals > 0, 2, 1)))
                RETURN SqlFieldDefinition{NULL, "N", width, decimals, NULL, defaultFlags}
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_MOD
            IF argCount == 2
                VAR widened := InferWidenedBranchExpressions(args, aliases, derivedTables, subqueryResults, schemaCache)
                RETURN widened ?? SqlFieldDefinition{NULL, "N", 20, 4, NULL, defaultFlags}
            ENDIF
            RETURN NULL

        // Coalescing, conditional, and multi-argument MIN/MAX functions
        CASE XTokenType.FN_NVL
        CASE XTokenType.FN_EVL
            IF argCount == 2
                RETURN InferWidenedBranchExpressions(args, aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_IIF
            IF argCount == 3
                RETURN InferWidenedBranchExpressions(<SqlExpressionContext>{args[1], args[2]}, ;
                    aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            RETURN NULL
        CASE XTokenType.FN_ICASE
            IF argCount >= 2
                VAR valueBranches := List<SqlExpressionContext>{}
                FOR LOCAL i := 1 AS INT TO argCount - 1 STEP 2
                    valueBranches:Add(args[i])
                NEXT
                IF (argCount % 2) == 1
                    valueBranches:Add(args[argCount - 1])
                ENDIF
                RETURN InferWidenedBranchExpressions(valueBranches, aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            RETURN NULL
        CASE XTokenType.MIN
        CASE XTokenType.MAX
            IF argCount >= 2
                RETURN InferWidenedBranchExpressions(args, aliases, derivedTables, subqueryResults, schemaCache)
            ENDIF
            RETURN NULL
        END SWITCH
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
                RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, flags}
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

    PRIVATE STATIC METHOD TemporalProjectionType(callExpression AS SqlFunctionCallExpressionContext) AS STRING
        IF callExpression:FunctionToken == NULL
            RETURN NULL
        ENDIF
        VAR tokenType := callExpression:FunctionToken:Type
        LOCAL argCount := IIF(callExpression:Exprs != NULL, callExpression:Exprs:Count, 0) AS INT
        IF tokenType == XTokenType.FN_DATE .AND. (argCount == 0 .OR. argCount == 3)
            RETURN "D"
        ELSEIF tokenType == XTokenType.FN_DATETIME .AND. (argCount == 0 .OR. (argCount >= 3 .AND. argCount <= 6))
            RETURN "T"
        ELSEIF tokenType == XTokenType.FN_DTOT
            RETURN "T"
        ELSEIF tokenType == XTokenType.FN_TTOD
            RETURN "D"
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD InferCastFieldDefinition(castExpr AS SqlCastExpressionContext) AS SqlFieldDefinition
        LOCAL width := 0 AS INT
        LOCAL precision := 0 AS INT
        SWITCH castExpr:TargetTypeToken
        CASE XTokenType.TYPE_CHAR
        CASE XTokenType.TYPE_VARCHAR
            width := IIF(castExpr:HasWidth, Math.Min(254, Math.Max(1, castExpr:Width)), 10)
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
            width := IIF(castExpr:HasWidth, Math.Min(20, Math.Max(1, castExpr:Width)), 10)
            precision := IIF(castExpr:HasPrecision, Math.Min(width - 1, Math.Max(0, castExpr:Precision)), 0)
        CASE XTokenType.TYPE_DOUBLE
            width := 8
            precision := IIF(castExpr:HasWidth, Math.Max(0, castExpr:Width), IIF(castExpr:HasPrecision, Math.Max(0, castExpr:Precision), 2))
        OTHERWISE
            RETURN NULL
        END SWITCH
        LOCAL flags := IIF(!castExpr:Nullable:HasValue .OR. castExpr:Nullable:Value, ;
            (LONG)DBFFieldFlags.Nullable, 0) AS LONG
        RETURN SqlFieldDefinition{NULL, castExpr:TargetType, width, precision, NULL, flags}

    PRIVATE STATIC METHOD InferArithmeticFieldDefinition(expression AS SqlBinaryExpressionContext, ;
        aliases AS IDictionary<STRING,STRING>, derivedTables AS Dictionary<STRING,FoxSelectContext>, ;
        subqueryResults := NULL AS SqlSubqueryResultStore, ;
        schemaCache := NULL AS Dictionary<STRING, SqlFieldDefinition[]>) AS SqlFieldDefinition
        LOCAL leftIsNull := IsNullLiteralExpression(expression:Left) AS LOGIC
        LOCAL rightIsNull := IsNullLiteralExpression(expression:Right) AS LOGIC
        VAR leftDefinition := IIF(leftIsNull, NULL, InferScalarProjectionFieldDefinition(expression:Left, aliases, derivedTables, subqueryResults, schemaCache))
        VAR rightDefinition := IIF(rightIsNull, NULL, InferScalarProjectionFieldDefinition(expression:Right, aliases, derivedTables, subqueryResults, schemaCache))
        IF leftIsNull .AND. rightDefinition != NULL
            RETURN SqlFieldDefinition{NULL, FieldTypeCode(rightDefinition), rightDefinition:Width, rightDefinition:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF rightIsNull .AND. leftDefinition != NULL
            RETURN SqlFieldDefinition{NULL, FieldTypeCode(leftDefinition), leftDefinition:Width, leftDefinition:Decimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ELSEIF leftDefinition == NULL .OR. rightDefinition == NULL
            RETURN NULL
        ENDIF
        VAR leftType := FieldTypeCode(leftDefinition)
        VAR rightType := FieldTypeCode(rightDefinition)
        VAR opType := expression:Op:Type
        LOCAL leftNumeric := IsNumericSqlFieldType(leftType) AS LOGIC
        LOCAL rightNumeric := IsNumericSqlFieldType(rightType) AS LOGIC
        IF leftNumeric .AND. rightNumeric
            IF (leftType == "Y" .AND. rightType == "Y" .AND. (opType == XTokenType.PLUS .OR. opType == XTokenType.MINUS)) .OR. ;
               ((leftType == "Y" .OR. rightType == "Y") .AND. opType == XTokenType.MULT) .OR. ;
               (leftType == "Y" .AND. rightType != "Y" .AND. opType == XTokenType.DIV)
                RETURN SqlFieldDefinition{NULL, "Y", 8, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            LOCAL leftWidth := (INT)leftDefinition:Width AS INT
            LOCAL rightWidth := (INT)rightDefinition:Width AS INT
            LOCAL leftDecimals := (INT)leftDefinition:Decimals AS INT
            LOCAL rightDecimals := (INT)rightDefinition:Decimals AS INT
            IF leftType == "I"
                leftWidth := IIF(UnwrapParens(expression:Left) IS SqlAggregateExpressionContext, 10, 11)
            ENDIF
            IF rightType == "I"
                rightWidth := IIF(UnwrapParens(expression:Right) IS SqlAggregateExpressionContext, 10, 11)
            ENDIF
            LOCAL numericWidth := Math.Max(leftWidth, rightWidth) AS INT
            LOCAL numericDecimals := Math.Max(leftDecimals, rightDecimals) AS INT
            IF (leftType != "N" .AND. leftType != "I") .OR. ;
               (rightType != "N" .AND. rightType != "I")
                RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            IF opType == XTokenType.PLUS .OR. opType == XTokenType.MINUS
                numericWidth := Math.Max(leftWidth - leftDecimals, rightWidth - rightDecimals) + numericDecimals + 1
            ELSEIF opType == XTokenType.MULT
                numericWidth := leftWidth + rightWidth
                numericDecimals := Math.Min(10, leftDecimals + rightDecimals)
            ELSEIF opType == XTokenType.DIV
                numericDecimals := Math.Max(4, Math.Max(leftDecimals, rightDecimals))
                numericWidth := Math.Max(numericWidth, leftWidth + numericDecimals + 1)
            ENDIF
            numericWidth := Math.Min(20, Math.Max(numericDecimals + IIF(numericDecimals > 0, 2, 1), numericWidth))
            RETURN SqlFieldDefinition{NULL, "N", numericWidth, numericDecimals, NULL, (LONG)DBFFieldFlags.Nullable}
        ENDIF
        IF (opType == XTokenType.PLUS .OR. opType == XTokenType.MINUS)
            IF (leftType == "D" .AND. rightNumeric) .OR. (leftNumeric .AND. rightType == "D" .AND. opType == XTokenType.PLUS)
                RETURN SqlFieldDefinition{NULL, "D", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF leftType == "D" .AND. rightType == "D" .AND. opType == XTokenType.MINUS
                RETURN SqlFieldDefinition{NULL, "N", 10, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF (leftType == "T" .AND. rightNumeric) .OR. (leftNumeric .AND. rightType == "T" .AND. opType == XTokenType.PLUS)
                RETURN SqlFieldDefinition{NULL, "T", 8, 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ELSEIF (leftType == "T" .OR. rightType == "T") .AND. (leftType == "D" .OR. leftType == "T") .AND. ;
                   (rightType == "D" .OR. rightType == "T") .AND. opType == XTokenType.MINUS
                RETURN SqlFieldDefinition{NULL, "N", 20, 4, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
            LOCAL leftText := leftType == "C" .OR. leftType == "V" .OR. leftType == "M" AS LOGIC
            LOCAL rightText := rightType == "C" .OR. rightType == "V" .OR. rightType == "M" AS LOGIC
            IF leftText .AND. rightText
                IF leftType == "M" .OR. rightType == "M"
                    RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, (LONG)DBFFieldFlags.Nullable}
                ENDIF
                VAR characterLength := (INT)leftDefinition:Width + (INT)rightDefinition:Width
                IF characterLength > 254
                    RETURN SqlFieldDefinition{NULL, "M", 4, 0, NULL, (LONG)DBFFieldFlags.Nullable}
                ENDIF
                LOCAL textType := IIF(leftType == "V" .OR. rightType == "V", "V", "C") AS STRING
                RETURN SqlFieldDefinition{NULL, textType, Math.Max(1, characterLength), 0, NULL, (LONG)DBFFieldFlags.Nullable}
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD InferDerivedTableFieldDefinition(query AS FoxSelectContext, fieldName AS STRING, ;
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
        VAR outputNames := ResolveSelectProjectionNames(query:SelectList, projectionAliases, 0)
        FOR LOCAL i := 0 AS INT TO query:SelectList:Count - 1
            VAR outputName := outputNames[i]
            IF outputName:Equals(fieldName, StringComparison.OrdinalIgnoreCase)
                RETURN InferScalarProjectionFieldDefinition(query:SelectList[i], ;
                    query:TableAliases, query:DerivedTables, subqueryResults, schemaCache)
            ENDIF
        NEXT
        RETURN NULL

    INTERNAL STATIC METHOD TryWidenFieldDefinitions(firstField AS SqlFieldDefinition, secondField AS SqlFieldDefinition, ;
        merged OUT SqlFieldDefinition) AS LOGIC
        merged := NULL
        IF firstField == NULL .OR. secondField == NULL
            RETURN FALSE
        ENDIF
        LOCAL firstCode := FieldTypeCode(firstField) AS STRING
        LOCAL secondCode := FieldTypeCode(secondField) AS STRING
        IF String.IsNullOrEmpty(firstCode) .OR. String.IsNullOrEmpty(secondCode)
            RETURN FALSE
        ENDIF

        LOCAL firstFlags := (LONG)firstField:Flags AS LONG
        LOCAL secondFlags := (LONG)secondField:Flags AS LONG
        LOCAL mergedFlags := firstFlags | (secondFlags & (LONG)DBFFieldFlags.Nullable) AS LONG

        LOCAL firstText := firstCode == "C" .OR. firstCode == "V" .OR. firstCode == "M" AS LOGIC
        LOCAL secondText := secondCode == "C" .OR. secondCode == "V" .OR. secondCode == "M" AS LOGIC
        IF firstText .AND. secondText
            IF firstCode == "M" .OR. secondCode == "M"
                merged := SqlFieldDefinition{firstField:Name, "M", 4, 0, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            LOCAL maxWidth := Math.Max((INT)firstField:Width, (INT)secondField:Width) AS INT
            IF maxWidth > 254
                merged := SqlFieldDefinition{firstField:Name, "M", 4, 0, firstField:Name, mergedFlags}
            ELSE
                LOCAL textType := IIF(firstCode == "V" .OR. secondCode == "V", "V", "C") AS STRING
                merged := SqlFieldDefinition{firstField:Name, textType, Math.Max(1, maxWidth), 0, firstField:Name, mergedFlags}
            ENDIF
            RETURN TRUE
        ENDIF

        LOCAL firstNumeric := IsNumericSqlFieldType(firstCode) AS LOGIC
        LOCAL secondNumeric := IsNumericSqlFieldType(secondCode) AS LOGIC
        IF firstNumeric .AND. secondNumeric
            IF firstCode == "I" .AND. secondCode == "I"
                merged := SqlFieldDefinition{firstField:Name, "I", 4, 0, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            IF firstCode == "Y" .AND. secondCode == "Y"
                merged := SqlFieldDefinition{firstField:Name, "Y", 8, 4, firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            IF (firstCode == "B" .AND. (secondCode == "I" .OR. secondCode == "B")) .OR. ;
               (firstCode == "I" .AND. secondCode == "B")
                merged := SqlFieldDefinition{firstField:Name, "B", 8, Math.Max(firstField:Decimals, secondField:Decimals), firstField:Name, mergedFlags}
                RETURN TRUE
            ENDIF
            LOCAL w1 := IIF(firstCode == "I", 11, IIF(firstCode == "Y", 16, (INT)firstField:Width)) AS INT
            LOCAL d1 := IIF(firstCode == "I", 0, IIF(firstCode == "Y", 4, (INT)firstField:Decimals)) AS INT
            LOCAL w2 := IIF(secondCode == "I", 11, IIF(secondCode == "Y", 16, (INT)secondField:Width)) AS INT
            LOCAL d2 := IIF(secondCode == "I", 0, IIF(secondCode == "Y", 4, (INT)secondField:Decimals)) AS INT
            LOCAL int1 := w1 - IIF(d1 > 0, d1 + 1, 0) AS INT
            LOCAL int2 := w2 - IIF(d2 > 0, d2 + 1, 0) AS INT
            LOCAL mergedDec := Math.Max(d1, d2) AS INT
            LOCAL mergedInt := Math.Max(int1, int2) AS INT
            LOCAL mergedWidth := Math.Min(20, mergedInt + IIF(mergedDec > 0, mergedDec + 1, 0)) AS INT
            mergedWidth := Math.Max(mergedWidth, mergedDec + IIF(mergedDec > 0, 2, 1))
            merged := SqlFieldDefinition{firstField:Name, "N", mergedWidth, mergedDec, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF

        IF (firstCode == "D" .OR. firstCode == "T") .AND. (secondCode == "D" .OR. secondCode == "T")
            LOCAL temporalType := IIF(firstCode == "T" .OR. secondCode == "T", "T", "D") AS STRING
            merged := SqlFieldDefinition{firstField:Name, temporalType, 8, 0, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF

        IF (firstCode == "Q" .OR. firstCode == "W") .AND. (secondCode == "Q" .OR. secondCode == "W")
            IF firstCode == "W" .OR. secondCode == "W"
                merged := SqlFieldDefinition{firstField:Name, "W", 4, 0, firstField:Name, mergedFlags}
            ELSE
                LOCAL maxBin := Math.Max((INT)firstField:Width, (INT)secondField:Width) AS INT
                IF maxBin > 254
                    merged := SqlFieldDefinition{firstField:Name, "W", 4, 0, firstField:Name, mergedFlags}
                ELSE
                    merged := SqlFieldDefinition{firstField:Name, "Q", Math.Max(1, maxBin), 0, firstField:Name, mergedFlags}
                ENDIF
            ENDIF
            RETURN TRUE
        ENDIF

        IF firstCode == secondCode
            merged := SqlFieldDefinition{firstField:Name, firstCode, firstField:Width, firstField:Decimals, firstField:Name, mergedFlags}
            RETURN TRUE
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD FieldTypeCode(fieldInfo AS SqlFieldDefinition) AS STRING
        RETURN IIF(fieldInfo != NULL, fieldInfo:TypeCode, "")

    PRIVATE STATIC METHOD SanitizeProjectionName(rawName AS STRING, maxNameLength AS INT) AS STRING
        LOCAL result := Regex.Replace(rawName, "[^a-zA-Z0-9_]", "_") AS STRING
        IF result:Length > 0 .AND. !Char.IsLetter(result[0]) .AND. result[0] != c'_'
            result := "_" + result
        ENDIF
        IF maxNameLength > 0 .AND. result:Length > maxNameLength
            result := result:Substring(0, maxNameLength)
        ENDIF
        RETURN result

    PRIVATE STATIC METHOD TryGetNamedProjectionBaseName(expr AS SqlExpressionContext, ;
        maxNameLength AS INT, baseName OUT STRING) AS LOGIC
        baseName := NULL
        IF expr IS SqlNameExpressionContext VAR nameCtx .AND. !String.IsNullOrWhiteSpace(nameCtx:Name)
            baseName := SanitizeProjectionName(nameCtx:Name, maxNameLength)
            RETURN !String.IsNullOrEmpty(baseName)
        ELSEIF expr IS SqlAggregateExpressionContext VAR aggregate
            LOCAL functionName AS STRING
            SWITCH aggregate:FunctionToken:Type
            CASE XTokenType.COUNT
            CASE XTokenType.CNT
                functionName := "CNT"
            CASE XTokenType.SUM
                functionName := "SUM"
            CASE XTokenType.AVG
                functionName := "AVG"
            CASE XTokenType.MIN
                functionName := "MIN"
            CASE XTokenType.MAX
                functionName := "MAX"
            OTHERWISE
                functionName := aggregate:FunctionToken:Text:ToUpperInvariant()
            END SWITCH
            IF aggregate:IsStar
                baseName := SanitizeProjectionName(functionName, maxNameLength)
                RETURN TRUE
            ENDIF
            VAR unwrappedArg := UnwrapParens(aggregate:Argument)
            IF unwrappedArg IS SqlNameExpressionContext VAR aggregateName .AND. ;
               !String.IsNullOrWhiteSpace(aggregateName:Name)
                baseName := SanitizeProjectionName(functionName + "_" + aggregateName:Name, maxNameLength)
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD ResolveSelectProjectionNames(expressions AS IList<SqlExpressionContext>, ;
        aliases AS IList<STRING>, maxNameLength := 10 AS INT) AS List<STRING>
        LOCAL count := expressions:Count AS INT
        LOCAL baseNames := STRING[]{count} AS STRING[]
        LOCAL occurrenceCounts := Dictionary<STRING,INT>{StringComparer.OrdinalIgnoreCase} ;
            AS Dictionary<STRING,INT>
        FOR LOCAL i := 0 AS INT TO count - 1
            LOCAL baseName := NULL AS STRING
            IF i < aliases:Count .AND. !String.IsNullOrWhiteSpace(aliases[i])
                baseName := SanitizeProjectionName(aliases[i]:Trim(), maxNameLength)
            ELSEIF TryGetNamedProjectionBaseName(expressions[i], maxNameLength, OUT VAR namedBase)
                baseName := namedBase
            ENDIF
            IF !String.IsNullOrEmpty(baseName)
                baseNames[i + 1] := baseName
                IF occurrenceCounts:TryGetValue(baseName, OUT VAR occurrenceCount)
                    occurrenceCounts[baseName] := occurrenceCount + 1
                ELSE
                    occurrenceCounts[baseName] := 1
                ENDIF
            ENDIF
        NEXT

        // Reserve unique names first so a generated duplicate suffix cannot
        // collide with a separate projection that already has that name.
        LOCAL usedNames := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
        LOCAL reservedForUnnamed := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
        FOR LOCAL i := 1 AS INT TO count
            VAR baseName := baseNames[i]
            IF baseName == NULL
                LOOP
            ENDIF
            reservedForUnnamed:Add(baseName)
            IF occurrenceCounts[baseName] == 1
                usedNames:Add(baseName)
            ENDIF
        NEXT

        LOCAL duplicateOrdinals := Dictionary<STRING,INT>{StringComparer.OrdinalIgnoreCase} ;
            AS Dictionary<STRING,INT>
        LOCAL resolved := STRING[]{count} AS STRING[]
        FOR LOCAL i := 1 AS INT TO count
            VAR baseName := baseNames[i]
            IF baseName == NULL
                LOOP
            ENDIF
            IF occurrenceCounts[baseName] == 1
                resolved[i] := baseName
                LOOP
            ENDIF
            duplicateOrdinals:TryGetValue(baseName, OUT VAR ordinal)
            LOCAL candidate := SelectDuplicateProjectionName(baseName, ordinal, maxNameLength) AS STRING
            DO WHILE usedNames:Contains(candidate)
                ordinal++
                candidate := SelectDuplicateProjectionName(baseName, ordinal, maxNameLength)
            ENDDO
            duplicateOrdinals[baseName] := ordinal + 1
            usedNames:Add(candidate)
            reservedForUnnamed:Add(candidate)
            resolved[i] := candidate
        NEXT

        // Assign sequential VFP EXP_1/EXP_2 names to unnamed expressions, skipping
        // any name already claimed by explicit aliases or deduplicated columns.
        LOCAL unnamedOrdinal := 1 AS INT
        LOCAL result := List<STRING>{count} AS List<STRING>
        FOR LOCAL i := 1 AS INT TO count
            IF resolved[i] != NULL
                result:Add(resolved[i])
                LOOP
            ENDIF
            LOCAL candidate := "EXP_" + unnamedOrdinal:ToString() AS STRING
            DO WHILE reservedForUnnamed:Contains(candidate) .OR. usedNames:Contains(candidate)
                unnamedOrdinal++
                candidate := "EXP_" + unnamedOrdinal:ToString()
            ENDDO
            unnamedOrdinal++
            usedNames:Add(candidate)
            reservedForUnnamed:Add(candidate)
            result:Add(candidate)
        NEXT
        RETURN result

    PRIVATE STATIC METHOD SelectDuplicateProjectionName(baseName AS STRING, ordinal AS INT, ;
        maxNameLength := 10 AS INT) AS STRING
        LOCAL suffixLetters := "ABCDEFGHIJKLMNOPQRSTUVWXYZ" AS STRING
        LOCAL value := ordinal AS INT
        LOCAL alphaSuffix := "" AS STRING
        DO WHILE value >= 0
            VAR remainder := value % 26
            alphaSuffix := suffixLetters:Substring(remainder, 1) + alphaSuffix
            value := (INT)(value / 26) - 1
        ENDDO
        VAR suffix := "_" + alphaSuffix
        IF maxNameLength <= 0
            RETURN baseName + suffix
        ENDIF
        VAR prefixLength := Math.Max(0, maxNameLength - suffix:Length)
        RETURN baseName:Substring(0, Math.Min(baseName:Length, prefixLength)) + suffix

    INTERNAL STATIC METHOD ResolveCreateViewFieldNames(context AS FoxSelectContext) AS List<STRING>
        LOCAL fields := List<STRING>{} AS List<STRING>
        IF context == NULL
            RETURN fields
        ENDIF
        IF !ContainsWildcardSelection(context:SelectList)
            IF context:FieldSelectionList != NULL
                VAR expressions := List<SqlExpressionContext>{context:FieldSelectionList:Count}
                VAR aliases := List<STRING>{context:FieldSelectionList:Count}
                FOREACH VAR selection IN context:FieldSelectionList
                    expressions:Add(selection:Expression)
                    aliases:Add(selection:Alias)
                NEXT
                RETURN ResolveSelectProjectionNames(expressions, aliases, 0)
            ENDIF
            RETURN fields
        ENDIF

        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR derivedScope := SqlDerivedTableScope{context}
        VAR sourceWorkAreaScope := SqlSourceWorkAreaScope{context}
        VAR openedTables := List<IRdd>{}
        LOCAL statementFailure := NULL AS Exception
        TRY
            derivedScope:Materialize("CVDT", TRUE)
            sourceWorkAreaScope:OpenDuplicateSources()
            VAR tableNames := List<STRING>{context:TableList:Count}
            FOREACH VAR tableName IN context:TableList
                IF !Used(tableName)
                    IF !SqlDatabaseAdapter.OpenTable(tableName, TRUE, OUT VAR openedAlias, OUT VAR owned)
                        THROW Error{"Could not open CREATE VIEW source table: " + tableName}
                    ENDIF
                    IF owned
                        openedTables:Add(SqlWorkarea.GetRddRequired(openedAlias, "view source"))
                    ENDIF
                    tableNames:Add(openedAlias)
                ELSE
                    tableNames:Add(tableName)
                ENDIF
            NEXT

            VAR schemaCache := Dictionary<STRING, SqlFieldDefinition[]>{StringComparer.OrdinalIgnoreCase}
            VAR projections := ExpandSelectWildcards(context, tableNames, schemaCache)
            VAR expressions := List<SqlExpressionContext>{projections:Count}
            VAR aliases := List<STRING>{projections:Count}
            FOREACH VAR projection IN projections
                expressions:Add(projection:Expression)
                aliases:Add(projection:Alias)
            NEXT
            RETURN ResolveSelectProjectionNames(expressions, aliases)
        CATCH failure AS Exception
            statementFailure := failure
            THROW
        FINALLY
            ReleaseSqlSources(statementFailure, sourceWorkAreaScope, derivedScope, areaScope, TRUE, NULL, openedTables)
        END TRY
END CLASS

END NAMESPACE
