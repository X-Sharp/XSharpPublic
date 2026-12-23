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
            structure := SqlCursorSchema.Read(SqlWorkarea.GetRddRequired(tableName, "schema inspection"))
            schemaCache[tableName] := structure
        ENDIF
        RETURN structure

    PRIVATE STATIC METHOD PrepareSelectProjections(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        fieldList OUT SqlFieldDefinition[], subqueryResults AS SqlSubqueryResultStore, ;
        effectiveAliases AS SqlAliasScope, projectionRefresh AS LOGIC[], ;
        nullExtendedTables AS Dictionary<STRING,LOGIC>) AS List<SqlSelectProjection>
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
            IF String.IsNullOrWhiteSpace(longAlias) .AND. projection:FieldDefinition != NULL .AND. ;
               !String.IsNullOrWhiteSpace(projection:FieldDefinition:Alias) .AND. ;
               !String.Equals(projection:FieldDefinition:Alias, projection:FieldDefinition:Alias:Trim(), StringComparison.Ordinal)
                // Wildcard expressions already use the field alias. Only explicit aliases trim whitespace.
                longAlias := projection:FieldDefinition:Alias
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

        FOR LOCAL projectionIndex := 0 AS INT TO projections:Count - 1
            VAR projection := projections[projectionIndex]
            VAR expression := projection:Expression
            projection:OutputName := outputNames[projectionIndex]
            projection:LongOutputName := longOutputNames[projectionIndex]
            VAR expressionFacts := SqlExpressionAnalysis.Analyze(expression)
            IF !expressionFacts:ContainsSubquery
                projection:ResolvedExpression := expression:ToResolvedString(effectiveAliases)
            ENDIF

            LOCAL fieldInfo := projection:FieldDefinition AS SqlFieldDefinition
            LOCAL sourceTable := NULL AS STRING
            IF fieldInfo == NULL
                fieldInfo := ResolveSourceFieldDefinition(expression, schemaCache, effectiveAliases, OUT sourceTable)
            ENDIF
            IF fieldInfo == NULL
                fieldInfo := InferScalarProjectionFieldDefinition(expression, effectiveAliases, ;
                    selectCtx:DerivedTables, subqueryResults, schemaCache)
            ENDIF
            projection:FieldDefinition := fieldInfo

            LOCAL projectionNullable AS LOGIC
            IF sourceTable != NULL .AND. fieldInfo != NULL .AND. expression IS SqlNameExpressionContext
                projectionNullable := nullExtendedTables?:ContainsKey(sourceTable) == TRUE .OR. fieldInfo:Flags:HasFlag(DBFFieldFlags.Nullable)
            ELSE
                projectionNullable := IsSelectProjectionNullable(expression, effectiveAliases, nullExtendedTables)
            ENDIF
            projection:IsNullable := projectionNullable
            IF fieldInfo == NULL
                VAR unwrapped := SqlExpressionContext.Unwrap(expression)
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
        aggregateMode AS LOGIC, context AS SqlExpressionEvaluationContext) AS VOID
        IF aggregateMode
            RETURN
        ENDIF
        FOREACH VAR projection IN projections
            projection:Evaluator := SqlExpressionExecutor.CompileValue(projection:Expression, context)
        NEXT
        RETURN
END CLASS

END NAMESPACE
