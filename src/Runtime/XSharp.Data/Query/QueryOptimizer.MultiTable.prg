//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Parsers
USING XSharp.Data
USING XSharp.Data.Sql
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer
    /// <summary>
    /// Builds per-table candidate bitmaps from safe predicates in a multi-table WHERE expression.
    /// The caller must still evaluate the complete expression for every remaining row combination.
    /// </summary>
    PUBLIC STATIC METHOD OptimizeMultiTableQuery(query AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, ;
        tableRecordCounts AS Dictionary<STRING, LONG>, ;
        indexOnly := FALSE AS LOGIC) AS QueryOptimizationPlan

        RETURN OptimizeMultiTableQuery(query, tableAliases, tableRecordCounts, indexOnly, FALSE)

    INTERNAL STATIC METHOD OptimizeMultiTableQuery(query AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableRecordCounts AS Dictionary<STRING, LONG>, ;
        indexOnly AS LOGIC, allowCrossTableOr AS LOGIC, predicate := NULL AS SqlExpressionPlan, ;
        joinQuery := NULL AS FoxSelectContext) AS QueryOptimizationPlan

        VAR plan := QueryOptimizationPlan{}
        IF query != NULL .OR. joinQuery != NULL
            VAR groupedConjuncts := Dictionary<STRING, List<SqlExpressionContext>>{StringComparer.OrdinalIgnoreCase}
            LOCAL disjunctions := NULL AS List<SqlExpressionContext>
            IF allowCrossTableOr
                disjunctions := List<SqlExpressionContext>{}
            ENDIF
            IF query != NULL
                CollectTableConjuncts(query, tableAliases, groupedConjuncts, disjunctions)
            ENDIF
            IF joinQuery != NULL
                FOREACH VAR joinContext IN joinQuery:Joins
                    IF joinContext:OnClause != NULL
                        CollectTableConjuncts(joinContext:OnClause, tableAliases, groupedConjuncts, NULL, TRUE)
                    ENDIF
                NEXT
            ENDIF
            FOREACH VAR entry IN groupedConjuncts
                IF !tableRecordCounts:TryGetValue(entry:Key, OUT VAR recordCount)
                    LOOP
                ENDIF
                LOCAL candidateBitmap := NULL AS RecordBitmap
                IF predicate != NULL .OR. joinQuery != NULL
                    candidateBitmap := SqlEngine.AdaptiveCandidates(query, predicate, tableAliases, ;
                        SqlWorkarea.TryGetRdd(entry:Key), recordCount, entry:Value)
                ENDIF
                candidateBitmap ??= TryEvaluateConjunction(entry:Value, recordCount, tableAliases, indexOnly, entry:Key, OUT VAR _, OUT VAR _)
                IF candidateBitmap == NULL
                    LOOP
                ENDIF
                plan:CandidateBitmaps[entry:Key] := candidateBitmap
            NEXT
            IF disjunctions != NULL
                LOCAL applied := FALSE AS LOGIC
                FOREACH VAR disjunction IN disjunctions
                    IF AddDisjunctionCandidates(disjunction, tableAliases, tableRecordCounts, plan)
                        applied := TRUE
                    ENDIF
                NEXT
                IF applied
                    System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.CrossTableOrCandidatePlans)
                ENDIF
            ENDIF
        ENDIF
        RETURN plan

    INTERNAL STATIC METHOD TryBuildIndependentOrBitmaps(disjunction AS SqlLogicExpressionContext, ;
        aliases AS SqlAliasScope, leftTable AS STRING, rightTable AS STRING, leftCount AS LONG, rightCount AS LONG, ;
        requireExact AS LOGIC, leftBitmap OUT RecordBitmap, rightBitmap OUT RecordBitmap) AS LOGIC
        leftBitmap := NULL
        rightBitmap := NULL
        // A single-table OR has already been considered by the ordinary bitmap plan.
        VAR first := GetEffectiveTableDependencies(disjunction:Left, aliases)
        VAR second := GetEffectiveTableDependencies(disjunction:Right, aliases)
        IF first:Count == 1 .AND. second:Count == 1
            IF String.Equals(first[0], second[0], StringComparison.OrdinalIgnoreCase)
                RETURN FALSE
            ENDIF
        ELSE
            requireExact := TRUE
        ENDIF
        IF requireExact .AND. !RuntimeState.Optimize
            RETURN FALSE
        ENDIF
        VAR arms := List<SqlExpressionContext>{}
        FlattenLogicalTerms(disjunction, XTokenType.OR, arms)
        FOREACH VAR arm IN arms
            VAR dependencies := GetEffectiveTableDependencies(arm, aliases)
            IF dependencies:Count != 1
                RETURN FALSE
            ENDIF
            VAR table := dependencies[0]
            VAR left := String.Equals(table, leftTable, StringComparison.OrdinalIgnoreCase)
            IF !left .AND. !String.Equals(table, rightTable, StringComparison.OrdinalIgnoreCase)
                RETURN FALSE
            ENDIF
            // IS NULL can be exact from metadata alone, even for a memo whose value could fail to load.
            IF requireExact .AND. (arm IS SqlIsNullExpressionContext .OR. arm IS SqlLogicExpressionContext) .AND. ;
               !SqlEngine.IsSafeEarlyExitPredicate(arm, aliases)
                RETURN FALSE
            ENDIF
            VAR bitmap := TryEvaluateExpression(arm, IIF(left, leftCount, rightCount), aliases, TRUE, table, OUT VAR exact, OUT VAR _)
            IF bitmap == NULL .OR. (requireExact .AND. !exact)
                RETURN FALSE
            ENDIF
            VAR combined := IIF(left, leftBitmap, rightBitmap)
            IF combined != NULL
                combined:Or(bitmap)
            ELSEIF left
                leftBitmap := bitmap
            ELSE
                rightBitmap := bitmap
            ENDIF
        NEXT
        RETURN leftBitmap != NULL .AND. rightBitmap != NULL

    PRIVATE STATIC METHOD AddDisjunctionCandidates(disjunction AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, tableRecordCounts AS Dictionary<STRING, LONG>, ;
        plan AS QueryOptimizationPlan) AS LOGIC
        VAR arms := List<SqlExpressionContext>{}
        FlattenLogicalTerms(disjunction, XTokenType.OR, arms)
        VAR armConjuncts := List<Dictionary<STRING, List<SqlExpressionContext>>>{arms:Count}
        VAR sharedTables := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR arm IN arms
            VAR grouped := Dictionary<STRING, List<SqlExpressionContext>>{StringComparer.OrdinalIgnoreCase}
            CollectTableConjuncts(arm, tableAliases, grouped)
            IF armConjuncts:Count == 0
                sharedTables:UnionWith(grouped:Keys)
            ELSE
                sharedTables:IntersectWith(grouped:Keys)
            ENDIF
            IF sharedTables:Count == 0
                RETURN FALSE
            ENDIF
            armConjuncts:Add(grouped)
        NEXT

        LOCAL applied := FALSE AS LOGIC
        FOREACH VAR tableName IN sharedTables
            IF !tableRecordCounts:TryGetValue(tableName, OUT VAR recordCount)
                LOOP
            ENDIF
            LOCAL unionBitmap := NULL AS RecordBitmap
            FOREACH VAR grouped IN armConjuncts
                // Each arm needs an indexed restriction in this record domain.
                VAR bitmap := TryEvaluateConjunction(grouped[tableName], recordCount, tableAliases, TRUE, tableName, OUT VAR _, OUT VAR _)
                IF bitmap == NULL
                    unionBitmap := NULL
                    EXIT
                ENDIF
                IF unionBitmap == NULL
                    unionBitmap := bitmap
                ELSE
                    unionBitmap:Or(bitmap)
                ENDIF
                IF unionBitmap:IsAllMatch()
                    EXIT
                ENDIF
            NEXT
            IF unionBitmap == NULL .OR. unionBitmap:IsAllMatch()
                LOOP
            ENDIF
            IF plan:CandidateBitmaps:TryGetValue(tableName, OUT VAR existingBitmap)
                existingBitmap:And(unionBitmap)
            ELSE
                plan:CandidateBitmaps[tableName] := unionBitmap
            ENDIF
            applied := TRUE
        NEXT
        RETURN applied

    PRIVATE STATIC METHOD CollectTableConjuncts(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, ;
        groupedConjuncts AS Dictionary<STRING, List<SqlExpressionContext>>, ;
        disjunctions := NULL AS List<SqlExpressionContext>, fromJoin := FALSE AS LOGIC) AS VOID

        // Parentheses do not change which table domains a safe candidate can constrain.
        expression := UnwrapParentheses(expression)

        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            // Always split AND trees so interleaved single-table conjuncts on the same
            // table (e.g. a.X >= 10 AND b.Y = 1 AND a.X <= 20) can be grouped and
            // collapsed into a single bounded range scan.
            CollectTableConjuncts(logicExpr:Left, tableAliases, groupedConjuncts, disjunctions, fromJoin)
            CollectTableConjuncts(logicExpr:Right, tableAliases, groupedConjuncts, disjunctions, fromJoin)
            RETURN
        ENDIF

        IF fromJoin .AND. !IsJoinRestriction(expression)
            RETURN
        ENDIF

        IF disjunctions != NULL .AND. expression IS SqlLogicExpressionContext VAR disjunction .AND. ;
           disjunction:Op:Type == XTokenType.OR .AND. GetEffectiveTableDependencies(disjunction, tableAliases):Count > 1
            disjunctions:Add(disjunction)
            RETURN
        ENDIF

        IF !IsOptimizable(expression, tableAliases)
            RETURN
        ENDIF

        VAR dependencies := GetEffectiveTableDependencies(expression, tableAliases)
        IF dependencies:Count != 1
            RETURN
        ENDIF

        LOCAL tableName := dependencies[0] AS STRING
        IF !groupedConjuncts:TryGetValue(tableName, OUT VAR list)
            list := List<SqlExpressionContext>{}
            groupedConjuncts[tableName] := list
        ENDIF
        list:Add(expression)
        RETURN

    INTERNAL STATIC METHOD HasJoinRestriction(query AS FoxSelectContext) AS LOGIC
        FOREACH VAR joinContext IN query:Joins
            IF joinContext:OnClause != NULL .AND. IsJoinRestriction(UnwrapParentheses(joinContext:OnClause))
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD IsJoinRestriction(expression AS SqlExpressionContext) AS LOGIC
        IF expression IS SqlLogicExpressionContext VAR pair .AND. pair:Op:Type == XTokenType.AND
            RETURN IsJoinRestriction(UnwrapParentheses(pair:Left)) .OR. IsJoinRestriction(UnwrapParentheses(pair:Right))
        ENDIF
        RETURN expression IS SqlCompareExpressionContext VAR cmp .AND. ;
            (cmp:Op:Type == XTokenType.EQ .OR. cmp:Op:Type == XTokenType.EEQ .OR. IsRangeOperator(cmp:Op:Type)) .AND. ;
            ((UnwrapParentheses(cmp:Left) IS SqlNameExpressionContext .AND. IsIndexLiteral(cmp:Right)) .OR. ;
             (UnwrapParentheses(cmp:Right) IS SqlNameExpressionContext .AND. IsIndexLiteral(cmp:Left)))

    PRIVATE STATIC METHOD GetEffectiveTableDependencies(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>) AS IList<STRING>
        VAR result := List<STRING>{}
        CollectEffectiveTableDependencies(expression, tableAliases, result)
        RETURN result

    PRIVATE STATIC METHOD CollectEffectiveTableDependencies(expression AS SqlExpressionContext, ;
        tableAliases AS IDictionary<STRING, STRING>, result AS List<STRING>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpr
            IF nameExpr:IsMemoryVariable(tableAliases)
                RETURN
            ENDIF
            FOREACH VAR dep IN nameExpr:GetTableDependencies(tableAliases)
                IF !result:Contains(dep)
                    result:Add(dep)
                ENDIF
            NEXT
            RETURN
        ENDIF
        expression:ForEachChild({ child => CollectEffectiveTableDependencies(child, tableAliases, result) })
        RETURN

END CLASS

END NAMESPACE
