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
        indexOnly AS LOGIC, allowCrossTableOr AS LOGIC, predicate := NULL AS SqlExpressionPlan) AS QueryOptimizationPlan

        VAR plan := QueryOptimizationPlan{}
        IF query != NULL
            VAR groupedConjuncts := Dictionary<STRING, List<SqlExpressionContext>>{StringComparer.OrdinalIgnoreCase}
            LOCAL disjunctions := NULL AS List<SqlExpressionContext>
            IF allowCrossTableOr
                disjunctions := List<SqlExpressionContext>{}
            ENDIF
            CollectTableConjuncts(query, tableAliases, groupedConjuncts, disjunctions)
            FOREACH VAR entry IN groupedConjuncts
                IF !tableRecordCounts:TryGetValue(entry:Key, OUT VAR recordCount)
                    LOOP
                ENDIF
                LOCAL candidateBitmap := NULL AS RecordBitmap
                IF predicate != NULL .AND. entry:Value:Count > 1
                    candidateBitmap := SqlEngine.JoinRangeBitmap(query, predicate, tableAliases, entry:Key, recordCount, entry:Value)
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

    INTERNAL STATIC METHOD TryBuildIndependentOrBitmaps(expression AS SqlExpressionContext, ;
        aliases AS IDictionary<STRING, STRING>, leftTable AS STRING, rightTable AS STRING, ;
        leftCount AS LONG, rightCount AS LONG, leftBitmap OUT RecordBitmap, rightBitmap OUT RecordBitmap) AS LOGIC
        leftBitmap := NULL
        rightBitmap := NULL
        IF !(UnwrapParentheses(expression) IS SqlLogicExpressionContext VAR disjunction) .OR. ;
           disjunction:Op:Type != XTokenType.OR
            RETURN FALSE
        ENDIF

        VAR firstArm := disjunction:Left
        VAR secondArm := disjunction:Right
        VAR firstDependencies := GetEffectiveTableDependencies(firstArm, aliases)
        VAR secondDependencies := GetEffectiveTableDependencies(secondArm, aliases)
        IF firstDependencies:Count != 1 .OR. secondDependencies:Count != 1
            RETURN FALSE
        ENDIF
        IF String.Equals(firstDependencies[0], rightTable, StringComparison.OrdinalIgnoreCase)
            firstArm := disjunction:Right
            secondArm := disjunction:Left
            VAR savedDependencies := firstDependencies
            firstDependencies := secondDependencies
            secondDependencies := savedDependencies
        ENDIF
        IF !String.Equals(firstDependencies[0], leftTable, StringComparison.OrdinalIgnoreCase) .OR. ;
           !String.Equals(secondDependencies[0], rightTable, StringComparison.OrdinalIgnoreCase)
            RETURN FALSE
        ENDIF

        leftBitmap := TryEvaluateExpression(firstArm, leftCount, aliases, TRUE, leftTable, OUT VAR _, OUT VAR _)
        rightBitmap := TryEvaluateExpression(secondArm, rightCount, aliases, TRUE, rightTable, OUT VAR _, OUT VAR _)
        IF leftBitmap == NULL .OR. rightBitmap == NULL
            RETURN FALSE
        ENDIF
        VAR leftMatches := leftBitmap:CountMatches()
        VAR rightMatches := rightBitmap:CountMatches()
        VAR candidatePairs := (DECIMAL)leftMatches * rightCount + (DECIMAL)(leftCount - leftMatches) * rightMatches
        RETURN candidatePairs * 2 <= (DECIMAL)leftCount * rightCount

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
        disjunctions := NULL AS List<SqlExpressionContext>) AS VOID

        // Parentheses do not change which table domains a safe candidate can constrain.
        IF expression IS SqlParenExpressionContext VAR parenExpr
            CollectTableConjuncts(parenExpr:Expr, tableAliases, groupedConjuncts, disjunctions)
            RETURN
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr .AND. logicExpr:Op:Type == XTokenType.AND
            // Always split AND trees so interleaved single-table conjuncts on the same
            // table (e.g. a.X >= 10 AND b.Y = 1 AND a.X <= 20) can be grouped and
            // collapsed into a single bounded range scan.
            CollectTableConjuncts(logicExpr:Left, tableAliases, groupedConjuncts, disjunctions)
            CollectTableConjuncts(logicExpr:Right, tableAliases, groupedConjuncts, disjunctions)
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
