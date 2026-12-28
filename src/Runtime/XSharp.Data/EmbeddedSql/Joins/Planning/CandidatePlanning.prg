//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlJoinCandidates
    INTERNAL STATIC METHOD CanFilterJoinSources(query AS FoxSelectContext) AS LOGIC
        IF !RuntimeState.Optimize .OR. SetDeleted() .OR. query:TopExpression != NULL .OR. !String.IsNullOrEmpty(query:TopCount)
            RETURN FALSE
        ENDIF
        FOREACH VAR joinContext IN query:Joins
            IF joinContext:Kind != FoxSelectJoinKind.Inner .AND. !joinContext:IsCommaSource
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD StableJoinSources(query AS FoxSelectContext) AS LOGIC
        IF DbTransactionManager.CurrentLevel > 0
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN query:TableList
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !SqlSourceStability.IsStableProbeSource(rdd)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    INTERNAL STATIC METHOD CanFilterStableJoinSources(query AS FoxSelectContext) AS LOGIC
        RETURN CanFilterJoinSources(query) .AND. StableJoinSources(query)

    INTERNAL STATIC METHOD CanPruneCrossTableOr(selectCtx AS FoxSelectContext, ;
        plan := NULL AS SqlSelectWherePlan) AS LOGIC
        RETURN !selectCtx:HasNestedJoinGroups .AND. !SqlEngine.HasOuterJoin(selectCtx) .AND. ;
            SqlQueryFacts.HasStableJoinExpressions(selectCtx, plan)

    // A prior outer join can turn even a non-nullable key into UNKNOWN. Correlated
    // subqueries are refreshed before short-circuit evaluation of the predicate.
    INTERNAL STATIC METHOD JoinCandidate(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        nullableInputs AS LOGIC) AS SqlExpressionContext
        VAR candidate := SqlExpressionSafety.CandidatePredicate(expression, scope:AliasScope)
        IF candidate != NULL .AND. candidate != expression .AND. ;
           (nullableInputs .OR. SqlSubqueryAnalysis.HasCorrelatedInSubquery(expression, scope))
            RETURN NULL
        ENDIF
        RETURN candidate

    INTERNAL STATIC METHOD HasRightOrFullJoin(selectCtx AS FoxSelectContext) AS LOGIC
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Right .OR. joinContext:Kind == FoxSelectJoinKind.Full
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL STATIC METHOD CollectJoinWhereBitmaps(selectCtx AS FoxSelectContext, ;
        physicalRecordOrder AS LOGIC, childScope AS SqlCorrelationScope, whereKeys OUT SqlExpressionContext, ;
        adaptive := FALSE AS LOGIC) AS Dictionary<STRING, RecordBitmap>
        whereKeys := NULL
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. childScope:HasVolatileExpressions .OR. ;
           (physicalRecordOrder .AND. !RuntimeState.Optimize) .OR. ;
           (selectCtx:WhereClause == NULL .AND. !(adaptive .AND. QueryOptimizer.HasJoinRestriction(selectCtx))) .OR. ;
           selectCtx:HasNestedJoinGroups .OR. HasRightOrFullJoin(selectCtx) .OR. ;
           !SqlJoinEligibility.HasSafeJoinPredicates(selectCtx, childScope:AliasScope, FALSE, SqlPredicateUse.Candidate)
            RETURN NULL
        ENDIF
        VAR hasOuter := SqlEngine.HasOuterJoin(selectCtx)
        VAR candidate := IIF(physicalRecordOrder, selectCtx:WhereClause, ;
            JoinCandidate(selectCtx:WhereClause, childScope, hasOuter))
        IF !hasOuter
            whereKeys := candidate
        ENDIF
        IF candidate == NULL .AND. !adaptive
            RETURN NULL
        ENDIF
        VAR tableRecordCounts := SqlWorkarea.CollectTableRecordCounts(selectCtx:TableList, TRUE)
        IF tableRecordCounts == NULL
            RETURN NULL
        ENDIF
        // Physical probes include deleted records. Restore visibility before collecting matches.
        VAR hideDeleted := physicalRecordOrder .AND. adaptive .AND. SetDeleted()
        LOCAL bitmaps AS Dictionary<STRING, RecordBitmap>
        TRY
            IF hideDeleted
                SetDeleted(FALSE)
            ENDIF
            bitmaps := SqlCandidateBitmaps.Prepare(candidate, childScope:AliasScope, tableRecordCounts, ;
                !physicalRecordOrder .AND. CanPruneCrossTableOr(selectCtx), NULL, IIF(adaptive, selectCtx, NULL))
        FINALLY
            IF hideDeleted
                SetDeleted(TRUE)
            ENDIF
        END TRY
        RETURN IIF(bitmaps:Count > 0, bitmaps, NULL)

    // Probe the larger input before the first physical join expands either side into tuples.
    INTERNAL STATIC METHOD ProbePhysicalJoinSources(query AS FoxSelectContext, rdds AS IRdd[], scope AS SqlAliasScope, ;
        bitmaps AS Dictionary<STRING, RecordBitmap>, records AS List<LONG>[]) AS VOID
        VAR left := SqlCandidateBitmaps.ForTable(bitmaps, query:TableList[0])
        VAR right := SqlCandidateBitmaps.ForTable(bitmaps, query:TableList[1])
        VAR leftCount := left?:CountMatches() ?? (LONG)rdds[1]:RecCount
        VAR rightCount := right?:CountMatches() ?? (LONG)rdds[2]:RecCount
        VAR large := IIF(leftCount > rightCount, 1, 2)
        VAR small := IIF(large == 1, 2, 1)
        VAR count := Math.Max(leftCount, rightCount)
        IF !SqlKeyProbe.CanProbe(rdds[large], count, Math.Min(leftCount, rightCount))
            RETURN
        ENDIF
        VAR table := query:TableList[small - 1]
        records[small] := SqlCandidateRecords.Collect(table, IIF(small == 1, left, right), TRUE)
        VAR input := SqlJoinLookupInput{query:Joins[0]:OnClause, query:WhereClause, query:TableAliases, ;
            <STRING>{query:TableList[large - 1]}, table}
        USING VAR lookup := SqlJoinLookupPlanner.TryCreateJoinHashLookup(input, records[small])
        IF lookup?:SingleKey != NULL
            records[large] := SqlJoinLookupPlanner.TryFilterJoinKeys(scope, lookup, rdds[large], rdds[small], count, IIF(large == 1, left, right))
        ENDIF
        RETURN
END CLASS

END NAMESPACE
