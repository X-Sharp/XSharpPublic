//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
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

    PRIVATE STATIC METHOD PrepareMultiTableWhereCandidates(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        wherePlan AS SqlSelectWherePlan, hasOuterJoin AS LOGIC, ;
        outerJoinState AS SqlOuterJoinRuntimeState, ;
        aliasScope AS SqlAliasScope) AS SqlMultiTableWhereCandidates
        IF !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. tableNames == NULL .OR. tableNames:Count <= 1 .OR. ;
           wherePlan:NeedsPerRowSubqueryRefresh .OR. hasOuterJoin .OR. ;
           (outerJoinState != NULL .AND. outerJoinState:OuterJoinRows != NULL)
            RETURN NULL
        ENDIF

        IF (wherePlan:HasWhereClause .AND. wherePlan:CandidateClause == NULL) .OR. ;
           !HasSafeJoinPredicates(selectCtx, aliasScope, FALSE, SqlPredicateUse.Candidate)
            RETURN NULL
        ENDIF
        VAR hasOn := tableNames:Count == 2 .AND. QueryOptimizer.HasJoinRestriction(selectCtx)
        IF !wherePlan:HasWhereClause .AND. !hasOn
            RETURN NULL
        ENDIF
        VAR stable := CanPruneCrossTableOr(selectCtx, wherePlan)
        VAR adaptive := stable .AND. wherePlan:CandidateClause == selectCtx:WhereClause .AND. ;
            tableNames:Count == 2 .AND. CanFilterJoinSources(selectCtx) .AND. aliasScope:Parent == NULL
        VAR includeOn := hasOn .AND. adaptive .AND. StableJoinSources(selectCtx) .AND. ;
            HasSafeJoinPredicates(selectCtx, aliasScope, FALSE)
        IF !wherePlan:HasWhereClause .AND. !includeOn
            RETURN NULL
        ENDIF
        VAR bitmaps := JoinBitmaps(wherePlan:CandidateClause, aliasScope, SqlWorkarea.CollectTableRecordCounts(tableNames), ;
            stable, IIF(adaptive, wherePlan:ThreeValueWhere, NULL), IIF(includeOn, selectCtx, NULL))
        // An independent OR can still supply restrictions when this map is empty.
        RETURN SqlMultiTableWhereCandidates{bitmaps}

    // SQL owns this plan. Keep public optimizer results intact and prune only after OR composition.
    PRIVATE STATIC METHOD JoinBitmaps(candidate AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>, ;
        counts AS Dictionary<STRING,LONG>, allowOr AS LOGIC, predicate AS SqlExpressionPlan, ;
        query := NULL AS FoxSelectContext) AS Dictionary<STRING, RecordBitmap>
        VAR plan := QueryOptimizer.OptimizeMultiTableQuery(candidate, aliases, counts, TRUE, allowOr, predicate, query)
        VAR bitmaps := plan:CandidateBitmaps
        FOREACH VAR entry IN counts
            IF bitmaps:TryGetValue(entry:Key, OUT VAR bitmap) .AND. bitmap:IsAllMatch()
                bitmaps:Remove(entry:Key)
            ENDIF
        NEXT
        RETURN bitmaps

    // Discarding a pair must not suppress a failure in a surrounding AND, even when the OR is UNKNOWN.
    PRIVATE STATIC METHOD IndependentOr(expression AS SqlExpressionContext, aliases AS SqlAliasScope) AS SqlLogicExpressionContext
        IF !(SqlExpressionContext.Unwrap(expression) IS SqlLogicExpressionContext VAR pair)
            RETURN NULL
        ENDIF
        IF pair:Op:Type == XTokenType.OR
            RETURN pair
        ENDIF
        IF pair:Op:Type == XTokenType.AND
            VAR left := IndependentOr(pair:Left, aliases)
            IF left != NULL
                RETURN IIF(SqlExpressionSafety.IsSafeEarlyExitPredicate(pair:Right, aliases), left, NULL)
            ENDIF
            VAR right := IndependentOr(pair:Right, aliases)
            IF right != NULL .AND. SqlExpressionSafety.IsSafeEarlyExitPredicate(pair:Left, aliases)
                RETURN right
            ENDIF
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD TryBuildIndependentOrBitmaps(disjunction AS SqlLogicExpressionContext, ;
        aliases AS SqlAliasScope, leftTable AS STRING, rightTable AS STRING, leftCount AS LONG, rightCount AS LONG, ;
        requireExact AS LOGIC, leftBitmap OUT RecordBitmap, rightBitmap OUT RecordBitmap) AS LOGIC
        leftBitmap := NULL
        rightBitmap := NULL
        // A single-table OR has already been considered by the ordinary bitmap plan.
        VAR first := SqlAliasScope.GetEffectiveTableDependencies(disjunction:Left, aliases)
        VAR second := SqlAliasScope.GetEffectiveTableDependencies(disjunction:Right, aliases)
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
        QueryOptimizer.FlattenLogicalTerms(disjunction, XTokenType.OR, arms)
        FOREACH VAR arm IN arms
            VAR dependencies := SqlAliasScope.GetEffectiveTableDependencies(arm, aliases)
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
               !SqlExpressionSafety.IsSafeEarlyExitPredicate(arm, aliases)
                RETURN FALSE
            ENDIF
            VAR bitmap := QueryOptimizer.TryEvaluateExpression(arm, IIF(left, leftCount, rightCount), aliases, TRUE, table, OUT VAR exact, OUT VAR _)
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

    INTERNAL STATIC METHOD TryBuildIndependentOrRows(selectCtx AS FoxSelectContext, tableNames AS IList<STRING>, ;
        aliases AS IDictionary<STRING,STRING>, plan AS SqlSelectWherePlan, candidates AS SqlMultiTableWhereCandidates, ;
        rowSource OUT ISqlSelectRowSource) AS LOGIC
        rowSource := NULL
        IF tableNames:Count != 2 .OR. selectCtx:Joins:Count != 1 .OR. !selectCtx:Joins[0]:IsCommaSource .OR. ;
           !(aliases IS SqlAliasScope VAR scope) .OR. scope:Parent != NULL .OR. candidates == NULL
            RETURN FALSE
        ENDIF
        VAR disjunction := IndependentOr(selectCtx:WhereClause, scope)
        IF disjunction == NULL .OR. !CanPruneCrossTableOr(selectCtx, plan)
            RETURN FALSE
        ENDIF
        VAR leftName := tableNames[0]
        VAR rightName := tableNames[1]
        VAR leftRdd := SqlWorkarea.GetRddRequired(leftName, "SELECT outer source")
        VAR rightRdd := SqlWorkarea.GetRddRequired(rightName, "SELECT inner source")
        IF Object.ReferenceEquals(leftRdd, rightRdd) .OR. ;
           !SqlWorkarea.IsWorkareaUnfilteredUnordered(leftRdd) .OR. !SqlWorkarea.IsWorkareaUnfilteredUnordered(rightRdd)
            RETURN FALSE
        ENDIF
        VAR leftRows := candidates:GetOrMaterializeRows(leftName)
        VAR rightRows := candidates:GetOrMaterializeRows(rightName)
        IF (leftRows != NULL .AND. leftRows:Count == 0) .OR. (rightRows != NULL .AND. rightRows:Count == 0)
            RETURN FALSE
        ENDIF
        VAR leftCount := (LONG)leftRdd:RecCount
        VAR rightCount := (LONG)rightRdd:RecCount
        VAR restricted := !Object.ReferenceEquals(disjunction, SqlExpressionContext.Unwrap(selectCtx:WhereClause))
        IF !TryBuildIndependentOrBitmaps(disjunction, scope, leftName, rightName, leftCount, rightCount, ;
            restricted, OUT VAR leftBitmap, OUT VAR rightBitmap)
            RETURN FALSE
        ENDIF

        // Compare with the pairs the ordinary scan would visit after common restrictions.
        VAR leftBase := candidates:GetBitmap(leftName)
        IF leftBase != NULL
            leftBitmap:And(leftBase)
            leftCount := leftBase:CountMatches()
        ENDIF
        VAR rightBase := candidates:GetBitmap(rightName)
        IF rightBase != NULL
            rightBitmap:And(rightBase)
            rightCount := rightBase:CountMatches()
        ENDIF
        VAR leftMatches := leftBitmap:CountMatches()
        VAR candidatePairs := (DECIMAL)leftMatches * rightCount + (DECIMAL)(leftCount - leftMatches) * rightBitmap:CountMatches()
        IF candidatePairs * 2 > (DECIMAL)leftCount * rightCount
            RETURN FALSE
        ENDIF

        LOCAL rightCandidates AS List<LONG>
        IF rightRows != NULL
            rightCandidates := rightRows:FindAll({ recNo => rightBitmap:GetMatchState(recNo) == RecordBitmap.RecordMatchState.Match })
        ELSE
            VAR savedRecNo := rightRdd:RecNo
            TRY
                rightCandidates := SqlSelectBitmap.MaterializeCandidateRecordList(rightName, rightBitmap)
            FINALLY
                SqlWorkarea.GoToChecked(rightRdd, savedRecNo)
            END TRY
        ENDIF
        rowSource := SqlSelectIndependentOrRows{leftRdd, rightRdd, leftBitmap, rightCandidates, leftRows, rightRows}
        System.Threading.Interlocked.Increment(REF QueryOptimizerDiagnostics.IndependentCrossTableOrPlans)
        RETURN TRUE

    PRIVATE STATIC METHOD CanPruneCrossTableOr(selectCtx AS FoxSelectContext, ;
        plan := NULL AS SqlSelectWherePlan) AS LOGIC
        RETURN !selectCtx:HasNestedJoinGroups .AND. !HasOuterJoin(selectCtx) .AND. ;
            SqlQueryFacts.HasStableJoinExpressions(selectCtx, plan)
END CLASS

END NAMESPACE
