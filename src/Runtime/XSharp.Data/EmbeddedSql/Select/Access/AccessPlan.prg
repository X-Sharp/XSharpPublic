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

INTERNAL ENUM SqlSelectCandidateStrategy
    MEMBER Unfiltered := 0
    MEMBER CorrelationCandidates := 1
    MEMBER SingleTableBitmap := 2
    MEMBER MultiTableCandidates := 3
    MEMBER NegatedBitmap := 4
    MEMBER IndexedOr := 5
END ENUM

INTERNAL ENUM SqlSelectAccessFallbackReason
    MEMBER NoFallback := 0
    MEMBER OptimizationsDisabled := 1
    MEMBER NoPredicate := 2
    MEMBER CorrelatedPredicate := 3
    MEMBER VolatilePredicate := 4
    MEMBER AlternativePlan := 5
    MEMBER NoSelectiveCandidates := 6
END ENUM

INTERNAL CLASS SqlSelectAccessPlan
    INTERNAL RowSource AS ISqlSelectRowSource
    INTERNAL RequiresWhereEvaluation AS LOGIC
    INTERNAL ExactBitmap AS RecordBitmap
    INTERNAL CandidateStrategy AS SqlSelectCandidateStrategy
    INTERNAL FallbackReason AS SqlSelectAccessFallbackReason

    INTERNAL CONSTRUCTOR(rowSource AS ISqlSelectRowSource, requiresWhereEvaluation AS LOGIC, ;
        candidateStrategy AS SqlSelectCandidateStrategy, ;
        fallbackReason AS SqlSelectAccessFallbackReason)
        SELF:RowSource := rowSource
        SELF:RequiresWhereEvaluation := requiresWhereEvaluation
        SELF:CandidateStrategy := candidateStrategy
        SELF:FallbackReason := fallbackReason
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD PrepareSelectAccessPlan(state AS SqlSelectExecutionState, effectiveAliases AS SqlAliasScope, ;
        multiTableWhereCandidates AS SqlMultiTableWhereCandidates, retry := FALSE AS LOGIC) AS SqlSelectAccessPlan
        VAR wherePlan := state:WherePlan
        // The probe supplies its own row source. Only a retry needs a scan plan.
        IF !retry .AND. wherePlan:OrderedProbe?:IsTrial == TRUE
            RETURN SqlSelectAccessPlan{NULL, FALSE, SqlSelectCandidateStrategy.Unfiltered, SqlSelectAccessFallbackReason.NoFallback}
        ENDIF
        VAR selectCtx := state:SelectContext
        VAR tableNames := state:TableNames
        VAR joinPlan := state:JoinPlan
        VAR outerJoinState := state:OuterJoinState
        VAR hasVolatilePredicate := state:ChildCorrelationScope:HasVolatileExpressions
        VAR aggregation := IIF(retry, NULL, state:AggregationContext)
        VAR correlation := IIF(retry, NULL, state:ChildCorrelationScope)
        LOCAL hasWhereClause := wherePlan:HasWhereClause AS LOGIC
        LOCAL needsPerRowSubqueryRefresh := wherePlan:NeedsPerRowSubqueryRefresh AS LOGIC
        VAR hasDecorrelatedSubquery := wherePlan:HasCorrelatedWhere .AND. !needsPerRowSubqueryRefresh
        VAR fullCandidate := hasWhereClause .AND. wherePlan:CandidateClause == selectCtx:WhereClause
        LOCAL optimizationsEnabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled() AS LOGIC
        LOCAL predicateBitmap := NULL AS RecordBitmap
        LOCAL predicateBitmapIsExact := FALSE AS LOGIC
        LOCAL indexedOrSeed := NULL AS RecordBitmap
        LOCAL candidateRows := NULL AS Dictionary<STRING,List<LONG>>
        LOCAL candidateStrategy := SqlSelectCandidateStrategy.Unfiltered AS SqlSelectCandidateStrategy
        LOCAL hasOuterJoinRows := outerJoinState != NULL .AND. outerJoinState:OuterJoinRows != NULL AS LOGIC

        // A callback can change eligibility, and a per-row subquery can fail before WHERE.
        VAR canPrune := optimizationsEnabled .AND. !hasVolatilePredicate .AND. !needsPerRowSubqueryRefresh
        // The leading predicate only prunes rows. Evaluate the original WHERE on every candidate.
        IF canPrune .AND. correlation?:OuterRecords != NULL .AND. aggregation?:NeedsSourcePositions != TRUE .AND. ;
           wherePlan:OrderedProbe == NULL .AND. wherePlan:IndexRange == NULL .AND. ;
           (hasDecorrelatedSubquery .OR. !fullCandidate) .AND. ;
           CanReuseOuterRecords(correlation, SqlWorkarea.TryGetRdd(tableNames[0]))
            candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
            candidateRows[tableNames[0]] := correlation:OuterRecords
            candidateStrategy := SqlSelectCandidateStrategy.CorrelationCandidates
        ELSEIF canPrune .AND. hasWhereClause .AND. !wherePlan:HasCorrelatedWhere .AND. ;
               tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               TryBuildNegatedBitmap(selectCtx, tableNames[0], effectiveAliases, OUT predicateBitmap, OUT predicateBitmapIsExact)
            candidateStrategy := SqlSelectCandidateStrategy.NegatedBitmap
        ELSEIF canPrune
            LOCAL points := NULL AS SqlSelectIndexTerm
            IF tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               wherePlan:OrderedProbe == NULL .AND. wherePlan:ThreeValueWhere != NULL .AND. ;
               wherePlan:ThreeValueWhere:Kind == SqlExpressionPlanKind.OrOp
                // A seed would walk the first duplicate run before the other keys are known.
                VAR rdd := SqlWorkarea.TryGetRdd(tableNames[0])
                IF rdd != NULL .AND. SqlBitmapAccess.SupportsCdxProbes(rdd, (LONG)rdd:RecCount) .AND. !SetDeleted() .AND. ;
                   fullCandidate .AND. CanUseExactBitmap(selectCtx, effectiveAliases, rdd, wherePlan)
                    points := QueryOptimizer.SelectPoints(selectCtx:WhereClause, wherePlan:ThreeValueWhere, effectiveAliases, rdd)
                ENDIF
                IF points == NULL
                    indexedOrSeed := TryBuildIndexedOrSeed(selectCtx, tableNames[0], effectiveAliases)
                ENDIF
            ENDIF
            IF indexedOrSeed != NULL
                candidateStrategy := SqlSelectCandidateStrategy.IndexedOr
            ELSEIF wherePlan:IndexRange == NULL .AND. !hasOuterJoinRows
                IF tableNames:Count == 1 .AND. wherePlan:CandidateClause != NULL
                    VAR source := SqlWorkarea.GetRddRequired(tableNames[0], "SELECT bitmap source")
                    VAR result := SelectBitmap(selectCtx, wherePlan:CandidateClause, effectiveAliases, tableNames[0], source, ;
                        wherePlan:ThreeValueWhere, aggregation, wherePlan:OrderedProbe, points, wherePlan)
                    wherePlan:ThreeValueWhere := result:Residual
                    IF result:IsExact .OR. (result:Bitmap != NULL .AND. !result:Bitmap:IsAllMatch())
                        predicateBitmap := result:Bitmap
                        predicateBitmapIsExact := result:IsExact
                        candidateStrategy := SqlSelectCandidateStrategy.SingleTableBitmap
                    ENDIF
                ELSEIF multiTableWhereCandidates != NULL .AND. joinPlan:Cursor == NULL .AND. ;
                       multiTableWhereCandidates:HasCandidates
                    candidateRows := multiTableWhereCandidates:MaterializeAllRows(tableNames)
                    IF candidateRows:Count > 0
                        candidateStrategy := SqlSelectCandidateStrategy.MultiTableCandidates
                    ENDIF
                ENDIF
            ENDIF
        ENDIF

        IF canPrune .AND. correlation?:Parent != NULL .AND. candidateRows == NULL .AND. predicateBitmap == NULL .AND. ;
           !predicateBitmapIsExact .AND. wherePlan:OrderedProbe == NULL .AND. wherePlan:IndexRange == NULL
            VAR temporary := TemporaryCorrelation(selectCtx, correlation:Parent, effectiveAliases)
            IF temporary != NULL
                candidateRows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
                candidateRows[tableNames[0]] := temporary:FindMatches()
                candidateStrategy := SqlSelectCandidateStrategy.CorrelationCandidates
            ENDIF
        ENDIF

        IF canPrune .AND. SqlTemporaryIndexStore.Enabled .AND. fullCandidate .AND. correlation != NULL .AND. ;
           correlation:Parent == NULL .AND. candidateRows == NULL .AND. predicateBitmap == NULL .AND. ;
           !predicateBitmapIsExact .AND. indexedOrSeed == NULL .AND. tableNames:Count == 1 .AND. ;
           wherePlan:IndexRange == NULL .AND. !HasUnorderedTop(selectCtx)
            predicateBitmap := TemporaryFilter(correlation, SqlWorkarea.TryGetRdd(tableNames[0]), selectCtx:WhereClause, effectiveAliases)
            IF predicateBitmap != NULL
                candidateStrategy := SqlSelectCandidateStrategy.SingleTableBitmap
            ENDIF
        ENDIF

        LOCAL rowSource AS ISqlSelectRowSource
        IF hasOuterJoinRows
            rowSource := outerJoinState:OuterJoinRows
        ELSEIF joinPlan:Cursor != NULL
            rowSource := SqlSelectTwoTableJoinRows{tableNames, joinPlan:Cursor}
        ELSEIF fullCandidate .AND. ;
               TryBuildIndependentOrRows(selectCtx, tableNames, effectiveAliases, wherePlan, multiTableWhereCandidates, OUT rowSource)
            candidateStrategy := SqlSelectCandidateStrategy.MultiTableCandidates
        ELSE
            // An all-match bitmap proves WHERE for COUNT and projections without restricting traversal.
            VAR unrestricted := candidateStrategy == SqlSelectCandidateStrategy.SingleTableBitmap .AND. ;
                predicateBitmapIsExact .AND. predicateBitmap:IsAllMatch()
            rowSource := SqlSelectScanRows{tableNames, candidateRows, IIF(unrestricted, NULL, predicateBitmap)}
            IF unrestricted
                candidateStrategy := SqlSelectCandidateStrategy.Unfiltered
            ENDIF
        ENDIF

        IF indexedOrSeed != NULL
            rowSource := SqlSelectOrRows{rowSource, tableNames[0], indexedOrSeed, wherePlan:ThreeValueWhere:Right}
        ENDIF

        LOCAL fallbackReason := IIF(predicateBitmapIsExact, SqlSelectAccessFallbackReason.NoFallback, ;
            DetermineAccessFallbackReason(candidateStrategy, optimizationsEnabled, ;
            hasWhereClause, hasDecorrelatedSubquery, needsPerRowSubqueryRefresh, hasOuterJoinRows, ;
            joinPlan, hasVolatilePredicate)) AS SqlSelectAccessFallbackReason

        // Ordinary bitmaps only prune candidates. An exact bitmap or the OR
        // row source has already evaluated the complete predicate.
        VAR requiresWhere := hasWhereClause .AND. !predicateBitmapIsExact .AND. indexedOrSeed == NULL
        RETURN SqlSelectAccessPlan{rowSource, requiresWhere, candidateStrategy, fallbackReason} { ;
            ExactBitmap := IIF(predicateBitmapIsExact, predicateBitmap, NULL) }

    PRIVATE STATIC METHOD HasVolatileOutput(query AS FoxSelectContext, plan AS SqlSelectWherePlan) AS LOGIC
        IF plan == NULL
            RETURN ContainsVolatileSelectOutput(query)
        ENDIF
        plan:VolatileOutput ??= ContainsVolatileSelectOutput(query)
        RETURN plan:VolatileOutput:Value

    PRIVATE STATIC METHOD HasVolatileTop(query AS FoxSelectContext, plan AS SqlSelectWherePlan) AS LOGIC
        IF plan == NULL
            RETURN ContainsPotentiallyVolatileExpression(query:TopExpression)
        ENDIF
        plan:VolatileTop ??= ContainsPotentiallyVolatileExpression(query:TopExpression)
        RETURN plan:VolatileTop:Value

    PRIVATE STATIC METHOD ContainsVolatileSelectOutput(selectCtx AS FoxSelectContext) AS LOGIC
        // Expressions executed between rows can invalidate future bitmap entries.
        IF ContainsPotentiallyVolatileExpression(selectCtx:HavingClause)
            RETURN TRUE
        ENDIF
        FOREACH VAR projection IN selectCtx:SelectList
            IF ContainsPotentiallyVolatileExpression(projection)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR orderItem IN selectCtx:OrderByClause
            IF ContainsPotentiallyVolatileExpression(orderItem:Expression)
                RETURN TRUE
            ENDIF
        NEXT
        FOREACH VAR groupItem IN selectCtx:GroupByItems
            IF ContainsPotentiallyVolatileExpression(groupItem)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD HasStableJoinExpressions(selectCtx AS FoxSelectContext, ;
        plan := NULL AS SqlSelectWherePlan) AS LOGIC
        IF plan == NULL
            RETURN CheckJoinExpressions(selectCtx, NULL)
        ENDIF
        plan:StableExpressions ??= CheckJoinExpressions(selectCtx, plan)
        RETURN plan:StableExpressions:Value

    PRIVATE STATIC METHOD CheckJoinExpressions(selectCtx AS FoxSelectContext, plan AS SqlSelectWherePlan) AS LOGIC
        VAR whereAnalysis := plan?:Facts ?? SqlExpressionAnalysis.Analyze(selectCtx:WhereClause)
        IF whereAnalysis:ContainsSubquery .OR. whereAnalysis:ContainsPotentiallyVolatileOperation
            RETURN FALSE
        ENDIF
        FOREACH VAR joinContext IN selectCtx:Joins
            VAR onAnalysis := SqlExpressionAnalysis.Analyze(joinContext:OnClause)
            IF onAnalysis:ContainsSubquery .OR. onAnalysis:ContainsPotentiallyVolatileOperation
                RETURN FALSE
            ENDIF
        NEXT
        RETURN !HasVolatileOutput(selectCtx, plan)

    PRIVATE STATIC METHOD CanBindSelectFields(query AS FoxSelectContext, tableNames AS IList<STRING>, ;
        aliases AS SqlAliasScope, plan := NULL AS SqlSelectWherePlan) AS LOGIC
        IF !RuntimeState.Optimize .OR. !EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .OR. ;
           !HasStableJoinExpressions(query, plan) .OR. HasVolatileTop(query, plan)
            RETURN FALSE
        ENDIF
        // A comma group can read the original position of an out-of-scope source.
        IF tableNames:Count > 2 .AND. (query:FromRoot == NULL .OR. ;
           !JoinOperandsInScope(query:FromRoot, query, aliases, OUT VAR _, OUT VAR _))
            RETURN FALSE
        ENDIF
        FOREACH VAR tableName IN tableNames
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF !SqlSourceStability.IsStableFieldSource(rdd, FALSE)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE STATIC METHOD DetermineAccessFallbackReason(candidateStrategy AS SqlSelectCandidateStrategy, ;
        optimizationsEnabled AS LOGIC, hasWhereClause AS LOGIC, hasDecorrelatedSubquery AS LOGIC, ;
        needsPerRowSubqueryRefresh AS LOGIC, hasOuterJoinRows AS LOGIC, joinPlan AS SqlSelectJoinPlan, ;
        hasVolatilePredicate AS LOGIC) AS SqlSelectAccessFallbackReason
        IF candidateStrategy != SqlSelectCandidateStrategy.Unfiltered
            RETURN SqlSelectAccessFallbackReason.NoFallback
        ENDIF
        IF !optimizationsEnabled
            RETURN SqlSelectAccessFallbackReason.OptimizationsDisabled
        ELSEIF !hasWhereClause
            RETURN SqlSelectAccessFallbackReason.NoPredicate
        ELSEIF hasDecorrelatedSubquery
            RETURN SqlSelectAccessFallbackReason.AlternativePlan
        ELSEIF needsPerRowSubqueryRefresh
            RETURN SqlSelectAccessFallbackReason.CorrelatedPredicate
        ELSEIF hasOuterJoinRows .OR. joinPlan:Cursor != NULL
            RETURN SqlSelectAccessFallbackReason.AlternativePlan
        ELSEIF hasVolatilePredicate
            RETURN SqlSelectAccessFallbackReason.VolatilePredicate
        ENDIF
        RETURN SqlSelectAccessFallbackReason.NoSelectiveCandidates
END CLASS

END NAMESPACE
