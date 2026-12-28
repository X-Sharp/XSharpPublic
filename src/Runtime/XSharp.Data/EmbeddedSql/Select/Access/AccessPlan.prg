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

INTERNAL STRUCTURE SqlSelectAccessPlan
    INTERNAL INITONLY RowSource AS ISqlSelectRowSource
    INTERNAL INITONLY Residual AS SqlExpressionPlan
    INTERNAL INITONLY RequiresWhereEvaluation AS LOGIC
    INTERNAL INITONLY ExactBitmap AS RecordBitmap
    INTERNAL INITONLY CandidateStrategy AS SqlSelectCandidateStrategy
    INTERNAL INITONLY FallbackReason AS SqlSelectAccessFallbackReason

    INTERNAL CONSTRUCTOR(rowSource AS ISqlSelectRowSource, requiresWhereEvaluation AS LOGIC, ;
        candidateStrategy AS SqlSelectCandidateStrategy, ;
        fallbackReason AS SqlSelectAccessFallbackReason, exactBitmap := NULL AS RecordBitmap, ;
        residual := NULL AS SqlExpressionPlan)
        SELF:Residual := residual
        SELF:ExactBitmap := exactBitmap
        SELF:RowSource := rowSource
        SELF:RequiresWhereEvaluation := requiresWhereEvaluation
        SELF:CandidateStrategy := candidateStrategy
        SELF:FallbackReason := fallbackReason
        RETURN

    INTERNAL METHOD WithRows(rows AS ISqlSelectRowSource, covered := FALSE AS LOGIC) AS SqlSelectAccessPlan
        RETURN SqlSelectAccessPlan{rows, SELF:RequiresWhereEvaluation .AND. !covered, ;
            SELF:CandidateStrategy, SELF:FallbackReason, SELF:ExactBitmap, SELF:Residual}
END STRUCTURE

/// A trial owns candidate data until the row source and residual predicate are committed together.
INTERNAL STRUCTURE SqlAccessSelection
    INTERNAL Residual AS SqlExpressionPlan
    INTERNAL Bitmap AS RecordBitmap
    INTERNAL Exact AS LOGIC
    INTERNAL OrSeed AS RecordBitmap
    INTERNAL Rows AS Dictionary<STRING,List<LONG>>
    INTERNAL Correlated AS IReadOnlyList<LONG>
    INTERNAL Strategy AS SqlSelectCandidateStrategy
    INTERNAL FullCandidate AS LOGIC
    INTERNAL Enabled AS LOGIC
    INTERNAL VolatilePredicate AS LOGIC
    INTERNAL Decorrelated AS LOGIC
    INTERNAL OuterRows AS LOGIC

    INTERNAL CONSTRUCTOR(state AS SqlSelectExecutionState)
        SELF:Strategy := SqlSelectCandidateStrategy.Unfiltered
        VAR plan := state:WherePlan
        SELF:Residual := plan:Filter:Predicate
        SELF:Enabled := EmbeddedSqlRuntimeOptions.OptimizationsEnabled()
        SELF:VolatilePredicate := state:ChildCorrelationScope:HasVolatileExpressions
        SELF:Decorrelated := plan:HasCorrelatedWhere .AND. !plan:NeedsPerRowSubqueryRefresh
        SELF:FullCandidate := plan:HasWhereClause .AND. plan:CandidateClause == state:SelectContext:WhereClause
        SELF:OuterRows := state:OuterJoinState != NULL

    INTERNAL METHOD CanPrune(plan AS SqlSelectWherePlan) AS LOGIC
        RETURN SELF:Enabled .AND. !SELF:VolatilePredicate .AND. !plan:NeedsPerRowSubqueryRefresh

    INTERNAL METHOD Finish(rows AS ISqlSelectRowSource, state AS SqlSelectExecutionState) AS SqlSelectAccessPlan
        // Ordinary bitmaps prune candidates. Only exact coverage or an OR source can remove WHERE.
        VAR requiresWhere := state:WherePlan:HasWhereClause .AND. !SELF:Exact .AND. SELF:OrSeed == NULL
        RETURN SqlSelectAccessPlan{rows, requiresWhere, SELF:Strategy, SELF:Fallback(state), ;
            IIF(SELF:Exact, SELF:Bitmap, NULL), SELF:Residual}

    PRIVATE METHOD Fallback(state AS SqlSelectExecutionState) AS SqlSelectAccessFallbackReason
        IF SELF:Exact .OR. SELF:Strategy != SqlSelectCandidateStrategy.Unfiltered
            RETURN SqlSelectAccessFallbackReason.NoFallback
        ENDIF
        IF !SELF:Enabled
            RETURN SqlSelectAccessFallbackReason.OptimizationsDisabled
        ELSEIF !state:WherePlan:HasWhereClause
            RETURN SqlSelectAccessFallbackReason.NoPredicate
        ELSEIF SELF:Decorrelated
            RETURN SqlSelectAccessFallbackReason.AlternativePlan
        ELSEIF state:WherePlan:NeedsPerRowSubqueryRefresh
            RETURN SqlSelectAccessFallbackReason.CorrelatedPredicate
        ELSEIF SELF:OuterRows .OR. state:JoinPlan:Cursor != NULL
            RETURN SqlSelectAccessFallbackReason.AlternativePlan
        ELSEIF SELF:VolatilePredicate
            RETURN SqlSelectAccessFallbackReason.VolatilePredicate
        ENDIF
        RETURN SqlSelectAccessFallbackReason.NoSelectiveCandidates
END STRUCTURE

INTERNAL PARTIAL STATIC CLASS SqlSelectAccessPlanner

    INTERNAL STATIC METHOD Prepare(state AS SqlSelectExecutionState, effectiveAliases AS SqlAliasScope, ;
        multiTableWhereCandidates AS SqlMultiTableWhereCandidates, retry := FALSE AS LOGIC) AS SqlSelectAccessPlan
        VAR wherePlan := state:WherePlan
        // The probe supplies its own row source. Only a retry needs a scan plan.
        IF !retry .AND. state:OrderedPlan:Probe?:IsTrial == TRUE
            RETURN SqlSelectAccessPlan{NULL, FALSE, SqlSelectCandidateStrategy.Unfiltered, SqlSelectAccessFallbackReason.NoFallback}
        ENDIF
        VAR selection := SqlAccessSelection{state}
        IF selection:CanPrune(wherePlan)
            PrepareCandidates(state, effectiveAliases, multiTableWhereCandidates, retry, REF selection)
        ENDIF
        RETURN BindRowSource(state, effectiveAliases, multiTableWhereCandidates, selection)

    PRIVATE STATIC METHOD PrepareCandidates(state AS SqlSelectExecutionState, effectiveAliases AS SqlAliasScope, ;
        multiTableWhereCandidates AS SqlMultiTableWhereCandidates, retry AS LOGIC, selection REF SqlAccessSelection) AS VOID
        VAR selectCtx := state:SelectContext
        VAR tableNames := state:TableNames
        VAR wherePlan := state:WherePlan
        VAR aggregation := IIF(retry, NULL, state:AggregationContext)
        VAR correlation := IIF(retry, NULL, state:ChildCorrelationScope)
        // The leading predicate only prunes rows. Evaluate the original WHERE on every candidate.
        IF correlation?:OuterRecords != NULL .AND. aggregation?:Grouping:NeedsSourcePositions != TRUE .AND. ;
           state:OrderedPlan:Probe == NULL .AND. state:OrderedPlan:IndexRange == NULL .AND. ;
           (selection:Decorrelated .OR. !selection:FullCandidate) .AND. ;
           SqlCorrelationProbes.CanReuseOuterRecords(correlation, SqlWorkarea.TryGetRdd(tableNames[0]))
            selection:Rows := Dictionary<STRING,List<LONG>>{StringComparer.OrdinalIgnoreCase}
            selection:Rows[tableNames[0]] := correlation:OuterRecords
            selection:Strategy := SqlSelectCandidateStrategy.CorrelationCandidates
        ELSEIF wherePlan:HasWhereClause .AND. !wherePlan:HasCorrelatedWhere .AND. ;
               tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               SqlEqualityBitmap.TryBuildNegatedBitmap(selectCtx, tableNames[0], effectiveAliases, OUT selection:Bitmap, OUT selection:Exact)
            selection:Strategy := SqlSelectCandidateStrategy.NegatedBitmap
        ELSE
            LOCAL points := NULL AS SqlSelectIndexTerm
            IF tableNames:Count == 1 .AND. selectCtx:Joins:Count == 0 .AND. ;
               state:OrderedPlan:Probe == NULL .AND. wherePlan:Filter:Predicate != NULL .AND. ;
               wherePlan:Filter:Predicate:Kind == SqlExpressionPlanKind.OrOp
                // A seed would walk the first duplicate run before the other keys are known.
                VAR rdd := SqlWorkarea.TryGetRdd(tableNames[0])
                IF rdd != NULL .AND. SqlBitmapAccess.SupportsCdxProbes(rdd, (LONG)rdd:RecCount) .AND. !SetDeleted() .AND. ;
                   selection:FullCandidate .AND. SqlSelectBitmap.CanUseExactBitmap(selectCtx, effectiveAliases, rdd, state:QueryFacts)
                    points := SqlSelectIndexTerms.SelectPoints(selectCtx:WhereClause, SqlIndexBinding{wherePlan:Filter:Predicate}, effectiveAliases, rdd)
                ENDIF
                IF points == NULL
                    selection:OrSeed := SqlEqualityBitmap.TryBuildIndexedOrSeed(selectCtx, tableNames[0], effectiveAliases)
                ENDIF
            ENDIF
            IF selection:OrSeed != NULL
                selection:Strategy := SqlSelectCandidateStrategy.IndexedOr
            ELSEIF state:OrderedPlan:IndexRange == NULL .AND. !selection:OuterRows
                IF tableNames:Count == 1 .AND. wherePlan:CandidateClause != NULL
                    VAR source := SqlWorkarea.GetRddRequired(tableNames[0], "SELECT bitmap source")
                    VAR result := SqlSelectBitmap.Prepare(selectCtx, wherePlan:CandidateClause, effectiveAliases, tableNames[0], source, ;
                        wherePlan:Filter:Predicate, IIF(aggregation == NULL, SqlDirectAggregatePlan{}, aggregation:Direct), ;
                        state:OrderedPlan:Probe, points, state:QueryFacts)
                    IF result:Kind == SqlSelectBitmapKind.DirectCount
                        aggregation:DirectAccess := result:Aggregate
                    ENDIF
                    selection:Residual := result:Residual
                    IF result:IsExact .OR. (result:Bitmap != NULL .AND. !result:Bitmap:IsAllMatch())
                        selection:Bitmap := result:Bitmap
                        selection:Exact := result:IsExact
                        selection:Strategy := SqlSelectCandidateStrategy.SingleTableBitmap
                    ENDIF
                ELSEIF multiTableWhereCandidates != NULL .AND. state:JoinPlan:Cursor == NULL .AND. ;
                       multiTableWhereCandidates:HasCandidates
                    selection:Rows := multiTableWhereCandidates:MaterializeAllRows(tableNames)
                    IF selection:Rows:Count > 0
                        selection:Strategy := SqlSelectCandidateStrategy.MultiTableCandidates
                    ENDIF
                ENDIF
            ENDIF
        ENDIF

        IF correlation?:Parent != NULL .AND. selection:Rows == NULL .AND. selection:Bitmap == NULL .AND. ;
           !selection:Exact .AND. state:OrderedPlan:Probe == NULL .AND. state:OrderedPlan:IndexRange == NULL
            selection:Correlated := SqlCandidates.Probe(SqlCorrelationBinding.BindTemporary(selectCtx, correlation:Parent, effectiveAliases))
            IF selection:Correlated != NULL
                selection:Strategy := SqlSelectCandidateStrategy.CorrelationCandidates
            ENDIF
        ENDIF

        IF SqlTemporaryIndexStore.Enabled .AND. selection:FullCandidate .AND. correlation != NULL .AND. ;
           correlation:Parent == NULL .AND. selection:Rows == NULL .AND. selection:Bitmap == NULL .AND. ;
           !selection:Exact .AND. selection:OrSeed == NULL .AND. tableNames:Count == 1 .AND. ;
           state:OrderedPlan:IndexRange == NULL .AND. !SqlQueryFacts.HasUnorderedTop(selectCtx)
            selection:Bitmap := SqlTemporaryFilter.Prepare(correlation, SqlWorkarea.TryGetRdd(tableNames[0]), selectCtx:WhereClause, effectiveAliases)
            IF selection:Bitmap != NULL
                selection:Strategy := SqlSelectCandidateStrategy.SingleTableBitmap
            ENDIF
        ENDIF

        RETURN

    PRIVATE STATIC METHOD BindRowSource(state AS SqlSelectExecutionState, effectiveAliases AS SqlAliasScope, ;
        multiTableWhereCandidates AS SqlMultiTableWhereCandidates, selection AS SqlAccessSelection) AS SqlSelectAccessPlan
        VAR selectCtx := state:SelectContext
        VAR tableNames := state:TableNames
        VAR wherePlan := state:WherePlan
        LOCAL rowSource AS ISqlSelectRowSource
        IF selection:OuterRows
            rowSource := state:PreparedJoin:Source
        ELSEIF state:JoinPlan:Cursor != NULL
            rowSource := SqlSelectTwoTableJoinRows{tableNames, state:JoinPlan:Cursor}
        ELSEIF selection:FullCandidate .AND. ;
               TryBuildIndependentOrRows(selectCtx, tableNames, effectiveAliases, state:QueryFacts, multiTableWhereCandidates, OUT rowSource)
            selection:Strategy := SqlSelectCandidateStrategy.MultiTableCandidates
        ELSE
            // An all-match bitmap proves WHERE for COUNT and projections without restricting traversal.
            VAR unrestricted := selection:Strategy == SqlSelectCandidateStrategy.SingleTableBitmap .AND. ;
                selection:Exact .AND. selection:Bitmap:IsAllMatch()
            rowSource := SqlSelectScanRows{tableNames, selection:Rows, IIF(unrestricted, NULL, selection:Bitmap), selection:Correlated}
            IF unrestricted
                selection:Strategy := SqlSelectCandidateStrategy.Unfiltered
            ENDIF
        ENDIF

        IF selection:OrSeed != NULL
            rowSource := SqlSelectOrRows{rowSource, tableNames[0], selection:OrSeed, wherePlan:Filter:Predicate:Right}
        ENDIF

        RETURN selection:Finish(rowSource, state)

END CLASS

END NAMESPACE
