//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Threading

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlOptimizationDiagnostics
    INTERNAL STATIC CorrelatedInPlans AS INT
    INTERNAL STATIC CorrelatedExistsPlans AS INT
    INTERNAL STATIC CorrelatedScalarPlans AS INT
    INTERNAL STATIC SharedCorrelationScans AS INT
    INTERNAL STATIC CorrelationIndexPlans AS INT
    INTERNAL STATIC CorrelationIndexProbes AS INT
    INTERNAL STATIC CorrelationIndexRows AS INT
    INTERNAL STATIC CorrelationBitmapProbes AS INT
    INTERNAL STATIC JoinCountPlans AS INT
    INTERNAL STATIC JoinSpanCounts AS INT
    INTERNAL STATIC CorrelationIndexFallbacks AS INT
    INTERNAL STATIC CorrelationOuterSelections AS INT
    INTERNAL STATIC CorrelationCandidateReuses AS INT
    INTERNAL STATIC CorrelationIndexReuses AS INT
    INTERNAL STATIC CorrelationFirstHits AS INT
    INTERNAL STATIC CorrelationSpanCounts AS INT
    INTERNAL STATIC CorrelatedQuantifiedPlans AS INT
    INTERNAL STATIC QuantifiedExtrema AS INT
    INTERNAL STATIC DirectFieldBindings AS INT
    INTERNAL STATIC TemporaryIndexBuilds AS INT
    INTERNAL STATIC TemporaryIndexReuses AS INT
    INTERNAL STATIC TemporaryIndexProbes AS INT
    INTERNAL STATIC TemporaryIndexRejections AS INT
    INTERNAL STATIC TemporaryDiskIoFallbacks AS INT
    INTERNAL STATIC TemporaryDiskBuilds AS INT
    INTERNAL STATIC TemporaryDiskReuses AS INT
    INTERNAL STATIC TemporaryDiskProbes AS INT
    INTERNAL STATIC TemporaryBroadProbes AS INT
    INTERNAL STATIC TemporaryDiskCostRejections AS INT
    INTERNAL STATIC TemporaryDiskBudgetRejections AS INT
    [ThreadStatic];
    INTERNAL STATIC TemporaryPeakMemory AS INT64
    INTERNAL STATIC TemporarySortedRuns AS INT
    INTERNAL STATIC TemporaryMerges AS INT
    [ThreadStatic];
    INTERNAL STATIC TemporaryBytesRead AS INT64
    [ThreadStatic];
    INTERNAL STATIC TemporaryBytesWritten AS INT64
    [ThreadStatic];
    INTERNAL STATIC TemporaryPeakDisk AS INT64
    INTERNAL STATIC HashPartitionSpills AS INT
    INTERNAL STATIC HashRowSpills AS INT
    INTERNAL STATIC HashFallbacks AS INT
    INTERNAL STATIC HashJoins AS INT
    INTERNAL STATIC JoinedDmlHashLookups AS INT
    INTERNAL STATIC FirstDmlHashes AS INT
    INTERNAL STATIC CompactDmlRows AS INT
    INTERNAL STATIC DeferredDeleteBitmaps AS INT
    INTERNAL STATIC LeftBuildHashJoins AS INT
    INTERNAL STATIC IndexJoins AS INT
    INTERNAL STATIC IndexJoinCacheHits AS INT
    INTERNAL STATIC IndexJoinKeyTrials AS INT
    INTERNAL STATIC IndexJoinKeySwitches AS INT
    INTERNAL STATIC IndexJoinKeyEntries AS INT
    INTERNAL STATIC IndexJoinKeyEarlyStops AS INT
    INTERNAL STATIC AdaptiveHashJoins AS INT
    INTERNAL STATIC AdaptiveHashFallbacks AS INT
    INTERNAL STATIC BufferedJoinRows AS INT
    INTERNAL STATIC JoinHashSwitches AS INT
    INTERNAL STATIC JoinKeyFilters AS INT
    INTERNAL STATIC JoinKeyProbes AS INT
    INTERNAL STATIC JoinKeyCandidates AS INT
    INTERNAL STATIC JoinKeySkips AS INT
    INTERNAL STATIC JoinKeyFallbacks AS INT
    INTERNAL STATIC JoinHashIntersections AS INT
    INTERNAL STATIC JoinFanoutSkips AS INT
    INTERNAL STATIC JoinReorders AS INT
    INTERNAL STATIC JoinDriverChanges AS INT
    INTERNAL STATIC JoinOrderRestores AS INT
    INTERNAL STATIC JoinOrderFallbacks AS INT
    INTERNAL STATIC IndexOrderedPlans AS INT
    [ThreadStatic];
    INTERNAL STATIC LastIndexOrderPeak AS INT
    INTERNAL STATIC IndexOrderedTopPlans AS INT
    INTERNAL STATIC IndexOrderedTopRows AS INT
    INTERNAL STATIC ExistsExecutions AS INT
    INTERNAL STATIC JoinedExistsExecutions AS INT
    INTERNAL STATIC JoinedScalarExecutions AS INT
    INTERNAL STATIC JoinedValueListExecutions AS INT
    INTERNAL STATIC ScalarExecutions AS INT
    INTERNAL STATIC InMemoryExistsExecutions AS INT
    INTERNAL STATIC InMemoryScalarExecutions AS INT
    INTERNAL STATIC InMemoryValueListExecutions AS INT
    INTERNAL STATIC CorrelatedScalarCachePlans AS INT
    INTERNAL STATIC CorrelatedScalarCacheHits AS INT
    INTERNAL STATIC CorrelatedScalarNullKeys AS INT
    INTERNAL STATIC MembershipHashPlans AS INT
    INTERNAL STATIC DerivedTableExecutions AS INT
    INTERNAL STATIC StreamingUnionAll AS INT
    INTERNAL STATIC StreamingOuterJoins AS INT
    INTERNAL STATIC StreamingMultiTableJoins AS INT
    INTERNAL STATIC StreamingGroupedJoins AS INT
    INTERNAL STATIC MultiTableCandidatePlans AS INT
    INTERNAL STATIC WherePrefilteredJoins AS INT
    INTERNAL STATIC ExactBitmapPlans AS INT
    INTERNAL STATIC BroadRangePlans AS INT
    INTERNAL STATIC PointScanPlans AS INT
    INTERNAL STATIC MergedRangePlans AS INT
    INTERNAL STATIC PartialBitmapPlans AS INT
    INTERNAL STATIC NegatedBitmapPlans AS INT
    INTERNAL STATIC RecordCountPlans AS INT
    INTERNAL STATIC RangeCountPlans AS INT
    INTERNAL STATIC SharedAggregateStates AS INT
    INTERNAL STATIC GroupedCountPlans AS INT
    INTERNAL STATIC BitmapCountPlans AS INT
    INTERNAL STATIC IndexMinMaxPlans AS INT
    INTERNAL STATIC IndexRangeOrderPlans AS INT
    INTERNAL STATIC IndexRangeMinMaxPlans AS INT
    INTERNAL STATIC BitmapIndexOrderPlans AS INT
    INTERNAL STATIC BitmapIndexMinMaxPlans AS INT
    INTERNAL STATIC AdaptiveTopPlans AS INT
    INTERNAL STATIC AdaptiveTopFallbacks AS INT
    INTERNAL STATIC AdaptiveTopRows AS INT
    INTERNAL STATIC AdaptiveMinMaxPlans AS INT
    INTERNAL STATIC AdaptiveMinMaxFallbacks AS INT
    INTERNAL STATIC AdaptiveMinMaxRows AS INT
    INTERNAL STATIC IndexedOrPlans AS INT
    INTERNAL STATIC IndexedOrResidualEvaluations AS INT
    INTERNAL STATIC AccessPlanFallbacks AS INT
    INTERNAL STATIC AccessPlanFallbackOptimizationsDisabled AS INT
    INTERNAL STATIC AccessPlanFallbackNoPredicate AS INT
    INTERNAL STATIC AccessPlanFallbackCorrelatedPredicate AS INT
    INTERNAL STATIC AccessPlanFallbackVolatilePredicate AS INT
    INTERNAL STATIC AccessPlanFallbackAlternativePlan AS INT
    INTERNAL STATIC AccessPlanFallbackNoSelectiveCandidates AS INT

    // Keep counters as fields for benchmark and test readers. Plan counters are cumulative.
    // Peak storage belongs to the current thread and resets only on entry to a new storage scope.
    INTERNAL STATIC METHOD BeginStorage() AS VOID
        TemporaryPeakMemory := 0
        TemporaryPeakDisk := 0
        RETURN

    INTERNAL STATIC METHOD RecordMemory(bytes AS INT64) AS VOID
        TemporaryPeakMemory := Math.Max(TemporaryPeakMemory, bytes)
        RETURN

    INTERNAL STATIC METHOD RecordDisk(bytes AS INT64) AS VOID
        TemporaryPeakDisk := Math.Max(TemporaryPeakDisk, bytes)
        RETURN

    INTERNAL STATIC METHOD RecordReuse(disk AS LOGIC) AS VOID
        Interlocked.Increment(REF TemporaryIndexReuses)
        IF disk
            Interlocked.Increment(REF TemporaryDiskReuses)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordProbe(count := 1 AS INT) AS VOID
        Interlocked.Add(REF TemporaryIndexProbes, count)
        RETURN

    INTERNAL STATIC METHOD RecordRead(bytes AS INT64) AS VOID
        TemporaryBytesRead += bytes
        RETURN

    INTERNAL STATIC METHOD RecordWrite(bytes AS INT64) AS VOID
        TemporaryBytesWritten += bytes
        RETURN

    INTERNAL STATIC METHOD RecordStreamingJoin(tableCount AS INT) AS VOID
        IF tableCount == 2
            Interlocked.Increment(REF StreamingOuterJoins)
        ELSE
            Interlocked.Increment(REF StreamingMultiTableJoins)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordReorder(changedDriver AS LOGIC) AS VOID
        IF changedDriver
            Interlocked.Increment(REF JoinDriverChanges)
        ENDIF
        Interlocked.Increment(REF JoinReorders)
        RETURN

    INTERNAL STATIC METHOD RecordCorrelationIndex(count AS INT) AS VOID
        Interlocked.Increment(REF CorrelationIndexPlans)
        Interlocked.Add(REF CorrelationIndexRows, count)
        RETURN

    INTERNAL STATIC METHOD RecordCorrelationPlan(strategy AS SqlSubqueryStrategy) AS VOID
        IF strategy:ScalarEvaluator != NULL
            Interlocked.Increment(REF CorrelatedScalarPlans)
        ELSEIF strategy:ScalarMemo != NULL
            Interlocked.Increment(REF CorrelatedScalarCachePlans)
        ELSEIF strategy:ExistsEvaluator != NULL
            Interlocked.Increment(REF CorrelatedExistsPlans)
        ELSEIF strategy:Quantified != NULL
            Interlocked.Increment(REF CorrelatedQuantifiedPlans)
        ELSEIF strategy:InEvaluator != NULL
            Interlocked.Increment(REF CorrelatedInPlans)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordSubquery(kind AS SqlInMemorySubqueryKind, joined AS LOGIC) AS VOID
        IF joined
            SWITCH kind
            CASE SqlInMemorySubqueryKind.Exists
                Interlocked.Increment(REF JoinedExistsExecutions)
            CASE SqlInMemorySubqueryKind.Scalar
                Interlocked.Increment(REF JoinedScalarExecutions)
            CASE SqlInMemorySubqueryKind.ValueList
                Interlocked.Increment(REF JoinedValueListExecutions)
            END SWITCH
        ELSE
            SWITCH kind
            CASE SqlInMemorySubqueryKind.Exists
                Interlocked.Increment(REF InMemoryExistsExecutions)
            CASE SqlInMemorySubqueryKind.Scalar
                Interlocked.Increment(REF InMemoryScalarExecutions)
            CASE SqlInMemorySubqueryKind.ValueList
            CASE SqlInMemorySubqueryKind.ScalarBranch
                Interlocked.Increment(REF InMemoryValueListExecutions)
            END SWITCH
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordCountPlan(context AS SqlAggregateExecution) AS VOID
        IF context:DirectAccess:RangeCount >= 0
            Interlocked.Increment(REF RangeCountPlans)
        ELSEIF context:DirectAccess:ExactBitmap != NULL
            Interlocked.Increment(REF BitmapCountPlans)
        ELSE
            Interlocked.Increment(REF RecordCountPlans)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordMinMaxPlan(context AS SqlAggregateExecution) AS VOID
        Interlocked.Increment(REF IndexMinMaxPlans)
        IF context:DirectAccess:IndexRange != NULL
            Interlocked.Increment(REF IndexRangeMinMaxPlans)
        ELSEIF context:DirectAccess:ExactBitmap != NULL
            Interlocked.Increment(REF BitmapIndexMinMaxPlans)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordOrderedPlan(rows AS SqlSelectIndexRows, buffered AS LOGIC, trial AS LOGIC) AS VOID
        IF !trial .AND. rows:Bounds != NULL
            Interlocked.Increment(REF IndexRangeOrderPlans)
        ELSEIF rows:Bitmap != NULL
            Interlocked.Increment(REF BitmapIndexOrderPlans)
        ELSEIF trial
            Interlocked.Increment(REF AdaptiveTopPlans)
        ENDIF
        IF buffered
            Interlocked.Increment(REF IndexOrderedTopPlans)
        ELSE
            Interlocked.Increment(REF IndexOrderedPlans)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordOrderedRows(output AS SqlSelectOutputPlan, visited AS INT, adaptive AS LOGIC) AS VOID
        IF adaptive
            Interlocked.Add(REF AdaptiveTopRows, visited)
        ENDIF
        IF output:MaxRecords > 0
            Interlocked.Add(REF IndexOrderedTopRows, visited)
        ELSE
            LastIndexOrderPeak := output:Collector:OrderedRows:Count
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordSelectAccessPlan(plan AS SqlSelectAccessPlan) AS VOID
        IF plan:CandidateStrategy == SqlSelectCandidateStrategy.MultiTableCandidates
            Interlocked.Increment(REF MultiTableCandidatePlans)
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.IndexedOr
            Interlocked.Increment(REF IndexedOrPlans)
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.NegatedBitmap
            Interlocked.Increment(REF NegatedBitmapPlans)
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.CorrelationCandidates
            Interlocked.Increment(REF CorrelationCandidateReuses)
        ENDIF

        IF plan:FallbackReason == SqlSelectAccessFallbackReason.NoFallback
            RETURN
        ENDIF

        Interlocked.Increment(REF AccessPlanFallbacks)
        SWITCH plan:FallbackReason
        CASE SqlSelectAccessFallbackReason.OptimizationsDisabled
            Interlocked.Increment(REF AccessPlanFallbackOptimizationsDisabled)
        CASE SqlSelectAccessFallbackReason.NoPredicate
            Interlocked.Increment(REF AccessPlanFallbackNoPredicate)
        CASE SqlSelectAccessFallbackReason.CorrelatedPredicate
            Interlocked.Increment(REF AccessPlanFallbackCorrelatedPredicate)
        CASE SqlSelectAccessFallbackReason.VolatilePredicate
            Interlocked.Increment(REF AccessPlanFallbackVolatilePredicate)
        CASE SqlSelectAccessFallbackReason.AlternativePlan
            Interlocked.Increment(REF AccessPlanFallbackAlternativePlan)
        CASE SqlSelectAccessFallbackReason.NoSelectiveCandidates
            Interlocked.Increment(REF AccessPlanFallbackNoSelectiveCandidates)
        END SWITCH
        RETURN
END CLASS

END NAMESPACE
