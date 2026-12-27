//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System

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

    INTERNAL STATIC METHOD RecordSelectAccessPlan(plan AS SqlSelectAccessPlan) AS VOID
        IF plan:CandidateStrategy == SqlSelectCandidateStrategy.MultiTableCandidates
            System.Threading.Interlocked.Increment(REF MultiTableCandidatePlans)
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.IndexedOr
            System.Threading.Interlocked.Increment(REF IndexedOrPlans)
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.NegatedBitmap
            System.Threading.Interlocked.Increment(REF NegatedBitmapPlans)
        ELSEIF plan:CandidateStrategy == SqlSelectCandidateStrategy.CorrelationCandidates
            System.Threading.Interlocked.Increment(REF CorrelationCandidateReuses)
        ENDIF

        IF plan:FallbackReason == SqlSelectAccessFallbackReason.NoFallback
            RETURN
        ENDIF

        System.Threading.Interlocked.Increment(REF AccessPlanFallbacks)
        SWITCH plan:FallbackReason
        CASE SqlSelectAccessFallbackReason.OptimizationsDisabled
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackOptimizationsDisabled)
        CASE SqlSelectAccessFallbackReason.NoPredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackNoPredicate)
        CASE SqlSelectAccessFallbackReason.CorrelatedPredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackCorrelatedPredicate)
        CASE SqlSelectAccessFallbackReason.VolatilePredicate
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackVolatilePredicate)
        CASE SqlSelectAccessFallbackReason.AlternativePlan
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackAlternativePlan)
        CASE SqlSelectAccessFallbackReason.NoSelectiveCandidates
            System.Threading.Interlocked.Increment(REF AccessPlanFallbackNoSelectiveCandidates)
        END SWITCH
        RETURN
END CLASS

END NAMESPACE
