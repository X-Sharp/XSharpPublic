USING System
USING System.Collections.Generic
USING System.Diagnostics
USING System.Globalization
USING XSharp.Data
USING XSharp.VFP

FUNCTION Start(args AS STRING[]) AS VOID STRICT
    TRY
        RunBenchmarks(List<STRING>{args})
    CATCH error AS Exception
        Console.Error:WriteLine(error:Message)
        Environment.ExitCode := 1
    END TRY
    RETURN

FUNCTION RunBenchmarks(args AS List<STRING>) AS VOID
    LOCAL warmups := 1 AS INT
    LOCAL iterations := 5 AS INT
    LOCAL filter := "" AS STRING
    LOCAL listOnly := FALSE AS LOGIC

    FOR VAR index := 0 TO args:Count - 1
        LOCAL option := args[index] AS STRING
        SWITCH option
        CASE "--list"
            listOnly := TRUE
        CASE "--filter"
            index++
            filter := ReadArgument(args, index, option)
        CASE "--warmup"
            index++
            warmups := ReadCount(args, index, option, 0)
        CASE "--iterations"
            index++
            iterations := ReadCount(args, index, option, 1)
        OTHERWISE
            THROW ArgumentException{"Unknown option " + option + ;
                ". Usage: [--list] [--filter substring] [--warmup count] [--iterations count]"}
        END SWITCH
    NEXT

    // A list keeps the display and execution order the same.
    LOCAL benchmarks := List<KeyValuePair<STRING, Action<INT, INT>>>{} AS List<KeyValuePair<STRING, Action<INT, INT>>>
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"LocalAccess", { warmup, runs => LocalAccessBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"FoxFieldReads", { warmup, runs => FoxFieldReadsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"NtxAccess", { warmup, runs => NtxAccessBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"ResidualScan", { warmup, runs => ResidualScanBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RepeatedSelect", { warmup, runs => RepeatedSelectBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DenseDml", { warmup, runs => DenseDmlBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DmlExecution", { warmup, runs => DmlExecutionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DuplicateSourceDml", { warmup, runs => DuplicateSourceDmlBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SourceAndSchemaSetup", { warmup, runs => SourceAndSchemaSetupBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"StatementSetup", { warmup, runs => StatementSetupBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"StreamingProjection", { warmup, runs => StreamingProjectionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"MacroStringCounts", { warmup, runs => MacroStringCountsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"NestedStrings", { warmup, runs => NestedStringsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"MacroOverloads", { warmup, runs => MacroOverloadsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DirectFields", { warmup, runs => DirectFieldsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DirectJoinFields", { warmup, runs => DirectJoinFieldsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"StreamingUnionAll", { warmup, runs => StreamingUnionAllBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"BufferedUnion", { warmup, runs => BufferedUnionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DistinctRows", { warmup, runs => DistinctRowsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorReadWrite", { warmup, runs => TemporaryCursorBenchmark(32, FALSE, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorReadOnly", { warmup, runs => TemporaryCursorBenchmark(32, FALSE, warmup, runs, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorReadOnlySpill", { warmup, runs => TemporaryCursorBenchmark(4095, FALSE, warmup, runs, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorSelfReadOnly", { warmup, runs => TemporaryCursorBenchmark(32, FALSE, warmup, runs, TRUE, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorSelfReadWrite", { warmup, runs => TemporaryCursorBenchmark(32, FALSE, warmup, runs, FALSE, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorSelfSpill", { warmup, runs => TemporaryCursorBenchmark(4095, FALSE, warmup, runs, FALSE, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorDerived", { warmup, runs => TemporaryCursorBenchmark(32, TRUE, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorBelowLimit", { warmup, runs => TemporaryCursorBenchmark(4094, FALSE, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorSpill", { warmup, runs => TemporaryCursorBenchmark(4095, FALSE, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorCdxSmall", { warmup, runs => TemporaryCursorCdxBenchmark(256, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorCdxSpill", { warmup, runs => TemporaryCursorCdxBenchmark(16384, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorCdxAliasesSmall", { warmup, runs => TemporaryCursorAliasesBenchmark(256, warmup, runs, 0, 1) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorCdxAliasesSpill", { warmup, runs => TemporaryCursorAliasesBenchmark(16384, warmup, runs, 0, 1) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorCdxAliasesMemo", { warmup, runs => TemporaryCursorAliasesBenchmark(256, warmup, runs, 16384, 1) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMultiCdxAliasesSmall", { warmup, runs => TemporaryCursorAliasesBenchmark(256, warmup, runs, 0, 2) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMultiCdxAliasesSpill", { warmup, runs => TemporaryCursorAliasesBenchmark(16384, warmup, runs, 0, 2) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SqlFilters", { warmup, runs => SqlFiltersBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"ExclusiveTableAliases", { warmup, runs => ExclusiveTableAliasesBenchmark(4094, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorAliasesInMemory", { warmup, runs => TemporaryCursorAliasesBenchmark(4094, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorAliasesSpill", { warmup, runs => TemporaryCursorAliasesBenchmark(4095, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMemoSmall", { warmup, runs => TemporaryCursorMemoBenchmark(256, 64, warmup, runs) }})
    // Each 4088-byte memo and its 8-byte header occupy 4 KiB. The FPT header pushes row 256 over 1 MiB.
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMemoBelowLimit", { warmup, runs => TemporaryCursorMemoBenchmark(255, 4088, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMemoSpill", { warmup, runs => TemporaryCursorMemoBenchmark(256, 4088, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMemoLarge", { warmup, runs => TemporaryCursorMemoBenchmark(256, 16384, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMemoAliasesSmall", { warmup, runs => TemporaryCursorAliasesBenchmark(256, warmup, runs, 64) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMemoAliasesLarge", { warmup, runs => TemporaryCursorAliasesBenchmark(256, warmup, runs, 16384) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCursorMemoReplacements", { warmup, runs => TemporaryMemoReplacementsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"FlexMemoConstruction", { warmup, runs => FlexMemoConstructionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"FlexMemoReuse", { warmup, runs => FlexMemoReuseBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"FlexMemoShared", { warmup, runs => FlexMemoSharedBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SparseOptimization", { warmup, runs => SparseOptimizationBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedInOptimization", { warmup, runs => CorrelatedInOptimizationBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"MembershipBitmap", { warmup, runs => MembershipBitmapBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdaptiveMembership", { warmup, runs => AdaptiveMembershipBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SubqueryFields", { warmup, runs => SubqueryFieldsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdaptiveCorrelation", { warmup, runs => AdaptiveCorrelationBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelationReuse", { warmup, runs => CorrelationReuseBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelationRanges", { warmup, runs => CorrelationRangesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelationFiltering", { warmup, runs => CorrelationFilteringBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"QuantifiedComparisons", { warmup, runs => QuantifiedComparisonsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"ExactSelection", { warmup, runs => ExactSelectionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DirectAggregates", { warmup, runs => DirectAggregatesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SharedAggregates", { warmup, runs => SharedAggregatesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RangeAccess", { warmup, runs => RangeAccessBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CompoundPredicates", { warmup, runs => CompoundPredicatesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"EqualityRange", { warmup, runs => EqualityRangeBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdaptivePoints", { warmup, runs => AdaptivePointsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"MultiRange", { warmup, runs => MultiRangeBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinedPredicates", { warmup, runs => JoinedPredicatesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdaptiveCandidatesJoins", { warmup, runs => AdaptiveJoinCandidatesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdaptiveCandidatesSubqueries", { warmup, runs => AdaptiveSubqueryCandidatesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdaptiveCandidatesDml", { warmup, runs => AdaptiveDmlCandidatesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinKeyFiltering", { warmup, runs => JoinKeyFilteringBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinFiltering", { warmup, runs => JoinFilteringBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"BitmapAccess", { warmup, runs => BitmapAccessBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"BitmapAccessPrimitives", { warmup, runs => BitmapAccessPrimitivesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"BitmapAccessAdaptive", { warmup, runs => BitmapAccessAdaptiveBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"BitmapAccessSparseTop", { warmup, runs => BitmapAccessSparseTopBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"OrderedAccess", { warmup, runs => OrderedAccessBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"BitmapDensity", { warmup, runs => BitmapDensityBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"ComparisonPlanning", { warmup, runs => ComparisonPlanningBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreMultiTag", { warmup, runs => RushmoreMultiTagBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreNegatedResidual", { warmup, runs => RushmoreNegatedResidualBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreStandaloneNot", { warmup, runs => RushmoreStandaloneNotBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"XBaseLogical", { warmup, runs => XBaseLogicalBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreIndexedOrDense", { warmup, runs => RushmoreIndexedOrBenchmark(18000, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreIndexedOrSparse", { warmup, runs => RushmoreIndexedOrBenchmark(20, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreTypedOr", { warmup, runs => RushmoreTypedOrBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreBetweenRange", { warmup, runs => RushmoreBetweenRangeBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreInList", { warmup, runs => RushmoreInListBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreLikePrefix", { warmup, runs => RushmoreLikePrefixBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinLookupSetup", { warmup, runs => JoinLookupSetupBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TinyJoinCrossover", { warmup, runs => TinyJoinCrossoverBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"IndexJoin", { warmup, runs => IndexJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"IndexJoinClustered", { warmup, runs => IndexJoinBenchmark(warmup, runs, 20, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"IndexJoinInterleaved", { warmup, runs => IndexJoinBenchmark(warmup, runs, 20) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"IndexJoinOverflow", { warmup, runs => IndexJoinBenchmark(warmup, runs, 100) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinKeySelection", { warmup, runs => JoinKeySelectionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinKeyRecognition", { warmup, runs => JoinKeyRecognitionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinCounts", { warmup, runs => JoinCountsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdaptiveJoin", { warmup, runs => AdaptiveJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"MultiJoinSelection", { warmup, runs => AdaptiveJoinBenchmark(warmup, runs, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"VolatileJoin", { warmup, runs => VolatileJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"LaterJoinPlanning", { warmup, runs => LaterJoinPlanningBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdjacentJoinFiltering", { warmup, runs => AdjacentJoinFilteringBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinReordering", { warmup, runs => JoinReorderingBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinWhereBitmapIndexJoin", { warmup, runs => JoinWhereBitmapIndexJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CommaEquiJoinHash", { warmup, runs => CommaEquiJoinHashBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CardinalityHashOverIndex", { warmup, runs => CardinalityHashOverIndexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AutoIncHashJoin", { warmup, runs => AutoIncHashJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"OrdinaryHashJoin", { warmup, runs => OrdinaryHashJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"HashSpill", { warmup, runs => HashSpillBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedExpression", { warmup, runs => GroupedExpressionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedResults", { warmup, runs => GroupedResultsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedCounts", { warmup, runs => GroupedCountsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedRetention", { warmup, runs => GroupedRetentionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedImplicitOrder", { warmup, runs => GroupedExpressionBenchmark(warmup, runs, FALSE, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"OrderedTop", { warmup, runs => OrderedTopBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"IndexedTop", { warmup, runs => IndexedTopBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TopPercent", { warmup, runs => TopPercentBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"IndexedOrderBy", { warmup, runs => IndexedOrderByBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedPaddedText", { warmup, runs => GroupedPaddedTextBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedCurrency", { warmup, runs => GroupedExpressionBenchmark(warmup, runs, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryDml", { warmup, runs => TemporaryDmlBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryIndexes", { warmup, runs => TemporaryIndexesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryCorrelation", { warmup, runs => TemporaryIndexesBenchmark(warmup, runs, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TemporaryDiskIndexes", { warmup, runs => TemporaryDiskIndexesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"ComplexExpressionIndex", { warmup, runs => ComplexExpressionIndexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreExpressionIndex", { warmup, runs => RushmoreExpressionIndexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreCompositePrefix", { warmup, runs => RushmoreCompositePrefixBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreIsNullIndex", { warmup, runs => RushmoreIsNullIndexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"UnindexedAnsiJoin", { warmup, runs => UnindexedAnsiJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"PureFunctionPrefilteredJoin", { warmup, runs => PureFunctionPrefilteredJoinBenchmark(warmup, runs) }})

    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DmlFailure", { warmup, runs => DmlFailureBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SparseUpdate", { warmup, runs => SparseUpdateBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SparseDelete", { warmup, runs => SparseDeleteBenchmark(warmup, runs) }})

    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SparseUpdateFrom", { warmup, runs => SparseUpdateFromBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AdaptiveDml", { warmup, runs => AdaptiveDmlBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"UpdateFromTargetIndex", { warmup, runs => UpdateFromTargetIndexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DeleteMultiSourceHash", { warmup, runs => DeleteMultiSourceHashBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedDelete", { warmup, runs => CorrelatedDeleteBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedExists", { warmup, runs => CorrelatedExistsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinedExists", { warmup, runs => JoinedExistsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"UnqualifiedCorrelatedExists", { warmup, runs => UnqualifiedCorrelatedExistsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedUnionExists", { warmup, runs => CorrelatedUnionExistsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedUnionIn", { warmup, runs => CorrelatedUnionInBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedUnionSetup", { warmup, runs => CorrelatedUnionSetupBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedUnionScalarMemo", { warmup, runs => CorrelatedUnionScalarMemoBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"InMemoryCorrelatedScalar", { warmup, runs => InMemoryCorrelatedScalarBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"InMemoryCorrelatedIn", { warmup, runs => InMemoryCorrelatedInBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CompoundCorrelatedExists", { warmup, runs => CompoundCorrelatedExistsBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GeneralCorrelatedIn", { warmup, runs => GeneralCorrelatedInBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedScalarWhere", { warmup, runs => CorrelatedScalarWhereBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedScalarHighCard", { warmup, runs => CorrelatedScalarHighCardBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"LeftJoinIndexLookup", { warmup, runs => LeftJoinIndexLookupBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"LeftJoinFanOutHash", { warmup, runs => JoinFanOutBenchmark(warmup, runs, "LEFT", FALSE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"LeftJoinFanOutIndex", { warmup, runs => JoinFanOutBenchmark(warmup, runs, "LEFT", TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinAllocRightHash", { warmup, runs => JoinFanOutBenchmark(warmup, runs, "RIGHT", FALSE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinAllocRightIndex", { warmup, runs => JoinFanOutBenchmark(warmup, runs, "RIGHT", TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinAllocFullHash", { warmup, runs => JoinFanOutBenchmark(warmup, runs, "FULL", FALSE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinAllocFullIndex", { warmup, runs => JoinFanOutBenchmark(warmup, runs, "FULL", TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinAllocHashUnique", { warmup, runs => HashKeyBenchmark(warmup, runs, 2048) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinAllocHashDuplicate", { warmup, runs => HashKeyBenchmark(warmup, runs, 64) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinAllocHashComposite", { warmup, runs => HashKeyBenchmark(warmup, runs, 64, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinAllocGroupedScan", { warmup, runs => GroupedJoinHashBenchmark(warmup, runs, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedJoinHash", { warmup, runs => GroupedJoinHashBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinStreamInner", { warmup, runs => JoinStreamBenchmark(warmup, runs, "Inner") }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinStreamOuter", { warmup, runs => JoinStreamBenchmark(warmup, runs, "Outer") }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinStreamSelective", { warmup, runs => JoinStreamBenchmark(warmup, runs, "Selective") }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinStreamFiltered", { warmup, runs => JoinStreamBenchmark(warmup, runs, "Filtered") }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinStreamGrouped", { warmup, runs => JoinStreamBenchmark(warmup, runs, "Grouped") }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinStreamIndexed", { warmup, runs => JoinStreamBenchmark(warmup, runs, "Indexed") }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"MaterializeDml", { warmup, runs => MaterializeDmlBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"MaterializeSubqueries", { warmup, runs => MaterializeSubqueriesBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SmallerLeftHash", { warmup, runs => SmallerLeftHashBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RiCatalog", { warmup, runs => RiCatalogBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RiCascadeHierarchy", { warmup, runs => RiHierarchyBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RiCascadeSparse", { warmup, runs => RiCascadeBenchmark(warmup, runs, FALSE, 10) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RiCascadeDense", { warmup, runs => RiCascadeBenchmark(warmup, runs, FALSE, 1000) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RiCascadeExpression", { warmup, runs => RiCascadeBenchmark(warmup, runs, TRUE, 1000) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RestrictInsertSmall", { warmup, runs => RestrictInsertBenchmark(100, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RestrictInsertLarge", { warmup, runs => RestrictInsertBenchmark(10000, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TransactionRiCommit", { warmup, runs => RestrictInsertBenchmark(10000, warmup, runs, TRUE) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"VfpSharedLocks", { warmup, runs => VfpSharedLocksBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DurableOpen", { warmup, runs => DurableOpenBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DurableSchema", { warmup, runs => DurableSchemaBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DurablePlacement", { warmup, runs => DurablePlacementBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"DurableRecovery", { warmup, runs => DurableRecoveryBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"Buffering", { warmup, runs => BufferingBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TransactionBatchCommit", { warmup, runs => TransactionBatchCommitBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TransactionCdxRebase", { warmup, runs => TransactionCdxRebaseBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TransactionReindex", { warmup, runs => TransactionReindexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TransactionRollback", { warmup, runs => TransactionRollbackBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TransactionDriverPaths", { warmup, runs => TransactionDriverPaths(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TransactionSingleDatabase", { warmup, runs => TransactionDatabaseBatch(FALSE, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"TransactionMultiDatabase", { warmup, runs => TransactionDatabaseBatch(TRUE, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"PointEqualitySeek", { warmup, runs => PointEqualitySeekBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"NotDeletedFilteredSeek", { warmup, runs => NotDeletedFilteredSeekBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"WideTableInsert", { warmup, runs => WideTableInsertBenchmark(warmup, runs) }})
    LOCAL matched := FALSE AS LOGIC
    FOREACH VAR benchmark IN benchmarks
        IF benchmark:Key:IndexOf(filter, StringComparison.OrdinalIgnoreCase) < 0
            LOOP
        ENDIF
        matched := TRUE
        Console.WriteLine(benchmark:Key)
        IF !listOnly
            LOCAL workload := benchmark:Value AS Action<INT, INT>
            RunInEmbeddedSqlScope({ => workload(warmups, iterations) }, FALSE)
        ENDIF
    NEXT
    IF !matched
        THROW ArgumentException{"No benchmark matches " + filter}
    ENDIF
    RETURN

FUNCTION ReadArgument(args AS List<STRING>, index AS INT, option AS STRING) AS STRING
    IF index >= args:Count .OR. String.IsNullOrWhiteSpace(args[index]) .OR. ;
       args[index]:StartsWith("--", StringComparison.Ordinal)
        THROW ArgumentException{"Missing value for " + option}
    ENDIF
    RETURN args[index]

FUNCTION ReadCount(args AS List<STRING>, index AS INT, option AS STRING, minimum AS INT) AS INT
    IF !Int32.TryParse(ReadArgument(args, index, option), NumberStyles.None, CultureInfo.InvariantCulture, OUT VAR count) ;
       .OR. count < minimum
        THROW ArgumentException{i"{option} requires an integer of at least {minimum}"}
    ENDIF
    RETURN count

FUNCTION ReportBenchmark(query AS STRING, resultAlias AS STRING, warmups AS INT, iterations AS INT, ;
    verifyResult AS Action, compareBaseline AS LOGIC, captureDiagnostics := NULL AS Func<LOGIC, Action>) AS VOID
    LOCAL optimized := MeasureBenchmark(query, resultAlias, warmups, iterations, FALSE, verifyResult, captureDiagnostics) AS REAL8
    IF compareBaseline
        LOCAL baseline := MeasureBenchmark(query, resultAlias, warmups, iterations, TRUE, verifyResult, captureDiagnostics) AS REAL8
        Console.WriteLine(i"  Optimized median {optimized:F3} ms, baseline median {baseline:F3} ms")
        IF optimized > 0
            Console.WriteLine(i"  Baseline / optimized {baseline / optimized:F2}x")
        ENDIF
    ELSE
        Console.WriteLine(i"  Median {optimized:F3} ms")
    ENDIF
    RETURN

FUNCTION AllocationCounter() AS Func<INT64>
    // The .NET 4.7 reference assemblies predate this optional runtime counter.
    VAR counter := typeof(GC):GetMethod("GetAllocatedBytesForCurrentThread")
    LOCAL allocated := NULL AS Func<INT64>
    IF counter != NULL
        allocated := (Func<INT64>)counter:CreateDelegate(typeof(Func<INT64>))
    ENDIF
    RETURN allocated

FUNCTION MeasureBenchmark(query AS STRING, resultAlias AS STRING, warmups AS INT, iterations AS INT, ;
    disableOptimizations AS LOGIC, verifyResult AS Action, captureDiagnostics AS Func<LOGIC, Action>) AS REAL8
    RETURN MeasureStatement({ => __SqlSelect(query) }, resultAlias, warmups, iterations, ;
        disableOptimizations, verifyResult, captureDiagnostics)

STATIC FUNCTION MeasureStatement(execute AS Action, resultAlias AS STRING, warmups AS INT, iterations AS INT, ;
    disableOptimizations AS LOGIC, verifyResult AS Action, captureDiagnostics AS Func<LOGIC, Action>) AS REAL8
    AppContext.SetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, disableOptimizations)
    LOCAL samples := List<REAL8>{iterations} AS List<REAL8>
    VAR allocations := List<REAL8>{iterations}
    VAR allocated := AllocationCounter()
    LOCAL timer := Stopwatch{} AS Stopwatch
    FOR VAR sample := -warmups TO iterations - 1
        LOCAL verifyDiagnostics := NULL AS Action
        IF captureDiagnostics != NULL
            verifyDiagnostics := captureDiagnostics(disableOptimizations)
        ENDIF

        TRY
            VAR before := IIF(allocated == NULL, 0L, allocated())
            timer:Restart()
            execute()
            timer:Stop()
            IF sample >= 0
                IF allocated != NULL
                    allocations:Add((REAL8)(allocated() - before))
                ENDIF
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            IF resultAlias != NULL
                IF !Used(resultAlias)
                    THROW Exception{"Expected result cursor " + resultAlias}
                ENDIF
                DbSelectArea(resultAlias)
            ENDIF
            verifyResult()
            IF verifyDiagnostics != NULL
                verifyDiagnostics()
            ENDIF
        FINALLY
            IF resultAlias != NULL .AND. Used(resultAlias)
                DbCloseArea(resultAlias)
            ENDIF
        END TRY
    NEXT

    IF allocations:Count > 0
        VAR label := IIF(disableOptimizations, "Baseline", "Optimized")
        Console.WriteLine(i"  {label} median {SampleMedian(allocations):F0} allocated bytes")
    ENDIF
    RETURN SampleMedian(samples)

FUNCTION SampleMedian(samples AS List<REAL8>) AS REAL8
    LOCAL iterations := samples:Count AS INT
    samples:Sort()
    LOCAL middle := (INT)(iterations / 2) AS INT
    IF iterations % 2 == 0
        RETURN (samples[middle - 1] + samples[middle]) / 2
    ENDIF
    RETURN samples[middle]

STATIC FUNCTION FoxFieldReadsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR reads := 100000
    LOCAL measure := { label, explicitLocal, expected =>
        VAR checksum := 0
        VAR elapsed := MeasureStatement({ => checksum := ReadFoxField(explicitLocal, reads) }, ;
            NULL, warmups, iterations, FALSE, { =>
                IF checksum != expected * reads
                    THROW Exception{i"Unexpected {label} checksum {checksum}"}
                ENDIF
            }, NULL)
        Console.WriteLine(i"  {label}: {reads} reads median {elapsed:F3} ms, checksum {checksum}")
    } AS Action<STRING, LOGIC, INT>

    DbSelectArea(0)
    measure("No work area", FALSE, 3)
    CREATE CURSOR foxmiss (id I)
    INSERT INTO foxmiss VALUES (7)
    measure("Field miss", FALSE, 3)
    CREATE CURSOR foxhit (qty I)
    INSERT INTO foxhit VALUES (7)
    measure("Field hit", FALSE, 7)
    measure("Explicit m.qty", TRUE, 3)
    RETURN

#pragma options("fox3", on)
#pragma options("undeclared", on)
STATIC FUNCTION ReadFoxField(explicitLocal AS LOGIC, reads AS INT) AS INT
    LOCAL qty := 3 AS INT
    VAR total := 0
    IF m.explicitLocal
        FOR VAR n := 1 TO m.reads
            total += m.qty
        NEXT
    ELSE
        FOR VAR n := 1 TO m.reads
            total += qty
        NEXT
    ENDIF
    RETURN total
#pragma options("undeclared", default)
#pragma options("fox3", default)

STATIC FUNCTION MacroOverloadsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    LOCAL measure := { expression, expected =>
        Console.WriteLine("  " + expression)
        LOCAL block AS XSharp._Codeblock
        VAR elapsed := MeasureStatement({ =>
            FOR VAR i := 1 TO 200
                block := MCompile(expression)
            NEXT
        }, NULL, warmups, iterations, FALSE, { =>
            IF MExec(block) != expected
                THROW Exception{"Unexpected result for " + expression}
            ENDIF
        }, NULL)
        Console.WriteLine(i"  200 compilations median {elapsed:F3} ms")
    } AS Action<STRING, USUAL>
    measure("MOD(-5,3)", 1)
    measure("TRANSFORM(1,'99')", Transform(1,"99"))
    measure("XSharp.Core.Functions.MOD(-5,3)", -2)
    RETURN

INTERNAL DELEGATE ProbePredicate(area AS XSharp.RDD.IRdd, expression AS XSharp.Parsers.SqlExpressionContext, ;
    rows OUT RecordBitmap) AS LOGIC
INTERNAL DELEGATE BindPredicate(expression AS XSharp.Parsers.SqlExpressionContext, area AS XSharp.RDD.IRdd) AS XSharp.Parsers.SqlExpressionContext

STATIC FUNCTION MeasureDbEval(predicate AS CODEBLOCK, expected AS INT, warmups AS INT, iterations AS INT, ;
    writeMatches := FALSE AS LOGIC) AS VOID
    Console.WriteLine("  DbEval " + predicate:ToString() + IIF(writeMatches, " edit all matches", " order " + OrdName()))
    FOREACH VAR disabled IN <LOGIC>{TRUE, FALSE}
        VAR count := 0
        LOCAL action := {|| count += 1} AS CODEBLOCK
        IF writeMatches
            action := {|| count += 1, FieldPut(2, 3 - (INT)FieldGet(2))}
        ENDIF
        VAR elapsed := MeasureStatement({ =>
            count := 0
            DbEval(action, predicate, NIL, NIL, NIL, FALSE, disabled)
        }, NULL, warmups, iterations, disabled, { =>
            IF count != expected .OR. RuntimeState.Tally != expected .OR. !Eof()
                THROW Exception{"Incorrect DbEval result"}
            ENDIF
        }, NULL)
        Console.WriteLine(i"  DbEval median {elapsed:F3} ms")
    NEXT
    RETURN

STATIC FUNCTION XBaseLogicalBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR previousDelta := RuntimeState.FloatDelta
    VAR deletedSetting := SetDeleted(FALSE)
    TRY
        RuntimeState.FloatDelta := 0
        MeasureXBaseLogical("DBFVFP", "I", 4, warmups, iterations)
        MeasureXBaseLogical("DBFCDX", "N", 9, warmups, iterations)
    FINALLY
        RuntimeState.FloatDelta := previousDelta
        SetDeleted(deletedSetting)
    END TRY
    RETURN

STATIC FUNCTION MeasureXBaseLogical(driver AS STRING, kind AS STRING, width AS INT, warmups AS INT, iterations AS INT) AS VOID
    Console.WriteLine("  " + driver)
    VAR path := System.IO.Path.Combine(SetDefault(), driver + ".dbf")
    IF !DbCreate(path, {{"id", kind, width, 0}, {"grp", kind, width, 0}}, driver, TRUE, "items")
        THROW Exception{"Cannot create predicate table"}
    ENDIF
    FOR VAR i := 1 TO 4096
        DbAppend()
        FieldPut(1, i % 64)
        FieldPut(2, i % 4)
    NEXT
    IF !OrdCreate(path + ".cdx", "byid", "id", {|| FieldGet(1)}, FALSE) .OR. ;
       !OrdCreate(path + ".cdx", "bygrp", "grp", {|| FieldGet(2)}, FALSE)
        THROW Exception{"Cannot create predicate tags"}
    ENDIF
    OrdSetFocus(0)
    // Keep reflection outside all measurements.
    VAR assembly := TYPEOF(RecordBitmap):Assembly
    VAR flags := System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static
    VAR binder := assembly:GetType("XSharp.Data.Query.XBasePredicateBinder", TRUE):GetMethod("Bind", flags)
    VAR bind := (BindPredicate)binder:CreateDelegate(TYPEOF(BindPredicate))
    VAR methodInfo := assembly:GetType("XSharp.Data.Query.XBasePredicateOptimizer", TRUE):GetMethod("TryGetCandidates", flags)
    VAR probe := (ProbePredicate)methodInfo:CreateDelegate(TYPEOF(ProbePredicate))
    VAR area := RuntimeState.DataSession:CurrentWorkarea
    LOCAL measure := { source, expected =>
        Console.WriteLine("  " + source)
        LOCAL tree AS XSharp.Parsers.SqlExpressionContext
        VAR parseTime := MeasureStatement({ =>
            FOR VAR n := 1 TO 1000
                XSharp.Parsers.ExpressionParser.TryParse(source, OUT tree)
            NEXT
        }, NULL, warmups, iterations, FALSE, { =>
            IF tree == NULL
                THROW Exception{"Expression parse failed"}
            ENDIF
        }, NULL)
        Console.WriteLine(i"  1000 parses median {parseTime:F3} ms")
        LOCAL bound AS XSharp.Parsers.SqlExpressionContext
        VAR bindTime := MeasureStatement({ =>
            FOR VAR n := 1 TO 1000
                bound := bind(tree, area)
            NEXT
        }, NULL, warmups, iterations, FALSE, { =>
            IF bound == NULL
                THROW Exception{"Predicate binding declined"}
            ENDIF
        }, NULL)
        Console.WriteLine(i"  1000 bindings median {bindTime:F3} ms")
        LOCAL bitmap AS RecordBitmap
        VAR elapsed := MeasureStatement({ =>
            FOR VAR n := 1 TO 20
                IF !probe(area, tree, OUT bitmap)
                    THROW Exception{"Predicate probe declined"}
                ENDIF
            NEXT
        }, NULL, warmups, iterations, FALSE, { =>
            IF bitmap:CountMatches() != expected
                THROW Exception{"Incorrect predicate count"}
            ENDIF
        }, NULL)
        Console.WriteLine(i"  20 probes median {elapsed:F3} ms")
    } AS Action<STRING, INT>
    VAR previous := RuntimeState.Optimize
    VAR implicitFields := RuntimeState.XBaseOptimizeImplicitFields
    TRY
        RuntimeState.Optimize := TRUE
        measure("items->id=5", 64)
        RuntimeState.XBaseOptimizeImplicitFields := TRUE
        measure("id=5", 64)
        measure("items.id=5", 64)
        measure("id>=5 .AND. items.id<8", 192)
        measure("items->id=(-5)", 0)
        measure(".NOT..N. .AND. items->id=5 .OR. .F.", 64)
        measure("items->id=5 .AND. .F.", 0)
        measure("items->id=5 .XOR. items->grp=1", 960)
        measure("id <> 5", 4032)
        MeasureDbEval({|| items->id = 5}, 64, warmups, iterations)
        VAR threshold := 5
        MeasureDbEval({|| items->id = threshold}, 64, warmups, iterations)
        MeasureDbEval({|| items->id >= 5 .AND. items->id < 8}, 192, warmups, iterations)
        MeasureDbEval({|| items->id <> 5}, 4032, warmups, iterations)
        MeasureDbEval({|| items->id = 5 .AND. FieldGet(1) > 0}, 64, warmups, iterations)
        MeasureDbEval({|| FieldGet(1) = 5}, 64, warmups, iterations)
        DbSetFilter({|| items->id = 5}, "id = 5")
        TRY
            MeasureDbEval({|| TRUE}, 64, warmups, iterations)
        FINALLY
            DbClearFilter()
        END TRY
        OrdSetFocus("bygrp")
        MeasureDbEval({|| items->id = 5}, 64, warmups, iterations)
        OrdSetFocus(0)
        MeasureDbEval({|| items->id = 5}, 64, warmups, iterations, TRUE)

        // Keep the original record width and tag count for the integer workloads.
        IF !OrdCreate(path + ".cdx", "product", "id * grp", {|| FieldGet(1) * FieldGet(2)}, FALSE)
            THROW Exception{"Cannot create product tag"}
        ENDIF
        MeasureDbEval({|| items->id * items->grp > 180}, 64, warmups, iterations)
        OrdSetFocus(0)
        MeasureDbEval({|| items->id * items->grp > 180}, 64, warmups, iterations)
        DbCloseArea("items")
        path := System.IO.Path.Combine(SetDefault(), driver + "_typed.dbf")
        IF !DbCreate(path, {{"qty", "N", 12, 2}, {"dayval", "D", 8, 0}, ;
                {"active", "L", 1, 0}, {"code", "C", 4, 0}}, driver, TRUE, "items")
            THROW Exception{"Cannot create typed predicate table"}
        ENDIF
        area := RuntimeState.DataSession:CurrentWorkarea
        FOR VAR i := 1 TO 4096
            DbAppend()
            FieldPut(1, (i % 64) + 0.25)
            FieldPut(2, DATE{2024, 1, 1} + i % 64)
            FieldPut(3, i % 64 == 5)
            FieldPut(4, IIF(i % 64 == 5, "abcd", "xyz"))
        NEXT
        IF !OrdCreate(path + ".cdx", "byqty", "qty", {|| FieldGet(1)}, FALSE) .OR. ;
           !OrdCreate(path + ".cdx", "byday", "dayval", {|| FieldGet(2)}, FALSE) .OR. ;
           !OrdCreate(path + ".cdx", "byactive", "active", {|| FieldGet(3)}, FALSE) .OR. ;
           !OrdCreate(path + ".cdx", "bycode", "code", {|| FieldGet(4)}, FALSE)
            THROW Exception{"Cannot create typed predicate tags"}
        ENDIF
        OrdSetFocus(0)
        measure("qty >= 5.25 AND qty < 8.25", 192)
        measure("dayval = {^2024-02-29}", 64)
        measure("active", 64)
        measure("code == 'abcd'", 64)
        IF !OrdCreate(path + ".cdx", "byupper", "UPPER(code)", {|| Upper((STRING)FieldGet(4))}, FALSE)
            THROW Exception{"Cannot create expression tag"}
        ENDIF
        OrdSetFocus(0)
        VAR oldCollation := SetCollation("ORDINAL")
        TRY
            MeasureDbEval({|| Upper(items->code) == "ABCD"}, 64, warmups, iterations)
        FINALLY
            SetCollation(oldCollation)
        END TRY
    FINALLY
        RuntimeState.XBaseOptimizeImplicitFields := implicitFields
        RuntimeState.Optimize := previous
        IF Used("items")
            DbCloseArea("items")
        ENDIF
    END TRY
    RETURN

STATIC FUNCTION BitmapAccessPrimitivesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    FOREACH VAR pct IN <INT>{1, 90, 100}
        VAR bitmap := RecordBitmap{}
        bitmap:Length := 1000003
        VAR matches := 0
        LOCAL expected := 0 AS INT64
        FOR VAR n := 1 TO bitmap:Length
            IF n * 37 % 100 < pct
                bitmap:SetMatchState(n, RecordBitmap.RecordMatchState.Match)
                expected += n
                matches++
            ENDIF
        NEXT
        Console.WriteLine(i"  {pct}% matches, " + bitmap:Length:ToString() + " bits")
        VAR count := 0
        VAR allMatched := FALSE
        VAR elapsed := MeasureStatement({ =>
            count := bitmap:CountMatches()
            allMatched := bitmap:IsAllMatch()
        }, NULL, warmups, iterations, FALSE, { =>
            IF count != matches .OR. allMatched != (pct == 100)
                THROW Exception{"Unexpected bitmap count"}
            ENDIF
        }, NULL)
        Console.WriteLine(i"  CountMatches and IsAllMatch median {elapsed:F3} ms")
        LOCAL checksum := 0 AS INT64
        elapsed := MeasureStatement({ =>
            checksum := 0
            VAR n := bitmap:NextMatch(1)
            DO WHILE n > 0
                checksum += n
                n := bitmap:NextMatch(n + 1)
            ENDDO
        }, NULL, warmups, iterations, FALSE, { =>
            IF checksum != expected
                THROW Exception{"Unexpected bitmap traversal checksum"}
            ENDIF
        }, NULL)
        Console.WriteLine(i"  NextMatch median {elapsed:F3} ms")
    NEXT
    RETURN

STATIC FUNCTION BitmapDensityBenchmark(warmups AS INT, iterations AS INT) AS VOID
    FOREACH VAR physical IN <LOGIC>{FALSE, TRUE}
        SET DELETED OFF
        IF physical
            CREATE TABLE density FREE (id I)
        ELSE
            CREATE CURSOR density (id I)
        ENDIF
        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        FOR VAR n := 1 TO 10000
            DbAppend()
            FieldPut(1, n)
            IF n % 13 == 0 .AND. !rdd:Delete()
                THROW Exception{"Cannot mark density row deleted"}
            ENDIF
        NEXT
        FOREACH VAR hideDeleted IN <LOGIC>{FALSE, TRUE}
            SetDeleted(hideDeleted)
            FOREACH VAR clustered IN <LOGIC>{FALSE, TRUE}
                VAR storage := IIF(physical, "DBF", "Memory")
                VAR layout := IIF(clustered, "Clustered", "Interleaved")
                Console.WriteLine(i"  {storage} {layout}, SET DELETED {hideDeleted}")
                FOREACH VAR pct IN <INT>{1, 25, 50, 75, 90, 100}
                    VAR bitmap := RecordBitmap{}
                    bitmap:Length := 10000
                    VAR matches := 0
                    VAR expected := 0
                    FOR VAR n := 1 TO bitmap:Length
                        IF IIF(clustered, n <= pct * 100, n * 37 % 100 < pct)
                            bitmap:SetMatchState(n, RecordBitmap.RecordMatchState.Match)
                            IF !hideDeleted .OR. n % 13 != 0
                                matches++
                                expected += n
                            ENDIF
                        ENDIF
                    NEXT
                    VAR direct := TimeBitmapWalk(rdd, bitmap, TRUE, matches, expected, warmups, iterations)
                    VAR scanTime := TimeBitmapWalk(rdd, bitmap, FALSE, matches, expected, warmups, iterations)
                    Console.WriteLine(i"  {pct}% median GoTo {direct:F3} ms, Skip {scanTime:F3} ms")
                NEXT
            NEXT
        NEXT
        DbCloseArea("density")
    NEXT
    RETURN

STATIC FUNCTION TimeBitmapWalk(rdd AS XSharp.RDD.IRdd, bitmap AS RecordBitmap, direct AS LOGIC, ;
        matches AS INT, expected AS INT, warmups AS INT, iterations AS INT) AS REAL8
    VAR samples := List<REAL8>{iterations}
    VAR timer := Stopwatch{}
    VAR hideDeleted := SetDeleted()
    FOR VAR sample := -warmups TO iterations - 1
        VAR count := 0
        VAR checksum := 0
        timer:Restart()
        IF direct
            VAR n := bitmap:NextMatch(1)
            DO WHILE n > 0
                IF !rdd:GoTo((DWORD)n) .OR. rdd:EoF
                    THROW Exception{"Density GoTo failed"}
                ENDIF
                IF !hideDeleted .OR. !rdd:Deleted
                    count++
                    checksum += (INT)rdd:GetValue(1)
                ENDIF
                n := bitmap:NextMatch(n + 1)
            ENDDO
        ELSE
            IF !rdd:GoTop()
                THROW Exception{"Density GoTop failed"}
            ENDIF
            DO WHILE !rdd:EoF
                IF bitmap:GetMatchState((INT)rdd:RecNo) == RecordBitmap.RecordMatchState.Match
                    count++
                    checksum += (INT)rdd:GetValue(1)
                ENDIF
                IF !rdd:Skip(1)
                    THROW Exception{"Density Skip failed"}
                ENDIF
            ENDDO
        ENDIF
        timer:Stop()
        IF count != matches .OR. checksum != expected
            THROW Exception{"Unexpected density traversal count or checksum"}
        ENDIF
        IF sample >= 0
            samples:Add(timer:Elapsed:TotalMilliseconds)
        ENDIF
    NEXT
    RETURN SampleMedian(samples)

STATIC FUNCTION TemporaryMemoReplacementsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR memo_writer (Notes M)
    VAR first := STRING{c'x', 4096}
    VAR second := STRING{c'y', 4096}
    INSERT INTO memo_writer VALUES (second)
    VAR value := second
    VAR writer := RuntimeState.Workareas:CurrentWorkarea
    VAR stream := (System.IO.FileStream)writer:Info(DBI_MEMOSTREAM, NULL)
    VAR allocated := AllocationCounter()
    VAR timer := Stopwatch{}
    FOREACH VAR attached IN <LOGIC>{FALSE, TRUE}
        IF attached .AND. !CoreDb.UseCursorAgain(TRUE, writer, "memo_reader")
            THROW InvalidOperationException{"Could not attach a memo reader"}
        ENDIF
        VAR reader := RuntimeState.Workareas:CurrentWorkarea
        VAR samples := List<REAL8>{iterations}
        VAR growth := List<REAL8>{iterations}
        VAR allocations := List<REAL8>{iterations}
        FOR VAR sample := -warmups TO iterations - 1
            VAR length := stream:Length
            VAR before := IIF(allocated == NULL, 0L, allocated())
            timer:Restart()
            // An odd number of replacements changes the expected value between samples.
            FOR VAR n := 1 TO 101
                value := IIF(Object.ReferenceEquals(value, first), second, first)
                IF !writer:PutValue(1, value) .OR. !writer:GoCold()
                    THROW InvalidOperationException{"Memo replacement failed"}
                ENDIF
            NEXT
            timer:Stop()
            IF sample >= 0
                IF allocated != NULL
                    allocations:Add((REAL8)(allocated() - before))
                ENDIF
                samples:Add(timer:Elapsed:TotalMilliseconds)
                growth:Add((REAL8)(stream:Length - length))
            ENDIF
            IF (STRING)reader:GetValue(1) != value
                THROW Exception{"Unexpected memo after replacement"}
            ENDIF
        NEXT
        Console.WriteLine(i"  101 replacements, reader attached = {attached}, median {SampleMedian(samples):F3} ms, FPT growth {SampleMedian(growth):F0} bytes")
        IF allocations:Count > 0
            Console.WriteLine(i"  Median {SampleMedian(allocations):F0} allocated bytes")
        ENDIF
    NEXT
    RETURN

STATIC FUNCTION FlexMemoConstructionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    FOREACH VAR createDriver IN <Func<XSharp.RDD.DBF>>{ ;
        { => XSharp.RDD.DBFFPT{} }, { => XSharp.RDD.DBFCDX{} }, ;
        { => XSharp.RDD.DBFMEMO{} }, { => XSharp.RDD.DBFMEMOCDX{} }}
        USING VAR sample := createDriver()
        Console.WriteLine("  " + sample:Driver)
        VAR elapsed := MeasureStatement({ =>
            FOR VAR i := 1 TO 1000
                USING VAR driver := createDriver()
            NEXT
        }, NULL, warmups, iterations, FALSE, { => }, NULL)
        Console.WriteLine(i"  1000 driver constructions, median {elapsed:F3} ms")
    NEXT
    RETURN

STATIC FUNCTION FlexMemoSharedBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR reuse := RuntimeState.MemoReuse
    VAR readLock := RuntimeState.MemoReadLock
    TRY
        RuntimeState.MemoReuse := TRUE
        FOREACH VAR locked IN <LOGIC>{FALSE, TRUE}
            RuntimeState.MemoReadLock := locked
            Console.WriteLine(i"  Shared DBFVFP, MemoReadLock = {locked}, MemoReuse = True")
            FlexMemoReuseBenchmark(warmups, iterations, TRUE)
            DbCloseArea()
        NEXT
    FINALLY
        RuntimeState.MemoReadLock := readLock
        RuntimeState.MemoReuse := reuse
    END TRY
    RETURN

STATIC FUNCTION FlexMemoReuseBenchmark(warmups AS INT, iterations AS INT, shared := FALSE AS LOGIC) AS VOID
    VAR tableName := IIF(shared .AND. RuntimeState.MemoReadLock, "flexlock", "flexbench")
    CREATE TABLE (tableName) FREE (Notes M, Marker M)
    VAR small := STRING{c'x', 4088}
    VAR large := STRING{c'y', 8184}
    FOR VAR row := 1 TO 256
        VAR initial := IIF(row % 2 == 0, small, large)
        VAR marker := "keep-" + row:ToString()
        INSERT INTO (tableName) VALUES (initial, marker)
    NEXT
    IF shared
        VAR path := (STRING)DbInfo(DBI_FULLPATH)
        DbCloseArea()
        IF !DbUseArea(TRUE, "DBFVFP", path, tableName, TRUE, FALSE)
            THROW InvalidOperationException{"Cannot open shared memo table"}
        ENDIF
    ENDIF
    VAR writer := RuntimeState.Workareas:CurrentWorkarea
    IF shared
        // Keep the row stationary to isolate the cost of refreshing its memo pointer.
        DbGoTop()
        VAR total := 0
        VAR reads := MeasureStatement({ =>
            total := 0
            FOR VAR n := 1 TO 500
                total += ((STRING)writer:GetValue(1)):Length
            NEXT
        }, NULL, warmups, iterations, FALSE, { =>
            IF total != 500 * large:Length .OR. !(large == (STRING)writer:GetValue(1))
                THROW InvalidOperationException{"Unexpected shared memo contents"}
            ENDIF
        }, NULL)
        Console.WriteLine(i"  500 repeated memo reads, median {reads:F3} ms")
        IF !FLock()
            THROW InvalidOperationException{"Cannot lock shared memo table for replacements"}
        ENDIF
    ENDIF
    VAR stream := (System.IO.FileStream)writer:Info(DBI_MEMOSTREAM, NULL)
    VAR length := stream:Length
    VAR pass := 0
    // Alternate sizes so half the rows outgrow their old block on every pass.
    VAR elapsed := MeasureStatement({ =>
        pass++
        FOR VAR row := 1 TO 256
            VAR value := IIF((row + pass) % 2 == 0, small, large)
            IF !writer:GoTo((DWORD)row) .OR. !writer:PutValue(1, value) .OR. !writer:GoCold()
                THROW InvalidOperationException{"Memo replacement failed"}
            ENDIF
        NEXT
    }, NULL, warmups, iterations, FALSE, { =>
        IF pass == warmups
            length := stream:Length
        ENDIF
        FOR VAR row := 1 TO 256
            VAR expected := IIF((row + pass) % 2 == 0, small, large)
            IF !writer:GoTo((DWORD)row) .OR. !(expected == (STRING)writer:GetValue(1)) .OR. ;
                    !("keep-" + row:ToString() == (STRING)writer:GetValue(2))
                THROW InvalidOperationException{"Unexpected memo after replacement"}
            ENDIF
        NEXT
    }, NULL)
    Console.WriteLine(i"  256 replacements, median {elapsed:F3} ms, FPT growth over {iterations} passes {stream.Length - length} bytes")
    RETURN

FUNCTION DmlFailureBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR path := System.IO.Path.Combine(SetDefault(), "dml_failure.dbc")
    IF !XSharp.RDD.Dbc.Create(path) .OR. !XSharp.RDD.Dbc.Open(path, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Cannot create DML benchmark database"}
    ENDIF
    XSharp.RDD.Dbc.Select("dml_failure")
    CREATE TABLE checkedrows (id I PRIMARY KEY, qty I CHECK qty <= 1000)
    CREATE CURSOR feed (id I, qty I)
    FOR VAR row := 1 TO 1000
        INSERT INTO feed VALUES (row, row)
    NEXT
    VAR inserts := List<REAL8>{}
    VAR updates := List<REAL8>{}
    VAR failures := List<REAL8>{}
    FOR VAR run := 1 TO warmups + iterations
        BEGIN TRANSACTION
        VAR timer := Stopwatch.StartNew()
        INSERT INTO checkedrows SELECT * FROM feed ORDER BY id
        timer:Stop()
        IF run > warmups
            inserts:Add(timer:Elapsed.TotalMilliseconds)
        ENDIF
        timer:Restart()
        UPDATE checkedrows SET qty = qty - 1
        timer:Stop()
        IF run > warmups
            updates:Add(timer:Elapsed.TotalMilliseconds)
        ENDIF
        timer:Restart()
        TRY
            UPDATE checkedrows SET qty = qty + 2
            THROW InvalidOperationException{"Expected failure on final row"}
        CATCH ex AS Error
            timer:Stop()
            IF ex:SubCode != 1582u
                THROW
            ENDIF
        END TRY
        IF run > warmups
            failures:Add(timer:Elapsed.TotalMilliseconds)
        ENDIF
        SELECT checkedrows
        GO 999
        IF (INT)FieldGet(2) != 1000
            THROW InvalidOperationException{"Lost successful prefix"}
        ENDIF
        GO 1000
        IF (INT)FieldGet(2) != 999
            THROW InvalidOperationException{"Modified rejected row"}
        ENDIF
        ROLLBACK
    NEXT
    Console.WriteLine(i"  1000 rows, median insert-select {SampleMedian(inserts):F3} ms, update {SampleMedian(updates):F3} ms, late rejection {SampleMedian(failures):F3} ms")
    RETURN

FUNCTION SparseUpdateBenchmark(warmups AS INT, iterations AS INT) AS VOID
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    TRY
        SET OPTIMIZE ON
        CREATE CURSOR sparse_update (Id I, Qty I)
        FOR LOCAL rowNumber := 1 AS INT TO 20000
            INSERT INTO sparse_update VALUES (rowNumber, 0)
        NEXT
        INDEX ON Id TAG sparse_id
        FOR LOCAL mode := 1 AS INT TO 2
            VAR indexed := mode == 1
            AppContext.SetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, !indexed)
            VAR samples := List<REAL8>{iterations}
            VAR timer := Stopwatch{}
            FOR LOCAL sample := -warmups TO iterations - 1
                VAR seeks := QueryOptimizerIndexSeekCount()
                timer:Restart()
                UPDATE sparse_update SET Qty = 1 WHERE Id = 17000
                timer:Stop()
                IF _TALLY != 1 .OR. (QueryOptimizerIndexSeekCount() > seeks) != indexed
                    THROW Exception{"Unexpected UPDATE tally or access path"}
                ENDIF
                IF sample >= 0
                    samples:Add(timer:Elapsed:TotalMilliseconds)
                ENDIF
                UPDATE sparse_update SET Qty = 0 WHERE Id = 17000
            NEXT
            VAR label := IIF(indexed, "Indexed (1 candidate)", "Scan (20000 candidates)")
            Console.WriteLine(i"  {label} median {SampleMedian(samples):F3} ms")
        NEXT
    FINALLY
        RuntimeState.Optimize := previousOptimize
    END TRY
    RETURN

FUNCTION SparseDeleteBenchmark(warmups AS INT, iterations AS INT) AS VOID
    LOCAL previousOptimize := RuntimeState.Optimize AS LOGIC
    TRY
        SET OPTIMIZE ON
        CREATE CURSOR sparse_delete (Id I)
        FOR LOCAL rowNumber := 1 AS INT TO 20000
            INSERT INTO sparse_delete VALUES (rowNumber)
        NEXT
        INDEX ON Id TAG sparse_id
        FOR LOCAL mode := 1 AS INT TO 2
            VAR indexed := mode == 1
            AppContext.SetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, !indexed)
            VAR samples := List<REAL8>{iterations}
            VAR timer := Stopwatch{}
            FOR LOCAL sample := -warmups TO iterations - 1
                VAR seeks := QueryOptimizerIndexSeekCount()
                timer:Restart()
                DELETE FROM sparse_delete WHERE Id = 17000
                timer:Stop()
                IF _TALLY != 1 .OR. (QueryOptimizerIndexSeekCount() > seeks) != indexed
                    THROW Exception{"Unexpected DELETE tally or access path"}
                ENDIF
                IF sample >= 0
                    samples:Add(timer:Elapsed:TotalMilliseconds)
                ENDIF
                IF RecNo() != IIF(indexed, 17000, 20000)
                    THROW Exception{"Unexpected final DELETE position"}
                ENDIF
                DbGoTo(17000)
                IF !Deleted()
                    THROW Exception{"DELETE changed an unexpected record"}
                ENDIF
                RECALL
            NEXT
            VAR label := IIF(indexed, "Indexed (1 candidate)", "Scan (20000 candidates)")
            Console.WriteLine(i"  {label} median {SampleMedian(samples):F3} ms")
        NEXT
    FINALLY
        RuntimeState.Optimize := previousOptimize
    END TRY
    RETURN

STATIC FUNCTION TemporaryDmlBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR saved := RuntimeState.SqlOptimizeTemporaryIndexes
    CREATE CURSOR ti_target (Id I, Hi I, Qty I)
    CREATE CURSOR ti_source (Id I)
    TRY
        FOR VAR i := 1 TO 512
            INSERT INTO ti_source VALUES (i)
            IF i <= 128
                INSERT INTO ti_target VALUES (i, i + 2, 0)
            ENDIF
        NEXT
        FOREACH VAR enabled IN <LOGIC>{FALSE, TRUE}
            RuntimeState.SqlOptimizeTemporaryIndexes := enabled
            VAR elapsed := MeasureStatement({ =>
                UPDATE ti_target SET Qty = s.Id FROM ti_source s WHERE s.Id >= ti_target.Id AND s.Id < ti_target.Hi
            }, NULL, warmups, iterations, FALSE, { =>
                IF _TALLY != 128
                    THROW Exception{"Unexpected temporary UPDATE tally"}
                ENDIF
                DbSelectArea("ti_target")
                DbGoTo(128)
                IF (INT)FieldGet(3) != 128
                    THROW Exception{"Unexpected temporary UPDATE match"}
                ENDIF
            }, NULL)
            Console.WriteLine(i"  SqlOptimizeTemporaryIndexes = {enabled}, median {elapsed:F3} ms")
        NEXT
    FINALLY
        RuntimeState.SqlOptimizeTemporaryIndexes := saved
        USE IN ti_target
        USE IN ti_source
    END TRY
    RETURN

FUNCTION SparseUpdateFromBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_upd_target (Id I, Qty I)
    CREATE CURSOR bench_upd_source (Id I, Delta I)
    FOR LOCAL rowNumber := 1 AS INT TO 500
        INSERT INTO bench_upd_target VALUES (rowNumber, 0)
        INSERT INTO bench_upd_source VALUES (1000 - rowNumber, rowNumber)
    NEXT

    FOREACH VAR useHash IN <LOGIC>{TRUE, FALSE}
        AppContext.SetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, !useHash)
        VAR samples := List<REAL8>{iterations}
        VAR timer := Stopwatch{}
        FOR LOCAL sample := -warmups AS INT TO iterations - 1
            VAR before := SqlOptimizationCount("HashJoins")
            timer:Restart()
            UPDATE bench_upd_target SET Qty = bench_upd_source.Delta FROM bench_upd_source ;
                WHERE bench_upd_target.Id = bench_upd_source.Id
            timer:Stop()
            VerifySqlOptimization("HashJoins", before)
            IF _TALLY != 1
                THROW Exception{"Unexpected UPDATE FROM tally"}
            ENDIF
            ("bench_upd_target")->DbGoto(500)
            IF bench_upd_target->Qty != 500
                THROW Exception{"UPDATE FROM changed an unexpected record"}
            ENDIF
            IF sample >= 0
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            UPDATE bench_upd_target SET Qty = 0 WHERE Id = 500
        NEXT
        VAR label := IIF(useHash, "Hash join", "Nested scan")
        Console.WriteLine(i"  {label} median {SampleMedian(samples):F3} ms")
    NEXT
    RETURN

FUNCTION UpdateFromTargetIndexBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR previousOptimize := RuntimeState.Optimize
    TRY
        SET OPTIMIZE ON
        CREATE CURSOR sparse_source (Id I, Delta I)
        INSERT INTO sparse_source VALUES (17000, 5)
        INSERT INTO sparse_source VALUES (17001, 9)
        CREATE CURSOR sparse_target (Id I, Qty I)
        FOR VAR n := 1 TO 20000
            DbAppend()
            FieldPut(1, n)
        NEXT
        FOREACH VAR indexed IN <LOGIC>{FALSE, TRUE}
            IF indexed
                INDEX ON Id TAG sparse_id
                OrdSetFocus(0)
            ENDIF
            VAR samples := List<REAL8>{iterations}
            VAR timer := Stopwatch{}
            FOR VAR sample := -warmups TO iterations - 1
                DbGoTop()
                VAR seeks := QueryOptimizerIndexSeekCount()
                VAR hashes := SqlOptimizationCount("HashJoins")
                timer:Restart()
                UPDATE sparse_target SET Qty = s.Delta FROM sparse_source s ;
                    WHERE sparse_target.Id = s.Id AND sparse_target.Id = 17000
                timer:Stop()
                // One indexed target and two source rows stay below the hash threshold.
                IF (SqlOptimizationCount("HashJoins") > hashes) == indexed
                    THROW Exception{"Unexpected UPDATE FROM join strategy"}
                ENDIF
                VerifyRushmoreSeeks(seeks, IIF(indexed, 1, 0))
                DbGoTo(17000)
                IF _TALLY != 1 .OR. (INT)FieldGet(2) != 5
                    THROW Exception{"Unexpected indexed UPDATE FROM result"}
                ENDIF
                FieldPut(2, 0)
                IF sample >= 0
                    samples:Add(timer:Elapsed:TotalMilliseconds)
                ENDIF
            NEXT
            VAR label := IIF(indexed, "Indexed target", "Target scan")
            Console.WriteLine(i"  {label} median {SampleMedian(samples):F3} ms")
        NEXT
    FINALLY
        RuntimeState.Optimize := previousOptimize
    END TRY
    RETURN

FUNCTION CorrelatedDeleteBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR bench_dq_target (Id I)
    CREATE CURSOR bench_dq_source (Id I)
    FOR LOCAL rowNumber := 1 AS INT TO 50
        INSERT INTO bench_dq_target VALUES (rowNumber)
        INSERT INTO bench_dq_source VALUES (rowNumber * 2)
    NEXT

    FOREACH VAR optimized IN <LOGIC>{TRUE, FALSE}
        AppContext.SetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, !optimized)
        VAR samples := List<REAL8>{iterations}
        VAR timer := Stopwatch{}
        FOR LOCAL sample := -warmups AS INT TO iterations - 1
            VAR before := SqlOptimizationCount("CorrelatedInPlans")
            timer:Restart()
            DELETE FROM bench_dq_target WHERE bench_dq_target.Id IN ;
                (SELECT bench_dq_source.Id FROM bench_dq_source WHERE bench_dq_source.Id = bench_dq_target.Id)
            timer:Stop()
            VerifySqlOptimization("CorrelatedInPlans", before)
            IF _TALLY != 25
                THROW Exception{"Unexpected correlated DELETE tally"}
            ENDIF
            SELECT bench_dq_target
            FOR LOCAL rowNumber := 1 AS INT TO 50
                DbGoto(rowNumber)
                IF Deleted() != (rowNumber % 2 == 0)
                    THROW Exception{"Correlated DELETE changed an unexpected record"}
                ENDIF
            NEXT
            RECALL ALL
            IF sample >= 0
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
        NEXT
        VAR label := IIF(optimized, "Decorrelated IN", "Per-row subquery")
        Console.WriteLine(i"  {label} median {SampleMedian(samples):F3} ms")
    NEXT
    RETURN

FUNCTION CorrelatedExistsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_ex_outer (Id I)
    CREATE CURSOR bench_ex_inner (Id I)
    FOR LOCAL rowNumber := 1 AS INT TO 50
        INSERT INTO bench_ex_outer VALUES (rowNumber)
        INSERT INTO bench_ex_inner VALUES (rowNumber * 2)
    NEXT
    ReportBenchmark("SELECT o.Id FROM bench_ex_outer o WHERE EXISTS " + ;
        "(SELECT i.Id FROM bench_ex_inner i WHERE i.Id = o.Id) ORDER BY o.Id INTO CURSOR bench_ex_result", ;
        "bench_ex_result", warmups, iterations, { => VerifyExistsBenchmarkRows() }, TRUE, ;
        { disabled => CaptureExistsBenchmarkDiagnostics(disabled) })
    RETURN

FUNCTION VerifyExistsBenchmarkRows() AS VOID
    IF RecCount() != 25
        THROW Exception{"Unexpected correlated EXISTS row count"}
    ENDIF
    FOR LOCAL rowNumber := 1 AS INT TO 25
        DbGoto(rowNumber)
        IF FieldGet(1) != rowNumber * 2
            THROW Exception{"Correlated EXISTS returned an unexpected row"}
        ENDIF
    NEXT
    RETURN

FUNCTION CaptureExistsBenchmarkDiagnostics(disabled AS LOGIC) AS Action
    VAR plans := SqlOptimizationCount("CorrelatedExistsPlans")
    VAR executions := SqlOptimizationCount("ExistsExecutions")
    RETURN { => VerifyExistsBenchmarkDiagnostics(disabled, plans, executions) }

FUNCTION VerifyExistsBenchmarkDiagnostics(disabled AS LOGIC, plans AS INT, executions AS INT) AS VOID
    VerifySqlOptimization("CorrelatedExistsPlans", plans)
    IF SqlOptimizationCount("ExistsExecutions") - executions != IIF(disabled, 50, 0)
        THROW Exception{"Unexpected number of per-row EXISTS executions"}
    ENDIF
    RETURN

FUNCTION JoinedExistsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_je_outer (Bucket I)
    CREATE CURSOR bench_je_left (Id I, Bucket I)
    CREATE CURSOR bench_je_right (Early I, Late I, Absent I, Bucket I)
    FOR VAR n := 1 TO 8
        INSERT INTO bench_je_outer VALUES (n % 2)
    NEXT
    INSERT INTO bench_je_outer VALUES (2)
    FOR VAR n := 1 TO 32
        INSERT INTO bench_je_left VALUES (n, n % 2)
        INSERT INTO bench_je_right VALUES (n - 1, 63 - n, 64 - n, n % 2)
    NEXT

    // The inequality first succeeds on pair 1, pair 1024 or no pair.
    VAR query := "SELECT COUNT(*) AS MatchCount FROM bench_je_outer o WHERE EXISTS " + ;
        "(SELECT 1 FROM bench_je_left l INNER JOIN bench_je_right r ON "
    FOREACH VAR boundary IN <STRING>{"Early", "Late", "Absent"}
        Console.WriteLine("  " + boundary)
        VAR expected := IIF(boundary == "Absent", 0, 9)
        ReportBenchmark(query + "l.Id > r." + boundary + ") INTO CURSOR bench_je_result", ;
            "bench_je_result", warmups, iterations, { => VerifyResultCount(expected) }, TRUE, ;
            { disabled => CheckOptimizerCounter("JoinedExistsExecutions") })
    NEXT
    Console.WriteLine("  Correlated, 256 matches per matching key")
    ReportBenchmark(query + "l.Bucket = r.Bucket WHERE l.Bucket = o.Bucket) INTO CURSOR bench_je_result", ;
        "bench_je_result", warmups, iterations, { => VerifyResultCount(8) }, TRUE, ;
        { disabled => CheckOptimizerCounter("JoinedExistsExecutions") })
    RETURN

FUNCTION CompoundCorrelatedExistsBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_cex_outer (Id I, Bucket I)
    CREATE CURSOR bench_cex_inner (Id I)
    FOR LOCAL rowNumber := 1 AS INT TO 200
        INSERT INTO bench_cex_outer VALUES (rowNumber, rowNumber % 4)
        IF rowNumber % 2 == 0
            INSERT INTO bench_cex_inner VALUES (rowNumber)
        ENDIF
    NEXT
    SELECT bench_cex_outer
    INDEX ON Bucket TAG bkt_tag
    OrdSetFocus(0)
    ReportBenchmark("SELECT COUNT(*) AS MatchCount FROM bench_cex_outer o WHERE o.Bucket = 0 AND EXISTS " + ;
        "(SELECT i.Id FROM bench_cex_inner i WHERE i.Id = o.Id) INTO CURSOR bench_cex_result", ;
        "bench_cex_result", warmups, iterations, { => VerifyResultCount(50) }, TRUE, ;
        { disabled => CaptureCompoundExistsDiagnostics(disabled) })
    RETURN

FUNCTION CaptureCompoundExistsDiagnostics(disabled AS LOGIC) AS Action
    VAR seeks := QueryOptimizerIndexSeekCount()
    VAR plans := SqlOptimizationCount("CorrelatedExistsPlans")
    RETURN { => VerifyCompoundExistsDiagnostics(disabled, seeks, plans) }

FUNCTION VerifyCompoundExistsDiagnostics(disabled AS LOGIC, seeks AS INT, plans AS INT) AS VOID
    IF (QueryOptimizerIndexSeekCount() > seeks) != !disabled
        THROW Exception{"Unexpected index seek activation in compound correlated EXISTS benchmark"}
    ENDIF
    VerifySqlOptimization("CorrelatedExistsPlans", plans)
    RETURN

FUNCTION GeneralCorrelatedInBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_gin_outer (Id I, CustId I, ItemId I)
    CREATE CURSOR bench_gin_inner (CustId I, ItemId I)
    FOR LOCAL rowNumber := 1 AS INT TO 100
        INSERT INTO bench_gin_outer VALUES (rowNumber, rowNumber % 20, rowNumber % 5)
        INSERT INTO bench_gin_inner VALUES (rowNumber % 20, rowNumber % 10)
    NEXT
    ReportBenchmark("SELECT COUNT(*) AS MatchCount FROM bench_gin_outer o WHERE o.ItemId IN " + ;
        "(SELECT i.ItemId FROM bench_gin_inner i WHERE i.CustId = o.CustId) INTO CURSOR bench_gin_result", ;
        "bench_gin_result", warmups, iterations, { => VerifyResultCount(50) }, TRUE, ;
        { disabled => CheckOptimizerCounter("CorrelatedInPlans") })
    RETURN

FUNCTION CorrelatedScalarWhereBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_scw_outer (Id I, Grp I)
    CREATE CURSOR bench_scw_inner (Grp I)
    FOR LOCAL rowNumber := 1 AS INT TO 100
        INSERT INTO bench_scw_outer VALUES (rowNumber, rowNumber % 5)
    NEXT
    FOR LOCAL grp := 0 AS INT TO 4
        FOR LOCAL copies := 0 AS INT TO grp
            INSERT INTO bench_scw_inner VALUES (grp)
        NEXT
    NEXT
    ReportBenchmark("SELECT COUNT(*) AS MatchCount FROM bench_scw_outer o WHERE " + ;
        "(SELECT COUNT(*) FROM bench_scw_inner i WHERE i.Grp = o.Grp) >= 4 INTO CURSOR bench_scw_result", ;
        "bench_scw_result", warmups, iterations, { => VerifyResultCount(40) }, TRUE, ;
        { disabled => CaptureScalarWhereDiagnostics(disabled) })
    RETURN

FUNCTION CaptureScalarWhereDiagnostics(disabled AS LOGIC) AS Action
    VAR plans := SqlOptimizationCount("CorrelatedScalarPlans")
    VAR executions := SqlOptimizationCount("ScalarExecutions")
    RETURN { => VerifyScalarWhereDiagnostics(disabled, plans, executions) }

FUNCTION VerifyScalarWhereDiagnostics(disabled AS LOGIC, plans AS INT, executions AS INT) AS VOID
    VerifySqlOptimization("CorrelatedScalarPlans", plans)
    IF !disabled .AND. SqlOptimizationCount("ScalarExecutions") != executions
        THROW Exception{"Expected single-pass correlated scalar precomputation with zero per-row scalar executions"}
    ENDIF
    RETURN

FUNCTION CorrelatedScalarHighCardBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_schc_outer (Id I, Bucket I)
    CREATE CURSOR bench_schc_inner (CustId I, Amount I)
    FOR LOCAL rowNumber := 1 AS INT TO 250
        INSERT INTO bench_schc_outer VALUES (rowNumber, rowNumber % 5)
        INSERT INTO bench_schc_inner VALUES (rowNumber, rowNumber * 10)
        IF rowNumber % 2 == 0
            INSERT INTO bench_schc_inner VALUES (rowNumber, rowNumber * 5)
        ENDIF
    NEXT
    ReportBenchmark("SELECT o.Id, (SELECT SUM(i.Amount) FROM bench_schc_inner i WHERE i.CustId = o.Id) AS TotalAmt " + ;
        "FROM bench_schc_outer o INTO CURSOR bench_schc_result", ;
        "bench_schc_result", warmups, iterations, { => VerifyHighCardScalarResult(250) }, TRUE, ;
        { disabled => CaptureScalarWhereDiagnostics(disabled) })
    RETURN

FUNCTION VerifyHighCardScalarResult(expectedRows AS INT) AS VOID
    IF (INT)RecCount() != expectedRows
        THROW Exception{i"Expected {expectedRows} rows, got {RecCount()}"}
    ENDIF
    RETURN

FUNCTION LeftJoinIndexLookupBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_lj_left (Id I, Region C(4))
    CREATE CURSOR bench_lj_right (Id I, LeftId I, Amount I)
    FOR LOCAL i := 1 AS INT TO 200
        INSERT INTO bench_lj_left VALUES (i, IIF(i <= 20, "EU  ", "US  "))
    NEXT
    FOR LOCAL i := 1 AS INT TO 2000
        INSERT INTO bench_lj_right VALUES (i, i * 2, i)
    NEXT
    SELECT bench_lj_left
    INDEX ON Region TAG lj_reg
    OrdSetFocus(0)
    SELECT bench_lj_right
    INDEX ON LeftId TAG lj_lid
    OrdSetFocus(0)

    ReportBenchmark("SELECT COUNT(*) AS MatchCount FROM bench_lj_left l LEFT JOIN bench_lj_right r " + ;
        "ON l.Id = r.LeftId WHERE l.Region = 'EU  ' INTO CURSOR bench_lj_result", ;
        "bench_lj_result", warmups, iterations, { => VerifyResultCount(20) }, TRUE, ;
        { disabled => CheckOptimizerCounter("IndexJoins") })
    RETURN

FUNCTION HashKeyBenchmark(warmups AS INT, iterations AS INT, keyCount AS INT, composite := FALSE AS LOGIC) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_hj_l (Id I, Bucket I)
    CREATE CURSOR bench_hj_r (Id I, Bucket I)
    // Each right row has one matching probe. Vary only the number and width of stored keys.
    FOR LOCAL i := 0 AS INT TO 4095
        LOCAL bucket := (INT)(i / keyCount) AS INT
        INSERT INTO bench_hj_l VALUES (IIF(composite, i % keyCount, i), bucket)
        IF i < 2048
            INSERT INTO bench_hj_r VALUES (i % keyCount, bucket % 4)
        ENDIF
    NEXT
    VAR query := "SELECT COUNT(*) AS MatchCount FROM bench_hj_l l JOIN bench_hj_r r ON l.Id = r.Id" + ;
        IIF(composite, " AND l.Bucket = r.Bucket", "") + " INTO CURSOR bench_hj_result"
    ReportBenchmark(query, "bench_hj_result", warmups, iterations, { => VerifyResultCount(2048) }, ;
        FALSE, { disabled => CheckOptimizerCounter("HashJoins") })
    RETURN

FUNCTION JoinFanOutBenchmark(warmups AS INT, iterations AS INT, kind AS STRING, indexed AS LOGIC) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_lj_left (Id I)
    CREATE CURSOR bench_lj_right (LeftId I)
    FOR LOCAL i := 0 AS INT TO 399
        INSERT INTO bench_lj_left VALUES (i % 200)
    NEXT
    FOR LOCAL i := 0 AS INT TO 4999
        INSERT INTO bench_lj_right VALUES (i % 100)
    NEXT
    VAR leftOnly := IIF(kind == "RIGHT", 0, 200)
    VAR rightOnly := IIF(kind == "LEFT", 0, 100)
    FOR LOCAL i := 1 AS INT TO rightOnly
        INSERT INTO bench_lj_right VALUES (199 + i)
    NEXT
    IF indexed
        SELECT bench_lj_right
        INDEX ON LeftId TAG lj_lid
        OrdSetFocus(0)
    ENDIF

    VAR query := "SELECT COUNT(*) AS RowCount, COUNT(r.LeftId) AS RightRows" + ;
        IIF(rightOnly > 0, ", COUNT(l.Id) AS LeftRows", "") + " FROM bench_lj_left l " + ;
        kind + " JOIN bench_lj_right r ON l.Id = r.LeftId INTO CURSOR bench_lj_result"
    ReportBenchmark(query, "bench_lj_result", warmups, iterations, { =>
        VerifyResultCount(10000 + leftOnly + rightOnly)
        IF (INT)FieldGet(2) != 10000 + rightOnly .OR. (rightOnly > 0 .AND. (INT)FieldGet(3) != 10000 + leftOnly)
            THROW Exception{"Unexpected unmatched rows in " + kind + " JOIN"}
        ENDIF
    }, FALSE, { disabled => CheckOptimizerCounter(IIF(indexed, "IndexJoins", "HashJoins")) })
    RETURN

FUNCTION GroupedJoinHashBenchmark(warmups AS INT, iterations AS INT, scan := FALSE AS LOGIC) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR bench_gj_l (Id I)
    CREATE CURSOR bench_gj_m (Id I)
    CREATE CURSOR bench_gj_r (Id I)
    FOR LOCAL i := 1 AS INT TO 200
        INSERT INTO bench_gj_l VALUES (i)
        IF i % 2 == 0
            INSERT INTO bench_gj_m VALUES (i)
        ENDIF
        INSERT INTO bench_gj_r VALUES (i)
    NEXT

    // The non-equality join accepts 45 out of 40,000 candidate pairs.
    VAR query := "SELECT COUNT(*) AS MatchCount FROM bench_gj_l l " + IIF(scan, "JOIN", "LEFT JOIN") + ;
        " (bench_gj_m m RIGHT JOIN bench_gj_r r ON m.Id = r.Id) ON " + ;
        IIF(scan, "l.Id > r.Id + 190", "l.Id = r.Id") + " INTO CURSOR bench_gj_result"
    ReportBenchmark(query, "bench_gj_result", warmups, iterations, { => VerifyResultCount(IIF(scan, 45, 200)) }, !scan, ;
        { disabled => CheckOptimizerCounter("HashJoins") })
    RETURN

FUNCTION JoinStreamBenchmark(warmups AS INT, iterations AS INT, kind AS STRING) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR bench_js_l (Id I)
    CREATE CURSOR bench_js_m (Id I, Bucket I)
    CREATE CURSOR bench_js_r (Id I)
    VAR indexed := kind == "Indexed"
    VAR rightRows := IIF(indexed, 4000, IIF(kind == "Filtered", 16, 400))
    // Joining by bucket produces 10,000 pairs. Joining by Id leaves 400 probes for the last index.
    FOR LOCAL i := 0 AS INT TO 4999
        IF i < 400
            INSERT INTO bench_js_l VALUES (i % 200)
        ENDIF
        INSERT INTO bench_js_m VALUES (i, i % 100)
        IF i < rightRows
            INSERT INTO bench_js_r VALUES (i % 200)
        ENDIF
    NEXT

    LOCAL joins AS STRING
    LOCAL expected AS INT
    SWITCH kind
    CASE "Outer"
        joins := "LEFT JOIN bench_js_m m ON l.Id = m.Bucket FULL JOIN bench_js_r r ON m.Bucket = r.Id"
        expected := 20000 + 200 + 200
    CASE "Selective"
    CASE "Filtered"
        IF kind == "Filtered"
            SELECT bench_js_m
            INDEX ON Id TAG js_mid
            OrdSetFocus(0)
        ENDIF
        joins := "JOIN bench_js_m m ON l.Id = m.Bucket JOIN bench_js_r r ON m.Id = r.Id"
        expected := 2 * rightRows
    CASE "Grouped"
        joins := "LEFT JOIN (bench_js_m m JOIN bench_js_r r ON m.Bucket = r.Id) ON l.Id = m.Bucket"
        expected := 20000 + 200
    CASE "Indexed"
        SELECT bench_js_r
        INDEX ON Id TAG js_id
        OrdSetFocus(0)
        joins := "JOIN bench_js_m m ON l.Id = m.Id JOIN bench_js_r r ON m.Bucket = r.Id"
        expected := 8000
    OTHERWISE
        joins := "JOIN bench_js_m m ON l.Id = m.Bucket JOIN bench_js_r r ON m.Bucket = r.Id"
        expected := 20000
    END SWITCH
    ReportBenchmark("SELECT COUNT(*) AS RowCount FROM bench_js_l l " + joins + " INTO CURSOR bench_js_result", ;
        "bench_js_result", warmups, iterations, { => VerifyResultCount(expected) }, FALSE, ;
        { disabled => CheckOptimizerCounter(IIF(indexed, "IndexJoins", "HashJoins")) })
    RETURN

FUNCTION MaterializeDmlBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR mat_target (Id I, Qty I)
    CREATE CURSOR mat_keys (Id I)
    FOR VAR n := 1 TO 128
        INSERT INTO mat_keys VALUES (n)
        IF n <= 64
            INSERT INTO mat_target VALUES (n, 0)
        ENDIF
    NEXT
    CREATE CURSOR mat_source (Id I, Qty I)
    // Each target has 16 matches. The first 64 source rows match none.
    FOR VAR n := 1 TO 2048
        DbAppend()
        FieldPut(1, (n + 63) % 128 + 1)
        FieldPut(2, n)
    NEXT
    DbSelectArea("mat_target")
    ReportMaterializeDml(warmups, iterations, "Single source UPDATE", ;
        { => __SqlUpdate("UPDATE mat_target SET Qty = s.Qty FROM mat_source s WHERE mat_target.Id = s.Id") })
    ReportMaterializeDml(warmups, iterations, "Single source DELETE", ;
        { => __SqlDelete("DELETE mat_target FROM mat_source s WHERE mat_target.Id = s.Id") }, TRUE)
    ReportMaterializeDml(warmups, iterations, "Target in FROM", ;
        { => __SqlUpdate("UPDATE t SET Qty = s.Qty FROM mat_keys k JOIN mat_target t ON k.Id = t.Id " + ;
            "JOIN mat_source s ON t.Id = s.Id") })
    ReportMaterializeDml(warmups, iterations, "External target with joined sources", ;
        { => __SqlUpdate("UPDATE mat_target SET Qty = s.Qty FROM mat_source s JOIN mat_keys k ON s.Id = k.Id " + ;
            "WHERE mat_target.Id = s.Id") })
    RETURN

STATIC FUNCTION ReportMaterializeDml(warmups AS INT, iterations AS INT, label AS STRING, execute AS Action, ;
    deleting := FALSE AS LOGIC) AS VOID
    Console.WriteLine("  " + label)
    VAR elapsed := MeasureStatement(execute, NULL, warmups, iterations, FALSE, { =>
        IF _TALLY != 64
            THROW Exception{"Unexpected DML tally"}
        ENDIF
        FOR VAR n := 1 TO 64
            DbGoTo(n)
            IF Deleted() != deleting .OR. (!deleting .AND. (INT)FieldGet(2) != n + 64)
                THROW Exception{"Expected the first matching source row"}
            ENDIF
        NEXT
        IF deleting
            RECALL ALL
        ELSE
            UPDATE mat_target SET Qty = 0
        ENDIF
    }, NULL)
    Console.WriteLine(i"  Median {elapsed:F3} ms")
    RETURN

FUNCTION ReportCandidateDml(warmups AS INT, iterations AS INT, predicate AS STRING, expected AS INT[], ;
    deleting AS LOGIC) AS VOID
    VAR sql := IIF(deleting, "DELETE FROM exact_rows WHERE ", "UPDATE exact_rows SET bucket = 9 WHERE ") + predicate
    ReportDmlChanges(warmups, iterations, sql, expected, deleting, 0)
    RETURN

FUNCTION ReportJoinedDml(warmups AS INT, iterations AS INT, sources AS STRING, expected AS INT[], ;
    lastRecord AS INT, target := "exact_rows" AS STRING) AS VOID
    FOREACH VAR deleting IN <LOGIC>{FALSE, TRUE}
        VAR sql := IIF(deleting, "DELETE " + target, "UPDATE " + target + " SET bucket = s.Delta") + " FROM " + sources
        ReportDmlChanges(warmups, iterations, sql, expected, deleting, lastRecord)
    NEXT
    RETURN

STATIC FUNCTION ReportDmlChanges(warmups AS INT, iterations AS INT, sql AS STRING, expected AS INT[], ;
    deleting AS LOGIC, lastRecord AS INT) AS VOID
    Console.WriteLine("  " + sql)
    DbGoTop()
    VAR elapsed := MeasureStatement(CandidateStatement(sql, deleting), NULL, warmups, iterations, FALSE, { =>
        IF _TALLY != expected:Length .OR. (lastRecord > 0 .AND. RecNo() != lastRecord)
            THROW Exception{"Unexpected DML tally or target position"}
        ENDIF
        FOREACH VAR id IN expected
            DbGoTo(id)
            IF Deleted() != deleting .OR. (!deleting .AND. (INT)FieldGet(4) != 9)
                THROW Exception{"Unexpected DML candidates"}
            ENDIF
            IF deleting
                RECALL
            ELSE
                FieldPut(4, id % 2)
            ENDIF
        NEXT
        DbGoTop()
    }, NULL)
    Console.WriteLine(i"  Median {elapsed:F3} ms")
    RETURN

STATIC FUNCTION CandidateStatement(sql AS STRING, deleting AS LOGIC) AS Action
    IF deleting
        RETURN { => __SqlDelete(sql) }
    ENDIF
    RETURN { => __SqlUpdate(sql) }

FUNCTION DmlExecutionBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR dml_keys (grp I)
    FOR VAR n := 0 TO 99
        DbAppend()
        FieldPut(1, n)
    NEXT
    CREATE CURSOR dml_rows (id I, grp I, qty I, active L)
    FOR VAR n := 1 TO 20000
        DbAppend()
        FieldPut(1, n)
        FieldPut(2, n % 100)
        FieldPut(4, n % 100 < 50)
    NEXT
    DbGoTop()
    LOCAL measure := { sql, pct, deleting =>
        Console.WriteLine("  " + sql)
        VAR elapsed := MeasureStatement(CandidateStatement(sql, deleting), NULL, warmups, iterations, FALSE, { =>
            IF _TALLY != pct * 200 .OR. RecNo() != 20000
                THROW Exception{"Unexpected DML tally or target position"}
            ENDIF
            FOR VAR n := 1 TO 20000
                DbGoTo(n)
                VAR matched := n % 100 < pct
                IF Deleted() != (deleting .AND. matched) .OR. (INT)FieldGet(3) != IIF(!deleting .AND. matched, n, 0)
                    THROW Exception{i"Unexpected DML result at row {n}"}
                ENDIF
                IF matched
                    IF deleting
                        RECALL
                    ELSE
                        FieldPut(3, 0)
                    ENDIF
                ENDIF
            NEXT
            DbGoTop()
        }, NULL)
        Console.WriteLine(i"  Median {elapsed:F3} ms")
    } AS Action<STRING, INT, LOGIC>
    measure("UPDATE dml_rows SET qty = id", 100, FALSE)
    measure("UPDATE dml_rows SET qty = id WHERE active", 50, FALSE)
    measure("DELETE FROM dml_rows WHERE grp < 1", 1, TRUE)
    FOREACH VAR pct IN <INT>{1, 90}
        VAR hashes := SqlOptimizationCount("HashJoins")
        measure(i"DELETE dml_rows FROM dml_keys k WHERE dml_rows.grp = k.grp AND k.grp < {pct}", pct, TRUE)
        VerifySqlOptimization("HashJoins", hashes)
    NEXT
    RETURN

FUNCTION MaterializeSubqueriesBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    CREATE CURSOR mat_probe (Id I)
    CREATE CURSOR mat_l (Id I)
    CREATE CURSOR mat_r (Id I)
    CREATE CURSOR mat_tail (Id I)
    FOR VAR n := 1 TO 512
        INSERT INTO mat_l VALUES (n)
        INSERT INTO mat_r VALUES (n)
        IF n < 512
            INSERT INTO mat_tail VALUES (n)
        ENDIF
    NEXT
    FOREACH VAR probeId IN <INT>{1, 256, 512, 513}
        INSERT INTO mat_probe VALUES (probeId)
    NEXT

    VAR query := "SELECT COUNT(*) AS MatchCount FROM mat_probe p WHERE "
    VAR pair := "SELECT r.Id FROM mat_l l JOIN mat_r r ON l.Id = r.Id"
    VAR target := ") INTO CURSOR mat_result"
    Console.WriteLine("  Joined scalar")
    ReportBenchmark(query + "p.Id = (" + pair + " WHERE l.Id = 512" + target, ;
        "mat_result", warmups, iterations, { => VerifyResultCount(1) }, FALSE)
    Console.WriteLine("  Joined IN")
    ReportBenchmark(query + "p.Id IN (" + pair + target, ;
        "mat_result", warmups, iterations, { => VerifyResultCount(3) }, FALSE)

    // The final left row has no matching tail.
    VAR probe := query + "EXISTS (" + pair + " LEFT JOIN mat_tail x ON r.Id = x.Id WHERE x.Id "
    FOREACH VAR condition IN <STRING>{"= 1", "IS NULL", "= 512"}
        Console.WriteLine("  Joined EXISTS WHERE x.Id " + condition)
        VAR expected := IIF(condition == "= 512", 0, 4)
        ReportBenchmark(probe + condition + target, "mat_result", warmups, iterations, ;
            { => VerifyResultCount(expected) }, FALSE)
    NEXT
    RETURN

FUNCTION DeleteMultiSourceHashBenchmark(warmups AS INT, iterations AS INT) AS VOID
    SET OPTIMIZE ON
    SET DELETED OFF
    CREATE CURSOR bench_del_target (Id I)
    CREATE CURSOR bench_del_source (Id I)
    FOR LOCAL rowNumber := 1 AS INT TO 1000
        INSERT INTO bench_del_target VALUES (rowNumber)
    NEXT
    FOR LOCAL rowNumber := 1 AS INT TO 1000
        INSERT INTO bench_del_source VALUES (IIF(rowNumber == 500, 500, rowNumber + 2000))
    NEXT

    FOREACH VAR useHash IN <LOGIC>{TRUE, FALSE}
        AppContext.SetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, !useHash)
        VAR samples := List<REAL8>{iterations}
        VAR timer := Stopwatch{}
        FOR LOCAL sample := -warmups AS INT TO iterations - 1
            VAR before := SqlOptimizationCount("HashJoins")
            timer:Restart()
            DELETE bench_del_target FROM bench_del_source WHERE bench_del_target.Id = bench_del_source.Id
            timer:Stop()
            VerifySqlOptimization("HashJoins", before)
            IF _TALLY != 1
                THROW Exception{"Unexpected multi-source DELETE tally"}
            ENDIF
            SELECT bench_del_target
            DbGoto(500)
            IF !Deleted()
                THROW Exception{"Multi-source DELETE missed expected record"}
            ENDIF
            RECALL ALL
            IF sample >= 0
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
        NEXT
        VAR label := IIF(useHash, "Hash join", "Nested scan")
        Console.WriteLine(i"  {label} median {SampleMedian(samples):F3} ms")
    NEXT
    RETURN


FUNCTION RiHierarchyBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "hierarchy_bench.dbc")
    IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Could not create hierarchy benchmark database"}
    ENDIF
    XSharp.RDD.Dbc.Select("hierarchy_bench")
    CREATE TABLE rootkey (id I PRIMARY KEY)
    CREATE TABLE nodes (id I PRIMARY KEY, pid I REFERENCES rootkey)
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    FOR LOCAL row := 1 AS INT TO 500
        VAR previous := row - 1
        INSERT INTO nodes VALUES (row, previous)
    NEXT
    USE IN nodes
    VAR table := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("nodes")
    table:Relations[0]:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedTable, "nodes")
    table:Relations[0]:RIInfo := "ICI"
    table:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_nodes()")
    IF !DbUseArea(TRUE, "DBFVFP", path, "nodes", FALSE, FALSE)
        THROW InvalidOperationException{"Could not reopen cascade hierarchy"}
    ENDIF
    VAR samples := List<REAL8>{}
    FOR LOCAL run := 1 AS INT TO warmups + iterations
        BEGIN TRANSACTION
        VAR timer := Stopwatch.StartNew()
        DELETE FROM nodes WHERE id = 1
        timer:Stop()
        IF run > warmups
            samples:Add(timer:Elapsed.TotalMilliseconds)
        ENDIF
        GO 500
        IF !Deleted()
            THROW InvalidOperationException{"Incomplete hierarchy deletion"}
        ENDIF
        ROLLBACK
    NEXT
    Console.WriteLine(i"  500 levels, median delete {SampleMedian(samples):F3} ms")
    RETURN

FUNCTION RiCatalogBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR path := System.IO.Path.Combine(SetDefault(), "ri_catalog.dbc")
    IF !XSharp.RDD.Dbc.Create(path) .OR. !XSharp.RDD.Dbc.Open(path, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Cannot create RI catalog"}
    ENDIF
    XSharp.RDD.Dbc.Select("ri_catalog")
    CREATE TABLE rp (id I PRIMARY KEY)
    FOR VAR n := 1 TO 50
        VAR childName := "child" + n:ToString()
        CREATE TABLE (childName) (pid I REFERENCES rp)
        IF !String.Equals(Alias(), childName, StringComparison.OrdinalIgnoreCase)
            THROW InvalidOperationException{"Unexpected child table"}
        ENDIF
        DbCloseArea()
    NEXT
    CLOSE DATABASES ALL
    VAR samples := List<REAL8>{}
    FOR VAR run := 1 TO warmups + iterations
        VAR timer := Stopwatch.StartNew()
        IF !XSharp.RDD.Dbc.Open(path, FALSE, FALSE, FALSE)
            THROW InvalidOperationException{"Cannot reopen RI catalog"}
        ENDIF
        VAR db := XSharp.RDD.Dbc.FindDatabase(path)
        VAR issues := XSharp.RDD.DBFVFP.GetRiDiagnostics(db)
        timer:Stop()
        IF issues:Length != 0 .OR. db:Tables:Count != 51
            THROW InvalidOperationException{"Unexpected RI catalog"}
        ENDIF
        IF run > warmups
            samples:Add(timer:Elapsed.TotalMilliseconds)
        ENDIF
        CLOSE DATABASES ALL
    NEXT
    Console.WriteLine(i"  50 relationships, median open and inspect {SampleMedian(samples):F3} ms")
    RETURN

FUNCTION RiCascadeBenchmark(warmups AS INT, iterations AS INT, expression AS LOGIC, fanout AS INT) AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "cascade_bench.dbc")
    IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Could not create cascade benchmark database"}
    ENDIF
    XSharp.RDD.Dbc.Select("cascade_bench")
    CREATE TABLE rp (id C(6) PRIMARY KEY)
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    INSERT INTO rp VALUES ("KEY001")
    INSERT INTO rp VALUES ("OTHER")
    CREATE TABLE rc (pid C(6) REFERENCES rp)
    VAR db := XSharp.RDD.DbcManager.ActiveDatabase
    VAR relation := db:FindTable("rc"):Relations[0]
    IF expression
        INDEX ON UPPER(pid) TAG normalized
        relation:Properties:Add(XSharp.RDD.DatabasePropertyType.RelatedChild, "normalized")
    ENDIF
    FOR LOCAL row := 1 AS INT TO 10000
        VAR key := IIF(row <= fanout, "KEY001", "OTHER")
        INSERT INTO rc VALUES (key)
    NEXT
    relation:RIInfo := "CCI"
    USE IN rp
    VAR parent := db:FindTable("rp")
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.UpdateTrigger, "__ri_update_rp()")
    parent:Properties:Add(XSharp.RDD.DatabasePropertyType.DeleteTrigger, "__ri_delete_rp()")
    IF !DbUseArea(TRUE, "DBFVFP", path, "rp", FALSE, FALSE)
        THROW InvalidOperationException{"Could not reopen cascade parent"}
    ENDIF
    VAR updates := List<REAL8>{}
    VAR deletes := List<REAL8>{}
    VAR commits := List<REAL8>{}
    FOR LOCAL run := 1 AS INT TO warmups + iterations
        BEGIN TRANSACTION
        VAR timer := Stopwatch.StartNew()
        UPDATE rp SET id = "KEY002" WHERE id = "KEY001"
        timer:Stop()
        IF run > warmups
            updates:Add(timer:Elapsed.TotalMilliseconds)
        ENDIF
        SELECT rc
        GO 1
        IF (STRING)FieldGet(1) != "KEY002"
            THROW InvalidOperationException{"Cascade update failed"}
        ENDIF
        timer:Restart()
        DELETE FROM rp WHERE id = "KEY002"
        timer:Stop()
        IF run > warmups
            deletes:Add(timer:Elapsed.TotalMilliseconds)
        ENDIF
        SELECT rc
        GO 1
        IF !Deleted()
            THROW InvalidOperationException{"Cascade delete failed"}
        ENDIF
        ROLLBACK
        BEGIN TRANSACTION
        UPDATE rp SET id = "KEY002" WHERE id = "KEY001"
        timer:Restart()
        END TRANSACTION
        timer:Stop()
        IF run > warmups
            commits:Add(timer:Elapsed.TotalMilliseconds)
        ENDIF
        UPDATE rp SET id = "KEY001" WHERE id = "KEY002"
    NEXT
    Console.WriteLine(i"  {fanout} of 10000 children, median update {SampleMedian(updates):F3} ms, delete {SampleMedian(deletes):F3} ms, update commit {SampleMedian(commits):F3} ms")
    RETURN

FUNCTION RestrictInsertBenchmark(parentRows AS INT, warmups AS INT, iterations AS INT, transactional := FALSE AS LOGIC) AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "ri_bench.dbc")
    IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Could not create RI benchmark database"}
    ENDIF
    XSharp.RDD.Dbc.Select("ri_bench")
    CREATE TABLE ri_parent (id I PRIMARY KEY)
    FOR LOCAL key := 1 AS INT TO parentRows
        INSERT INTO ri_parent VALUES (key)
    NEXT
    CREATE TABLE ri_child (pid I REFERENCES ri_parent)
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    VAR child := XSharp.RDD.DbcManager.ActiveDatabase:FindTable("ri_child")
    FOR LOCAL enabled := 0 AS INT TO 1
        IF enabled == 1
            USE IN ri_child
            child:Relations[0]:RIInfo := "IIR"
            child:Properties:Add(XSharp.RDD.DatabasePropertyType.InsertTrigger, "__ri_insert_ri_child()")
            IF !DbUseArea(TRUE, "DBFVFP", path, "ri_child", FALSE, FALSE)
                THROW InvalidOperationException{"Could not reopen RI benchmark child"}
            ENDIF
        ENDIF
        VAR initialCount := (INT)RecCount("ri_child")
        VAR samples := List<REAL8>{}
        VAR commitSamples := List<REAL8>{}
        FOR LOCAL run := 1 AS INT TO warmups + iterations
            IF transactional
                BEGIN TRANSACTION
            ENDIF
            VAR timer := Stopwatch.StartNew()
            FOR LOCAL row := 1 AS INT TO 1000
                INSERT INTO ri_child VALUES (parentRows)
            NEXT
            timer:Stop()
            IF run > warmups
                samples:Add(timer:Elapsed.TotalMilliseconds)
            ENDIF
            IF transactional
                timer:Restart()
                END TRANSACTION
                timer:Stop()
                IF run > warmups
                    commitSamples:Add(timer:Elapsed.TotalMilliseconds)
                ENDIF
            ENDIF
        NEXT
        IF (INT)RecCount("ri_child") != initialCount + 1000 * (warmups + iterations)
            THROW InvalidOperationException{"Incorrect RI benchmark row count"}
        ENDIF
        Console.WriteLine(i"  parents {parentRows}, restrict {enabled}, median {SampleMedian(samples):F3} ms per 1000 inserts")
        IF transactional
            Console.WriteLine(i"  parents {parentRows}, restrict {enabled}, median commit {SampleMedian(commitSamples):F3} ms")
        ENDIF
    NEXT
    RETURN

FUNCTION VfpSharedLocksBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE TABLE lock_rows FREE (id I, qty I NULL, note M)
    FOR VAR row := 1 TO 5000
        DbAppend()
        FieldPut(1, row)
        IF row % 2 == 0
            FieldPut(2, row)
        ENDIF
        FieldPut(3, "memo")
    NEXT
    INDEX ON id TAG byid
    VAR path := (STRING)DbInfo(DBI_FULLPATH)
    DbCloseArea()
    MeasureReadOperations(path, FALSE, warmups, iterations)
    MeasureReadOperations(path, TRUE, warmups, iterations)
    RETURN

STATIC FUNCTION MeasureReadOperations(path AS STRING, shared AS LOGIC, warmups AS INT, iterations AS INT) AS VOID
    IF !DbUseArea(TRUE, "DBFVFP", path, "lock_rows", shared, FALSE) .OR. !MakeTransactable()
        THROW InvalidOperationException{"Cannot open benchmark table"}
    ENDIF
    IF OrdNumber("byid") == 0
        DbSetIndex(System.IO.Path.ChangeExtension(path, ".cdx"))
    ENDIF
    VAR rdd := RuntimeState.DataSession:CurrentWorkarea
    VAR mode := IIF(shared, "Shared", "Exclusive")
    FOREACH VAR operation IN <STRING>{"read", "direct", "fields", "memo", "goto", "skip", "active", "seek", "miss", ;
            "scan", "indexed", "join", "subquery", "concurrent", "record", "file", "append", "transaction"}
        IF !shared .AND. operation == "concurrent"
            EXIT
        ENDIF
        VAR samples := List<REAL8>{}
        FOR VAR run := 1 TO warmups + iterations
            OrdSetFocus("byid")
            DbGoTo(1)
            VAR timer := Stopwatch.StartNew()
            IF operation == "transaction"
                BEGIN TRANSACTION
            ENDIF
            IF operation == "concurrent"
                VAR first := System.Threading.Tasks.Task.Run({ => SharedReadBatch(path) })
                VAR second := System.Threading.Tasks.Task.Run({ => SharedReadBatch(path) })
                System.Threading.Tasks.Task.WaitAll(first, second)
            ELSEIF operation == "scan"
                SELECT id FROM lock_rows WHERE id > 3 INTO CURSOR measured
                DbCloseArea()
            ELSEIF operation == "indexed"
                SELECT id FROM lock_rows WHERE id = 2500 INTO CURSOR measured
                DbCloseArea()
            ELSEIF operation == "join"
                SELECT a.id FROM lock_rows a JOIN lock_rows b ON a.id = b.id WHERE a.id < 8 INTO CURSOR measured
                DbCloseArea()
            ELSEIF operation == "subquery"
                SELECT a.id FROM lock_rows a WHERE a.id < 8 AND EXISTS (SELECT b.id FROM lock_rows b WHERE b.id = a.id) INTO CURSOR measured
                DbCloseArea()
            ELSE
                FOR VAR n := 1 TO 500
                    IF operation == "read"
                        FieldGet(1)
                    ELSEIF operation == "direct"
                        rdd:GetValue(1)
                    ELSEIF operation == "fields"
                        FieldGet(1)
                        FieldGet(2)
                    ELSEIF operation == "memo"
                        FieldGet(3)
                    ELSEIF operation == "goto"
                        DbGoTo(n)
                    ELSEIF operation == "skip"
                        DbSkip()
                    ELSEIF operation == "active"
                        IF !DbSeek(n)
                            THROW InvalidOperationException{"Missing active key"}
                        ENDIF
                    ELSEIF operation == "miss"
                        IF Seek(-n, "lock_rows", "byid")
                            THROW InvalidOperationException{"Unexpected key"}
                        ENDIF
                    ELSEIF operation == "seek"
                        IF !Seek(n, "lock_rows", "byid")
                            THROW InvalidOperationException{"Missing benchmark key"}
                        ENDIF
                    ELSEIF operation == "record" .OR. operation == "file"
                        IF !IIF(operation == "record", DbRLock(1), Flock()) .OR. !DbUnlock()
                            THROW InvalidOperationException{"Shared lock failed"}
                        ENDIF
                    ELSE
                        INSERT INTO lock_rows (id) VALUES (n)
                    ENDIF
                NEXT
            ENDIF
            DbSelectArea("lock_rows")
            IF operation == "transaction"
                END TRANSACTION
            ENDIF
            timer:Stop()
            IF run > warmups
                samples:Add(timer:Elapsed.TotalMilliseconds)
            ENDIF
        NEXT
        Console.WriteLine(i"  {mode} {operation} operations, median {SampleMedian(samples):F3} ms")
    NEXT
    DbCloseArea()
    RETURN

STATIC FUNCTION SharedReadBatch(fileName AS STRING) AS VOID
    VAR previous := RuntimeState.SetDataSession(XSharp.RDD.DataSession{"shared benchmark reader"})
    TRY
        IF !DbUseArea(TRUE, "DBFVFP", fileName, "shared_reader", TRUE, TRUE)
            THROW InvalidOperationException{"Cannot open shared reader"}
        ENDIF
        TRY
            DbGoTo(1)
            FOR VAR n := 1 TO 500
                IF (INT)FieldGet(1) != 1
                    THROW InvalidOperationException{"Unexpected record"}
                ENDIF
            NEXT
        FINALLY
            DbCloseArea()
        END TRY
    FINALLY
        RuntimeState.SetDataSession(previous)
    END TRY
    RETURN

FUNCTION DurablePlacementBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE TABLE durable_a FREE (id I)
    INSERT INTO durable_a VALUES (1)
    CREATE TABLE durable_b FREE (id I)
    INSERT INTO durable_b VALUES (1)
    CLOSE TABLES
    VAR first := System.IO.Path.GetFullPath("durable_a.dbf")
    VAR second := System.IO.Path.GetFullPath("durable_b.dbf")
    FOREACH VAR mode IN <STRING>{"Independent publishers", "Same directory", "Separate directories"}
        IF mode == "Separate directories"
            VAR folder := System.IO.Directory.CreateDirectory("peer"):FullName
            VAR dest := System.IO.Path.Combine(folder, "durable_b.dbf")
            System.IO.File.Move(second, dest)
            second := dest
        ENDIF
        VAR samples := List<REAL8>{}
        FOR VAR run := 1 TO warmups + iterations
            VAR timer := Stopwatch.StartNew()
            IF mode == "Independent publishers"
                System.Threading.Tasks.Parallel.Invoke(<Action>{{ => DurableWrite(first, NULL) }, { => DurableWrite(second, NULL) }})
            ELSE
                DurableWrite(first, second)
            ENDIF
            timer:Stop()
            IF run > warmups
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
        NEXT
        Console.WriteLine(i"  {mode} median {SampleMedian(samples):F3} ms including open and close")
    NEXT
    RETURN

STATIC FUNCTION DurableWrite(first AS STRING, second AS STRING) AS VOID
    VAR previous := RuntimeState.SetDataSession(XSharp.RDD.DataSession{"durable benchmark writer"})
    TRY
        XSharp.RDD.DbTransactionManager.TransactionDurability := TRUE
        FOREACH VAR fileName IN <STRING>{first, second}
            IF fileName != NULL
                IF !DbUseArea(TRUE, "DBFVFP", fileName, System.IO.Path.GetFileNameWithoutExtension(fileName), TRUE, FALSE) .OR. !MakeTransactable()
                    THROW InvalidOperationException{"Cannot open " + fileName}
                ENDIF
            ENDIF
        NEXT
        BEGIN TRANSACTION
        FOREACH VAR fileName IN <STRING>{first, second}
            IF fileName != NULL
                DbSelectArea(System.IO.Path.GetFileNameWithoutExtension(fileName))
                DbGoTop()
                IF !RLock()
                    THROW InvalidOperationException{"Cannot lock " + fileName}
                ENDIF
                FieldPut(1, (INT)FieldGet(1) + 1)
            ENDIF
        NEXT
        END TRANSACTION
    FINALLY
        XSharp.RDD.DbTransactionManager.RollbackAll()
        DbCloseAll()
        RuntimeState.SetDataSession(previous)
    END TRY
    RETURN

FUNCTION DurableRecoveryBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE TABLE first_rows FREE (id I, note M)
    INDEX ON id TAG byid CANDIDATE
    INSERT INTO first_rows VALUES (1, "original")
    CREATE TABLE second_rows FREE (id I)
    INSERT INTO second_rows VALUES (1)
    CLOSE TABLES
    VAR folder := Environment.CurrentDirectory
    XSharp.RDD.DbTransactionManager.TransactionDurability := TRUE
    TRY
        FOREACH VAR role IN <STRING>{"crash-prepare.1", "crash-cdx.flush"}
            VAR preparing := role == "crash-prepare.1"
            VAR samples := List<REAL8>{}
            VAR sizes := List<REAL8>{}
            FOR VAR run := 1 TO warmups + iterations
                VAR signal := Guid.NewGuid():ToString("N")
                USING VAR resume := System.Threading.EventWaitHandle{FALSE, System.Threading.EventResetMode.ManualReset, signal + "go"}
                USING VAR child := XSharp.TestSupport.TransactionWorker{role, signal}
                IF child:Finish() != 73
                    THROW InvalidOperationException{"Could not interrupt transaction publication"}
                ENDIF
                VAR bytes := System.IO.FileInfo{System.IO.Path.Combine(folder, "first_rows.dbf" + IIF(preparing, ".xs-preparing", ".xs-pending"))}:Length
                VAR timer := Stopwatch.StartNew()
                XSharp.RDD.DbTransactionManager.RecoverTable(IIF(preparing, "first_rows.dbf", "second_rows.dbf"))
                timer:Stop()
                IF run > warmups
                    samples:Add(timer:Elapsed:TotalMilliseconds)
                    sizes:Add((REAL8)bytes)
                ENDIF
                USE first_rows EXCLUSIVE
                IF !Seek(1, "first_rows", "byid") .OR. (STRING)FieldGet(2) != "original"
                    THROW InvalidOperationException{"Recovery failed"}
                ENDIF
                CLOSE TABLES
            NEXT
            Console.WriteLine(i"  {role} recovery median {SampleMedian(samples):F3} ms, journal {SampleMedian(sizes)} bytes")
        NEXT
    FINALLY
        XSharp.RDD.DbTransactionManager.TransactionDurability := FALSE
    END TRY
    RETURN

FUNCTION BufferingBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR buf_rows (id I, qty I)
    FOR VAR number := 1 TO 500
        INSERT INTO buf_rows VALUES (number, 0)
    NEXT
    SET MULTILOCKS ON
    IF !MakeTransactable() .OR. !CursorSetProp("Buffering", 5)
        THROW InvalidOperationException{"Could not enable table buffering"}
    ENDIF
    VAR samples := List<REAL8>{iterations}
    FOR VAR sample := -warmups TO iterations - 1
        VAR timer := Stopwatch.StartNew()
        FOR VAR number := 1 TO 500
            DbGoTo(number)
            FieldPut(2, number)
        NEXT
        BEGIN TRANSACTION
            IF !TableUpdate(1)
                THROW InvalidOperationException{"Could not submit edited rows"}
            ENDIF
        ROLLBACK
        timer:Stop()
        IF TableRevert(TRUE) != 500 .OR. (INT)FieldGet(2) != 0
            THROW InvalidOperationException{"Incorrect buffer restoration"}
        ENDIF
        IF sample >= 0
            samples:Add(timer:Elapsed:TotalMilliseconds)
        ENDIF
    NEXT
    Console.WriteLine(i"  Edit, submit and roll back 500 rows median {SampleMedian(samples):F3} ms")

    CursorSetProp("Buffering", 1)
    INDEX ON id TAG byid UNIQUE
    CursorSetProp("Buffering", 5)
    samples:Clear()
    FOR VAR sample := -warmups TO iterations - 1
        VAR timer := Stopwatch.StartNew()
        FOR VAR number := 1 TO 20
            DbGoTo(number)
            FieldPut(1, 500)
        NEXT
        IF !DbSeek(500) .OR. RecNo() != 500 .OR. DbSeek(1)
            THROW InvalidOperationException{"Incorrect buffered UNIQUE owner"}
        ENDIF
        DbGoTop()
        LOCAL count := 0 AS INT
        DO WHILE !Eof()
            count++
            DbSkip()
        ENDDO
        timer:Stop()
        IF count != 480 .OR. TableRevert(TRUE) != 20
            THROW InvalidOperationException{"Incorrect buffered UNIQUE traversal"}
        ENDIF
        IF sample >= 0
            samples:Add(timer:Elapsed:TotalMilliseconds)
        ENDIF
    NEXT
    Console.WriteLine(i"  Seek and scan a UNIQUE tag with 20 pending duplicates median {SampleMedian(samples):F3} ms")
    RETURN

FUNCTION TransactionBatchCommitBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "txn_commit_bench.dbc")
    IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Could not create transaction commit benchmark database"}
    ENDIF
    XSharp.RDD.Dbc.Select("txn_commit_bench")
    CREATE TABLE txn_bench_tbl (id I PRIMARY KEY, grp I, txt C(24))
    INDEX ON grp TAG grp
    FOR LOCAL mode := 0 AS INT TO 2
        VAR useTransaction := mode != 0
        IF mode == 2
            XSharp.RDD.DbTransactionManager.TransactionDurability := TRUE
        ENDIF
        VAR samples := List<REAL8>{iterations}
        VAR timer := Stopwatch{}
        VAR commitSamples := List<REAL8>{iterations}
        VAR commitTimer := Stopwatch{}
        FOR LOCAL sample := -warmups TO iterations - 1
            ZAP IN txn_bench_tbl
            VAR baseId := (sample + warmups + 1) * 10000
            timer:Restart()
            IF useTransaction
                BEGIN TRANSACTION
            ENDIF
            FOR LOCAL i := 1 AS INT TO 500
                INSERT INTO txn_bench_tbl VALUES (baseId + i, i % 25, "row_" + AllTrim(Str(i)))
            NEXT
            UPDATE txn_bench_tbl SET txt = "updated" WHERE grp = 7
            IF useTransaction
                commitTimer:Restart()
                END TRANSACTION
                commitTimer:Stop()
                IF sample >= 0
                    commitSamples:Add(commitTimer:Elapsed:TotalMilliseconds)
                ENDIF
            ENDIF
            timer:Stop()
            IF RecCount("txn_bench_tbl") != 500 .OR. !Seek(baseId + 250, "txn_bench_tbl", "id")
                THROW Exception{"Unexpected transaction commit benchmark state"}
            ENDIF
            IF sample >= 0
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
        NEXT
        VAR label := IIF(mode == 2, "Durable", IIF(useTransaction, "Inside transaction", "Unbatched"))
        XSharp.RDD.DbTransactionManager.TransactionDurability := FALSE
        Console.WriteLine(i"  {label} median {SampleMedian(samples):F3} ms (500 inserts + indexed update)")
        IF useTransaction
            Console.WriteLine(i"  END TRANSACTION median {SampleMedian(commitSamples):F3} ms")
            IF mode == 2
                VAR journal := TYPEOF(XSharp.RDD.DbTransactionManager):Assembly:GetType("XSharp.RDD.DurableUndo", TRUE)
                VAR flags := System.Reflection.BindingFlags.NonPublic | System.Reflection.BindingFlags.Static
                VAR flushes := journal:GetField("FlushCount", flags):GetValue(NULL)
                VAR size := journal:GetField("JournalBytes", flags):GetValue(NULL)
                Console.WriteLine(i"  Last durable batch journal {size} bytes, {flushes} forced flushes by coordinator")
            ENDIF
        ENDIF
    NEXT
    RETURN

FUNCTION TransactionCdxRebaseBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "rebase_bench.dbc")
    IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Could not create the rebase benchmark database"}
    ENDIF
    XSharp.RDD.Dbc.Select("rebase_bench")
    CREATE TABLE rebase_rows (id I PRIMARY KEY)
    FOR VAR row := 1 TO 5000
        INSERT INTO rebase_rows VALUES (row)
    NEXT
    CLOSE TABLES
    VAR tablePath := System.IO.Path.Combine(SetDefault(), "rebase_rows.dbf")
    DbUseArea(TRUE, "DBFVFP", tablePath, "rebase_rows", TRUE, FALSE)
    VAR writer := RuntimeState.DataSession
    VAR concurrentWriter := XSharp.RDD.DataSession{"rebase benchmark writer"}
    TRY
        RuntimeState.SetDataSession(concurrentWriter)
        DbUseArea(TRUE, "DBFVFP", tablePath, "rebase_other", TRUE, FALSE)
        RuntimeState.SetDataSession(writer)
        FOR VAR mode := 0 TO 1
            VAR samples := List<REAL8>{iterations}
            VAR timer := Stopwatch{}
            FOR VAR sample := -warmups TO iterations - 1
                BEGIN TRANSACTION
                UPDATE rebase_rows SET id = id + 100000 WHERE id BETWEEN 100 AND 199
                IF mode == 1
                    VAR added := 10000 + sample + warmups
                    RuntimeState.SetDataSession(concurrentWriter)
                    INSERT INTO rebase_other VALUES (added)
                    RuntimeState.SetDataSession(writer)
                ENDIF
                timer:Restart()
                IF !Seek(100199, "rebase_rows", "id")
                    THROW InvalidOperationException{"Staged key missing during CDX rebase benchmark"}
                ENDIF
                timer:Stop()
                ROLLBACK
                IF sample >= 0
                    samples:Add(timer:Elapsed:TotalMilliseconds)
                ENDIF
            NEXT
            VAR label := IIF(mode == 0, "Unchanged version", "Forced rebase")
            Console.WriteLine(i"  {label} median {SampleMedian(samples):F3} ms (100 staged key changes)")
        NEXT
    FINALLY
        RuntimeState.SetDataSession(concurrentWriter)
        concurrentWriter:CloseAll()
        RuntimeState.SetDataSession(writer)
    END TRY
    RETURN

FUNCTION TransactionReindexBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE TABLE rebuild_bench FREE (id I, grp I, description C(48))
    FOR VAR row := 1 TO 5000
        INSERT INTO rebuild_bench VALUES (row, row % 17, "description " + row:ToString())
    NEXT
    INDEX ON id TAG id
    INDEX ON grp TAG grp
    IF !MakeTransactable("rebuild_bench")
        THROW InvalidOperationException{"Could not register the rebuild benchmark table"}
    ENDIF
    VAR samples := List<REAL8>{iterations}
    VAR timer := Stopwatch{}
    FOR VAR sample := -warmups TO iterations - 1
        BEGIN TRANSACTION
        timer:Restart()
        IF !OrdListRebuild()
            THROW InvalidOperationException{"Transactional REINDEX failed"}
        ENDIF
        END TRANSACTION
        timer:Stop()
        IF !Seek(4979, "rebuild_bench", "id") .OR. !Seek(3, "rebuild_bench", "grp")
            THROW InvalidOperationException{"Could not find keys in rebuilt indexes"}
        ENDIF
        IF sample >= 0
            samples:Add(timer:Elapsed:TotalMilliseconds)
        ENDIF
    NEXT
    Console.WriteLine(i"  Transactional REINDEX and commit median {SampleMedian(samples):F3} ms (5000 rows, two tags)")
    RETURN

FUNCTION TransactionRollbackBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR databasePath := System.IO.Path.Combine(SetDefault(), "txn_rb_bench.dbc")
    IF !XSharp.RDD.Dbc.Create(databasePath) .OR. !XSharp.RDD.Dbc.Open(databasePath, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Could not create transaction rollback benchmark database"}
    ENDIF
    XSharp.RDD.Dbc.Select("txn_rb_bench")
    CREATE TABLE txn_rb_tbl (id I PRIMARY KEY, val C(20), note M)
    FOR LOCAL i := 1 AS INT TO 200
        INSERT INTO txn_rb_tbl VALUES (i, "seed", "memo_seed")
    NEXT
    VAR samples := List<REAL8>{iterations}
    VAR timer := Stopwatch{}
    FOR LOCAL sample := -warmups TO iterations - 1
        timer:Restart()
        BEGIN TRANSACTION
            FOR LOCAL i := 1 AS INT TO 300
                INSERT INTO txn_rb_tbl VALUES (1000 + i, "staged", "memo_staged")
            NEXT
            UPDATE txn_rb_tbl SET val = "modified", note = "memo_mod" WHERE id <= 100
        ROLLBACK
        timer:Stop()
        IF RecCount("txn_rb_tbl") != 200
            THROW Exception{"Unexpected transaction rollback RecCount"}
        ENDIF
        IF sample >= 0
            samples:Add(timer:Elapsed:TotalMilliseconds)
        ENDIF
    NEXT
    Console.WriteLine(i"  Rollback median {SampleMedian(samples):F3} ms (300 inserts + 100 memo updates)")
    RETURN

FUNCTION TransactionDriverPaths(warmups AS INT, iterations AS INT) AS VOID
    FOREACH VAR driver IN <STRING>{"DBF", "DBFCDX", "DBFVFP"}
        VAR path := System.IO.Path.Combine(SetDefault(), driver + "_paths.dbf")
        IF !DbCreate(path, {{"ID", "N", 8, 0}}, driver, TRUE, "paths")
            THROW Exception{"Cannot create " + driver}
        ENDIF
        VAR indexed := driver != "DBF"
        IF indexed
            INDEX ON id TAG byid
        ENDIF
        DbCloseArea()
        DbUseArea(TRUE, driver, path, "paths", TRUE, FALSE)
        VAR appendTimes := List<REAL8>{}
        VAR readTimes := List<REAL8>{}
        VAR updateTimes := List<REAL8>{}
        VAR timer := Stopwatch{}
        FOR VAR sample := -warmups TO iterations - 1
            VAR startId := RecCount()
            timer:Restart()
            FOR VAR row := 1 TO 500
                DbAppend()
                FieldPut(1, startId + row)
            NEXT
            DbCommit()
            DbUnlock()
            timer:Stop()
            IF RecCount() != startId + 500
                THROW Exception{"Unexpected append count"}
            ENDIF
            IF sample >= 0
                appendTimes:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            timer:Restart()
            FOR VAR row := 1 TO 500
                IF indexed
                    IF !Seek(startId + row, "paths", "byid")
                        THROW Exception{"Missing key"}
                    ENDIF
                ELSE
                    DbGoTo(startId + row)
                ENDIF
                IF (INT)FieldGet(1) != startId + row
                    THROW Exception{"Unexpected record"}
                ENDIF
            NEXT
            timer:Stop()
            IF sample >= 0
                readTimes:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            timer:Restart()
            FOR VAR row := 1 TO 500
                DbGoTo(startId + row)
                IF !RLock()
                    THROW Exception{"Missing record lock"}
                ENDIF
                FieldPut(1, -(startId + row))
                DbUnlock()
            NEXT
            timer:Stop()
            IF sample >= 0
                updateTimes:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
        NEXT
        Console.WriteLine(i"  {driver} shared 500 rows, append {SampleMedian(appendTimes):F3}, read {SampleMedian(readTimes):F3}, update {SampleMedian(updateTimes):F3} ms")
        IF driver == "DBFVFP"
            MakeTransactable()
            FOR VAR number := 1 TO 8
                DbUseArea(TRUE, driver, path, "other" + number:ToString(), TRUE, FALSE)
            NEXT
            DbSelectArea("paths")
            readTimes:Clear()
            updateTimes:Clear()
            FOR VAR sample := -warmups TO iterations - 1
                BEGIN TRANSACTION
                BEGIN TRANSACTION
                DbGoTo(1)
                IF !RLock()
                    THROW Exception{"Cannot lock staged row"}
                ENDIF
                FieldPut(1, 1)
                DbCommit()
                timer:Restart()
                FOR VAR row := 1 TO 500
                    IF !Seek(IIF(row == 1, 1, -row), "paths", "byid")
                        THROW Exception{"Missing staged key"}
                    ENDIF
                NEXT
                timer:Stop()
                IF sample >= 0
                    readTimes:Add(timer:Elapsed:TotalMilliseconds)
                ENDIF
                timer:Restart()
                ROLLBACK
                ROLLBACK
                timer:Stop()
                IF sample >= 0
                    updateTimes:Add(timer:Elapsed:TotalMilliseconds)
                ENDIF
            NEXT
            Console.WriteLine(i"  DBFVFP 500 staged seeks {SampleMedian(readTimes):F3}, nested rollback with nine aliases {SampleMedian(updateTimes):F3} ms")
        ENDIF
        CLOSE TABLES
    NEXT
    RETURN

FUNCTION TransactionDatabaseBatch(multiple AS LOGIC, warmups AS INT, iterations AS INT) AS VOID
    FOR VAR n := 1 TO 4
        IF multiple .OR. n == 1
            VAR name := "benchdb" + n:ToString()
            VAR path := System.IO.Path.Combine(SetDefault(), name + ".dbc")
            IF !XSharp.RDD.Dbc.Create(path) .OR. !XSharp.RDD.Dbc.Open(path, FALSE, FALSE, FALSE)
                THROW Exception{"Cannot create " + name}
            ENDIF
            XSharp.RDD.Dbc.Select(name)
        ENDIF
        SWITCH n
        CASE 1
            CREATE TABLE batch1 (id I PRIMARY KEY, note M)
        CASE 2
            CREATE TABLE batch2 (id I PRIMARY KEY, note M)
        CASE 3
            CREATE TABLE batch3 (id I PRIMARY KEY, note M)
        OTHERWISE
            CREATE TABLE batch4 (id I PRIMARY KEY, note M)
        END SWITCH
    NEXT
    VAR timer := Stopwatch{}
    FOR VAR mode := 0 TO 2
        VAR samples := List<REAL8>{}
        FOR VAR sample := -warmups TO iterations - 1
            FOR VAR n := 1 TO 4
                DbSelectArea("batch" + n:ToString())
                DbZap()
            NEXT
            timer:Restart()
            VAR batches := IIF(mode == 0, 25, 1)
            VAR depth := IIF(mode == 2, 5, 1)
            FOR VAR batch := 1 TO batches
                FOR VAR level := 1 TO depth
                    BEGIN TRANSACTION
                NEXT
                FOR VAR n := 1 TO 4
                    DbSelectArea("batch" + n:ToString())
                    FOR VAR row := 1 TO IIF(mode == 0, 1, 250)
                        DbAppend()
                        FieldPut(1, batch * 1000 + row)
                        FieldPut(2, "memo" + row:ToString())
                    NEXT
                NEXT
                FOR VAR level := 1 TO depth
                    IF mode == 2
                        ROLLBACK
                    ELSE
                        END TRANSACTION
                    ENDIF
                NEXT
            NEXT
            timer:Stop()
            FOR VAR n := 1 TO 4
                IF (INT)RecCount("batch" + n:ToString()) != IIF(mode == 2, 0, IIF(mode == 0, 25, 250))
                    THROW Exception{"Incorrect database batch size"}
                ENDIF
            NEXT
            IF sample >= 0
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
        NEXT
        VAR label := IIF(mode == 0, "25 small commits", IIF(mode == 1, "1000 memo inserts and commit", "1000 memo inserts and five-level rollback"))
        Console.WriteLine(i"  Four tables, {label} {SampleMedian(samples):F3} ms")
    NEXT
    RETURN

FUNCTION DenseDmlBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR dense_rows (Id I, Qty I)
    FOR VAR n := 1 TO 2000
        DbAppend()
        FieldPut(1, n)
    NEXT
    MeasureDmlPair(warmups, iterations, FALSE)
    RETURN

FUNCTION DuplicateSourceDmlBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE CURSOR duplicate_source (Id I, Qty I)
    CREATE CURSOR dense_rows (Id I, Qty I)
    FOR VAR n := 1 TO 200
        INSERT INTO dense_rows VALUES (n, 0)
        INSERT INTO duplicate_source VALUES (n, 1)
        INSERT INTO duplicate_source VALUES (n, 2)
    NEXT
    MeasureDmlPair(warmups, iterations, TRUE)
    SELECT Id AS TargetId, Qty FROM duplicate_source INTO CURSOR duplicate_keys READWRITE
    Console.WriteLine("  Unqualified join keys")
    MeasureDmlPair(warmups, iterations, TRUE, TRUE)
    RETURN

STATIC FUNCTION MeasureDmlPair(warmups AS INT, iterations AS INT, multi AS LOGIC, unqualified := FALSE AS LOGIC) AS VOID
    LOCAL count := IIF(multi, 200, 2000) AS INT
    VAR timer := Stopwatch{}
    FOREACH VAR disabled IN <LOGIC>{FALSE, TRUE}
        AppContext.SetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, disabled)
        VAR updates := List<REAL8>{iterations}
        VAR deletes := List<REAL8>{iterations}
        FOR VAR sample := -warmups TO iterations - 1
            DbSelectArea("dense_rows")
            timer:Restart()
            IF unqualified
                UPDATE dense_rows SET Qty = duplicate_keys.Qty FROM duplicate_keys WHERE Id = TargetId
            ELSEIF multi
                UPDATE dense_rows SET Qty = duplicate_source.Qty FROM duplicate_source ;
                    WHERE dense_rows.Id = duplicate_source.Id
            ELSE
                UPDATE dense_rows SET Qty = 1 WHERE Id > 0
            ENDIF
            timer:Stop()
            IF _TALLY != count
                THROW Exception{"Unexpected UPDATE tally"}
            ENDIF
            IF sample >= 0
                updates:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            DbGoTop()
            IF (INT)FieldGet(2) != 1
                THROW Exception{"Expected the first matching value"}
            ENDIF
            timer:Restart()
            IF unqualified
                DELETE dense_rows FROM duplicate_keys WHERE Id = TargetId
            ELSEIF multi
                DELETE dense_rows FROM duplicate_source WHERE dense_rows.Id = duplicate_source.Id
            ELSE
                DELETE FROM dense_rows WHERE Qty = 1
            ENDIF
            timer:Stop()
            IF _TALLY != count
                THROW Exception{"Unexpected DELETE tally"}
            ENDIF
            IF sample >= 0
                deletes:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            RECALL ALL
            UPDATE dense_rows SET Qty = 0
        NEXT
        VAR label := IIF(disabled, "Baseline", "Optimized")
        Console.WriteLine(i"  {label} UPDATE {SampleMedian(updates):F3} ms, DELETE {SampleMedian(deletes):F3} ms")
    NEXT
    RETURN

FUNCTION DurableSchemaBenchmark(warmups AS INT, iterations AS INT) AS VOID
    VAR database := System.IO.Path.Combine(SetDefault(), "ddlbench.dbc")
    IF !XSharp.RDD.Dbc.Create(database) .OR. !XSharp.RDD.Dbc.Open(database, FALSE, FALSE, FALSE)
        THROW InvalidOperationException{"Cannot create catalog"}
    ENDIF
    XSharp.RDD.Dbc.Select("ddlbench")
    TRY
        FOREACH VAR durable IN <LOGIC>{FALSE, TRUE}
            XSharp.RDD.DbTransactionManager.TransactionDurability := durable
            FOREACH VAR count IN <INT>{10, 5000}
                VAR creation := List<REAL8>{}
                VAR alteration := List<REAL8>{}
                VAR selection := List<REAL8>{}
                VAR removal := List<REAL8>{}
                FOR VAR run := 1 TO warmups + iterations
                    VAR timer := Stopwatch.StartNew()
                    CREATE TABLE benchrows (id I PRIMARY KEY, note M)
                    IF run > warmups
                        creation:Add(timer:Elapsed:TotalMilliseconds)
                    ENDIF
                    FOR VAR row := 1 TO count
                        INSERT INTO benchrows VALUES (row, "payload")
                    NEXT
                    timer:Restart()
                    ALTER TABLE benchrows ADD COLUMN quantity I
                    IF run > warmups
                        alteration:Add(timer:Elapsed:TotalMilliseconds)
                    ENDIF
                    timer:Restart()
                    SELECT id FROM benchrows INTO TABLE benchcopy
                    IF run > warmups
                        selection:Add(timer:Elapsed:TotalMilliseconds)
                    ENDIF
                    IF RecCount("benchcopy") != count
                        THROW InvalidOperationException{"Incomplete SELECT destination"}
                    ENDIF
                    DROP TABLE benchcopy
                    timer:Restart()
                    DROP TABLE benchrows
                    IF run > warmups
                        removal:Add(timer:Elapsed:TotalMilliseconds)
                    ENDIF
                NEXT
                Console.WriteLine(i"  Durable {durable}, {count} rows, median ms CREATE {SampleMedian(creation):F2}, ALTER {SampleMedian(alteration):F2}, SELECT {SampleMedian(selection):F2}, DROP {SampleMedian(removal):F2}")
            NEXT
        NEXT
    FINALLY
        XSharp.RDD.DbTransactionManager.TransactionDurability := FALSE
    END TRY
    RETURN

FUNCTION DurableOpenBenchmark(warmups AS INT, iterations AS INT) AS VOID
    CREATE TABLE openbench FREE (id I)
    CLOSE TABLES
    VAR allocated := AllocationCounter()
    TRY
        FOREACH VAR durable IN <LOGIC>{FALSE, TRUE}
            XSharp.RDD.DbTransactionManager.TransactionDurability := durable
            FOR VAR mode := 0 TO 2
                VAR samples := List<REAL8>{}
                VAR allocations := List<REAL8>{}
                FOR VAR run := 1 TO warmups + iterations
                    VAR before := IIF(allocated == NULL, 0L, allocated())
                    VAR timer := Stopwatch.StartNew()
                    FOR VAR n := 1 TO 100
                        IF !DbUseArea(TRUE, "DBFVFP", "openbench.dbf", "openbench", mode != 0, mode == 2)
                            THROW System.IO.IOException{"Open failed"}
                        ENDIF
                        DbCloseArea()
                    NEXT
                    IF run > warmups
                        samples:Add(timer:Elapsed:TotalMilliseconds)
                        IF allocated != NULL
                            allocations:Add((REAL8)(allocated() - before))
                        ENDIF
                    ENDIF
                NEXT
                VAR label := IIF(mode == 0, "exclusive", IIF(mode == 1, "shared", "read-only"))
                Console.WriteLine(i"  Durable {durable}, {label}, 100 opens {SampleMedian(samples):F3} ms")
                IF allocations:Count != 0
                    Console.WriteLine(i"  Median {SampleMedian(allocations):F0} allocated bytes")
                ENDIF
            NEXT
        NEXT
    FINALLY
        XSharp.RDD.DbTransactionManager.TransactionDurability := FALSE
    END TRY
    RETURN
