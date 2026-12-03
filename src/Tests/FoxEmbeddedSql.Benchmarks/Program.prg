USING System
USING System.Collections.Generic
USING System.Diagnostics
USING System.Globalization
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
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"SparseOptimization", { warmup, runs => SparseOptimizationBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CorrelatedInOptimization", { warmup, runs => CorrelatedInOptimizationBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"MembershipBitmap", { warmup, runs => MembershipBitmapBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreMultiTag", { warmup, runs => RushmoreMultiTagBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreNegatedResidual", { warmup, runs => RushmoreNegatedResidualBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreStandaloneNot", { warmup, runs => RushmoreStandaloneNotBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreIndexedOrDense", { warmup, runs => RushmoreIndexedOrBenchmark(18000, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreIndexedOrSparse", { warmup, runs => RushmoreIndexedOrBenchmark(20, warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreTypedOr", { warmup, runs => RushmoreTypedOrBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreBetweenRange", { warmup, runs => RushmoreBetweenRangeBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreInList", { warmup, runs => RushmoreInListBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreLikePrefix", { warmup, runs => RushmoreLikePrefixBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"IndexJoin", { warmup, runs => IndexJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"JoinWhereBitmapIndexJoin", { warmup, runs => JoinWhereBitmapIndexJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CommaEquiJoinHash", { warmup, runs => CommaEquiJoinHashBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"CardinalityHashOverIndex", { warmup, runs => CardinalityHashOverIndexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"AutoIncHashJoin", { warmup, runs => AutoIncHashJoinBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"GroupedExpression", { warmup, runs => GroupedExpressionBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreExpressionIndex", { warmup, runs => RushmoreExpressionIndexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreCompositePrefix", { warmup, runs => RushmoreCompositePrefixBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"RushmoreIsNullIndex", { warmup, runs => RushmoreIsNullIndexBenchmark(warmup, runs) }})
    benchmarks:Add(KeyValuePair<STRING, Action<INT, INT>>{"PureFunctionPrefilteredJoin", { warmup, runs => PureFunctionPrefilteredJoinBenchmark(warmup, runs) }})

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
    LOCAL count AS INT
    IF !Int32.TryParse(ReadArgument(args, index, option), NumberStyles.None, CultureInfo.InvariantCulture, OUT count) ;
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

FUNCTION MeasureBenchmark(query AS STRING, resultAlias AS STRING, warmups AS INT, iterations AS INT, ;
    disableOptimizations AS LOGIC, verifyResult AS Action, captureDiagnostics AS Func<LOGIC, Action>) AS REAL8
    AppContext.SetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, disableOptimizations)
    LOCAL samples := List<REAL8>{iterations} AS List<REAL8>
    LOCAL timer := Stopwatch{} AS Stopwatch
    FOR VAR sample := -warmups TO iterations - 1
        LOCAL verifyDiagnostics := NULL AS Action
        IF captureDiagnostics != NULL
            verifyDiagnostics := captureDiagnostics(disableOptimizations)
        ENDIF

        TRY
            timer:Restart()
            __SqlSelect(query)
            timer:Stop()
            IF sample >= 0
                samples:Add(timer:Elapsed:TotalMilliseconds)
            ENDIF
            IF !Used(resultAlias)
                THROW Exception{"Expected result cursor " + resultAlias}
            ENDIF
            DbSelectArea(resultAlias)
            verifyResult()
            IF verifyDiagnostics != NULL
                verifyDiagnostics()
            ENDIF
        FINALLY
            IF Used(resultAlias)
                DbCloseArea(resultAlias)
            ENDIF
        END TRY
    NEXT

    samples:Sort()
    LOCAL middle := (iterations - iterations % 2) / 2 AS INT
    IF iterations % 2 == 0
        RETURN (samples[middle - 1] + samples[middle]) / 2
    ENDIF
    RETURN samples[middle]
