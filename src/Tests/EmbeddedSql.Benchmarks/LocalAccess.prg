USING System
USING System.Diagnostics
USING System.Collections.Generic

FUNCTION LocalAccessBenchmark(warmups AS INT, iterations AS INT) AS VOID
    MeasureLocals("one", { => OneLocal() }, warmups, iterations)
    MeasureLocals("eight", { => EightLocals() }, warmups, iterations)
    MeasureLocals("thirty-two", { => ManyLocals() }, warmups, iterations)
    MeasureLocals("long names", { => LongNames() }, warmups, iterations)
    MeasureLocals("read", { => ReadLocal() }, warmups, iterations)
    MeasureLocals("write", { => WriteLocal() }, warmups, iterations)
    MeasureLocals("arithmetic", { => Arithmetic() }, warmups, iterations)
    // Each invocation enters and leaves a new memory-variable scope.
    MeasureLocals("unused scope", { => PrivateScope(FALSE) }, warmups, iterations, 1000)
    MeasureLocals("short read", { => ReadOnce() }, warmups, iterations, 1000)
    MeasureLocals("private", { => PrivateScope(TRUE) }, warmups, iterations, 1000)
    RETURN

STATIC FUNCTION MeasureLocals(label AS STRING, workload AS Action, warmups AS INT, iterations AS INT, repetitions := 1 AS INT) AS VOID
    VAR allocated := AllocationCounter()
    VAR times := List<REAL8>{}
    VAR watch := Stopwatch{}
    LOCAL bytes := 0 AS INT64
    FOR VAR n := 1 - warmups TO iterations
        VAR before := IIF(allocated == NULL, 0, allocated())
        watch:Restart()
        FOR VAR run := 1 TO repetitions
            workload()
        NEXT
        watch:Stop()
        IF n > 0
            IF allocated != NULL
                bytes += allocated() - before
            ENDIF
            times:Add(watch:Elapsed:TotalMilliseconds)
        ENDIF
    NEXT
    times:Sort()
    Console.WriteLine(i"{label}: {times[(INT)(iterations / 2)]:F3} ms, {bytes / iterations} bytes per run")
    RETURN

STATIC FUNCTION ReadOnce() AS VOID
    LOCAL counter := 42 AS INT
    IF (INT)MemVarGet("counter") != counter
        THROW Exception{"Unexpected counter"}
    ENDIF
    RETURN

STATIC FUNCTION PrivateScope(createVariable AS LOGIC) AS VOID
    IF createVariable
        PRIVATE privateCounter
    ENDIF
    RETURN

STATIC FUNCTION OneLocal() AS VOID
    LOCAL counter := 0 AS INT
    DO WHILE counter < 1000
        MemVarPut("counter", (INT)MemVarGet("counter") + 1)
    ENDDO
    RETURN

// The unused locals deliberately increase the number of published names.
#pragma warnings(219, off)
STATIC FUNCTION EightLocals() AS VOID
    LOCAL counter := 0 AS INT
    LOCAL a1, a2, a3, a4, a5, a6, a7 AS INT
    DO WHILE counter < 1000
        MemVarPut("counter", (INT)MemVarGet("counter") + 1)
    ENDDO
    RETURN

STATIC FUNCTION ManyLocals() AS VOID
    LOCAL counter := 0 AS INT
    LOCAL a1, a2, a3, a4, a5, a6, a7 AS INT
    LOCAL b1, b2, b3, b4, b5, b6, b7, b8 AS INT
    LOCAL c1, c2, c3, c4, c5, c6, c7, c8 AS INT
    LOCAL d1, d2, d3, d4, d5, d6, d7, d8 AS INT
    DO WHILE counter < 1000
        MemVarPut("counter", (INT)MemVarGet("counter") + 1)
    ENDDO
    RETURN

STATIC FUNCTION LongNames() AS VOID
    LOCAL counter := 0 AS INT
    LOCAL customerAccountIdentifier, customerBillingAddress, customerShippingAddress AS INT
    LOCAL customerPaymentMethod, customerContactInformation, customerTransactionHistory, customerOrderDetails AS INT
    DO WHILE counter < 1000
        MemVarPut("counter", (INT)MemVarGet("counter") + 1)
    ENDDO
    RETURN

#pragma warnings(219, default)

STATIC FUNCTION ReadLocal() AS VOID
    LOCAL counter := 42 AS INT
    FOR VAR n := 1 TO 1000
        IF (INT)MemVarGet("counter") != counter
            THROW Exception{"Unexpected counter"}
        ENDIF
    NEXT
    RETURN

STATIC FUNCTION WriteLocal() AS VOID
    LOCAL counter := 0 AS INT
    FOR VAR n := 1 TO 1000
        MemVarPut("counter", n)
    NEXT
    IF counter != 1000
        THROW Exception{"Unexpected counter"}
    ENDIF
    RETURN

STATIC FUNCTION Arithmetic() AS VOID
    LOCAL counter := 0 AS INT
    MemVarPut("counter", 1)
    DO WHILE counter < 1000000
        counter++
    ENDDO
    IF counter != 1000000
        THROW Exception{"Unexpected counter"}
    ENDIF
    RETURN
