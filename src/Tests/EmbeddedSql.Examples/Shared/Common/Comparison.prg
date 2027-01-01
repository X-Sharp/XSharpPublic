USING System
USING System.Collections.Generic
USING System.Diagnostics
USING XSharp

// Keep the report SQL independent of timing, diagnostics and verification.
// AppContext and the diagnostic counters are process-wide. Run serially.
CLASS ReportComparison
    PRIVATE CONST SwitchName := "XSharp.VFP.EmbeddedSql.DisableOptimizations" AS STRING
    PRIVATE counters AS StrategyCounters
    PRIVATE temporaryOnly AS LOGIC

    CONSTRUCTOR(showCounters AS LOGIC, temporaryOnly := FALSE AS LOGIC)
        SELF:temporaryOnly := temporaryOnly
        IF showCounters .OR. temporaryOnly
            SELF:counters := StrategyCounters{showCounters}
        ENDIF
        IF temporaryOnly
            Console.WriteLine("Only temporary indexes change. Both runs use the SQL optimizer.")
        ENDIF
        Console.WriteLine("Report                     Rows     Enabled    Disabled   Speedup   Results")
        RETURN

    METHOD Compare(title AS STRING, expected AS INT, report AS Action) AS VOID
        AppContext.TryGetSwitch(SwitchName, OUT VAR disabled)
        VAR optimize := RuntimeState.Optimize
        VAR temporary := RuntimeState.SqlOptimizeTemporaryIndexes
        VAR delta := RuntimeState.FloatDelta
        VAR deleted := SetDeleted(FALSE)
        VAR area := RuntimeState.CurrentWorkarea
        TRY
            RuntimeState.Optimize := TRUE
            RuntimeState.FloatDelta := 0
            VAR enabled := SELF:Measure(report, FALSE)
            VAR baseline := SELF:Measure(report, TRUE)
            Require(enabled:Rows == expected, title + " row count " + enabled:Rows:ToString())
            Require(enabled:SameResults(baseline), title + " schema or data")
            VAR speedup := "N/A"
            IF enabled:Milliseconds > 0
                speedup := (baseline:Milliseconds / enabled:Milliseconds):ToString("F2") + "x"
            ENDIF
            Console.WriteLine(String.Format("{0,-24} {1,6} {2,8:F2} ms {3,8:F2} ms {4,9}   Equal", ;
                title, enabled:Rows, enabled:Milliseconds, baseline:Milliseconds, speedup))
            IF SELF:counters != NULL
                Console.WriteLine("  Enabled   " + enabled:Strategies)
                Console.WriteLine("  Disabled  " + baseline:Strategies)
            ENDIF
        FINALLY
            AppContext.SetSwitch(SwitchName, disabled)
            RuntimeState.SqlOptimizeTemporaryIndexes := temporary
            RuntimeState.Optimize := optimize
            RuntimeState.FloatDelta := delta
            SetDeleted(deleted)
            DbSelectArea(area)
        END TRY
        RETURN

    PRIVATE METHOD Measure(report AS Action, disabled AS LOGIC) AS ReportResult
        IF SELF:temporaryOnly
            AppContext.SetSwitch(SwitchName, FALSE)
            RuntimeState.SqlOptimizeTemporaryIndexes := !disabled
        ELSE
            AppContext.SetSwitch(SwitchName, disabled)
        ENDIF
        report:Invoke()
        DbCloseArea("report")
        IF SELF:counters != NULL
            SELF:counters:BeginSample()
        ENDIF
        VAR timer := Stopwatch.StartNew()
        report:Invoke()
        timer:Stop()
        VAR result := ReportResult{}
        result:Milliseconds := timer:Elapsed:TotalMilliseconds
        IF SELF:counters != NULL
            result:Strategies := SELF:counters:EndSample()
        ENDIF
        DbCloseArea("report")
        RETURN result
END CLASS

// Compare the actual stored values (including NULL and padding), in order.
// Formatting the values for display would hide differences in precision.
CLASS ReportResult
    PUBLIC Rows AS INT
    PUBLIC Milliseconds AS REAL8
    PUBLIC Strategies AS STRING
    PRIVATE values := List<OBJECT>{} AS List<OBJECT>

    CONSTRUCTOR()
        Require(String.Equals(Alias(), "report", StringComparison.OrdinalIgnoreCase), "report cursor")
        VAR cursor := RuntimeState.Workareas:CurrentWorkarea
        SELF:Rows := (INT)RecCount()
        Require(SELF:Rows == RuntimeState.Tally, "report tally")
        SELF:values:Add(cursor:FieldCount)
        FOR VAR n := 1 TO cursor:FieldCount
            VAR column := cursor:GetField(n)
            SELF:values:Add(column:Name)
            SELF:values:Add(column:Alias)
            SELF:values:Add(column:FieldType)
            SELF:values:Add(column:Length)
            SELF:values:Add(column:Decimals)
            SELF:values:Add(column:Flags)
        NEXT
        DbGoTop()
        DO WHILE !Eof()
            FOR VAR n := 1 TO cursor:FieldCount
                SELF:values:Add(cursor:GetValue(n))
            NEXT
            DbSkip()
        ENDDO
        RETURN

    METHOD SameResults(baseline AS ReportResult) AS LOGIC
        RETURN SELF:Rows == baseline:Rows .AND. System.Linq.Enumerable.SequenceEqual(SELF:values, baseline:values)
END CLASS
