USING System
USING System.Collections.Generic
USING System.Reflection

// Like the SQL test suite, read internal counters by reflection. These
// are implementation details, so a missing field is not a zero count.
CLASS StrategyCounters
    PRIVATE samples := Dictionary<FieldInfo, INT>{} AS Dictionary<FieldInfo, INT>

    CONSTRUCTOR(full AS LOGIC)
        SELF:Track("XSharp.Data.Sql.SqlOptimizationDiagnostics", ;
            "TemporaryIndexBuilds TemporaryIndexProbes TemporaryIndexReuses TemporaryIndexRejections")
        IF !full
            RETURN
        ENDIF
        SELF:Track("XSharp.Data.Query.QueryOptimizerDiagnostics", ;
            "IndexEqualitySeeks BoundedRangeScans InListSeeks IndexRangeEntriesScanned")
        SELF:Track("XSharp.Data.Sql.SqlOptimizationDiagnostics", ;
            "IndexOrderedTopPlans IndexOrderedTopRows ExactBitmapPlans PartialBitmapPlans " + ;
            "RangeCountPlans BitmapCountPlans HashJoins IndexJoins CorrelatedExistsPlans " + ;
            "CorrelatedScalarPlans CorrelatedQuantifiedPlans CorrelationIndexProbes " + ;
            "StreamingUnionAll AccessPlanFallbackOptimizationsDisabled")
        RETURN

    PRIVATE METHOD Track(typeName AS STRING, names AS STRING) AS VOID
        VAR owner := TYPEOF(XSharp.Data.Query.QueryOptimizer):Assembly:GetType(typeName)
        FOREACH VAR name IN names:Split(c' ')
            VAR counter := owner?:GetField(name, BindingFlags.Static | BindingFlags.NonPublic)
            IF counter != NULL .AND. counter:FieldType == TYPEOF(INT)
                SELF:samples:Add(counter, 0)
            ELSE
                Console.Error:WriteLine("Counter unavailable: " + name)
            ENDIF
        NEXT
        RETURN

    METHOD BeginSample() AS VOID
        FOREACH VAR counter IN List<FieldInfo>{SELF:samples:Keys}
            SELF:samples[counter] := (INT)counter:GetValue(NULL)
        NEXT
        RETURN

    METHOD EndSample() AS STRING
        VAR changes := List<STRING>{}
        FOREACH VAR sample IN SELF:samples
            VAR count := (INT)sample:Key:GetValue(NULL) - sample:Value
            IF count != 0
                changes:Add(sample:Key:Name + "=" + count:ToString())
            ENDIF
        NEXT
        IF changes:Count == 0
            RETURN "No tracked changes"
        ENDIF
        RETURN String.Join(", ", changes)
END CLASS
