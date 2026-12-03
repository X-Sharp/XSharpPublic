USING System
USING XSharp.VFP

FUNCTION SqlOptimizationCount(name AS STRING) AS INT
    VAR diagnosticType := System.Reflection.Assembly.Load("XSharp.VFP"):GetType("XSharp.VFP.SqlOptimizationDiagnostics", TRUE)
    VAR field := diagnosticType:GetField(name, System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic)
    RETURN (INT)field:GetValue(NULL)

FUNCTION VerifySqlOptimization(name AS STRING, previous AS INT) AS VOID
    LOCAL disabled := FALSE AS LOGIC
    AppContext.TryGetSwitch(EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch, OUT disabled)
    IF (SqlOptimizationCount(name) > previous) == disabled
        THROW Exception{"Unexpected optimizer selection: " + name}
    ENDIF
    RETURN

FUNCTION QueryOptimizerIndexSeekCount() AS INT
    RETURN QueryOptimizerDiagnostic("IndexEqualitySeeks")

FUNCTION QueryOptimizerDiagnostic(name AS STRING) AS INT
    VAR diagnostics := System.Reflection.Assembly.Load("XSharp.Data"):GetType( ;
        "XSharp.Data.Query.QueryOptimizerDiagnostics", TRUE)
    VAR counter := diagnostics:GetField(name, ;
        System.Reflection.BindingFlags.Static | System.Reflection.BindingFlags.NonPublic)
    RETURN (INT)counter:GetValue(NULL)
