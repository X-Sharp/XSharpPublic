USING XSharp.Data.Sql
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.VFP
PUBLIC STATIC CLASS EmbeddedSqlRuntimeOptions
    PUBLIC CONST DisableOptimizationsSwitch := ;
        XSharp.Data.Sql.EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    PUBLIC CONST DisableOutOfScopeJoinWorkAreaCompatibilitySwitch := ;
        XSharp.Data.Sql.EmbeddedSqlRuntimeOptions.DisableOutOfScopeJoinWorkAreaCompatibilitySwitch AS STRING

    PUBLIC STATIC METHOD OptimizationsEnabled() AS LOGIC
        RETURN XSharp.Data.Sql.EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    PUBLIC STATIC METHOD OutOfScopeJoinWorkAreaCompatibilityEnabled() AS LOGIC
        RETURN XSharp.Data.Sql.EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled()
END CLASS

// _TALLY can be assigned independently of the session's last command count.
INTERNAL STRUCTURE SqlDmlTally IMPLEMENTS System.IDisposable
    PRIVATE sessionCount AS LONG
    PRIVATE foxCount AS LONG

    INTERNAL STATIC METHOD Capture() AS SqlDmlTally
        VAR saved := SqlDmlTally{}
        saved:sessionCount := RuntimeState.Tally
        saved:foxCount := _TALLY
        RETURN saved

    INTERNAL METHOD Restore() AS VOID
        RuntimeState.Tally := SELF:sessionCount
        _TALLY := SELF:foxCount
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:Restore()
        RETURN
END STRUCTURE

PARTIAL STATIC CLASS FoxEmbeddedSQL
    STATIC METHOD ConvertForField(fieldInfo AS XSharp.RDD.Support.RddFieldInfo, newVal AS USUAL) AS USUAL
        RETURN SqlEngine.ConvertForField(fieldInfo, newVal)

    STATIC METHOD Convert(currentVal AS USUAL, newVal AS USUAL) AS USUAL
        RETURN SqlEngine.Convert(currentVal, newVal)

    STATIC METHOD ParseSqlSelect(sCommand AS STRING) AS FoxSelectContext
        RETURN SqlEngine.ParseSqlSelect(sCommand)

    STATIC METHOD ExecuteSelect(selectCtx AS FoxSelectContext) AS VOID
        SqlEngine.ExecuteSelect(selectCtx)
        _TALLY := RuntimeState.Tally
        RETURN

    STATIC METHOD AppendSelectResult(resultTable AS STRING, fieldList AS ARRAY, sourceValues AS USUAL[]) AS VOID
        SqlEngine.AppendSelectResult(resultTable, fieldList, sourceValues)
        RETURN

    INTERNAL STATIC METHOD SetSqlTally(count AS LONG) AS VOID
        RuntimeState.Tally := count
        _TALLY := count
        RETURN
END CLASS
END NAMESPACE
