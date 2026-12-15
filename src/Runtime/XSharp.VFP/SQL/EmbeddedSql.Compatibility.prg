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

PARTIAL STATIC CLASS FoxEmbeddedSQL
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
