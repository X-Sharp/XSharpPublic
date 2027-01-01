USING System
USING XSharp.VFP

// MCompile can already have cached its compiler before the test selected /fox2.
FUNCTION RunWithFoxParenArrayAccess(work AS Action, enabled AS LOGIC) AS VOID
    VAR dialect := RuntimeState.Dialect
    TRY
        RuntimeState.Dialect := XSharpDialect.FoxPro
        VAR options := ((XSharp.Runtime.MacroCompiler)RuntimeState.MacroCompiler):Options
        VAR previous := options:FoxParenArrayAccess
        TRY
            options:FoxParenArrayAccess := enabled
            work()
        FINALLY
            options:FoxParenArrayAccess := previous
        END TRY
    FINALLY
        RuntimeState.Dialect := dialect
    END TRY
    RETURN

FUNCTION RunInEmbeddedSqlScope(work AS Action, disableOptimizations AS LOGIC) AS VOID
    LOCAL switchName := EmbeddedSqlRuntimeOptions.DisableOptimizationsSwitch AS STRING
    AppContext.TryGetSwitch(switchName, OUT VAR previousSwitch)
    LOCAL previousDialect := RuntimeState.Dialect AS XSharpDialect
    VAR previousAutoLock := RuntimeState.AutoLock
    VAR previousAutoUnlock := RuntimeState.AutoUnLock
    LOCAL previousRdd := RddSetDefault() AS STRING
    LOCAL previousFloatDelta := RuntimeState.FloatDelta AS REAL8
    LOCAL previousDirectory := Environment.CurrentDirectory AS STRING
    LOCAL previousDefault := SetDefault() AS STRING
    LOCAL previousPath := SetPath() AS STRING
    VAR previousMultiLocks := RuntimeState.GetValue<LOGIC>(Set.MultiLocks)
    VAR previousSqlBuffering := RuntimeState.GetValue<LOGIC>(Set.SqlBuffering)
    LOCAL previousAutoOpen := RuntimeState.GetValue<LOGIC>(Set.AutoOpen) AS LOGIC
    LOCAL previousDeleted := SetDeleted() AS LOGIC
    LOCAL previousErrorBlock := ErrorBlock() AS USUAL
    LOCAL folder := System.IO.Path.Combine(System.IO.Path.GetTempPath(), ;
        "FoxEmbeddedSql-" + Guid.NewGuid():ToString("N")) AS STRING

    System.IO.Directory.CreateDirectory(folder)
    TRY
        // The xUnit host has no XSharp entry point to select the FoxPro dialect.
        RuntimeState.Dialect := XSharpDialect.FoxPro
        RuntimeState.AutoLock := { => __FoxAutoLock() }
        RuntimeState.AutoUnLock := { => __FoxAutoUnLock() }
        RddSetDefault("DBFVFP")
        // DBC scenarios need their structural indexes opened automatically.
        RuntimeState.SetValue(Set.AutoOpen, TRUE)
        SetDefault(folder)
        AppContext.SetSwitch(switchName, disableOptimizations)
        // Dedicated FLOATDELTA scenarios set their own nonzero values.
        RuntimeState.FloatDelta := 0
        ErrorBlock({|error| ThrowEmbeddedSqlTestError(error)})
        work()
    FINALLY
        TRY
            ErrorBlock(previousErrorBlock)
            IF XSharp.RDD.DbTransactionManager.CleanupPending
                XSharp.RDD.DbTransactionManager.RetryCleanup()
            ENDIF
            XSharp.RDD.DbTransactionManager.RollbackAll()
            __VFPCloseDatabases(TRUE)
        FINALLY
            AppContext.SetSwitch(switchName, previousSwitch)
            RuntimeState.FloatDelta := previousFloatDelta
            SetDeleted(previousDeleted)
            RuntimeState.SetValue(Set.MultiLocks, previousMultiLocks)
            RuntimeState.SetValue(Set.SqlBuffering, previousSqlBuffering)
            RuntimeState.SetValue(Set.AutoOpen, previousAutoOpen)
            RuntimeState.Dialect := previousDialect
            RuntimeState.AutoLock := previousAutoLock
            RuntimeState.AutoUnLock := previousAutoUnlock
            RddSetDefault(previousRdd)
            SetDefault(previousDefault)
            SetPath(previousPath)
            Environment.CurrentDirectory := previousDirectory
            // Windows can briefly retain the working directory after worker exit.
            // No EXIT inside the TRY: in the FoxPro dialect EXIT there leaves the TRY, not the loop (as in VFP).
            LOCAL deleted := FALSE AS LOGIC
            FOR VAR attempt := 1 TO 5
                IF deleted
                    EXIT
                ENDIF
                TRY
                    System.IO.Directory.Delete(folder, TRUE)
                    deleted := TRUE
                CATCH failure AS System.IO.IOException
                    IF failure:HResult != -2147024864 .OR. attempt == 5 // ERROR_SHARING_VIOLATION
                        THROW
                    ENDIF
                    System.Threading.Thread.Sleep(50)
                END TRY
            NEXT
        END TRY
    END TRY
    RETURN

FUNCTION ThrowEmbeddedSqlTestError(oError AS OBJECT) AS USUAL
    IF oError IS Exception VAR ex
        THROW ex
    ENDIF
    THROW Exception{"Unexpected embedded SQL runtime error"}
