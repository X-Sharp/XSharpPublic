// RuntimeStateTests.prg
// Unit tests for XSharp.Core RuntimeState (src/Runtime/XSharp.Core/State/State.prg)
// Requires: xunit (NuGet), XSharp.Core reference

USING Xunit
USING System.Threading
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Core.Tests

    [Collection("Runtime settings")];
    PUBLIC CLASS RuntimeStateTests

        [Theory, InlineData("W", TRUE), InlineData("M", TRUE), InlineData("G", TRUE), ;
            InlineData("P", TRUE), InlineData("Q", FALSE), InlineData("V", FALSE)];
        PUBLIC METHOD MemoStorage(fieldType AS STRING, expected AS LOGIC) AS VOID
            VAR field := RddFieldInfo{"Sample", fieldType, 4, 0}
            Assert.Equal(expected, field:IsMemo)
            RETURN

        // ─────────────────────────────────────────────
        // Default Values
        // ─────────────────────────────────────────────

        [Fact, Trait("Suite", "EmbeddedSQL")];
        PUBLIC METHOD CreationOptionsAreScopedToOpenInfo() AS VOID
            VAR original := XSharp.RDD.Support.DbOpenInfo{}
            Assert.Equal(-1, original:CreateCodePage)
            Assert.False(original:CreateTemporary)
            original:CreateCodePage := 850
            original:CreateTemporary := TRUE
            VAR copy := original:Clone()
            Assert.Equal(850, copy:CreateCodePage)
            Assert.True(copy:CreateTemporary)
            copy:CreateCodePage := 0
            copy:CreateTemporary := FALSE
            Assert.Equal(850, original:CreateCodePage)
            Assert.True(original:CreateTemporary)
            Assert.Equal(-1, XSharp.RDD.Support.DbOpenInfo{}:CreateCodePage)
            Assert.False(XSharp.RDD.Support.DbOpenInfo{}:CreateTemporary)
        END METHOD

        [Fact, Trait("Suite", "EmbeddedSQL")];
        PUBLIC METHOD TemporaryCreateExceptionRestoresSelection() AS VOID
            VAR areas := DataSession{"temporary creation"}
            VAR previous := RuntimeState.SetDataSession(areas)
            TRY
                VAR source := Workarea{}{Alias := "SOURCE"}
                Assert.True(areas:SetArea(1, source))
                VAR fields := <RddFieldInfo>{RddFieldInfo{"City", "C", 12, 0}}
                // The base work area accepts the schema but throws from Create.
                Assert.Throws<NotImplementedException>({ =>
                    CoreDb.Create("stage.dbf", fields, TYPEOF(Workarea), TRUE, "stage", "", TRUE, FALSE, -1, TRUE)
                })
                Assert.Same(source, areas:CurrentWorkarea)
                Assert.Null(areas:GetRDD(2))
                Assert.Equal(0u, areas:FindAlias("stage"))
            FINALLY
                DataSession.Close(areas)
                RuntimeState.SetDataSession(previous)
            END TRY
        END METHOD

        [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Suite", "EmbeddedSQL")];
        PUBLIC METHOD MoveAreaPreservesCursorState(selected AS LOGIC) AS VOID
            VAR areas := DataSession{"move cursor"}
            VAR staged := Workarea{}
            staged:SetOpenInfo(XSharp.RDD.Support.DbOpenInfo{"stage.dbf", "STAGE", 2, FALSE, TRUE}, ".dbf", TRUE)
            VAR other := Workarea{}{Alias := "OTHER"}
            VAR cargo := OBJECT{}
            TRY
                Assert.True(areas:SetArea(2, staged))
                Assert.True(areas:SetArea(3, other))
                areas:CurrentWorkareaNO := IIF(selected, 2u, 3u)
                areas:SetCargo(2, cargo)

                Assert.False(RuntimeState.Workareas:MoveArea(staged, 1, "result"))
                Assert.False(areas:MoveArea(NULL, 1, "result"))
                Assert.False(areas:MoveArea(staged, 0, "result"))
                Assert.False(areas:MoveArea(staged, Workareas.MaxWorkareas + 1u, "result"))
                Assert.False(areas:MoveArea(staged, 3, "result"))
                Assert.False(areas:MoveArea(staged, 1, ""))
                Assert.False(areas:MoveArea(staged, 1, "other"))
                Assert.False(areas:MoveArea(staged, 1, "stage"))
                Assert.False(areas:MoveArea(Workarea{}{Area := 2, Alias := "STAGE"}, 1, "result"))
                staged:Alias := "OTHER"
                Assert.False(areas:MoveArea(staged, 1, "result"))
                staged:Alias := "STAGE"
                Assert.Same(staged, areas:GetRDD(2))
                Assert.Same(other, areas:GetRDD(3))
                Assert.Same(cargo, areas:GetCargo(2))
                Assert.Equal(2u, areas:FindAlias("stage"))
                Assert.Equal(2u, staged:OpenInfo:Workarea)
                Assert.Equal("STAGE", staged:OpenInfo:Alias)
                Assert.Same(IIF(selected, staged, other), areas:CurrentWorkarea)

                Assert.True(areas:MoveArea(staged, 1, "result"))
                Assert.Same(staged, areas:GetRDD(1))
                Assert.Equal(1u, areas:FindAlias("result"))
                Assert.Equal(1u, staged:Area)
                Assert.Equal("RESULT", staged:Alias)
                Assert.Equal(staged:Area, staged:OpenInfo:Workarea)
                Assert.Equal(staged:Alias, staged:OpenInfo:Alias)
                Assert.Same(IIF(selected, staged, other), areas:CurrentWorkarea)
                Assert.Same(cargo, areas:GetCargo(1))
                Assert.Null(areas:GetCargo(2))
                Assert.Null(areas:GetRDD(2))
                Assert.Equal(0u, areas:FindAlias("stage"))
                Assert.False(staged:Closed)

                VAR reused := Workarea{}{Alias := "STAGE"}
                Assert.True(areas:SetArea(2, reused))
                IF selected
                    Assert.True(areas:CloseArea(staged))
                ELSE
                    Assert.True(areas:CloseArea(1))
                ENDIF
                Assert.True(staged:Closed)
                Assert.Equal(0u, areas:FindAlias("result"))
                Assert.Same(reused, areas:GetRDD(2))
            FINALLY
                areas:CloseArea(1)
                areas:CloseArea(2)
                areas:CloseArea(3)
            END TRY
        END METHOD

        [Fact, Trait("Suite", "EmbeddedSQL")];
        PUBLIC METHOD CursorReaderRequiresAnEligibleSource() AS VOID
            VAR areas := DataSession{"cursor readers"}
            VAR previous := RuntimeState.SetDataSession(areas)
            TRY
                VAR source := Workarea{}{Alias := "SOURCE"}
                Assert.True(areas:SetArea(1, source))
                Assert.Null(source:Info(DBI_CURSORSTORAGE, NULL))
                Assert.False(CoreDb.UseCursorAgain(TRUE, NULL, "reader"))
                Assert.False(CoreDb.UseCursorAgain(TRUE, source, "reader"))
                Assert.False(CoreDb.UseCursorAgain(TRUE, Workarea{}{Area := 1, Alias := "SOURCE"}, "reader"))
                Assert.False(CoreDb.UseCursorAgain(FALSE, source, "reader"))
                Assert.False(CoreDb.UseCursorAgain(TRUE, source, "source"))
                Assert.Same(source, areas:CurrentWorkarea)
                Assert.False(source:Closed)
                Assert.Equal(1, areas:OpenAliases:Count)
            FINALLY
                DataSession.Close(areas)
                RuntimeState.SetDataSession(previous)
            END TRY
        END METHOD

        [Fact];
        [Trait("Suite", "EmbeddedSQL")];
        PUBLIC METHOD MoveWrappedArea() AS VOID
            VAR areas := DataSession{"move wrapped cursor"}
            VAR previous := RuntimeState.SetDataSession(areas)
            TRY
                VAR driver := Workarea{}
                driver:SetOpenInfo(XSharp.RDD.Support.DbOpenInfo{"stage.dbf", "STAGE", 2, FALSE, FALSE}, ".dbf", TRUE)
                Assert.True(areas:SetArea(2, driver))
                VAR wrapper := WrapperRDD{driver}
                Assert.True(areas:MoveArea(wrapper, 1, "result"))
                Assert.Same(wrapper, areas:GetRDD(1))
                Assert.Equal(1u, driver:OpenInfo:Workarea)
                Assert.Equal("RESULT", driver:OpenInfo:Alias)
                Assert.True(areas:CloseArea(wrapper))
                Assert.True(driver:Closed)
            FINALLY
                DataSession.Close(areas)
                RuntimeState.SetDataSession(previous)
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD DefaultEpoch_Is1910() AS VOID
            Assert.Equal(1910u, RuntimeState.Epoch)
        END METHOD

        [Fact];
        PUBLIC METHOD DefaultDecimalSep_IsNonZero() AS VOID
            // decimal separator must be a printable ASCII char (e.g. '.' = 46)
            Assert.NotEqual(0u, RuntimeState.DecimalSep)
        END METHOD

        [Fact];
        PUBLIC METHOD DefaultExact_IsFalse() AS VOID
            Assert.False(RuntimeState.Exact)
        END METHOD

        [Fact];
        PUBLIC METHOD DefaultBreakLevel_IsZero() AS VOID
            LOCAL oState AS RuntimeState
            oState := RuntimeState.GetInstance()
            Assert.Equal(0, oState:BreakLevel)
        END METHOD

        [Fact];
        PUBLIC METHOD DefaultDeleted_IsFalse() AS VOID
            Assert.False(RuntimeState.Deleted)
        END METHOD

        [Fact];
        PUBLIC METHOD DefaultSoftSeek_IsFalse() AS VOID
            Assert.False(RuntimeState.SoftSeek)
        END METHOD

        // ─────────────────────────────────────────────
        // Get / Set Round-Trips
        // ─────────────────────────────────────────────

        [Fact];
        PUBLIC METHOD Exact_RoundTrip_True() AS VOID
            LOCAL lOld AS LOGIC
            lOld := RuntimeState.Exact
            TRY
                RuntimeState.Exact := TRUE
                Assert.True(RuntimeState.Exact)
            FINALLY
                RuntimeState.Exact := lOld
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD Exact_RoundTrip_False() AS VOID
            LOCAL lOld AS LOGIC
            lOld := RuntimeState.Exact
            TRY
                RuntimeState.Exact := FALSE
                Assert.False(RuntimeState.Exact)
            FINALLY
                RuntimeState.Exact := lOld
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD Decimals_RoundTrip() AS VOID
            LOCAL nOld AS DWORD
            nOld := RuntimeState.Decimals
            TRY
                RuntimeState.Decimals := 4
                Assert.Equal(4u, RuntimeState.Decimals)
            FINALLY
                RuntimeState.Decimals := nOld
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD SetValue_ReturnsPreviousValue() AS VOID
            LOCAL lOld AS LOGIC
            lOld := RuntimeState.SoftSeek
            TRY
                RuntimeState.SoftSeek := FALSE
                LOCAL lPrev AS LOGIC
                lPrev := RuntimeState.SetValue<LOGIC>(XSharp.Set.Softseek, TRUE)
                Assert.False(lPrev)
                Assert.True(RuntimeState.SoftSeek)
            FINALLY
                RuntimeState.SoftSeek := lOld
            END TRY
        END METHOD

        // ─────────────────────────────────────────────
        // Thread Isolation
        // ─────────────────────────────────────────────

        [Theory, InlineData(TRUE), InlineData(FALSE), Trait("Suite", "EmbeddedSQL")];
        PUBLIC METHOD BufferingSessionSettings(fox AS LOGIC) AS VOID
            VAR dialect := RuntimeState.Dialect
            VAR first := DataSession{"first"}
            VAR second := DataSession{"second"}
            VAR previous := RuntimeState.SetDataSession(first)
            TRY
                RuntimeState.Dialect := IIF(fox, XSharpDialect.FoxPro, XSharpDialect.VO)
                FOREACH VAR setting IN <XSharp.Set>{Set.MultiLocks, Set.SqlBuffering, Set.AutoIncError}
                    VAR initial := setting == Set.AutoIncError
                    VAR saved := RuntimeState.SetValue<LOGIC>(setting, !initial)
                    TRY
                        RuntimeState.SetDataSession(second)
                        Assert.Equal(IIF(fox, initial, !initial), RuntimeState.SetValue<LOGIC>(setting, initial))
                        RuntimeState.SetDataSession(first)
                        Assert.Equal(IIF(fox, !initial, initial), RuntimeState.GetValue<LOGIC>(setting))
                    FINALLY
                        RuntimeState.SetDataSession(first)
                        RuntimeState.SetValue<LOGIC>(setting, saved)
                    END TRY
                NEXT
            FINALLY
                RuntimeState.Dialect := dialect
                RuntimeState.SetDataSession(previous)
                DataSession.Close(first)
                DataSession.Close(second)
            END TRY
        END METHOD

        [Fact, Trait("Suite", "EmbeddedSQL")];
        PUBLIC METHOD BufferingSessionTransfer() AS VOID
            VAR dialect := RuntimeState.Dialect
            VAR session := DataSession{"transferred"}
            VAR previous := RuntimeState.SetDataSession(session)
            TRY
                RuntimeState.Dialect := XSharpDialect.FoxPro
                RuntimeState.SetValue<LOGIC>(Set.SqlBuffering, TRUE)
                RuntimeState.SetDataSession(previous)
                VAR transferred := FALSE
                VAR worker := Thread{ThreadStart{ { =>
                    VAR saved := RuntimeState.SetDataSession(session)
                    TRY
                        transferred := RuntimeState.SetValue<LOGIC>(Set.SqlBuffering, FALSE)
                    FINALLY
                        RuntimeState.SetDataSession(saved)
                    END TRY
                    transferred := transferred .AND. RuntimeState.DataSession != session .AND. !RuntimeState.GetValue<LOGIC>(Set.SqlBuffering)
                }}}
                worker:Start()
                Assert.True(worker:Join(10000))
                Assert.True(transferred)
                RuntimeState.SetDataSession(session)
                Assert.False(RuntimeState.GetValue<LOGIC>(Set.SqlBuffering))
            FINALLY
                RuntimeState.SetDataSession(previous)
                DataSession.Close(session)
                RuntimeState.Dialect := dialect
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD MemoOptionsAreThreadLocalAcrossDataSessions() AS VOID
            VAR reuse := RuntimeState.MemoReuse
            VAR readLock := RuntimeState.MemoReadLock
            VAR session := DataSession{"Memo options"}
            VAR defaults := FALSE
            TRY
                RuntimeState.MemoReuse := FALSE
                RuntimeState.MemoReadLock := TRUE
                VAR worker := Thread{ThreadStart{ { =>
                    defaults := RuntimeState.MemoReuse .AND. !RuntimeState.MemoReadLock
                }}}
                worker:Start()
                Assert.True(worker:Join(10000))
                Assert.True(defaults)
                VAR previous := RuntimeState.SetDataSession(session)
                TRY
                    Assert.False(RuntimeState.MemoReuse)
                    Assert.True(RuntimeState.MemoReadLock)
                    RuntimeState.MemoReuse := TRUE
                FINALLY
                    RuntimeState.SetDataSession(previous)
                END TRY
                Assert.True(RuntimeState.MemoReuse)
                Assert.True(RuntimeState.MemoReadLock)
            FINALLY
                RuntimeState.MemoReuse := reuse
                RuntimeState.MemoReadLock := readLock
                DataSession.Close(session)
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD SqlOptimizeExpressionIndexes_IsThreadLocal() AS VOID
            VAR original := RuntimeState.SqlOptimizeExpressionIndexes
            VAR trust := RuntimeState.SqlTrustExpressionIndexes
            VAR temporary := RuntimeState.SqlOptimizeTemporaryIndexes
            VAR implicitFields := RuntimeState.XBaseOptimizeImplicitFields
            VAR session := RuntimeState.DataSession
            VAR defaults := FALSE
            VAR afterSwitch := FALSE
            TRY
                RuntimeState.SqlOptimizeExpressionIndexes := FALSE
                RuntimeState.SqlTrustExpressionIndexes := TRUE
                RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                RuntimeState.XBaseOptimizeImplicitFields := TRUE
                VAR worker := Thread{ThreadStart{ { =>
                    defaults := !RuntimeState.SqlTrustExpressionIndexes .AND. RuntimeState.SqlOptimizeExpressionIndexes .AND. ;
                        RuntimeState.SqlOptimizeTemporaryIndexes .AND. !RuntimeState.XBaseOptimizeImplicitFields
                    RuntimeState.XBaseOptimizeImplicitFields := TRUE
                    RuntimeState.SqlOptimizeTemporaryIndexes := FALSE
                    RuntimeState.SqlOptimizeExpressionIndexes := FALSE
                    RuntimeState.SqlTrustExpressionIndexes := TRUE
                    VAR previous := RuntimeState.SetDataSession(session)
                    TRY
                        afterSwitch := RuntimeState.SqlTrustExpressionIndexes .AND. !RuntimeState.SqlOptimizeExpressionIndexes .AND. ;
                            !RuntimeState.SqlOptimizeTemporaryIndexes .AND. RuntimeState.XBaseOptimizeImplicitFields
                        RuntimeState.XBaseOptimizeImplicitFields := FALSE
                        RuntimeState.SqlOptimizeTemporaryIndexes := TRUE
                        RuntimeState.SqlOptimizeExpressionIndexes := TRUE
                        RuntimeState.SqlTrustExpressionIndexes := FALSE
                    FINALLY
                        RuntimeState.SetDataSession(previous)
                    END TRY
                }}}
                worker:Start()
                Assert.True(worker:Join(10000))
                Assert.True(defaults)
                Assert.True(afterSwitch)
                Assert.False(RuntimeState.SqlOptimizeExpressionIndexes)
                Assert.True(RuntimeState.SqlTrustExpressionIndexes)
                Assert.True(RuntimeState.XBaseOptimizeImplicitFields)
                Assert.False(RuntimeState.SqlOptimizeTemporaryIndexes)
            FINALLY
                RuntimeState.SqlOptimizeExpressionIndexes := original
                RuntimeState.SqlTrustExpressionIndexes := trust
                RuntimeState.SqlOptimizeTemporaryIndexes := temporary
                RuntimeState.XBaseOptimizeImplicitFields := implicitFields
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD TemporaryDiskIndexes_AreThreadLocal() AS VOID
            VAR disk := RuntimeState.SqlOptimizeTemporaryDiskIndexes
            VAR memoryLimit := RuntimeState.SqlTemporaryIndexMemoryLimit
            VAR diskLimit := RuntimeState.SqlTemporaryIndexDiskLimit
            VAR defaults := FALSE
            TRY
                RuntimeState.SqlOptimizeTemporaryDiskIndexes := FALSE
                RuntimeState.SqlTemporaryIndexMemoryLimit := 0
                RuntimeState.SqlTemporaryIndexDiskLimit := (INT64)4000000 * 1024
                Assert.Throws<ArgumentOutOfRangeException>({ => RuntimeState.SqlTemporaryIndexDiskLimit := -1 })
                Assert.Throws<ArgumentOutOfRangeException>({ => RuntimeState.SqlTemporaryIndexMemoryLimit := -1 })
                VAR worker := Thread{ThreadStart{ { =>
                    defaults := RuntimeState.SqlOptimizeTemporaryDiskIndexes .AND. ;
                        RuntimeState.SqlTemporaryIndexMemoryLimit == 16 * 1024 * 1024 .AND. ;
                        RuntimeState.SqlTemporaryIndexDiskLimit == 1024 * 1024 * 1024
                    RuntimeState.SqlTemporaryIndexDiskLimit := 0
                }}}
                worker:Start()
                Assert.True(worker:Join(10000))
                Assert.True(defaults)
                Assert.False(RuntimeState.SqlOptimizeTemporaryDiskIndexes)
                Assert.True(RuntimeState.SqlTemporaryIndexMemoryLimit == 0)
                Assert.True(RuntimeState.SqlTemporaryIndexDiskLimit == (INT64)4000000 * 1024)
            FINALLY
                RuntimeState.SqlOptimizeTemporaryDiskIndexes := disk
                RuntimeState.SqlTemporaryIndexMemoryLimit := memoryLimit
                RuntimeState.SqlTemporaryIndexDiskLimit := diskLimit
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD LastRddError_IsThreadLocalAcrossDataSessions() AS VOID
            VAR original := RuntimeState.LastRddError
            VAR session := RuntimeState.DataSession
            VAR parentError := Exception{"parent"}
            VAR workerError := Exception{"worker"}
            LOCAL afterSwitch := NULL AS Exception
            LOCAL afterClear := workerError AS Exception
            TRY
                RuntimeState.LastRddError := parentError
                VAR worker := Thread{ThreadStart{ { =>
                    VAR previous := RuntimeState.SetDataSession(session)
                    TRY
                        RuntimeState.LastRddError := workerError
                    FINALLY
                        RuntimeState.SetDataSession(previous)
                    END TRY
                    afterSwitch := RuntimeState.LastRddError
                    RuntimeState.LastRddError := NULL
                    afterClear := RuntimeState.LastRddError
                }}}
                worker:Start()
                Assert.True(worker:Join(10000))
                Assert.Same(workerError, afterSwitch)
                Assert.Null(afterClear)
                Assert.Same(parentError, RuntimeState.LastRddError)
            FINALLY
                RuntimeState.LastRddError := original
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD LastRddError_UpdatesSettingWithoutRaisingStateChanged() AS VOID
            VAR original := RuntimeState.LastRddError
            VAR failure := Exception{"RDD failure"}
            VAR notified := FALSE
            VAR handler := StateChanged{ { e =>
                IF e:Setting == XSharp.Set.LastRddError
                    notified := TRUE
                ENDIF
            }}
            RuntimeState.StateChanged += handler
            TRY
                RuntimeState.LastRddError := failure
                Assert.Same(failure, RuntimeState.GetValue<Exception>(XSharp.Set.LastRddError))
                Assert.Same(failure, RuntimeState.SetValue<Exception>(XSharp.Set.LastRddError, NULL))
                Assert.Null(RuntimeState.LastRddError)
                Assert.False(notified)
            FINALLY
                RuntimeState.StateChanged -= handler
                RuntimeState.LastRddError := original
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD RuntimeState_IsThreadLocal() AS VOID
            LOCAL nOrig AS DWORD
            nOrig := RuntimeState.Decimals
            TRY
                RuntimeState.Decimals := 2
                LOCAL nThreadSaw AS DWORD
                nThreadSaw := 99

                LOCAL oThread AS Thread
                oThread := Thread{ ThreadStart { { => ;
                    // New thread gets a clone: should also see 2
                    nThreadSaw := RuntimeState.Decimals
                    // Change inside thread must not bleed back
                    RuntimeState.Decimals := 6
                }}}
                oThread:Start()
                oThread:Join()

                // Main thread is unaffected
                Assert.Equal(2u, RuntimeState.Decimals)
                // Thread saw the cloned value
                Assert.Equal(2u, nThreadSaw)
            FINALLY
                RuntimeState.Decimals := nOrig
            END TRY
        END METHOD

        // ─────────────────────────────────────────────
        // StateChanged Event
        // ─────────────────────────────────────────────

        [Fact];
        PUBLIC METHOD StateChangedEvent_IsFiredOnSetValue() AS VOID
            LOCAL oCaptured AS StateChangedEventArgs
            oCaptured := NULL
            LOCAL oHandler AS XSharp.StateChanged
            oHandler := StateChanged{ { e =>
                IF e:Setting == XSharp.Set.Deleted
                    oCaptured := e
                ENDIF
            }}
            RuntimeState.StateChanged += oHandler
            LOCAL lOld AS LOGIC
            lOld := RuntimeState.Deleted
            TRY
                RuntimeState.Deleted := TRUE
                Assert.NotNull(oCaptured)
                Assert.Equal(XSharp.Set.Deleted, oCaptured:Setting)
            FINALLY
                RuntimeState.StateChanged -= oHandler
                RuntimeState.Deleted := lOld
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD StateChangedEvent_OldAndNewValues_AreCorrect() AS VOID
            LOCAL oCaptured AS StateChangedEventArgs
            oCaptured := NULL
            LOCAL oHandler AS XSharp.StateChanged
            oHandler := StateChanged{ { e =>
                IF e:Setting == XSharp.Set.Exact
                    oCaptured := e
                ENDIF
            }}
            LOCAL lOld AS LOGIC
            lOld := RuntimeState.Exact
            RuntimeState.Exact := FALSE
            RuntimeState.StateChanged += oHandler
            TRY
                RuntimeState.Exact := TRUE
                Assert.NotNull(oCaptured)
                Assert.Equal((OBJECT)FALSE, oCaptured:OldValue)
                Assert.Equal((OBJECT)TRUE,  oCaptured:NewValue)
            FINALLY
                RuntimeState.StateChanged -= oHandler
                RuntimeState.Exact := lOld
            END TRY
        END METHOD

        // ─────────────────────────────────────────────
        // DialectChanged Event
        // ─────────────────────────────────────────────

        [Fact];
        PUBLIC METHOD DialectChangedEvent_IsFired_WhenDialectChanges() AS VOID
            LOCAL oOldDialect AS XSharpDialect
            oOldDialect := RuntimeState.Dialect
            VAR target := IIF(oOldDialect == XSharpDialect.FoxPro, XSharpDialect.Core, XSharpDialect.FoxPro)
            LOCAL capturedOld AS XSharpDialect
            LOCAL capturedNew AS XSharpDialect
            LOCAL bFired AS LOGIC
            bFired := FALSE

            LOCAL oHandler AS XSharp.DialectChanged
            oHandler := DialectChanged{ { o, n =>
                capturedOld := o
                capturedNew := n
                bFired := TRUE
            }}
            RuntimeState.DialectChanged += oHandler
            TRY
                RuntimeState.Dialect := target
                Assert.True(bFired)
                Assert.Equal(oOldDialect,         capturedOld)
                Assert.Equal(target, capturedNew)
            FINALLY
                RuntimeState.DialectChanged -= oHandler
                RuntimeState.Dialect := oOldDialect
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD DialectChangedEvent_NotFired_WhenSameDialect() AS VOID
            VAR oldDialect := RuntimeState.Dialect
            RuntimeState.Dialect := XSharpDialect.Core
            LOCAL bFired AS LOGIC
            bFired := FALSE
            LOCAL oHandler AS XSharp.DialectChanged
            oHandler := DialectChanged{ { o, n => bFired := TRUE } }
            RuntimeState.DialectChanged += oHandler
            TRY
                RuntimeState.Dialect := XSharpDialect.Core   // same value
                Assert.False(bFired)
            FINALLY
                RuntimeState.DialectChanged -= oHandler
                RuntimeState.Dialect := oldDialect
            END TRY
        END METHOD

        // ─────────────────────────────────────────────
        // StringCompare
        // ─────────────────────────────────────────────

        [Fact];
        PUBLIC METHOD StringCompare_ExactFalse_ShortRHSMatches() AS VOID
            LOCAL lOld AS LOGIC
            lOld := RuntimeState.Exact
            TRY
                RuntimeState.Exact := FALSE
                // "Hello World" starts with "Hello" => equal in non-exact mode
                Assert.Equal(0, RuntimeState.StringCompare("Hello World", "Hello"))
            FINALLY
                RuntimeState.Exact := lOld
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD StringCompare_ExactTrue_DifferentLengthNotEqual() AS VOID
            LOCAL lOld AS LOGIC
            lOld := RuntimeState.Exact
            TRY
                RuntimeState.Exact := TRUE
                Assert.NotEqual(0, RuntimeState.StringCompare("Hello World", "Hello"))
            FINALLY
                RuntimeState.Exact := lOld
            END TRY
        END METHOD

        [Fact];
        PUBLIC METHOD StringCompare_NullLHS_IsLessThanString() AS VOID
            Assert.Equal(-1, RuntimeState.StringCompare(NULL, "abc"))
        END METHOD

        [Fact];
        PUBLIC METHOD StringCompare_BothNull_IsZero() AS VOID
            Assert.Equal(0, RuntimeState.StringCompare(NULL, NULL))
        END METHOD

        [Fact];
        PUBLIC METHOD StringCompare_SameReference_IsZero() AS VOID
            LOCAL s AS STRING
            s := "hello"
            Assert.Equal(0, RuntimeState.StringCompare(s, s))
        END METHOD

        [Fact];
        PUBLIC METHOD StringCompare_EmptyRHS_IsZeroInNonExactMode() AS VOID
            LOCAL lOld AS LOGIC
            lOld := RuntimeState.Exact
            TRY
                RuntimeState.Exact := FALSE
                // Any LHS starts with "" in non-exact mode
                Assert.Equal(0, RuntimeState.StringCompare("anything", ""))
            FINALLY
                RuntimeState.Exact := lOld
            END TRY
        END METHOD

    END CLASS

END NAMESPACE

