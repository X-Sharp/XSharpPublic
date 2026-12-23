USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD
USING XSharp.RDD.Enums
USING Xunit
USING XunitAssert := Xunit.Assert



BEGIN NAMESPACE XSharp.Core.Tests


    // Deterministic phase failures, independent of file sharing and OS timing.
    INTERNAL SEALED CLASS TestParticipant IMPLEMENTS IDbTransactionParticipant
        PRIVATE INITONLY _name AS STRING
        PRIVATE INITONLY _log AS List<STRING>
        INTERNAL PROPERTY FailAt AS STRING AUTO
        INTERNAL PROPERTY RecoveryFailures AS INT AUTO
        INTERNAL PROPERTY Callback AS Action AUTO

        INTERNAL CONSTRUCTOR(name AS STRING, log AS List<STRING>)
            SELF:_name := name
            SELF:_log := log

        PUBLIC PROPERTY CanonicalPath AS STRING GET Path.Combine(Environment.CurrentDirectory, SELF:_name)
        PUBLIC PROPERTY IsTemporary AS LOGIC GET FALSE

        PRIVATE METHOD Record(phase AS STRING) AS VOID
            SELF:_log:Add(phase + SELF:_name)
            IF SELF:FailAt == phase
                THROW InvalidOperationException{phase}
            ENDIF
            RETURN

        PUBLIC METHOD OnBeginLevel(level AS INT) AS VOID
            SELF:Record("begin")
            RETURN

        PUBLIC METHOD OnCommitNestedLevel(level AS INT) AS VOID
            SELF:Record("merge")
            RETURN

        PUBLIC METHOD PrepareCommit(context AS DbCommitContext) AS VOID
            SELF:Record("prepare")
            context:RegisterLock(SELF:CanonicalPath, { => SELF:Acquire(context) })
            RETURN

        PRIVATE METHOD Acquire(context AS DbCommitContext) AS VOID
            SELF:Record("lock")
            context:OnRelease({ => SELF:Record("release") })
            RETURN

        PUBLIC METHOD RegisterDependencies(context AS DbCommitContext) AS VOID
            SELF:Record("dependencies")
            context:Reserve(SELF:CanonicalPath, { => SELF:Record("gate") })
            context:RegisterLock(SELF:CanonicalPath, { => SELF:Record("duplicate") }, TRUE)
            RETURN

        PUBLIC METHOD ValidateCommit() AS VOID
            SELF:Record("validate")
            SELF:Callback?:Invoke()
            RETURN

        PUBLIC METHOD AbortPrepare() AS VOID
            SELF:Record("abort")
            RETURN

        PUBLIC METHOD Commit() AS VOID
            SELF:Record("write")
            RETURN

        PUBLIC METHOD RestoreCommit() AS VOID
            SELF:Record("restore")
            IF SELF:RecoveryFailures > 0
                SELF:RecoveryFailures -= 1
                THROW IOException{"restore"}
            ENDIF
            RETURN

        PUBLIC METHOD CompleteCommit() AS VOID
            SELF:Record("finish")
            RETURN

        PUBLIC METHOD OnRollbackLevel(level AS INT) AS VOID
            SELF:Record("undo")
            RETURN

        PUBLIC METHOD CompleteRollback(level AS INT) AS VOID
            RETURN

        PUBLIC METHOD DiscardOnClose() AS VOID
            SELF:Record("discard")
            RETURN
    END CLASS

    INTERNAL SEALED CLASS TestTransactionArea INHERIT Workarea IMPLEMENTS IDbTransactableRdd
        INTERNAL PROPERTY RejectFlush AS LOGIC AUTO
        INTERNAL PROPERTY RejectRefresh AS LOGIC AUTO
        INTERNAL PROPERTY RefreshCount AS INT AUTO
        PUBLIC PROPERTY AutoEnlist AS LOGIC GET TRUE
        INTERNAL PROPERTY TemporaryPath AS STRING AUTO
        PUBLIC PROPERTY IsTemporaryCursor AS LOGIC GET SELF:TemporaryPath != NULL
        PUBLIC PROPERTY FullPath AS STRING GET SELF:TemporaryPath ?? Path.Combine(Environment.CurrentDirectory, SELF:Alias)

        PUBLIC METHOD FlushPendingTransactionRecord() AS LOGIC
            RETURN !SELF:RejectFlush

        PUBLIC METHOD DiscardPendingTransactionRecord() AS VOID
            SELF:RejectFlush := FALSE
            RETURN

        PUBLIC METHOD RefreshAfterTransactionChange() AS VOID
            SELF:RefreshCount += 1
            IF SELF:RejectRefresh
                THROW InvalidOperationException{"refresh"}
            ENDIF
            RETURN

        PUBLIC OVERRIDE METHOD Close() AS LOGIC
            RETURN TRUE
    END CLASS

    [Xunit.Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS TransactionInfrastructureTests

        [Fact];
        PUBLIC METHOD CheckedReadsDoNotRetainSelectLeases() AS VOID
            VAR session := RuntimeState.DataSession
            VAR other := DataSession{"other reader"}
            BEGIN USING VAR guard := DbStatementReads.BeginCheckedReads()
                XunitAssert.True(DbStatementReads.RequiresReadErrors(session))
                XunitAssert.False(DbStatementReads.RequiresReadErrors(other))
                XunitAssert.Null(DbStatementReads.Current(session))
                XunitAssert.Null(DbStatementReads.BeginCheckedReads())
                VAR otherThread := System.Threading.Tasks.Task.Run({ => DbStatementReads.RequiresReadErrors(session) })
                XunitAssert.False(otherThread:Result)
                BEGIN USING VAR nested := DbStatementReads.BeginSelect()
                    XunitAssert.Same(nested, DbStatementReads.Current(session))
                    XunitAssert.Null(DbStatementReads.BeginSelect())
                END USING
                XunitAssert.Null(DbStatementReads.Current(session))
                XunitAssert.True(DbStatementReads.RequiresReadErrors(session))
            END USING
            XunitAssert.False(DbStatementReads.RequiresReadErrors(session))
            RETURN

        [Theory, InlineData(FALSE), InlineData(TRUE)];
        PUBLIC METHOD RejectedClosePreservesAliasesAndSelection(temporary AS LOGIC) AS VOID
            VAR owner := DataSession{"close rejection"}
            VAR previous := RuntimeState.SetDataSession(owner)
            TRY
                VAR tablePath := IIF(temporary, Path.Combine(Environment.CurrentDirectory, "temporary.dbf"), NULL)
                VAR first := TestTransactionArea{} {Alias := "FIRST", TemporaryPath := tablePath}
                VAR second := TestTransactionArea{} {Alias := "SECOND", TemporaryPath := tablePath}
                XunitAssert.True(owner:SetArea(1, first))
                XunitAssert.True(owner:SetArea(2, second))
                owner:CurrentWorkareaNO := 2
                DbTransactionManager.BeginTransaction()
                first:RejectFlush := TRUE
                XunitAssert.False(owner:CloseArea(1))
                XunitAssert.False(owner:CloseAll())
                XunitAssert.Equal(2, owner:OpenAliases:Count)
                XunitAssert.Same(first, owner:GetRDD(1))
                XunitAssert.Same(second, owner:CurrentWorkarea)
                DbTransactionManager.Rollback()
                XunitAssert.False(first:RejectFlush)
                XunitAssert.True(owner:CloseAll())
            FINALLY
                DbTransactionManager.RollbackAll()
                owner:CloseAll()
                RuntimeState.SetDataSession(previous)
            END TRY
            RETURN

        [Fact];
        PUBLIC METHOD RefreshFailureDoesNotRepeatPublication() AS VOID
            VAR owner := DataSession{"refresh rejection"}
            VAR previous := RuntimeState.SetDataSession(owner)
            TRY
                VAR first := TestTransactionArea{} {Alias := "FIRST", RejectRefresh := TRUE}
                VAR second := TestTransactionArea{} {Alias := "SECOND"}
                XunitAssert.True(owner:SetArea(1, first))
                XunitAssert.True(owner:SetArea(2, second))
                VAR log := List<STRING>{}
                VAR session := StartPair(log, OUT VAR _)
                XunitAssert.ThrowsAny<AggregateException>({ => session:EndTransaction() })
                XunitAssert.Equal(0, session:Level)
                XunitAssert.True(log:Contains("finishB"))
                XunitAssert.False(log:Contains("undoB"))
                XunitAssert.True(session:CleanupPending)
                first:RejectRefresh := FALSE
                log:Clear()
                session:RetryCleanup()
                XunitAssert.False(session:CleanupPending)
                XunitAssert.Empty(log)
                XunitAssert.Equal(2, first:RefreshCount)
                XunitAssert.Equal(1, second:RefreshCount)
                XunitAssert.ThrowsAny<Exception>({ => session:Rollback() })
            FINALLY
                owner:CloseAll()
                RuntimeState.SetDataSession(previous)
            END TRY
            RETURN

        [Fact];
        PUBLIC METHOD SessionShutdownRollsBackNestedLevels() AS VOID
            VAR owner := DataSession{"shutdown"}
            VAR session := DbTransactionSession{owner}
            owner:TransactionSession := session
            VAR log := List<STRING>{}
            session:BeginTransaction()
            session:RegisterParticipant(TestParticipant{"A", log})
            session:BeginTransaction()
            DataSession.Close(owner)
            XunitAssert.Equal(0, session:Level)
            XunitAssert.Equal("beginA undoA undoA", String.Join(" ", log))
            RETURN

        PRIVATE STATIC METHOD StartPair(log AS List<STRING>, second OUT TestParticipant) AS DbTransactionSession
            VAR session := DbTransactionSession{RuntimeState.DataSession}
            session:BeginTransaction()
            second := TestParticipant{"B", log}
            session:RegisterParticipant(second)
            session:RegisterParticipant(TestParticipant{"A", log})
            RETURN session

        [Fact];
        PUBLIC METHOD OrderedResourcesAndReentrantCommands() AS VOID
            VAR log := List<STRING>{}
            VAR session := StartPair(log, OUT VAR second)
            XunitAssert.ThrowsAny<Exception>({ => session:RegisterParticipant(second) })
            second:Callback := { =>
                XunitAssert.ThrowsAny<Exception>({ => session:BeginTransaction() })
                XunitAssert.ThrowsAny<Exception>({ => session:EndTransaction() })
                XunitAssert.ThrowsAny<Exception>({ => session:Rollback() })
            }
            session:EndTransaction()
            XunitAssert.Equal(0, session:Level)
            XunitAssert.Equal("prepareA prepareB dependenciesA dependenciesB gateA gateB lockA lockB validateA validateB writeA writeB releaseB releaseA finishB finishA", ;
                String.Join(" ", log))
            RETURN

        [Theory, InlineData("prepare"), InlineData("dependencies"), InlineData("gate"), InlineData("lock"), ;
            InlineData("validate"), InlineData("write"), InlineData("release"), InlineData("finish")];
        PUBLIC METHOD PhaseFailuresLeaveSessionReusable(phase AS STRING) AS VOID
            VAR log := List<STRING>{}
            VAR session := StartPair(log, OUT VAR second)
            second:FailAt := phase
            XunitAssert.ThrowsAny<Exception>({ => session:EndTransaction() })
            XunitAssert.Equal(0, session:Level)
            XunitAssert.False(session:RecoveryPending)
            VAR published := phase == "finish" .OR. phase == "release"
            XunitAssert.Equal(published, log:Contains("finishA"))
            XunitAssert.Equal(!published, log:Contains("undoA"))
            XunitAssert.Equal(!published, log:Contains("undoB"))
            XunitAssert.Equal(phase == "write", log:Contains("restoreA"))
            XunitAssert.Equal(log:Contains("lockA"), log:Contains("releaseA"))
            XunitAssert.Equal(log:Contains("lockB") .AND. phase != "lock", log:Contains("releaseB"))
            XunitAssert.Equal(IIF(published, DbTransactionOutcome.Committed, DbTransactionOutcome.RolledBack), session:LastOutcome)
            XunitAssert.Equal(published, session:CleanupPending)
            second:FailAt := NULL
            log:Clear()
            session:BeginTransaction()
            XunitAssert.Equal(IIF(published, phase + "B", ""), String.Join(" ", log))
            XunitAssert.False(session:CleanupPending)
            session:EndTransaction()
            RETURN

        [Fact];
        PUBLIC METHOD RecoveryRetriesPreserveResources() AS VOID
            VAR log := List<STRING>{}
            VAR session := StartPair(log, OUT VAR second)
            second:FailAt := "write"
            second:RecoveryFailures := 2
            VAR failure := XunitAssert.ThrowsAny<AggregateException>({ => session:EndTransaction() })
            XunitAssert.Equal(2, failure:InnerExceptions:Count)
            XunitAssert.True(session:RecoveryPending)
            XunitAssert.ThrowsAny<Exception>({ => session:BeginTransaction() })
            XunitAssert.ThrowsAny<Exception>({ => session:EndTransaction() })
            XunitAssert.ThrowsAny<AggregateException>({ => session:Rollback() })
            XunitAssert.False(log:Contains("releaseA"))
            XunitAssert.False(log:Contains("undoA"))
            session:RollbackAll()
            XunitAssert.False(session:RecoveryPending)
            XunitAssert.True(log:Contains("releaseA"))
            XunitAssert.True(log:Contains("undoB"))
            XunitAssert.Equal(0, session:Level)
            RETURN

        [Fact];
        PUBLIC METHOD FailedBeginLeavesOuterLevelUsable() AS VOID
            VAR log := List<STRING>{}
            VAR session := StartPair(log, OUT VAR second)
            second:FailAt := "begin"
            XunitAssert.ThrowsAny<Exception>({ => session:BeginTransaction() })
            XunitAssert.Equal(1, session:Level)
            XunitAssert.True(log:Contains("undoB"))
            second:FailAt := NULL
            session:EndTransaction()
            XunitAssert.Equal(0, session:Level)
            XunitAssert.True(log:Contains("writeA"))
            RETURN

        [Fact];
        PUBLIC METHOD FailedUndoRetainsLevelAndRetriesOnlyFailedParticipant() AS VOID
            VAR log := List<STRING>{}
            VAR session := StartPair(log, OUT VAR second)
            session:BeginTransaction()
            second:FailAt := "undo"
            XunitAssert.ThrowsAny<AggregateException>({ => session:Rollback() })
            XunitAssert.Equal(2, session:Level)
            XunitAssert.Equal(DbTransactionOutcome.RecoveryPending, session:LastOutcome)
            XunitAssert.ThrowsAny<Exception>({ => session:EndTransaction() })
            XunitAssert.ThrowsAny<Exception>({ => session:BeginTransaction() })
            log:Clear()
            second:FailAt := NULL
            session:Rollback()
            XunitAssert.Equal("undoB", String.Join(" ", log))
            XunitAssert.Equal(1, session:Level)
            XunitAssert.Equal(DbTransactionOutcome.None, session:LastOutcome)
            session:EndTransaction()
            XunitAssert.Equal(DbTransactionOutcome.Committed, session:LastOutcome)
            RETURN

        [Fact];
        PUBLIC METHOD FailedNestedMergeCancelsWholeTransaction() AS VOID
            VAR log := List<STRING>{}
            VAR session := StartPair(log, OUT VAR second)
            session:BeginTransaction()
            second:FailAt := "merge"
            XunitAssert.ThrowsAny<Exception>({ => session:EndTransaction() })
            XunitAssert.Equal(0, session:Level)
            XunitAssert.False(log:Contains("writeA"))
            XunitAssert.True(log:Contains("undoA"))
            RETURN
    END CLASS

END NAMESPACE
