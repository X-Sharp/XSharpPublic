//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Threading
USING System.Transactions
USING XSharp.RDD
USING Xunit
USING XunitAssert := Xunit.Assert

BEGIN NAMESPACE XSharp.Core.Tests

    [Xunit.Trait("Suite", "EmbeddedSQL")];
    PUBLIC CLASS TransactionScopeTests IMPLEMENTS IDisposable
        PRIVATE INITONLY _owner := DataSession{"transaction scope"} AS DataSession
        PRIVATE INITONLY _previous AS DataSession
        PRIVATE INITONLY _session AS DbTransactionSession
        PRIVATE INITONLY _log := List<STRING>{} AS List<STRING>

        PUBLIC CONSTRUCTOR()
            SELF:_previous := RuntimeState.SetDataSession(SELF:_owner)
            SELF:_session := DbTransactionManager.GetOrCreateSession()

        PUBLIC METHOD Dispose() AS VOID
            DataSession.Close(SELF:_owner)
            RuntimeState.SetDataSession(SELF:_previous)
            RETURN

        PRIVATE METHOD AddParticipant() AS TestParticipant
            VAR participant := TestParticipant{"A", SELF:_log}
            SELF:_session:RegisterParticipant(participant)
            RETURN participant

        [Fact];
        PUBLIC METHOD LocalScopeOwnsOnlyItsOriginalLevel() AS VOID
            VAR outer := DbTransactionManager.BeginScope()
            SELF:AddParticipant()
            VAR inner := DbTransactionManager.BeginScope()
            XunitAssert.Equal(2, inner:Level)
            XunitAssert.Throws<InvalidOperationException>({ => outer:Commit() })
            XunitAssert.Throws<InvalidOperationException>({ => outer:Dispose() })
            XunitAssert.Throws<Error>({ => SELF:_session:RollbackAll() })
            XunitAssert.Throws<Error>({ => SELF:_session:EndTransaction() })
            XunitAssert.Throws<Error>({ => SELF:_session:BeginTransaction() })
            XunitAssert.Throws<Error>({ => SELF:_session:Rollback() })
            inner:Commit()
            XunitAssert.False(inner:IsActive)
            XunitAssert.True(outer:IsActive)
            XunitAssert.Equal(DbTransactionOutcome.None, SELF:_session:LastOutcome)
            BEGIN USING VAR replacement := DbTransactionManager.BeginScope()
                inner:Dispose()
                XunitAssert.Throws<InvalidOperationException>({ => inner:Commit() })
                XunitAssert.Throws<InvalidOperationException>({ => inner:Rollback() })
                XunitAssert.True(replacement:IsActive)
            END USING
            outer:Rollback()
            outer:Dispose()
            outer:Dispose()
            XunitAssert.Equal("beginA mergeA beginA undoA undoA", String.Join(" ", SELF:_log))
            XunitAssert.Equal(DbTransactionOutcome.RolledBack, SELF:_session:LastOutcome)
            RETURN

        [Fact];
        PUBLIC METHOD ExceptionUnwindsAllFiveLevels() AS VOID
            VAR scopes := Stack<DbTransactionScope>{}
            TRY
                FOR VAR level := 1 TO DbTransactionSession.MaxNestingLevel
                    VAR scope := DbTransactionManager.BeginScope()
                    scopes:Push(scope)
                    XunitAssert.Equal(level, scope:Level)
                NEXT
                DbTransactionManager.BeginScope()
                THROW Exception{"Expected transaction nesting limit"}
            CATCH failure AS Error
                XunitAssert.Equal(1590u, failure:SubCode)
            FINALLY
                DO WHILE scopes:Count > 0
                    scopes:Pop():Dispose()
                ENDDO
            END TRY
            XunitAssert.Equal(0, DbTransactionManager.CurrentLevel)
            XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
            RETURN

        [Fact];
        PUBLIC METHOD OwnershipIncludesSessionAndThread() AS VOID
            VAR scope := DbTransactionManager.BeginScope()
            RuntimeState.SetDataSession(SELF:_previous)
            TRY
                XunitAssert.Throws<InvalidOperationException>({ => scope:Commit() })
            FINALLY
                RuntimeState.SetDataSession(SELF:_owner)
            END TRY
            LOCAL failure := NULL AS Exception
            VAR worker := Thread{{ =>
                VAR saved := RuntimeState.SetDataSession(SELF:_owner)
                TRY
                    scope:Rollback()
                CATCH ex AS Exception
                    failure := ex
                FINALLY
                    RuntimeState.SetDataSession(saved)
                END TRY
            }}
            worker:Start()
            XunitAssert.True(worker:Join(5000))
            XunitAssert.IsType<InvalidOperationException>(failure)
            XunitAssert.True(scope:IsActive)
            DataSession.Close(SELF:_owner)
            XunitAssert.False(scope:IsActive)
            BEGIN USING VAR later := DbTransactionManager.BeginScope()
                scope:Dispose()
                XunitAssert.True(later:IsActive)
                later:Commit()
            END USING
            RETURN

        [Fact];
        PUBLIC METHOD FailedNestedBeginAndMergeRespectRemainingOwners() AS VOID
            VAR outer := DbTransactionManager.BeginScope()
            VAR participant := SELF:AddParticipant()
            participant:FailAt := "begin"
            XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.BeginScope() })
            XunitAssert.True(outer:IsActive)
            participant:FailAt := "merge"
            VAR inner := DbTransactionManager.BeginScope()
            XunitAssert.ThrowsAny<Exception>({ => inner:Commit() })
            XunitAssert.False(inner:IsActive)
            XunitAssert.False(outer:IsActive)
            XunitAssert.Equal(0, SELF:_session:Level)
            inner:Dispose()
            outer:Dispose()
            RETURN

        [Theory, InlineData("write"), InlineData("undo"), InlineData("finish")];
        PUBLIC METHOD RecoveryAndCleanupAreNeverRetriedByDispose(phase AS STRING) AS VOID
            VAR scope := DbTransactionManager.BeginScope()
            VAR participant := SELF:AddParticipant()
            participant:FailAt := phase
            IF phase == "undo"
                XunitAssert.ThrowsAny<Exception>({ => scope:Rollback() })
            ELSE
                participant:RecoveryFailures := 1
                XunitAssert.ThrowsAny<Exception>({ => scope:Commit() })
            ENDIF
            XunitAssert.False(scope:IsActive)
            SELF:_log:Clear()
            scope:Dispose()
            XunitAssert.Empty(SELF:_log)
            participant:FailAt := NULL
            IF phase == "finish"
                XunitAssert.True(DbTransactionManager.CleanupPending)
                XunitAssert.Equal(DbTransactionOutcome.Committed, DbTransactionManager.LastOutcome)
                DbTransactionManager.RetryCleanup()
            ELSE
                XunitAssert.True(DbTransactionManager.RecoveryPending)
                DbTransactionManager.Rollback()
                XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
            ENDIF
            XunitAssert.Equal(0, SELF:_session:Level)
            XunitAssert.False(DbTransactionManager.RecoveryPending)
            XunitAssert.False(SELF:_log:Contains("writeA"))
            RETURN

        PRIVATE STATIC METHOD Ambient(option := TransactionScopeOption.Required AS TransactionScopeOption) AS TransactionScope
            VAR options := TransactionOptions{} { IsolationLevel := IsolationLevel.ReadCommitted }
            RETURN TransactionScope{option, options}

        [Fact];
        PUBLIC METHOD EnlistOnlyOnceAcrossRequiredScopesAndClones() AS VOID
            BEGIN USING VAR root := Ambient()
                XunitAssert.False(DbTransactionManager.IsEnlisted)
                XunitAssert.Equal(0, DbTransactionManager.CurrentLevel)
                DbTransactionManager.EnlistTransaction(Transaction.Current)
                SELF:AddParticipant()
                BEGIN USING VAR clone := Transaction.Current:Clone()
                    DbTransactionManager.EnlistTransaction(clone)
                END USING
                BEGIN USING VAR child := Ambient()
                    DbTransactionManager.EnlistTransaction(Transaction.Current)
                    XunitAssert.Equal(1, DbTransactionManager.CurrentLevel)
                    child:Complete()
                END USING
                XunitAssert.Empty(SELF:_log)
                XunitAssert.True(DbTransactionManager.IsEnlisted)
                root:Complete()
                XunitAssert.Equal(1, DbTransactionManager.CurrentLevel)
            END USING
            XunitAssert.False(DbTransactionManager.IsEnlisted)
            XunitAssert.Equal(DbTransactionOutcome.Committed, DbTransactionManager.LastOutcome)
            XunitAssert.Contains("writeA", SELF:_log)
            XunitAssert.Null(DbTransactionManager.LastEnlistmentError)
            RETURN

        [Fact];
        PUBLIC METHOD UncompletedRequiredAbortsOuterScopeAndBlocksFurtherUse() AS VOID
            VAR root := Ambient()
            DbTransactionManager.EnlistTransaction(Transaction.Current)
            SELF:AddParticipant()
            BEGIN USING VAR child := Ambient()
                XunitAssert.True(DbTransactionManager.IsEnlisted)
            END USING
            XunitAssert.False(DbTransactionManager.IsEnlisted)
            XunitAssert.Throws<TransactionAbortedException>({ => SELF:_session:BeginRddOperation() })
            XunitAssert.Throws<TransactionAbortedException>({ => DbTransactionManager.BeginScope() })
            root:Complete()
            XunitAssert.Throws<TransactionAbortedException>({ => root:Dispose() })
            XunitAssert.Equal("undoA", String.Join(" ", SELF:_log))
            XunitAssert.Null(SELF:_session:BeginRddOperation())
            RETURN

        [Fact];
        PUBLIC METHOD RejectDetachedConflictingAndUnsupportedTransactions() AS VOID
            XunitAssert.Throws<ArgumentNullException>({ => DbTransactionManager.EnlistTransaction(NULL) })
            BEGIN USING VAR detached := CommittableTransaction{}
                XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.EnlistTransaction(detached) })
            END USING
            BEGIN USING VAR defaults := TransactionScope{}
                XunitAssert.Throws<NotSupportedException>({ => DbTransactionManager.EnlistTransaction(Transaction.Current) })
            END USING
            BEGIN USING VAR root := Ambient()
                VAR current := Transaction.Current
                BEGIN USING VAR localScope := DbTransactionManager.BeginScope()
                    XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.EnlistTransaction(current) })
                END USING
                SELF:_session:BeginTransaction()
                XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.EnlistTransaction(current) })
                SELF:_session:Rollback()
                DbTransactionManager.EnlistTransaction(current)
                XunitAssert.Throws<Error>({ => DbTransactionManager.BeginScope() })
                XunitAssert.Throws<Error>({ => SELF:_session:BeginTransaction() })
                XunitAssert.Throws<Error>({ => SELF:_session:EndTransaction() })
                XunitAssert.Throws<Error>({ => SELF:_session:Rollback() })
                XunitAssert.Throws<Error>({ => SELF:_session:RollbackAll() })
                BEGIN USING VAR hidden := TransactionScope{TransactionScopeOption.Suppress}
                    XunitAssert.Throws<InvalidOperationException>({ => SELF:_session:BeginRddOperation() })
                    XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.EnlistTransaction(current) })
                END USING
                BEGIN USING VAR other := Ambient(TransactionScopeOption.RequiresNew)
                    XunitAssert.Throws<InvalidOperationException>({ => SELF:_session:BeginRddOperation() })
                    XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.EnlistTransaction(Transaction.Current) })
                END USING
                VAR saved := RuntimeState.SetDataSession(DataSession{"competing session"})
                TRY
                    XunitAssert.Throws<NotSupportedException>({ => DbTransactionManager.EnlistTransaction(current) })
                    XunitAssert.False(DbTransactionManager.IsEnlisted)
                    XunitAssert.Equal(0, DbTransactionManager.CurrentLevel)
                FINALLY
                    RuntimeState.SetDataSession(saved)
                END TRY
                root:Complete()
            END USING
            XunitAssert.Equal(DbTransactionOutcome.Committed, DbTransactionManager.LastOutcome)
            RETURN

        [Fact];
        PUBLIC METHOD FailedInitializationLeavesNoTransactionOrOwner() AS VOID
            VAR area := TestTransactionArea{} {Alias := "FAIL", RejectFlush := TRUE}
            SELF:_owner:SetArea(1, area)
            BEGIN USING VAR root := Ambient()
                XunitAssert.ThrowsAny<Exception>({ => DbTransactionManager.EnlistTransaction(Transaction.Current) })
                XunitAssert.False(DbTransactionManager.IsEnlisted)
                XunitAssert.Equal(0, DbTransactionManager.CurrentLevel)
            END USING
            area:RejectFlush := FALSE
            BEGIN USING VAR nextScope := DbTransactionManager.BeginScope()
                nextScope:Commit()
            END USING
            RETURN

        [Fact];
        PUBLIC METHOD PromotionAbortsWithoutPublishing() AS VOID
            BEGIN USING VAR root := Ambient()
                DbTransactionManager.EnlistTransaction(Transaction.Current)
                SELF:AddParticipant()
                XunitAssert.ThrowsAny<TransactionException>({ => Transaction.Current:GetPromotedToken() })
            END USING
            XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
            XunitAssert.Equal("undoA", String.Join(" ", SELF:_log))
            RETURN

        [Theory, InlineData("prepare"), InlineData("write"), InlineData("release"), InlineData("finish"), InlineData("undo")];
        PUBLIC METHOD EnlistedFailureReportsPhysicalOutcome(phase AS STRING) AS VOID
            VAR root := Ambient()
            DbTransactionManager.EnlistTransaction(Transaction.Current)
            VAR participant := SELF:AddParticipant()
            participant:FailAt := phase
            VAR committed := phase == "finish" .OR. phase == "release"
            IF phase != "undo"
                root:Complete()
            ENDIF
            IF committed .OR. phase == "undo"
                root:Dispose()
            ELSE
                XunitAssert.Throws<TransactionAbortedException>({ => root:Dispose() })
            ENDIF
            XunitAssert.NotNull(DbTransactionManager.LastEnlistmentError)
            XunitAssert.False(DbTransactionManager.IsEnlisted)
            participant:FailAt := NULL
            IF phase == "undo"
                XunitAssert.True(DbTransactionManager.RecoveryPending)
                DbTransactionManager.Rollback()
            ELSEIF committed
                XunitAssert.True(DbTransactionManager.CleanupPending)
                DbTransactionManager.RetryCleanup()
            ENDIF
            XunitAssert.Equal(IIF(committed, DbTransactionOutcome.Committed, DbTransactionOutcome.RolledBack), SELF:_session:LastOutcome)
            XunitAssert.Equal(0, DbTransactionManager.CurrentLevel)
            BEGIN USING VAR later := Ambient()
                DbTransactionManager.EnlistTransaction(Transaction.Current)
                XunitAssert.Null(DbTransactionManager.LastEnlistmentError)
            END USING
            RETURN

        [Fact];
        PUBLIC METHOD AbortDuringStatementWaitsForOutermostOperation() AS VOID
            BEGIN USING VAR root := Ambient()
                DbTransactionManager.EnlistTransaction(Transaction.Current)
                SELF:AddParticipant()
                BEGIN USING VAR reads := DbStatementReads.BeginSelect()
                    BEGIN USING VAR operation := SELF:_session:BeginRddOperation()
                        Transaction.Current:Rollback()
                        XunitAssert.True(DbTransactionManager.IsEnlisted)
                    END USING
                    XunitAssert.Empty(SELF:_log)
                    XunitAssert.Throws<TransactionAbortedException>({ => SELF:_session:BeginRddOperation() })
                END USING
                XunitAssert.Equal("undoA", String.Join(" ", SELF:_log))
            END USING
            XunitAssert.False(DbTransactionManager.IsEnlisted)
            RETURN

        [Fact];
        PUBLIC METHOD CallbackRestoresWorkerSessionAndRejectsThreadTransfer() AS VOID
            BEGIN USING VAR root := Ambient()
                VAR current := Transaction.Current
                DbTransactionManager.EnlistTransaction(current)
                SELF:AddParticipant()
                LOCAL failure := NULL AS Exception
                VAR worker := Thread{{ =>
                    VAR saved := RuntimeState.DataSession
                    TRY
                        BEGIN USING VAR borrowed := TransactionScope{current}
                            RuntimeState.SetDataSession(SELF:_owner)
                            XunitAssert.Throws<InvalidOperationException>({ => SELF:_session:BeginRddOperation() })
                            XunitAssert.Throws<InvalidOperationException>({ => DbTransactionManager.EnlistTransaction(Transaction.Current) })
                            RuntimeState.SetDataSession(saved)
                            current:Rollback()
                            XunitAssert.Same(saved, RuntimeState.DataSession)
                            XunitAssert.Equal(0, DbTransactionManager.CurrentLevel)
                        END USING
                    CATCH ex AS Exception
                        failure := ex
                    FINALLY
                        RuntimeState.SetDataSession(saved)
                    END TRY
                }}
                worker:Start()
                XunitAssert.True(worker:Join(10000))
                XunitAssert.Null(failure)
                XunitAssert.Equal("undoA", String.Join(" ", SELF:_log))
                XunitAssert.False(DbTransactionManager.IsEnlisted)
                XunitAssert.Equal(DbTransactionOutcome.RolledBack, DbTransactionManager.LastOutcome)
            END USING
            RETURN

        [Fact];
        PUBLIC METHOD ReentrantCompletionAbortsWithoutPublishing() AS VOID
            VAR root := Ambient()
            DbTransactionManager.EnlistTransaction(Transaction.Current)
            SELF:AddParticipant()
            BEGIN USING VAR operation := SELF:_session:BeginRddOperation()
                root:Complete()
                XunitAssert.Throws<TransactionAbortedException>({ => root:Dispose() })
                XunitAssert.Empty(SELF:_log)
            END USING
            XunitAssert.Equal("undoA", String.Join(" ", SELF:_log))
            XunitAssert.False(DbTransactionManager.IsEnlisted)
            RETURN

        [Fact];
        PUBLIC METHOD ShutdownAbortsEnlistmentAndInvalidatesOwner() AS VOID
            BEGIN USING VAR root := Ambient()
                DbTransactionManager.EnlistTransaction(Transaction.Current)
                SELF:AddParticipant()
                DataSession.Close(SELF:_owner)
                XunitAssert.Equal(TransactionStatus.Aborted, Transaction.Current:TransactionInformation:Status)
                XunitAssert.Equal(0, DbTransactionManager.CurrentLevel)
                XunitAssert.False(DbTransactionManager.IsEnlisted)
                XunitAssert.Equal("undoA", String.Join(" ", SELF:_log))
            END USING
            RETURN
    END CLASS

END NAMESPACE
