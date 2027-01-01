//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq

BEGIN NAMESPACE XSharp.RDD

    // Nested SQL execution shares the outer statement's leases in this session.
    SEALED CLASS DbStatementReads IMPLEMENTS IDisposable
        [ThreadStatic];
        PRIVATE STATIC _current AS DbStatementReads
        PRIVATE INITONLY _errorsOnly AS LOGIC
        PRIVATE INITONLY _previous AS DbStatementReads
        PRIVATE INITONLY _session AS DataSession
        PRIVATE INITONLY _operation AS IDisposable
        PRIVATE _first AS OBJECT
        PRIVATE _firstLease AS IDisposable
        PRIVATE _last AS OBJECT
        PRIVATE _leases AS Dictionary<OBJECT, IDisposable>

        PRIVATE CONSTRUCTOR(session AS DataSession, errorsOnly := FALSE AS LOGIC)
            SELF:_session := session
            SELF:_operation := session:TransactionSession?:BeginRddOperation()
            SELF:_errorsOnly := errorsOnly
            SELF:_previous := _current
            _current := SELF

        // SQL writes need unambiguous read failures without retaining SELECT leases.
        PUBLIC STATIC METHOD BeginCheckedReads() AS IDisposable
            VAR session := RuntimeState.DataSession
            IF RequiresReadErrors(session)
                RETURN NULL
            ENDIF
            RETURN DbStatementReads{session, TRUE}

        PUBLIC STATIC METHOD RequiresReadErrors(session AS DataSession) AS LOGIC
            RETURN FindScope(session, TRUE) != NULL

        PUBLIC STATIC METHOD BeginSelect() AS DbStatementReads
            VAR session := RuntimeState.DataSession
            IF Current(session) != NULL
                RETURN NULL
            ENDIF
            RETURN DbStatementReads{session}

        PUBLIC STATIC METHOD Current(session AS DataSession) AS DbStatementReads
            RETURN FindScope(session, FALSE)

        PRIVATE STATIC METHOD FindScope(session AS DataSession, includeErrorsOnly AS LOGIC) AS DbStatementReads
            VAR scope := _current
            DO WHILE scope != NULL .AND. ((!includeErrorsOnly .AND. scope:_errorsOnly) .OR. !Object.ReferenceEquals(scope:_session, session))
                scope := scope:_previous
            ENDDO
            RETURN scope

        PUBLIC METHOD Contains(key AS OBJECT) AS LOGIC
            IF Object.ReferenceEquals(SELF:_last, key)
                RETURN TRUE
            ENDIF
            IF !Object.ReferenceEquals(SELF:_first, key) .AND. (SELF:_leases == NULL .OR. !SELF:_leases:ContainsKey(key))
                RETURN FALSE
            ENDIF
            SELF:_last := key
            RETURN TRUE

        PUBLIC METHOD Retain(key AS OBJECT, lease AS IDisposable) AS VOID
            IF SELF:_first == NULL
                SELF:_first := key
                SELF:_firstLease := lease
            ELSE
                SELF:_leases ??= Dictionary<OBJECT, IDisposable>{}
                SELF:_leases:Add(key, lease)
            ENDIF
            SELF:_last := key
            RETURN

        PUBLIC METHOD Dispose() AS VOID
            _current := SELF:_previous
            LOCAL errors := NULL AS List<Exception>
            IF SELF:_leases != NULL
                FOREACH VAR lease IN SELF:_leases:Values
                    ReleaseLease(lease, REF errors)
                NEXT
            ENDIF
            IF SELF:_firstLease != NULL
                ReleaseLease(SELF:_firstLease, REF errors)
            ENDIF
            IF SELF:_operation != NULL
                ReleaseLease(SELF:_operation, REF errors)
            ENDIF
            IF errors != NULL
                THROW AggregateException{errors}
            ENDIF
            RETURN

        PRIVATE STATIC METHOD ReleaseLease(lease AS IDisposable, errors REF List<Exception>) AS VOID
            TRY
                lease:Dispose()
            CATCH failure AS Exception
                errors ??= List<Exception>{}
                errors:Add(failure)
            END TRY
            RETURN
    END CLASS

    /// <summary>Participant in a DataSession-scoped database transaction.</summary>
    INTERFACE IDbTransactionParticipant
        PROPERTY CanonicalPath AS STRING GET
        PROPERTY IsTemporary AS LOGIC GET
        METHOD OnBeginLevel(level AS INT) AS VOID
        METHOD OnCommitNestedLevel(level AS INT) AS VOID
        METHOD PrepareCommit(context AS DbCommitContext) AS VOID
        METHOD RegisterDependencies(context AS DbCommitContext) AS VOID
        METHOD ValidateCommit() AS VOID
        METHOD AbortPrepare() AS VOID
        METHOD Commit() AS VOID
        METHOD RestoreCommit() AS VOID
        METHOD CompleteCommit() AS VOID
        // Undo is retryable. Release storage only after every participant has undone the level.
        METHOD OnRollbackLevel(level AS INT) AS VOID
        METHOD CompleteRollback(level AS INT) AS VOID
        METHOD DiscardOnClose() AS VOID
    END INTERFACE

    // Resources are registered before acquisition. Participants register their own
    // writes first, so a dependency on the same path reuses the writer's lock.
    SEALED CLASS DbCommitContext
        PRIVATE INITONLY _reservations := SortedDictionary<STRING, Action>{StringComparer.OrdinalIgnoreCase} AS SortedDictionary<STRING, Action>
        PRIVATE INITONLY _locks := SortedDictionary<STRING, Action>{StringComparer.OrdinalIgnoreCase} AS SortedDictionary<STRING, Action>
        PRIVATE INITONLY _release := Stack<Action>{} AS Stack<Action>
        PRIVATE INITONLY _targets := Dictionary<STRING, IRdd>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING, IRdd>

        INTERNAL Journal AS DurableUndo

        PRIVATE _writers AS List<STRING>
        PRIVATE _files AS Dictionary<FileStream, STRING>

        PUBLIC METHOD RegisterDurableFile(stream AS FileStream, owner := NULL AS STRING) AS VOID
            IF SELF:_files == NULL
                SELF:_files := Dictionary<FileStream, STRING>{}
                SELF:_writers := List<STRING>{}
            ENDIF
            IF owner == NULL
                SELF:_writers:Add(stream:Name)
            ENDIF
            SELF:_files:Add(stream, owner)
            RETURN

        PUBLIC METHOD SealDurable() AS VOID
            SELF:Journal?:Seal()
            RETURN

        PUBLIC METHOD CaptureDurable(stream AS FileStream, offset AS INT64, bytes AS BYTE[], batch AS LOGIC) AS VOID
            IF SELF:Journal != NULL
                SELF:Journal:Capture(stream, offset, bytes)
                IF !batch
                    SELF:Journal:Seal()
                ENDIF
            ENDIF
            RETURN

        INTERNAL METHOD PrepareJournal(enabled AS LOGIC) AS VOID
            IF enabled .AND. SELF:_writers != NULL .AND. SELF:_writers:Count > 0
                SELF:_writers:Sort(StringComparer.OrdinalIgnoreCase)
                VAR journal := DurableUndo{SELF:_writers:First(), TRUE}
                SELF:OnRelease({ => journal:Dispose() })
                TRY
                    journal:Begin(SELF:_writers, SELF:_files)
                    SELF:Journal := journal
                CATCH
                    IF journal:Initializing
                        SELF:Journal := journal
                    ENDIF
                    THROW
                END TRY
            ENDIF
            RETURN

        PUBLIC METHOD RegisterTarget(path AS STRING, rdd AS IRdd) AS VOID
            SELF:_targets:Add(path, rdd)
            RETURN

        PUBLIC METHOD TryGetTarget(path AS STRING, target OUT IRdd) AS LOGIC
            RETURN SELF:_targets:TryGetValue(path, OUT target)

        PUBLIC METHOD Reserve(path AS STRING, acquire AS Action) AS VOID
            IF !SELF:_reservations:ContainsKey(path)
                SELF:_reservations:Add(path, acquire)
            ENDIF
            RETURN

        PUBLIC METHOD RegisterLock(path AS STRING, acquire AS Action, dependency := FALSE AS LOGIC) AS VOID
            IF dependency .AND. SELF:_locks:ContainsKey(path)
                RETURN
            ENDIF
            SELF:_locks:Add(path, acquire)
            RETURN

        // Register immediately after acquiring a resource, before any fallible I/O.
        PUBLIC METHOD OnRelease(releaseResource AS Action) AS VOID
            SELF:_release:Push(releaseResource)
            RETURN

        INTERNAL METHOD Acquire() AS VOID
            FOREACH VAR reserveTable IN SELF:_reservations:Values
                reserveTable()
            NEXT
            FOREACH VAR acquireLock IN SELF:_locks:Values
                acquireLock()
            NEXT
            RETURN

        INTERNAL METHOD ReleaseAll(session AS DbTransactionSession, errors AS List<Exception>) AS VOID
            DO WHILE SELF:_release:Count > 0
                session:RunCleanup(SELF:_release:Pop(), errors)
            ENDDO
            RETURN
    END CLASS

    /// <summary>Result of the outer transaction, independent of cleanup failures.</summary>
    ENUM DbTransactionOutcome
        MEMBER None
        MEMBER Committed
        MEMBER RolledBack
        MEMBER RecoveryPending
    END ENUM

    INTERNAL ENUM DbTransactionPhase
        MEMBER Idle
        MEMBER Active
        MEMBER Preparing
        MEMBER Publishing
        MEMBER Recovering
        MEMBER RecoveryPending
        MEMBER Finalizing
    END ENUM

    /// <summary>RDD capability interface for database transaction coordination.</summary>
    INTERFACE IDbTransactableRdd
        PROPERTY AutoEnlist AS LOGIC GET
        PROPERTY FullPath AS STRING GET
        PROPERTY IsTemporaryCursor AS LOGIC GET
        METHOD FlushPendingTransactionRecord() AS LOGIC
        METHOD DiscardPendingTransactionRecord() AS VOID
        METHOD RefreshAfterTransactionChange() AS VOID
    END INTERFACE

    /// <summary>Coordinates VFP-compatible transaction nesting and participants for a DataSession.</summary>
    PARTIAL CLASS DbTransactionSession
        INTERNAL PendingSchema AS DbSchemaChange
        INTERNAL METHOD SchemaOutcome(value AS DbTransactionOutcome) AS VOID
            SELF:_outcome := value
            RETURN
        PUBLIC CONST MaxNestingLevel := 5 AS INT

        INTERNAL TransactionDurability AS LOGIC
        PRIVATE _level := 0 AS INT
        PRIVATE _pendingRecovery AS IDbTransactionParticipant[]
        PRIVATE INITONLY _transactablePaths AS HashSet<STRING>
        PRIVATE INITONLY _participants AS Dictionary<STRING, IDbTransactionParticipant>

        PRIVATE INITONLY _owner AS DataSession
        PRIVATE _phase AS DbTransactionPhase
        PRIVATE _context AS DbCommitContext
        PRIVATE _pendingUndo AS List<IDbTransactionParticipant>
        PRIVATE _undoTargets AS IDbTransactionParticipant[]
        PRIVATE _cancelAll AS LOGIC
        PRIVATE _retry AS List<Action>
        PRIVATE _outcome AS DbTransactionOutcome

        PUBLIC CONSTRUCTOR(owner AS DataSession)
            SELF:_owner := owner
            SELF:_transactablePaths := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
            SELF:_participants := Dictionary<STRING, IDbTransactionParticipant>{StringComparer.OrdinalIgnoreCase}
            RETURN

        PUBLIC PROPERTY Level AS INT GET SELF:_level
        INTERNAL PROPERTY DecisionPending AS LOGIC GET SELF:PendingSchema != NULL .OR. (SELF:_context != NULL .AND. SELF:_context:Journal != NULL .AND. SELF:_context:Journal:DecisionPending)
        INTERNAL PROPERTY RecoveryMessage AS STRING GET IIF(SELF:DecisionPending, "Call DbTransactionManager.ResolvePendingCommit() before continuing.", "Transaction recovery requires ROLLBACK.")
        PUBLIC PROPERTY RecoveryPending AS LOGIC GET SELF:PendingSchema != NULL .OR. SELF:_pendingRecovery != NULL .OR. SELF:_pendingUndo != NULL
        PUBLIC PROPERTY LastOutcome AS DbTransactionOutcome GET IIF(SELF:RecoveryPending, DbTransactionOutcome.RecoveryPending, SELF:_outcome)
        PUBLIC PROPERTY CleanupPending AS LOGIC GET SELF:_retry != NULL
        INTERNAL PROPERTY NeedsShutdown AS LOGIC GET SELF:PendingSchema != NULL .OR. SELF:_level > 0 .OR. SELF:CleanupPending .OR. SELF:IsEnlisted

        INTERNAL METHOD RunCleanup(operation AS Action, errors AS List<Exception>) AS VOID
            TRY
                operation()
            CATCH ex AS Exception
                SELF:_retry ??= List<Action>{}
                SELF:_retry:Add(operation)
                errors:Add(ex)
            END TRY
            RETURN

        PUBLIC METHOD RetryCleanup() AS VOID
            SELF:CheckActive()
            IF SELF:_retry == NULL
                RETURN
            ENDIF
            SELF:_phase := DbTransactionPhase.Finalizing
            VAR pending := SELF:_retry
            SELF:_retry := NULL
            VAR errors := List<Exception>{}
            TRY
                FOREACH VAR operation IN pending
                    SELF:RunCleanup(operation, errors)
                NEXT
            FINALLY
                SELF:FinishTransition()
            END TRY
            ReportErrors(errors, NULL)
            RETURN

        PUBLIC STATIC METHOD NormalizePath(path AS STRING) AS STRING
            IF String.IsNullOrWhiteSpace(path)
                RETURN ""
            ENDIF
            RETURN System.IO.Path.GetFullPath(path)

        PUBLIC METHOD IsPathTransactable(path AS STRING) AS LOGIC
            IF SELF:_transactablePaths:Count == 0
                RETURN FALSE
            ENDIF
            IF SELF:_transactablePaths:Contains(path)
                RETURN TRUE
            ENDIF
            VAR normalized := NormalizePath(path)
            IF normalized:Length == 0
                RETURN FALSE
            ENDIF
            RETURN SELF:_transactablePaths:Contains(normalized)

        PUBLIC METHOD MarkPathTransactable(path AS STRING) AS VOID
            VAR normalized := NormalizePath(path)
            IF normalized:Length > 0 .AND. !SELF:_transactablePaths:Contains(normalized)
                FOREACH VAR rdd IN SELF:_owner:OpenRDDs:Values
                    IF rdd IS IDbTransactableRdd VAR tx .AND. String.Equals(tx:FullPath, normalized, StringComparison.OrdinalIgnoreCase) .AND. ;
                            CoreDb.HasAttachedStorage(rdd) .AND. !tx:FlushPendingTransactionRecord()
                        RETURN
                    ENDIF
                NEXT
                SELF:_transactablePaths:Add(normalized)
            ENDIF
            RETURN

        PUBLIC METHOD UnmarkPathTransactable(path AS STRING) AS VOID
            VAR normalized := NormalizePath(path)
            IF normalized:Length > 0
                SELF:_transactablePaths:Remove(normalized)
            ENDIF
            RETURN

        PUBLIC METHOD TryGetParticipant(path AS STRING, participant OUT IDbTransactionParticipant) AS LOGIC
            IF SELF:_participants:Count == 0 .OR. String.IsNullOrEmpty(path)
                participant := NULL
                RETURN FALSE
            ENDIF
            RETURN SELF:_participants:TryGetValue(path, OUT participant) .OR. ;
                SELF:_participants:TryGetValue(NormalizePath(path), OUT participant)

        PUBLIC METHOD RegisterParticipant(participant AS IDbTransactionParticipant) AS VOID
            IF participant == NULL .OR. String.IsNullOrWhiteSpace(participant:CanonicalPath)
                THROW ArgumentException{"Transaction participants require a table path."}
            ENDIF
            IF SELF:_level == 0 .OR. SELF:_context != NULL .OR. SELF:RecoveryPending .OR. SELF:_phase == DbTransactionPhase.Finalizing
                THROW Error{"Cannot register a participant outside an active transaction."}
            ENDIF
            SELF:_participants:Add(NormalizePath(participant:CanonicalPath), participant)
            RETURN

        PUBLIC METHOD RemoveParticipant(path AS STRING) AS VOID
            VAR normalized := NormalizePath(path)
            IF normalized:Length > 0
                SELF:_participants:Remove(normalized)
            ENDIF
            RETURN

        PRIVATE METHOD CheckActive() AS VOID
            IF SELF:RecoveryPending
                THROW Error{SELF:RecoveryMessage}
            ENDIF
            IF SELF:_phase != DbTransactionPhase.Active .AND. SELF:_phase != DbTransactionPhase.Idle
                THROW Error{"A transaction operation is already in progress."}
            ENDIF
            RETURN

        PRIVATE METHOD FinishTransition() AS VOID
            SELF:ReleaseCompletedScopes()
            IF SELF:RecoveryPending
                SELF:_phase := DbTransactionPhase.RecoveryPending
            ELSE
                SELF:_phase := IIF(SELF:_level == 0, DbTransactionPhase.Idle, DbTransactionPhase.Active)
            ENDIF
            RETURN

        PUBLIC METHOD BeginTransaction() AS VOID
            SELF:CheckManualTransaction()
            SELF:BeginTransactionCore()
            RETURN

        PRIVATE METHOD BeginTransactionCore() AS VOID
            SELF:RetryCleanup()
            IF SELF:_level >= MaxNestingLevel
                THROW DbTransactionManager.CreateError(1590u, "BEGIN TRANSACTION command failed.  Nesting level is too deep.")
            ENDIF
            SELF:_phase := DbTransactionPhase.Preparing
            TRY
                SELF:FlushOpenWorkareas()
                IF SELF:_participants:Count != 0
                    SELF:BeginNestedLevel()
                ENDIF
                IF SELF:_level == 0
                    SELF:_outcome := DbTransactionOutcome.None
                ENDIF
                SELF:_level += 1
                FOREACH VAR rdd IN SELF:_owner:OpenRDDs:Values
                    IF rdd IS IVfpBufferTransaction VAR buffer .AND. SELF:IsParticipatingRdd(rdd) != NULL
                        buffer:BeginBufferLevel(SELF:_level)
                    ENDIF
                NEXT
            FINALLY
                SELF:FinishTransition()
            END TRY
            RETURN

        PRIVATE METHOD BeginNestedLevel() AS VOID
            VAR level := SELF:_level + 1
            VAR participants := SELF:_participants:Values:ToArray()
            FOR VAR index := 0 TO participants:Length - 1
                TRY
                    participants[index]:OnBeginLevel(level)
                CATCH original AS Exception
                    VAR errors := List<Exception>{}
                    // Only participants reached by this BEGIN own the incomplete level.
                    SELF:_level := level
                    SELF:_undoTargets := participants:Take(index + 1):ToArray()
                    SELF:UndoLevels(errors)
                    ReportErrors(errors, original)
                    THROW
                END TRY
            NEXT
            RETURN

        PUBLIC METHOD EndTransaction() AS VOID
            SELF:CheckManualTransaction()
            SELF:EndTransactionCore()
            RETURN

        PRIVATE METHOD EndTransactionCore() AS VOID
            SELF:RetryCleanup()
            IF SELF:_level <= 0
                THROW DbTransactionManager.CreateError(1591u, "END TRANSACTION command cannot be issued without a corresponding BEGIN TRANSACTION command.")
            ENDIF
            SELF:_phase := DbTransactionPhase.Preparing
            TRY
                TRY
                    SELF:FlushOpenWorkareas()
                CATCH original AS Exception
                    SELF:CancelCommit(original, NULL, 0)
                    THROW
                END TRY
                IF SELF:_level > 1
                    TRY
                        FOREACH VAR participant IN SELF:_participants:Values
                            participant:OnCommitNestedLevel(SELF:_level)
                        NEXT
                        SELF:FinishBuffers(FALSE)
                        SELF:_level -= 1
                    CATCH original AS Exception
                        // A partially merged level cannot be rolled back in isolation.
                        VAR errors := List<Exception>{}
                        SELF:_cancelAll := TRUE
                        SELF:UndoLevels(errors)
                        ReportErrors(errors, original)
                        THROW
                    END TRY
                ELSE
                    SELF:Publish()
                ENDIF
            FINALLY
                SELF:FinishTransition()
            END TRY
            RETURN

        PRIVATE METHOD Publish() AS VOID
            VAR participants := SELF:_participants:Values:OrderBy({item => item:CanonicalPath}, StringComparer.OrdinalIgnoreCase):ToArray()
            VAR context := DbCommitContext{}
            SELF:_context := context
            VAR prepared := 0
            TRY
                FOREACH VAR participant IN participants
                    prepared += 1
                    participant:PrepareCommit(context)
                NEXT
                FOREACH VAR participant IN participants
                    participant:RegisterDependencies(context)
                NEXT
                context:Acquire()
                FOREACH VAR participant IN participants
                    participant:ValidateCommit()
                NEXT
                context:PrepareJournal(SELF:TransactionDurability)
            CATCH original AS Exception
                SELF:CancelCommit(original, participants, prepared)
                THROW
            END TRY

            SELF:_phase := DbTransactionPhase.Publishing
            TRY
                FOREACH VAR participant IN participants
                    participant:Commit()
                NEXT
                context:Journal?:Decide()
            CATCH original AS Exception
                SELF:_pendingRecovery := participants
                IF SELF:DecisionPending
                    THROW
                ENDIF
                SELF:CancelCommit(original, participants, prepared)
                THROW
            END TRY

            SELF:FinishCommitted(participants)
            RETURN

        INTERNAL METHOD ResolvePendingCommit() AS DbTransactionOutcome
            IF SELF:PendingSchema != NULL
                RETURN SELF:PendingSchema:Resolve()
            ENDIF
            IF !SELF:DecisionPending .OR. SELF:_phase != DbTransactionPhase.RecoveryPending
                THROW InvalidOperationException{"No unresolved commit decision"}
            ENDIF
            SELF:_phase := DbTransactionPhase.Recovering
            TRY
                VAR pending := SELF:_pendingRecovery
                IF SELF:_context:Journal:Resolve()
                    SELF:_pendingRecovery := NULL
                    SELF:FinishCommitted(pending)
                ELSE
                    SELF:CancelCommit(NULL, pending, pending:Length)
                ENDIF
                RETURN SELF:LastOutcome
            FINALLY
                SELF:FinishTransition()
            END TRY

        PRIVATE METHOD ClearJournal(errors AS List<Exception>) AS VOID
            VAR journal := SELF:_context?:Journal
            IF journal != NULL
                TRY
                    journal:Clear()
                CATCH failure AS Exception
                    SELF:_retry ??= List<Action>{}
                    SELF:_retry:Add({ => journal:RetryClear() })
                    errors:Add(failure)
                END TRY
            ENDIF
            RETURN

        PRIVATE METHOD FinishCommitted(participants AS IDbTransactionParticipant[]) AS VOID
            // Publication is irreversible now. Never leave a published transaction active.
            SELF:_phase := DbTransactionPhase.Finalizing
            VAR errors := List<Exception>{}
            SELF:_outcome := DbTransactionOutcome.Committed
            SELF:ClearJournal(errors)
            SELF:FinishParticipants(participants, participants:Length, TRUE, errors)
            SELF:_participants:Clear()
            SELF:FinishBuffers(FALSE)
            SELF:_level := 0
            SELF:RefreshAfterChange(errors)
            ReportErrors(errors, NULL)
            RETURN

        PRIVATE METHOD FinishParticipants(participants AS IDbTransactionParticipant[], count AS INT, committed AS LOGIC, errors AS List<Exception>) AS VOID
            SELF:_context?:ReleaseAll(SELF, errors)
            SELF:_context := NULL
            FOR VAR index := count - 1 DOWNTO 0
                VAR participant := participants[index]
                IF committed
                    SELF:RunCleanup({ => participant:CompleteCommit() }, errors)
                ELSE
                    SELF:RunCleanup({ => participant:AbortPrepare() }, errors)
                ENDIF
            NEXT
            RETURN

        PRIVATE STATIC METHOD ReportErrors(errors AS List<Exception>, original AS Exception) AS VOID
            IF errors:Count > 0
                IF original != NULL
                    errors:Insert(0, original)
                ENDIF
                THROW AggregateException{"Transaction recovery or cleanup failed.", errors}
            ENDIF
            RETURN

        PRIVATE METHOD CancelCommit(original AS Exception, participants AS IDbTransactionParticipant[], prepared AS INT) AS VOID
            SELF:_phase := DbTransactionPhase.Recovering
            VAR errors := List<Exception>{}
            IF SELF:_pendingRecovery != NULL
                // Keep all resources until every before-image has been restored.
                FOR VAR index := participants:Length - 1 DOWNTO 0
                    TRY
                        participants[index]:RestoreCommit()
                    CATCH ex AS Exception
                        errors:Add(ex)
                    END TRY
                NEXT
                ReportErrors(errors, original)
                SELF:_context:Journal?:MarkRestored()
                SELF:ClearJournal(errors)
                SELF:_pendingRecovery := NULL
            ENDIF
            IF SELF:_context != NULL .AND. SELF:_context:Journal != NULL .AND. SELF:_context:Journal:Initializing
                SELF:ClearJournal(errors)
            ENDIF
            SELF:FinishParticipants(participants, prepared, FALSE, errors)
            SELF:UndoLevels(errors)
            ReportErrors(errors, original)
            RETURN

        PUBLIC METHOD Rollback() AS VOID
            SELF:CheckManualTransaction()
            SELF:RollbackCore()
            RETURN

        PRIVATE METHOD RollbackCore() AS VOID
            IF SELF:DecisionPending
                THROW InvalidOperationException{SELF:RecoveryMessage}
            ENDIF
            IF SELF:_phase != DbTransactionPhase.RecoveryPending
                SELF:RetryCleanup()
            ENDIF
            IF SELF:_level <= 0
                THROW DbTransactionManager.CreateError(1592u, "ROLLBACK command cannot be issued without a corresponding BEGIN TRANSACTION command.")
            ENDIF
            TRY
                VAR pending := SELF:_pendingRecovery
                SELF:CancelCommit(NULL, pending, IIF(pending == NULL, 0, pending:Length))
            FINALLY
                SELF:FinishTransition()
            END TRY
            RETURN

        PRIVATE METHOD UndoLevels(errors AS List<Exception>) AS VOID
            SELF:_phase := DbTransactionPhase.Recovering
            DO WHILE SELF:_level > 0
                SELF:UndoLevel(errors)
                IF SELF:RecoveryPending .OR. !SELF:_cancelAll
                    EXIT
                ENDIF
            ENDDO
            IF SELF:_level == 0
                SELF:_cancelAll := FALSE
            ENDIF
            RETURN

        PRIVATE METHOD UndoLevel(errors AS List<Exception>) AS VOID
            VAR level := SELF:_level
            VAR pending := SELF:_pendingUndo
            IF pending == NULL
                IF SELF:_undoTargets == NULL
                    SELF:SynchronizeWorkareas(FALSE, errors)
                    SELF:_undoTargets := SELF:_participants:Values:ToArray()
                ENDIF
                pending := List<IDbTransactionParticipant>{SELF:_undoTargets}
            ENDIF
            FOR VAR index := pending:Count - 1 DOWNTO 0
                TRY
                    pending[index]:OnRollbackLevel(level)
                    pending:RemoveAt(index)
                CATCH ex AS Exception
                    errors:Add(ex)
                END TRY
            NEXT
            IF pending:Count != 0
                SELF:_pendingUndo := pending
                RETURN
            ENDIF
            SELF:_pendingUndo := NULL
            SELF:FinishBuffers(TRUE)
            SELF:_level -= 1
            IF SELF:_level == 0
                SELF:_outcome := DbTransactionOutcome.RolledBack
            ENDIF
            FOREACH VAR participant IN SELF:_undoTargets
                SELF:RunCleanup({ => participant:CompleteRollback(level) }, errors)
            NEXT
            SELF:_undoTargets := NULL
            IF SELF:_level == 0
                SELF:_participants:Clear()
            ENDIF
            SELF:RefreshAfterChange(errors)
            RETURN

        // Work-area edits can exist without a physical transaction participant.
        PRIVATE METHOD FinishBuffers(rollback AS LOGIC) AS VOID
            FOREACH VAR rdd IN SELF:_owner:OpenRDDs:Values
                IF rdd IS IVfpBuffering VAR buffer .AND. SELF:IsParticipatingRdd(rdd) != NULL
                    buffer:FinishBufferLevel(SELF:_level, rollback)
                ENDIF
            NEXT
            RETURN

        PRIVATE METHOD RefreshAfterChange(errors AS List<Exception>) AS VOID
            IF SELF:_level == 0
                SELF:PruneClosedTransactablePaths()
            ENDIF
            SELF:SynchronizeWorkareas(TRUE, errors)
            RETURN

        PUBLIC METHOD RollbackAll() AS VOID
            SELF:CheckManualTransaction()
            SELF:RollbackAllCore()
            RETURN

        INTERNAL METHOD Shutdown() AS VOID
            TRY
                VAR binding := SELF:_enlistment
                IF binding != NULL
                    binding:Abort()
                    IF SELF:IsEnlisted
                        RETURN
                    ENDIF
                ENDIF
                IF SELF:CleanupPending .AND. !SELF:RecoveryPending
                    SELF:RetryCleanup()
                ENDIF
                SELF:RollbackAllCore()
            FINALLY
                IF !SELF:NeedsShutdown
                    // Shutdown can run inside the aborting ambient scope.
                    VAR aborted := SELF:_abortedId
                    SELF:_abortedId := NULL
                    TRY
                        SELF:_owner:CloseAll()
                    FINALLY
                        SELF:_abortedId := aborted
                    END TRY
                ENDIF
            END TRY
            RETURN

        PRIVATE METHOD RollbackAllCore() AS VOID
            VAR errors := List<Exception>{}
            DO WHILE SELF:_level > 0
                VAR before := SELF:_level
                TRY
                    SELF:RollbackCore()
                CATCH ex AS Exception
                    errors:Add(ex)
                    IF SELF:_level == before
                        EXIT
                    ENDIF
                END TRY
            ENDDO
            ReportErrors(errors, NULL)
            RETURN

        PUBLIC METHOD OnWorkareaClosed(path AS STRING, closingRdd := NULL AS IDbTransactableRdd) AS VOID
            VAR normalized := NormalizePath(path)
            IF normalized:Length == 0
                RETURN
            ENDIF
            IF SELF:_level == 0 .OR. !SELF:_participants:ContainsKey(normalized)
                IF !SELF:HasOpenWorkareaForPath(normalized, closingRdd)
                    SELF:_transactablePaths:Remove(normalized)
                ENDIF
            ENDIF
            RETURN

        PRIVATE METHOD IsParticipatingRdd(rdd AS IRdd) AS IDbTransactableRdd
            IF rdd IS IDbTransactableRdd VAR tx
                IF tx:AutoEnlist .OR. SELF:IsPathTransactable(tx:FullPath)
                    RETURN tx
                ENDIF
            ENDIF
            RETURN NULL

        INTERNAL METHOD CanClose(area AS DWORD) AS LOGIC
            IF SELF:CleanupPending .AND. SELF:_phase != DbTransactionPhase.Finalizing .AND. SELF:_phase != DbTransactionPhase.Recovering
                RuntimeState.LastRddError := Error{"Transaction cleanup requires RetryCleanup()."}
                RETURN FALSE
            ENDIF
            IF SELF:RecoveryPending
                RuntimeState.LastRddError := Error{SELF:RecoveryMessage}
                RETURN FALSE
            ENDIF
            IF SELF:_level == 0 .OR. SELF:_phase != DbTransactionPhase.Active
                RETURN TRUE
            ENDIF
            // Flush before Workareas starts removing aliases. A rejected record must
            // leave the workarea available for correction or rollback.
            TRY
                IF area == 0
                    SELF:FlushOpenWorkareas()
                ELSE
                    VAR tx := SELF:IsParticipatingRdd(SELF:_owner:GetRDD(area))
                    RETURN tx == NULL .OR. (tx:IsTemporaryCursor .AND. !SELF:HasOpenWorkareaForPath(tx:FullPath, tx)) .OR. ;
                        tx:FlushPendingTransactionRecord()
                ENDIF
            CATCH ex AS Exception
                RuntimeState.LastRddError := ex
                RETURN FALSE
            END TRY
            RETURN TRUE

        PRIVATE METHOD FlushOpenWorkareas() AS VOID
            FOREACH VAR rdd IN SELF:_owner:OpenRDDs:Values
                VAR tx := SELF:IsParticipatingRdd(rdd)
                IF tx != NULL .AND. !tx:FlushPendingTransactionRecord()
                    VAR failure := RuntimeState.LastRddError
                    IF failure != NULL
                        THROW failure
                    ENDIF
                    THROW Error{"Could not flush transaction record for " + tx:FullPath}
                ENDIF
            NEXT
            RETURN

        PRIVATE METHOD SynchronizeWorkareas(refresh AS LOGIC, errors AS List<Exception>) AS VOID
            FOREACH VAR rdd IN SELF:_owner:OpenRDDs:Values
                VAR tx := SELF:IsParticipatingRdd(rdd)
                IF tx != NULL
                    IF refresh
                        SELF:RunCleanup({ => tx:RefreshAfterTransactionChange() }, errors)
                    ELSE
                        TRY
                            tx:DiscardPendingTransactionRecord()
                        CATCH ex AS Exception
                            errors:Add(ex)
                        END TRY
                    ENDIF
                ENDIF
            NEXT
            RETURN

        PRIVATE METHOD HasOpenWorkareaForPath(normalizedPath AS STRING, excluding := NULL AS IDbTransactableRdd) AS LOGIC
            FOREACH VAR rdd IN SELF:_owner:OpenRDDs:Values
                IF !Object.ReferenceEquals(rdd, excluding) .AND. rdd IS IDbTransactableRdd VAR tx .AND. ;
                   String.Equals(tx:FullPath, normalizedPath, StringComparison.OrdinalIgnoreCase)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE

        PRIVATE METHOD PruneClosedTransactablePaths() AS VOID
            IF SELF:_transactablePaths:Count == 0
                RETURN
            ENDIF
            VAR toRemove := List<STRING>{}
            FOREACH VAR path IN SELF:_transactablePaths
                IF !SELF:HasOpenWorkareaForPath(path)
                    toRemove:Add(path)
                ENDIF
            NEXT
            FOREACH VAR path IN toRemove
                SELF:_transactablePaths:Remove(path)
            NEXT
            RETURN
    END CLASS

    /// <summary>Static entry points for DataSession-scoped database transactions.</summary>
    STATIC PARTIAL CLASS DbTransactionManager
        PUBLIC STATIC PROPERTY TransactionDurability AS LOGIC
            GET
                RETURN CurrentSession != NULL .AND. CurrentSession:TransactionDurability
            END GET
            SET
                IF CurrentLevel != 0 .OR. CleanupPending .OR. DecisionPending
                    THROW InvalidOperationException{"Cannot change durability during a transaction"}
                ENDIF
                GetOrCreateSession():TransactionDurability := value
            END SET
        END PROPERTY

        PUBLIC STATIC PROPERTY DecisionPending AS LOGIC GET CurrentSession != NULL .AND. CurrentSession:DecisionPending

        PUBLIC STATIC METHOD ResolvePendingCommit() AS DbTransactionOutcome
            RETURN GetOrCreateSession():ResolvePendingCommit()

        PUBLIC STATIC METHOD RecoverTable(path AS STRING) AS VOID
            IF CurrentLevel != 0 .OR. CleanupPending .OR. DecisionPending
                THROW InvalidOperationException{"Recovery requires an idle transaction session"}
            ENDIF
            VAR full := System.IO.Path.GetFullPath(path)
            DurableUndo.RecoverTable(full)
            JournalPreparation.Recover(full)
            RETURN

        PUBLIC STATIC METHOD InspectJournalArtifacts(directory AS STRING) AS List<JournalArtifact>
            VAR result := List<JournalArtifact>{}
            FOREACH VAR name IN System.IO.Directory.EnumerateFiles(System.IO.Path.GetFullPath(directory))
                VAR file := System.IO.Path.GetFileName(name)
                IF file:EndsWith(".xs-pending", StringComparison.OrdinalIgnoreCase)
                    result:Add(JournalArtifact{name, "Pending journal or participant"})
                ELSEIF file:EndsWith(JournalPreparation.Suffix, StringComparison.OrdinalIgnoreCase)
                    result:Add(JournalArtifact{name, "Preparation lease"})
                ELSEIF file:IndexOf(".xs-pending.", StringComparison.OrdinalIgnoreCase) >= 0 .OR. ;
                        file:StartsWith("_SQLDDL", StringComparison.OrdinalIgnoreCase) .OR. file:StartsWith("_SQLBAK", StringComparison.OrdinalIgnoreCase)
                    result:Add(JournalArtifact{name, "Unverified artifact - inspect offline"})
                ENDIF
            NEXT
            RETURN result

        PUBLIC STATIC PROPERTY CurrentSession AS DbTransactionSession
            GET
                RETURN RuntimeState.DataSession?:TransactionSession
            END GET
        END PROPERTY

        PUBLIC STATIC PROPERTY CurrentLevel AS INT
            GET
                VAR session := CurrentSession
                RETURN IIF(session != NULL, session:Level, 0)
            END GET
        END PROPERTY

        PUBLIC STATIC PROPERTY LastOutcome AS DbTransactionOutcome
            GET
                VAR session := CurrentSession
                RETURN IIF(session == NULL, DbTransactionOutcome.None, session:LastOutcome)
            END GET
        END PROPERTY

        PUBLIC STATIC PROPERTY CleanupPending AS LOGIC
            GET
                VAR session := CurrentSession
                RETURN session != NULL .AND. session:CleanupPending
            END GET
        END PROPERTY

        PUBLIC STATIC METHOD RetryCleanup() AS VOID
            CurrentSession?:RetryCleanup()
            RETURN

        PUBLIC STATIC METHOD GetOrCreateSession() AS DbTransactionSession
            VAR dataSession := RuntimeState.DataSession
            IF dataSession:TransactionSession == NULL
                dataSession:TransactionSession := DbTransactionSession{dataSession}
            ENDIF
            RETURN dataSession:TransactionSession

        PUBLIC STATIC METHOD BeginTransaction() AS VOID
            GetOrCreateSession():BeginTransaction()
            RETURN

        PUBLIC STATIC METHOD EndTransaction() AS VOID
            GetOrCreateSession():EndTransaction()
            RETURN

        PUBLIC STATIC METHOD Rollback() AS VOID
            GetOrCreateSession():Rollback()
            RETURN

        PUBLIC STATIC METHOD RollbackAll() AS VOID
            VAR dataSession := RuntimeState.DataSession
            VAR session := dataSession?:TransactionSession
            IF session != NULL .AND. session:DecisionPending
                THROW InvalidOperationException{session:RecoveryMessage}
            ENDIF
            IF session != NULL .AND. session:Level > 0
                session:RollbackAll()
            ENDIF
            RETURN

        PUBLIC STATIC METHOD IsPathTransactable(path AS STRING) AS LOGIC
            VAR session := CurrentSession
            RETURN session != NULL .AND. session:IsPathTransactable(path)

        PUBLIC STATIC METHOD IsRddTransactable(rdd AS IRdd) AS LOGIC
            IF rdd IS IDbTransactableRdd VAR tx
                RETURN tx:AutoEnlist .OR. IsPathTransactable(tx:FullPath)
            ENDIF
            RETURN FALSE

        PUBLIC STATIC METHOD MakeRddTransactable(rdd AS IRdd) AS LOGIC
            IF rdd IS IDbTransactableRdd VAR tx
                IF !tx:AutoEnlist
                    GetOrCreateSession():MarkPathTransactable(tx:FullPath)
                    RETURN IsPathTransactable(tx:FullPath)
                ENDIF
                RETURN TRUE
            ENDIF
            RETURN FALSE

        PUBLIC STATIC METHOD CreateError(subCode AS DWORD, message AS STRING) AS Error
            VAR failure := Error{message}
            failure:SubCode := subCode
            RETURN failure

        PUBLIC STATIC METHOD ThrowIfInTransaction(commandName := "" AS STRING) AS VOID
            IF CurrentLevel > 0
                THROW CreateError(1593u, "Command cannot be issued within a transaction.")
            ENDIF
            RETURN
    END CLASS

END NAMESPACE
