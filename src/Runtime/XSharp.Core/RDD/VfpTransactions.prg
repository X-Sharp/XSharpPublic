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

    /// <summary>Participant in a DataSession-scoped VFP transaction.</summary>
    INTERFACE IVfpTransactionParticipant
        PROPERTY CanonicalPath AS STRING GET
        PROPERTY IsTemporary AS LOGIC GET
        METHOD OnBeginLevel(level AS INT) AS VOID
        METHOD OnCommitNestedLevel(level AS INT) AS VOID
        METHOD PrepareCommit(locks AS SortedDictionary<STRING, Action>) AS VOID
        METHOD AbortPrepare() AS VOID
        METHOD Commit() AS VOID
        METHOD RestoreCommit() AS VOID
        METHOD CompleteCommit() AS VOID
        METHOD OnRollbackLevel(level AS INT) AS VOID
        METHOD DiscardOnClose() AS VOID
    END INTERFACE

    /// <summary>Optional referential integrity checks performed under the commit locks.</summary>
    INTERFACE IVfpRiTransactionParticipant
        PROPERTY PreparedRdd AS IRdd GET
        METHOD PrepareRiCommit(gates AS SortedDictionary<STRING, Action>, locks AS SortedDictionary<STRING, Action>, ;
            targets AS Dictionary<STRING, IRdd>) AS VOID
        METHOD ValidateCommit() AS VOID
    END INTERFACE

    /// <summary>RDD capability interface for VFP transaction coordination.</summary>
    INTERFACE IVfpTransactableRdd
        PROPERTY IsDbcTable AS LOGIC GET
        PROPERTY FullPath AS STRING GET
        PROPERTY IsTemporaryCursor AS LOGIC GET
        METHOD FlushPendingTransactionRecord() AS LOGIC
        METHOD DiscardPendingTransactionRecord() AS VOID
        METHOD RefreshAfterTransactionChange() AS VOID
    END INTERFACE

    /// <summary>Coordinates VFP-compatible transaction nesting and participants for a DataSession.</summary>
    CLASS VfpTransactionSession
        PUBLIC CONST MaxNestingLevel := 5 AS INT

        PRIVATE _level := 0 AS INT
        PRIVATE _pendingRecovery AS IVfpTransactionParticipant[]
        PRIVATE INITONLY _transactablePaths AS HashSet<STRING>
        PRIVATE INITONLY _participants AS Dictionary<STRING, IVfpTransactionParticipant>

        PUBLIC CONSTRUCTOR()
            SELF:_transactablePaths := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
            SELF:_participants := Dictionary<STRING, IVfpTransactionParticipant>{StringComparer.OrdinalIgnoreCase}
            RETURN

        PUBLIC PROPERTY Level AS INT GET SELF:_level
        PUBLIC PROPERTY RecoveryPending AS LOGIC GET SELF:_pendingRecovery != NULL

        PUBLIC STATIC METHOD NormalizePath(path AS STRING) AS STRING
            IF String.IsNullOrWhiteSpace(path)
                RETURN ""
            ENDIF
            RETURN System.IO.Path.GetFullPath(path)

        PUBLIC METHOD IsPathTransactable(path AS STRING) AS LOGIC
            VAR normalized := NormalizePath(path)
            IF normalized:Length == 0
                RETURN FALSE
            ENDIF
            RETURN SELF:_transactablePaths:Contains(normalized)

        PUBLIC METHOD MarkPathTransactable(path AS STRING) AS VOID
            VAR normalized := NormalizePath(path)
            IF normalized:Length > 0
                SELF:_transactablePaths:Add(normalized)
            ENDIF
            RETURN

        PUBLIC METHOD UnmarkPathTransactable(path AS STRING) AS VOID
            VAR normalized := NormalizePath(path)
            IF normalized:Length > 0
                SELF:_transactablePaths:Remove(normalized)
            ENDIF
            RETURN

        PUBLIC METHOD TryGetParticipant(path AS STRING, participant OUT IVfpTransactionParticipant) AS LOGIC
            VAR normalized := NormalizePath(path)
            IF normalized:Length == 0
                participant := NULL
                RETURN FALSE
            ENDIF
            RETURN SELF:_participants:TryGetValue(normalized, OUT participant)

        PUBLIC METHOD RegisterParticipant(participant AS IVfpTransactionParticipant) AS VOID
            IF participant == NULL
                RETURN
            ENDIF
            VAR normalized := NormalizePath(participant:CanonicalPath)
            IF normalized:Length > 0
                SELF:_participants[normalized] := participant
            ENDIF
            RETURN

        PUBLIC METHOD RemoveParticipant(path AS STRING) AS VOID
            VAR normalized := NormalizePath(path)
            IF normalized:Length > 0
                SELF:_participants:Remove(normalized)
            ENDIF
            RETURN

        PUBLIC METHOD BeginTransaction(session AS DataSession) AS VOID
            IF SELF:_pendingRecovery != NULL
                THROW Error{"Transaction recovery requires ROLLBACK."}
            ENDIF
            IF SELF:_level >= MaxNestingLevel
                THROW VfpTransactionManager.CreateError(1590u, "BEGIN TRANSACTION command failed.  Nesting level is too deep.")
            ENDIF
            SELF:FlushOpenWorkareas(session)
            SELF:_level += 1
            FOREACH VAR participant IN SELF:_participants:Values
                participant:OnBeginLevel(SELF:_level)
            NEXT
            RETURN

        PUBLIC METHOD EndTransaction(session AS DataSession) AS VOID
            IF SELF:_level <= 0
                THROW VfpTransactionManager.CreateError(1591u, "END TRANSACTION command cannot be issued without a corresponding BEGIN TRANSACTION command.")
            ENDIF
            IF SELF:_pendingRecovery != NULL
                THROW Error{"Transaction recovery requires ROLLBACK."}
            ENDIF
            TRY
                SELF:FlushOpenWorkareas(session)
            CATCH
                SELF:Rollback(session)
                THROW
            END TRY
            IF SELF:_level > 1
                FOREACH VAR participant IN SELF:_participants:Values:ToArray()
                    participant:OnCommitNestedLevel(SELF:_level)
                NEXT
                SELF:_level -= 1
                RETURN
            ENDIF

            VAR participants := SELF:_participants:Values:OrderBy({participant => participant:CanonicalPath}, StringComparer.OrdinalIgnoreCase):ToArray()
            VAR prepared := List<IVfpTransactionParticipant>{participants:Length}
            VAR locks := SortedDictionary<STRING, Action>{StringComparer.OrdinalIgnoreCase}
            VAR gates := SortedDictionary<STRING, Action>{StringComparer.OrdinalIgnoreCase}
            VAR targets := Dictionary<STRING, IRdd>{StringComparer.OrdinalIgnoreCase}
            VAR validators := List<IVfpRiTransactionParticipant>{}
            TRY
                FOREACH VAR participant IN participants
                    prepared:Add(participant)
                    participant:PrepareCommit(locks)
                    IF participant IS IVfpRiTransactionParticipant VAR validator
                        targets:Add(participant:CanonicalPath, validator:PreparedRdd)
                        validators:Add(validator)
                    ENDIF
                NEXT
                FOREACH VAR validator IN validators
                    validator:PrepareRiCommit(gates, locks, targets)
                NEXT
                FOREACH VAR reserve IN gates:Values
                    reserve()
                NEXT
                FOREACH VAR acquire IN locks:Values
                    acquire()
                NEXT
                FOREACH VAR validator IN validators
                    validator:ValidateCommit()
                NEXT
            CATCH
                SELF:AbortPreparedParticipants(prepared)
                SELF:Rollback(session)
                THROW
            END TRY

            TRY
                FOREACH VAR participant IN participants
                    participant:Commit()
                NEXT
            CATCH original AS Exception
                SELF:_pendingRecovery := participants
                TRY
                    SELF:Rollback(session)
                CATCH recovery AS Exception
                    THROW AggregateException{"Transaction publication and recovery failed.", original, recovery}
                END TRY
                THROW
            END TRY
            FOREACH VAR participant IN participants
                participant:CompleteCommit()
            NEXT
            SELF:_participants:Clear()
            SELF:_level := 0
            SELF:RefreshOpenWorkareas(session)
            SELF:PruneClosedTransactablePaths(session)
            RETURN

        PRIVATE METHOD AbortPreparedParticipants(prepared AS List<IVfpTransactionParticipant>) AS VOID
            FOR VAR index := prepared:Count - 1 DOWNTO 0
                TRY
                    prepared[index]:AbortPrepare()
                CATCH
                    NOP
                END TRY
            NEXT
            RETURN

        PUBLIC METHOD Rollback(session AS DataSession) AS VOID
            IF SELF:_level <= 0
                THROW VfpTransactionManager.CreateError(1592u, "ROLLBACK command cannot be issued without a corresponding BEGIN TRANSACTION command.")
            ENDIF
            IF SELF:_pendingRecovery != NULL
                FOR VAR index := SELF:_pendingRecovery:Length - 1 DOWNTO 0
                    SELF:_pendingRecovery[index]:RestoreCommit()
                NEXT
                VAR recovered := SELF:_pendingRecovery
                SELF:_pendingRecovery := NULL
                SELF:AbortPreparedParticipants(List<IVfpTransactionParticipant>{recovered})
            ENDIF
            SELF:DiscardOpenWorkareas(session)
            VAR participants := List<IVfpTransactionParticipant>{SELF:_participants:Values}
            FOREACH VAR participant IN participants
                participant:OnRollbackLevel(SELF:_level)
            NEXT
            SELF:_level -= 1
            IF SELF:_level == 0
                SELF:_participants:Clear()
                SELF:PruneClosedTransactablePaths(session)
            ENDIF
            SELF:RefreshOpenWorkareas(session)
            RETURN

        PUBLIC METHOD RollbackAll(session AS DataSession) AS VOID
            DO WHILE SELF:_level > 0
                SELF:Rollback(session)
            ENDDO
            RETURN

        PUBLIC METHOD OnWorkareaClosed(session AS DataSession, path AS STRING, closingRdd := NULL AS IVfpTransactableRdd) AS VOID
            VAR normalized := NormalizePath(path)
            IF normalized:Length == 0
                RETURN
            ENDIF
            IF SELF:_level == 0 .OR. !SELF:_participants:ContainsKey(normalized)
                IF !SELF:HasOpenWorkareaForPath(session, normalized, closingRdd)
                    SELF:_transactablePaths:Remove(normalized)
                ENDIF
            ENDIF
            RETURN

        PRIVATE METHOD IsParticipatingRdd(rdd AS IRdd) AS IVfpTransactableRdd
            IF rdd IS IVfpTransactableRdd VAR tx
                IF tx:IsDbcTable .OR. SELF:IsPathTransactable(tx:FullPath)
                    RETURN tx
                ENDIF
            ENDIF
            RETURN NULL

        PRIVATE METHOD FlushOpenWorkareas(session AS DataSession) AS VOID
            IF session == NULL
                RETURN
            ENDIF
            FOREACH VAR rdd IN session:OpenRDDs:Values:ToArray()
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

        PRIVATE METHOD DiscardOpenWorkareas(session AS DataSession) AS VOID
            IF session == NULL
                RETURN
            ENDIF
            FOREACH VAR rdd IN session:OpenRDDs:Values:ToArray()
                VAR tx := SELF:IsParticipatingRdd(rdd)
                IF tx != NULL
                    tx:DiscardPendingTransactionRecord()
                ENDIF
            NEXT
            RETURN

        PRIVATE METHOD RefreshOpenWorkareas(session AS DataSession) AS VOID
            IF session == NULL
                RETURN
            ENDIF
            FOREACH VAR rdd IN session:OpenRDDs:Values:ToArray()
                VAR tx := SELF:IsParticipatingRdd(rdd)
                IF tx != NULL
                    tx:RefreshAfterTransactionChange()
                ENDIF
            NEXT
            RETURN

        PRIVATE METHOD HasOpenWorkareaForPath(session AS DataSession, normalizedPath AS STRING, excluding := NULL AS IVfpTransactableRdd) AS LOGIC
            IF session == NULL
                RETURN FALSE
            ENDIF
            FOREACH VAR rdd IN session:OpenRDDs:Values
                IF !Object.ReferenceEquals(rdd, excluding) .AND. rdd IS IVfpTransactableRdd VAR tx .AND. ;
                   String.Equals(NormalizePath(tx:FullPath), normalizedPath, StringComparison.OrdinalIgnoreCase)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE

        PRIVATE METHOD PruneClosedTransactablePaths(session AS DataSession) AS VOID
            IF SELF:_transactablePaths:Count == 0
                RETURN
            ENDIF
            VAR toRemove := List<STRING>{}
            FOREACH VAR path IN SELF:_transactablePaths
                IF !SELF:HasOpenWorkareaForPath(session, path)
                    toRemove:Add(path)
                ENDIF
            NEXT
            FOREACH VAR path IN toRemove
                SELF:_transactablePaths:Remove(path)
            NEXT
            RETURN
    END CLASS

    /// <summary>Static entry points for DataSession-scoped VFP transactions.</summary>
    STATIC CLASS VfpTransactionManager
        PUBLIC STATIC PROPERTY CurrentSession AS VfpTransactionSession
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

        PUBLIC STATIC METHOD GetOrCreateSession() AS VfpTransactionSession
            VAR dataSession := RuntimeState.DataSession
            IF dataSession:TransactionSession == NULL
                dataSession:TransactionSession := VfpTransactionSession{}
            ENDIF
            RETURN dataSession:TransactionSession

        PUBLIC STATIC METHOD BeginTransaction() AS VOID
            VAR dataSession := RuntimeState.DataSession
            GetOrCreateSession():BeginTransaction(dataSession)
            RETURN

        PUBLIC STATIC METHOD EndTransaction() AS VOID
            VAR dataSession := RuntimeState.DataSession
            GetOrCreateSession():EndTransaction(dataSession)
            RETURN

        PUBLIC STATIC METHOD Rollback() AS VOID
            VAR dataSession := RuntimeState.DataSession
            GetOrCreateSession():Rollback(dataSession)
            RETURN

        PUBLIC STATIC METHOD RollbackAll() AS VOID
            VAR dataSession := RuntimeState.DataSession
            VAR session := dataSession?:TransactionSession
            IF session != NULL .AND. session:Level > 0
                session:RollbackAll(dataSession)
            ENDIF
            RETURN

        PUBLIC STATIC METHOD IsPathTransactable(path AS STRING) AS LOGIC
            VAR session := CurrentSession
            RETURN session != NULL .AND. session:IsPathTransactable(path)

        PUBLIC STATIC METHOD IsRddTransactable(rdd AS IRdd) AS LOGIC
            IF rdd IS IVfpTransactableRdd VAR tx
                RETURN tx:IsDbcTable .OR. IsPathTransactable(tx:FullPath)
            ENDIF
            RETURN FALSE

        PUBLIC STATIC METHOD MakeRddTransactable(rdd AS IRdd) AS LOGIC
            IF rdd IS IVfpTransactableRdd VAR tx
                IF !tx:IsDbcTable
                    GetOrCreateSession():MarkPathTransactable(tx:FullPath)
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
