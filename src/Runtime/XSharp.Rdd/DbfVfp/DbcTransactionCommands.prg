//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Runtime.CompilerServices
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

    /// <summary>Session-scoped implementation behind the VFP transaction commands.</summary>
    INTERNAL STATIC CLASS DbcSessionTransactionManager
        PRIVATE STATIC _sync := OBJECT{} AS OBJECT
        PRIVATE STATIC _sessions := ConditionalWeakTable<DataSession,DbcSessionTransaction>{} AS ConditionalWeakTable<DataSession,DbcSessionTransaction>

        INTERNAL STATIC METHOD BeginTransaction() AS VOID
            VAR transaction := GetCurrentTransaction(TRUE)
            transaction:BeginTransaction()
            RETURN

        INTERNAL STATIC METHOD EndTransaction() AS VOID
            VAR transaction := GetCurrentTransaction(FALSE)
            IF transaction == NULL
                THROW InvalidOperationException{"There is no active transaction in this data session."}
            ENDIF
            transaction:EndTransaction()
            RETURN

        INTERNAL STATIC METHOD RollbackTransaction() AS VOID
            VAR transaction := GetCurrentTransaction(FALSE)
            IF transaction == NULL
                THROW InvalidOperationException{"There is no active transaction in this data session."}
            ENDIF
            transaction:RollbackTransaction()
            RETURN

        INTERNAL STATIC METHOD TransactionLevel() AS LONG
            VAR transaction := GetCurrentTransaction(FALSE)
            RETURN IIF(transaction == NULL, 0, transaction:Depth)

        INTERNAL STATIC METHOD EnsureStructuralChangeAllowed() AS VOID
            IF DbcSessionTransactionManager.TransactionLevel() > 0
                THROW InvalidOperationException{"Structural changes are not allowed during a transaction."}
            ENDIF
            RETURN

        INTERNAL STATIC METHOD AreaOpened(area AS DBFVFP) AS VOID
            VAR transaction := GetCurrentTransaction(FALSE)
            IF transaction != NULL
                transaction:AreaOpened(area)
            ENDIF
            RETURN

        INTERNAL STATIC METHOD AreaClosing(area AS DBFVFP) AS LOGIC
            VAR transaction := GetCurrentTransaction(FALSE)
            IF transaction == NULL
                RETURN TRUE
            ENDIF
            transaction:AreaClosing(area)
            RETURN TRUE

        INTERNAL STATIC METHOD RefreshAreaStreams() AS VOID
            VAR transaction := GetCurrentTransaction(FALSE)
            IF transaction != NULL
                transaction:RefreshAreaStreams()
            ENDIF
            RETURN

        INTERNAL STATIC METHOD DeferAreaClose(area AS DBFVFP) AS LOGIC
            VAR transaction := GetCurrentTransaction(FALSE)
            IF transaction != NULL
                RETURN transaction:DeferAreaClose(area)
            ENDIF
            RETURN FALSE

        INTERNAL STATIC METHOD TrackRecordLock(area AS IRdd, recordNumber AS DWORD) AS VOID
            IF area IS DBFVFP VAR vfpArea
                VAR transaction := GetCurrentTransaction(FALSE)
                IF transaction != NULL
                    transaction:RecordLocked(vfpArea, recordNumber)
                ENDIF
            ENDIF
            RETURN

        INTERNAL STATIC METHOD CanWriteToArea(area AS DBFVFP) AS LOGIC
            VAR transaction := GetCurrentTransaction(FALSE)
            IF transaction != NULL
                RETURN transaction:CanWriteToArea(area)
            ENDIF
            RETURN TRUE

        INTERNAL STATIC METHOD MarkRecordModified(area AS IRdd, recordNumber AS DWORD) AS VOID
            IF area IS DBFVFP VAR vfpArea
                VAR transaction := GetCurrentTransaction(FALSE)
                IF transaction != NULL
                    transaction:MarkRecordModified(vfpArea, recordNumber)
                ENDIF
            ENDIF
            RETURN

        INTERNAL STATIC METHOD ShouldRetainRecordLock(area AS IRdd, recordNumber AS DWORD) AS LOGIC
            IF area IS DBFVFP VAR vfpArea
                VAR transaction := GetCurrentTransaction(FALSE)
                IF transaction != NULL
                    RETURN transaction:ShouldRetainRecordLock(vfpArea, recordNumber)
                ENDIF
            ENDIF
            RETURN FALSE

        INTERNAL STATIC METHOD BeginNestedOperation(area AS DBFVFP, participants AS IRdd[]) AS DbcWriteTransactionScope
            VAR transaction := GetCurrentTransaction(FALSE)
            IF transaction == NULL .OR. transaction:Depth == 0
                RETURN NULL
            ENDIF
            RETURN transaction:BeginNestedOperation(area, participants)

        PRIVATE STATIC METHOD GetCurrentTransaction(create AS LOGIC) AS DbcSessionTransaction
            VAR session := RuntimeState.DataSession
            IF session == NULL
                RETURN NULL
            ENDIF
            BEGIN LOCK _sync
                IF _sessions:TryGetValue(session, OUT VAR transaction)
                    RETURN transaction
                ENDIF
                IF create
                    transaction := DbcSessionTransaction{session}
                    _sessions:Add(session, transaction)
                    RETURN transaction
                ENDIF
            END LOCK
            RETURN NULL

        INTERNAL STATIC METHOD Remove(session AS DataSession, transaction AS DbcSessionTransaction) AS VOID
            BEGIN LOCK _sync
                IF _sessions:TryGetValue(session, OUT VAR current) .AND. Object.ReferenceEquals(current, transaction)
                    _sessions:Remove(session)
                ENDIF
            END LOCK
            RETURN
    END CLASS

    /// <summary>Hidden bridge used by the VFP command preprocessor and runtime.</summary>
    [System.ComponentModel.EditorBrowsable(System.ComponentModel.EditorBrowsableState.Never)];
    PUBLIC STATIC CLASS DbcTransactionCommands
        PUBLIC STATIC METHOD BeginTransaction() AS VOID
            DbcSessionTransactionManager.BeginTransaction()
            RETURN

        PUBLIC STATIC METHOD EndTransaction() AS VOID
            DbcSessionTransactionManager.EndTransaction()
            RETURN

        PUBLIC STATIC METHOD RollbackTransaction() AS VOID
            DbcSessionTransactionManager.RollbackTransaction()
            RETURN

        PUBLIC STATIC METHOD TransactionLevel() AS LONG
            RETURN DbcSessionTransactionManager.TransactionLevel()

        PUBLIC STATIC METHOD EnsureStructuralChangeAllowed() AS VOID
            DbcSessionTransactionManager.EnsureStructuralChangeAllowed()
            RETURN
    END CLASS

    INTERNAL SEALED CLASS DbcSessionTransaction IMPLEMENTS IFileMutationObserver
        INTERNAL PROPERTY Depth AS LONG AUTO
        PRIVATE _session AS DataSession
        PRIVATE _coordinator AS DbcWriteTransaction
        PRIVATE _areaRegistrations AS Dictionary<DBFVFP,List<IDisposable>>
        PRIVATE _streamAreas AS Dictionary<FileStream,DBFVFP>
        PRIVATE _scopeStack AS List<DbcWriteTransactionScope>
        PRIVATE _modifiedRecords AS Dictionary<DBFVFP,HashSet<DWORD>>
        PRIVATE _acquiredLocks AS Dictionary<DBFVFP,HashSet<DWORD>>
        PRIVATE _deferredCloseAreas AS HashSet<DBFVFP>
        PRIVATE _databasePath AS STRING

        INTERNAL CONSTRUCTOR(session AS DataSession)
            SELF:_session := session
            SELF:_coordinator := DbcWriteTransaction{}
            SELF:_areaRegistrations := Dictionary<DBFVFP,List<IDisposable>>{}
            SELF:_streamAreas := Dictionary<FileStream,DBFVFP>{}
            SELF:_scopeStack := List<DbcWriteTransactionScope>{}
            SELF:_modifiedRecords := Dictionary<DBFVFP,HashSet<DWORD>>{}
            SELF:_acquiredLocks := Dictionary<DBFVFP,HashSet<DWORD>>{}
            SELF:_deferredCloseAreas := HashSet<DBFVFP>{}
            RETURN

        INTERNAL METHOD BeginTransaction() AS VOID
            IF SELF:Depth >= 5
                THROW InvalidOperationException{"Transactions can be nested only five levels deep."}
            ENDIF
            IF SELF:Depth == 0
                FOREACH VAR areaNumber IN SELF:_session:OpenAliases:Values
                    VAR rdd := SELF:_session:GetRDD(areaNumber)
                    IF rdd IS DBFVFP VAR area .AND. !String.IsNullOrWhiteSpace(area:DbcName)
                        IF !area:Flush()
                            THROW IOException{"Could not flush a DBC workarea before beginning the transaction."}
                        ENDIF
                        SELF:RegisterArea(area)
                    ENDIF
                NEXT
            ELSE
                SELF:FlushRegisteredAreas()
                IF SELF:_scopeStack:Count > 0
                    SELF:_scopeStack:Add(SELF:_scopeStack[0]:BeginNested())
                ENDIF
            ENDIF
            SELF:Depth++
            RETURN

        INTERNAL METHOD EndTransaction() AS VOID
            IF SELF:Depth == 0
                THROW InvalidOperationException{"There is no active transaction in this data session."}
            ENDIF
            SELF:FlushRegisteredAreas()
            IF SELF:Depth == 1
                TRY
                    IF SELF:_scopeStack:Count > 0
                        SELF:_scopeStack[0]:Commit()
                    ENDIF
                FINALLY
                    SELF:FinishTransaction()
                END TRY
            ELSE
                IF SELF:_scopeStack:Count > 0
                    VAR scope := SELF:_scopeStack[SELF:_scopeStack:Count - 1]
                    scope:Commit()
                    SELF:_scopeStack:RemoveAt(SELF:_scopeStack:Count - 1)
                ENDIF
                SELF:Depth--
            ENDIF
            RETURN

        INTERNAL METHOD RollbackTransaction() AS VOID
            IF SELF:Depth == 0
                THROW InvalidOperationException{"There is no active transaction in this data session."}
            ENDIF
            SELF:FlushRegisteredAreas()
            IF SELF:Depth == 1
                TRY
                    IF SELF:_scopeStack:Count > 0
                        SELF:_scopeStack[0]:Rollback()
                    ENDIF
                FINALLY
                    SELF:FinishTransaction()
                END TRY
            ELSE
                IF SELF:_scopeStack:Count > 0
                    VAR scope := SELF:_scopeStack[SELF:_scopeStack:Count - 1]
                    scope:Rollback()
                    SELF:_scopeStack:RemoveAt(SELF:_scopeStack:Count - 1)
                    SELF:RefreshAreaStreams()
                ENDIF
                SELF:Depth--
            ENDIF
            RETURN

        INTERNAL METHOD AreaOpened(area AS DBFVFP) AS VOID
            IF SELF:Depth > 0
                SELF:RegisterArea(area)
            ENDIF
            RETURN

        INTERNAL METHOD AreaClosing(area AS DBFVFP) AS VOID
            // Closing a DBC workarea during a transaction would otherwise detach
            // its streams while the journal still needs them for rollback.
            IF SELF:Depth > 0 .AND. !String.IsNullOrWhiteSpace(area:DbcName)
                SELF:RollbackAll()
            ELSE
                SELF:UnregisterArea(area)
            ENDIF
            RETURN

        INTERNAL METHOD RefreshAreaStreams() AS VOID
            IF SELF:Depth > 0
                FOREACH VAR registeredArea IN SELF:_areaRegistrations:Keys:ToArray()
                    SELF:UnregisterArea(registeredArea)
                    SELF:RegisterArea(registeredArea)
                NEXT
            ENDIF
            RETURN

        INTERNAL METHOD DeferAreaClose(area AS DBFVFP) AS LOGIC
            IF SELF:Depth > 0 .AND. SELF:_scopeStack:Count > 0 .AND. SELF:_scopeStack[0]:ContainsArea(area)
                SELF:_deferredCloseAreas:Add(area)
                RETURN TRUE
            ENDIF
            RETURN FALSE

        PRIVATE METHOD RegisterArea(area AS DBFVFP) AS VOID
            IF String.IsNullOrWhiteSpace(area:DbcName) .OR. SELF:_areaRegistrations:ContainsKey(area)
                RETURN
            ENDIF
            VAR streams := SELF:_coordinator:CollectParticipantStreams({area})
            VAR registrations := List<IDisposable>{}
            TRY
                FOREACH VAR entry IN streams
                    IF !SELF:_streamAreas:ContainsKey(entry:Value)
                        registrations:Add(FileMutationRegistry.RegisterStream(entry:Value, SELF))
                        SELF:_streamAreas:Add(entry:Value, area)
                    ENDIF
                NEXT
                SELF:_areaRegistrations:Add(area, registrations)
            CATCH
                FOREACH VAR registration IN registrations
                    registration:Dispose()
                NEXT
                FOREACH VAR entry IN streams
                    IF SELF:_streamAreas:TryGetValue(entry:Value, OUT VAR owner) .AND. Object.ReferenceEquals(owner, area)
                        SELF:_streamAreas:Remove(entry:Value)
                    ENDIF
                NEXT
                THROW
            END TRY
            RETURN

        PRIVATE METHOD UnregisterArea(area AS DBFVFP) AS VOID
            IF SELF:_areaRegistrations:TryGetValue(area, OUT VAR registrations)
                FOREACH VAR registration IN registrations
                    registration:Dispose()
                NEXT
                SELF:_areaRegistrations:Remove(area)
                FOREACH VAR stream IN SELF:_streamAreas:Keys:ToArray()
                    IF Object.ReferenceEquals(SELF:_streamAreas[stream], area)
                        SELF:_streamAreas:Remove(stream)
                    ENDIF
                NEXT
            ENDIF
            RETURN

        PRIVATE METHOD GetDatabasePath(area AS DBFVFP) AS STRING
            IF String.IsNullOrWhiteSpace(area:DbcName)
                THROW InvalidOperationException{"Transactions require a DBC-backed table."}
            ENDIF
            RETURN Path.GetFullPath(area:DbcName)

        PRIVATE METHOD EnsureScope(area AS DBFVFP) AS DbcWriteTransactionScope
            IF SELF:Depth == 0
                THROW InvalidOperationException{"There is no active transaction in this data session."}
            ENDIF
            VAR databasePath := SELF:GetDatabasePath(area)
            IF SELF:_scopeStack:Count == 0
                VAR root := SELF:_coordinator:BeginExplicit(databasePath, area)
                SELF:_databasePath := databasePath
                SELF:_scopeStack:Add(root)
                FOR LOCAL level := 2 AS LONG TO SELF:Depth
                    SELF:_scopeStack:Add(root:BeginNested())
                NEXT
            ELSE
                IF !String.Equals(SELF:_databasePath, databasePath, StringComparison.OrdinalIgnoreCase)
                    THROW InvalidOperationException{"A transaction cannot write to tables from more than one DBC."}
                ENDIF
                SELF:_scopeStack[0]:EnlistArea(area)
            ENDIF
            RETURN SELF:_scopeStack[0]

        INTERNAL METHOD BeginNestedOperation(area AS DBFVFP, participants AS IRdd[]) AS DbcWriteTransactionScope
            VAR root := SELF:EnsureScope(area)
            IF participants != NULL
                FOREACH VAR participant IN participants
                    root:EnlistArea(participant)
                NEXT
            ENDIF
            RETURN root:BeginNested()

        PUBLIC METHOD BeforeWrite(path AS STRING, stream AS FileStream, position AS INT64, count AS LONG) AS VOID
            IF SELF:Depth == 0 .OR. count <= 0
                RETURN
            ENDIF
            IF !SELF:_streamAreas:TryGetValue(stream, OUT VAR area)
                RETURN
            ENDIF
            TRY
                VAR root := SELF:EnsureScope(area)
                root:BeforeWrite(path, stream, position, count)
            CATCH ex AS Exception
                area:_dbfError(ex, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBFVFP.Transaction", FALSE)
                THROW
            END TRY
            RETURN

        PUBLIC METHOD BeforeSetLength(path AS STRING, stream AS FileStream, newLength AS INT64) AS VOID
            IF SELF:Depth == 0
                RETURN
            ENDIF
            IF !SELF:_streamAreas:TryGetValue(stream, OUT VAR area)
                RETURN
            ENDIF
            TRY
                VAR root := SELF:EnsureScope(area)
                root:BeforeSetLength(path, stream, newLength)
            CATCH ex AS Exception
                area:_dbfError(ex, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBFVFP.Transaction", FALSE)
                THROW
            END TRY
            RETURN

        INTERNAL METHOD MarkRecordModified(area AS DBFVFP, recordNumber AS DWORD) AS VOID
            IF SELF:Depth == 0 .OR. !SELF:_areaRegistrations:ContainsKey(area)
                RETURN
            ENDIF
            IF !SELF:_modifiedRecords:TryGetValue(area, OUT VAR records)
                records := HashSet<DWORD>{}
                SELF:_modifiedRecords:Add(area, records)
            ENDIF
            records:Add(recordNumber)
            RETURN

        INTERNAL METHOD RecordLocked(area AS DBFVFP, recordNumber AS DWORD) AS VOID
            IF SELF:Depth == 0
                RETURN
            ENDIF
            IF !SELF:_acquiredLocks:TryGetValue(area, OUT VAR records)
                records := HashSet<DWORD>{}
                SELF:_acquiredLocks:Add(area, records)
            ENDIF
            records:Add(recordNumber)
            RETURN

        INTERNAL METHOD ShouldRetainRecordLock(area AS DBFVFP, recordNumber AS DWORD) AS LOGIC
            RETURN SELF:Depth > 0 .AND. SELF:_modifiedRecords:TryGetValue(area, OUT VAR records) .AND. records:Contains(recordNumber)

        INTERNAL METHOD CanWriteToArea(area AS DBFVFP) AS LOGIC
            IF SELF:Depth == 0 .OR. String.IsNullOrWhiteSpace(area:DbcName)
                RETURN TRUE
            ENDIF
            VAR databasePath := Path.GetFullPath(area:DbcName)
            IF String.IsNullOrWhiteSpace(SELF:_databasePath)
                SELF:_databasePath := databasePath
                RETURN TRUE
            ENDIF
            RETURN String.Equals(SELF:_databasePath, databasePath, StringComparison.OrdinalIgnoreCase)

        PRIVATE METHOD FlushRegisteredAreas() AS VOID
            FOREACH VAR area IN SELF:_areaRegistrations:Keys:ToArray()
                IF !area:Flush()
                    THROW IOException{"Could not flush a DBC workarea at a transaction boundary."}
                ENDIF
            NEXT
            RETURN

        PRIVATE METHOD FinishTransaction() AS VOID
            VAR modifiedLocks := List<KeyValuePair<DBFVFP,DWORD>>{}
            VAR deferredCloseAreas := SELF:_deferredCloseAreas:ToArray()
            FOREACH VAR entry IN SELF:_modifiedRecords
                IF SELF:_acquiredLocks:TryGetValue(entry:Key, OUT VAR acquired)
                    FOREACH VAR recordNumber IN entry:Value
                        IF acquired:Contains(recordNumber)
                            modifiedLocks:Add(KeyValuePair<DBFVFP,DWORD>{entry:Key, recordNumber})
                        ENDIF
                    NEXT
                ENDIF
            NEXT
            SELF:Depth := 0
            SELF:_scopeStack:Clear()
            SELF:_databasePath := String.Empty
            FOREACH VAR area IN SELF:_areaRegistrations:Keys:ToArray()
                SELF:UnregisterArea(area)
            NEXT
            DbcSessionTransactionManager.Remove(SELF:_session, SELF)
            SELF:_modifiedRecords:Clear()
            SELF:_acquiredLocks:Clear()
            SELF:_deferredCloseAreas:Clear()
            FOREACH VAR item IN modifiedLocks
                item:Key:UnLock(item:Value)
            NEXT
            FOREACH VAR area IN deferredCloseAreas
                IF !SELF:_session:CloseArea(area:Area)
                    RuntimeState.LastRddError := Error{"Could not close a DBC workarea deferred by an active transaction."}
                ENDIF
            NEXT
            RETURN

        PRIVATE METHOD RollbackAll() AS VOID
            SELF:FlushRegisteredAreas()
            TRY
                IF SELF:_scopeStack:Count > 0
                    SELF:_scopeStack[0]:Abort()
                ENDIF
            FINALLY
                SELF:FinishTransaction()
            END TRY
            RETURN
    END CLASS

END NAMESPACE
