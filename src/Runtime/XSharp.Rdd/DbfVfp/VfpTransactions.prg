//
// Copyright (c) B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.RDD.Enums
USING XSharp.RDD.CDX
USING XSharp.RDD.Support
USING System.IO
USING Microsoft.Win32.SafeHandles
USING System.Collections.Generic
USING System.Diagnostics
USING System.Linq
USING STATIC XSharp.Conversions

BEGIN NAMESPACE XSharp.RDD
PARTIAL CLASS DBFVFP IMPLEMENTS ISchemaStorage
    PRIVATE METHOD PersistCursorFiles() AS VOID
        SELF:RequireFileStream()
        FOREACH VAR bag IN SELF:_indexList:Bags
            IF !bag:IsPersistent
                bag:RequireFileStream()
            ENDIF
        NEXT
        RETURN

    PUBLIC METHOD SchemaStreams() AS List<FileStream>
        IF !SELF:Flush()
            THROW IOException{"Cannot flush schema files " + SELF:FullPath}
        ENDIF
        VAR streams := List<FileStream>{}
        streams:Add(SELF:RequireFileStream())
        IF SELF:Memo IS FPTMemo VAR memo .AND. memo:IsOpen
            streams:Add(memo:_oStream)
        ENDIF
        FOREACH VAR bag IN SELF:_indexList:Bags
            IF bag:Structural
                streams:Add(bag:RequireFileStream())
            ENDIF
        NEXT
        RETURN streams

    PRIVATE _publicationGeneration AS INT64
    PRIVATE _publicationStream AS FileStream
    PRIVATE _publicationHandle AS SafeFileHandle

    INTERNAL PROPERTY PublicationHandle AS SafeFileHandle
        GET
            VAR dbfFile := SELF:Stream:FileStream
            IF !Object.ReferenceEquals(SELF:_publicationStream, dbfFile)
                SELF:_publicationHandle := dbfFile:SafeFileHandle
                SELF:_publicationStream := dbfFile
            ENDIF
            RETURN SELF:_publicationHandle
        END GET
    END PROPERTY

    PUBLIC PROPERTY AutoEnlist AS LOGIC GET SELF:IsDbcTable
    PUBLIC PROPERTY IsTemporaryCursor AS LOGIC GET SELF:DeleteOnClose
    PUBLIC PROPERTY IsTransactable   AS LOGIC GET SELF:IsDbcTable .OR. DbTransactionManager.IsPathTransactable(SELF:FullPath)
    INTERNAL OVERRIDE PROPERTY IsParticipatingInTransaction AS LOGIC GET DbTransactionManager.CurrentLevel > 0 .AND. SELF:IsTransactable

    PRIVATE METHOD TryEnterOperation(guard OUT IDisposable, transaction := NULL AS DbTransactionSession) AS LOGIC
        transaction ??= DbTransactionManager.CurrentSession
        TRY
            guard := transaction?:BeginRddOperation()
            RETURN TRUE
        CATCH failure AS Exception
            guard := NULL
            SELF:_dbfError(failure, 1593u, Gencode.EG_UNSUPPORTED, DbStatementReads.RequiresReadErrors(RuntimeState.DataSession))
            RETURN FALSE
        END TRY

    PRIVATE METHOD TryOpenPublicationAccess(lease OUT DbPublicationAccess, synchronous := TRUE AS LOGIC) AS LOGIC
        VAR transaction := DbTransactionManager.CurrentSession
        IF transaction == NULL
            RETURN SELF:TryAcquirePublication(OUT lease, synchronous)
        ENDIF
        lease := DbPublicationAccess{}
        IF SELF:CheckRecoveryPending(transaction) .OR. !SELF:TryEnterOperation(OUT VAR guard, transaction)
            RETURN FALSE
        ENDIF
        IF guard == NULL
            RETURN SELF:TryAcquirePublication(OUT lease, synchronous)
        ENDIF
        TRY
            IF !SELF:TryAcquirePublication(OUT lease, synchronous)
                RETURN FALSE
            ENDIF
            // The session may roll back as soon as the last publication lease is released.
            lease:Operation := guard
            guard := NULL
            RETURN TRUE
        FINALLY
            guard?:Dispose()
        END TRY

    PRIVATE METHOD TryAcquirePublication(lease OUT DbPublicationAccess, synchronous AS LOGIC) AS LOGIC
        lease := DbPublicationAccess{}
        IF !SELF:IsOpen .OR. String.IsNullOrEmpty(SELF:FullPath)
            RETURN TRUE
        ENDIF
        VAR gate := SELF:PublicationGate
        VAR session := RuntimeState.DataSession
        // SQL loops can interpret a failed navigation as an empty result or retry the same row.
        TRY
            IF !gate:Enter(session, OUT lease, SELF, synchronous)
                SELF:_dbfError(NULL, Subcodes.ERDD_WRITE_LOCK, Gencode.EG_LOCK_ERROR, ;
                    "Transaction publication in progress", DbStatementReads.RequiresReadErrors(session))
                RETURN FALSE
            ENDIF
        CATCH failure AS Exception WHEN failure IS IOException .OR. failure IS UnauthorizedAccessException .OR. failure IS InvalidDataException
            SELF:_dbfError(failure, Subcodes.ERDD_READ, Gencode.EG_READ, DbStatementReads.RequiresReadErrors(session))
            RETURN FALSE
        CATCH failure AS System.ComponentModel.Win32Exception
            SELF:_dbfError(failure, Subcodes.ERDD_READ, Gencode.EG_READ, DbStatementReads.RequiresReadErrors(session))
            RETURN FALSE
        END TRY
        IF SELF:_publicationGeneration != gate:Generation
            SELF:_publicationGeneration := gate:Generation
            IF !SELF:_Hot
                DbReadMetrics.Count(6) // publication invalidation
                SELF:_BufferValid := FALSE
                SELF:_InvalidateInputBuffer()
            ENDIF
        ENDIF
        RETURN TRUE

    INTERNAL OVERRIDE METHOD GetActiveTxnTable(createIfMissing AS LOGIC) AS DbfTransactionTable
        VAR session := DbTransactionManager.CurrentSession
        IF session == NULL .OR. session:Level == 0 .OR. !SELF:IsTransactable
            RETURN NULL
        ENDIF
        IF session:TryGetParticipant(SELF:FullPath, OUT VAR existing) .AND. existing IS DbfTransactionTable VAR table
            IF table:IsCommitting
                RETURN NULL
            ENDIF
            RETURN table
        ENDIF
        IF !createIfMissing
            RETURN NULL
        ENDIF
        // Commit captures before-images from the physical DBF.
        SELF:PersistCursorFiles()
        VAR created := DbfVfpTransactionTable{RuntimeState.DataSession, SELF:FullPath, SELF:DeleteOnClose}
        session:RegisterParticipant(created)
        RETURN created

    PRIVATE _vfpFileStart AS INT64
    PRIVATE _explicitHeader AS LOGIC
    PRIVATE _initialHeader AS LOGIC
    PROTECTED OVERRIDE PROPERTY _FileLockStart AS INT64 GET SELF:_vfpFileStart

    PRIVATE METHOD InitializeVfpLocks() AS VOID
        VAR extended := SELF:_Header:Version:IsVfp() .OR. SELF:_Header:TableFlags:HasFlag(DBFTableFlags.HasStructuralCDX)
        SELF:_vfpFileStart := SELF:_lockScheme:InitializeVfp(extended, SELF:_HeaderLength, SELF:_RecordLength)
        RETURN

    PUBLIC PROPERTY HasExplicitHeaderLock AS LOGIC GET SELF:_explicitHeader

    PUBLIC METHOD SetExplicitHeaderLock(acquire AS LOGIC) AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        IF !SELF:Shared .OR. SELF:_fLocked .OR. SELF:_explicitHeader == acquire
            RETURN TRUE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(!acquire)
        IF acquire
            // Another alias owns the physical byte until the transaction ends.
            IF txn != NULL .AND. (txn:HasFileLock .OR. (txn:HasHeaderLock .AND. !txn:OwnsHeaderLock(SELF)))
                RETURN TRUE
            ENDIF
            IF !SELF:_HasRetainedHeaderLock() .AND. !SELF:_AcquireHeaderLock()
                SELF:_dbfError(Subcodes.ERDD_WRITE_LOCK, Gencode.EG_LOCK_ERROR, "RLOCK", FALSE)
                RETURN FALSE
            ENDIF
        ELSEIF txn != NULL
            txn:AdoptHeaderLock(SELF)
        ELSEIF !SELF:_oStream:SafeUnlock(SELF:_lockScheme:Offset, 1)
            SELF:_dbfError(Subcodes.ERDD_WRITE_UNLOCK, Gencode.EG_LOCK_ERROR, "UNLOCK", FALSE)
            RETURN FALSE
        ENDIF
        SELF:_explicitHeader := acquire
        RETURN TRUE

    OVERRIDE METHOD UnLock(record AS OBJECT) AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        IF SELF:Shared .AND. (SELF:_explicitHeader .OR. SELF:_Locks:Count != 0)
            LOCAL number AS DWORD
            TRY
                number := Convert.ToUInt32(record)
            CATCH
                // Let the base RDD report invalid record identifiers.
                RETURN SUPER:UnLock(record)
            END TRY
            IF number == 0 .AND. SELF:_explicitHeader .AND. !SELF:SetExplicitHeaderLock(FALSE)
                RETURN FALSE
            ENDIF
            // A parked alias can close during finalization, after staging has ended.
            IF SELF:_Locks:Count != 0 .AND. SELF:IsParticipatingInTransaction
                VAR txn := SELF:GetActiveTxnTable(TRUE)
                IF txn != NULL .AND. !txn:HasFileLock
                    IF number == 0
                        FOREACH VAR held IN SELF:_Locks
                            txn:AdoptRecordLock(SELF, held)
                        NEXT
                    ELSEIF SELF:_Locks:Contains(number)
                        txn:AdoptRecordLock(SELF, number)
                    ENDIF
                ENDIF
            ENDIF
        ENDIF
        RETURN SUPER:UnLock(record)

    OVERRIDE METHOD Lock(info REF DbLockInfo) AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        IF SELF:_fLocked
            info:Result := TRUE
            RETURN TRUE
        ENDIF
        IF info:Method == DbLockInfo.LockMethod.File .AND. SELF:_explicitHeader
            IF !SELF:SetExplicitHeaderLock(FALSE)
                info:Result := FALSE
                RETURN FALSE
            ENDIF
        ENDIF
        RETURN SUPER:Lock(REF info)

    PRIVATE _initialRecordLocks AS HashSet<DWORD>
    PRIVATE _initialFileLock AS LOGIC

    INTERNAL OVERRIDE METHOD KeepRecordLock(recordNumber AS DWORD, committed AS LOGIC) AS LOGIC
        RETURN SELF:_Locks:Contains(recordNumber) .AND. (committed .OR. ;
            (SELF:_initialRecordLocks != NULL .AND. SELF:_initialRecordLocks:Contains(recordNumber)))

    PUBLIC METHOD FlushPendingTransactionRecord() AS LOGIC
        IF DbTransactionManager.CurrentLevel == 0 .AND. SELF:Shared
            SELF:_initialHeader := SELF:_explicitHeader
            SELF:_initialFileLock := SELF:_fLocked
            SELF:_initialRecordLocks := IIF(SELF:_Locks:Count == 0, NULL, HashSet<DWORD>{SELF:_Locks})
        ENDIF
        // Cold aliases have no work and must not contend with a related publisher.
        IF !SELF:_Hot
            RETURN TRUE
        ENDIF
        USING VAR lease := SELF:PublicationGate:OpenAccess(RuntimeState.DataSession, SELF:FullPath, TRUE, SELF)
        RETURN SELF:GoCold()

    PUBLIC METHOD DiscardPendingTransactionRecord() AS VOID
        SELF:_Hot := FALSE
        SELF:_NewRecord := FALSE
        SELF:_BufferValid := FALSE
        RETURN

    PUBLIC METHOD RefreshAfterTransactionChange() AS VOID
        IF DbTransactionManager.CurrentLevel == 0
            IF SELF:_fLocked .AND. !SELF:_initialFileLock .AND. DbTransactionManager.LastOutcome == DbTransactionOutcome.RolledBack
                IF !SELF:ReleaseFileProtection()
                    THROW System.IO.IOException{"Could not release file lock on " + SELF:FullPath}
                ENDIF
                SELF:_fLocked := FALSE
            ENDIF
            IF SELF:_explicitHeader .AND. !SELF:_initialHeader .AND. DbTransactionManager.LastOutcome == DbTransactionOutcome.RolledBack
                IF !SELF:SetExplicitHeaderLock(FALSE)
                    THROW IOException{"Could not release header lock on " + SELF:FullPath}
                ENDIF
            ENDIF
            SELF:_initialHeader := FALSE
            SELF:_initialRecordLocks := NULL
            SELF:_initialFileLock := FALSE
        ENDIF
        // Another publisher can reserve the table between completion and refresh.
        USING VAR lease := SELF:PublicationGate:OpenAccess(RuntimeState.DataSession, SELF:FullPath, TRUE, SELF)
        SELF:_InvalidateInputBuffer()
        SELF:_BufferValid := FALSE
        SELF:_RecCount := SELF:_calculateRecCount()
        IF SELF:_RecNo > SELF:_RecCount
            SELF:_RecNo := SELF:_RecCount + 1
            SELF:_SetEOF(TRUE)
            SELF:_SetBOF(SELF:_RecCount == 0)
            SELF:_isValid := FALSE
        ENDIF
        FOREACH VAR bag IN SELF:_indexList:Bags
            bag:RefreshAfterTransactionChange()
        NEXT
        RETURN

    PRIVATE METHOD HasOtherOpenAreaForSamePath(writable := FALSE AS LOGIC) AS LOGIC
        VAR session := RuntimeState.DataSession
        IF session == NULL
            RETURN FALSE
        ENDIF
        VAR targetPath := SELF:FullPath
        FOREACH VAR areaNo IN session:OpenAliases:Values
            VAR item := session:GetRDD(areaNo)
            IF !Object.ReferenceEquals(item, SELF) .AND. item IS DBFVFP VAR other .AND. other:IsOpen .AND. (!writable .OR. !other:ReadOnly) .AND. ;
               String.Equals(other:FullPath, targetPath, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    INTERNAL OVERRIDE METHOD _CloseDirect() AS LOGIC
        // A detached alias misses the session refresh. Never flush staged EOF or pages.
        SELF:_RecCount := SELF:GetCommittedRecordCount()
        FOREACH VAR bag IN SELF:_indexList:Bags
            bag:DiscardTransactionPages()
        NEXT
        RETURN SUPER:Close()

    INTERNAL METHOD _CaptureReplaySnapshot() AS VfpReplayRecordSnapshot
        VAR snap := VfpReplayRecordSnapshot{}
        snap:RecNo := SELF:_RecNo
        snap:BufferValid := SELF:_BufferValid
        snap:EoF := SELF:EoF
        snap:BoF := SELF:BoF
        snap:Deleted := SELF:_Deleted
        snap:RecordBuffer := (BYTE[])SELF:_RecordBuffer:Clone()
        RETURN snap

    INTERNAL METHOD _RestoreRecordBufferAfterReplay(snap AS VfpReplayRecordSnapshot) AS VOID
        IF snap == NULL
            RETURN
        ENDIF
        SELF:_RecNo := snap:RecNo
        Array.Copy(snap:RecordBuffer, SELF:_RecordBuffer, SELF:_RecordLength)
        SELF:_BufferValid := snap:BufferValid
        SELF:_SetEOF(snap:EoF)
        SELF:_SetBOF(snap:BoF)
        SELF:_Deleted := snap:Deleted
        IF SELF:_NullColumn != NULL
            SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
        ENDIF
        RETURN

    // VFP preserves the original sharing mode when reopening a staged table.
    // Keep the parked handle and its protection across an exclusive request.
    PRIVATE METHOD TryReopenTransactionTable(info AS DbOpenInfo, reopened OUT LOGIC) AS LOGIC
        reopened := FALSE
        VAR session := DbTransactionManager.CurrentSession
        IF session == NULL .OR. session:Level == 0
            RETURN FALSE
        ENDIF
        VAR path := info:FullName
        IF String.IsNullOrEmpty(System.IO.Path.GetExtension(path))
            path := System.IO.Path.ChangeExtension(path, _Extension)
        ENDIF
        IF !session:TryGetParticipant(path, OUT VAR participant) .OR. !(participant IS DbfVfpTransactionTable VAR txn)
            RETURN FALSE
        ENDIF
        VAR owner := (DBFVFP)txn:TakeParkedOwner(info:Shared)
        IF owner == NULL
            IF info:Shared
                RETURN FALSE
            ENDIF
        ELSE
            IF owner:ReadOnly == info:ReadOnly .AND. !txn:HasRebuiltIndexes .AND. ;
                    (!owner:Shared .OR. !owner:HasOtherOpenAreaForSamePath())
                VAR oldAlias := owner:Alias
                owner:Alias := info:Alias
                IF RuntimeState.DataSession:SetArea(info:Workarea, owner)
                    owner:OpenInfo:Alias := info:Alias
                    owner:OpenInfo:Workarea := info:Workarea
                    owner:ClearFilter()
                    owner:ClearScope()
                    owner:ClearRel()
                    owner:_indexList:CurrentOrder := NULL
                    owner:RefreshAfterTransactionChange()
                    reopened := owner:GoTop()
                    RETURN TRUE
                ENDIF
                owner:Alias := oldAlias
            ENDIF
            txn:ParkDetachedOwner(owner)
        ENDIF
        SELF:_dbfError(ERDD.SHARED, Gencode.EG_SHARED)
        RETURN TRUE

    OVERRIDE METHOD Close() AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        IF SELF:IsRiLookup
            RETURN SUPER:Close()
        ENDIF
        LOCAL lOk AS LOGIC
        // This method deletes the temporary file after the file is closed
        LOCAL cFileName := SELF:_FileName AS STRING
        LOCAL cMemoName := "" AS STRING

        IF SELF:DeleteOnClose .AND. (SELF:HasCursorReaders .OR. SELF:HasOtherOpenAreaForSamePath())
            lOk := SUPER:Close()
            IF lOk
                SELF:DeleteOnClose := SELF IS DBFVFPSQL
            ENDIF
            RETURN lOk
        ENDIF
        IF SELF:DeleteOnClose
            VAR session := DbTransactionManager.CurrentSession
            IF session != NULL
                IF session:TryGetParticipant(cFileName, OUT VAR part)
                    part:DiscardOnClose()
                    session:RemoveParticipant(cFileName)
                ENDIF
                session:UnmarkPathTransactable(cFileName)
            ENDIF
        ELSE
            IF SELF:IsParticipatingInTransaction .AND. !SELF:GoCold()
                RETURN FALSE
            ENDIF
            VAR txn := SELF:GetActiveTxnTable(FALSE)
            IF txn != NULL
                IF txn:OwnsAnyLock(SELF) .OR. !SELF:HasOtherOpenAreaForSamePath(TRUE)
                    txn:ParkDetachedOwner(SELF)
                    RETURN TRUE
                ENDIF
                RETURN SUPER:Close()
            ENDIF
        ENDIF

        IF SELF:DeleteOnClose .AND. SELF:_Memo IS AbstractMemo VAR memo .AND. memo:IsOpen
            cMemoName := memo:FileName
        ENDIF
        VAR hasFile := SELF:Stream != NULL .AND. SELF:Stream:IsPersistent
        LOCAL index := NULL AS CdxOrderBag
        VAR detached := SELF:_indexList:DetachedStructural
        IF SELF:DeleteOnClose
            index := SELF:_indexList:Bags:Find({bag => bag:Structural})
        ENDIF
        lOk := SUPER:Close()
        IF lOk .and. SELF:DeleteOnClose
            SELF:DeleteOnClose := SELF IS DBFVFPSQL
            IF hasFile .AND. File(cFileName)
                FErase(FPathName())
            ENDIF
            IF ! String.IsNullOrEmpty(cMemoName) .AND. File(cMemoName)
                FErase(FPathName())
            ENDIF
            IF IIF(index != NULL, index:ClosedFile, detached)
                cFileName := System.IO.Path.ChangeExtension(cFileName, "cdx")
                IF File(cFileName)
                    FErase(FPathName())
                ENDIF
            ENDIF
        ELSEIF lOk
            DbTransactionManager.CurrentSession?:OnWorkareaClosed(cFileName, SELF)
        ENDIF
        RETURN lOk

    // The base getter caches the calculated count. Never cache a contention result.
    OVERRIDE PROPERTY RecCount AS DWORD
        GET
            IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
                RETURN 0
            ENDIF
            USING VAR lease := operation
            RETURN SUPER:RecCount
        END GET
    END PROPERTY

    OVERRIDE PROPERTY Deleted AS LOGIC
        GET
            IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
                RETURN FALSE
            ENDIF
            USING VAR lease := operation
            SELF:ForceRel()
            RETURN SELF:_readRecord() .AND. !SELF:_EoF .AND. SELF:_Deleted
        END GET
    END PROPERTY

    OVERRIDE METHOD Skip(count AS INT) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:Skip(count)

    OVERRIDE METHOD GetRec() AS BYTE[]
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN NULL
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GetRec()

    OVERRIDE METHOD GetValueLength(position AS LONG) AS LONG
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN 0
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GetValueLength(position)

    OVERRIDE PROTECTED METHOD _calculateRecCount() AS DWORD
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN 0
        ENDIF
        USING VAR lease := operation
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:HasStagedRecCount
            RETURN txn:StagedRecCount
        ENDIF
        RETURN SUPER:_calculateRecCount()

    OVERRIDE PROTECTED METHOD _UpdateRecCount(nCount AS DWORD) AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(TRUE)
        IF txn != NULL
            IF !SELF:_CheckReadOnlyWrite()
                RETURN FALSE
            ENDIF
            txn:StageRecCount(nCount, SUPER:_calculateRecCount(), DbTransactionManager.CurrentLevel)
            SELF:_RecCount := nCount
            RETURN TRUE
        ENDIF
        // Refresh can cancel a pending append. Publish increases only after the row is written.
        VAR shrinking := nCount < SELF:_RecCount
        VAR updated := SUPER:_UpdateRecCount(nCount)
        IF updated .AND. shrinking .AND. SELF:_cursorStorage != NULL
            SELF:PublishCursorChange()
        ENDIF
        RETURN updated

    OVERRIDE PROTECTED METHOD _putEndOfFileMarker() AS LOGIC
        IF SELF:GetActiveTxnTable(FALSE) != NULL
            RETURN TRUE
        ENDIF
        RETURN SUPER:_putEndOfFileMarker()

    INTERNAL OVERRIDE METHOD IsLiveRecord(record AS DWORD) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_Hot .AND. SELF:_RecNo == record
            RETURN !SELF:_Deleted
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:TryGetRecord(record, OUT VAR staged)
            RETURN staged[0] != (BYTE)c'*'
        ENDIF
        RETURN SUPER:IsLiveRecord(record)

    OVERRIDE METHOD Recall() AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        RETURN SUPER:Recall()

    OVERRIDE METHOD PutRec(buffer AS BYTE[]) AS LOGIC
        // Raw pointers can refer to blocks scheduled for retirement.
        IF SELF:HasMemo .AND. SELF:RejectSharedCursorChange("DBFVFP.PutRec")
            RETURN FALSE
        ENDIF
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        RETURN SUPER:PutRec(buffer)

    OVERRIDE METHOD Flush() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:GetActiveTxnTable(FALSE) != NULL
            RETURN SELF:GoCold()
        ENDIF
        VAR ok := SUPER:Flush()
        IF ok .AND. SELF:Exclusive .AND. SELF:OpenInfo:CreateTemporary
            // A SELECT cursor can become read-only immediately after this flush.
            SELF:_wasChanged := FALSE
        ENDIF
        RETURN ok

    PRIVATE METHOD CheckRecoveryPending(transaction := NULL AS DbTransactionSession) AS LOGIC
        transaction ??= DbTransactionManager.CurrentSession
        IF transaction != NULL .AND. transaction:RecoveryPending
            SELF:_dbfError(NULL, 1593u, Gencode.EG_UNSUPPORTED, IIF(DbTransactionManager.DecisionPending, "Call DbTransactionManager.ResolvePendingCommit() before continuing.", "Transaction recovery requires ROLLBACK."), DbStatementReads.RequiresReadErrors(RuntimeState.DataSession))
            RETURN TRUE
        ENDIF
        RETURN FALSE

    OVERRIDE METHOD GoHot() AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        LOCAL ok := SUPER:GoHot() AS LOGIC
        IF ok .AND. SELF:Shared .AND. SELF:IsParticipatingInTransaction
            VAR txn := SELF:GetActiveTxnTable(TRUE)
            IF txn != NULL .AND. !SELF:_fLocked .AND. !txn:HasFileLock .AND. SELF:_Locks:Contains(SELF:RecNo)
                txn:AdoptRecordLock(SELF, SELF:RecNo)
            ENDIF
        ENDIF
        RETURN ok

    OVERRIDE PROTECTED METHOD _OnAppendLocked(newRecno AS DWORD, ownsRecordLock AS LOGIC) AS VOID
        IF SELF:Shared .AND. SELF:IsParticipatingInTransaction
            VAR txn := SELF:GetActiveTxnTable(TRUE)
            IF txn != NULL
                IF SELF:_HeaderLocked .AND. !SELF:_fLocked .AND. !txn:HasFileLock
                    txn:AdoptHeaderLock(SELF)
                ENDIF
                IF !txn:HasFileLock .AND. (ownsRecordLock .OR. SELF:_Locks:Contains(newRecno))
                    txn:AdoptRecordLock(SELF, newRecno)
                ENDIF
            ENDIF
        ENDIF
        RETURN

    OVERRIDE PROTECTED METHOD _HasRetainedRecordLock(recordNbr AS DWORD, borrow AS LOGIC) AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn == NULL .OR. (!txn:HasRecordLock(recordNbr) .AND. !txn:HasFileLock)
            RETURN FALSE
        ENDIF
        IF borrow
            txn:BorrowRecordLock(SELF, recordNbr)
        ENDIF
        RETURN TRUE

    OVERRIDE PROTECTED METHOD _lockFile() AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:ReclaimFileLock(SELF)
            RETURN TRUE
        ENDIF
        RETURN SUPER:_lockFile()

    OVERRIDE PROTECTED METHOD _unlockFile() AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(TRUE)
        IF txn == NULL
            RETURN SUPER:_unlockFile()
        ENDIF
        txn:RetainFileLock(SELF)
        RETURN TRUE

    OVERRIDE PROTECTED METHOD _HasRetainedHeaderLock() AS LOGIC
        IF SELF:Exclusive .AND. SELF:OpenInfo:CreateTemporary
            RETURN TRUE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        RETURN SELF:_fLocked .OR. SELF:_explicitHeader .OR. (txn != NULL .AND. (txn:HasHeaderLock .OR. txn:HasFileLock))

    OVERRIDE PROTECTED METHOD _AcquireHeaderLock() AS LOGIC
        RETURN SELF:_tryLock(SELF:_lockScheme:Offset, 1, FALSE)

    PRIVATE METHOD AppendWithTransactionCheckpoint(releaseLock AS LOGIC, supplied AS System.Predicate<INT>) AS LOGIC
        IF SELF:_restrictInsert != NULL .AND. SELF:_riInsertTrigger != VfpRiTrigger.Missing
            TRY
                FOREACH VAR relation IN SELF:_restrictInsert
                    SELF:CheckChildPolicy(relation, FALSE)
                NEXT
            CATCH ex AS Exception
                SELF:_ReportVfpWriteError(ex, "DBFVFP.Append")
                RETURN FALSE
            END TRY
        ENDIF
        IF !SELF:IsParticipatingInTransaction
            RETURN SELF:_AppendRecord(releaseLock, supplied)
        ENDIF
        IF !SELF:GoCold()
            RETURN FALSE
        ENDIF
        VAR transaction := SELF:GetActiveTxnTable(TRUE)
        VAR ownsScope := transaction:BeginOperation()
        VAR saved := SELF:_CaptureReplaySnapshot()
        LOCAL accepted := FALSE AS LOGIC
        TRY
            accepted := SELF:_AppendRecord(releaseLock, supplied) .AND. SELF:GoCold()
            RETURN accepted
        FINALLY
            IF ownsScope
                transaction:FinishOperation(accepted)
                IF !accepted
                    SELF:_Hot := FALSE
                    SELF:_NewRecord := FALSE
                    SELF:_RecCount := SELF:_calculateRecCount()
                    SELF:_RestoreRecordBufferAfterReplay(saved)
                ENDIF
            ENDIF
        END TRY

    PRIVATE METHOD TrackMemoChanges(allocated AS List<INT>, replaced := NULL AS HashSet<INT>) AS LOGIC
        IF allocated == NULL .AND. replaced == NULL
            RETURN FALSE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(TRUE)
        IF txn == NULL
            RETURN FALSE
        ENDIF
        VAR level := DbTransactionManager.CurrentLevel
        IF allocated != NULL
            FOREACH VAR block IN allocated
                txn:TrackAllocatedMemo(block, level)
            NEXT
        ENDIF
        IF replaced != NULL
            FOREACH VAR block IN replaced
                txn:TrackReplacedMemo(block, level)
            NEXT
        ENDIF
        RETURN TRUE

    PRIVATE METHOD PutStagedMemo(column AS DbfColumn, value AS OBJECT, fromFile := FALSE AS LOGIC) AS LOGIC
        IF !SELF:_CheckReadOnlyWrite()
            RETURN FALSE
        ENDIF
        SELF:ForceRel()
        IF !SELF:_readRecord()
            RETURN FALSE
        ENDIF
        IF !SELF:_Hot .AND. !SELF:GoHot()
            RETURN FALSE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(TRUE)
        VAR level := DbTransactionManager.CurrentLevel
        VAR oldValue := column:GetValue(SELF:_RecordBuffer)
        LOCAL newBlock := 0 AS INT
        LOCAL replacement := NULL AS OBJECT
        IF fromFile .OR. (value != NULL .AND. value != DBNull.Value)
            IF fromFile .OR. !(value IS STRING VAR text .AND. text:Length == 0)
                newBlock := SELF:WriteMemoBlock(column, value, fromFile)
                IF newBlock <= 0
                    RETURN FALSE
                ENDIF
            ENDIF
            replacement := newBlock
        ELSEIF !column:IsNullable .AND. SELF:_cursorStorage != NULL
            // A ten-byte pointer must be cleared explicitly on a non-nullable memo.
            replacement := 0
        ENDIF
        IF !column:PutValue(replacement, SELF:_RecordBuffer)
            IF newBlock > 0 .AND. SELF:_Memo IS FPTMemo VAR memo
                memo:DeleteBlock(newBlock)
            ENDIF
            RETURN FALSE
        ENDIF
        IF txn != NULL
            txn:TrackAllocatedMemo(newBlock, level)
            IF oldValue IS LONG VAR oldBlock
                txn:TrackReplacedMemo(oldBlock, level)
            ENDIF
        ELSEIF SELF:_cursorStorage != NULL
            SELF:_cursorMemos ??= List<ValueTuple<INT, INT>>{}
            SELF:_cursorMemos:Add(ValueTuple.Create(IIF(oldValue IS INT VAR previous, previous, 0), newBlock))
        ENDIF
        RETURN TRUE

    OVERRIDE METHOD PutValueFile(nFldPos AS LONG, fileName AS STRING) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        IF SELF:StageMemoWrites .AND. !SELF:EoF .AND. SELF:_Memo IS FPTMemo VAR memo .AND. memo:IsOpen
            VAR column := SELF:_GetColumn(nFldPos) ASTYPE DbfColumn
            IF column != NULL .AND. column:IsMemo
                IF SELF:_cursorStorage != NULL
                    IF SELF:_validatingRule .OR. SELF:_appendValues != NULL
                        SELF:_dbfError(ERDD.WRITE, Gencode.EG_WRITE, "DBFVFP.PutValueFile")
                        RETURN FALSE
                    ENDIF
                    IF SELF:_ruleBuffer != NULL
                        RETURN SELF:PutRuleValue(nFldPos, fileName, TRUE)
                    ENDIF
                    IF SELF:HasWriteRules
                        RETURN SELF:EditRecord({ => SELF:PutRuleValue(nFldPos, fileName, TRUE) })
                    ENDIF
                ENDIF
                RETURN SELF:PutStagedMemo(column, fileName, TRUE)
            ENDIF
        ENDIF
        RETURN SUPER:PutValueFile(nFldPos, fileName)

    OVERRIDE METHOD OrderListRebuild() AS LOGIC
        IF !SELF:IsParticipatingInTransaction .OR. SELF:Shared .OR. SELF:ReadOnly
            RETURN SUPER:OrderListRebuild()
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF !SELF:GoCold()
            RETURN FALSE
        ENDIF
        VAR replacements := Dictionary<CdxOrderBag, FileStream>{}
        VAR previous := SELF:_CaptureReplaySnapshot()
        TRY
            FOREACH VAR bag IN SELF:_indexList:Bags
                replacements:Add(bag, bag:BuildTransactionReplacement())
            NEXT
            VAR transaction := SELF:GetActiveTxnTable(TRUE)
            VAR level := DbTransactionManager.CurrentLevel
            FOREACH VAR entry IN replacements
                transaction:StageRebuiltIndex(entry:Key, entry:Value, level)
            NEXT
            replacements:Clear()
            FOREACH VAR bag IN SELF:_indexList:Bags
                bag:RefreshFromCurrentStorage()
            NEXT
            RETURN TRUE
        CATCH ex AS Exception
            SELF:_dbfError(ex, Subcodes.EDB_CREATEINDEX, Gencode.EG_CORRUPTION, "REINDEX", FALSE)
            RETURN FALSE
        FINALLY
            FOREACH VAR stream IN replacements:Values
                stream:Dispose()
            NEXT
            SELF:_RestoreRecordBufferAfterReplay(previous)
        END TRY

    PUBLIC METHOD BeginOrderRead() AS IDisposable
        // A lease returned to another assembly must not own thread-local state.
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation, FALSE)
            RETURN NULL
        ENDIF
        RETURN operation

    PUBLIC METHOD IsCurrentTag(tagName AS STRING, bagName AS STRING) AS LOGIC
        RETURN !SELF:_Hot .AND. SELF:CurrentOrder != NULL .AND. ;
            SELF:_indexList:FindOrderByName(bagName, tagName, OUT VAR tag) .AND. Object.ReferenceEquals(tag, SELF:CurrentOrder)

    OVERRIDE METHOD Seek(seekInfo AS DbSeekInfo) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:Seek(seekInfo)

    OVERRIDE METHOD GoTop() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GoTop()

    OVERRIDE METHOD GoBottom() AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GoBottom()

    OVERRIDE METHOD GoTo(recordNumber AS DWORD) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GoTo(recordNumber)

    OVERRIDE METHOD SkipRaw(count AS LONG) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:SkipRaw(count)

    OVERRIDE METHOD OrderInfo(ordinal AS DWORD, info AS DbOrderInfo) AS OBJECT
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN NULL
        ENDIF
        USING VAR lease := operation
        IF !SELF:IsParticipatingInTransaction .OR. ;
            (ordinal != (DWORD)DbOrder_Info.DBOI_KEYADD .AND. ordinal != (DWORD)DbOrder_Info.DBOI_KEYDELETE)
            RETURN SUPER:OrderInfo(ordinal, info)
        ENDIF
        VAR transaction := SELF:GetActiveTxnTable(TRUE)
        VAR ownsScope := transaction:BeginOperation()
        LOCAL accepted := FALSE AS LOGIC
        TRY
            VAR result := SUPER:OrderInfo(ordinal, info)
            accepted := result IS LOGIC VAR ok .AND. ok
            RETURN result
        FINALLY
            IF ownsScope
                transaction:FinishOperation(accepted)
            ENDIF
        END TRY

    OVERRIDE METHOD GetValueFile(position AS LONG, fileName AS STRING) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SUPER:GetValueFile(position, fileName)
END CLASS

INTERNAL SEALED CLASS VfpReplayRecordSnapshot
    INTERNAL RecNo AS DWORD
    INTERNAL BufferValid AS LOGIC
    INTERNAL EoF AS LOGIC
    INTERNAL BoF AS LOGIC
    INTERNAL Deleted AS LOGIC
    INTERNAL RecordBuffer AS BYTE[]
END CLASS

END NAMESPACE
