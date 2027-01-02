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
INTERNAL SEALED CLASS VfpLockFrame
    INTERNAL Records AS HashSet<DWORD>
    INTERNAL FileLocked AS LOGIC
    INTERNAL HeaderLocked AS LOGIC
END CLASS

PARTIAL CLASS DBFVFP IMPLEMENTS ISchemaStorage
    PRIVATE METHOD PersistCursorFiles(schema := NULL AS List<FileStream>) AS VOID
        VAR file := SELF:RequireFileStream()
        schema?:Add(file)
        VAR memo := SELF:MemoStream
        IF memo != NULL
            file := SELF:RequireFileStream(memo)
            schema?:Add(file)
        ENDIF
        FOREACH VAR bag IN SELF:_indexList:Bags
            IF schema != NULL .AND. bag:Structural
                schema:Add(bag:RequireFileStream())
            ELSEIF !bag:IsPersistent
                bag:RequireFileStream()
            ENDIF
        NEXT
        RETURN

    PUBLIC METHOD SchemaStreams() AS List<FileStream>
        IF !SELF:Flush()
            THROW IOException{"Cannot flush schema files " + SELF:FullPath}
        ENDIF
        VAR streams := List<FileStream>{}
        SELF:PersistCursorFiles(streams)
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
        IF session == NULL .OR. session:Level == 0 .OR. !SELF:IsTransactable .OR. (createIfMissing .AND. SELF:IsAttachedReader)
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
    PRIVATE _lockFrames AS VfpLockFrame[]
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
        IF SELF:SharesLocks .AND. !SELF:_explicitHeader .AND. !SELF:_fLocked
            VAR owner := SELF:SiblingLockOwner(0, TRUE)
            IF owner != NULL
                IF acquire .OR. owner:_fLocked
                    RETURN TRUE
                ENDIF
                RETURN owner:SetExplicitHeaderLock(FALSE) .AND. ;
                    (owner:_lockHost == NULL .OR. owner:HasLocalLocks .OR. owner:ReleaseDetachedLocks())
            ENDIF
        ENDIF
        IF !SELF:Shared .OR. SELF:_fLocked .OR. SELF:_explicitHeader == acquire
            RETURN TRUE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(!acquire)
        IF acquire
            IF txn != NULL .AND. txn:HasHeaderLock .AND. SELF:SharesLocks
                VAR owner := SELF:RetainedLockOwner(txn, 0)
                owner:_explicitHeader := TRUE
                RETURN TRUE
            ENDIF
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

    PRIVATE _bufferLockOwner AS DBFVFP
    PRIVATE _borrowedAppend AS DWORD

    PRIVATE PROPERTY SharedBufferArea AS LOGIC GET SELF:Shared .AND. !SELF:IsAttachedReader .AND. ;
        !SELF:IsRiLookup .AND. SELF:GetType() == TYPEOF(DBFVFP)

    PRIVATE METHOD IsSibling(other AS DBFVFP) AS LOGIC
        RETURN other != SELF .AND. other:IsOpen .AND. other:SharedBufferArea .AND. other:PublicationGate == SELF:PublicationGate

    // The byte range belongs to its original handle. Keep that handle on
    // one live sibling until UNLOCK or the last alias closes the table.
    PRIVATE _lockHost AS DBFVFP
    PRIVATE _detachedLocks AS List<DBFVFP>
    PRIVATE PROPERTY SharesLocks AS LOGIC GET SELF:SharedBufferArea .AND. RuntimeState.Dialect == XSharpDialect.FoxPro
    PRIVATE PROPERTY HasLocalLocks AS LOGIC GET SELF:_fLocked .OR. SELF:_explicitHeader .OR. SELF:_Locks:Count != 0

    PRIVATE METHOD HoldLocks(owner AS DBFVFP) AS VOID
        SELF:_detachedLocks ??= List<DBFVFP>{}
        SELF:_detachedLocks:Add(owner)
        owner:_lockHost := SELF
        RETURN

    // Reacquiring an unlocked byte makes its physical owner explicit again.
    // A different byte covered by a file lock remains a temporary loan.
    PRIVATE METHOD RetainedLockOwner(txn AS DbfTransactionTable, record AS DWORD, fileLock := FALSE AS LOGIC) AS DBFVFP
        VAR owner := txn:RetainedLockOwner(record, fileLock) ASTYPE DBFVFP
        IF owner != NULL .AND. owner != SELF .AND. owner:_lockHost == NULL .AND. ;
                !Object.ReferenceEquals(RuntimeState.DataSession:GetRDD(owner:Area), owner)
            SELF:HoldLocks(owner)
        ENDIF
        RETURN owner

    PRIVATE METHOD KeepSiblingLocks() AS LOGIC
        LOCAL sibling := NULL AS DBFVFP
        FOREACH VAR item IN RuntimeState.DataSession:OpenRDDs
            IF item:Value IS DBFVFP VAR other .AND. SELF:IsSibling(other)
                sibling := other
                EXIT
            ENDIF
        NEXT
        IF SELF:_detachedLocks != NULL
            FOREACH VAR owner IN SELF:_detachedLocks:ToArray()
                IF sibling != NULL
                    sibling:HoldLocks(owner)
                ELSE
                    owner:_lockHost := NULL
                    IF !owner:ReleaseDetachedLocks() .AND. owner:Stream != NULL
                        owner:_lockHost := SELF
                        SELF:_dbfError(Subcodes.ERDD_CLOSE_FILE, Gencode.EG_CLOSE, "CLOSE", FALSE)
                        RETURN FALSE
                    ENDIF
                ENDIF
                SELF:_detachedLocks:Remove(owner)
            NEXT
        ENDIF
        IF sibling != NULL .AND. (SELF:HasLocalLocks .OR. SELF:_lockFrames != NULL)
            sibling:HoldLocks(SELF)
        ENDIF
        RETURN TRUE

    PRIVATE METHOD HasTableLocks() AS LOGIC
        FOREACH VAR item IN RuntimeState.DataSession:OpenRDDs
            IF item:Value IS DBFVFP VAR other .AND. (other == SELF .OR. SELF:IsSibling(other)) .AND. ;
                    (other:HasLocalLocks .OR. (other:_detachedLocks != NULL .AND. other:_detachedLocks:Any({owner => owner:HasLocalLocks})))
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE METHOD CoversLock(record AS DWORD, header AS LOGIC) AS LOGIC
        RETURN SELF:_fLocked .OR. IIF(header, SELF:_explicitHeader, record != 0 .AND. SELF:_Locks:Contains(record))

    PRIVATE METHOD IsRegisteredArea() AS LOGIC
        RETURN RuntimeState.DataSession:OpenRDDs:TryGetValue(SELF:Area, OUT VAR current) .AND. Object.ReferenceEquals(current, SELF)

    PRIVATE METHOD SiblingLockOwner(record AS DWORD, header := FALSE AS LOGIC) AS DBFVFP
        VAR areas := RuntimeState.DataSession:OpenRDDs
        IF SELF:SharedBufferArea .AND. SELF:IsRegisteredArea()
            FOREACH VAR item IN areas
                IF item:Value IS DBFVFP VAR other .AND. (other == SELF .OR. SELF:IsSibling(other))
                    IF other != SELF .AND. other:CoversLock(record, header)
                        RETURN other
                    ENDIF
                    IF other:_detachedLocks != NULL
                        FOREACH VAR owner IN other:_detachedLocks
                            IF owner:CoversLock(record, header)
                                RETURN owner
                            ENDIF
                        NEXT
                    ENDIF
                ENDIF
            NEXT
        ENDIF
        RETURN NULL

    PUBLIC PROPERTY HasCurrentLock AS LOGIC GET SELF:SharesLocks .AND. ;
        (SELF:CoversLock(SELF:RecNo, FALSE) .OR. SELF:SiblingLockOwner(SELF:RecNo) != NULL)

    PUBLIC METHOD HasSiblingLock(record AS DWORD, fileLock AS LOGIC) AS LOGIC
        VAR owner := SELF:SiblingLockOwner(IIF(fileLock, 0u, record), !fileLock .AND. record == 0)
        RETURN owner != NULL .AND. owner:_fLocked == fileLock

    // Command unlocks affect the table. Internal cleanup always uses the
    // local UnLock method, including append cleanup and failed lock lists.
    PUBLIC METHOD UnlockShared(record AS OBJECT) AS LOGIC
        IF !SELF:SharesLocks .OR. !SELF:IsRegisteredArea()
            RETURN SELF:UnLock(record)
        ENDIF
        LOCAL number AS DWORD
        TRY
            number := Convert.ToUInt32(record)
        CATCH
            RETURN SELF:UnLock(record)
        END TRY
        VAR session := RuntimeState.DataSession
        IF SELF:_detachedLocks == NULL .AND. session:OpenRDDs:Count == 1
            RETURN (number != 0 .AND. !SELF:CoversLock(number, FALSE)) .OR. SELF:UnLock(IIF(SELF:_fLocked, 0u, number))
        ENDIF
        IF number != 0 .AND. (SELF:_fLocked .OR. SELF:HasSiblingLock(0, TRUE))
            number := 0
        ENDIF
        VAR saved := session:CurrentWorkareaNO
        TRY
            VAR owners := List<DBFVFP>{}
            LOCAL pending := NULL AS List<DBFVFP>
            FOREACH VAR item IN session:OpenRDDs
                IF !(item:Value IS DBFVFP VAR other) .OR. (other != SELF .AND. !SELF:IsSibling(other))
                    LOOP
                ENDIF
                IF other:_detachedLocks != NULL
                    owners:AddRange(other:_detachedLocks)
                ENDIF
                IF other:HasLocalLocks
                    owners:Add(other)
                ENDIF
                VAR dirty := other:_edits != NULL .AND. other:_edits:Mode < 4 .AND. other:_edits:Rows:Count != 0
                IF (dirty .OR. other:_Hot) .AND. (number == 0 .OR. other:_RecNo == number) .AND. ;
                        (other:CoversLock(other:_RecNo, FALSE) .OR. other:SiblingLockOwner(other:_RecNo) != NULL)
                    pending ??= List<DBFVFP>{}
                    pending:Add(other)
                ENDIF
            NEXT
            IF pending != NULL
                SortNewestFirst(pending)
                FOREACH VAR area IN pending
                    session:CurrentWorkareaNO := area:Area
                    IF area:_edits != NULL .AND. area:_edits:Mode < 4 .AND. !area:SubmitCoveredRow(pending)
                        RETURN FALSE
                    ENDIF
                    IF area:_Hot .AND. !area:GoCold()
                        RETURN FALSE
                    ENDIF
                NEXT
            ENDIF
            FOREACH VAR owner IN owners
                IF number != 0 .AND. !owner:CoversLock(number, FALSE)
                    LOOP
                ENDIF
                IF owner:_lockHost == NULL
                    session:CurrentWorkareaNO := owner:Area
                ENDIF
                IF !owner:UnLock(number)
                    RETURN FALSE
                ENDIF
                IF owner:_lockHost != NULL .AND. !owner:HasLocalLocks .AND. !owner:ReleaseDetachedLocks()
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        FINALLY
            session:CurrentWorkareaNO := saved
        END TRY

    PRIVATE METHOD SubmitCoveredRow(pending AS List<DBFVFP>) AS LOGIC
        LOCAL older := NULL AS DBFVFP
        FOREACH VAR area IN pending
            IF area:_openOrder >= SELF:_openOrder .OR. area:_RecNo != SELF:_RecNo
                LOOP
            ENDIF
            // Three competing images would leave an older hot writer with a stale key
            // or freed memo pointer. Keep every edit pending on this conflict.
            IF older != NULL .AND. area:_Hot .AND. (area:_HasMemo .OR. area:_indexList:First != NULL)
                SELF:_dbfError(1585u, Gencode.EG_LOCK_ERROR, "UNLOCK", FALSE)
                SELF:RememberBufferError(RuntimeState.LastRddError)
                RETURN FALSE
            ENDIF
            older ??= area
        NEXT
        // Check the newer edit, but publish only the final image of the same record.
        IF older != NULL .AND. older:_Hot .AND. older:_edits == NULL .AND. !older:_NewRecord .AND. ;
                older:_submittingAppend == NULL .AND. older:_ruleBuffer == NULL .AND. !older:_validatingRule .AND. ;
                !older:HasWriteRules .AND. SELF:_edits:Appended == 0
            RETURN SELF:SubmitBufferRows(0, FALSE, NULL, older)
        ENDIF
        RETURN SELF:LeaveBufferRow()

    PRIVATE METHOD ReleaseDetachedLocks() AS LOGIC
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        // Transaction cleanup may still need a writer for commit or memo rollback.
        IF txn != NULL
            txn:ParkDetachedOwner(SELF)
            RETURN TRUE
        ENDIF
        RETURN SELF:_CloseDirect()

    OVERRIDE METHOD UnLock(record AS OBJECT) AS LOGIC
        VAR edits := SELF:_edits
        IF edits == NULL .OR. !SELF:Shared .OR. edits:Rows:Count == 0
            RETURN SELF:ReleaseLocks(record)
        ENDIF
        LOCAL number AS DWORD
        TRY
            number := Convert.ToUInt32(record)
        CATCH
            RETURN SELF:ReleaseLocks(record)
        END TRY
        IF edits:Mode < 4 .AND. (number == 0 .OR. number == SELF:_RecNo) .AND. ;
                (SELF:_fLocked .OR. SELF:_Locks:Contains(SELF:_RecNo)) .AND. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF !SELF:ReleaseLocks(record)
            RETURN FALSE
        ENDIF
        IF number == 0
            FOREACH VAR key IN edits:Rows:Keys:ToArray()
                SELF:ClearBufferLock(key)
            NEXT
        ELSE
            SELF:ClearBufferLock(number)
        ENDIF
        RETURN TRUE

    PUBLIC METHOD PromoteLock(record AS DWORD) AS VOID
        VAR owner := IIF(SELF:_Locks:Contains(record), SELF, SELF:SiblingLockOwner(record))
        owner?:ClearBufferLock(record)
        RETURN

    PRIVATE METHOD ClearBufferLock(record AS DWORD) AS VOID
        IF SELF:_edits != NULL .AND. SELF:_edits:Rows:TryGetValue(record, OUT VAR row) .AND. row:OwnsLock
            SELF:SaveBuffer(record, TRUE)
            VAR copy := row:Copy(TRUE)
            copy:OwnsLock := FALSE
            SELF:_edits:Rows[record] := copy
        ENDIF
        RETURN

    PRIVATE METHOD ReleaseLocks(record AS OBJECT) AS LOGIC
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
        RETURN SELF:AcquireLock(REF info, TRUE)

    PRIVATE METHOD AcquireLock(info REF DbLockInfo, requested AS LOGIC) AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        IF SELF:_fLocked
            info:Result := TRUE
            RETURN TRUE
        ENDIF
        IF requested .AND. SELF:SharesLocks
            IF info:Method == DbLockInfo.LockMethod.Multiple .OR. info:Method == DbLockInfo.LockMethod.Exclusive
                SELF:ForceRel()
                LOCAL number AS DWORD
                TRY
                    number := IIF(info:RecId == NULL, SELF:RecNo, Convert.ToUInt32(info:RecId))
                CATCH
                    RETURN SUPER:Lock(REF info)
                END TRY
                VAR held := SELF:_Locks:Contains(number)
                VAR owner := IIF(held, NULL, SELF:SiblingLockOwner(number))
                IF owner != NULL
                    owner:ClearBufferLock(number)
                    info:Result := TRUE
                    RETURN TRUE
                ENDIF
                VAR txn := SELF:GetActiveTxnTable(FALSE)
                IF !held .AND. number != 0 .AND. txn != NULL .AND. txn:HasRecordLock(number)
                    owner := SELF:RetainedLockOwner(txn, number)
                    owner:_Locks:Add(number)
                    info:Result := TRUE
                ELSEIF !SUPER:Lock(REF info)
                    RETURN FALSE
                ENDIF
                // A new record lock refreshes this alias's clean snapshot, even for
                // another record. Pending edits retain their original conflict image.
                IF !held .AND. number != 0 .AND. SELF:_edits != NULL
                    SELF:_edits:Baseline := NULL
                ENDIF
                // RLOCK takes responsibility for a lock first acquired by an edit.
                SELF:ClearBufferLock(number)
                RETURN TRUE
            ELSEIF info:Method == DbLockInfo.LockMethod.File
                IF SELF:HasSiblingLock(0, TRUE)
                    info:Result := TRUE
                    RETURN TRUE
                ENDIF
                VAR held := SELF:HasTableLocks()
                VAR txn := SELF:GetActiveTxnTable(FALSE)
                IF SELF:IsParticipatingInTransaction .AND. (held .OR. (txn != NULL .AND. (txn:HasRecordLocks .OR. txn:HasHeaderLock)))
                    SELF:_dbfError(1594u, Gencode.EG_LOCK_ERROR, "FLOCK", "Cannot replace record locks in a transaction.", FALSE)
                    info:Result := FALSE
                    RETURN FALSE
                ENDIF
                IF held .AND. !SELF:UnlockShared(NULL)
                    info:Result := FALSE
                    RETURN FALSE
                ENDIF
                IF txn != NULL .AND. txn:HasFileLock
                    VAR owner := SELF:RetainedLockOwner(txn, 0, TRUE)
                    owner:_fLocked := TRUE
                    info:Result := TRUE
                    RETURN TRUE
                ENDIF
            ENDIF
        ENDIF
        IF info:Method == DbLockInfo.LockMethod.File .AND. SELF:_explicitHeader
            IF !SELF:SetExplicitHeaderLock(FALSE)
                info:Result := FALSE
                RETURN FALSE
            ENDIF
        ENDIF
        RETURN SUPER:Lock(REF info)

    // Explicit locks can change without a staged write. Capture each level
    // on the physical owner, including a handle parked by a closed alias.
    PRIVATE METHOD BeginLockLevel(level AS INT) AS VOID
        IF SELF:HasLocalLocks
            SELF:_lockFrames ??= VfpLockFrame[]{DbTransactionSession.MaxNestingLevel}
            SELF:_lockFrames[level - 1] := VfpLockFrame{}{FileLocked := SELF:_fLocked, HeaderLocked := SELF:_explicitHeader, ;
                Records := IIF(SELF:_Locks:Count == 0, NULL, HashSet<DWORD>{SELF:_Locks})}
        ENDIF
        IF SELF:_detachedLocks != NULL
            FOREACH VAR owner IN SELF:_detachedLocks
                owner:BeginLockLevel(level)
            NEXT
        ENDIF
        RETURN

    PRIVATE METHOD FinishLockLevel(level AS INT, rollback AS LOGIC) AS VOID
        IF SELF:_detachedLocks != NULL
            FOR VAR index := SELF:_detachedLocks:Count - 1 DOWNTO 0
                SELF:_detachedLocks[index]:FinishLockLevel(level, rollback)
            NEXT
        ENDIF
        VAR prior := IIF(SELF:_lockFrames == NULL, NULL, SELF:_lockFrames[level - 1])
        IF rollback .AND. (prior != NULL .OR. SELF:HasLocalLocks)
            VAR txn := SELF:GetActiveTxnTable(FALSE)
            IF SELF:_fLocked .AND. (prior == NULL .OR. !prior:FileLocked)
                IF (txn == NULL .OR. !txn:HasFileLock) .AND. !SELF:ReleaseFileProtection()
                    THROW IOException{"Could not release file lock on " + SELF:FullPath}
                ENDIF
                SELF:_fLocked := FALSE
            ELSEIF prior != NULL .AND. prior:FileLocked
                SELF:_fLocked := TRUE
            ENDIF
            IF SELF:_explicitHeader .AND. (prior == NULL .OR. !prior:HeaderLocked)
                IF (txn == NULL .OR. !txn:OwnsHeaderLock(SELF)) .AND. !SELF:_oStream:SafeUnlock(SELF:_lockScheme:Offset, 1)
                    THROW IOException{"Could not release header lock on " + SELF:FullPath}
                ENDIF
                SELF:_explicitHeader := FALSE
            ELSEIF prior != NULL .AND. prior:HeaderLocked
                SELF:_explicitHeader := TRUE
            ENDIF
            VAR records := prior?:Records
            IF SELF:_Locks:Count > 0
                FOREACH VAR number IN SELF:_Locks:ToArray()
                    IF (records == NULL .OR. !records:Contains(number)) .AND. !SELF:_unlockRecord(number)
                        THROW IOException{"Could not release record lock on " + SELF:FullPath}
                    ENDIF
                NEXT
            ENDIF
            IF records != NULL
                FOREACH VAR number IN records
                    IF !SELF:_Locks:Contains(number)
                        SELF:_Locks:Add(number)
                    ENDIF
                NEXT
            ENDIF
        ENDIF
        IF level == 1
            SELF:_lockFrames := NULL
        ELSEIF SELF:_lockFrames != NULL
            SELF:_lockFrames[level - 1] := NULL
        ENDIF
        IF rollback .AND. SELF:_lockHost != NULL .AND. !SELF:HasLocalLocks .AND. !SELF:ReleaseDetachedLocks()
            THROW IOException{"Could not release detached lock owner on " + SELF:FullPath}
        ENDIF
        RETURN

    INTERNAL OVERRIDE METHOD KeepRecordLock(recordNumber AS DWORD, committed AS LOGIC) AS LOGIC
        RETURN SELF:_Locks:Contains(recordNumber)

    PUBLIC METHOD FlushPendingTransactionRecord() AS LOGIC
        // A pending replacement must stay under its original memo ownership until saved or cancelled.
        IF SELF:_storageContext != NULL .AND. SELF:_storageContext:HoldWriter .AND. !SELF:IsTransactable
            SELF:RejectStorageChange("MAKETRANSACTABLE")
            RETURN FALSE
        ENDIF
        // VFP pins a pending pessimistic row before its transaction snapshot.
        IF SELF:Shared .AND. SELF:_edits != NULL .AND. SELF:_edits:Pessimistic .AND. ;
                SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row) .AND. row:Original != NULL .AND. SELF:StoredImage(row) == NULL
            RETURN FALSE
        ENDIF
        // Cold aliases have no work and must not contend with a related publisher.
        IF !SELF:_Hot
            RETURN TRUE
        ENDIF
        USING VAR lease := SELF:PublicationGate:OpenAccess(RuntimeState.DataSession, SELF:FullPath, TRUE, SELF)
        RETURN SELF:GoCold()

    PUBLIC METHOD DiscardPendingTransactionRecord() AS VOID
        IF SELF:_pendingMemoChanges != NULL
            SELF:ReleasePendingMemoBlocks(FALSE)
        ENDIF
        SELF:_Hot := FALSE
        SELF:_NewRecord := FALSE
        SELF:_BufferValid := FALSE
        RETURN

    PUBLIC METHOD RefreshAfterTransactionChange() AS VOID
        IF SELF:_edits != NULL .AND. SELF:_edits:Mode >= 4
            SELF:_edits:Baseline := NULL
        ENDIF
        // Another publisher can reserve the table between completion and refresh.
        USING VAR lease := SELF:PublicationGate:OpenAccess(RuntimeState.DataSession, SELF:FullPath, TRUE, SELF)
        SELF:_InvalidateInputBuffer()
        SELF:_BufferValid := FALSE
        SELF:_RecCount := SELF:_calculateRecCount()
        IF SELF:_storageContext != NULL
            SELF:ClearRecordList()
        ENDIF
        VAR visible := SELF:NavigationCount
        IF SELF:_RecNo > visible .OR. (SELF:IsAttachedReader .AND. SELF:_EoF)
            SELF:_RecNo := visible + 1
            SELF:_SetEOF(TRUE)
            // Rolling back the only append leaves the pointer past the end until GO TOP.
            SELF:_SetBOF(visible == 0 .AND. SELF:BoF)
            SELF:_isValid := FALSE
        ENDIF
        FOREACH VAR bag IN SELF:_indexList:Bags
            bag:RefreshAfterTransactionChange()
        NEXT
        SELF:ReleaseMemoRetirements()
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
        IF SELF:_lockHost != NULL .AND. SELF:HasLocalLocks
            RETURN TRUE
        ENDIF
        // A detached alias misses the session refresh. Never flush staged EOF or pages.
        SELF:_RecCount := SELF:GetCommittedRecordCount()
        FOREACH VAR bag IN SELF:_indexList:Bags
            bag:DiscardTransactionPages()
        NEXT
        VAR closed := SUPER:Close()
        SELF:ForgetPublicationArea()
        IF SELF:_lockHost != NULL .AND. (closed .OR. SELF:Stream == NULL)
            SELF:_lockHost:_detachedLocks:Remove(SELF)
            IF SELF:_lockHost:_detachedLocks:Count == 0
                SELF:_lockHost:_detachedLocks := NULL
            ENDIF
            SELF:_lockHost := NULL
        ENDIF
        RETURN closed

    INTERNAL METHOD _CaptureReplaySnapshot() AS VfpReplayRecordSnapshot
        VAR snap := VfpReplayRecordSnapshot{}
        snap:RecNo := SELF:_RecNo
        snap:PendingId := SELF:PendingId
        IF snap:PendingId < 0
            snap:Generation := SELF:_edits:Generation
        ENDIF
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
        IF snap:PendingId < 0
            SELF:_RecNo := IIF(SELF:_edits != NULL .AND. SELF:_edits:Generation == snap:Generation, ;
                SELF:PendingSlot(snap:PendingId, snap:RecNo), 0u)
        ENDIF
        IF snap:PendingId < 0 .AND. SELF:_RecNo == 0
            // Never restore a vanished edit onto the physical row that reused its slot.
            SELF:_RecNo := SELF:NavigationCount + 1
            SELF:_BufferValid := FALSE
            SELF:_SetEOF(TRUE)
            SELF:_SetBOF(FALSE)
            RETURN
        ENDIF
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
                    owner:_openOrder := SELF:_openOrder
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
        TRY
            RETURN SELF:CloseVfpArea()
        FINALLY
            SELF:ForgetPublicationArea()
        END TRY

    PRIVATE METHOD CloseVfpArea() AS LOGIC
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        IF SELF:IsRiLookup
            RETURN SUPER:Close()
        ENDIF
        IF SELF:_edits != NULL
            SELF:ClosePending := TRUE
            IF SELF:_edits:Mode < 4 .AND. !SELF:LeaveBufferRow()
                RETURN FALSE
            ENDIF
            SELF:ClosePending := FALSE
            SELF:_edits := NULL
            SELF:_RecCount := SELF:_calculateRecCount()
            SELF:_BufferValid := FALSE
        ENDIF
        LOCAL lOk AS LOGIC
        // This method deletes the temporary file after the file is closed
        LOCAL cFileName := SELF:_FileName AS STRING
        LOCAL cMemoName := "" AS STRING

        IF SELF:DeleteOnClose
            VAR txn := SELF:GetActiveTxnTable(FALSE)
            // A parked writer retains the streams but no longer counts as a visible alias.
            IF IIF(SELF:_storageContext == NULL, SELF:HasOtherOpenAreaForSamePath(), ;
                    SELF:_storageContext:Areas:Count > IIF(txn != NULL .AND. txn:HasParkedOwner, 2, 1))
                IF txn != NULL .AND. SELF:HasOtherAreas .AND. !SELF:IsAttachedReader
                    txn:ParkDetachedOwner(SELF)
                    RETURN TRUE
                ENDIF
                lOk := SUPER:Close()
                IF lOk
                    SELF:DeleteOnClose := SELF IS DBFVFPSQL
                ENDIF
                RETURN lOk
            ENDIF
            VAR session := DbTransactionManager.CurrentSession
            IF session != NULL
                IF session:TryGetParticipant(cFileName, OUT VAR part)
                    part:DiscardOnClose()
                    session:RemoveParticipant(cFileName)
                ENDIF
                session:UnmarkPathTransactable(cFileName)
            ENDIF
        ELSEIF SELF:IsOpen .AND. !SELF:IsAttachedReader
            IF SELF:_detachedLocks != NULL .OR. (SELF:SharesLocks .AND. (SELF:HasLocalLocks .OR. SELF:_lockFrames != NULL))
                SELF:ClosePending := TRUE
                IF !SELF:GoCold() .OR. !SELF:KeepSiblingLocks()
                    RETURN FALSE
                ENDIF
                SELF:ClosePending := FALSE
            ELSEIF SELF:IsParticipatingInTransaction .AND. !SELF:GoCold()
                RETURN FALSE
            ENDIF
            VAR txn := SELF:GetActiveTxnTable(FALSE)
            IF txn != NULL .AND. (txn:OwnsAnyLock(SELF) .OR. !SELF:HasOtherOpenAreaForSamePath(TRUE))
                txn:ParkDetachedOwner(SELF)
                RETURN TRUE
            ENDIF
            IF SELF:_lockHost != NULL
                RETURN TRUE
            ENDIF
            IF txn != NULL
                RETURN SUPER:Close()
            ENDIF
        ENDIF

        IF SELF:DeleteOnClose .AND. SELF:_Memo IS AbstractMemo VAR memo
            cMemoName := memo:PersistentFile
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
            RETURN SELF:VisibleCount(SUPER:RecCount)
        END GET
    END PROPERTY

    OVERRIDE PROPERTY Deleted AS LOGIC
        GET
            IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
                RETURN FALSE
            ENDIF
            USING VAR lease := operation
            IF SELF:_ruleBuffer != NULL
                RETURN SELF:_ruleBuffer[0] == (BYTE)c'*'
            ENDIF
            SELF:ForceRel()
            RETURN SELF:_readRecord() .AND. !SELF:_EoF .AND. SELF:_Deleted
        END GET
    END PROPERTY

    // At BOF and EOF VFP hides the last search result until we move back.
    OVERRIDE PROPERTY Found AS LOGIC GET SUPER:Found .AND. (SELF:_edits == NULL .OR. (!SELF:_BoF .AND. !SELF:_EoF))

    PRIVATE METHOD FinishBufferMove(found AS LOGIC, moved AS LOGIC, direct := FALSE AS LOGIC) AS LOGIC
        IF SELF:_edits != NULL .AND. moved
            IF !direct .AND. !SELF:_probingIndex
                SELF:_edits:Position := NULL
            ENDIF
            SELF:_Found := found
        ENDIF
        RETURN moved

    OVERRIDE METHOD Skip(count AS INT) AS LOGIC
        VAR found := SELF:_Found
        IF SELF:_edits != NULL .AND. count != 0 .AND. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SELF:FinishBufferMove(found, SUPER:Skip(count))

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
        RETURN IIF(txn != NULL .AND. txn:HasStagedRecCount, txn:StagedRecCount, SUPER:_calculateRecCount())

    INTERNAL OVERRIDE PROPERTY NavigationCount AS DWORD GET SELF:VisibleCount(SELF:_RecCount)

    PRIVATE METHOD VisibleCount(count AS DWORD) AS DWORD
        RETURN IIF(SELF:_edits != NULL .AND. SELF:_edits:Appended > 0, SELF:AdjustAppends(count), count)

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
        IF SELF:_submittingAppend != NULL
            SELF:_appendUncertain := TRUE
        ENDIF
        RETURN SUPER:_UpdateRecCount(nCount)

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
        IF SELF:_edits != NULL
            RETURN SELF:BufferChange(0, FALSE)
        ENDIF
        IF !SELF:TryEnterOperation(OUT VAR operationGuard)
            RETURN FALSE
        ENDIF
        USING VAR transactionAccess := operationGuard
        RETURN SUPER:Recall()

    OVERRIDE METHOD PutRec(buffer AS BYTE[]) AS LOGIC
        IF SELF:_edits != NULL
            SELF:_dbfError(1593u, Gencode.EG_UNSUPPORTED, "PutRec", FALSE)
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
        VAR saved := SELF:_bufferLockOwner
        IF saved == NULL .AND. SELF:SharesLocks .AND. !SELF:_fLocked .AND. !SELF:_Locks:Contains(SELF:RecNo)
            SELF:_bufferLockOwner := SELF:SiblingLockOwner(SELF:RecNo)
        ENDIF
        TRY
            VAR ok := SUPER:GoHot()
            IF ok .AND. SELF:Shared .AND. SELF:IsParticipatingInTransaction
                VAR txn := SELF:GetActiveTxnTable(TRUE)
                IF txn != NULL .AND. !SELF:_fLocked .AND. !txn:HasFileLock
                    VAR owner := SELF:_bufferLockOwner ?? SELF
                    IF owner:_fLocked
                        txn:RetainFileLock(owner)
                    ELSEIF owner:_Locks:Contains(SELF:RecNo)
                        txn:AdoptRecordLock(owner, SELF:RecNo)
                    ENDIF
                ENDIF
            ENDIF
            RETURN ok
        FINALLY
            SELF:_bufferLockOwner := saved
        END TRY

    OVERRIDE PROTECTED METHOD _OnAppendLocked(newRecno AS DWORD, ownsRecordLock AS LOGIC) AS VOID
        IF SELF:_submittingAppend != NULL .AND. !SELF:IsParticipatingInTransaction
            SELF:_appendAccepted := TRUE
            SELF:_appendUncertain := FALSE
        ENDIF
        IF SELF:Shared .AND. SELF:IsParticipatingInTransaction
            VAR txn := SELF:GetActiveTxnTable(TRUE)
            IF txn != NULL
                IF SELF:_bufferLockOwner != NULL .AND. SELF:_bufferLockOwner:_fLocked
                    txn:RetainFileLock(SELF:_bufferLockOwner)
                ENDIF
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
        VAR owner := SELF:_bufferLockOwner
        IF owner != NULL .AND. owner:IsOpen
            IF !borrow .AND. (owner:_fLocked .OR. owner:_Locks:Contains(recordNbr))
                RETURN TRUE
            ELSEIF borrow .AND. owner:_fLocked .AND. SELF:_submittingAppend != NULL
                SELF:_borrowedAppend := recordNbr
                RETURN TRUE
            ENDIF
        ENDIF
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
        IF (SELF:Exclusive .AND. SELF:OpenInfo:CreateTemporary) .OR. ;
                (SELF:_bufferLockOwner != NULL .AND. SELF:_bufferLockOwner:_fLocked)
            RETURN TRUE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        RETURN SELF:_fLocked .OR. SELF:_explicitHeader .OR. (txn != NULL .AND. (txn:HasHeaderLock .OR. txn:HasFileLock))

    OVERRIDE PROTECTED METHOD _AcquireHeaderLock() AS LOGIC
        RETURN SELF:_tryLock(SELF:_lockScheme:Offset, 1, FALSE)

    PRIVATE STATIC _nextOpenOrder AS INT64
    PRIVATE _openOrder := System.Threading.Interlocked.Increment(REF _nextOpenOrder) AS INT64

    PRIVATE STATIC METHOD SortNewestFirst(areas AS List<DBFVFP>) AS VOID
        areas:Sort({ first, second => second:_openOrder:CompareTo(first:_openOrder) })
        RETURN

    PRIVATE METHOD AppendWithTransactionCheckpoint(releaseLock AS LOGIC, supplied AS System.Predicate<INT>) AS LOGIC
        IF SELF:_edits != NULL
            RETURN SELF:BufferAppend(supplied)
        ENDIF
        VAR pending := IIF(SELF:_submittingAppend == NULL, SELF:PendingRowAppends(TRUE), NULL)
        IF pending == NULL
            RETURN SELF:AppendPhysical(releaseLock, supplied)
        ENDIF
        RETURN SELF:AppendSharedRows(pending, releaseLock, supplied)

    PRIVATE METHOD PendingRowAppends(validateTableAppends := FALSE AS LOGIC) AS List<DBFVFP>
        LOCAL pending := NULL AS List<DBFVFP>
        IF SELF:SharesLocks .AND. !SELF:ReadOnly .AND. RuntimeState.GetValue<LOGIC>(Set.MultiLocks) .AND. SELF:IsRegisteredArea()
            FOREACH VAR item IN RuntimeState.DataSession:OpenRDDs
                IF item:Value IS DBFVFP VAR other .AND. other:_edits != NULL .AND. other:_edits:Appended > 0 .AND. ;
                        SELF:IsSibling(other) .AND. (other:_edits:Mode < 4 .OR. (validateTableAppends .AND. ;
                            other:_edits:Rows:TryGetValue(other:_RecNo, OUT VAR row) .AND. row:Original == NULL .AND. !row:Validated))
                    pending ??= List<DBFVFP>{}
                    pending:Add(other)
                ENDIF
            NEXT
        ENDIF
        RETURN pending

    PRIVATE METHOD AppendSharedRows(pending AS List<DBFVFP>, releaseLock AS LOGIC, supplied AS System.Predicate<INT>) AS LOGIC
        VAR session := RuntimeState.DataSession
        VAR saved := session:CurrentWorkareaNO
        TRY
            // A direct append validates a sibling's current table append without posting it.
            FOREACH VAR area IN pending
                session:CurrentWorkareaNO := area:Area
                IF !area:TryValidatePendingRow()
                    // VFP publishes the direct append on a sibling candidate violation.
                    VAR failure := RuntimeState.LastRddError
                    IF failure IS Error VAR conflict .AND. conflict:SubCode == 1884u
                        session:CurrentWorkareaNO := SELF:Area
                        IF SELF:AppendPhysical(releaseLock, supplied)
                            IF SELF:_openOrder > area:_openOrder
                                area:RefreshBufferCount(SELF:_RecNo)
                            ENDIF
                            RETURN SELF:ReportSiblingFailure(failure)
                        ENDIF
                    ENDIF
                    RETURN FALSE
                ENDIF
            NEXT
            // VFP posts row-buffered appends and the direct append in reverse alias open order.
            pending:Add(SELF)
            SortNewestFirst(pending)
            FOREACH VAR area IN pending
                session:CurrentWorkareaNO := area:Area
                IF area == SELF
                    IF !SELF:AppendPhysical(releaseLock, supplied)
                        RETURN FALSE
                    ENDIF
                ELSEIF area:_edits:Mode < 4 .AND. !area:LeaveBufferRow()
                    IF SELF:_openOrder > area:_openOrder
                        RETURN SELF:ReportSiblingFailure(RuntimeState.LastRddError)
                    ENDIF
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        FINALLY
            session:CurrentWorkareaNO := saved
        END TRY

    PRIVATE METHOD ReportSiblingFailure(failure AS Exception) AS LOGIC
        failure ??= IOException{"Could not submit a buffered append."}
        failure:Data["DBFVFP.AppendedRecord"] := SELF:_RecNo
        RuntimeState.LastRddError := NULL
        TRY
            IF !SELF:ReleaseLocks(SELF:_RecNo)
                failure := AggregateException{"Append and unlock failed", failure, ;
                    RuntimeState.LastRddError ?? IOException{"Could not release the appended record lock."}}
            ENDIF
        CATCH cleanup AS Exception
            failure := AggregateException{"Append and unlock failed", failure, cleanup}
        END TRY
        RuntimeState.LastRddError := failure
        RETURN FALSE

    PRIVATE METHOD AppendPhysical(releaseLock AS LOGIC, supplied AS System.Predicate<INT>) AS LOGIC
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
            // Finish indexing the accepted append before a subsequent edit can fail validation.
            RETURN SELF:_AppendRecord(releaseLock, supplied, SELF:_submittingAppend?:Image) .AND. ;
                (!SELF:_NewRecord .OR. !SELF:HasMemoKey .OR. SELF:GoCold())
        ENDIF
        IF !SELF:GoCold()
            RETURN FALSE
        ENDIF
        VAR transaction := SELF:GetActiveTxnTable(TRUE)
        VAR ownsScope := transaction:BeginOperation()
        VAR saved := SELF:_CaptureReplaySnapshot()
        LOCAL accepted := FALSE AS LOGIC
        TRY
            accepted := SELF:_AppendRecord(releaseLock, supplied, SELF:_submittingAppend?:Image) .AND. SELF:GoCold()
            RETURN accepted
        FINALLY
            IF ownsScope
                transaction:FinishOperation(accepted)
                IF accepted .AND. SELF:_submittingAppend != NULL
                    SELF:_appendAccepted := TRUE
                ENDIF
                IF !accepted
                    SELF:_Hot := FALSE
                    SELF:_NewRecord := FALSE
                    SELF:_RecCount := SELF:_calculateRecCount()
                    SELF:_RestoreRecordBufferAfterReplay(saved)
                ELSEIF SELF:HasOtherAreas
                    SELF:PublishRecordChange()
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

    OVERRIDE METHOD PutValueFile(nFldPos AS LONG, fileName AS STRING) AS LOGIC
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:CheckRecoveryPending()
            RETURN FALSE
        ENDIF
        IF SELF:_edits != NULL
            SELF:_dbfError(1593u, Gencode.EG_UNSUPPORTED, "DBFVFP.PutValueFile", FALSE)
            RETURN FALSE
        ENDIF
        IF SELF:_storageContext != NULL .AND. !SELF:EoF .AND. SELF:_isMemoField(nFldPos)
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
        RETURN SUPER:PutValueFile(nFldPos, fileName)

    OVERRIDE METHOD OrderListRebuild() AS LOGIC
        IF !SELF:PrepareMaintenance("REINDEX", TRUE)
            RETURN FALSE
        ENDIF
        IF SELF:_storageContext != NULL .OR. !SELF:IsParticipatingInTransaction .OR. SELF:Shared .OR. SELF:ReadOnly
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

    PUBLIC METHOD FoxSeek(info AS DbSeekInfo) AS LOGIC
        RETURN SELF:SeekCore(info, TRUE)

    OVERRIDE METHOD Seek(seekInfo AS DbSeekInfo) AS LOGIC
        RETURN SELF:SeekCore(seekInfo, FALSE)

    PRIVATE METHOD SeekCore(seekInfo AS DbSeekInfo, fox AS LOGIC) AS LOGIC
        IF SELF:_edits != NULL .AND. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_edits != NULL .AND. !SELF:_probingIndex
            SELF:_edits:Position := NULL
        ENDIF
        IF fox .AND. SELF:CurrentOrder != NULL
            VAR width := SELF:CurrentOrder:RiWidth
            VAR key := (STRING)seekInfo:Value
            IF key:Length > width
                RETURN SUPER:GoTo(0)
            ENDIF
            IF RuntimeState.Exact
                seekInfo:Value := key:PadRight(width)
            ENDIF
        ENDIF
        IF SELF:BufferedOrder
            RETURN SELF:MoveBuffered(0, TRUE, seekInfo)
        ENDIF
        RETURN SUPER:Seek(seekInfo)

    OVERRIDE METHOD GoTop() AS LOGIC
        VAR found := SELF:_Found
        IF SELF:_edits != NULL .AND. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SELF:FinishBufferMove(found, IIF(SELF:BufferedOrder, SELF:MoveBuffered(1, TRUE, DbSeekInfo{}), SUPER:GoTop()))

    OVERRIDE METHOD GoBottom() AS LOGIC
        VAR found := SELF:_Found
        IF SELF:_edits != NULL .AND. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        RETURN SELF:FinishBufferMove(found, IIF(SELF:BufferedOrder, SELF:MoveBuffered(-1, TRUE, DbSeekInfo{}), SUPER:GoBottom()))

    OVERRIDE METHOD GoTo(recordNumber AS DWORD) AS LOGIC
        VAR found := SELF:_Found
        IF SELF:_edits != NULL .AND. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        // GO by record number leaves the last ordered key in place. Capture
        // it before DBFCDX clears its stack, even if GO visits other rows.
        VAR edits := SELF:_edits
        IF edits != NULL .AND. edits:Mode >= 4 .AND. edits:Rows:Count == 0
            VAR position := SELF:CurrentOrder?:BufferedPosition(SELF:_RecNo)
            IF position != NULL
                edits:Tag := SELF:CurrentOrder
                edits:Position := position
            ENDIF
        ENDIF
        RETURN SELF:FinishBufferMove(found, SUPER:GoTo(recordNumber), TRUE)

    OVERRIDE METHOD SkipRaw(count AS LONG) AS LOGIC
        IF count == 0 .AND. SELF:_edits != NULL .AND. SELF:_edits:Rows:ContainsKey(SELF:_RecNo)
            RETURN TRUE
        ENDIF
        IF SELF:_edits != NULL .AND. count != 0 .AND. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:BufferedOrder .AND. count != 0
            RETURN SELF:MoveBuffered(count, FALSE, DbSeekInfo{})
        ENDIF
        IF count == 0 .AND. SELF:_edits?:Baseline != NULL
            // DBF implements SKIP 0 through a virtual GoTo of the same record.
            VAR edits := SELF:_edits
            VAR original := edits:Baseline
            TRY
                RETURN SUPER:SkipRaw(0)
            FINALLY
                edits:Baseline := original
            END TRY
        ENDIF
        SELF:SyncSharedAppends()
        RETURN SUPER:SkipRaw(count)

    OVERRIDE METHOD OrderInfo(ordinal AS DWORD, info AS DbOrderInfo) AS OBJECT
        IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN NULL
        ENDIF
        USING VAR lease := operation
        IF SELF:_edits != NULL
            SELF:_edits:Keys := NULL
        ENDIF
        IF SELF:_storageContext != NULL .OR. !SELF:IsParticipatingInTransaction .OR. ;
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
    INTERNAL PendingId AS INT
    INTERNAL Generation AS INT64
    INTERNAL BufferValid AS LOGIC
    INTERNAL EoF AS LOGIC
    INTERNAL BoF AS LOGIC
    INTERNAL Deleted AS LOGIC
    INTERNAL RecordBuffer AS BYTE[]
END CLASS

END NAMESPACE
