//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

#pragma options ("az", ON)

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING XSharp.RDD.CDX
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

PARTIAL CLASS DBFCDX
    PRIVATE _publicationGate AS DbPublicationGate

    INTERNAL PROPERTY PublicationGate AS DbPublicationGate
        GET
            IF SELF:_publicationGate == NULL
                SELF:_publicationGate := DbPublicationGate.ForPath(SELF:FullPath)
            ENDIF
            RETURN SELF:_publicationGate
        END GET
    END PROPERTY

    INTERNAL VIRTUAL METHOD KeepRecordLock(recordNumber AS DWORD, committed AS LOGIC) AS LOGIC
        RETURN FALSE

    INTERNAL METHOD ForgetBorrowedLock(recordNumber AS DWORD) AS VOID
        SELF:_Locks:Remove(recordNumber)
        RETURN

    INTERNAL METHOD ReleaseFileProtection() AS LOGIC
        RETURN SUPER:_unlockFile()

    INTERNAL PROPERTY HoldsFileWriteProtection AS LOGIC GET !SELF:Shared .OR. SELF:_fLocked

    INTERNAL METHOD GetCommittedRecordCount() AS DWORD
        RETURN SUPER:_calculateRecCount()

    INTERNAL METHOD _WriteCommittedRecordDirect(recNo AS DWORD, bytes AS BYTE[]) AS LOGIC
        IF !SELF:IsOpen .OR. bytes == NULL
            RETURN FALSE
        ENDIF
        VAR offset := SELF:_getRecordPos(recNo)
        SELF:_wasChanged := TRUE
        RETURN SELF:_oStream:SafeWriteAt(offset, bytes, bytes:Length)

    INTERNAL METHOD _CommitRecCountAndEofDirect(recCount AS DWORD) AS LOGIC
        IF !SELF:_UpdateRecCount(recCount)
            RETURN FALSE
        ENDIF
        DbCommitJournal.Probe("eof", SELF:FullPath)
        RETURN SELF:_putEndOfFileMarker()

    INTERNAL METHOD _FlushDbfStreamDirect() AS VOID
        IF SELF:_oStream != NULL
            IF XSharp.RuntimeState.GetValue<LOGIC>(Set.HardCommit)
                SELF:_oStream:Flush(TRUE)
            ELSE
                SELF:_oStream:Flush(FALSE)
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD ReloadAfterFailedPublication() AS VOID
        IF !SELF:_Header:Read()
            THROW IOException{"Could not reload restored DBF header: " + SELF:FullPath}
        ENDIF
        SELF:_InvalidateInputBuffer()
        SELF:_BufferValid := FALSE
        RETURN

    INTERNAL METHOD _UnlockRecordDirect(recordNbr AS DWORD) AS LOGIC
        IF !SELF:IsOpen
            SELF:_Locks:Remove(recordNbr)
            RETURN TRUE
        ENDIF
        VAR iOffset := SELF:_lockScheme:RecnoOffSet(recordNbr, SELF:_RecordLength, SELF:_HeaderLength)
        VAR unlocked := SELF:_oStream:SafeUnlock(iOffset, SELF:_lockScheme:RecordSize)
        IF unlocked
            SELF:_Locks:Remove(recordNbr)
        ENDIF
        RETURN unlocked

    INTERNAL METHOD _UnlockHeaderDirect() AS LOGIC
        SELF:_HeaderLocked := FALSE
        IF SELF IS IVfpHeaderLock VAR header .AND. header:HasExplicitHeaderLock
            RETURN TRUE
        ENDIF
        IF !SELF:IsOpen
            RETURN TRUE
        ENDIF
        RETURN SELF:_oStream:SafeUnlock(SELF:_lockScheme:Offset, 1)

    INTERNAL METHOD _FindOrOpenBagForCommit(cdxPath AS STRING) AS CdxOrderBag
        VAR bag := SELF:_indexList:FindByPath(cdxPath)
        IF bag != NULL .OR. SELF:HasOtherAreas
            RETURN bag
        ENDIF
        VAR structuralPath := Path.ChangeExtension(SELF:FileName, CdxOrderBag.GetIndexExtFromDbfExt(SELF:FileName))
        VAR isStructural := String.Equals(DbTransactionSession.NormalizePath(structuralPath), cdxPath, StringComparison.OrdinalIgnoreCase)
        VAR orderInfo := DbOrderInfo{}
        orderInfo:BagName := cdxPath
        IF SELF:_indexList:Add(orderInfo, isStructural)
            RETURN SELF:_indexList:FindByPath(cdxPath)
        ENDIF
        RETURN NULL

    INTERNAL VIRTUAL METHOD _CloseDirect() AS LOGIC
        RETURN SELF:Close()

    INTERNAL VIRTUAL METHOD GetActiveTxnTable(createIfMissing AS LOGIC) AS DbfTransactionTable
        RETURN NULL

    INTERNAL METHOD RejectTransactionCommand(operation AS STRING) AS LOGIC
        IF !SELF:IsParticipatingInTransaction
            RETURN FALSE
        ENDIF
        SELF:_dbfError(NULL, 1593u, Gencode.EG_UNSUPPORTED, operation, FALSE)
        RETURN TRUE

    INTERNAL VIRTUAL PROPERTY IsParticipatingInTransaction AS LOGIC GET FALSE

    INTERNAL METHOD GetActiveCdxOverlay(bag AS CdxOrderBag, createIfMissing AS LOGIC) AS CdxTransactionOverlay
        VAR table := SELF:GetActiveTxnTable(createIfMissing)
        IF table == NULL .OR. bag == NULL .OR. String.IsNullOrEmpty(bag:FullPath)
            RETURN NULL
        ENDIF
        IF createIfMissing
            RETURN table:GetOrCreateCdxOverlay(bag)
        ENDIF
        IF table:TryGetCdxOverlay(bag:FullPath, OUT VAR overlay)
            RETURN overlay
        ENDIF
        RETURN NULL
END CLASS

    INTERNAL SEALED CLASS DbfTransactionLevel
        INTERNAL PriorRecords AS Dictionary<DWORD, BYTE[]>
        INTERNAL PriorRebuilds AS Dictionary<STRING, CdxTransactionOverlay>
        INTERNAL SavedRecCount AS LOGIC
        INTERNAL PriorHasStagedRecCount AS LOGIC
        INTERNAL PriorStagedRecCount AS DWORD
        INTERNAL AllocatedMemoBlocks AS HashSet<INT>
        INTERNAL ReplacedMemoBlocks AS HashSet<INT>

        INTERNAL CONSTRUCTOR()
            SELF:PriorRecords := Dictionary<DWORD, BYTE[]>{}
            SELF:AllocatedMemoBlocks := HashSet<INT>{}
            SELF:ReplacedMemoBlocks := HashSet<INT>{}
            RETURN

        INTERNAL METHOD Clear() AS VOID
            SELF:PriorRecords:Clear()
            SELF:PriorRebuilds?.Clear()
            SELF:SavedRecCount := FALSE
            SELF:PriorHasStagedRecCount := FALSE
            SELF:PriorStagedRecCount := 0
            SELF:AllocatedMemoBlocks:Clear()
            SELF:ReplacedMemoBlocks:Clear()
            RETURN
    END CLASS

    /// <summary>Buffers uncommitted DBF, CDX, FPT, and lock state for a DBFCDX table in one DataSession.</summary>
    INTERNAL CLASS DbfTransactionTable IMPLEMENTS IDbTransactionParticipant
        PRIVATE _session AS DataSession
        PRIVATE _canonicalPath AS STRING
        PRIVATE _isTemporary AS LOGIC
        PROTECTED _stagedRecords AS Dictionary<DWORD, BYTE[]>
        PRIVATE _hasStagedRecCount AS LOGIC
        PRIVATE _committedRecCount AS DWORD
        PRIVATE _stagedRecCount AS DWORD
        PRIVATE _levels AS DbfTransactionLevel[]
        PRIVATE _cdxOverlays AS Dictionary<STRING, CdxTransactionOverlay>
        PRIVATE _lockedRecords AS Dictionary<DWORD, DBFCDX>
        PRIVATE _headerLockOwner AS DBFCDX
        PRIVATE _fileLockOwner AS DBFCDX
        PRIVATE _borrowed AS Dictionary<DBFCDX, HashSet<DWORD>>
        PRIVATE _detachedOwners AS List<DBFCDX>
        PRIVATE _isCommitting AS LOGIC
        PRIVATE _finalized AS LOGIC
        PROTECTED _preparedRdd AS DBFCDX
        PRIVATE _journal AS DbCommitJournal
        PRIVATE _rebuildStreams AS List<FileStream>

        PUBLIC PROPERTY CanonicalPath AS STRING GET SELF:_canonicalPath
        PUBLIC PROPERTY IsTemporary AS LOGIC GET SELF:_isTemporary
        INTERNAL PROPERTY HasStagedRecCount AS LOGIC GET SELF:_hasStagedRecCount
        INTERNAL PROPERTY StagedRecCount AS DWORD GET SELF:_stagedRecCount
        INTERNAL PROPERTY IsCommitting AS LOGIC GET SELF:_isCommitting .OR. SELF:_finalized

        INTERNAL CONSTRUCTOR(session AS DataSession, canonicalPath AS STRING, isTemporary AS LOGIC)
            SELF:_session := session
            SELF:_canonicalPath := DbTransactionSession.NormalizePath(canonicalPath)
            SELF:_isTemporary := isTemporary
            SELF:_stagedRecords := Dictionary<DWORD, BYTE[]>{}
            SELF:_levels := DbfTransactionLevel[]{DbTransactionSession.MaxNestingLevel}
            SELF:_cdxOverlays := Dictionary<STRING, CdxTransactionOverlay>{StringComparer.OrdinalIgnoreCase}
            SELF:_lockedRecords := Dictionary<DWORD, DBFCDX>{}
            SELF:_detachedOwners := List<DBFCDX>{}
            RETURN

        PRIVATE METHOD GetOrCreateFrame(level AS INT) AS DbfTransactionLevel
            VAR idx := level - 1
            VAR frame := SELF:_levels[idx]
            IF frame == NULL
                frame := DbfTransactionLevel{}
                SELF:_levels[idx] := frame
            ENDIF
            RETURN frame

        INTERNAL METHOD TryGetRecord(recNo AS DWORD, recordBytes OUT BYTE[]) AS LOGIC
            RETURN SELF:_stagedRecords:TryGetValue(recNo, OUT recordBytes)

        PRIVATE _operationOverlays AS HashSet<CdxTransactionOverlay>
        PRIVATE _operationBags AS HashSet<CdxOrderBag>
        PRIVATE _operationRecords AS Dictionary<DWORD, BYTE[]>
        PRIVATE _operationCount AS DWORD
        PRIVATE _operationCommittedCount AS DWORD
        PRIVATE _operationHasCount AS LOGIC
        PRIVATE _operationAllocatedMemo AS List<INT>
        PRIVATE _operationReplacedMemo AS List<INT>

        INTERNAL METHOD BeginOperation() AS LOGIC
            IF SELF:_operationOverlays != NULL
                RETURN FALSE
            ENDIF
            SELF:_operationOverlays := HashSet<CdxTransactionOverlay>{}
            SELF:_operationRecords := Dictionary<DWORD, BYTE[]>{}
            SELF:_operationBags := HashSet<CdxOrderBag>{}
            SELF:_operationCount := SELF:_stagedRecCount
            SELF:_operationCommittedCount := SELF:_committedRecCount
            SELF:_operationHasCount := SELF:_hasStagedRecCount
            RETURN TRUE

        INTERNAL METHOD TrackIndexOperation(bag AS CdxOrderBag, overlay AS CdxTransactionOverlay) AS VOID
            IF SELF:_operationOverlays != NULL
                SELF:_operationBags:Add(bag)
                IF SELF:_operationOverlays:Add(overlay)
                    overlay:BeginOperation()
                ENDIF
            ENDIF
            RETURN

        INTERNAL METHOD FinishOperation(accepted AS LOGIC) AS VOID
            TRY
                FOREACH VAR overlay IN SELF:_operationOverlays
                    overlay:FinishOperation(accepted)
                NEXT
                IF !accepted
                    FOREACH VAR bag IN SELF:_operationBags
                        bag:DiscardTransactionPages()
                    NEXT
                    FOREACH VAR entry IN SELF:_operationRecords
                        IF entry:Value == NULL
                            SELF:_stagedRecords:Remove(entry:Key)
                        ELSE
                            SELF:_stagedRecords[entry:Key] := entry:Value
                        ENDIF
                    NEXT
                    SELF:_stagedRecCount := SELF:_operationCount
                    SELF:_committedRecCount := SELF:_operationCommittedCount
                    SELF:_hasStagedRecCount := SELF:_operationHasCount
                    VAR frame := SELF:GetOrCreateFrame(SELF:_session:TransactionSession:Level)
                    IF SELF:_operationReplacedMemo != NULL
                        frame:ReplacedMemoBlocks:ExceptWith(SELF:_operationReplacedMemo)
                    ENDIF
                    IF SELF:_operationAllocatedMemo != NULL
                        VAR rdd := SELF:FindWritableRdd()
                        IF rdd != NULL .AND. rdd:Memo IS FPTMemo VAR memo .AND. memo:IsOpen
                            FOREACH VAR block IN SELF:_operationAllocatedMemo
                                frame:AllocatedMemoBlocks:Remove(block)
                                memo:_area:DeleteBlock(block)
                            NEXT
                        ENDIF
                    ENDIF
                ENDIF
            FINALLY
                SELF:_operationAllocatedMemo := NULL
                SELF:_operationReplacedMemo := NULL
                SELF:_operationBags := NULL
                SELF:_operationOverlays := NULL
                SELF:_operationRecords := NULL
            END TRY
            RETURN

        INTERNAL METHOD StageRecord(recNo AS DWORD, recordBytes AS BYTE[], level AS INT) AS VOID
            VAR frame := SELF:GetOrCreateFrame(level)
            IF !frame:PriorRecords:ContainsKey(recNo)
                IF SELF:_stagedRecords:TryGetValue(recNo, OUT VAR prevBytes)
                    frame:PriorRecords[recNo] := prevBytes
                ELSE
                    frame:PriorRecords[recNo] := NULL
                ENDIF
            ENDIF
            IF SELF:_operationRecords != NULL .AND. !SELF:_operationRecords:ContainsKey(recNo)
                SELF:_stagedRecords:TryGetValue(recNo, OUT VAR operationRecord)
                SELF:_operationRecords:Add(recNo, operationRecord)
            ENDIF
            SELF:_stagedRecords[recNo] := (BYTE[])recordBytes:Clone()
            RETURN

        INTERNAL METHOD StageRecCount(newRecCount AS DWORD, committedRecCount AS DWORD, level AS INT) AS VOID
            VAR frame := SELF:GetOrCreateFrame(level)
            IF !frame:SavedRecCount
                frame:SavedRecCount := TRUE
                frame:PriorHasStagedRecCount := SELF:_hasStagedRecCount
                frame:PriorStagedRecCount := SELF:_stagedRecCount
            ENDIF
            IF !SELF:_hasStagedRecCount
                SELF:_committedRecCount := committedRecCount
                SELF:_hasStagedRecCount := TRUE
            ENDIF
            SELF:_stagedRecCount := newRecCount
            RETURN

        INTERNAL METHOD TrackAllocatedMemo(blockNo AS INT, level AS INT) AS VOID
            IF blockNo > 0 .AND. level >= 1
                IF SELF:GetOrCreateFrame(level):AllocatedMemoBlocks:Add(blockNo) .AND. SELF:_operationOverlays != NULL
                    IF SELF:_operationAllocatedMemo == NULL
                        SELF:_operationAllocatedMemo := List<INT>{}
                    ENDIF
                    SELF:_operationAllocatedMemo:Add(blockNo)
                ENDIF
            ENDIF
            RETURN

        INTERNAL METHOD TrackReplacedMemo(blockNo AS INT, level AS INT) AS VOID
            IF blockNo > 0 .AND. level >= 1
                IF SELF:GetOrCreateFrame(level):ReplacedMemoBlocks:Add(blockNo) .AND. SELF:_operationOverlays != NULL
                    IF SELF:_operationReplacedMemo == NULL
                        SELF:_operationReplacedMemo := List<INT>{}
                    ENDIF
                    SELF:_operationReplacedMemo:Add(blockNo)
                ENDIF
            ENDIF
            RETURN

        INTERNAL METHOD TryGetCdxOverlay(cdxPath AS STRING, overlay OUT CdxTransactionOverlay) AS LOGIC
            IF String.IsNullOrEmpty(cdxPath)
                overlay := NULL
                RETURN FALSE
            ENDIF
            RETURN SELF:_cdxOverlays:TryGetValue(cdxPath, OUT overlay)

        INTERNAL METHOD GetOrCreateCdxOverlay(bag AS CdxOrderBag) AS CdxTransactionOverlay
            VAR normalized := bag:FullPath
            IF !SELF:_cdxOverlays:TryGetValue(normalized, OUT VAR overlay)
                VAR baseRootVersion := bag:ReadDiskRootVersionDirect(TRUE)
                VAR streamLen := bag:Length
                overlay := CdxTransactionOverlay{normalized, baseRootVersion, streamLen}
                SELF:_cdxOverlays[normalized] := overlay
            ENDIF
            RETURN overlay

        INTERNAL PROPERTY HasRebuiltIndexes AS LOGIC GET SELF:_cdxOverlays:Values:Any({overlay => overlay:Replacement != NULL})

        // Commit can reopen detached indexes only while the writer is standalone.
        INTERNAL METHOD HasOpenIndexes(indexes AS CdxOrderBagList) AS LOGIC
            RETURN SELF:_cdxOverlays:Keys:All({path => indexes:FindByPath(path) != NULL})

        INTERNAL METHOD StageRebuiltIndex(bag AS CdxOrderBag, stream AS FileStream, level AS INT) AS VOID
            VAR path := bag:FullPath
            VAR frame := SELF:GetOrCreateFrame(level)
            IF frame:PriorRebuilds == NULL
                frame:PriorRebuilds := Dictionary<STRING, CdxTransactionOverlay>{StringComparer.OrdinalIgnoreCase}
            ENDIF
            SELF:_cdxOverlays:TryGetValue(path, OUT VAR previous)
            IF !frame:PriorRebuilds:ContainsKey(path)
                frame:PriorRebuilds:Add(path, previous)
            ENDIF
            VAR version := IIF(previous != NULL, previous:BaseRootVersion, bag:ReadDiskRootVersionDirect(TRUE))
            VAR overlay := CdxTransactionOverlay{path, version, stream:Length}
            overlay:BaseLength := bag:Length
            overlay:Replacement := stream
            SELF:_cdxOverlays[path] := overlay
            IF SELF:_rebuildStreams == NULL
                SELF:_rebuildStreams := List<FileStream>{}
            ENDIF
            SELF:_rebuildStreams:Add(stream)
            RETURN

        INTERNAL PROPERTY HasRecordLocks AS LOGIC GET SELF:_lockedRecords:Count != 0

        INTERNAL METHOD RetainedLockOwner(record AS DWORD, fileLock AS LOGIC) AS DBFCDX
            IF fileLock
                RETURN SELF:_fileLockOwner
            ENDIF
            IF record == 0
                RETURN SELF:_headerLockOwner
            ENDIF
            SELF:_lockedRecords:TryGetValue(record, OUT VAR owner)
            RETURN owner

        INTERNAL METHOD HasRecordLock(recNo AS DWORD) AS LOGIC
            RETURN SELF:_lockedRecords:ContainsKey(recNo)

        INTERNAL METHOD BorrowRecordLock(aliasRdd AS DBFCDX, recNo AS DWORD) AS VOID
            IF SELF:_lockedRecords:TryGetValue(recNo, OUT VAR owner) .AND. Object.ReferenceEquals(owner, aliasRdd)
                RETURN
            ENDIF
            SELF:_borrowed ??= Dictionary<DBFCDX, HashSet<DWORD>>{}
            IF !SELF:_borrowed:TryGetValue(aliasRdd, OUT VAR records)
                records := HashSet<DWORD>{}
                SELF:_borrowed:Add(aliasRdd, records)
            ENDIF
            records:Add(recNo)
            RETURN

        INTERNAL PROPERTY HasFileLock AS LOGIC GET SELF:_fileLockOwner != NULL

        INTERNAL METHOD ReclaimFileLock(owner AS DBFCDX) AS LOGIC
            IF !Object.ReferenceEquals(SELF:_fileLockOwner, owner)
                RETURN FALSE
            ENDIF
            SELF:_fileLockOwner := NULL
            RETURN TRUE

        INTERNAL METHOD RetainFileLock(owner AS DBFCDX) AS VOID
            SELF:_fileLockOwner := owner
            RETURN

        INTERNAL METHOD AdoptRecordLock(owner AS DBFCDX, recNo AS DWORD) AS VOID
            IF !SELF:_lockedRecords:ContainsKey(recNo)
                SELF:_lockedRecords[recNo] := owner
            ENDIF
            RETURN

        INTERNAL PROPERTY HasHeaderLock AS LOGIC GET SELF:_headerLockOwner != NULL

        INTERNAL METHOD OwnsHeaderLock(owner AS DBFCDX) AS LOGIC
            RETURN Object.ReferenceEquals(SELF:_headerLockOwner, owner)

        INTERNAL METHOD AdoptHeaderLock(owner AS DBFCDX) AS VOID
            IF SELF:_headerLockOwner == NULL
                SELF:_headerLockOwner := owner
            ENDIF
            RETURN

        INTERNAL METHOD OwnsAnyLock(rdd AS DBFCDX) AS LOGIC
            IF Object.ReferenceEquals(SELF:_headerLockOwner, rdd) .OR. Object.ReferenceEquals(SELF:_fileLockOwner, rdd)
                RETURN TRUE
            ENDIF
            FOREACH VAR owner IN SELF:_lockedRecords:Values
                IF Object.ReferenceEquals(owner, rdd)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE

        INTERNAL PROPERTY HasParkedOwner AS LOGIC GET SELF:_detachedOwners:Count != 0

        INTERNAL METHOD ParkDetachedOwner(rdd AS DBFCDX) AS VOID
            IF rdd != NULL .AND. !SELF:_detachedOwners:Contains(rdd)
                SELF:_detachedOwners:Add(rdd)
            ENDIF
            RETURN

        INTERNAL METHOD TakeParkedOwner(requestShared AS LOGIC) AS DBFCDX
            FOR VAR index := 0 TO SELF:_detachedOwners:Count - 1
                VAR owner := SELF:_detachedOwners[index]
                IF !owner:Shared .OR. !requestShared
                    SELF:_detachedOwners:RemoveAt(index)
                    RETURN owner
                ENDIF
            NEXT
            RETURN NULL

        PUBLIC METHOD OnBeginLevel(level AS INT) AS VOID
            // Allocate undo state only on the first write at this level.
            RETURN

        PUBLIC METHOD OnCommitNestedLevel(level AS INT) AS VOID
            VAR child := SELF:_levels[level - 1]
            IF child != NULL
                VAR parent := SELF:GetOrCreateFrame(level - 1)
                FOREACH VAR entry IN child:PriorRecords
                    IF !parent:PriorRecords:ContainsKey(entry:Key)
                        parent:PriorRecords[entry:Key] := entry:Value
                    ENDIF
                NEXT
                IF child:SavedRecCount .AND. !parent:SavedRecCount
                    parent:SavedRecCount := TRUE
                    parent:PriorHasStagedRecCount := child:PriorHasStagedRecCount
                    parent:PriorStagedRecCount := child:PriorStagedRecCount
                ENDIF
                FOREACH VAR blk IN child:AllocatedMemoBlocks
                    parent:AllocatedMemoBlocks:Add(blk)
                NEXT
                FOREACH VAR blk IN child:ReplacedMemoBlocks
                    parent:ReplacedMemoBlocks:Add(blk)
                NEXT
                IF child:PriorRebuilds != NULL
                    IF parent:PriorRebuilds == NULL
                        parent:PriorRebuilds := Dictionary<STRING, CdxTransactionOverlay>{StringComparer.OrdinalIgnoreCase}
                    ENDIF
                    FOREACH VAR entry IN child:PriorRebuilds
                        entry:Value?:OnCommitNestedLevel(level)
                        IF !parent:PriorRebuilds:ContainsKey(entry:Key)
                            parent:PriorRebuilds:Add(entry:Key, entry:Value)
                        ENDIF
                    NEXT
                ENDIF
                child:Clear()
            ENDIF
            FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                overlay:OnCommitNestedLevel(level)
            NEXT
            RETURN

        PUBLIC METHOD OnRollbackLevel(level AS INT) AS VOID
            // Restore logical state first. Keep the frame until every table has succeeded.
            DbCommitJournal.Probe("undo", SELF:_canonicalPath)
            VAR frame := SELF:_levels[level - 1]
            IF frame != NULL
                FOREACH VAR entry IN frame:PriorRecords
                    IF entry:Value == NULL
                        SELF:_stagedRecords:Remove(entry:Key)
                    ELSE
                        SELF:_stagedRecords[entry:Key] := entry:Value
                    ENDIF
                NEXT
                IF frame:SavedRecCount
                    SELF:_hasStagedRecCount := frame:PriorHasStagedRecCount
                    SELF:_stagedRecCount := frame:PriorStagedRecCount
                ENDIF
                IF frame:PriorRebuilds != NULL
                    FOREACH VAR entry IN frame:PriorRebuilds
                        IF entry:Value == NULL
                            SELF:_cdxOverlays:Remove(entry:Key)
                        ELSE
                            SELF:_cdxOverlays[entry:Key] := entry:Value
                        ENDIF
                    NEXT
                ENDIF
            ENDIF
            FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                overlay:OnRollbackLevel(level)
            NEXT
            RETURN

        PUBLIC METHOD CompleteRollback(level AS INT) AS VOID
            VAR frame := SELF:_levels[level - 1]
            IF frame != NULL
                SELF:FreeMemos(frame:AllocatedMemoBlocks)
                frame:Clear()
            ENDIF
            IF level == 1
                SELF:_finalized := TRUE
                SELF:ReleaseResources(DbCleanup{})
            ENDIF
            RETURN

        PUBLIC METHOD PrepareCommit(context AS DbCommitContext) AS VOID
            VAR rdd := SELF:FindWritableRdd()
            IF rdd == NULL .OR. rdd:ReadOnly
                THROW Error{"No writable handle available to commit transaction for " + SELF:_canonicalPath}
            ENDIF
            SELF:_preparedRdd := rdd
            USING VAR access := rdd:PublicationGate:OpenAccess(SELF:_session, SELF:_canonicalPath, TRUE, rdd)
            context:RegisterTarget(SELF:_canonicalPath, rdd)
            context:Reserve(SELF:_canonicalPath, { => rdd:PublicationGate:ReserveForCommit(context, SELF:_session, SELF:_canonicalPath, rdd) })
            SELF:_journal := DbCommitJournal{} {Context := context}
            IF DbTransactionManager.TransactionDurability
                context:RegisterDurableFile(rdd:Stream:FileStream)
                IF rdd:Memo IS FPTMemo VAR fpt .AND. fpt:IsOpen
                    context:RegisterDurableFile(rdd:RequireFileStream(fpt:_oStream), rdd:Stream:FileName)
                ENDIF
            ENDIF
            SELF:_isCommitting := TRUE
            TRY
                IF !rdd:HoldsFileWriteProtection .AND. !SELF:HasFileLock
                    FOREACH VAR record IN SELF:_stagedRecords:Keys
                        IF !SELF:_lockedRecords:ContainsKey(record)
                            THROW IOException{"Transaction lost its record lock: " + SELF:_canonicalPath}
                        ENDIF
                    NEXT
                    IF SELF:_hasStagedRecCount .AND. !SELF:HasHeaderLock
                        THROW IOException{"Transaction lost its append lock: " + SELF:_canonicalPath}
                    ENDIF
                ENDIF
                IF SELF:_hasStagedRecCount .AND. rdd:GetCommittedRecordCount() != SELF:_committedRecCount
                    THROW IOException{"Committed record count changed during transaction: " + SELF:_canonicalPath}
                ENDIF
                IF SELF:_levels[0] != NULL .AND. SELF:_levels[0]:AllocatedMemoBlocks:Count > 0
                    IF !(rdd:Memo IS FPTMemo VAR memo) .OR. !memo:IsOpen
                        THROW IOException{"Could not flush transaction memo file: " + SELF:_canonicalPath}
                    ENDIF
                    DbCommitJournal.Probe("memo.flush", SELF:_canonicalPath)
                    memo:_oStream:Flush(DbTransactionManager.TransactionDurability .OR. RuntimeState.GetValue<LOGIC>(Set.HardCommit))
                ENDIF
                FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                    VAR bag := rdd:_FindOrOpenBagForCommit(overlay:CanonicalPath)
                    IF bag == NULL
                        THROW Error{"Could not open index bag for transaction commit: " + overlay:CanonicalPath}
                    ENDIF
                    context:RegisterLock(overlay:CanonicalPath, { => SELF:PrepareIndex(context, overlay, bag) })
                NEXT
            FINALLY
                SELF:_isCommitting := FALSE
            END TRY
            RETURN

        PUBLIC VIRTUAL METHOD RegisterDependencies(context AS DbCommitContext) AS VOID
            RETURN

        PUBLIC VIRTUAL METHOD ValidateCommit() AS VOID
            RETURN

        PRIVATE METHOD PrepareIndex(context AS DbCommitContext, overlay AS CdxTransactionOverlay, bag AS CdxOrderBag) AS VOID
            SELF:_isCommitting := TRUE
            TRY
                IF SELF:_preparedRdd:HasOtherAreas
                    bag:CheckIndexGeneration()
                ENDIF
                bag:AcquireForCommit(context, SELF:_canonicalPath)
                overlay:PreparedBag := bag
                bag:PrepareTransactionView(overlay)
            FINALLY
                SELF:_isCommitting := FALSE
            END TRY
            RETURN

        PUBLIC VIRTUAL METHOD AbortPrepare() AS VOID
            FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                overlay:PreparedBag := NULL
            NEXT
            RETURN

        PUBLIC METHOD Commit() AS VOID
            VAR rdd := SELF:_preparedRdd
            SELF:_isCommitting := TRUE
            TRY
                VAR sortedRecs := SELF:_stagedRecords:Keys:ToArray()
                System.Array.Sort(sortedRecs)
                VAR dbfFile := rdd:Stream:FileStream
                VAR durable := DbTransactionManager.TransactionDurability
                IF durable
                    // Persist one batch of original record images before the first write.
                    FOREACH VAR recNo IN sortedRecs
                        SELF:_journal:Capture(dbfFile, rdd:_getRecordPos(recNo), SELF:_stagedRecords[recNo]:Length, FALSE, TRUE)
                    NEXT
                    SELF:_journal:Context:SealDurable()
                ENDIF
                FOREACH VAR recNo IN sortedRecs
                    VAR bytes := SELF:_stagedRecords[recNo]
                    IF !durable
                        SELF:_journal:Capture(dbfFile, rdd:_getRecordPos(recNo), bytes:Length)
                    ENDIF
                    DbCommitJournal.Probe("record", SELF:_canonicalPath)
                    IF !rdd:_WriteCommittedRecordDirect(recNo, bytes)
                        THROW IOException{"Failed to commit DBF record for " + SELF:_canonicalPath}
                    ENDIF
                NEXT
                IF SELF:_hasStagedRecCount
                    SELF:_journal:Capture(dbfFile, 0, DbfHeader.SIZE)
                    VAR eofOffset := rdd:_getRecordPos((INT64)SELF:_stagedRecCount + 1)
                    SELF:_journal:Capture(dbfFile, eofOffset, Math.Max((INT64)1, rdd:Stream:Length - eofOffset))
                    DbCommitJournal.Probe("header", SELF:_canonicalPath)
                    IF !rdd:_CommitRecCountAndEofDirect(SELF:_stagedRecCount)
                        THROW IOException{"Failed to commit DBF record count for " + SELF:_canonicalPath}
                    ENDIF
                ENDIF
                DbCommitJournal.Probe("dbf.flush", SELF:_canonicalPath)
                rdd:_FlushDbfStreamDirect()
                FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                    VAR bag := overlay:PreparedBag
                    bag:WriteCommitPages(overlay, SELF:_journal)
                NEXT
            FINALLY
                SELF:_isCommitting := FALSE
            END TRY
            RETURN

        PUBLIC METHOD RestoreCommit() AS VOID
            IF SELF:_journal != NULL
                SELF:_isCommitting := TRUE
                TRY
                    SELF:_journal:Restore()
                    SELF:_preparedRdd:ReloadAfterFailedPublication()
                    FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                        overlay:PreparedBag:RefreshFromCurrentStorage(SELF:_preparedRdd:HasOtherAreas)
                        overlay:PreparedBag:PublishIndexGeneration()
                    NEXT
                FINALLY
                    SELF:_isCommitting := FALSE
                END TRY
            ENDIF
            RETURN

        PUBLIC METHOD CompleteCommit() AS VOID
            SELF:_finalized := TRUE
            IF SELF:_preparedRdd?:_failedIndexes != NULL
                FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                    IF overlay:Replacement != NULL
                        SELF:_preparedRdd:_failedIndexes:Remove(overlay:CanonicalPath)
                    ENDIF
                NEXT
            ENDIF
            VAR cleanup := DbCleanup{}
            cleanup:Run({ => SELF:AbortPrepare() })
            cleanup:Run({ => SELF:ReleaseReplacedMemos() })
            SELF:ReleaseResources(cleanup)
            RETURN

        PRIVATE METHOD ReleaseReplacedMemos() AS VOID
            IF SELF:_levels[0] != NULL
                SELF:FreeMemos(SELF:_levels[0]:ReplacedMemoBlocks)
            ENDIF
            RETURN

        PRIVATE METHOD FreeMemos(blocks AS HashSet<INT>) AS VOID
            IF blocks:Count == 0
                RETURN
            ENDIF
            VAR rdd := SELF:FindWritableRdd()
            IF rdd == NULL .OR. !(rdd:Memo IS FPTMemo VAR memo) .OR. !memo:IsOpen
                THROW IOException{"Missing memo handle for " + SELF:_canonicalPath}
            ENDIF
            FOREACH VAR block IN blocks:ToArray()
                DbCommitJournal.Probe("memo.delete", SELF:_canonicalPath)
                // The range can become reusable before an unlock error reaches
                // the caller. A cleanup retry must never retire its new owner.
                blocks:Remove(block)
                IF !rdd:RetireMemoBlock(block)
                    THROW IOException{"Failed to release memo block for " + SELF:_canonicalPath}
                ENDIF
            NEXT
            memo:Flush()
            RETURN

        PUBLIC METHOD DiscardOnClose() AS VOID
            SELF:_finalized := TRUE
            SELF:ReleaseResources(DbCleanup{})
            RETURN

        PRIVATE METHOD ReleaseResources(cleanup AS DbCleanup) AS VOID
            SELF:_stagedRecords:Clear()
            SELF:_hasStagedRecCount := FALSE
            SELF:_cdxOverlays:Clear()
            SELF:_preparedRdd := NULL
            IF SELF:_journal != NULL
                cleanup:Run({ =>
                    SELF:_journal:Dispose()
                    SELF:_journal := NULL
                })
            ENDIF
            IF SELF:_rebuildStreams != NULL
                FOREACH VAR stream IN SELF:_rebuildStreams:ToArray()
                    cleanup:Run({ =>
                        stream:Dispose()
                        SELF:_rebuildStreams:Remove(stream)
                    })
                NEXT
            ENDIF
            SELF:ReleaseAllLocks(cleanup)
            // A retry can still require the parked stream for locks or memo blocks.
            cleanup:Check()
            FOREACH VAR owner IN SELF:_detachedOwners:ToArray()
                TRY
                    IF owner:Stream != NULL
                        DbCommitJournal.Probe("close", SELF:_canonicalPath)
                        IF !owner:_CloseDirect() .AND. owner:Stream != NULL
                            THROW IOException{"Could not close detached table " + SELF:_canonicalPath}
                        ENDIF
                    ENDIF
                    SELF:_detachedOwners:Remove(owner)
                CATCH ex AS Exception
                    cleanup:Add(ex)
                END TRY
            NEXT
            cleanup:Check()
            RETURN

        PRIVATE METHOD FindWritableRdd() AS DBFCDX
            LOCAL fallback := NULL AS DBFCDX
            IF SELF:_session != NULL
                FOREACH VAR areaNo IN SELF:_session:OpenAliases:Values
                    VAR item := SELF:_session:GetRDD(areaNo)
                    IF item IS DBFCDX VAR owner .AND. item IS IDbTransactableRdd .AND. !owner:IsAttachedReader .AND. ;
                       String.Equals(owner:FullPath, SELF:_canonicalPath, StringComparison.OrdinalIgnoreCase)
                        IF !owner:ReadOnly
                            RETURN owner
                        ENDIF
                        fallback := owner
                    ENDIF
                NEXT
            ENDIF
            FOREACH VAR detached IN SELF:_detachedOwners
                IF !detached:ReadOnly
                    RETURN detached
                ENDIF
                IF fallback == NULL
                    fallback := detached
                ENDIF
            NEXT
            RETURN fallback

        PRIVATE METHOD ReleaseAllLocks(cleanup AS DbCleanup) AS VOID
            IF SELF:_borrowed != NULL
                FOREACH VAR aliasLocks IN SELF:_borrowed
                    FOREACH VAR recNo IN aliasLocks:Value
                        aliasLocks:Key:ForgetBorrowedLock(recNo)
                    NEXT
                NEXT
                SELF:_borrowed := NULL
            ENDIF
            IF SELF:_fileLockOwner != NULL
                TRY
                    // A shared buffered write can use another alias's live FLOCK.
                    // Only release protection handed off by an actual unlock.
                    IF !SELF:_fileLockOwner:HoldsFileWriteProtection
                        DbCommitJournal.Probe("unlock.file", SELF:_canonicalPath)
                        IF !SELF:_fileLockOwner:ReleaseFileProtection()
                            THROW IOException{"Could not release file lock on " + SELF:_canonicalPath}
                        ENDIF
                    ENDIF
                    SELF:_fileLockOwner := NULL
                CATCH ex AS Exception
                    cleanup:Add(ex)
                END TRY
            ENDIF
            FOREACH VAR entry IN SELF:_lockedRecords:ToArray()
                TRY
                    IF entry:Value:KeepRecordLock(entry:Key, SELF:_session:TransactionSession:LastOutcome == DbTransactionOutcome.Committed)
                        SELF:_lockedRecords:Remove(entry:Key)
                        LOOP
                    ENDIF
                    DbCommitJournal.Probe("unlock.record", SELF:_canonicalPath)
                    IF !entry:Value:_UnlockRecordDirect(entry:Key)
                        THROW IOException{"Could not release record lock on " + SELF:_canonicalPath}
                    ENDIF
                    SELF:_lockedRecords:Remove(entry:Key)
                CATCH ex AS Exception
                    cleanup:Add(ex)
                END TRY
            NEXT
            IF SELF:_headerLockOwner != NULL
                TRY
                    DbCommitJournal.Probe("unlock.header", SELF:_canonicalPath)
                    IF !SELF:_headerLockOwner:_UnlockHeaderDirect()
                        THROW IOException{"Could not release header lock on " + SELF:_canonicalPath}
                    ENDIF
                    SELF:_headerLockOwner := NULL
                CATCH ex AS Exception
                    cleanup:Add(ex)
                END TRY
            ENDIF
            RETURN
    END CLASS

END NAMESPACE
