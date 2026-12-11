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

    INTERNAL SEALED CLASS VfpPublicationGate
        PRIVATE STATIC INITONLY _gates := Dictionary<STRING, WeakReference<VfpPublicationGate>>{StringComparer.OrdinalIgnoreCase} AS Dictionary<STRING, WeakReference<VfpPublicationGate>>
        PRIVATE STATIC _registrations AS INT
        PRIVATE _owner AS DataSession
        PRIVATE _active AS INT
        INTERNAL PROPERTY Generation AS INT AUTO GET PRIVATE SET

        INTERNAL STATIC METHOD ForPath(path AS STRING) AS VfpPublicationGate
            BEGIN LOCK _gates
                IF _gates:TryGetValue(path, OUT VAR existing) .AND. existing:TryGetTarget(OUT VAR gate)
                    RETURN gate
                ENDIF
                _registrations += 1
                IF _registrations == 256
                    _registrations := 0
                    VAR expired := List<STRING>{}
                    FOREACH VAR entry IN _gates
                        IF !entry:Value:TryGetTarget(OUT VAR _)
                            expired:Add(entry:Key)
                        ENDIF
                    NEXT
                    FOREACH VAR key IN expired
                        _gates:Remove(key)
                    NEXT
                ENDIF
                VAR created := VfpPublicationGate{}
                _gates[path] := WeakReference<VfpPublicationGate>{created}
                RETURN created
            END LOCK

        INTERNAL METHOD Enter(session AS DataSession, lease OUT VfpPublicationAccess) AS LOGIC
            lease := VfpPublicationAccess{}
            BEGIN LOCK SELF
                IF SELF:_owner != NULL
                    RETURN Object.ReferenceEquals(SELF:_owner, session)
                ENDIF
                SELF:_active += 1
                lease := VfpPublicationAccess{SELF}
            END LOCK
            RETURN TRUE

        INTERNAL METHOD Leave() AS VOID
            BEGIN LOCK SELF
                SELF:_active -= 1
                System.Threading.Monitor.PulseAll(SELF)
            END LOCK
            RETURN

        INTERNAL METHOD Reserve(session AS DataSession, path AS STRING) AS VOID
            VAR timer := LockTimer{}
            timer:Start()
            BEGIN LOCK SELF
                DO WHILE SELF:_owner != NULL .OR. SELF:_active != 0
                    timer:TimeOut(path, 0, 0)
                    System.Threading.Monitor.Wait(SELF, 10)
                ENDDO
                SELF:_owner := session
            END LOCK
            RETURN

        INTERNAL METHOD Release() AS VOID
            BEGIN LOCK SELF
                SELF:Generation += 1
                SELF:_owner := NULL
                System.Threading.Monitor.PulseAll(SELF)
            END LOCK
            RETURN
    END CLASS

    INTERNAL STRUCTURE VfpPublicationAccess IMPLEMENTS IDisposable
        PRIVATE _gate AS VfpPublicationGate

        INTERNAL CONSTRUCTOR(gate AS VfpPublicationGate)
            SELF:_gate := gate
            RETURN

        PUBLIC METHOD Dispose() AS VOID
            SELF:_gate?:Leave()
            RETURN
    END STRUCTURE

    INTERNAL STRUCTURE VfpBeforeImage
        INTERNAL Stream AS FileStream
        INTERNAL Offset AS INT64
        INTERNAL Bytes AS BYTE[]
        INTERNAL SpoolOffset AS INT64
        INTERNAL Count AS INT
    END STRUCTURE

    INTERNAL SEALED CLASS VfpCommitJournal IMPLEMENTS IDisposable
        [ThreadStatic];
        PRIVATE STATIC CommitFault AS Action<STRING, LOGIC>

        INTERNAL STATIC METHOD SetCommitFault(callback AS Action<STRING, LOGIC>) AS VOID
            CommitFault := callback
            RETURN
        PRIVATE INITONLY _entries := List<VfpBeforeImage>{} AS List<VfpBeforeImage>
        PRIVATE _spool AS FileStream
        PRIVATE INITONLY _lengths := Dictionary<FileStream, INT64>{} AS Dictionary<FileStream, INT64>
        PRIVATE INITONLY _resize := HashSet<FileStream>{} AS HashSet<FileStream>

        INTERNAL METHOD Capture(stream AS FileStream, offset AS INT64, length AS INT64, spool := FALSE AS LOGIC) AS VOID
            CommitFault?:Invoke(stream:Name, FALSE)
            VAR currentLength := stream:Length
            IF !SELF:_lengths:ContainsKey(stream)
                SELF:_lengths:Add(stream, currentLength)
            ENDIF
            IF offset + length > currentLength
                SELF:_resize:Add(stream)
            ENDIF
            VAR available := (INT)Math.Max((INT64)0, Math.Min(length, currentLength - offset))
            IF available > 0
                VAR bytes := BYTE[]{available}
                IF !stream:SafeReadAt(offset, bytes, available)
                    THROW IOException{"Could not read transaction before-image: " + stream:Name}
                ENDIF
                VAR entry := VfpBeforeImage{} {Stream := stream, Offset := offset, Count := available}
                IF spool
                    IF SELF:_spool == NULL
                        VAR name := Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
                        SELF:_spool := FileStream{name, FileMode.CreateNew, FileAccess.ReadWrite, FileShare.None, 4096, FileOptions.DeleteOnClose}
                    ENDIF
                    entry:SpoolOffset := SELF:_spool:Length
                    IF !SELF:_spool:SafeWriteAt(entry:SpoolOffset, bytes, available)
                        THROW IOException{"Could not save an index before-image: " + stream:Name}
                    ENDIF
                ELSE
                    entry:Bytes := bytes
                ENDIF
                SELF:_entries:Add(entry)
            ENDIF
            RETURN

        INTERNAL METHOD Restore() AS VOID
            FOR VAR index := SELF:_entries:Count - 1 DOWNTO 0
                VAR entry := SELF:_entries[index]
                CommitFault?:Invoke(entry:Stream:Name, TRUE)
                VAR bytes := entry:Bytes
                IF bytes == NULL
                    bytes := BYTE[]{entry:Count}
                    IF !SELF:_spool:SafeReadAt(entry:SpoolOffset, bytes, entry:Count)
                        THROW IOException{"Could not read the saved index before-image: " + entry:Stream:Name}
                    ENDIF
                ENDIF
                IF !entry:Stream:SafeWriteAt(entry:Offset, bytes, entry:Count)
                    THROW IOException{"Could not restore transaction before-image: " + entry:Stream:Name}
                ENDIF
            NEXT
            FOREACH VAR stream IN SELF:_resize
                stream:SetLength(SELF:_lengths[stream])
            NEXT
            FOREACH VAR stream IN SELF:_lengths:Keys
                stream:Flush(RuntimeState.GetValue<LOGIC>(Set.HardCommit))
            NEXT
            RETURN
        PUBLIC METHOD Dispose() AS VOID
            SELF:_spool?.Dispose()
            SELF:_spool := NULL
            RETURN
    END CLASS

    INTERNAL SEALED CLASS VfpCdxLevelUndo
        INTERNAL PriorPages AS Dictionary<DWORD, BYTE[]>
        INTERNAL HasPriorLength AS LOGIC
        INTERNAL PriorLength AS INT64

        INTERNAL CONSTRUCTOR()
            SELF:PriorPages := Dictionary<DWORD, BYTE[]>{}
            SELF:HasPriorLength := FALSE
            SELF:PriorLength := 0
            RETURN

        INTERNAL METHOD Clear() AS VOID
            SELF:PriorPages:Clear()
            SELF:HasPriorLength := FALSE
            SELF:PriorLength := 0
            RETURN
    END CLASS

    INTERNAL SEALED CLASS VfpTransactionCdxOverlay
        PRIVATE CONST PAGE_SIZE := 512 AS INT

        PRIVATE _canonicalPath AS STRING
        PRIVATE _baseRootVersion AS DWORD
        PRIVATE _virtualLength AS INT64
        PRIVATE _generation AS INT
        PRIVATE _pages AS Dictionary<DWORD, BYTE[]>
        PRIVATE _levelUndo AS VfpCdxLevelUndo[]

        INTERNAL PROPERTY CanonicalPath AS STRING GET SELF:_canonicalPath
        INTERNAL PROPERTY BaseRootVersion AS DWORD GET SELF:_baseRootVersion
        INTERNAL PROPERTY VirtualLength AS INT64 GET SELF:_virtualLength
        INTERNAL PROPERTY Generation AS INT GET SELF:_generation
        INTERNAL PROPERTY Pages AS Dictionary<DWORD, BYTE[]> GET SELF:_pages
        INTERNAL PROPERTY NeedsLogicalReplay AS LOGIC AUTO
        INTERNAL PROPERTY PreparedBag AS CdxOrderBag AUTO
        INTERNAL PROPERTY Replacement AS FileStream AUTO

        INTERNAL CONSTRUCTOR(canonicalPath AS STRING, baseRootVersion AS DWORD, initialLength AS INT64)
            SELF:_canonicalPath := canonicalPath
            SELF:_baseRootVersion := baseRootVersion
            SELF:_virtualLength := initialLength
            SELF:_generation := 1
            SELF:_pages := Dictionary<DWORD, BYTE[]>{}
            SELF:_levelUndo := VfpCdxLevelUndo[]{VfpTransactionSession.MaxNestingLevel}
            RETURN

        PRIVATE METHOD GetOrCreateLevelUndo(level AS INT) AS VfpCdxLevelUndo
            VAR idx := level - 1
            VAR undo := SELF:_levelUndo[idx]
            IF undo == NULL
                undo := VfpCdxLevelUndo{}
                SELF:_levelUndo[idx] := undo
            ENDIF
            RETURN undo

        INTERNAL METHOD TryRead(offset AS DWORD, buffer AS BYTE[], stream AS FileStream) AS LOGIC
            stream := SELF:Replacement ?? stream
            VAR remaining := buffer:Length
            VAR dstOffset := 0
            VAR curOffset := offset
            DO WHILE remaining > 0
                VAR sliceSize := Math.Min(PAGE_SIZE, remaining)
                IF SELF:_pages:TryGetValue(curOffset, OUT VAR stagedSlice)
                    System.Array.Copy(stagedSlice, 0, buffer, dstOffset, sliceSize)
                ELSE
                    VAR diskSlice := BYTE[]{sliceSize}
                    IF !stream:SafeReadAt(curOffset, diskSlice, sliceSize)
                        RETURN FALSE
                    ENDIF
                    System.Array.Copy(diskSlice, 0, buffer, dstOffset, sliceSize)
                ENDIF
                curOffset += (DWORD)sliceSize
                dstOffset += sliceSize
                remaining -= sliceSize
            ENDDO
            RETURN TRUE

        INTERNAL METHOD Write(offset AS DWORD, buffer AS BYTE[], level AS INT) AS LOGIC
            VAR undo := SELF:GetOrCreateLevelUndo(level)
            VAR remaining := buffer:Length
            VAR srcOffset := 0
            VAR curOffset := offset
            DO WHILE remaining > 0
                VAR sliceSize := Math.Min(PAGE_SIZE, remaining)
                IF !undo:PriorPages:ContainsKey(curOffset)
                    IF SELF:_pages:TryGetValue(curOffset, OUT VAR existingSlice)
                        undo:PriorPages[curOffset] := existingSlice
                    ELSE
                        undo:PriorPages[curOffset] := NULL
                    ENDIF
                ENDIF
                VAR copy := BYTE[]{PAGE_SIZE}
                System.Array.Copy(buffer, srcOffset, copy, 0, sliceSize)
                SELF:_pages[curOffset] := copy
                VAR endPos := (INT64)curOffset + PAGE_SIZE
                IF endPos > SELF:_virtualLength
                    IF !undo:HasPriorLength
                        undo:HasPriorLength := TRUE
                        undo:PriorLength := SELF:_virtualLength
                    ENDIF
                    SELF:_virtualLength := endPos
                ENDIF
                curOffset += (DWORD)sliceSize
                srcOffset += sliceSize
                remaining -= sliceSize
            ENDDO
            SELF:_generation += 1
            RETURN TRUE

        INTERNAL METHOD AllocatePage(level AS INT) AS DWORD
            IF SELF:_virtualLength >= Int32.MaxValue
                THROW IOException{"Maximum file size of 2 Gb for CDX file exceeded"}
            ENDIF
            VAR undo := SELF:GetOrCreateLevelUndo(level)
            IF !undo:HasPriorLength
                undo:HasPriorLength := TRUE
                undo:PriorLength := SELF:_virtualLength
            ENDIF
            VAR pageNo := (DWORD)SELF:_virtualLength
            SELF:_virtualLength += PAGE_SIZE
            SELF:_generation += 1
            RETURN pageNo

        INTERNAL METHOD OnCommitNestedLevel(level AS INT) AS VOID
            VAR child := SELF:_levelUndo[level - 1]
            IF child == NULL
                RETURN
            ENDIF
            VAR parent := SELF:GetOrCreateLevelUndo(level - 1)
            FOREACH VAR entry IN child:PriorPages
                IF !parent:PriorPages:ContainsKey(entry:Key)
                    parent:PriorPages[entry:Key] := entry:Value
                ENDIF
            NEXT
            IF child:HasPriorLength .AND. !parent:HasPriorLength
                parent:HasPriorLength := TRUE
                parent:PriorLength := child:PriorLength
            ENDIF
            child:Clear()
            RETURN

        INTERNAL METHOD OnRollbackLevel(level AS INT) AS VOID
            VAR undo := SELF:_levelUndo[level - 1]
            IF undo == NULL
                RETURN
            ENDIF
            FOREACH VAR entry IN undo:PriorPages
                IF entry:Value == NULL
                    SELF:_pages:Remove(entry:Key)
                ELSE
                    SELF:_pages[entry:Key] := entry:Value
                ENDIF
            NEXT
            IF undo:HasPriorLength
                SELF:_virtualLength := undo:PriorLength
            ENDIF
            undo:Clear()
            SELF:_generation += 1
            RETURN
    END CLASS

    INTERNAL SEALED CLASS VfpTxnLevelFrame
        INTERNAL PriorRecords AS Dictionary<DWORD, BYTE[]>
        INTERNAL PriorRebuilds AS Dictionary<STRING, VfpTransactionCdxOverlay>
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

    /// <summary>Buffers uncommitted DBF, CDX, FPT, and lock state for a DBFVFP table in one DataSession.</summary>
    INTERNAL SEALED CLASS VfpTransactionTable IMPLEMENTS IVfpTransactionParticipant
        PRIVATE _session AS DataSession
        PRIVATE _canonicalPath AS STRING
        PRIVATE _isTemporary AS LOGIC
        PRIVATE _stagedRecords AS Dictionary<DWORD, BYTE[]>
        PRIVATE _originalRecords AS Dictionary<DWORD, BYTE[]>
        PRIVATE _hasStagedRecCount AS LOGIC
        PRIVATE _committedRecCount AS DWORD
        PRIVATE _stagedRecCount AS DWORD
        PRIVATE _levels AS VfpTxnLevelFrame[]
        PRIVATE _cdxOverlays AS Dictionary<STRING, VfpTransactionCdxOverlay>
        PRIVATE _lockedRecords AS Dictionary<DWORD, DBFVFP>
        PRIVATE _headerLockOwner AS DBFVFP
        PRIVATE _detachedOwners AS List<DBFVFP>
        PRIVATE _isCommitting AS LOGIC
        PRIVATE _finalized AS LOGIC
        PRIVATE _preparedRdd AS DBFVFP
        PRIVATE _journal AS VfpCommitJournal
        PRIVATE _publicationGate AS VfpPublicationGate
        PRIVATE _rebuildStreams AS List<FileStream>

        PUBLIC PROPERTY CanonicalPath AS STRING GET SELF:_canonicalPath
        PUBLIC PROPERTY IsTemporary AS LOGIC GET SELF:_isTemporary
        INTERNAL PROPERTY HasStagedRecCount AS LOGIC GET SELF:_hasStagedRecCount
        INTERNAL PROPERTY StagedRecCount AS DWORD GET SELF:_stagedRecCount
        INTERNAL PROPERTY IsCommitting AS LOGIC GET SELF:_isCommitting .OR. SELF:_finalized

        INTERNAL CONSTRUCTOR(session AS DataSession, canonicalPath AS STRING, isTemporary AS LOGIC)
            SELF:_session := session
            SELF:_canonicalPath := VfpTransactionSession.NormalizePath(canonicalPath)
            SELF:_isTemporary := isTemporary
            SELF:_stagedRecords := Dictionary<DWORD, BYTE[]>{}
            SELF:_originalRecords := Dictionary<DWORD, BYTE[]>{}
            SELF:_levels := VfpTxnLevelFrame[]{VfpTransactionSession.MaxNestingLevel}
            SELF:_cdxOverlays := Dictionary<STRING, VfpTransactionCdxOverlay>{StringComparer.OrdinalIgnoreCase}
            SELF:_lockedRecords := Dictionary<DWORD, DBFVFP>{}
            SELF:_detachedOwners := List<DBFVFP>{}
            RETURN

        PRIVATE METHOD GetOrCreateFrame(level AS INT) AS VfpTxnLevelFrame
            VAR idx := level - 1
            VAR frame := SELF:_levels[idx]
            IF frame == NULL
                frame := VfpTxnLevelFrame{}
                SELF:_levels[idx] := frame
            ENDIF
            RETURN frame

        INTERNAL METHOD TryGetRecord(recNo AS DWORD, recordBytes OUT BYTE[]) AS LOGIC
            RETURN SELF:_stagedRecords:TryGetValue(recNo, OUT recordBytes)

        INTERNAL METHOD StageRecord(rdd AS DBFVFP, recNo AS DWORD, recordBytes AS BYTE[], isNewRecord AS LOGIC, level AS INT) AS VOID
            IF !isNewRecord .AND. !SELF:_originalRecords:ContainsKey(recNo) .AND. ;
               (!SELF:_hasStagedRecCount .OR. recNo <= SELF:_committedRecCount)
                VAR original := rdd:_ReadCommittedRecordBytes(recNo)
                IF original != NULL
                    SELF:_originalRecords[recNo] := original
                ENDIF
            ENDIF
            VAR frame := SELF:GetOrCreateFrame(level)
            IF !frame:PriorRecords:ContainsKey(recNo)
                IF SELF:_stagedRecords:TryGetValue(recNo, OUT VAR prevBytes)
                    frame:PriorRecords[recNo] := prevBytes
                ELSE
                    frame:PriorRecords[recNo] := NULL
                ENDIF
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
                SELF:GetOrCreateFrame(level):AllocatedMemoBlocks:Add(blockNo)
            ENDIF
            RETURN

        INTERNAL METHOD TrackReplacedMemo(blockNo AS INT, level AS INT) AS VOID
            IF blockNo > 0 .AND. level >= 1
                SELF:GetOrCreateFrame(level):ReplacedMemoBlocks:Add(blockNo)
            ENDIF
            RETURN

        INTERNAL METHOD TryGetCdxOverlay(cdxPath AS STRING, overlay OUT VfpTransactionCdxOverlay) AS LOGIC
            VAR normalized := VfpTransactionSession.NormalizePath(cdxPath)
            IF normalized:Length == 0
                overlay := NULL
                RETURN FALSE
            ENDIF
            RETURN SELF:_cdxOverlays:TryGetValue(normalized, OUT overlay)

        INTERNAL METHOD GetOrCreateCdxOverlay(bag AS CdxOrderBag) AS VfpTransactionCdxOverlay
            VAR normalized := VfpTransactionSession.NormalizePath(bag:FullPath)
            IF !SELF:_cdxOverlays:TryGetValue(normalized, OUT VAR overlay)
                VAR baseRootVersion := bag:ReadDiskRootVersionDirect()
                VAR streamLen := IIF(bag:Stream != NULL, bag:Stream:Length, 0L)
                overlay := VfpTransactionCdxOverlay{normalized, baseRootVersion, streamLen}
                SELF:_cdxOverlays[normalized] := overlay
            ENDIF
            RETURN overlay

        INTERNAL PROPERTY HasRebuiltIndexes AS LOGIC GET SELF:_cdxOverlays:Values:Any({overlay => overlay:Replacement != NULL})

        INTERNAL METHOD StageRebuiltIndex(bag AS CdxOrderBag, stream AS FileStream, level AS INT) AS VOID
            VAR path := VfpTransactionSession.NormalizePath(bag:FullPath)
            VAR frame := SELF:GetOrCreateFrame(level)
            IF frame:PriorRebuilds == NULL
                frame:PriorRebuilds := Dictionary<STRING, VfpTransactionCdxOverlay>{StringComparer.OrdinalIgnoreCase}
            ENDIF
            SELF:_cdxOverlays:TryGetValue(path, OUT VAR previous)
            IF !frame:PriorRebuilds:ContainsKey(path)
                frame:PriorRebuilds:Add(path, previous)
            ENDIF
            VAR version := IIF(previous != NULL, previous:BaseRootVersion, bag:ReadDiskRootVersionDirect(TRUE))
            VAR overlay := VfpTransactionCdxOverlay{path, version, stream:Length}
            overlay:Replacement := stream
            SELF:_cdxOverlays[path] := overlay
            IF SELF:_rebuildStreams == NULL
                SELF:_rebuildStreams := List<FileStream>{}
            ENDIF
            SELF:_rebuildStreams:Add(stream)
            RETURN

        PRIVATE METHOD DisposeRebuilds() AS VOID
            IF SELF:_rebuildStreams != NULL
                FOREACH VAR stream IN SELF:_rebuildStreams
                    stream:Dispose()
                NEXT
                SELF:_rebuildStreams := NULL
            ENDIF
            RETURN

        INTERNAL METHOD HasRecordLock(recNo AS DWORD) AS LOGIC
            RETURN SELF:_lockedRecords:ContainsKey(recNo)

        INTERNAL METHOD AdoptRecordLock(owner AS DBFVFP, recNo AS DWORD) AS VOID
            IF !SELF:_lockedRecords:ContainsKey(recNo)
                SELF:_lockedRecords[recNo] := owner
            ENDIF
            RETURN

        INTERNAL PROPERTY HasHeaderLock AS LOGIC GET SELF:_headerLockOwner != NULL

        INTERNAL METHOD AdoptHeaderLock(owner AS DBFVFP) AS VOID
            IF SELF:_headerLockOwner == NULL
                SELF:_headerLockOwner := owner
            ENDIF
            RETURN

        INTERNAL METHOD OwnsAnyLock(rdd AS DBFVFP) AS LOGIC
            IF Object.ReferenceEquals(SELF:_headerLockOwner, rdd)
                RETURN TRUE
            ENDIF
            FOREACH VAR owner IN SELF:_lockedRecords:Values
                IF Object.ReferenceEquals(owner, rdd)
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE

        INTERNAL METHOD ParkDetachedOwner(rdd AS DBFVFP) AS VOID
            IF rdd != NULL .AND. !SELF:_detachedOwners:Contains(rdd)
                SELF:_detachedOwners:Add(rdd)
            ENDIF
            RETURN

        INTERNAL METHOD HasExclusiveDetachedOwner() AS LOGIC
            FOREACH VAR owner IN SELF:_detachedOwners
                IF !owner:Shared
                    RETURN TRUE
                ENDIF
            NEXT
            RETURN FALSE

        INTERNAL METHOD ReleaseDetachedForExclusiveReopen() AS VOID
            SELF:ReleaseAllLocks()
            SELF:CloseDetachedOwners()
            RETURN

        PUBLIC METHOD OnBeginLevel(level AS INT) AS VOID
            SELF:GetOrCreateFrame(level)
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
                        parent:PriorRebuilds := Dictionary<STRING, VfpTransactionCdxOverlay>{StringComparer.OrdinalIgnoreCase}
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
            VAR frame := SELF:_levels[level - 1]
            IF frame != NULL
                FOREACH VAR entry IN frame:PriorRecords
                    IF entry:Value == NULL
                        SELF:_stagedRecords:Remove(entry:Key)
                        SELF:_originalRecords:Remove(entry:Key)
                    ELSE
                        SELF:_stagedRecords[entry:Key] := entry:Value
                    ENDIF
                NEXT
                IF frame:SavedRecCount
                    SELF:_hasStagedRecCount := frame:PriorHasStagedRecCount
                    SELF:_stagedRecCount := frame:PriorStagedRecCount
                ENDIF
                IF frame:AllocatedMemoBlocks:Count > 0
                    VAR rdd := SELF:FindWritableRdd()
                    IF rdd != NULL .AND. rdd:Memo IS FPTMemo VAR memo .AND. memo:IsOpen
                        FOREACH VAR blk IN frame:AllocatedMemoBlocks
                            memo:DeleteBlock(blk)
                        NEXT
                        memo:Flush()
                    ENDIF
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
                frame:Clear()
            ENDIF
            FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                overlay:OnRollbackLevel(level)
            NEXT
            IF level == 1
                SELF:_finalized := TRUE
                SELF:_stagedRecords:Clear()
                SELF:_originalRecords:Clear()
                SELF:_hasStagedRecCount := FALSE
                SELF:_stagedRecCount := 0
                SELF:_cdxOverlays:Clear()
                SELF:DisposeRebuilds()
                SELF:_journal?.Dispose()
                SELF:_journal := NULL
                SELF:ReleaseAllLocks()
                SELF:CloseDetachedOwners()
            ENDIF
            RETURN

        PUBLIC METHOD PrepareCommit(locks AS SortedDictionary<STRING, Action>) AS VOID
            VAR rdd := SELF:FindWritableRdd()
            IF rdd == NULL .OR. rdd:ReadOnly
                THROW Error{"No writable handle available to commit transaction for " + SELF:_canonicalPath}
            ENDIF
            VAR gate := rdd:PublicationGate
            gate:Reserve(SELF:_session, SELF:_canonicalPath)
            SELF:_publicationGate := gate
            SELF:_preparedRdd := rdd
            SELF:_journal := VfpCommitJournal{}
            SELF:_isCommitting := TRUE
            TRY
                IF !rdd:HoldsFileWriteProtection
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
                    IF !(rdd:Memo IS FPTMemo VAR memo) .OR. !memo:IsOpen .OR. memo:_oStream == NULL
                        THROW IOException{"Could not flush transaction memo file: " + SELF:_canonicalPath}
                    ENDIF
                    memo:_oStream:Flush(RuntimeState.GetValue<LOGIC>(Set.HardCommit))
                ENDIF
                FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                    VAR bag := rdd:_FindOrOpenBagForCommit(overlay:CanonicalPath)
                    IF bag == NULL
                        THROW Error{"Could not open index bag for transaction commit: " + overlay:CanonicalPath}
                    ENDIF
                    IF locks:ContainsKey(overlay:CanonicalPath)
                        THROW Error{"Index bag is shared by multiple transaction tables: " + overlay:CanonicalPath}
                    ENDIF
                    locks:Add(overlay:CanonicalPath, { => SELF:PrepareIndex(overlay, bag, rdd) })
                NEXT
            FINALLY
                SELF:_isCommitting := FALSE
            END TRY
            RETURN

        PRIVATE METHOD PrepareIndex(overlay AS VfpTransactionCdxOverlay, bag AS CdxOrderBag, rdd AS DBFVFP) AS VOID
            SELF:_isCommitting := TRUE
            TRY
                bag:AcquireCommitXLock()
                overlay:PreparedBag := bag
                overlay:NeedsLogicalReplay := bag:ReadDiskRootVersionDirect(TRUE) != overlay:BaseRootVersion
                IF overlay:NeedsLogicalReplay
                    IF overlay:Replacement != NULL
                        THROW IOException{"Index changed while its rebuild was staged: " + overlay:CanonicalPath}
                    ENDIF
                    bag:RefreshFromCurrentStorage()
                    bag:ValidateStagedCandidatesDirect(rdd, SELF:_stagedRecords)
                ENDIF
            FINALLY
                SELF:_isCommitting := FALSE
            END TRY
            RETURN

        PUBLIC METHOD AbortPrepare() AS VOID
            SELF:_isCommitting := TRUE
            TRY
                FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                    IF overlay:PreparedBag != NULL
                        TRY
                            overlay:PreparedBag:ReleaseCommitXLock(FALSE)
                        CATCH
                            NOP
                        END TRY
                        overlay:PreparedBag := NULL
                    ENDIF
                    overlay:NeedsLogicalReplay := FALSE
                NEXT
            FINALLY
                SELF:_isCommitting := FALSE
                SELF:_publicationGate?:Release()
                SELF:_publicationGate := NULL
            END TRY
            RETURN

        PUBLIC METHOD Commit() AS VOID
            VAR rdd := SELF:_preparedRdd
            SELF:_isCommitting := TRUE
            TRY
                VAR sortedRecs := SELF:_stagedRecords:Keys:ToArray()
                System.Array.Sort(sortedRecs)
                FOREACH VAR recNo IN sortedRecs
                    VAR bytes := SELF:_stagedRecords[recNo]
                    SELF:_journal:Capture(rdd:Stream, rdd:_getRecordPos(recNo), bytes:Length)
                    IF !rdd:_WriteCommittedRecordDirect(recNo, bytes)
                        THROW IOException{"Failed to commit DBF record for " + SELF:_canonicalPath}
                    ENDIF
                NEXT
                IF SELF:_hasStagedRecCount
                    SELF:_journal:Capture(rdd:Stream, 0, DbfHeader.SIZE)
                    VAR eofOffset := rdd:_getRecordPos((INT64)SELF:_stagedRecCount + 1)
                    SELF:_journal:Capture(rdd:Stream, eofOffset, Math.Max((INT64)1, rdd:Stream:Length - eofOffset))
                    IF !rdd:_CommitRecCountAndEofDirect(SELF:_stagedRecCount)
                        THROW IOException{"Failed to commit DBF record count for " + SELF:_canonicalPath}
                    ENDIF
                ENDIF
                rdd:_FlushDbfStreamDirect()
                FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                    VAR bag := overlay:PreparedBag
                    bag:WriteCommitPages(overlay, rdd, SELF:_originalRecords, SELF:_stagedRecords, SELF:_journal)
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
                        overlay:PreparedBag:RefreshFromCurrentStorage()
                    NEXT
                FINALLY
                    SELF:_isCommitting := FALSE
                END TRY
            ENDIF
            RETURN

        PUBLIC METHOD CompleteCommit() AS VOID
            SELF:_finalized := TRUE
            SELF:AbortPrepare()
            TRY
                VAR frame := SELF:_levels[0]
                IF frame != NULL .AND. SELF:_preparedRdd:Memo IS FPTMemo VAR memo .AND. memo:IsOpen
                    FOREACH VAR block IN frame:ReplacedMemoBlocks
                        memo:DeleteBlock(block)
                    NEXT
                    IF frame:ReplacedMemoBlocks:Count > 0
                        memo:Flush()
                    ENDIF
                ENDIF
            CATCH ex AS Exception
                System.Diagnostics.Debug.WriteLine(ex:ToString())
            FINALLY
                SELF:_journal?.Dispose()
                SELF:_journal := NULL
                SELF:_preparedRdd := NULL
                SELF:DisposeRebuilds()
                SELF:ReleaseAllLocks()
                SELF:CloseDetachedOwners()
            END TRY
            RETURN

        PUBLIC METHOD DiscardOnClose() AS VOID
            SELF:_stagedRecords:Clear()
            SELF:_originalRecords:Clear()
            SELF:_hasStagedRecCount := FALSE
            SELF:_stagedRecCount := 0
            SELF:_cdxOverlays:Clear()
            SELF:DisposeRebuilds()
            SELF:_journal?.Dispose()
            SELF:_journal := NULL
            FOR LOCAL i := 0 AS INT TO SELF:_levels:Length - 1
                SELF:_levels[i]?:Clear()
            NEXT
            SELF:ReleaseAllLocks()
            SELF:CloseDetachedOwners()
            RETURN

        PRIVATE METHOD FindWritableRdd() AS DBFVFP
            LOCAL fallback := NULL AS DBFVFP
            IF SELF:_session != NULL
                FOREACH VAR areaNo IN SELF:_session:OpenAliases:Values
                    VAR item := SELF:_session:GetRDD(areaNo)
                    IF item IS DBFVFP VAR vfp .AND. ;
                       String.Equals(VfpTransactionSession.NormalizePath(vfp:FullPath), SELF:_canonicalPath, StringComparison.OrdinalIgnoreCase)
                        IF !vfp:ReadOnly
                            RETURN vfp
                        ENDIF
                        fallback := vfp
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

        PRIVATE METHOD ReleaseAllLocks() AS VOID
            FOREACH VAR entry IN SELF:_lockedRecords:ToArray()
                TRY
                    entry:Value:_UnlockRecordDirect(entry:Key)
                CATCH
                    NOP
                END TRY
            NEXT
            SELF:_lockedRecords:Clear()
            IF SELF:_headerLockOwner != NULL
                TRY
                    SELF:_headerLockOwner:_UnlockHeaderDirect()
                CATCH
                    NOP
                END TRY
                SELF:_headerLockOwner := NULL
            ENDIF
            RETURN

        PRIVATE METHOD CloseDetachedOwners() AS VOID
            IF SELF:_detachedOwners:Count == 0
                RETURN
            ENDIF
            FOREACH VAR owner IN SELF:_detachedOwners:ToArray()
                TRY
                    owner:_CloseDirect()
                CATCH
                    NOP
                END TRY
            NEXT
            SELF:_detachedOwners:Clear()
            RETURN
    END CLASS

END NAMESPACE
