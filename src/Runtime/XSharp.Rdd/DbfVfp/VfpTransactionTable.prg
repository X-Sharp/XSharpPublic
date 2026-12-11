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
                SELF:ReleaseAllLocks()
                SELF:CloseDetachedOwners()
            ENDIF
            RETURN

        PUBLIC METHOD PrepareCommit() AS VOID
            IF SELF:_cdxOverlays:Count == 0
                RETURN
            ENDIF
            VAR rdd := SELF:FindWritableRdd()
            IF rdd == NULL
                THROW Error{"No writable handle available to commit transaction for " + SELF:_canonicalPath}
            ENDIF
            SELF:_isCommitting := TRUE
            TRY
                FOREACH VAR overlay IN SELF:_cdxOverlays:Values:OrderBy({item => item:CanonicalPath}, StringComparer.OrdinalIgnoreCase)
                    overlay:NeedsLogicalReplay := FALSE
                    VAR bag := rdd:_FindOrOpenBagForCommit(overlay:CanonicalPath)
                    IF bag == NULL
                        THROW Error{"Could not open index bag for transaction commit: " + overlay:CanonicalPath}
                    ENDIF
                    bag:AcquireCommitXLock()
                    overlay:PreparedBag := bag
                    VAR diskVersion := bag:ReadDiskRootVersionDirect()
                    IF diskVersion != overlay:BaseRootVersion
                        overlay:NeedsLogicalReplay := TRUE
                        bag:RefreshFromCurrentStorage()
                        bag:ValidateStagedCandidatesDirect(rdd, SELF:_stagedRecords)
                    ENDIF
                NEXT
            CATCH
                SELF:AbortPrepare()
                THROW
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
            CATCH
                SELF:AbortPrepare()
                THROW
            FINALLY
                SELF:_isCommitting := FALSE
            END TRY
            RETURN

        PUBLIC METHOD Commit() AS VOID
            VAR rdd := SELF:FindWritableRdd()
            IF rdd == NULL
                SELF:AbortPrepare()
                THROW Error{"No writable handle available to commit transaction for " + SELF:_canonicalPath}
            ENDIF
            SELF:_isCommitting := TRUE
            TRY
                IF SELF:_stagedRecords:Count > 0
                    VAR sortedRecs := SELF:_stagedRecords:Keys:ToArray()
                    System.Array.Sort(sortedRecs)
                    FOREACH VAR recNo IN sortedRecs
                        IF !rdd:_WriteCommittedRecordDirect(recNo, SELF:_stagedRecords[recNo])
                            THROW Error{"Failed to commit DBF record " + recNo:ToString() + " for " + SELF:_canonicalPath}
                        ENDIF
                    NEXT
                ENDIF
                IF SELF:_hasStagedRecCount
                    IF !rdd:_CommitRecCountAndEofDirect(SELF:_stagedRecCount)
                        THROW Error{"Failed to commit DBF record count for " + SELF:_canonicalPath}
                    ENDIF
                ENDIF
                rdd:_FlushDbfStreamDirect()
                rdd:InvalidateInputBuffer()

                FOREACH VAR overlay IN SELF:_cdxOverlays:Values
                    VAR bag := overlay:PreparedBag ?? rdd:_FindOrOpenBagForCommit(overlay:CanonicalPath)
                    IF bag != NULL
                        LOCAL published := FALSE AS LOGIC
                        TRY
                            IF !overlay:NeedsLogicalReplay
                                bag:CommitOverlayPagesDirect(overlay:Pages)
                            ELSE
                                bag:ReplayLogicalChangesDirect(rdd, SELF:_originalRecords, SELF:_stagedRecords)
                            ENDIF
                            published := TRUE
                        FINALLY
                            overlay:PreparedBag := NULL
                            bag:ReleaseCommitXLock(published)
                        END TRY
                    ENDIF
                NEXT

                VAR frame0 := SELF:_levels[0]
                IF frame0 != NULL
                    IF frame0:ReplacedMemoBlocks:Count > 0 .AND. rdd:Memo IS FPTMemo VAR memo .AND. memo:IsOpen
                        FOREACH VAR blk IN frame0:ReplacedMemoBlocks
                            memo:DeleteBlock(blk)
                        NEXT
                        memo:Flush()
                    ENDIF
                    frame0:Clear()
                ENDIF

                SELF:_stagedRecords:Clear()
                SELF:_originalRecords:Clear()
                SELF:_hasStagedRecCount := FALSE
                SELF:_stagedRecCount := 0
                SELF:_cdxOverlays:Clear()
                SELF:_finalized := TRUE
            FINALLY
                SELF:ReleaseAllLocks()
                SELF:CloseDetachedOwners()
                SELF:_isCommitting := FALSE
            END TRY
            RETURN

        PUBLIC METHOD DiscardOnClose() AS VOID
            SELF:_stagedRecords:Clear()
            SELF:_originalRecords:Clear()
            SELF:_hasStagedRecCount := FALSE
            SELF:_stagedRecCount := 0
            SELF:_cdxOverlays:Clear()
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
