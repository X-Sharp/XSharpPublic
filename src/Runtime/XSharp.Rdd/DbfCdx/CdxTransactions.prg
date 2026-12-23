//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
USING System
USING System.Collections
USING System.Collections.Generic
USING System.Diagnostics
USING System.Globalization
USING System.IO
USING System.Reflection
USING System.Text
USING System.Threading
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING STATIC XSharp.Conversions
USING System.Linq

BEGIN NAMESPACE XSharp.RDD.CDX
    INTERNAL SEALED CLASS CdxTransactionUndo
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

    INTERNAL STRUCTURE CdxTransactionKeyChange
        INTERNAL TagName AS STRING
        INTERNAL Definition AS STRING
        INTERNAL RecordNumber AS DWORD
        INTERNAL Level AS INT
        INTERNAL OldKey AS BYTE[]
        INTERNAL NewKey AS BYTE[]
    END STRUCTURE

    INTERNAL SEALED CLASS CdxTransactionOverlay
        PRIVATE CONST PAGE_SIZE := 512 AS INT

        PRIVATE _canonicalPath AS STRING
        PRIVATE _baseRootVersion AS DWORD
        PRIVATE _virtualLength AS INT64
        PRIVATE _generation AS INT
        PRIVATE _pages AS Dictionary<DWORD, BYTE[]>
        PRIVATE _levelUndo AS CdxTransactionUndo[]

        INTERNAL PROPERTY CanonicalPath AS STRING GET SELF:_canonicalPath
        INTERNAL PROPERTY BaseRootVersion AS DWORD GET SELF:_baseRootVersion
        INTERNAL PROPERTY BaseLength AS INT64 AUTO
        INTERNAL PROPERTY VirtualLength AS INT64 GET SELF:_virtualLength
        INTERNAL PROPERTY Generation AS INT GET SELF:_generation
        INTERNAL PROPERTY Pages AS Dictionary<DWORD, BYTE[]> GET SELF:_pages
        INTERNAL PROPERTY Changes AS List<CdxTransactionKeyChange> GET SELF:_changes
        INTERNAL PROPERTY NeedsMaterialization AS LOGIC AUTO
        PRIVATE INITONLY _changes := List<CdxTransactionKeyChange>{} AS List<CdxTransactionKeyChange>
        PRIVATE _rebased AS LOGIC

        PRIVATE _operationPages AS Dictionary<DWORD, BYTE[]>
        PRIVATE _operationLength AS INT64
        PRIVATE _operationChanges AS INT

        INTERNAL METHOD BeginOperation() AS VOID
            SELF:_operationPages := Dictionary<DWORD, BYTE[]>{}
            SELF:_operationLength := SELF:_virtualLength
            SELF:_operationChanges := SELF:_changes:Count
            RETURN

        INTERNAL METHOD FinishOperation(accepted AS LOGIC) AS VOID
            IF !accepted
                FOREACH VAR entry IN SELF:_operationPages
                    IF entry:Value == NULL
                        SELF:_pages:Remove(entry:Key)
                    ELSE
                        SELF:_pages[entry:Key] := entry:Value
                    ENDIF
                NEXT
                SELF:_virtualLength := SELF:_operationLength
                SELF:_changes:RemoveRange(SELF:_operationChanges, SELF:_changes:Count - SELF:_operationChanges)
                SELF:_generation += 1
            ENDIF
            SELF:_operationPages := NULL
            RETURN

        INTERNAL METHOD InstallRebasedView(view AS CdxTransactionOverlay) AS VOID
            SELF:_baseRootVersion := view:BaseRootVersion
            SELF:BaseLength := view:BaseLength
            SELF:_virtualLength := view:VirtualLength
            SELF:_pages := view:Pages
            SELF:_generation += 1
            SELF:_rebased := TRUE
            SELF:NeedsMaterialization := FALSE
            RETURN
        INTERNAL PROPERTY PreparedBag AS CdxOrderBag AUTO
        INTERNAL PROPERTY Replacement AS FileStream AUTO

        INTERNAL CONSTRUCTOR(canonicalPath AS STRING, baseRootVersion AS DWORD, initialLength AS INT64)
            SELF:_canonicalPath := canonicalPath
            SELF:_baseRootVersion := baseRootVersion
            SELF:_virtualLength := initialLength
            SELF:BaseLength := initialLength
            SELF:_generation := 1
            SELF:_pages := Dictionary<DWORD, BYTE[]>{}
            SELF:_levelUndo := CdxTransactionUndo[]{DbTransactionSession.MaxNestingLevel}
            RETURN

        PRIVATE METHOD GetOrCreateLevelUndo(level AS INT) AS CdxTransactionUndo
            VAR idx := level - 1
            VAR undo := SELF:_levelUndo[idx]
            IF undo == NULL
                undo := CdxTransactionUndo{}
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
                IF SELF:_operationPages != NULL .AND. !SELF:_operationPages:ContainsKey(curOffset)
                    SELF:_pages:TryGetValue(curOffset, OUT VAR operationPage)
                    SELF:_operationPages:Add(curOffset, operationPage)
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
            FOR VAR index := 0 TO SELF:_changes:Count - 1
                VAR change := SELF:_changes[index]
                IF change:Level == level
                    change:Level := level - 1
                    SELF:_changes[index] := change
                ENDIF
            NEXT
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
            VAR removed := SELF:_changes:RemoveAll({change => change:Level == level})
            IF SELF:_rebased .AND. removed > 0
                SELF:NeedsMaterialization := TRUE
            ENDIF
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

    INTERNAL SEALED PARTIAL CLASS CdxOrderBag

        PRIVATE _commitJournal AS DbCommitJournal
        PRIVATE _replayOverlay AS CdxTransactionOverlay
        PRIVATE _seenOverlay AS CdxTransactionOverlay
        PRIVATE _rebuildScratch AS FileStream
        PRIVATE _transactionReadHeld AS LOGIC
        PRIVATE _seenOverlayGen := -1 AS INT

        PRIVATE METHOD AllocateOverlayPage(overlay AS CdxTransactionOverlay) AS DWORD
            SELF:TrackTransactionOperation(overlay)
            VAR page := overlay:AllocatePage(DbTransactionManager.CurrentLevel)
            SELF:_seenOverlayGen := overlay:Generation
            RETURN page

        PRIVATE METHOD WriteOverlayPage(overlay AS CdxTransactionOverlay, page AS CdxPage) AS LOGIC
            SELF:TrackTransactionOperation(overlay)
            VAR ok := overlay:Write(page:PageNo, page:Buffer, DbTransactionManager.CurrentLevel)
            SELF:_seenOverlayGen := overlay:Generation
            RETURN ok

        INTERNAL METHOD RefreshOverlay() AS VOID
            VAR overlay := SELF:GetActiveTxnOverlay(FALSE)
            IF overlay != NULL
                SELF:SyncOverlayGeneration(overlay)
            ENDIF
            RETURN

        PRIVATE METHOD LockOverlay(overlay AS CdxTransactionOverlay, wait AS LOGIC) AS LOGIC
            IF !Monitor.TryEnter(SELF, IIF(wait, Timeout.Infinite, 0))
                RETURN FALSE
            ENDIF
            TRY
                IF !SELF:EnsureTransactionReadLock(wait)
                    RETURN FALSE
                ENDIF
                SELF:SyncLockedTransactionOverlay(overlay)
                SELF:_sharedLocks += 1
                SELF:_needsLock := FALSE
                RETURN TRUE
            FINALLY
                TRY
                    SELF:ReleaseTransactionReadLock()
                FINALLY
                    Monitor.Exit(SELF)
                END TRY
            END TRY

        PRIVATE METHOD TryLockOverlayForWrite() AS LOGIC
            VAR txn := SELF:_oRdd:GetActiveTxnTable(TRUE)
            IF txn == NULL
                RETURN FALSE
            ENDIF
            BEGIN LOCK SELF
                SELF:EnsureTransactionReadLock(TRUE)
                TRY
                    IF !txn:TryGetCdxOverlay(SELF:FullPath, OUT VAR overlay)
                        SELF:CheckForChangedBag()
                        overlay := txn:GetOrCreateCdxOverlay(SELF)
                    ENDIF
                    SELF:SyncLockedTransactionOverlay(overlay)
                    SELF:_exclusiveLocks += 1
                FINALLY
                    SELF:ReleaseTransactionReadLock()
                END TRY
            END LOCK
            RETURN TRUE

        PRIVATE METHOD UnlockOverlay(overlay AS CdxTransactionOverlay) AS VOID
            BEGIN LOCK SELF
                TRY
                    IF SELF:_sharedLocks > 0
                        SELF:_sharedLocks -= 1
                    ELSEIF SELF:_exclusiveLocks > 0
                        SELF:_exclusiveLocks -= 1
                        IF SELF:_exclusiveLocks == 0
                            SELF:_seenOverlayGen := overlay:Generation
                        ENDIF
                    ENDIF
                FINALLY
                    SELF:ReleaseTransactionReadLock()
                END TRY
            END LOCK
            _lastLockTick := System.Environment.TickCount
            RETURN

        INTERNAL METHOD BuildTransactionReplacement() AS FileStream
            VAR name := Path.Combine(Path.GetTempPath(), Path.GetRandomFileName())
            VAR stream := FileStream{name, FileMode.CreateNew, FileAccess.ReadWrite, FileShare.None, 4096, FileOptions.DeleteOnClose}
            VAR scratch := CdxOrderBag{SELF:_oRdd}
            scratch:_rebuildScratch := stream
            scratch:Structural := SELF:Structural
            scratch:FullPath := SELF:FullPath
            TRY
                IF !scratch:InitializeEmptyBag()
                    THROW IOException{"Could not initialize rebuilt index: " + SELF:FullPath}
                ENDIF
                FOREACH VAR tag IN SELF:Tags
                    IF tag:Candidate
                        tag:ValidateCandidateRecords()
                    ENDIF
                    VAR rebuilt := tag:CopyForTransactionRebuild(scratch)
                    IF !rebuilt:Rebuild() .OR. !scratch:AddTag(rebuilt)
                        THROW IOException{"Could not rebuild index tag: " + tag:OrderName}
                    ENDIF
                NEXT
                IF !scratch:SavePages()
                    THROW IOException{"Could not save rebuilt index: " + SELF:FullPath}
                ENDIF
                stream:Flush()
                RETURN stream
            CATCH
                stream:Dispose()
                THROW
            END TRY

        INTERNAL METHOD GetActiveTxnOverlay(createIfMissing AS LOGIC) AS CdxTransactionOverlay
            IF SELF:_replayOverlay != NULL
                RETURN SELF:_replayOverlay
            ENDIF
            IF SELF:_rebuildScratch == NULL
                RETURN SELF:_oRdd:GetActiveCdxOverlay(SELF, createIfMissing)
            ENDIF
            RETURN NULL

        INTERNAL METHOD TrackTransactionOperation(overlay AS CdxTransactionOverlay) AS VOID
            IF SELF:_replayOverlay == NULL
                SELF:_oRdd:GetActiveTxnTable(FALSE)?:TrackIndexOperation(SELF, overlay)
            ENDIF
            RETURN

        INTERNAL METHOD DiscardTransactionPages() AS VOID
            SELF:_seenOverlay := NULL
            SELF:_PageList:Clear()
            RETURN

        INTERNAL METHOD TrackTransactionMutation() AS VOID
            VAR overlay := SELF:GetActiveTxnOverlay(TRUE)
            IF overlay != NULL
                IF !SELF:Shared
                    SELF:SyncOverlayGeneration(overlay)
                ENDIF
                SELF:TrackTransactionOperation(overlay)
            ENDIF
            RETURN

        PRIVATE METHOD SyncOverlayGeneration(overlay AS CdxTransactionOverlay) AS VOID
            IF overlay != NULL .AND. (!Object.ReferenceEquals(SELF:_seenOverlay, overlay) .OR. SELF:_seenOverlayGen != overlay:Generation)
                IF SELF:Shared
                    SELF:_oRdd:_InvalidateInputBuffer()
                ENDIF
                SELF:RefreshFromCurrentStorage(SELF:IsAttachedReader)
                SELF:_seenOverlay := overlay
                SELF:_seenOverlayGen := overlay:Generation
            ENDIF
            RETURN

        INTERNAL METHOD RefreshAfterTransactionChange() AS VOID
            SELF:_seenOverlay := NULL
            SELF:_seenGeneration := -1
            IF !SELF:Shared .OR. SELF:GetActiveTxnOverlay(FALSE) == NULL
                SELF:RefreshFromCurrentStorage(SELF:IsAttachedReader)
                IF SELF:IsAttachedReader
                    SELF:_seenGeneration := SELF:Generation
                ENDIF
            ENDIF
            RETURN

        INTERNAL METHOD RefreshFromCurrentStorage(requireValid := FALSE AS LOGIC) AS VOID
            IF SELF:_root == NULL .OR. SELF:_tagList == NULL
                RETURN
            ENDIF
            SELF:_PageList:Clear()
            VAR rootRead := SELF:_root:Read()
            VAR tagsRead := SELF:_tagList:Read()
            IF requireValid .AND. (!rootRead .OR. !tagsRead)
                THROW IOException{"Could not read the committed index headers: " + SELF:FullPath}
            ENDIF
            SELF:_PageList:Add(SELF:_root)
            SELF:_PageList:Add(SELF:_tagList)
            IF SELF:Tags != NULL
                FOREACH VAR tag IN SELF:Tags
                    tag:RebindTransactionHeader(SELF:_tagList:FindTagPage(tag:OrderName), requireValid)
                NEXT
            ENDIF
            RETURN

        INTERNAL METHOD ReadDiskRootVersionDirect(requireValid := FALSE AS LOGIC) AS DWORD
            VAR buffer := BYTE[]{CDXPAGE_SIZE}
            IF SELF:_stream != NULL .AND. SELF:_stream:SafeReadAt(0, buffer, buffer:Length)
                RETURN CdxFileHeader.ReadRootVersion(buffer)
            ENDIF
            IF requireValid
                THROW IOException{"Could not read the CDX root version: " + SELF:FullPath}
            ENDIF
            RETURN 0u

        INTERNAL METHOD AcquireForCommit(context AS DbCommitContext, owner AS STRING) AS VOID
            IF owner != NULL .AND. DbTransactionManager.TransactionDurability
                context:RegisterDurableFile(SELF:_stream:FileStream, owner)
            ENDIF
            SELF:AcquireCommitXLock()
            context:OnRelease({ =>
                DbCommitJournal.Probe("unlock.cdx", SELF:FullPath)
                SELF:ReleaseCommitXLock()
            })
            RETURN

        INTERNAL METHOD AcquireCommitXLock() AS VOID
            IF !SELF:Shared
                RETURN
            ENDIF
            BEGIN LOCK SELF
                IF SELF:_exclusiveLocks == 0
                    VAR offset := IIF(SELF:_useFoxLock, FoxXLockOfs, ComixXLockOfs)
                    VAR length := IIF(SELF:_useFoxLock, FoxXLockLen, ComixXLockLen + 1)
                    VAR timer := LockTimer{}
                    timer:Start()
                    DO WHILE !SELF:_stream:SafeLock(offset, length)
                        timer:TimeOut(SELF:FullPath, offset, length)
                        System.Threading.Thread.Sleep(1)
                    ENDDO
                    SELF:_xLockedInOne := !SELF:_useFoxLock
                ENDIF
                SELF:_exclusiveLocks += 1
            END LOCK
            RETURN

        INTERNAL METHOD ReleaseCommitXLock() AS VOID
            BEGIN LOCK SELF
                IF SELF:Shared .AND. SELF:_exclusiveLocks > 0
                    // AcquireCommitXLock takes one contiguous range. Leave the last
                    // reference intact on failure so cleanup can retry the unlock.
                    IF SELF:_exclusiveLocks == 1 .AND. SELF:_stream != NULL .AND. SELF:_stream:CanRead
                        VAR offset := IIF(SELF:_useFoxLock, FoxXLockOfs, ComixXLockOfs)
                        VAR length := IIF(SELF:_useFoxLock, FoxXLockLen, ComixXLockLen + 1)
                        IF !SELF:_Unlock(offset, length)
                            THROW IOException{"Failed to release index lock on " + SELF:FullPath}
                        ENDIF
                    ENDIF
                    SELF:_exclusiveLocks -= 1
                ENDIF
                SELF:_seenOverlayGen := -1
            END LOCK
            RETURN

        INTERNAL METHOD WriteCommitPages(overlay AS CdxTransactionOverlay, journal AS DbCommitJournal) AS VOID
            VAR version := SELF:ReadDiskRootVersionDirect(TRUE)
            SELF:_commitJournal := journal
            TRY
                IF overlay:Replacement != NULL
                    DbCommitJournal.Probe("cdx.replace", SELF:FullPath)
                    SELF:PublishReplacement(overlay:Replacement, overlay:VirtualLength)
                    SELF:RefreshFromCurrentStorage()
                ENDIF
                DbCommitJournal.Probe("cdx.pages", SELF:FullPath)
                SELF:CommitOverlayPagesDirect(overlay:Pages)
                DbCommitJournal.Probe("cdx.root", SELF:FullPath)
                SELF:_root:RootVersion := version
                SELF:_UpdateRootVersion()
                DbCommitJournal.Probe("cdx.flush", SELF:FullPath)
                SELF:_stream:Flush(RuntimeState.GetValue<LOGIC>(Set.HardCommit))
                SELF:PublishIndexGeneration()
            FINALLY
                SELF:_commitJournal := NULL
            END TRY
            RETURN

        PRIVATE METHOD PublishReplacement(replacement AS FileStream, length AS INT64) AS VOID
            VAR offset := 0L
            VAR buffer := BYTE[]{65536}
            DO WHILE offset < replacement:Length
                VAR count := (INT)Math.Min((INT64)buffer:Length, replacement:Length - offset)
                IF !replacement:SafeReadAt(offset, buffer, count)
                    THROW IOException{"Could not read rebuilt index: " + SELF:FullPath}
                ENDIF
                SELF:_commitJournal:Capture(SELF:_stream:FileStream, offset, count, TRUE)
                IF !SELF:_stream:SafeWriteAt(offset, buffer, count)
                    THROW IOException{"Could not publish rebuilt index: " + SELF:FullPath}
                ENDIF
                offset += count
            ENDDO
            VAR tail := length
            DO WHILE tail < SELF:_stream:Length
                VAR count := Math.Min((INT64)buffer:Length, SELF:_stream:Length - tail)
                SELF:_commitJournal:Capture(SELF:_stream:FileStream, tail, count, TRUE)
                tail += count
            ENDDO
            IF SELF:_stream:Length > length
                SELF:_stream:SetLength(length)
            ENDIF
            RETURN

        PRIVATE METHOD CommitOverlayPagesDirect(pages AS Dictionary<DWORD, BYTE[]>) AS VOID
            IF pages == NULL .OR. pages:Count == 0
                RETURN
            ENDIF
            VAR offsets := pages:Keys:ToArray()
            System.Array.Sort(offsets)
            FOREACH VAR offset IN offsets
                VAR slice := pages[offset]
                SELF:_commitJournal:Capture(SELF:_stream:FileStream, offset, slice:Length)
                IF !SELF:_stream:SafeWriteAt(offset, slice, slice:Length)
                    THROW IOException{"Failed to write CDX page during transaction commit: " + SELF:FullPath}
                ENDIF
            NEXT
            SELF:RefreshFromCurrentStorage()
            SELF:_newPageAllocated := TRUE
            RETURN

        INTERNAL METHOD PrepareTransactionView(overlay AS CdxTransactionOverlay) AS VOID
            VAR version := SELF:ReadDiskRootVersionDirect(TRUE)
            VAR length := SELF:_stream:Length
            IF !overlay:NeedsMaterialization .AND. version == overlay:BaseRootVersion .AND. length == overlay:BaseLength
                RETURN
            ENDIF
            IF overlay:Replacement != NULL
                THROW Error{"The committed index changed while a rebuild was staged: " + SELF:FullPath}
            ENDIF
            VAR view := CdxTransactionOverlay{overlay:CanonicalPath, version, length}
            VAR candidates := Dictionary<CdxTag, Dictionary<DWORD, CdxTransactionKeyChange>>{}
            VAR savedKeys := Dictionary<CdxTag, RddKeyData>{}
            SELF:_replayOverlay := view
            TRY
                SELF:RefreshFromCurrentStorage(TRUE)
                FOREACH VAR change IN overlay:Changes
                    VAR tag := SELF:_FindTagByName(change:TagName)
                    IF tag == NULL .OR. !String.Equals(tag:ReplayDefinition, change:Definition, StringComparison.Ordinal)
                        THROW Error{"Index tag definition changed during transaction: " + change:TagName}
                    ENDIF
                    IF !savedKeys:ContainsKey(tag)
                        savedKeys:Add(tag, tag:SaveReplayKey())
                    ENDIF
                    IF tag:Candidate
                        IF !candidates:TryGetValue(tag, OUT VAR records)
                            records := Dictionary<DWORD, CdxTransactionKeyChange>{}
                            candidates:Add(tag, records)
                        ENDIF
                        IF records:TryGetValue(change:RecordNumber, OUT VAR netChange)
                            netChange:NewKey := change:NewKey
                            records[change:RecordNumber] := netChange
                        ELSE
                            records:Add(change:RecordNumber, change)
                        ENDIF
                    ELSE
                        tag:ApplyRecordedKeyChange(change, TRUE, TRUE)
                    ENDIF
                NEXT
                FOREACH VAR entry IN candidates
                    FOREACH VAR change IN entry:Value:Values
                        entry:Key:ApplyRecordedKeyChange(change, TRUE, FALSE)
                    NEXT
                    FOREACH VAR change IN entry:Value:Values
                        entry:Key:ApplyRecordedKeyChange(change, FALSE, TRUE)
                    NEXT
                NEXT
                IF !SELF:SavePages()
                    THROW IOException{"Could not materialize index pages: " + SELF:FullPath}
                ENDIF
                overlay:InstallRebasedView(view)
            FINALLY
                FOREACH VAR saved IN savedKeys
                    saved:Key:RestoreReplayKey(saved:Value)
                NEXT
                SELF:_replayOverlay := NULL
                SELF:_seenOverlay := NULL
                SELF:_PageList:Clear()
            END TRY
            RETURN

        PRIVATE METHOD EnsureTransactionReadLock(waitForLock AS LOGIC) AS LOGIC
            IF SELF:_transactionReadHeld
                RETURN TRUE
            ENDIF
            SELF:_sLockOffSet := SELF:randNum()
            VAR offset := IIF(SELF:_useFoxLock, FoxSLockOfs, _OR(ComixSLockOfs, SELF:_sLockOffSet))
            VAR timer := LockTimer{}
            timer:Start()
            DO WHILE !SELF:_stream:SafeLock(offset, 1)
                IF !waitForLock
                    RETURN FALSE
                ENDIF
                timer:TimeOut(SELF:FullPath, offset, 1)
                System.Threading.Thread.Sleep(1)
            ENDDO
            SELF:_transactionReadHeld := TRUE
            RETURN TRUE

        PRIVATE METHOD ReleaseTransactionReadLock() AS VOID
            IF SELF:_transactionReadHeld .AND. SELF:_sharedLocks == 0 .AND. SELF:_exclusiveLocks == 0
                VAR offset := IIF(SELF:_useFoxLock, FoxSLockOfs, _OR(ComixSLockOfs, SELF:_sLockOffSet))
                SELF:_Unlock(offset, 1)
                SELF:_transactionReadHeld := FALSE
            ENDIF
            RETURN

        PRIVATE METHOD SyncLockedTransactionOverlay(overlay AS CdxTransactionOverlay) AS VOID
            IF SELF:_sharedLocks == 0 .AND. SELF:_exclusiveLocks == 0
                SELF:PrepareTransactionView(overlay)
            ENDIF
            SELF:SyncOverlayGeneration(overlay)
            RETURN

    END CLASS

    INTERNAL SEALED PARTIAL CLASS CdxTag
        INTERNAL METHOD CopyForTransactionRebuild(bag AS CdxOrderBag) AS CdxTag
            VAR copy := CdxTag{bag}
            copy:_orderName := SELF:_orderName
            copy:_KeyExpr := SELF:_KeyExpr
            copy:_ForExpr := SELF:_ForExpr
            copy:_keySize := SELF:_keySize
            copy:_Unique := SELF:_Unique
            copy:_Custom := SELF:_Custom
            copy:_Conditional := SELF:_Conditional
            copy:_Descending := SELF:_Descending
            copy:_NullableKey := SELF:_NullableKey
            copy:_Ansi := SELF:_Ansi
            copy:Candidate := SELF:Candidate
            copy:_Collation := SELF:_Collation
            IF !copy:EvaluateExpressions(FALSE)
                THROW Error{"Could not compile index tag " + SELF:OrderName}
            ENDIF
            copy:AllocateBuffers()
            RETURN copy

        INTERNAL METHOD RebindTransactionHeader(pageNumber AS DWORD, requireValid AS LOGIC) AS VOID
            IF SELF:_Header:PageNo != pageNumber
                SELF:Page := pageNumber
                SELF:_Header := CdxTagHeader{SELF:_bag, pageNumber, SELF:OrderName, SELF}
            ENDIF
            SELF:RefreshFromHeader(requireValid)
            RETURN

        INTERNAL PROPERTY ReplayDefinition AS STRING GET ;
            i"{SELF:_Header:Options}|{SELF:_Header:Descending}|{SELF:_Header:KeySize}|{SELF:_Header:KeyExpression}|{SELF:_Header:ForExpression}|{SELF:_Header:VFPCollation}"

        INTERNAL METHOD SaveReplayKey() AS RddKeyData
            VAR saved := RddKeyData{SELF:_keySize}
            SELF:_currentvalue:CopyTo(saved)
            RETURN saved

        INTERNAL METHOD RestoreReplayKey(saved AS RddKeyData) AS VOID
            saved:CopyTo(SELF:_currentvalue)
            SELF:ClearStack()
            RETURN

        INTERNAL METHOD ApplyRecordedKeyChange(change AS CdxTransactionKeyChange, removeOld AS LOGIC, addNew AS LOGIC) AS VOID
            VAR recordNumber := change:RecordNumber
            SELF:ClearStack()
            IF removeOld .AND. change:OldKey != NULL
                VAR found := SELF:_goRecord(change:OldKey, SELF:_keySize, recordNumber)
                IF found == recordNumber .AND. !SELF:Stack:Empty
                    VAR position := SELF:Stack:Top
                    SELF:DoAction(CdxAction.DeleteKey(position:Page, position:Pos))
                ENDIF
                SELF:ClearStack()
            ENDIF
            IF addNew .AND. change:NewKey != NULL
                IF SELF:Unique .OR. SELF:Candidate
                    VAR found := SELF:_locate(change:NewKey, SELF:_keySize, SearchMode.Left, SELF:_rootPage, 0)
                    IF found != 0
                        IF SELF:Candidate .AND. found != recordNumber
                            SELF:RejectCandidate(1884u, "Uniqueness of index " + SELF:OrderName + " is violated.")
                        ENDIF
                        SELF:ClearStack()
                        RETURN
                    ENDIF
                ENDIF
                IF !SELF:Unique
                    SELF:_locate(change:NewKey, SELF:_keySize, SearchMode.Right, SELF:_rootPage, recordNumber)
                ENDIF
                IF SELF:Stack:Empty
                    THROW Error{"Could not locate index key for " + SELF:OrderName}
                ENDIF
                VAR position := SELF:Stack:Top
                SELF:DoAction(CdxAction.InsertKey(position:Page, position:Pos, recordNumber, change:NewKey))
            ENDIF
            SELF:ClearStack()
            RETURN

        PRIVATE METHOD RecordKeyChange(recordNo AS DWORD, oldKey AS BYTE[], newKey AS BYTE[]) AS VOID
            VAR overlay := SELF:_bag:GetActiveTxnOverlay(TRUE)
            IF overlay != NULL
                SELF:_bag.TrackTransactionOperation(overlay)
                VAR change := CdxTransactionKeyChange{} {TagName := SELF:OrderName, Definition := SELF:ReplayDefinition, ;
                    RecordNumber := recordNo, Level := DbTransactionManager.CurrentLevel, ;
                    OldKey := (BYTE[])oldKey?:Clone(), NewKey := (BYTE[])newKey?:Clone()}
                overlay:Changes:Add(change)
                DbCommitJournal.Probe("stage.key", SELF:_bag:FullPath)
            ENDIF
            RETURN

        PRIVATE METHOD ChangeCustomTransactionKey(recordNo AS DWORD, add AS LOGIC) AS LOGIC
            LOCAL locked := FALSE AS LOGIC
            TRY
                IF SELF:Shared
                    locked := SELF:Xlock()
                    IF !locked
                        RETURN FALSE
                    ENDIF
                ENDIF
                SELF:_bag:TrackTransactionMutation()
                SELF:_saveCurrentKey(recordNo, SELF:_newvalue)
                VAR key := SELF:_newvalue:Key
                IF !add .AND. SELF:_goRecord(key, SELF:_keySize, recordNo) != recordNo
                    RETURN FALSE
                ENDIF
                VAR oldKey := IIF(add, NULL, key)
                VAR newKey := IIF(add, key, NULL)
                VAR change := CdxTransactionKeyChange{} {RecordNumber := recordNo, OldKey := oldKey, NewKey := newKey}
                SELF:ApplyRecordedKeyChange(change, !add, add)
                IF !SELF:_bag:SavePages()
                    RETURN FALSE
                ENDIF
                SELF:RecordKeyChange(recordNo, oldKey, newKey)
                RETURN TRUE
            FINALLY
                IF locked
                    SELF:UnLock()
                ENDIF
            END TRY

    END CLASS

END NAMESPACE
