//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
//
USING System.Collections.Generic
USING System.Linq
USING XSharp.RDD.Enums
USING XSharp.RDD.CDX
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

// Record images stay private until submission. Memo values must outlive their
// original FPT blocks, which another writer can replace while we are editing.
INTERNAL SEALED CLASS VfpEdit
    INTERNAL Original AS BYTE[]
    INTERNAL Image AS BYTE[]
    INTERNAL States AS BYTE[]
    INTERNAL OriginalMemos AS Dictionary<INT,OBJECT>
    INTERNAL Memos AS Dictionary<INT,OBJECT>
    INTERNAL Identity AS INT
    INTERNAL OwnsLock AS LOGIC
    INTERNAL Validated AS LOGIC
    INTERNAL Listed AS LOGIC
    INTERNAL PendingChecks AS HashSet<INT>
    INTERNAL ProbeRow AS VfpEdit
    INTERNAL Stored AS VfpEdit
    INTERNAL UniqueKeys AS Dictionary<CdxTag,RddKeyData>

    INTERNAL METHOD Copy(metadataOnly := FALSE AS LOGIC) AS VfpEdit
        VAR copy := (VfpEdit)SELF:MemberwiseClone()
        IF metadataOnly
            RETURN copy
        ENDIF
        copy:Image := (BYTE[])SELF:Image:Clone()
        copy:States := (BYTE[])SELF:States:Clone()
        IF SELF:PendingChecks != NULL
            copy:PendingChecks := HashSet<INT>{SELF:PendingChecks}
        ENDIF
        IF SELF:Memos != NULL
            copy:Memos := Dictionary<INT,OBJECT>{SELF:Memos}
        ENDIF
        RETURN copy
END CLASS

INTERNAL SEALED CLASS VfpEditFrame
    INTERNAL Prior := Dictionary<DWORD,VfpEdit>{} AS Dictionary<DWORD,VfpEdit>
    INTERNAL Appended AS DWORD
    INTERNAL NextId AS INT
    INTERNAL Generation AS INT64
    INTERNAL Position AS DWORD
END CLASS

INTERNAL SEALED CLASS VfpEdits
    INTERNAL Baseline AS VfpEdit
    INTERNAL Mode AS INT
    INTERNAL PROPERTY Pessimistic AS LOGIC GET Mode == 2 .OR. Mode == 4
    INTERNAL FirstAppend AS DWORD
    INTERNAL KeepOrdinal AS LOGIC
    INTERNAL Appended AS DWORD
    INTERNAL NextId AS INT
    INTERNAL Generation AS INT64
    INTERNAL Frames AS VfpEditFrame[]
    INTERNAL Tag AS CdxTag
    INTERNAL Keys AS List<RddKeyData>
    INTERNAL Position AS RddKeyData
    INTERNAL Cursor AS INT
    INTERNAL Rows := SortedDictionary<DWORD,VfpEdit>{} AS SortedDictionary<DWORD,VfpEdit>
END CLASS

PARTIAL CLASS DBFVFP IMPLEMENTS IVfpBufferedDml, IVfpBufferAccess, IVfpBufferTransaction
    PRIVATE _edits AS VfpEdits
    PRIVATE _submittingAppend AS VfpEdit
    // A physical append can fail after publication, e.g. on header unlock.
    PRIVATE _appendAccepted AS LOGIC
    PRIVATE _appendUncertain AS LOGIC
    PRIVATE _pendingUnlock AS DWORD
    PRIVATE _bufferHeaderPending AS LOGIC
    PRIVATE _bufferTransactionCleanup AS LOGIC

    PRIVATE METHOD BufferFrame(index AS INT) AS VfpEditFrame
        VAR edits := SELF:_edits
        edits:Frames ??= VfpEditFrame[]{DbTransactionSession.MaxNestingLevel}
        edits:Frames[index] ??= VfpEditFrame{}{Appended := edits:Appended, NextId := edits:NextId, Generation := edits:Generation}
        RETURN edits:Frames[index]

    // Only an unvalidated entry edit takes the cursor back to that row.
    // Otherwise rollback keeps the current position, bounded by the restored EOF.
    PUBLIC METHOD BeginBufferLevel(level AS INT) AS VOID
        IF SELF:SharedBufferArea
            SELF:BeginLockLevel(level)
        ENDIF
        IF SELF:_edits != NULL .AND. !SELF:_EoF .AND. SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row) .AND. !row:Validated
            SELF:BufferFrame(level - 1):Position := SELF:_RecNo
        ENDIF
        RETURN

    // Remember each entry only on its first change at a level. Recording the
    // parent image here also handles edits first made in a nested transaction.
    PRIVATE METHOD SaveBuffer(record AS DWORD, validating := FALSE AS LOGIC) AS VOID
        VAR edits := SELF:_edits
        IF !validating
            edits:Keys := NULL
        ENDIF
        IF SELF:IsParticipatingInTransaction
            FOR VAR index := 0 TO DbTransactionManager.CurrentLevel - 1
                VAR prior := SELF:BufferFrame(index):Prior
                IF !prior:ContainsKey(record)
                    edits:Rows:TryGetValue(record, OUT VAR row)
                    prior:Add(record, row)
                ENDIF
            NEXT
        ENDIF
        RETURN

    PUBLIC METHOD FinishBufferLevel(level AS INT, rollback AS LOGIC) AS VOID
        IF SELF:SharedBufferArea
            SELF:FinishLockLevel(level, rollback)
        ENDIF
        VAR edits := SELF:_edits
        IF rollback .AND. edits != NULL
            edits:Baseline := NULL
        ENDIF
        IF edits == NULL .OR. edits:Frames == NULL
            RETURN
        ENDIF
        VAR frame := edits:Frames[level - 1]
        edits:Frames[level - 1] := NULL
        IF rollback .AND. frame != NULL
            // A drained buffer restarts at -1. Only follow IDs from the restored batch.
            VAR pending := IIF(edits:Generation == frame:Generation, SELF:PendingId, 0)
            FOREACH VAR item IN frame:Prior
                IF item:Value == NULL
                    IF edits:Rows:TryGetValue(item:Key, OUT VAR row) .AND. row:OwnsLock .AND. SELF:_Locks:Contains(item:Key)
                        SELF:_unlockRecord(item:Key)
                    ENDIF
                    edits:Rows:Remove(item:Key)
                ELSE
                    edits:Rows[item:Key] := item:Value
                    // Reclaim the lock before transaction cleanup releases it.
                    IF item:Value:OwnsLock .AND. !SELF:_Locks:Contains(item:Key) .AND. SELF:_HasRetainedRecordLock(item:Key, FALSE)
                        SELF:_Locks:Add(item:Key)
                    ENDIF
                ENDIF
            NEXT
            edits:FirstAppend := 0
            edits:Appended := frame:Appended
            edits:NextId := frame:NextId
            edits:Generation := frame:Generation
            edits:Keys := NULL
            edits:Position := NULL
            IF frame:Position != 0
                SELF:_RecNo := frame:Position
                SELF:_SetEOF(FALSE)
                SELF:_SetBOF(FALSE)
            ELSEIF edits:Appended > 0 .AND. edits:Mode >= 4
                // Follow a surviving edit. A submitted row keeps its physical ordinal
                // even if the frame temporarily restores another edit into that slot.
                VAR slot := IIF(pending < 0, SELF:PendingSlot(pending, SELF:_RecNo), 0u)
                edits:KeepOrdinal := slot == 0
                IF slot != 0
                    SELF:_RecNo := slot
                ENDIF
            ENDIF
            SELF:_BufferValid := FALSE
        ENDIF
        RETURN

    OVERRIDE PROPERTY RecId AS OBJECT GET IIF(SELF:_edits == NULL, (OBJECT)SELF:RecNo, (OBJECT)SELF:BufferRecord)

    OVERRIDE METHOD GoToId(identity AS OBJECT) AS LOGIC
        IF SELF:_edits != NULL .AND. identity IS IConvertible .AND. !(identity IS STRING)
            VAR number := Convert.ToInt64(identity)
            IF number < 0
                SELF:SyncSharedAppends()
                VAR slot := SELF:PendingSlot(number)
                IF slot != 0
                    RETURN SELF:GoTo(slot)
                ENDIF
                SELF:_dbfError(5u, Gencode.EG_ARG, "GO", FALSE)
                RETURN FALSE
            ENDIF
        ENDIF
        RETURN SUPER:GoToId(identity)

    PRIVATE METHOD SyncSharedAppends() AS VOID
        IF SELF:Shared .AND. SELF:_edits != NULL .AND. SELF:_edits:Appended > 0
            SELF:VisibleCount(SUPER:RecCount)
        ENDIF
        RETURN

    PRIVATE PROPERTY PendingId AS INT
        GET
            IF !SELF:_EoF .AND. SELF:_edits != NULL .AND. SELF:_edits:Appended > 0 .AND. ;
                    SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row) .AND. row:Identity < 0
                RETURN row:Identity
            ENDIF
            RETURN 0
        END GET
    END PROPERTY

    PRIVATE METHOD PendingSlot(identity AS INT64, hint := 0u AS DWORD) AS DWORD
        VAR edits := SELF:_edits
        IF edits != NULL .AND. edits:Appended > 0
            IF hint != 0 .AND. edits:Rows:TryGetValue(hint, OUT VAR row) .AND. row:Identity == identity
                RETURN hint
            ENDIF
            FOREACH VAR item IN edits:Rows
                IF item:Value:Identity == identity
                    RETURN item:Key
                ENDIF
            NEXT
        ENDIF
        RETURN 0

    // Keep virtual rows contiguous after a partial update or an external append.
    PRIVATE METHOD AdjustAppends(count AS DWORD) AS DWORD
        VAR edits := SELF:_edits
        IF edits:Appended > 0 .AND. edits:FirstAppend != count + 1
            VAR pending := edits:Rows:Where({ item => item:Value:Original == NULL }):ToArray()
            FOREACH VAR item IN pending
                SELF:SaveBuffer(item:Key)
                edits:Rows:Remove(item:Key)
            NEXT
            edits:FirstAppend := count + 1
            VAR number := count
            VAR position := IIF(edits:KeepOrdinal, 0u, SELF:_RecNo)
            edits:KeepOrdinal := FALSE
            FOREACH VAR item IN pending
                number++
                SELF:SaveBuffer(number)
                edits:Rows:Add(number, item:Value)
                IF item:Key == position
                    SELF:_RecNo := number
                ENDIF
            NEXT
        ENDIF
        RETURN count + edits:Appended

    PUBLIC METHOD PrepareBufferedWrite() AS LOGIC
        SELF:ResolveBufferRelation()
        RETURN SELF:FinishBufferCleanup() .AND. SELF:LeaveBufferRow(FALSE)

    METHOD IVfpBufferedDml.SkipImportRow() AS LOGIC
        // A DBF predicate reads the source, but each rejected row consumes a destination key.
        SELF:_SetBOF(FALSE)
        RETURN SELF:_SuppliedAutoIncrement({ pos => TRUE }) == NULL .OR. ;
            (SELF:_CheckReadOnlyWrite() .AND. SELF:ReserveBufferedCounters((BYTE[])SELF:_BlankBuffer:Clone()))

    // Copy the deletion flag into the initial image so rules and filtered indexes
    // see the same row that will be written, even without buffering.
    METHOD IVfpBufferedDml.AppendTransfer(source AS IRdd, info AS DbTransInfo) AS LOGIC
        IF info:SourceFields == NULL
            info:MapFields(FALSE)
        ENDIF
        VAR fields := info:SourceFields
        info:Skipped := FALSE
        IF !SELF:AppendValidatedValues({ pos => fields[pos] != 0 .AND. fields[pos] <= info:SuppliedColumns }, ;
                { pos => IIF(info:ConvertValue == NULL, source:GetValue(fields[pos]), ;
                    info:ConvertValue(SELF:GetField(pos), source:GetValue(fields[pos]), source:GetField(fields[pos]))) }, source:Deleted, info:Csv)
            // A rejected value can fail before the driver creates a provisional row.
            IF (info:ConvertValue != NULL .OR. info:Csv) .AND. RuntimeState.LastRddError IS Error VAR error .AND. ;
                    (error:SubCode == 1581u .OR. error:SubCode == 1582u .OR. error:SubCode == 1583u .OR. ;
                     error:SubCode == 1884u .OR. error:SubCode == 1886u) .AND. !error:Data:Contains("DBFVFP.AppendedRecord")
                SELF:GoTo(0)
                RuntimeState.LastRddError := error
            ENDIF
            RETURN FALSE
        ENDIF
        IF SELF:_edits == NULL
            RETURN !SELF:Shared .OR. SELF:UnLock(SELF:RecNo)
        ENDIF
        LOCAL accepted := FALSE AS LOGIC
        TRY
            IF info:CsvFilter != NULL
                // CSV predicates see converted fields and generated values on the proposed row.
                IF !DbTransInfo.TestImportFilter(SELF, info:CsvFilter, OUT VAR match)
                    RETURN FALSE
                ENDIF
                IF !match
                    info:Skipped := TRUE
                    RETURN TRUE
                ENDIF
            ENDIF
            accepted := SELF:PrepareBufferedWrite()
            RETURN accepted
        FINALLY
            IF !accepted .AND. SELF:FieldState(0, 0) >= 3
                VAR failure := RuntimeState.LastRddError
                SELF:RevertRows(FALSE)
                RuntimeState.LastRddError := failure
            ENDIF
        END TRY

    // An unbuffered DBF reserves physical space on APPEND. Evaluate ARRAY and CSV FOR
    // on a provisional row so rejected records never extend the file.
    METHOD IVfpBufferedDml.AppendProvisionalRows(appendRows AS Func<IVfpBufferedDml, LOGIC>) AS LOGIC
        IF SELF:_edits != NULL
            RETURN appendRows(SELF)
        ENDIF
        IF SELF:GetType() != TYPEOF(DBFVFP)
            RETURN appendRows(NULL)
        ENDIF
        IF !SELF:GoCold()
            RETURN FALSE
        ENDIF
        SELF:EnsureStructuralIndex()
        // Keep CURSORGETPROP("Buffering") unchanged during the predicate.
        SELF:_edits := VfpEdits{}{Mode := 1}
        TRY
            RETURN appendRows(SELF) .AND. SELF:PrepareBufferedWrite()
        FINALLY
            IF SELF:_edits:Rows:Count != 0
                VAR failure := RuntimeState.LastRddError
                SELF:RevertRows(TRUE)
                RuntimeState.LastRddError := failure
            ENDIF
            SELF:_edits := NULL
            SELF:_BufferValid := FALSE
        END TRY

    // A SQL source can request the submitted version even when positioned
    // on a provisional append. Restore the caller's exact position afterwards.
    PUBLIC METHOD ReadBufferView(includeEdits AS LOGIC, readRows AS Action) AS LOGIC
        IF includeEdits
            IF !SELF:PrepareBufferedWrite()
                RETURN FALSE
            ENDIF
            readRows()
            RETURN TRUE
        ENDIF
        SELF:ResolveBufferRelation()
        SELF:SyncSharedAppends()
        VAR saved := SELF:_CaptureReplaySnapshot()
        VAR edits := SELF:_edits
        VAR found := SELF:_Found
        TRY
            SELF:_edits := NULL
            SELF:_RecCount := SELF:_calculateRecCount()
            IF !SUPER:GoTo(1)
                RETURN FALSE
            ENDIF
            readRows()
            RETURN TRUE
        FINALLY
            SELF:_edits := edits
            SELF:_RestoreRecordBufferAfterReplay(saved)
            SELF:Found := found
        END TRY

    // SQL readers own the submitted records. Overlay only the changed rows,
    // keeping their original values and signed identities but no source locks.
    PUBLIC METHOD CopyBufferSnapshot(target AS IRdd, copyRows AS Action) AS LOGIC
        VAR reader := target ASTYPE DBFVFP
        IF reader == NULL .OR. !reader:IsTemporaryCursor .OR. reader:_edits != NULL .OR. ;
                reader:_RecordLength != SELF:_RecordLength .OR. !SELF:ReadBufferView(FALSE, copyRows)
            RETURN FALSE
        ENDIF
        VAR edits := SELF:_edits
        VAR snapshot := VfpEdits{}{Mode := edits:Mode, Appended := edits:Appended, ;
            FirstAppend := edits:FirstAppend, NextId := edits:NextId, Generation := edits:Generation}
        FOREACH VAR item IN edits:Rows
            VAR row := item:Value:Copy()
            row:OwnsLock := FALSE
            snapshot:Rows:Add(item:Key, row)
        NEXT
        reader:_edits := snapshot
        reader:_BufferValid := FALSE
        RETURN reader:GoTop()

    // Resolve a deferred child seek before choosing a row. The seek itself can
    // submit the previous row, so internal submission must bypass this step.
    PRIVATE METHOD ResolveBufferRelation() AS VOID
        IF SELF:MustForceRel .AND. !SELF:ForceRel()
            THROW RuntimeState.LastRddError ?? Error{"Cannot position related buffer"}
        ENDIF
        RETURN

    PRIVATE _probingIndex AS LOGIC
    PRIVATE _probeKey AS RddKeyData

    // INDEXSEEK(.F.) sees the last validated version, including memo-backed keys.
    // On the first edit fall through to the submitted record, independently of OLDVAL.
    PRIVATE METHOD ReadBufferRow(row OUT VfpEdit) AS LOGIC
        IF !SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT row)
            RETURN FALSE
        ENDIF
        IF SELF:_probingIndex .AND. !row:Validated
            row := row:ProbeRow
        ENDIF
        RETURN row != NULL

    PROPERTY IVfpBufferedDml.HasCurrentOrder AS LOGIC GET SELF:CurrentOrder != NULL
    INTERNAL PROPERTY MatchingKey AS LOGIC AUTO

    PUBLIC METHOD ProbeIndex(seek AS Func<LOGIC>) AS LOGIC
        RETURN SELF:ProbeIndex(seek, FALSE, FALSE, OUT VAR hit) .AND. hit

    METHOD IVfpBufferedDml.ProbeIndex(seek AS Func<LOGIC>, keyMatch AS LOGIC, move AS LOGIC, hit OUT LOGIC) AS LOGIC
        RETURN SELF:ProbeIndex(seek, keyMatch, move, OUT hit)

    PUBLIC METHOD KeyMatch(seek AS Func<LOGIC>) AS LOGIC
        RETURN SELF:ProbeIndex(seek, TRUE, FALSE, OUT VAR hit) .AND. hit

    PRIVATE METHOD ProbeIndex(seek AS Func<LOGIC>, keyMatch AS LOGIC, move AS LOGIC, hit OUT LOGIC) AS LOGIC
        hit := FALSE
        SELF:ResolveBufferRelation()
        // KEYMATCH validates the current key (submitting row buffers), but
        // unlike INDEXSEEK it preserves both FOUND and the record position.
        IF keyMatch .AND. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        SELF:SyncSharedAppends()
        VAR saved := SELF:_CaptureReplaySnapshot()
        VAR matching := SELF:MatchingKey
        LOCAL target := NULL AS OBJECT
        VAR probing := SELF:_probingIndex
        VAR previousKey := SELF:_probeKey
        LOCAL matched := NULL AS RddKeyData
        VAR order := SELF:CurrentOrder
        VAR evaluating := SELF:EvalProbe
        VAR found := SELF:_Found
        VAR valid := SELF:_isValid
        TRY
            SELF:_probeKey := NULL
            SELF:_probingIndex := TRUE
            SELF:EvalProbe := TRUE
            SELF:MatchingKey := keyMatch
            hit := seek()
            IF !keyMatch
                found := hit
                IF hit .AND. move
                    target := SELF:RecId
                    IF SELF:BufferMode >= 4 .AND. IIF(saved:PendingId < 0, Object.Equals(target, saved:PendingId), SELF:_RecNo == saved:RecNo)
                        matched := SELF:_probeKey
                    ENDIF
                ENDIF
            ENDIF
        FINALLY
            VAR tag := SELF:CurrentOrder
            IF !keyMatch .AND. found .AND. SELF:_RecNo == saved:RecNo
                IF SELF:_edits != NULL .AND. SELF:_edits:Rows:Count == 0 .AND. SELF:_edits:Mode >= 4
                    SELF:_edits:Tag := tag
                    SELF:_edits:Position := tag?:BufferedPosition(saved:RecNo)
                ENDIF
            ELSEIF SELF:_edits != NULL .AND. SELF:_edits:Tag == tag
                SELF:_edits:Position := NULL
            ENDIF
            tag?:ClearStack()
            SELF:MatchingKey := matching
            SELF:EvalProbe := evaluating
            SELF:_probingIndex := probing
            SELF:_probeKey := previousKey
            SELF:_RestoreRecordBufferAfterReplay(saved)
            SELF:_isValid := valid
            IF !keyMatch
                SELF:_SetBOF(FALSE)
            ENDIF
            SELF:Found := found
        END TRY
        // INDEXSEEK only leaves the current row on a hit. Validation can change
        // its key, so move to the identity found in the last validated image.
        IF target != NULL
            IF !SELF:GoToId(target)
                RETURN FALSE
            ENDIF
            IF matched != NULL .AND. SELF:CurrentOrder == order .AND. matched:Recno == SELF:_RecNo
                // Resume SKIP at the key found before validation changed the row.
                SELF:_edits:Tag := order
                SELF:_edits:Position := matched
            ENDIF
            SELF:Found := TRUE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD LeaveBufferRow(moving := TRUE AS LOGIC) AS LOGIC
        IF moving .AND. !SELF:_probingIndex .AND. SELF:_edits != NULL
            SELF:_edits:Baseline := NULL
        ENDIF
        IF SELF:_probingIndex .OR. SELF:_edits == NULL .OR. SELF:_edits:Rows:Count == 0
            RETURN TRUE
        ENDIF
        IF SELF:_edits:Mode < 4
            RETURN SELF:SubmitBufferRows(0, FALSE, NULL)
        ENDIF
        RETURN SELF:TryValidatePendingRow()

    PRIVATE METHOD RememberBufferError(ex AS Exception) AS VOID
        IF ex IS Error VAR failure
            failure:Data["TABLEUPDATE.Area"] := SELF:Area
            failure:Data["TABLEUPDATE.Alias"] := SELF:Alias:ToUpperInvariant()
            RuntimeState.DataSession:LastBufferError := failure
        ENDIF
        RETURN

    PRIVATE METHOD TryValidatePendingRow() AS LOGIC
        TRY
            SELF:ValidatePendingRow()
            RETURN TRUE
        CATCH ex AS Exception
            SELF:_ReportVfpWriteError(ex, "DBFVFP.Validate")
            SELF:RememberBufferError(RuntimeState.LastRddError)
            RETURN FALSE
        END TRY

    PRIVATE METHOD ValidatePendingRow() AS VOID
        IF !SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row) .OR. row:Validated
            RETURN
        ENDIF
        IF row:Image[0] != (BYTE)c'*'
            IF row:PendingChecks != NULL
                FOREACH VAR position IN row:PendingChecks
                    VAR field := (DbfColumn)SELF:_GetColumn(position)
                    SELF:CheckRule(field:RuleExpression, field:RuleText, field:ColumnName, 1582u)
                NEXT
            ENDIF
            SELF:CheckRecordRule()
        ENDIF
        VAR bag := SELF:CandidateBag()
        IF bag != NULL
            USING VAR lease := CandidateWriteLock{bag}
            // A pending owner can release its physical key. Validate its replacement
            // against the other pending images, keeping submission strict.
            SELF:ValidateCandidateKeys(SELF:_RecNo, { number => SELF:_edits:Rows:ContainsKey(number) })
        ENDIF
        IF SELF:IsParticipatingInTransaction
            // A nested rollback can restore the same row held by the parent frame.
            VAR frame := SELF:BufferFrame(DbTransactionManager.CurrentLevel - 1)
            IF !frame:Prior:TryGetValue(SELF:_RecNo, OUT VAR prior) .OR. row == prior
                SELF:SaveBuffer(SELF:_RecNo, TRUE)
                row := row:Copy(TRUE)
                SELF:_edits:Rows[SELF:_RecNo] := row
            ENDIF
        ENDIF
        IF SELF:_edits:Mode >= 4
            row:UniqueKeys := SELF:ReadUniqueKeys(row)
        ENDIF
        IF SELF:Shared .AND. SELF:_edits:Pessimistic .AND. row:Original != NULL
            SELF:StoredImage(row)
        ENDIF
        row:ProbeRow := NULL
        row:Validated := TRUE
        row:Listed := TRUE
        row:PendingChecks := NULL
        RETURN

    PRIVATE METHOD ValidatePendingCandidates(tag AS CdxTag, key AS RddKeyData) AS VOID
        VAR other := RddKeyData{key:Key:Length}
        VAR record := SELF:_RecNo
        VAR saved := SELF:_ruleBuffer
        VAR memos := SELF:_imageMemos
        TRY
            FOREACH VAR item IN SELF:_edits:Rows
                IF item:Key != record
                    SELF:_RecNo := item:Key
                    SELF:_ruleBuffer := item:Value:Image
                    SELF:_imageMemos := item:Value:Memos
                    tag:CheckPendingCandidate(key, item:Key, other)
                ENDIF
            NEXT
        FINALLY
            SELF:_RecNo := record
            SELF:_ruleBuffer := saved
            SELF:_imageMemos := memos
            SELF:_NullColumn?:GetValue(saved ?? SELF:_RecordBuffer)
        END TRY

    PRIVATE METHOD ReserveBufferedCounters(image AS BYTE[]) AS LOGIC
        VAR acquire := SELF:Shared .AND. !SELF:_HeaderLocked .AND. !SELF:HasSiblingLock(0, TRUE)
        IF acquire .AND. !SELF:HeaderLock(DbLockMode.Lock)
            SELF:_dbfError(108u, Gencode.EG_LOCK_ERROR, "APPEND", FALSE)
            RETURN FALSE
        ENDIF
        LOCAL released := TRUE AS LOGIC
        TRY
            VAR exhausted := SELF:_ReserveAutoIncrementValues(image)
            IF exhausted != NULL
                SELF:_dbfError(Subcodes.ERDD_DATAWIDTH, Gencode.EG_NUMOVERFLOW, "APPEND", ;
                    "Auto-increment counter for '" + exhausted:Name + "' is exhausted", FALSE)
                RETURN FALSE
            ENDIF
        FINALLY
            IF acquire
                released := SELF:HeaderLock(DbLockMode.UnLock)
            ENDIF
        END TRY
        RETURN released

    PRIVATE METHOD BufferAppend(supplied AS Predicate<INT>) AS LOGIC
        SELF:ResolveBufferRelation()
        IF !SELF:FinishBufferCleanup() .OR. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF !SELF:_CheckReadOnlyWrite()
            RETURN FALSE
        ENDIF
        VAR edits := SELF:_edits
        VAR number := SELF:RecCount + 1
        SELF:SaveBuffer(number)
        VAR row := VfpEdit{}
        row:Image := (BYTE[])SELF:_BlankBuffer:Clone()
        IF SELF:_appendDeleted
            row:Image[0] := (BYTE)c'*'
        ENDIF
        row:States := Enumerable.Repeat<BYTE>(3, SELF:FieldCount + 1):ToArray()
        LOCAL reserved := FALSE AS LOGIC
        SELF:_ruleBuffer := row:Image
        TRY
            FOR VAR i := 1 TO SELF:FieldCount
                VAR column := (DbfColumn)SELF:_GetColumn(i)
                IF column:IsMemo
                    row:Memos ??= Dictionary<INT,OBJECT>{}
                    SELF:_imageMemos := row:Memos
                    row:Memos[i] := column:BlankValue()
                ENDIF
                IF column IS DbfAutoIncrementColumn
                    IF !reserved .AND. !SELF:ReserveBufferedCounters(row:Image)
                        RETURN FALSE
                    ENDIF
                    reserved := TRUE
                    IF SELF:_appendValueAt != NULL .AND. supplied(i) .AND. !SELF:AllowGeneratedField(column)
                        RETURN FALSE
                    ENDIF
                    row:States[i] := 4
                    LOOP
                ELSEIF SELF:AppendValue(column, i, supplied, OUT VAR value) .AND. !SELF:ChangeImage(row, i, value)
                    RETURN FALSE
                ENDIF
            NEXT
            IF !SELF:_appendDeleted .AND. SELF:HasWriteRules
                SELF:CheckBufferedFields(row, SELF:_appendValueAt == NULL .AND. SELF:_appendValues == NULL)
            ENDIF
        CATCH ex AS Exception
            SELF:_ReportVfpWriteError(ex, "DBFVFP.Append")
            SELF:RememberBufferError(RuntimeState.LastRddError)
            RETURN FALSE
        FINALLY
            SELF:_ruleBuffer := NULL
            SELF:_imageMemos := NULL
            SELF:_NullColumn?:GetValue(SELF:_RecordBuffer)
        END TRY
        IF edits:Mode >= 4
            IF edits:NextId == 0
                edits:Generation++
            ENDIF
            edits:NextId--
            row:Identity := edits:NextId
        ELSE
            row:Identity := (INT)number
        ENDIF
        edits:Rows:Add(number, row)
        IF edits:Appended == 0
            edits:FirstAppend := number
        ENDIF
        edits:Appended++
        edits:Baseline := NULL
        RETURN SELF:FinishBufferMove(SELF:_Found, SUPER:GoTo(number))

    PRIVATE METHOD CheckBufferedFields(row AS VfpEdit, defer AS LOGIC) AS VOID
        FOR VAR i := 1 TO SELF:FieldCount
            VAR field := SELF:_GetColumn(i)
            IF String.IsNullOrEmpty(field:RuleExpression)
                LOOP
            ENDIF
            IF defer
                // APPEND BLANK and RECALL allow required fields to be filled before leaving.
                row:PendingChecks ??= HashSet<INT>{}
                row:PendingChecks:Add(i)
            ELSE
                SELF:CheckRule(field:RuleExpression, field:RuleText, field:ColumnName, 1582u)
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD SubmitAppend(row AS VfpEdit) AS LOGIC
        SELF:_appendAccepted := FALSE
        SELF:_submittingAppend := row
        TRY
            SELF:_bufferLockOwner := SELF:SiblingLockOwner(0)
            IF !SELF:Append(FALSE) .OR. !SELF:GoCold()
                RETURN FALSE
            ENDIF
            SELF:_appendAccepted := TRUE
            IF SELF:Shared .AND. SELF:_borrowedAppend == 0
                SELF:_pendingUnlock := SELF:_RecNo
                RETURN SELF:FinishBufferUnlock()
            ENDIF
            RETURN TRUE
        CATCH ex AS Exception
            SELF:_ReportVfpWriteError(ex, "TABLEUPDATE")
            RETURN FALSE
        FINALLY
            // _AppendLock adds a borrowed record to the local lock list.
            IF SELF:_borrowedAppend != 0
                SELF:ForgetBorrowedLock(SELF:_borrowedAppend)
                SELF:_borrowedAppend := 0
            ENDIF
            SELF:_bufferLockOwner := NULL
            SELF:_submittingAppend := NULL
            IF SELF:_appendUncertain
                SELF:_Hot := FALSE
                SELF:_NewRecord := FALSE
            ENDIF
        END TRY

    PUBLIC PROPERTY BufferMode AS INT GET IIF(SELF:_edits == NULL, 1, SELF:_edits:Mode)
    PUBLIC PROPERTY BufferRecord AS INT
        GET
            SELF:ResolveBufferRelation()
            IF SELF:_edits != NULL .AND. SELF:_edits:Mode >= 4 .AND. SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row)
                RETURN row:Identity
            ENDIF
            RETURN (INT)SELF:_RecNo
        END GET
    END PROPERTY

    PUBLIC METHOD SetBufferMode(mode AS INT) AS LOGIC
        SELF:ResolveBufferRelation()
        IF mode == 1 .AND. SELF:_edits == NULL
            RETURN TRUE
        ENDIF
        IF mode < 1 .OR. mode > 5 .OR. SELF:GetType() != TYPEOF(DBFVFP) .OR. SELF:IsAttachedReader
            RETURN FALSE
        ENDIF
        IF SELF:RejectTransactionCommand("CURSORSETPROP")
            RETURN FALSE
        ENDIF
        IF !SELF:FinishBufferCleanup() .OR. !SELF:LeaveBufferRow()
            RETURN FALSE
        ENDIF
        IF mode >= 4 .AND. SELF:BufferMode >= 4
            SELF:_edits:Mode := mode
            RETURN TRUE
        ENDIF
        IF SELF:RejectPendingEdits("CURSORSETPROP") .OR. !SELF:GoCold()
            RETURN FALSE
        ENDIF
        IF mode != 1
            SELF:EnsureStructuralIndex()
        ENDIF
        SELF:_edits := IIF(mode == 1, NULL, VfpEdits{}{Mode := mode})
        SELF:_BufferValid := FALSE
        RETURN TRUE

    PRIVATE METHOD RejectPendingEdits(operation AS STRING) AS LOGIC
        IF SELF:_edits == NULL .OR. SELF:_edits:Rows:Count == 0
            RETURN FALSE
        ENDIF
        SELF:_dbfError(1545u, Gencode.EG_UNSUPPORTED, operation, FALSE)
        RETURN TRUE

    PRIVATE PROPERTY BufferedOrder AS LOGIC GET SELF:_edits != NULL .AND. SELF:_edits:Rows:Count != 0 .AND. SELF:CurrentOrder != NULL

    // A UNIQUE key is claimed on validation, not in record-number order.
    // Keep suppressed keys (Recno == 0) until the key itself changes. The
    // dictionary is replaced, never mutated, so rollback can reuse it.
    PRIVATE METHOD ReadUniqueKeys(row AS VfpEdit) AS Dictionary<CdxTag,RddKeyData>
        LOCAL keys := NULL AS Dictionary<CdxTag,RddKeyData>
        FOREACH VAR bag IN SELF:_indexList:Bags
            FOREACH VAR tag IN bag:Tags
                IF !tag:Unique .OR. tag:Candidate
                    LOOP
                ENDIF
                VAR key := tag:BufferedKey(SELF:_RecNo)
                IF row != NULL .AND. key:ForCond .AND. !SELF:OwnsUniqueKey(row, tag, key)
                    key:Recno := 0
                ENDIF
                keys ??= Dictionary<CdxTag,RddKeyData>{}
                keys:Add(tag, key)
            NEXT
        NEXT
        RETURN keys

    PRIVATE METHOD OwnsUniqueKey(row AS VfpEdit, tag AS CdxTag, key AS RddKeyData) AS LOGIC
        IF row:UniqueKeys != NULL .AND. row:UniqueKeys:TryGetValue(tag, OUT VAR prior) .AND. prior:ForCond .AND. tag:SameBufferedKey(prior, key)
            RETURN IIF(row:Listed, prior:Recno != 0, tag:UniqueOwner(key:Key) == SELF:_RecNo)
        ENDIF
        VAR owner := tag:UniqueOwner(key:Key)
        IF owner != 0 .AND. owner != SELF:_RecNo .AND. (!SELF:_edits:Rows:TryGetValue(owner, OUT VAR current) .OR. !current:Listed)
            RETURN FALSE
        ENDIF
        FOREACH VAR other IN SELF:_edits:Rows:Values
            IF other != row .AND. other:Listed .AND. other:UniqueKeys != NULL .AND. other:UniqueKeys:TryGetValue(tag, OUT VAR held) .AND. ;
                    held:Recno != 0 .AND. held:ForCond .AND. tag:SameBufferedKey(held, key)
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

    PRIVATE METHOD VisibleKey(record AS DWORD) AS LOGIC
        IF SELF:MatchingKey .OR. (!RuntimeState.Deleted .AND. !SELF:_FilterInfo:Active)
            RETURN TRUE
        ENDIF
        IF !SELF:__Goto(record)
            THROW RuntimeState.LastRddError ?? Error{"Cannot read buffered index record"}
        ENDIF
        RETURN (!RuntimeState.Deleted .OR. !SELF:Deleted) .AND. ;
            (!SELF:_FilterInfo:Active .OR. SELF:_FilterInfo:FilterBlock == NULL .OR. SELF:EvalFilter(SELF:_FilterInfo:FilterBlock))

    // A changed physical key leaves two starting points in the same sorted list.
    // Resume physical rows at the old key and pending rows beyond the new key.
    PRIVATE METHOD SkipChangedKey(keys AS List<RddKeyData>, index AS INT, move AS INT) AS INT
        VAR edits := SELF:_edits
        VAR step := Math.Sign(move)
        VAR physical := edits:Tag:BufferedInsertionPoint(keys, edits:Position) - IIF(move > 0, 0, 1)
        VAR pending := index + step
        index := IIF(move > 0, Math.Min(physical, pending), Math.Max(physical, pending))
        DO WHILE index >= 0 .AND. index < keys:Count
            VAR first := IIF(edits:Rows:ContainsKey(keys[index]:Recno), pending, physical)
            IF IIF(step > 0, index >= first, index <= first)
                move -= step
                IF move == 0
                    EXIT
                ENDIF
            ENDIF
            index += step
        ENDDO
        RETURN index

    PRIVATE METHOD MoveBuffered(move AS INT, edge AS LOGIC, seek AS DbSeekInfo) AS LOGIC
        VAR edits := SELF:_edits
        VAR tag := SELF:CurrentOrder
        VAR keys := edits:Keys
        VAR rebuild := keys == NULL .OR. edits:Tag != tag .OR. SELF:Shared .OR. edge
        // Refresh before capturing the starting slot, omitted row or UNIQUE owners.
        VAR count := IIF(rebuild, SELF:RecCount, 0u)
        VAR start := SELF:_RecNo
        IF rebuild
            LOCAL omit := 0 AS DWORD
            IF SELF:_probingIndex .AND. edits:Rows:TryGetValue(start, OUT VAR row) .AND. ;
                    !row:Validated .AND. row:Original == NULL .AND. row:ProbeRow == NULL
                omit := start
            ENDIF
            VAR saved := SELF:_CaptureReplaySnapshot()
            TRY
                IF tag:Unique .AND. !tag:Candidate
                    VAR changes := Dictionary<DWORD,RddKeyData>{}
                    FOREACH VAR item IN edits:Rows
                        VAR pending := item:Value
                        IF pending:Listed .AND. pending:UniqueKeys != NULL .AND. pending:UniqueKeys:TryGetValue(tag, OUT VAR key)
                            changes:Add(item:Key, key)
                        ENDIF
                    NEXT
                    keys := tag:BufferedUniqueKeys(changes)
                ELSE
                    keys := tag:BufferedKeys(count, omit)
                ENDIF
            FINALLY
                SELF:_RestoreRecordBufferAfterReplay(saved)
            END TRY
            IF keys == NULL
                RETURN FALSE
            ENDIF
        ENDIF
        LOCAL found := FALSE AS LOGIC
        VAR index := edits:Cursor
        IF edge
            IF move == 0
                index := tag:BufferedSeek(keys, seek, SELF:VisibleKey, OUT found)
            ELSE
                index := IIF(move > 0, 0, keys:Count - 1)
                DO WHILE index >= 0 .AND. index < keys:Count .AND. !SELF:VisibleKey(keys[index]:Recno)
                    index += move
                ENDDO
            ENDIF
        ELSE
            IF index < 0 .OR. index >= keys:Count .OR. keys[index]:Recno != start
                index := IIF(SELF:EoF, keys:Count, keys:FindIndex({ item => item:Recno == start }))
                IF index < 0
                    index := tag:BufferedInsertionPoint(keys, start) - IIF(move > 0, 1, 0)
                ENDIF
            ENDIF
            IF edits:Position != NULL .AND. edits:Tag == tag .AND. edits:Position:Recno == start
                index := SELF:SkipChangedKey(keys, index, move)
            ELSE
                index += move
            ENDIF
        ENDIF
        VAR cursor := Math.Max(index, 0)
        IF !SUPER:GoTo(IIF((edge .AND. index < 0) .OR. cursor >= keys:Count, 0u, keys[cursor]:Recno))
            RETURN FALSE
        ENDIF
        IF SELF:_probingIndex
            SELF:_probeKey := IIF(found, keys[cursor], NULL)
        ELSE
            edits:Tag := tag
            edits:Keys := keys
            edits:Cursor := cursor
            edits:Position := NULL
        ENDIF
        IF index < 0 .OR. (keys:Count == 0 .AND. move != 0)
            SELF:_SetBOF(TRUE)
        ENDIF
        SELF:Found := found
        SELF:_Top := edge .AND. move > 0
        SELF:_Bottom := edge .AND. move < 0
        RETURN TRUE

    PRIVATE METHOD LoadRecordImage(image AS BYTE[]) AS VOID
        Array.Copy(image, SELF:_RecordBuffer, SELF:_RecordLength)
        SELF:_BufferValid := TRUE
        SELF:_isValid := TRUE
        SELF:_Deleted := image[0] == (BYTE)c'*'
        SELF:_NullColumn?:GetValue(SELF:_RecordBuffer)
        RETURN

    // Optimistic buffers compare the original with a fresh CURVAL. Pessimistic
    // buffers pin one stored image on the first read by either function.
    PRIVATE METHOD ValueImage(original AS LOGIC) AS VfpEdit
        VAR edits := SELF:_edits
        IF edits == NULL
            RETURN NULL
        ENDIF
        IF edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row)
            IF edits:Pessimistic .AND. row:Original != NULL
                RETURN SELF:StoredImage(row)
            ENDIF
            RETURN IIF(original .OR. row:Original == NULL, row, NULL)
        ENDIF
        IF !original .AND. !edits:Pessimistic
            RETURN NULL
        ENDIF
        IF edits:Baseline == NULL .OR. edits:Baseline:Identity != (INT)SELF:_RecNo
            edits:Baseline := SELF:CaptureEdit(TRUE)
        ENDIF
        RETURN edits:Baseline

    PRIVATE METHOD StoredImage(row AS VfpEdit) AS VfpEdit
        IF row:Stored == NULL
            VAR edits := SELF:_edits
            TRY
                SELF:_edits := NULL
                row:Stored := SELF:CaptureEdit(TRUE)
            FINALLY
                SELF:_edits := edits
                SELF:LoadRecordImage(row:Image)
            END TRY
        ENDIF
        RETURN row:Stored

    PRIVATE METHOD CaptureEdit(snapshot := FALSE AS LOGIC) AS VfpEdit
        SELF:_BufferValid := FALSE
        SELF:_InvalidateInputBuffer()
        IF !SELF:_readRecord() .OR. SELF:EoF
            RETURN NULL
        ENDIF
        VAR row := VfpEdit{}
        row:Identity := (INT)SELF:_RecNo
        VAR prior := SELF:_edits?:Baseline
        IF !snapshot
            IF prior != NULL .AND. prior:Identity == row:Identity
                row:Stored := prior
            ENDIF
            row:Image := (BYTE[])SELF:_RecordBuffer:Clone()
            row:States := Enumerable.Repeat<BYTE>(1, SELF:FieldCount + 1):ToArray()
        ENDIF
        row:Original := row:Stored?:Original ?? (BYTE[])SELF:_RecordBuffer:Clone()
        IF SELF:_HasMemo
            row:OriginalMemos := Dictionary<INT,OBJECT>{}
            FOR VAR i := 1 TO SELF:FieldCount
                IF SELF:_isMemoField(i)
                    row:OriginalMemos[i] := SELF:GetValue(i)
                ENDIF
            NEXT
            IF !snapshot
                row:Memos := Dictionary<INT,OBJECT>{row:OriginalMemos}
                IF row:Stored != NULL
                    row:OriginalMemos := row:Stored:OriginalMemos
                ENDIF
            ENDIF
        ENDIF
        RETURN row

    PRIVATE _bufferAssignments AS LOGIC

    // REPLACE retains earlier successful clauses when a later assignment fails.
    PUBLIC METHOD ReplaceRow(assignments AS Action) AS LOGIC
        VAR nested := SELF:_bufferAssignments
        TRY
            SELF:_bufferAssignments := TRUE
            assignments()
        FINALLY
            SELF:_bufferAssignments := nested
        END TRY
        RETURN nested .OR. SELF:FinishBufferChange()

    PRIVATE METHOD FinishBufferChange() AS LOGIC
        // A file lock makes changes to existing rows immediate in pessimistic
        // row mode. Provisional appends still wait for movement or TABLEUPDATE.
        RETURN SELF:_edits == NULL .OR. SELF:_edits:Mode != 2 .OR. SELF:_edits:Appended != 0 .OR. ;
            (!SELF:_fLocked .AND. !SELF:HasSiblingLock(0, TRUE)) .OR. SELF:LeaveBufferRow()

    PRIVATE METHOD BufferAssignments(assignments AS Action) AS LOGIC
        SELF:ResolveBufferRelation()
        VAR record := SELF:_RecNo
        SELF:_edits:Rows:TryGetValue(record, OUT VAR prior)
        TRY
            RETURN SELF:ReplaceRow(assignments)
        CATCH ex AS Error WHEN ex:SubCode == 1582u
            THROW
        CATCH
            IF prior == NULL
                IF SELF:_edits:Rows:TryGetValue(record, OUT VAR rejected) .AND. rejected:OwnsLock
                    SELF:ReleaseLocks(record)
                ENDIF
                SELF:_edits:Rows:Remove(record)
            ELSE
                SELF:_edits:Rows[record] := prior
            ENDIF
            SELF:_BufferValid := FALSE
            THROW
        END TRY

    PRIVATE METHOD BufferChange(position AS INT, value AS OBJECT, state := 0 AS INT) AS LOGIC
        SELF:ResolveBufferRelation()
        IF !SELF:_CheckReadOnlyWrite() .OR. !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_validatingRule .OR. SELF:EoF .OR. position < IIF(state == 0, 0, -1) .OR. position > SELF:FieldCount
            RETURN FALSE
        ENDIF
        VAR record := SELF:_RecNo
        VAR exists := SELF:_edits:Rows:TryGetValue(record, OUT VAR previous)
        VAR acquire := (!exists .OR. previous:Original != NULL) .AND. SELF:_edits:Pessimistic .AND. ;
            SELF:Shared .AND. !SELF:_fLocked .AND. !SELF:_Locks:Contains(record) .AND. SELF:SiblingLockOwner(record) == NULL
        IF acquire .AND. !SELF:LockBufferRecord()
            RETURN FALSE
        ENDIF
        LOCAL accepted := FALSE AS LOGIC
        TRY
            IF acquire
                SELF:_edits:Baseline := NULL
            ENDIF
            VAR row := IIF(exists, previous:Copy(), SELF:CaptureEdit())
            IF row == NULL .OR. (state == 0 .AND. !SELF:ChangeImage(row, position, value))
                RETURN FALSE
            ENDIF
            IF !exists .AND. SELF:_edits:Mode >= 4 .AND. SELF:CurrentOrder != NULL
                VAR edits := SELF:_edits
                VAR tag := SELF:CurrentOrder
                IF edits:Tag == tag .AND. edits:Keys != NULL .AND. edits:Cursor >= 0 .AND. ;
                        edits:Cursor < edits:Keys:Count .AND. edits:Keys[edits:Cursor]:Recno == record
                    edits:Position := edits:Keys[edits:Cursor]
                ELSEIF edits:Position == NULL .OR. edits:Tag != tag .OR. edits:Position:Recno != record
                    edits:Position := tag:BufferedPosition(record)
                ENDIF
                edits:Tag := tag
            ENDIF
            IF !exists .AND. SELF:_edits:Mode >= 4
                row:UniqueKeys := SELF:ReadUniqueKeys(NULL)
            ENDIF
            SELF:SaveBuffer(SELF:_RecNo)
            IF position == -1
                FOR VAR i := 0 TO SELF:FieldCount
                    row:States[i] := (BYTE)state
                NEXT
            ELSEIF state > 0
                row:States[position] := (BYTE)state
            ENDIF
            row:OwnsLock := row:OwnsLock .OR. acquire
            accepted := TRUE
            IF row:Validated
                row:ProbeRow := previous
            ENDIF
            row:Validated := FALSE
            SELF:_edits:Rows[record] := row
            SELF:LoadRecordImage(row:Image)
            IF state == 0 .AND. position == 0 .AND. !SELF:_Deleted .AND. SELF:HasValidationRules
                SELF:CheckBufferedFields(row, TRUE)
            ELSEIF state == 0 .AND. position > 0 .AND. !SELF:_Deleted
                VAR column := (DbfColumn)SELF:_GetColumn(position)
                IF !String.IsNullOrEmpty(column:RuleExpression)
                    TRY
                        SELF:CheckRule(column:RuleExpression, column:RuleText, column:ColumnName, 1582u)
                        row:PendingChecks?:Remove(position)
                    CATCH ex AS Exception
                        SELF:RememberBufferError(ex)
                        row:PendingChecks ??= HashSet<INT>{}
                        row:PendingChecks:Add(position)
                        THROW
                    END TRY
                ENDIF
            ENDIF
            RETURN state != 0 .OR. SELF:_bufferAssignments .OR. SELF:FinishBufferChange()
        FINALLY
            IF acquire .AND. !accepted
                SELF:ReleaseLocks(record)
            ENDIF
        END TRY

    PRIVATE METHOD ChangeImage(row AS VfpEdit, position AS INT, value AS OBJECT) AS LOGIC
        IF position == 0
            row:Image[0] := (BYTE)IIF((LOGIC)value, c'*', c' ')
        ELSE
            VAR column := (DbfColumn)SELF:_GetColumn(position)
            IF column IS DbfAutoIncrementColumn
                IF !SELF:AllowGeneratedField(column)
                    RETURN FALSE
                ENDIF
            ELSEIF !SELF:ValidAssignment(column, value)
                RETURN FALSE
            ELSEIF column:IsMemo
                row:Memos[position] := value ?? DBNull.Value
            ELSE
                SELF:_NullColumn?:GetValue(row:Image)
                IF !column:PutValue(value, row:Image)
                    RETURN FALSE
                ENDIF
                SELF:_NullColumn?:PutValue(0, row:Image)
            ENDIF
        ENDIF
        row:States[position] := (BYTE)IIF(row:Original == NULL, 4, 2)
        RETURN TRUE

    PRIVATE _imageMemos AS Dictionary<INT,OBJECT>

    PUBLIC PROPERTY HasValidationRules AS LOGIC GET SELF:HasWriteRules .AND. SELF:_hasWriteRules:Value

    PUBLIC METHOD EvaluateBuffer(expression AS STRING, original AS LOGIC) AS OBJECT
        SELF:ResolveBufferRelation()
        VAR edits := SELF:_edits
        VAR saved := SELF:_ruleBuffer
        VAR memos := SELF:_imageMemos
        VAR validating := SELF:_validatingRule
        TRY
            VAR row := IIF(SELF:EoF, NULL, SELF:ValueImage(original))
            IF SELF:EoF .OR. (row != NULL .AND. row:Original == NULL)
                // VFP still evaluates expressions and reports invalid names without an original record.
                SELF:EvalRuleExpression(expression)
                RETURN DBNull.Value
            ENDIF
            IF row != NULL
                SELF:_ruleBuffer := row:Original
                SELF:_imageMemos := row:OriginalMemos
            ELSE
                SELF:_edits := NULL
                SELF:_ruleBuffer := NULL
                SELF:_imageMemos := NULL
                IF edits != NULL
                    SELF:_BufferValid := FALSE
                    SELF:_InvalidateInputBuffer()
                ENDIF
                IF !SELF:_readRecord()
                    RETURN DBNull.Value
                ENDIF
                SELF:_ruleBuffer := SELF:_RecordBuffer
            ENDIF
            RETURN SELF:EvalRuleExpression(expression)
        FINALLY
            SELF:_edits := edits
            SELF:_ruleBuffer := saved
            SELF:_imageMemos := memos
            SELF:_validatingRule := validating
            SELF:_NullColumn?:GetValue(saved ?? SELF:_RecordBuffer)
            IF edits != NULL
                SELF:_BufferValid := FALSE
            ENDIF
        END TRY

    PUBLIC METHOD BufferValue(position AS INT, original AS LOGIC) AS OBJECT
        SELF:ResolveBufferRelation()
        IF SELF:EoF
            RETURN DBNull.Value
        ENDIF
        VAR row := SELF:ValueImage(original)
        IF row != NULL
            IF row:Original == NULL
                RETURN DBNull.Value
            ENDIF
            IF row:OriginalMemos != NULL .AND. row:OriginalMemos:TryGetValue(position, OUT VAR memo)
                RETURN memo
            ENDIF
            SELF:_NullColumn?:GetValue(row:Original)
            TRY
                RETURN ((DbfColumn)SELF:_GetColumn(position)):GetValue(row:Original)
            FINALLY
                SELF:_NullColumn?:GetValue(SELF:_RecordBuffer)
            END TRY
        ENDIF
        VAR edits := SELF:_edits
        TRY
            SELF:_edits := NULL
            SELF:_BufferValid := FALSE
            SELF:_InvalidateInputBuffer()
            RETURN SELF:GetValue(position)
        FINALLY
            SELF:_edits := edits
            SELF:_BufferValid := FALSE
        END TRY

    PUBLIC METHOD FieldState(position AS INT, state AS INT) AS INT
        SELF:ResolveBufferRelation()
        IF state != 0 .AND. SELF:EoF
            RETURN state
        ENDIF
        IF state == 0
            RETURN IIF(SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row), (INT)row:States[position], 1)
        ENDIF
        RETURN IIF(SELF:BufferChange(position, NULL, state), state, 0)

    PUBLIC METHOD VisitPendingRecords(visit AS Action<DWORD>) AS VOID
        IF SELF:_edits != NULL
            SELF:SyncSharedAppends()
            FOREACH VAR number IN SELF:_edits:Rows:Keys
                visit(number)
            NEXT
        ENDIF

    PUBLIC METHOD NextModified(record AS INT) AS INT
        RETURN SELF:NextModified(record, FALSE)

    PUBLIC METHOD NextModified(record AS INT, noFire AS LOGIC) AS INT
        SELF:ResolveBufferRelation()
        SELF:SyncSharedAppends()
        IF !noFire .AND. !SELF:TryValidatePendingRow()
            THROW RuntimeState.LastRddError
        ENDIF
        // Positive offsets count visible slots. Negative append IDs survive holes left by reverts.
        FOREACH VAR item IN SELF:_edits:Rows
            VAR row := item:Value
            IF row:Listed .AND. IIF(record < 0, row:Identity < record, item:Key > (DWORD)record)
                RETURN row:Identity
            ENDIF
        NEXT
        RETURN 0

    PUBLIC METHOD RevertRows(allRows AS LOGIC) AS INT
        SELF:ResolveBufferRelation()
        IF !allRows .AND. SELF:EoF
            RETURN 0
        ENDIF
        SELF:_edits:Baseline := NULL
        VAR physical := SELF:_calculateRecCount()
        VAR hadAppends := SELF:_edits:Appended != 0
        IF SELF:Shared .AND. hadAppends
            // Rebase before discarding the virtual slot another alias may now occupy.
            SELF:AdjustAppends(physical)
        ENDIF
        VAR count := SELF:_edits:Rows:Count
        FOREACH VAR item IN SELF:_edits:Rows
            IF !allRows .AND. item:Key != SELF:_RecNo
                LOOP
            ENDIF
            SELF:SaveBuffer(item:Key)
            IF item:Value:OwnsLock
                SELF:ReleaseLocks(item:Key)
            ENDIF
        NEXT
        IF allRows
            SELF:_edits:Rows:Clear()
            SELF:_edits:Appended := 0
            SELF:_edits:NextId := 0
        ELSEIF SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row)
            SELF:_edits:Rows:Remove(SELF:_RecNo)
            IF row:Original == NULL
                SELF:_edits:FirstAppend := 0
                SELF:_edits:Appended--
                // Once listed, the ID may be held by a GETNEXTMODIFIED caller.
                IF !row:Listed .AND. row:Identity == SELF:_edits:NextId
                    SELF:_edits:NextId++
                ENDIF
            ENDIF
        ENDIF
        SELF:RefreshBufferCount(physical, hadAppends)
        SELF:_BufferValid := FALSE
        SELF:_InvalidateInputBuffer()
        RETURN count - SELF:_edits:Rows:Count

    PRIVATE METHOD RefreshBufferCount(physical AS DWORD, revertingAppend := FALSE AS LOGIC) AS VOID
        SELF:_edits:Position := NULL
        SELF:_edits:Keys := NULL
        SELF:_RecCount := physical
        VAR visible := SELF:NavigationCount
        IF SELF:_RecNo > visible
            SELF:_RecNo := visible + 1
            SELF:_SetEOF(TRUE)
            SELF:_SetBOF(visible == 0 .AND. !revertingAppend)
        ENDIF
        RETURN

    PRIVATE METHOD FinishBufferUnlock() AS LOGIC
        IF SELF:_pendingUnlock != 0
            IF SELF:_Locks:Contains(SELF:_pendingUnlock)
                DbCommitJournal.Probe("buffer.unlock", SELF:FullPath)
                IF !SELF:ReleaseLocks(SELF:_pendingUnlock)
                    RETURN FALSE
                ENDIF
            ENDIF
            SELF:_pendingUnlock := 0
        ENDIF
        RETURN TRUE

    PRIVATE METHOD FinishBufferCleanup() AS LOGIC
        TRY
            IF SELF:_bufferTransactionCleanup
                DbTransactionManager.RetryCleanup()
                SELF:_bufferTransactionCleanup := FALSE
            ENDIF
            IF !SELF:DrainRetiredMemos()
                RETURN FALSE
            ENDIF
            IF SELF:_bufferHeaderPending
                IF !SELF:Flush()
                    RETURN FALSE
                ENDIF
                SELF:_bufferHeaderPending := FALSE
            ENDIF
            RETURN SELF:FinishBufferUnlock()
        CATCH ex AS Exception
            SELF:_ReportVfpWriteError(ex, "TABLEUPDATE")
            RETURN FALSE
        END TRY

    PUBLIC METHOD SubmitRows(rows AS INT, force AS LOGIC, failures AS List<INT>) AS LOGIC
        SELF:ResolveBufferRelation()
        // A clean row buffer keeps its OLDVAL snapshot until movement or a real submission.
        IF SELF:_edits:Mode >= 4
            SELF:_edits:Baseline := NULL
        ENDIF
        VAR ok := SELF:SubmitBufferRows(rows, force, failures)
        IF ok .AND. SELF:_edits:Rows:Count == 0
            SELF:_edits:NextId := 0
        ENDIF
        RETURN ok

    PRIVATE METHOD SubmitBufferRows(rows AS INT, force AS LOGIC, failures AS List<INT>, superseding := NULL AS DBFVFP) AS LOGIC
        VAR edits := SELF:_edits
        IF SELF:_appendUncertain
            SELF:_dbfError(Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "TABLEUPDATE", "Verify the failed append before reopening the table.", FALSE)
            SELF:RememberBufferError(RuntimeState.LastRddError)
            RETURN FALSE
        ENDIF
        IF !SELF:FinishBufferCleanup()
            SELF:RememberBufferError(RuntimeState.LastRddError)
            RETURN FALSE
        ENDIF
        IF edits:Rows:Count == 0 .OR. (rows == 0 .AND. SELF:EoF)
            RETURN TRUE
        ENDIF
        IF !SELF:TryValidatePendingRow()
            RETURN FALSE
        ENDIF
        LOCAL failure := NULL AS Exception
        VAR found := SELF:_Found
        VAR records := IIF(rows == 0, <DWORD>{SELF:_RecNo}, edits:Rows:Keys:ToArray())
        LOCAL rejected := NULL AS VfpEdit
        LOCAL failed := FALSE AS LOGIC
        FOREACH VAR record IN records
            IF !edits:Rows:TryGetValue(record, OUT VAR row)
                LOOP
            ENDIF
            SELF:SaveBuffer(record)
            LOCAL conflict := FALSE AS LOGIC
            LOCAL accepted := FALSE AS LOGIC
            TRY
                SELF:_edits := NULL
                VAR append := row:Original == NULL
                VAR ok := IIF(append, SELF:SubmitAppend(row), SELF:SubmitEdit(record, row, force, edits:Mode, superseding, OUT conflict, OUT accepted))
                IF ok .OR. IIF(append, SELF:_appendAccepted, accepted)
                    edits:Rows:Remove(record)
                    edits:Baseline := NULL
                    IF append
                        edits:Appended--
                        // Other row buffers keep their pending appends but their
                        // positive RECNO must follow the newly submitted row.
                        VAR pending := SELF:PendingRowAppends()
                        IF pending != NULL
                            FOREACH VAR area IN pending
                                area:RefreshBufferCount(SELF:_RecNo)
                            NEXT
                        ENDIF
                    ENDIF
                    rejected := NULL
                    IF !ok
                        failures?:Clear()
                        failed := TRUE
                        failure := RuntimeState.LastRddError
                        EXIT
                    ENDIF
                    LOOP
                ENDIF
            FINALLY
                SELF:_edits := edits
                SELF:_Found := found
                SELF:_BufferValid := FALSE
            END TRY
            failed := TRUE
            rejected := row
            failure := RuntimeState.LastRddError
            // Only optimistic row conflicts have a retry list. A hard error
            // supersedes any earlier conflicts and leaves later edits pending.
            IF rows != 2 .OR. !conflict
                failures?:Clear()
                EXIT
            ENDIF
            failures?:Add(row:Identity)
        NEXT
        VAR position := SELF:_RecNo
        SELF:RefreshBufferCount(SELF:_calculateRecCount())
        // Mode 1 stops at the first rejection, mode 2 stays on the last attempt.
        // A rejected append may have moved when earlier rows were accepted.
        IF rejected != NULL
            SUPER:GoTo(edits:Rows:First({ item => item:Value == rejected }):Key)
        ELSEIF position != SELF:_RecNo .AND. !SUPER:GoTo(position)
            // Appends can occupy the former virtual slot of an unsubmitted row.
            RETURN FALSE
        ENDIF
        SELF:_Found := found
        IF failed
            SELF:RememberBufferError(failure)
            RuntimeState.LastRddError := failure
            RETURN FALSE
        ENDIF
        RETURN TRUE

    PRIVATE METHOD LockBufferRecord() AS LOGIC
        VAR info := DbLockInfo{}
        info:Method := DbLockInfo.LockMethod.Multiple
        info:RecId := SELF:_RecNo
        IF SELF:AcquireLock(REF info, FALSE)
            RETURN TRUE
        ENDIF
        SELF:_dbfError(109u, Gencode.EG_LOCK_ERROR, "TABLEUPDATE", "Record is in use by another user.", FALSE)
        SELF:RememberBufferError(RuntimeState.LastRddError)
        RETURN FALSE

    PRIVATE METHOD SubmitEdit(record AS DWORD, row AS VfpEdit, force AS LOGIC, mode AS INT, superseding AS DBFVFP, conflict OUT LOGIC, accepted OUT LOGIC) AS LOGIC
        conflict := FALSE
        accepted := FALSE
        IF !SELF:GoTo(record)
            RETURN FALSE
        ENDIF
        IF SELF:EoF .OR. SELF:RecNo != record
            SELF:_dbfError(1585u, Gencode.EG_LOCK_ERROR, "TABLEUPDATE", FALSE)
            RETURN FALSE
        ENDIF
        VAR acquire := SELF:Shared .AND. !SELF:_fLocked .AND. !SELF:_Locks:Contains(record)
        VAR owner := IIF(acquire, SELF:SiblingLockOwner(record), NULL)
        acquire := acquire .AND. owner == NULL
        IF acquire .AND. mode == 4
            SELF:_dbfError(1502u, Gencode.EG_LOCK_ERROR, "TABLEUPDATE", FALSE)
            RETURN FALSE
        ENDIF
        IF acquire .AND. !SELF:LockBufferRecord()
            RETURN FALSE
        ENDIF
        LOCAL ok := FALSE AS LOGIC
        TRY
            SELF:_bufferLockOwner := owner
            SELF:_BufferValid := FALSE
            SELF:_InvalidateInputBuffer()
            IF SELF:EoF .OR. !SELF:_readRecord()
                RETURN FALSE
            ENDIF
            IF !force .AND. (mode == 3 .OR. mode == 5) .AND. SELF:HasConflict(row)
                conflict := TRUE
                SELF:_dbfError(1585u, Gencode.EG_LOCK_ERROR, "TABLEUPDATE", FALSE)
                RETURN FALSE
            ENDIF
            IF superseding != NULL
                // The older writer's whole image wins. Publish it once to keep its
                // original memo pointers and index keys valid until the write succeeds.
                VAR session := RuntimeState.DataSession
                VAR saved := session:CurrentWorkareaNO
                TRY
                    session:CurrentWorkareaNO := superseding:Area
                    ok := superseding:PublishCheckedEdit(OUT accepted)
                FINALLY
                    session:CurrentWorkareaNO := saved
                END TRY
            ELSEIF SELF:_cascadeDelete .AND. row:Image[0] == (BYTE)c'*' .AND. !SELF:_Deleted
                ok := SELF:RunCascade({ => SELF:EditCore({ => SELF:ApplyEdit(row) }) }, OUT accepted)
            ELSE
                ok := SELF:EditRecord({ => SELF:ApplyEdit(row) }, OUT accepted)
            ENDIF
        CATCH ex AS Exception
            SELF:_ReportVfpWriteError(ex, "TABLEUPDATE")
        FINALLY
            SELF:_bufferLockOwner := NULL
            VAR failure := IIF(ok, NULL, RuntimeState.LastRddError)
            TRY
                IF acquire .OR. (accepted .AND. row:OwnsLock)
                    SELF:_pendingUnlock := record
                    // Retain protection until the accepted write's cleanup can finish.
                    IF (!accepted .OR. ok) .AND. !SELF:FinishBufferUnlock()
                        ok := FALSE
                        conflict := FALSE
                    ENDIF
                ENDIF
            CATCH ex AS Exception
                SELF:_ReportVfpWriteError(ex, "TABLEUPDATE")
                ok := FALSE
                conflict := FALSE
            FINALLY
                IF failure != NULL
                    RuntimeState.LastRddError := failure
                ENDIF
            END TRY
        END TRY
        RETURN ok

    PRIVATE METHOD HasConflict(row AS VfpEdit) AS LOGIC
        IF !Enumerable.SequenceEqual<BYTE>(SELF:_RecordBuffer, row:Original)
            RETURN TRUE
        ENDIF
        // An FPT write can replace a block without changing its DBF pointer.
        IF row:OriginalMemos != NULL
            FOREACH VAR memo IN row:OriginalMemos
                IF !System.Collections.StructuralComparisons.StructuralEqualityComparer:Equals(memo:Value, SELF:GetValue(memo:Key))
                    RETURN TRUE
                ENDIF
            NEXT
        ENDIF
        RETURN FALSE

    PRIVATE METHOD ApplyEdit(row AS VfpEdit) AS VOID
        // Preserve the current memo pointers until StageRuleValue replaces them.
        FOR VAR i := 1 TO SELF:FieldCount
            VAR column := (DbfColumn)SELF:_GetColumn(i)
            IF column IS DbfAutoIncrementColumn
                LOOP
            ENDIF
            SELF:_NullColumn?:GetValue(row:Image)
            VAR value := IIF(column:IsMemo, row:Memos[i], column:GetValue(row:Image))
            IF Object.Equals(value, SELF:GetValue(i))
                LOOP
            ENDIF
            SELF:StageRuleValue(column, value)
        NEXT
        SELF:_ruleBuffer[0] := row:Image[0]
        RETURN
END CLASS

END NAMESPACE
