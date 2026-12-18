//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic

BEGIN NAMESPACE XSharp.RDD

// All areas belong to one data session. Only the original can write.
INTERNAL SEALED CLASS VfpCursorStorage
    INTERNAL Writer AS DBFVFP
    INTERNAL INITONLY Areas := List<DBFVFP>{} AS List<DBFVFP>
END CLASS

PARTIAL CLASS DBFVFP
    PRIVATE _cursorStorage AS VfpCursorStorage
    // Keep old and replacement pointers on the writer. The last reader can
    // close while the writer still has an uncommitted record.
    PRIVATE _cursorMemos AS List<ValueTuple<INT, INT>>

    INTERNAL PROPERTY CursorStorage AS OBJECT GET IIF(SELF:_cursorStorage != NULL, SELF:_cursorStorage, (OBJECT)SELF)
    INTERNAL PROPERTY HasCursorReaders AS LOGIC GET SELF:_cursorStorage != NULL .AND. SELF:_cursorStorage:Areas:Count > 1
    PRIVATE PROPERTY StageMemoWrites AS LOGIC GET SELF:_cursorStorage != NULL .OR. SELF:IsParticipatingInTransaction

    PRIVATE METHOD ReleaseCursorMemos(committed AS LOGIC) AS VOID
        VAR changes := SELF:_cursorMemos
        SELF:_cursorMemos := NULL
        IF !SELF:HasCursorReaders
            SELF:_cursorStorage := NULL
        ENDIF
        VAR memo := (FPTMemo)SELF:_Memo
        FOREACH VAR change IN changes
            // For A -> B -> C, discard A and B on save, or B and C on cancellation.
            VAR block := IIF(committed, change:Item1, change:Item2)
            IF block > 0
                memo:DeleteBlock(block)
            ENDIF
        NEXT
        RETURN

    OVERRIDE METHOD Refresh() AS LOGIC
        VAR refreshed := SUPER:Refresh()
        IF SELF:_cursorMemos != NULL .AND. !SELF:_Hot
            SELF:ReleaseCursorMemos(FALSE)
        ENDIF
        RETURN refreshed

    INTERNAL METHOD AttachCursorStorage(source AS DBFVFP) AS VOID
        IF source:_cursorStorage == NULL
            source:_cursorStorage := VfpCursorStorage{}{Writer := source}
            source:_cursorStorage:Areas:Add(source)
        ENDIF
        SELF:_cursorStorage := source:_cursorStorage
        SELF:_cursorStorage:Areas:Add(SELF)
        SELF:_oStream := source:_oStream
        SELF:_hFile := source:_hFile
        RETURN

    INTERNAL METHOD ReleaseCursorStorage() AS LOGIC
        VAR storage := SELF:_cursorStorage
        SELF:_cursorStorage := NULL
        SELF:_cursorMemos := NULL
        IF storage == NULL .OR. storage:Areas:Count == 1
            RETURN TRUE
        ENDIF
        // DBF closes its memo even on a failed open. Detach this context first.
        IF SELF:_Memo IS FPTMemo VAR memo .AND. memo:IsOpen
            memo:DetachCursor()
        ENDIF
        IF storage:Writer == SELF
            storage:Writer := NULL
        ENDIF
        storage:Areas:Remove(SELF)
        // A pending writer cannot switch to transactional writes. A surviving
        // memo reader must keep its borrowed FPT until the area itself closes.
        IF storage:Areas:Count == 1 .AND. storage:Areas[0]:_cursorMemos == NULL .AND. ;
            (storage:Writer != NULL .OR. !SELF:HasMemo)
            storage:Areas[0]:_cursorStorage := NULL
        ENDIF
        RETURN FALSE

    PRIVATE METHOD PublishCursorChange() AS VOID
        FOREACH VAR reader IN SELF:_cursorStorage:Areas
            IF reader == SELF
                LOOP
            ENDIF
            reader:_BufferValid := FALSE
            reader:_InvalidateInputBuffer()
            reader:ClearRecordList()
            reader:_RecCount := SELF:_RecCount
            // Keep EOF relative to the new count without forcing relations.
            IF reader:_EoF .OR. reader:_RecNo > reader:_RecCount
                IF !reader:_EoF
                    Array.Copy(reader:_BlankBuffer, reader:_RecordBuffer, reader:_RecordLength)
                ENDIF
                reader:_RecNo := reader:_RecCount + 1
                reader:_EoF := TRUE
                reader:_BoF := reader:_RecCount == 0
                reader:_isValid := FALSE
            ENDIF
        NEXT
        RETURN

    PRIVATE METHOD HasPendingCursorRow() AS LOGIC
        VAR writer := SELF:_cursorStorage:Writer
        RETURN writer != NULL .AND. writer != SELF .AND. writer:_Hot .AND. ;
            !SELF:_EoF .AND. writer:_RecNo == SELF:_RecNo

    // A read must not flush the writer or expose a candidate under validation.
    // Null and variable-length bits are separate until the record goes cold.
    PRIVATE METHOD ReadPendingCursorRow() AS VOID
        VAR writer := SELF:_cursorStorage:Writer
        Array.Copy(writer:_RecordBuffer, SELF:_RecordBuffer, SELF:_RecordLength)
        IF SELF:_NullColumn != NULL
            writer:_NullColumn:PutValue(0, SELF:_RecordBuffer)
            SELF:_NullColumn:GetValue(SELF:_RecordBuffer)
        ENDIF
        SELF:_Deleted := SELF:_RecordBuffer[0] == (BYTE)c'*'
        SELF:_isValid := TRUE
        // A second field edit or rollback can happen without a storage write.
        SELF:_BufferValid := FALSE
        RETURN

    OVERRIDE METHOD EvalFilter(oBlock AS ICodeblock) AS LOGIC
        IF SELF:_cursorStorage != NULL .AND. SELF:HasPendingCursorRow()
            RETURN (LOGIC)SELF:EvalBlock(oBlock)
        ENDIF
        RETURN SUPER:EvalFilter(oBlock)
END CLASS

END NAMESPACE
