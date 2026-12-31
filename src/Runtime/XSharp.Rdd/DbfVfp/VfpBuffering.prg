//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
//
USING System.Collections.Generic
USING System.Linq
USING XSharp.RDD.Enums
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

    INTERNAL METHOD Copy() AS VfpEdit
        VAR copy := (VfpEdit)SELF:MemberwiseClone()
        copy:Image := (BYTE[])SELF:Image:Clone()
        copy:States := (BYTE[])SELF:States:Clone()
        IF SELF:Memos != NULL
            copy:Memos := Dictionary<INT,OBJECT>{SELF:Memos}
        ENDIF
        RETURN copy
END CLASS

INTERNAL SEALED CLASS VfpEdits
    INTERNAL Mode AS INT
    INTERNAL Rows := SortedDictionary<DWORD,VfpEdit>{} AS SortedDictionary<DWORD,VfpEdit>
END CLASS

PARTIAL CLASS DBFVFP IMPLEMENTS IVfpBuffering
    PRIVATE _edits AS VfpEdits

    PUBLIC PROPERTY BufferMode AS INT GET IIF(SELF:_edits == NULL, 1, SELF:_edits:Mode)
    PUBLIC PROPERTY BufferRecord AS INT
        GET
            IF SELF:_edits != NULL .AND. SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row)
                RETURN row:Identity
            ENDIF
            RETURN (INT)SELF:_RecNo
        END GET
    END PROPERTY

    PUBLIC METHOD SetBufferMode(mode AS INT) AS LOGIC
        IF mode == SELF:BufferMode
            RETURN TRUE
        ENDIF
        IF mode < 1 .OR. mode > 5 .OR. SELF:GetType() != TYPEOF(DBFVFP) .OR. SELF:IsAttachedReader
            RETURN FALSE
        ENDIF
        IF SELF:RejectTransactionCommand("CURSORSETPROP")
            RETURN FALSE
        ENDIF
        IF SELF:_edits != NULL .AND. SELF:_edits:Rows:Count != 0
            SELF:_dbfError(1545u, Gencode.EG_UNSUPPORTED, "CURSORSETPROP", FALSE)
            RETURN FALSE
        ENDIF
        IF !SELF:GoCold()
            RETURN FALSE
        ENDIF
        SELF:_edits := IIF(mode == 1, NULL, VfpEdits{}{Mode := mode})
        SELF:_BufferValid := FALSE
        RETURN TRUE

    PRIVATE METHOD LoadRecordImage(image AS BYTE[]) AS VOID
        Array.Copy(image, SELF:_RecordBuffer, SELF:_RecordLength)
        SELF:_BufferValid := TRUE
        SELF:_isValid := TRUE
        SELF:_Deleted := image[0] == (BYTE)c'*'
        SELF:_NullColumn?:GetValue(SELF:_RecordBuffer)
        RETURN

    PRIVATE METHOD CaptureEdit() AS VfpEdit
        SELF:_BufferValid := FALSE
        SELF:_InvalidateInputBuffer()
        IF !SELF:_readRecord() .OR. SELF:EoF
            RETURN NULL
        ENDIF
        VAR row := VfpEdit{}
        row:Identity := (INT)SELF:_RecNo
        row:Original := (BYTE[])SELF:_RecordBuffer:Clone()
        row:Image := (BYTE[])row:Original:Clone()
        row:States := Enumerable.Repeat<BYTE>(1, SELF:FieldCount + 1):ToArray()
        IF SELF:_HasMemo
            row:OriginalMemos := Dictionary<INT,OBJECT>{}
            FOR VAR i := 1 TO SELF:FieldCount
                IF SELF:_isMemoField(i)
                    row:OriginalMemos[i] := SELF:GetValue(i)
                ENDIF
            NEXT
            row:Memos := Dictionary<INT,OBJECT>{row:OriginalMemos}
        ENDIF
        RETURN row

    PRIVATE METHOD BufferAssignments(assignments AS Action) AS LOGIC
        VAR record := SELF:_RecNo
        SELF:_edits:Rows:TryGetValue(record, OUT VAR prior)
        TRY
            assignments()
            RETURN TRUE
        CATCH
            IF prior == NULL
                SELF:_edits:Rows:Remove(record)
            ELSE
                SELF:_edits:Rows[record] := prior
            ENDIF
            SELF:_BufferValid := FALSE
            THROW
        END TRY

    PRIVATE METHOD BufferChange(position AS INT, value AS OBJECT) AS LOGIC
        IF !SELF:_CheckReadOnlyWrite() .OR. !SELF:TryOpenPublicationAccess(OUT VAR operation)
            RETURN FALSE
        ENDIF
        USING VAR lease := operation
        IF SELF:_validatingRule .OR. SELF:EoF .OR. position < 0 .OR. position > SELF:FieldCount
            RETURN FALSE
        ENDIF
        VAR row := IIF(SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR previous), previous:Copy(), SELF:CaptureEdit())
        IF row == NULL
            RETURN FALSE
        ENDIF
        IF position == 0
            row:Image[0] := (BYTE)IIF((LOGIC)value, c'*', c' ')
        ELSE
            VAR column := (DbfColumn)SELF:_GetColumn(position)
            IF column:IsMemo
                row:Memos[position] := value
            ELSE
                SELF:_NullColumn?:GetValue(row:Image)
                IF !column:PutValue(value, row:Image)
                    RETURN FALSE
                ENDIF
                SELF:_NullColumn?:PutValue(0, row:Image)
            ENDIF
        ENDIF
        row:States[position] := (BYTE)IIF(row:Original == NULL, 4, 2)
        SELF:_edits:Rows[SELF:_RecNo] := row
        SELF:LoadRecordImage(row:Image)
        RETURN TRUE

    PUBLIC METHOD BufferValue(position AS INT, original AS LOGIC) AS OBJECT
        IF SELF:EoF
            RETURN DBNull.Value
        ENDIF
        IF original .AND. SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row)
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
        IF !SELF:_edits:Rows:TryGetValue(SELF:_RecNo, OUT VAR row)
            IF state <= 1
                RETURN 1
            ENDIF
            row := SELF:CaptureEdit()
            IF row == NULL
                RETURN 0
            ENDIF
        ENDIF
        IF state > 0
            row := row:Copy()
            row:States[position] := (BYTE)state
            SELF:_edits:Rows[SELF:_RecNo] := row
        ENDIF
        RETURN row:States[position]

    PUBLIC METHOD NextModified(record AS INT) AS INT
        FOREACH VAR row IN SELF:_edits:Rows:Values
            IF record == 0 .OR. (record > 0 .AND. (row:Identity > record .OR. row:Identity < 0)) .OR. ;
                    (record < 0 .AND. row:Identity < record)
                RETURN row:Identity
            ENDIF
        NEXT
        RETURN 0

    PUBLIC METHOD RevertRows(allRows AS LOGIC) AS INT
        VAR count := SELF:_edits:Rows:Count
        IF allRows
            SELF:_edits:Rows:Clear()
        ELSE
            SELF:_edits:Rows:Remove(SELF:_RecNo)
        ENDIF
        SELF:_BufferValid := FALSE
        SELF:_InvalidateInputBuffer()
        RETURN count - SELF:_edits:Rows:Count

    PUBLIC METHOD SubmitRows(rows AS INT, force AS LOGIC, failures AS List<INT>) AS LOGIC
        VAR edits := SELF:_edits
        VAR start := SELF:_RecNo
        VAR records := IIF(rows == 0, <DWORD>{start}, edits:Rows:Keys:ToArray())
        LOCAL ok := TRUE AS LOGIC
        FOREACH VAR record IN records
            IF !edits:Rows:TryGetValue(record, OUT VAR row)
                LOOP
            ENDIF
            TRY
                SELF:_edits := NULL
                IF SELF:GoTo(record) .AND. SELF:SubmitEdit(row, force)
                    edits:Rows:Remove(record)
                    LOOP
                ENDIF
            FINALLY
                SELF:_edits := edits
                SELF:_BufferValid := FALSE
            END TRY
            ok := FALSE
            failures?:Add(row:Identity)
            IF rows != 2
                RETURN FALSE
            ENDIF
        NEXT
        IF ok .AND. SELF:_RecNo != start
            RETURN SELF:GoTo(start)
        ENDIF
        RETURN ok

    PRIVATE METHOD SubmitEdit(row AS VfpEdit, force AS LOGIC) AS LOGIC
        VAR acquire := SELF:Shared .AND. !SELF:_fLocked .AND. !SELF:_Locks:Contains(SELF:_RecNo)
        IF acquire
            VAR info := DbLockInfo{}
            info:Method := DbLockInfo.LockMethod.Multiple
            info:RecId := SELF:_RecNo
            IF !SELF:Lock(REF info)
                SELF:_dbfError(130u, Gencode.EG_LOCK_ERROR, "TABLEUPDATE", FALSE)
                RETURN FALSE
            ENDIF
        ENDIF
        VAR record := SELF:_RecNo
        TRY
            SELF:_BufferValid := FALSE
            SELF:_InvalidateInputBuffer()
            IF SELF:EoF .OR. !SELF:_readRecord()
                RETURN FALSE
            ENDIF
            IF !force .AND. !Enumerable.SequenceEqual<BYTE>(SELF:_RecordBuffer, row:Original)
                SELF:_dbfError(1585u, Gencode.EG_LOCK_ERROR, "TABLEUPDATE", FALSE)
                RETURN FALSE
            ENDIF
            RETURN SELF:EditRecord({ => SELF:ApplyEdit(row) })
        FINALLY
            IF acquire
                SELF:UnLock(record)
            ENDIF
        END TRY

    PRIVATE METHOD ApplyEdit(row AS VfpEdit) AS VOID
        // Preserve the current memo pointers until StageRuleValue replaces them.
        FOR VAR i := 1 TO SELF:FieldCount
            VAR column := (DbfColumn)SELF:_GetColumn(i)
            IF column IS DbfAutoIncrementColumn
                LOOP
            ENDIF
            SELF:_NullColumn?:GetValue(row:Image)
            VAR value := IIF(column:IsMemo, row:Memos[i], column:GetValue(row:Image))
            IF !SELF:PutRuleValue(i, value)
                SELF:_dbfError(Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "TABLEUPDATE")
            ENDIF
        NEXT
        SELF:_ruleBuffer[0] := row:Image[0]
        RETURN
END CLASS

END NAMESPACE
