//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.RDD.Enums
USING XSharp.RDD.FlexFile

BEGIN NAMESPACE XSharp.RDD

INTERNAL STRUCTURE FlexMemoRead IMPLEMENTS IDisposable
    PRIVATE _area AS FlexArea

    INTERNAL CONSTRUCTOR(area AS FlexArea)
        SELF:_area := area

    PUBLIC METHOD Dispose() AS VOID
        SELF:_area?:UnLockHeader(TRUE)
        RETURN
END STRUCTURE

PARTIAL CLASS DBF
    PRIVATE _sortRecNo AS DWORD

    // Resolve relations and staged images before taking the memo lock. No
    // navigation, index lookups or DBF locks are allowed inside this scope.
    INTERNAL METHOD OpenMemoRead(area AS FlexArea, position AS INT, block OUT INT) AS FlexMemoRead
        block := SELF:_getMemoBlockNumber(position)
        IF !area:MemoReadLock .OR. !area:Shared .OR. !area:IsFlex .OR. SELF:_Hot .OR. SELF:_NewRecord .OR. ;
                (SELF:_sortRecNo == 0 .AND. (SELF:_EoF .OR. !SELF:_BufferValid .OR. SELF:_RecNo == 0))
            RETURN FlexMemoRead{}
        ENDIF
        VAR row := IIF(SELF:_sortRecNo != 0, SELF:_sortRecNo, SELF:_RecNo)
        IF SELF IS DBFVFP VAR fox .AND. fox:UsesMemoImage(row)
            RETURN FlexMemoRead{}
        ENDIF
        IF !area:LockHeader(FALSE)
            block := 0
            RETURN FlexMemoRead{}
        ENDIF
        TRY
            // A different writer may have moved this field and already reused
            // its old block. Bypass read-ahead until the payload has been copied.
            IF !SELF:_oStream:SafeReadAt(SELF:_getRecordPos(row), SELF:_RecordBuffer, SELF:_RecordLength)
                SELF:_BufferValid := FALSE
                SELF:_dbfError(FException(), Subcodes.ERDD_READ, Gencode.EG_READ, "DBF.OpenMemoRead")
            ENDIF
            SELF:_Deleted := SELF:_RecordBuffer[0] == (BYTE)c'*'
            SELF:NullColumn?:GetValue(SELF:_RecordBuffer)
            VAR value := ((DbfColumn)SELF:_Fields[position - 1]):GetValue(SELF:_RecordBuffer)
            block := IIF(value IS INT VAR current, current, 0)
            RETURN FlexMemoRead{area}
        CATCH
            area:UnLockHeader(TRUE)
            THROW
        END TRY

    PRIVATE METHOD InvalidateLockedRecord() AS VOID
        IF SELF:_pendingMemoChanges == NULL
            SELF:_BufferValid := FALSE
        ENDIF
        IF SELF:_HasMemo .AND. ((SELF:_Memo IS FPTMemo VAR fpt .AND. fpt:_area:IsFlex) .OR. ;
                (SELF:_Memo IS DBVMemo VAR dbv .AND. dbv:_area:IsFlex))
            SELF:_InvalidateInputBuffer()
        ENDIF
        RETURN
END CLASS

PARTIAL CLASS DBFVFP
    INTERNAL METHOD UsesMemoImage(row AS DWORD) AS LOGIC
        IF SELF:_ruleBuffer != NULL .OR. SELF:_imageMemos != NULL .OR. (SELF:_edits != NULL .AND. SELF:ReadBufferRow(OUT NULL))
            RETURN TRUE
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        RETURN txn != NULL .AND. txn:TryGetRecord(row, OUT NULL)
END CLASS

END NAMESPACE
