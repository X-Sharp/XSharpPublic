//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic

BEGIN NAMESPACE XSharp.RDD

PARTIAL CLASS DBFCDX
    INTERNAL VIRTUAL PROPERTY StageMemoWrites AS LOGIC GET SELF:_storageContext != NULL .OR. SELF:IsParticipatingInTransaction

    OVERRIDE METHOD PutValue(nFldPos AS LONG, value AS OBJECT) AS LOGIC
        IF !SELF:EoF .AND. SELF:HasMemo .AND. SELF:StageMemoWrites
            VAR memoColumn := SELF:_GetColumn(nFldPos) ASTYPE DbfColumn
            IF memoColumn != NULL .AND. memoColumn:IsMemo
                RETURN SELF:PutStagedMemo(memoColumn, value)
            ENDIF
        ENDIF
        RETURN SUPER:PutValue(nFldPos, value)

    OVERRIDE METHOD PutValueFile(nFldPos AS LONG, fileName AS STRING) AS LOGIC
        IF SELF:StageMemoWrites .AND. !SELF:EoF .AND. SELF:_Memo IS FPTMemo VAR memo .AND. memo:IsOpen
            VAR column := SELF:_GetColumn(nFldPos) ASTYPE DbfColumn
            IF column != NULL .AND. column:IsMemo
                RETURN SELF:PutStagedMemo(column, fileName, TRUE)
            ENDIF
        ENDIF
        RETURN SUPER:PutValueFile(nFldPos, fileName)

    PRIVATE PROTECTED METHOD WriteMemoBlock(column AS DbfColumn, value AS OBJECT, fromFile AS LOGIC) AS INT
        IF !(SELF:_Memo IS FPTMemo VAR memo) .OR. !memo:IsOpen
            THROW Error{"Could not write memo " + column:Name}
        ENDIF
        IF fromFile
            RETURN memo:_area:ReadBlockFromFile(0, (STRING)value)
        ENDIF
        VAR bytes := memo:EncodeField(column, value, SELF:ReturnRawData)
        // Preserve the published row's memo until this write passes validation.
        VAR block := memo:_area:PutBlock(0, bytes)
        TRY
            DbCommitJournal.Probe("stage.memo", SELF:FullPath)
        CATCH
            memo:DeleteBlock(block)
            THROW
        END TRY
        RETURN block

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
        SELF:GetActiveTxnTable(TRUE)
        VAR isNull := value == NULL .OR. value == DBNull.Value
        LOCAL newBlock := 0 AS INT
        IF fromFile .OR. (!isNull .AND. !(value IS STRING VAR text .AND. text:Length == 0))
            newBlock := SELF:WriteMemoBlock(column, value, fromFile)
            IF newBlock <= 0
                RETURN FALSE
            ENDIF
        ENDIF
        RETURN SELF:StoreMemoPointer(column, newBlock, isNull)
END CLASS

PARTIAL CLASS DBF
    // A replacement may be visible in the hot record before its pointer is saved.
    PRIVATE PROTECTED _pendingMemoChanges AS List<ValueTuple<INT, INT>>

    INTERNAL VIRTUAL METHOD RetireMemoBlock(block AS INT) AS LOGIC
        IF SELF:_Memo IS FPTMemo VAR memo
            RETURN memo:_area:DeleteBlock(block)
        ENDIF
        RETURN ((DBVMemo)SELF:_Memo):_area:DeleteBlock(block)

    INTERNAL METHOD StoreMemoPointer(column AS DbfColumn, replacement AS INT, isNull := FALSE AS LOGIC) AS LOGIC
        VAR prior := column:GetValue(SELF:_RecordBuffer)
        VAR previous := IIF(prior IS INT VAR block, block, 0)
        IF !column:PutValue(IIF(isNull .AND. column:IsNullable, NULL, (OBJECT)replacement), SELF:_RecordBuffer)
            IF replacement > 0 .AND. replacement != previous
                SELF:RetireMemoBlock(replacement)
            ENDIF
            RETURN FALSE
        ENDIF
        IF SELF:_storageContext != NULL
            // The final reader can close before the writer saves or cancels.
            SELF:_storageContext:HoldWriter := TRUE
        ELSEIF previous == replacement
            RETURN TRUE
        ENDIF
        SELF:_pendingMemoChanges ??= List<ValueTuple<INT, INT>>{}
        SELF:_pendingMemoChanges:Add(ValueTuple.Create(previous, replacement))
        RETURN TRUE

    // PutRec can restore an earlier pointer or copy it to a second field.
    PRIVATE METHOD ReferencesMemo(block AS INT) AS LOGIC
        FOR VAR i := 0 TO SELF:FieldCount - 1
            VAR column := (DbfColumn)SELF:_Fields[i]
            IF column:IsMemo .AND. column:GetValue(SELF:_RecordBuffer) IS INT VAR current .AND. current == block
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE METHOD WriteMemoRecord() AS LOGIC
        SELF:_recordWritten := FALSE
        LOCAL saved := FALSE AS LOGIC
        TRY
            saved := SELF:_writeRecord()
            RETURN saved
        FINALLY
            // CDX drains after publishing its index generation. A shared
            // header failure can follow an already accepted record.
            IF SELF:_recordWritten .AND. (!saved .OR. !(SELF IS DBFCDX))
                SELF:ReleasePendingMemoBlocks(TRUE)
            ENDIF
        END TRY

    PRIVATE PROTECTED METHOD ReleasePendingMemoBlocks(committed AS LOGIC) AS VOID
        VAR changes := SELF:_pendingMemoChanges
        SELF:_pendingMemoChanges := NULL
        IF SELF:_storageContext != NULL
            SELF:_storageContext:HoldWriter := FALSE
            IF !SELF:HasOtherAreas
                SELF:_storageContext := NULL
            ENDIF
        ENDIF
        VAR txn := IIF(committed .AND. SELF IS DBFCDX VAR cdx, cdx:GetActiveTxnTable(FALSE), NULL)
        VAR retired := IIF(changes:Count > 1, HashSet<INT>{}, NULL)
        FOREACH VAR change IN changes
            // A -> B -> C retires A and B on save, or B and C on cancellation.
            VAR block := IIF(committed, change:Item1, change:Item2)
            IF block > 0 .AND. ((retired != NULL .AND. !retired:Add(block)) .OR. (committed .AND. SELF:ReferencesMemo(block)))
                block := 0
            ENDIF
            IF txn != NULL
                VAR level := DbTransactionManager.CurrentLevel
                txn:TrackAllocatedMemo(change:Item2, level)
                txn:TrackReplacedMemo(block, level)
                LOOP
            ENDIF
            IF block > 0
                IF !SELF:RetireMemoBlock(block)
                    SELF:_dbfError(Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBF.ReleasePendingMemoBlocks", FALSE)
                ENDIF
            ENDIF
        NEXT
        RETURN

END CLASS

END NAMESPACE
