//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic

BEGIN NAMESPACE XSharp.RDD

PARTIAL CLASS DBFCDX
    INTERNAL VIRTUAL METHOD RetireMemoBlock(block AS INT) AS LOGIC
        RETURN ((FPTMemo)SELF:_Memo):_area:DeleteBlock(block)

    // Keep old and replacement pointers on the writer. The last reader can
    // close while the writer still has an uncommitted record.
    PRIVATE _pendingMemoChanges AS List<ValueTuple<INT, INT>>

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
        VAR txn := SELF:GetActiveTxnTable(TRUE)
        VAR oldValue := column:GetValue(SELF:_RecordBuffer)
        LOCAL newBlock := 0 AS INT
        LOCAL replacement := NULL AS OBJECT
        IF fromFile .OR. (value != NULL .AND. value != DBNull.Value)
            IF fromFile .OR. !(value IS STRING VAR text .AND. text:Length == 0)
                newBlock := SELF:WriteMemoBlock(column, value, fromFile)
                IF newBlock <= 0
                    RETURN FALSE
                ENDIF
            ENDIF
            replacement := newBlock
        ELSEIF !column:IsNullable .AND. SELF:_storageContext != NULL
            // A ten-byte pointer must be cleared explicitly on a non-nullable memo.
            replacement := 0
        ENDIF
        IF !column:PutValue(replacement, SELF:_RecordBuffer)
            IF newBlock > 0 .AND. SELF:_Memo IS FPTMemo VAR memo
                memo:DeleteBlock(newBlock)
            ENDIF
            RETURN FALSE
        ENDIF
        VAR prior := IIF(oldValue IS INT VAR previous, previous, 0)
        IF SELF:_storageContext != NULL .OR. txn == NULL
            // A cancelled or rejected edit must never retire the previous memo at commit.
            IF SELF:_storageContext != NULL
                SELF:_storageContext:HoldWriter := TRUE
            ENDIF
            SELF:_pendingMemoChanges ??= List<ValueTuple<INT, INT>>{}
            SELF:_pendingMemoChanges:Add(ValueTuple.Create(prior, newBlock))
        ELSEIF txn != NULL
            VAR level := DbTransactionManager.CurrentLevel
            txn:TrackAllocatedMemo(newBlock, level)
            txn:TrackReplacedMemo(prior, level)
        ENDIF
        RETURN TRUE

    PRIVATE PROTECTED METHOD ReleasePendingMemoBlocks(committed AS LOGIC) AS VOID
        VAR changes := SELF:_pendingMemoChanges
        SELF:_pendingMemoChanges := NULL
        IF SELF:_storageContext != NULL
            SELF:_storageContext:HoldWriter := FALSE
            IF !SELF:HasOtherAreas
                SELF:_storageContext := NULL
            ENDIF
        ENDIF
        VAR txn := IIF(committed, SELF:GetActiveTxnTable(FALSE), NULL)
        FOREACH VAR change IN changes
            IF txn != NULL
                VAR level := DbTransactionManager.CurrentLevel
                txn:TrackAllocatedMemo(change:Item2, level)
                txn:TrackReplacedMemo(change:Item1, level)
                LOOP
            ENDIF
            // For A -> B -> C, discard A and B on save, or B and C on cancellation.
            VAR block := IIF(committed, change:Item1, change:Item2)
            IF block > 0
                IF !SELF:RetireMemoBlock(block)
                    SELF:_dbfError(Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "DBFCDX.ReleasePendingMemoBlocks", FALSE)
                ENDIF
            ENDIF
        NEXT
        RETURN

    OVERRIDE METHOD Refresh() AS LOGIC
        VAR refreshed := SUPER:Refresh()
        IF SELF:_pendingMemoChanges != NULL .AND. !SELF:_Hot
            SELF:ReleasePendingMemoBlocks(FALSE)
        ENDIF
        RETURN refreshed
END CLASS

END NAMESPACE
