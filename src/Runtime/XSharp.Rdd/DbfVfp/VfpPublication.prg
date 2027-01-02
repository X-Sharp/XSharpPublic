//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq

BEGIN NAMESPACE XSharp.RDD

// Shared only by aliases of one table in one data session.
INTERNAL SEALED CLASS VfpMemoRetirements
    INTERNAL Owners := HashSet<DBFVFP>{} AS HashSet<DBFVFP>
    INTERNAL Records := Dictionary<INT, DWORD>{} AS Dictionary<INT, DWORD>
    INTERNAL Pending := HashSet<INT>{} AS HashSet<INT>
END CLASS

PARTIAL CLASS DBFVFP
    PRIVATE _memoRetirements AS VfpMemoRetirements
    PRIVATE _retiringMemos AS HashSet<INT>
    PRIVATE _memoPublicationHandled AS LOGIC

    INTERNAL OVERRIDE PROPERTY StageMemoWrites AS LOGIC GET SUPER:StageMemoWrites .OR. SELF:HasMemoKey .OR. ;
        (SELF:SharesLocks .AND. (SELF:_memoRetirements != NULL .OR. SELF:HasOtherOpenAreaForSamePath()))

    PRIVATE METHOD ForgetPublicationArea() AS VOID
        IF !SELF:IsOpen .AND. SELF:_memoRetirements != NULL
            SELF:_memoRetirements:Owners:Remove(SELF)
            SELF:_memoRetirements := NULL
        ENDIF
        RETURN

    PRIVATE METHOD PublicationAreas() AS List<DBFVFP>
        VAR areas := List<DBFVFP>{}
        areas:Add(SELF)
        FOREACH VAR item IN RuntimeState.DataSession:OpenRDDs
            IF item:Value IS DBFVFP VAR other .AND. SELF:IsSibling(other)
                areas:Add(other)
            ENDIF
        NEXT
        IF SELF:_memoRetirements != NULL
            FOREACH VAR other IN SELF:_memoRetirements:Owners
                IF other:IsOpen .AND. !areas:Contains(other)
                    areas:Add(other)
                ENDIF
            NEXT
        ENDIF
        RETURN areas

    PRIVATE METHOD PublishedRecord(record AS DWORD) AS BYTE[]
        IF record > SELF:_calculateRecCount()
            RETURN BYTE[]{SELF:_RecordLength}
        ENDIF
        VAR txn := SELF:GetActiveTxnTable(FALSE)
        IF txn != NULL .AND. txn:TryGetRecord(record, OUT VAR staged)
            RETURN staged
        ENDIF
        VAR image := BYTE[]{SELF:_RecordLength}
        IF !SELF:_oStream:SafeReadAt(SELF:_getRecordPos(record), image, image:Length)
            SELF:_dbfError(Subcodes.ERDD_READ, Gencode.EG_READ, "DBFVFP.PublishedRecord", FALSE)
            RETURN NULL
        ENDIF
        RETURN image

    PRIVATE METHOD MemoBlocks(image AS BYTE[]) AS HashSet<INT>
        VAR blocks := HashSet<INT>{}
        IF image != NULL
            IF SELF:_Hot .AND. SELF:_ruleBuffer == NULL
                SELF:_NullColumn?:PutValue(0, SELF:_RecordBuffer)
            ENDIF
            TRY
                SELF:_NullColumn?:GetValue(image)
                FOR VAR i := 1 TO SELF:FieldCount
                    VAR column := (DbfColumn)SELF:_GetColumn(i)
                    IF column:IsMemo .AND. column:GetValue(image) IS INT VAR block .AND. block > 0
                        blocks:Add(block)
                    ENDIF
                NEXT
            FINALLY
                SELF:_NullColumn?:GetValue(SELF:_ruleBuffer ?? SELF:_RecordBuffer)
            END TRY
        ENDIF
        RETURN blocks

    PRIVATE METHOD GoColdPublication() AS LOGIC
        IF !SELF:_Hot .OR. !SELF:SharesLocks
            RETURN SUPER:GoCold()
        ENDIF
        SELF:_memoPublicationHandled := FALSE
        SELF:_recordWritten := FALSE
        IF SELF:_memoRetirements == NULL .AND. (RuntimeState.DataSession:OpenRDDs:Count == 1 .OR. ;
                (!SELF:_HasMemo .AND. SELF:_indexList:First == NULL))
            RETURN SUPER:GoCold()
        ENDIF
        VAR areas := SELF:PublicationAreas()
        VAR competing := areas:Any({ area => area != SELF .AND. area:_Hot .AND. area:_RecNo == SELF:_RecNo })
        FOREACH VAR area IN areas
            SELF:_memoRetirements ??= area:_memoRetirements
        NEXT
        IF !competing .AND. SELF:_memoRetirements == NULL
            RETURN SUPER:GoCold()
        ENDIF
        VAR number := SELF:_RecNo
        LOCAL before := NULL AS HashSet<INT>
        IF SELF:_HasMemo
            SELF:_memoRetirements ??= VfpMemoRetirements{}
            FOREACH VAR area IN areas
                area:_memoRetirements := SELF:_memoRetirements
                SELF:_memoRetirements:Owners:Add(area)
            NEXT
            VAR image := IIF(SELF:_NewRecord, NULL, SELF:PublishedRecord(number))
            IF image == NULL .AND. !SELF:_NewRecord
                RETURN FALSE
            ENDIF
            before := SELF:MemoBlocks(image)
        ENDIF
        VAR previous := SELF:_retiringMemos
        SELF:_retiringMemos := IIF(before != NULL, HashSet<INT>{}, NULL)
        LOCAL saved := FALSE AS LOGIC
        TRY
            saved := SUPER:GoCold()
        FINALLY
            VAR retiring := SELF:_retiringMemos
            SELF:_retiringMemos := previous
            // GoCold can accept the record before a later cleanup fails.
            IF !SELF:_Hot .OR. (!SELF:IsParticipatingInTransaction .AND. SELF:_recordWritten)
                SELF:PublishSiblingKeys(areas, number)
                IF before != NULL
                    VAR after := SELF:MemoBlocks(SELF:_RecordBuffer)
                    FOREACH VAR block IN before:Concat(after)
                        SELF:_memoRetirements:Records[block] := number
                    NEXT
                    before:ExceptWith(after)
                    retiring:UnionWith(before)
                    VAR txn := SELF:GetActiveTxnTable(FALSE)
                    FOREACH VAR block IN retiring
                        SELF:_memoRetirements:Records[block] := number
                        IF txn != NULL
                            txn:TrackReplacedMemo(block, DbTransactionManager.CurrentLevel)
                        ELSE
                            SELF:_memoRetirements:Pending:Add(block)
                        ENDIF
                    NEXT
                    SELF:_memoPublicationHandled := TRUE
                ENDIF
            ENDIF
        END TRY
        RETURN SELF:DrainRetiredMemos() .AND. saved

    PRIVATE METHOD PublishSiblingKeys(areas AS List<DBFVFP>, number AS DWORD) AS VOID
        FOREACH VAR other IN areas
            IF other == SELF .OR. !other:_Hot .OR. other:_RecNo != number
                LOOP
            ENDIF
            FOREACH VAR bag IN SELF:_indexList:Bags
                FOREACH VAR tag IN bag:Tags
                    IF !tag:Custom .AND. other:_indexList:FindOrderByName(bag:FullPath, tag:OrderName, OUT VAR target) .AND. ;
                            String.Equals(tag:ReplayDefinition, target:ReplayDefinition, StringComparison.Ordinal)
                        target:RestoreReplayKey(tag:SaveReplayKey())
                    ENDIF
                NEXT
            NEXT
        NEXT
        RETURN

    INTERNAL OVERRIDE METHOD RetireMemoBlock(block AS INT) AS LOGIC
        IF !SELF:SharesLocks .OR. SELF:_memoRetirements == NULL
            RETURN SUPER:RetireMemoBlock(block)
        ENDIF
        IF SELF:_retiringMemos != NULL
            SELF:_retiringMemos:Add(block)
            RETURN TRUE
        ENDIF
        VAR state := SELF:_memoRetirements
        IF state:Records:TryGetValue(block, OUT VAR record)
            VAR image := SELF:PublishedRecord(record)
            IF image == NULL
                RETURN FALSE
            ENDIF
            IF SELF:MemoBlocks(image):Contains(block)
                state:Pending:Remove(block)
                RETURN TRUE
            ENDIF
        ENDIF
        FOREACH VAR owner IN state:Owners
            IF owner:IsOpen .AND. owner:_Hot .AND. owner:MemoBlocks(owner:_RecordBuffer):Contains(block)
                state:Pending:Add(block)
                RETURN TRUE
            ENDIF
        NEXT
        // A failed unlock can follow a successful release. Do not retry by address.
        state:Pending:Remove(block)
        state:Records:Remove(block)
        RETURN SUPER:RetireMemoBlock(block)

    PRIVATE METHOD DrainRetiredMemos() AS LOGIC
        IF SELF:_memoRetirements != NULL .AND. !SELF:IsParticipatingInTransaction
            IF !SELF:TryOpenPublicationAccess(OUT VAR operation)
                RETURN FALSE
            ENDIF
            USING VAR lease := operation
            FOREACH VAR block IN SELF:_memoRetirements:Pending:ToArray()
                IF !SELF:RetireMemoBlock(block)
                    RETURN FALSE
                ENDIF
            NEXT
            SELF:ReleaseMemoRetirements()
        ENDIF
        RETURN TRUE

    OVERRIDE METHOD Refresh() AS LOGIC
        RETURN SUPER:Refresh() .AND. SELF:DrainRetiredMemos()

    PRIVATE METHOD ReleaseMemoRetirements() AS VOID
        IF SELF:_memoRetirements != NULL .AND. SELF:_memoRetirements:Pending:Count == 0 .AND. DbTransactionManager.CurrentLevel == 0
            VAR state := SELF:_memoRetirements
            FOREACH VAR owner IN state:Owners
                owner:_memoRetirements := NULL
            NEXT
        ENDIF
        RETURN
END CLASS

END NAMESPACE
