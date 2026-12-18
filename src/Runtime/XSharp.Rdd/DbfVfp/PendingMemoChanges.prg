//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System.Collections.Generic

BEGIN NAMESPACE XSharp.RDD

PARTIAL CLASS DBFVFP
    // Keep old and replacement pointers on the writer. The last reader can
    // close while the writer still has an uncommitted record.
    PRIVATE _pendingMemoChanges AS List<ValueTuple<INT, INT>>

    PRIVATE PROPERTY StageMemoWrites AS LOGIC GET SELF:_storageContext != NULL .OR. SELF:IsParticipatingInTransaction

    PRIVATE METHOD ReleasePendingMemoBlocks(committed AS LOGIC) AS VOID
        VAR changes := SELF:_pendingMemoChanges
        SELF:_pendingMemoChanges := NULL
        SELF:_storageContext:HoldWriter := FALSE
        IF !SELF:HasOtherAreas
            SELF:_storageContext := NULL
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
        IF SELF:_pendingMemoChanges != NULL .AND. !SELF:_Hot
            SELF:ReleasePendingMemoBlocks(FALSE)
        ENDIF
        RETURN refreshed
END CLASS

END NAMESPACE
