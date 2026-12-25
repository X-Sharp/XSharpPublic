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

BEGIN NAMESPACE XSharp.RDD.NTX

    INTERNAL PARTIAL SEALED CLASS NtxOrder IMPLEMENTS IRecordKeyChange
        PRIVATE _originalKey AS RddKeyData
        PRIVATE _removedKey AS LOGIC
        PRIVATE _insertedKey AS LOGIC

        PRIVATE METHOD InsertRecordKey(keyBytes AS BYTE[], recordNo AS DWORD) AS LOGIC
            SELF:_midItem:KeyBytes := keyBytes
            SELF:_midItem:PageNo := 0
            SELF:_midItem:Recno := recordNo
            SELF:_TopStack := 0
            VAR found := SELF:_locate(keyBytes, SELF:_keySize, IIF(SELF:_Unique, SearchMode.Left, SearchMode.Right), SELF:_firstPageOffset)
            VAR insert := !SELF:_Unique .OR. found == 0
            IF insert
                SELF:_addKey()
            ENDIF
            SELF:_TopStack := 0
            RETURN insert

        PUBLIC METHOD CompleteKeyChange(saved AS LOGIC) AS VOID
            IF saved
                SELF:_newvalue:CopyTo(SELF:_currentvalue)
            ELSE
                IF SELF:_insertedKey .OR. SELF:_removedKey
                    SELF:_keyUpdate(SELF:_newvalue:Recno, FALSE, TRUE)
                ENDIF
                SELF:_originalKey:CopyTo(SELF:_currentvalue)
            ENDIF
            RETURN

        PRIVATE METHOD _keyUpdate(recordNo AS DWORD, lNewRecord AS LOGIC, undo := FALSE AS LOGIC) AS LOGIC
            LOCAL lockCount := 0 AS LONG
            IF SELF:Shared
                IF SELF:_HPLocking
                    lockCount := SELF:_readLocks
                    DO WHILE SELF:_readLocks != 0
                        IF !SELF:_ReadUnLock()
                            RETURN FALSE
                        ENDIF
                    ENDDO
                ENDIF
                IF !SELF:_WriteLock()
                    SELF:_oRdd:_dbfError(Subcodes.ERDD_WRITE_LOCK, Gencode.EG_LOCK_ERROR, SELF:FileName)
                    RETURN FALSE
                ENDIF
            ENDIF
            TRY
                IF undo
                    SELF:_TopStack := 0
                    IF SELF:_insertedKey .AND. SELF:_goRecord(SELF:_newvalue:Key, SELF:_keySize, recordNo) == recordNo
                        SELF:_deleteKey()
                    ENDIF
                    IF SELF:_removedKey
                        SELF:InsertRecordKey(SELF:_originalKey:Key, recordNo)
                    ENDIF
                    SELF:_TopStack := 0
                ELSE
                    VAR condFor := !SELF:_Conditional .OR. SELF:_EvalBlock(SELF:_ForCodeBlock, TRUE)
                    IF lNewRecord .AND. !condFor
                        RETURN TRUE
                    ENDIF
                    SELF:_newvalue:Recno := recordNo
                    SELF:_newvalue:ForCond := condFor
                    IF !SELF:getKeyValue(SELF:_SourceIndex, SELF:_newvalue:Key)
                        SELF:_oRdd:_dbfError(Subcodes.ERDD_KEY_EVAL, Gencode.EG_DATATYPE, SELF:FileName)
                        RETURN FALSE
                    ENDIF
                    VAR changed := lNewRecord .OR. condFor != SELF:_currentvalue:ForCond .OR. ;
                        SELF:__Compare(SELF:_newvalue:Key, SELF:_currentvalue:Key, SELF:_keySize) != 0
                    IF changed
                        SELF:_removedKey := FALSE
                        SELF:_insertedKey := FALSE
                        // Locating a duplicate or the end of the tree can replace the current key.
                        SELF:_originalKey ??= RddKeyData{SELF:_keySize}
                        SELF:_currentvalue:CopyTo(SELF:_originalKey)
                        SELF:_oRdd:TrackKeyChange(SELF)
                        SELF:_TopStack := 0
                        IF !lNewRecord .AND. SELF:_currentvalue:ForCond
                            IF SELF:_goRecord(SELF:_currentvalue:Key, SELF:_keySize, recordNo) == recordNo
                                SELF:_deleteKey()
                                SELF:_removedKey := TRUE
                            ELSEIF !SELF:_Unique .AND. !SELF:_Conditional .AND. !SELF:_Partial
                                SELF:_oRdd:_dbfError(Subcodes.ERDD_KEY_NOT_FOUND, Gencode.EG_DATATYPE, SELF:FileName)
                                RETURN FALSE
                            ENDIF
                        ENDIF
                        IF condFor
                            SELF:_insertedKey := SELF:InsertRecordKey(SELF:_newvalue:Key, recordNo)
                        ENDIF
                    ENDIF
                ENDIF
                IF SELF:Shared
                    IF !SELF:_PageList:Flush(FALSE)
                        RETURN FALSE
                    ENDIF
                    SELF:_indexVersion++
                    IF !SELF:_PutHeader()
                        RETURN FALSE
                    ENDIF
                    SELF:_Hot := FALSE
                ENDIF
                RETURN TRUE
            FINALLY
                IF SELF:Shared
                    SELF:_WriteUnLock()
                    IF SELF:_HPLocking
                        DO WHILE lockCount > 0 .AND. SELF:_ReadLock()
                            lockCount--
                        ENDDO
                    ENDIF
                ENDIF
            END TRY

        PRIVATE METHOD _addKey() AS LOGIC
            LOCAL uiHalfPage    AS WORD
            LOCAL page          AS NtxPage
            LOCAL pageNo        AS DWORD
            LOCAL offset        AS WORD
            LOCAL node          AS NtxNode

            SELF:_Hot := TRUE
            uiHalfPage := SELF:_halfPage
            IF SELF:_TopStack == 0
                // new root
                page := SELF:AllocPage()
                pageNo := page:PageOffset
                page:InitRefs(_MaxEntry, _entrySize)
                node            := page[0]
                node:PageNo     := SELF:_firstPageOffset
                node:Recno      := SELF:_midItem:Recno
                node:KeyBytes   := SELF:_midItem:KeyBytes
                page[1]:PageNo  := SELF:_midItem:PageNo
                page:NodeCount  := 1
                SELF:_firstPageOffset := pageNo
                RETURN FALSE
            ENDIF
            VAR page2 := SELF:_PageList:Update(SELF:CurrentStack:Page)
            IF SELF:_insertKey(page2)
                // Split pages
                // Write Left page
                page2:NodeCount := uiHalfPage
                // New right page
                page := SELF:AllocPage()
                // Copy references from left page
                // and shift Left
                Array.Copy(page2:Bytes, page:Bytes, BUFF_SIZE)
                FOR VAR i := 0 TO uiHalfPage
                    offset := page:GetRef(i)
                    page:SetRef(i, page:GetRef(i + uiHalfPage))
                    page:SetRef(i + uiHalfPage, offset)
                NEXT
                page[0]:PageNo := SELF:_midItem:PageNo
                SELF:_midItem:PageNo := page:PageOffset
                SELF:_TopStack--
                SELF:_addKey()
                RETURN FALSE
            ENDIF
            RETURN TRUE


        PRIVATE METHOD _deleteKey() AS VOID
            LOCAL lPage AS DWORD
            LOCAL uiPos AS LONG
            LOCAL page AS NtxPage
            LOCAL node AS NtxNode
            LOCAL nodeCount AS LONG
            LOCAL offset AS WORD
            LOCAL i AS LONG

            SELF:_Hot := TRUE
            lPage := SELF:CurrentStack:Page
            uiPos := SELF:CurrentStack:Pos
            page := SELF:_PageList:Read(lPage)
            node := page[uiPos]
            IF node:PageNo != 0
                // move key to leaf (copy leaf entry to current)
                SELF:_locate(NULL, 0, SearchMode.Bottom, node:PageNo)

                page := SELF:_PageList:Read(SELF:CurrentStack:Page)
                // get leaf
                node    := page[SELF:CurrentStack:Pos]
                SELF:_midItem:Recno := node:Recno
                SELF:_midItem:KeyBytes := node:KeyBytes
                // update parent
                page        := SELF:_PageList:Update(lPage)
                node        := page[uiPos]
                node:Recno  := SELF:_midItem:Recno
                node:KeyBytes := SELF:_midItem:KeyBytes
                // get back leaf
                lPage := SELF:CurrentStack:Page
                uiPos := SELF:CurrentStack:Pos
                page  := SELF:_PageList:Read(lPage)
                node  := page[uiPos]
            ENDIF
            // delete leaf entry
            nodeCount := page:NodeCount
            offset := page:GetRef(uiPos)

            FOR i := uiPos TO nodeCount -1
                // Copy the next Item offset at the current place
                page:SetRef(i, page:GetRef(i + 1))
            NEXT
            page:SetRef(nodeCount, offset)
            IF nodeCount > 0
                page:NodeCount--
            ENDIF
            SELF:CurrentStack:Count := page:NodeCount
            SELF:CurrentStack:Pos := page:NodeCount
            SELF:_PageList:Write(lPage)
            IF page:NodeCount < SELF:_halfPage .AND. SELF:_TopStack > 1
                SELF:_balance()
            ENDIF


        PRIVATE METHOD _balance() AS VOID
            LOCAL leftPageNo AS DWORD
            LOCAL uiCount AS LONG
            LOCAL pageLeft AS NtxPage
            LOCAL pageRight AS NtxPage
            LOCAL nodeLeft AS NtxNode
            LOCAL nodeRight AS NtxNode
            LOCAL iPos AS LONG
            LOCAL rightPageNo AS DWORD
            LOCAL num2 AS DWORD
            LOCAL offset AS WORD
            LOCAL num4 AS LONG
            leftPageNo  := SELF:CurrentStack:Page
            uiCount     := SELF:CurrentStack:Count
            IF uiCount >= SELF:_halfPage
                // nothing to do
                RETURN
            ENDIF
            IF SELF:_TopStack == 1
                IF uiCount == 0
                    // delete root
                    pageLeft := SELF:_PageList:Update(leftPageNo)

                    nodeLeft := pageLeft[0]
                    SELF:_firstPageOffset := nodeLeft:PageNo
                    // add to list of deleted pages
                    nodeLeft:PageNo := SELF:_nextUnusedPageOffset
                    SELF:_nextUnusedPageOffset := leftPageNo
                ENDIF
            ELSE
                // get parent page
                --SELF:_TopStack
                iPos     := SELF:CurrentStack:Pos

                pageLeft := SELF:_PageList:Read(SELF:CurrentStack:Page)
                // setup left and right siblings
                IF iPos == SELF:CurrentStack:Count .AND. SELF:CurrentStack:Pos != 0
                    // underflow page was a right pointer from parent
                    rightPageNo := pageLeft[iPos]:PageNo
                    num2 := rightPageNo
                    iPos := --SELF:CurrentStack:Pos
                    leftPageNo := pageLeft[iPos]:PageNo
                ELSE
                    // underflow page was a left pointer from parent
                    leftPageNo := pageLeft[iPos]:PageNo
                    num2 := leftPageNo
                    rightPageNo := pageLeft[iPos + 1]:PageNo
                ENDIF
                // delete parent entry into nodeMid
                SELF:_delToMid(pageLeft, iPos)
                SELF:CurrentStack:Count--
                SELF:_PageList:Write(SELF:CurrentStack:Page)
                // read sibling pages
                pageLeft := SELF:_PageList:Read(leftPageNo)
                pageRight := SELF:_PageList:Read(rightPageNo)
                // insert parent information into underflow page
                IF num2 == leftPageNo
                    // save at the end
                    iPos := pageLeft:NodeCount
                    nodeLeft := pageLeft[iPos]
                    nodeLeft:Recno := SELF:_midItem:Recno
                    nodeLeft:KeyBytes := SELF:_midItem:KeyBytes
                    nodeLeft := pageLeft[iPos + 1]
                    nodeRight := pageRight[0]
                    nodeLeft:PageNo := nodeRight:PageNo
                    nodeRight:PageNo := MISSING_PAGE
                    pageLeft:NodeCount++
                ELSE
                    // save at the front
                    uiCount := pageRight:NodeCount
                    offset := pageRight:GetRef(uiCount + 1)
                    //Init
                    VAR num3 := uiCount + 1
                    DO WHILE num3 > 0
                        pageRight:SetRef(num3, pageRight:GetRef(num3 - 1))
                        //Iterators
                        num3--
                    ENDDO
                    pageRight:SetRef(0, offset)
                    nodeRight := pageRight[0]
                    // copoy data from Mid
                    nodeRight:Recno := SELF:_midItem:Recno
                    nodeRight:KeyBytes := SELF:_midItem:KeyBytes
                    nodeRight:PageNo := MISSING_PAGE
                    pageRight:NodeCount++
                ENDIF
                iPos := pageLeft:NodeCount
                uiCount := iPos + pageRight:NodeCount
                IF uiCount == SELF:_MaxEntry
                    // the pages can be combined
                    uiCount := 0
                    nodeLeft := pageLeft[iPos]
                    nodeRight := pageRight[uiCount]
                    DO WHILE iPos < SELF:_MaxEntry
                        nodeLeft:Recno := nodeRight:Recno
                        nodeLeft:KeyBytes := nodeRight:KeyBytes
                        uiCount++
                        iPos++
                        nodeLeft := pageLeft[iPos]
                        nodeRight := pageRight[uiCount]
                        nodeLeft:PageNo := nodeRight:PageNo
                    ENDDO
                    // left page contains all entries
                    pageLeft:NodeCount := SELF:_MaxEntry
                    // right page is deleted
                    pageRight[0]:PageNo := SELF:_nextUnusedPageOffset
                    SELF:_nextUnusedPageOffset := rightPageNo
                    SELF:_PageList:Write(leftPageNo)
                    SELF:_PageList:Write(rightPageNo)
                    // the stack points to the parent, which may need balancing
                    SELF:_balance()
                ELSE
                    num4 := (uiCount - 1) / 2
                    IF iPos <= num4
                        uiCount := 0
                        nodeLeft := pageLeft[iPos]
                        nodeRight := pageRight[uiCount]
                        DO WHILE iPos < num4
                            nodeLeft:Recno := nodeRight:Recno
                            nodeLeft:KeyBytes := nodeRight:KeyBytes
                            uiCount++
                            iPos++
                            nodeLeft := pageLeft[iPos]
                            nodeRight := pageRight[uiCount]
                            nodeLeft:PageNo := nodeRight:PageNo
                        END DO
                        pageLeft:NodeCount := (WORD)iPos
                        nodeRight := pageRight[uiCount]
                        SELF:_midItem:Recno := nodeRight:Recno
                        SELF:_midItem:KeyBytes := nodeRight:KeyBytes
                        uiCount++
                        num4 := pageRight:NodeCount
                        iPos := 0
                        //Init
                        DO WHILE uiCount <= num4
                            offset := pageRight:GetRef(iPos)
                            pageRight:SetRef(iPos, pageRight:GetRef(uiCount))
                            pageRight:SetRef(uiCount, offset)
                            iPos++
                            //Iterators
                            uiCount++
                        ENDDO
                        pageRight:NodeCount := (WORD)(iPos - 1)
                    ELSE
                        uiCount := pageRight:NodeCount
                        num4++
                        DO WHILE iPos > num4
                            offset := pageRight:GetRef(uiCount + 1)
                            //Init
                            VAR num3 := uiCount + 1
                            DO WHILE num3 > 0
                                pageRight:SetRef(num3, pageRight:GetRef(num3 - 1))
                                //Iterators
                                num3--
                            ENDDO
                            pageRight:SetRef(0, offset)
                            pageRight[1]:PageNo := pageLeft[iPos]:PageNo
                            iPos--
                            nodeRight := pageRight[0]
                            nodeLeft := pageLeft[iPos]
                            nodeRight:Recno := nodeLeft:Recno
                            nodeRight:KeyBytes := nodeLeft:KeyBytes
                            uiCount++
                        ENDDO
                        pageRight[0]:PageNo := pageLeft[iPos]:PageNo
                        pageRight:NodeCount := (WORD)uiCount
                        iPos--
                        nodeLeft := pageLeft[iPos]
                        SELF:_midItem:Recno := nodeLeft:Recno
                        SELF:_midItem:KeyBytes := nodeLeft:KeyBytes
                        pageLeft:NodeCount := (WORD)iPos
                    ENDIF
                    SELF:_midItem:PageNo := rightPageNo
                    SELF:_PageList:Write(leftPageNo)
                    SELF:_PageList:Write(rightPageNo)
                    SELF:_addKey()
                ENDIF
            ENDIF
            RETURN

        PRIVATE METHOD _delToMid(page AS NtxPage , uiPos AS LONG ) AS VOID
            // copy entry into mid, then delete from page
            LOCAL nodeCount AS LONG
            LOCAL leftPageNo AS DWORD
            LOCAL offSet AS WORD
            LOCAL i AS LONG

            VAR node := page[uiPos]
            SELF:_midItem:Recno     := node:Recno
            SELF:_midItem:KeyBytes  := node:KeyBytes
            // delete key from page
            nodeCount   := page:NodeCount
            IF nodeCount == 0
                RETURN
            ENDIF
            leftPageNo  := node:PageNo
            offSet      := page:GetRef(uiPos)
            // shift references
            FOR i := uiPos TO nodeCount -1
                page:SetRef(i, page:GetRef(i + 1))
            NEXT
            page:SetRef(nodeCount, offSet)
            // restore left page pointer (the right one is deleted)
            node        := page[uiPos]
            node:PageNo := leftPageNo
            page:NodeCount--
            RETURN

        PRIVATE METHOD _insertKey(page AS NtxPage ) AS LOGIC
            LOCAL nodeCount AS INT
            LOCAL uiPos AS WORD
            LOCAL offset AS WORD
            LOCAL num AS INT
            LOCAL uiHalfPage AS INT
            LOCAL num2 AS INT
            LOCAL shift AS INT
            LOCAL nStep AS INT
            LOCAL pageNo AS DWORD

            nodeCount := page:NodeCount
            uiPos := SELF:CurrentStack:Pos
            IF nodeCount < SELF:_MaxEntry
                // it fits, so make space
                offset := page:GetRef(nodeCount + 1)
                num := nodeCount + 1
                DO WHILE num > uiPos
                    page:SetRef(num, page:GetRef(num - 1))
                    num--
                ENDDO
                page:SetRef(uiPos, offset)
                page[uiPos]:PageNo      := page[uiPos + 1]:PageNo
                page[uiPos+ 1]:PageNo   := SELF:_midItem:PageNo
                page[uiPos]:Recno       := SELF:_midItem:Recno
                page[uiPos]:KeyBytes    := SELF:_midItem:KeyBytes
                page:NodeCount++
                RETURN FALSE
            ENDIF
            // else split
            uiHalfPage := SELF:_halfPage
            IF uiPos == SELF:_halfPage
                RETURN TRUE
            ENDIF
            IF uiPos < SELF:_halfPage
                num2 := -1
                shift := 1
                nStep := -1
            ELSE
                num2 := 0
                shift := 0
                nStep := 1
            ENDIF
            VAR nodeOnPage := page[uiHalfPage + num2]
            VAR nodeTemp  := NtxNode{SELF:_keySize}
            nodeTemp:Recno := nodeOnPage:Recno
            nodeTemp:KeyBytes := nodeOnPage:KeyBytes
            nodeOnPage := page[uiHalfPage + num2 + 1]
            nodeTemp:PageNo := nodeOnPage:PageNo
            page[uiHalfPage + num2 + 1]:PageNo := page[uiHalfPage + num2]:PageNo
            offset := page:GetRef(uiHalfPage + num2)
            //Shift up to half
            num := uiHalfPage + num2
            DO WHILE num + shift != uiPos
                page:SetRef(num, page:GetRef(num + nStep))
                num += nStep
            ENDDO
            page:SetRef(uiPos - (shift + nStep), offset)
            VAR node2 := page[uiPos + shift]
            pageNo := node2:PageNo
            node2:PageNo := SELF:_midItem:PageNo
            node2 := page[uiPos + shift - 1]
            node2:PageNo := pageNo
            node2:Recno := SELF:_midItem:Recno
            node2:KeyBytes := SELF:_midItem:KeyBytes
            SELF:_midItem:Recno := nodeTemp:Recno
            SELF:_midItem:KeyBytes := nodeTemp:KeyBytes
            SELF:_midItem:PageNo := nodeTemp:PageNo
            RETURN TRUE

    END CLASS

END NAMESPACE



