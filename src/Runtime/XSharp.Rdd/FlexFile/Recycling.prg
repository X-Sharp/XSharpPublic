//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.RDD.FlexFile

INTERNAL PARTIAL CLASS FlexArea
    // A native FPT can contain ordinary memo data at offset 512.
    PRIVATE PROPERTY CanTrack AS LOGIC GET SELF:_memoReuse .AND. SELF:IsFlex .AND. !SELF:ReadOnly .AND. ;
        SELF:_flexHeader:MajorVersion == 2 .AND. SELF:_flexHeader:MinorVersion == 8 .AND. ;
        !SELF:_flexHeader:IndexDefect .AND. (INT64)_nextFree * _blockSize == _oStream:Length

    INTERNAL PROPERTY CanReuse AS LOGIC GET (!SELF:Shared .OR. SELF:MemoReadLock) .AND. SELF:CanTrack

    PRIVATE METHOD EnsureSpace(endPos AS INT64) AS VOID
        IF endPos / _blockSize > Int32.MaxValue
            SELF:Error(NULL, Subcodes.ERDD_DATAWIDTH, Gencode.EG_DATAWIDTH, "FlexArea.EnsureSpace")
        ENDIF
        IF !_oStream:IsPersistent .AND. !_oStream:SafeEnsureCapacity(endPos)
            SELF:_oRdd:_dbfError(FException(), ERDD.CREATE_FILE, Gencode.EG_CREATE)
        ENDIF
        RETURN

    // Only keep small, clean trees on an exclusive handle. Taking the cache
    // out first ensures that a failed update can never publish a partial tree.
    PRIVATE METHOD OpenIndex() AS FlexFreeIndex
        VAR index := SELF:_freeIndex
        SELF:_freeIndex := NULL
        IF index == NULL
            RETURN FlexFreeIndex{SELF}
        ENDIF
        index:EndPosition := (INT64)_nextFree * _blockSize
        RETURN index

    PRIVATE METHOD AllocateBlock(bytes AS BYTE[], needed AS INT) AS INT
        IF SELF:CanReuse .AND. (SELF:LenIndexRoot != 0 .OR. SELF:LocIndexRoot != 0)
            VAR index := SELF:OpenIndex()
            IF index:Take((DWORD)needed, OUT VAR offset) .AND. SELF:Publish(index)
                // No index entry may advertise these bytes once we start writing.
                SELF:WriteBlockAt(offset, bytes)
                RETURN (INT)(offset / _blockSize)
            ENDIF
            IF !index:Valid
                SELF:DisableRecycling()
            ELSEIF !SELF:Shared .AND. index:Small .AND. !index:Changed
                SELF:_freeIndex := index
            ENDIF
        ENDIF

        VAR pos := (INT64)_nextFree * _blockSize
        IF SELF:IsFlex .AND. pos < _oStream:Length
            // A previous append may have failed before publishing NextFree.
            pos := ((_oStream:Length + _blockSize - 1) / _blockSize) * _blockSize
        ENDIF
        SELF:EnsureSpace(pos + needed)
        SELF:WriteBlockAt(pos, bytes)
        SELF:SetNewFileLength(_oStream:Length)
        RETURN (INT)(pos / _blockSize)

    INTERNAL METHOD DeleteBlock(blockNbr AS INT) AS LOGIC
        IF blockNbr <= 0 .OR. !SELF:LockHeader(TRUE)
            RETURN FALSE
        ENDIF
        TRY
            VAR pos := (INT64)blockNbr * _blockSize
            VAR size := SELF:RoundToBlockSize(SELF:GetBlockLen(blockNbr, TRUE))
            IF SELF:CanTrack
                SELF:ReleaseSpace(pos, size)
            ELSE
                SELF:WriteDeleted(pos, size)
            ENDIF
        FINALLY
            SELF:UnLockHeader()
        END TRY
        RETURN TRUE

    PRIVATE METHOD ReleaseSpace(pos AS INT64, size AS INT) AS VOID
        IF pos > UInt32.MaxValue
            SELF:WriteDeleted(pos, size)
            RETURN
        ENDIF
        VAR index := SELF:OpenIndex()
        IF !index:Release((DWORD)pos, (DWORD)size) .OR. !SELF:Publish(index, pos, size)
            SELF:DisableRecycling()
        ENDIF
        RETURN

    INTERNAL METHOD WriteDeleted(pos AS INT64, size AS INT, clear := TRUE AS LOGIC) AS VOID
        VAR token := FlexMemoToken{NULL, _oStream}
        token:DataType := FlexFieldType.Delete
        token:Length := size - FlexMemoToken.TokenLength
        IF !_oStream:SafeSetPos(pos) .OR. !token:Write()
            SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.WriteDeleted")
        ENDIF
        IF clear
            SELF:WriteFiller(token:Length, DELETED_DATA)
        ENDIF
        RETURN

    PRIVATE METHOD DisableRecycling() AS VOID
        SELF:_flexHeader:IndexDefect := TRUE
        SELF:_hotHeader := TRUE
        RETURN

    // All changes are private to the outer header lock. Leave IndexDefect set
    // if a write fails so another handle cannot reuse a partially updated tree.
    PRIVATE METHOD Publish(index AS FlexFreeIndex, pos := 0 AS INT64, size := 0 AS INT) AS LOGIC
        DO WHILE index:PopDetached(OUT VAR page)
            IF !index:Release(page, (DWORD)index:PageSize)
                RETURN FALSE
            ENDIF
        ENDDO
        IF !index:Valid
            RETURN FALSE
        ENDIF
        VAR newEnd := index:EndPosition
        VAR oldEnd := (INT64)_nextFree * _blockSize
        IF newEnd > oldEnd
            SELF:EnsureSpace(newEnd)
        ENDIF
        IF !index:Changed
            // Trimming an isolated tail needs no index pages.
            SELF:SetNewFileLength(newEnd)
            RETURN TRUE
        ENDIF
        TRY
            SELF:_flexHeader:IndexDefect := TRUE
            IF !_oStream:SafeSetPos(FlexHeader.FLEXHEADER_OFFSET + FlexHeader.OFFSET_DEFECT) .OR. !_oStream:SafeWriteByte(1)
                SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.Publish")
            ENDIF
            _oStream:Flush(FALSE)
            IF newEnd != oldEnd
                SELF:SetNewFileLength(newEnd)
            ENDIF
            // Blank the newly retired bytes once, even if a large neighboring
            // extent merged with them. A split only needs a new token.
            IF size != 0 .AND. pos < newEnd
                SELF:WriteDeleted(pos, size)
            ENDIF
            IF !index:WriteChanges(pos, size)
                SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.Publish")
            ENDIF
            IF SELF:_hotHeader
                SELF:WriteHeader()
            ENDIF
            _oStream:Flush(FALSE)
            IF !_oStream:SafeSetPos(FlexHeader.FLEXHEADER_OFFSET + FlexHeader.OFFSET_DEFECT) .OR. !_oStream:SafeWriteByte(0)
                SELF:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.Publish")
            ENDIF
            SELF:_flexHeader:IndexDefect := FALSE
            IF !SELF:Shared .AND. index:Small
                SELF:_freeIndex := index
            ENDIF
        CATCH failure AS IOException
            SELF:Error(failure, Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexArea.Publish")
        END TRY
        RETURN TRUE
END CLASS

INTERNAL SEALED PARTIAL CLASS FlexFreeIndex
    // A detached index page can join a range just created by this operation.
    // Write only the final token for each merged range.
    PRIVATE _released AS Dictionary<DWORD, DWORD>
    INTERNAL PROPERTY Small AS LOGIC GET SELF:_pages:Count <= 16

    INTERNAL METHOD WriteChanges(pos AS INT64, size AS INT) AS LOGIC
        IF SELF:_released != NULL
            FOREACH VAR item IN SELF:_released
                IF item:Key != pos .OR. item:Value != size
                    SELF:_area:WriteDeleted(item:Key, (INT)item:Value, FALSE)
                ENDIF
            NEXT
            SELF:_released:Clear()
        ENDIF
        RETURN SELF:Flush()

    INTERNAL METHOD Take(size AS DWORD, pos OUT DWORD) AS LOGIC
        IF !SELF:Find(size, OUT pos, OUT VAR length)
            RETURN FALSE
        ENDIF
        IF length != size .AND. length - size < FlexMemoToken.TokenLength
            IF !SELF:Find(size + FlexMemoToken.TokenLength, OUT pos, OUT length)
                RETURN FALSE
            ENDIF
        ENDIF
        IF (length != size .AND. (INT64)pos + size > UInt32.MaxValue) .OR. !SELF:RemoveFree(pos, length)
            RETURN FALSE
        ENDIF
        RETURN length == size .OR. SELF:Release(pos + size, length - size)

    PRIVATE METHOD RemoveFree(pos AS DWORD, length AS DWORD) AS LOGIC
        IF SELF:_released != NULL .AND. SELF:_released:Remove(pos)
            RETURN SELF:Remove(pos, length)
        ENDIF
        VAR token := FlexMemoToken{NULL, SELF:_area:Stream}
        IF !SELF:_area:Stream:SafeReadAt(pos, token:_Buffer, FlexMemoToken.TokenLength)
            SELF:_area:Error(FException(), Subcodes.ERDD_READ, Gencode.EG_READ, "FlexFile.RemoveFree")
        ENDIF
        IF token:DataType != FlexFieldType.Delete .OR. (INT64)token:Length + FlexMemoToken.TokenLength != length
            RETURN SELF:Invalid()
        ENDIF
        RETURN SELF:Remove(pos, length)

    INTERNAL METHOD Release(pos AS DWORD, length AS DWORD) AS LOGIC
        VAR finish := (INT64)pos + length
        IF !SELF:Valid .OR. !SELF:InBounds(pos, length) .OR. !SELF:OutsidePages(pos, length, OUT NULL) .OR. ;
                !SELF:Neighbors(pos, OUT VAR left, OUT VAR leftSize, OUT VAR right, OUT VAR rightSize) .OR. ;
                (INT64)left + leftSize > pos .OR. (right != 0 .AND. finish > right)
            RETURN SELF:Invalid()
        ENDIF
        IF (INT64)left + leftSize == pos
            IF !SELF:RemoveFree(left, leftSize)
                RETURN FALSE
            ENDIF
            pos := left
        ENDIF
        IF finish == right
            IF !SELF:RemoveFree(right, rightSize)
                RETURN FALSE
            ENDIF
            finish += rightSize
        ENDIF
        // Truncation would let the next append reuse the same address.
        IF finish == SELF:EndPosition .AND. SELF:_area:CanReuse
            SELF:EndPosition := pos
            RETURN SELF:Valid
        ENDIF
        IF finish - pos > Int32.MaxValue .OR. !SELF:Insert(pos, (DWORD)(finish - pos))
            RETURN SELF:Invalid()
        ENDIF
        SELF:_released ??= Dictionary<DWORD, DWORD>{}
        SELF:_released:Add(pos, (DWORD)(finish - pos))
        RETURN TRUE
END CLASS

END NAMESPACE
