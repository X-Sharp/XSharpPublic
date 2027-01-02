//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.RDD.FlexFile

// Keep changes private until both trees agree and FlexArea has prepared
// storage for the new pages. Shared handles reload under the header lock.
INTERNAL SEALED PARTIAL CLASS FlexFreeIndex
    PRIVATE INITONLY _area AS FlexArea
    PRIVATE INITONLY _pages := Dictionary<DWORD, IndexNode>{} AS Dictionary<DWORD, IndexNode>
    PRIVATE INITONLY _references := List<DWORD>{} AS List<DWORD>
    PRIVATE _detached AS Stack<DWORD>
    PRIVATE _location AS IndexNode
    PRIVATE _length AS IndexNode
    PRIVATE _end AS INT64

    INTERNAL PROPERTY Valid AS LOGIC AUTO GET PRIVATE SET
    INTERNAL PROPERTY Changed AS LOGIC AUTO GET PRIVATE SET
    INTERNAL PROPERTY PageSize AS INT AUTO GET PRIVATE SET
    INTERNAL PROPERTY EndPosition AS INT64
        GET
            RETURN SELF:_end
        END GET
        SET
            VAR count := SELF:_references:Count
            IF count > 0 .AND. (INT64)SELF:_references[count - 1] + SELF:PageSize > VALUE
                SELF:Valid := FALSE
                RETURN
            ENDIF
            SELF:_end := VALUE
        END SET
    END PROPERTY

    INTERNAL CONSTRUCTOR(area AS FlexArea)
        SELF:_area := area
        SELF:_end := (INT64)area:NextFree * area:BlockSize
        SELF:PageSize := area:RoundToBlockSize(IndexNode.INDEXNODE_SIZE)
        SELF:Valid := area:IsFlex .AND. area:BlockSize != 0
        IF !SELF:Valid .OR. (area:LocIndexRoot == 0 .AND. area:LenIndexRoot == 0)
            RETURN
        ENDIF
        SELF:Valid := SELF:Reference(area:LocIndexRoot) .AND. SELF:Reference(area:LenIndexRoot)
        IF SELF:Valid
            SELF:_location := SELF:Load(area:LocIndexRoot, FALSE)
            SELF:_length := SELF:Load(area:LenIndexRoot, TRUE)
            IF SELF:Valid .AND. SELF:_location:Count != SELF:_length:Count .AND. ;
                    (SELF:_location:Count == 0 .OR. SELF:_length:Count == 0 .OR. (SELF:_location:Leaf .AND. SELF:_length:Leaf))
                SELF:Valid := FALSE
            ENDIF
        ENDIF
        RETURN

    PRIVATE METHOD Invalid() AS LOGIC
        SELF:Valid := FALSE
        RETURN FALSE

    PRIVATE METHOD InBounds(pos AS DWORD, size AS DWORD) AS LOGIC
        VAR block := SELF:_area:BlockSize
        VAR root := SELF:_area:RootPosition
        RETURN pos >= FoxHeader.FOXHEADER_LENGTH + FlexHeader.FLEXHEADER_LENGTH .AND. pos % block == 0 .AND. ;
            (root < pos .OR. root >= (INT64)pos + size) .AND. size >= FlexMemoToken.TokenLength .AND. size % block == 0 .AND. ;
            (INT64)size - FlexMemoToken.TokenLength <= Int32.MaxValue .AND. (INT64)pos + size <= SELF:_end

    PRIVATE METHOD OutsidePages(pos AS DWORD, size AS DWORD, index OUT INT) AS LOGIC
        index := SELF:_references:BinarySearch(pos)
        IF index >= 0
            RETURN FALSE
        ENDIF
        index := -index - 1
        RETURN (index == 0 .OR. (INT64)SELF:_references[index - 1] + SELF:PageSize <= pos) .AND. ;
            (index == SELF:_references:Count .OR. (INT64)pos + size <= SELF:_references[index])

    // Register child offsets before following them, rejecting cycles, duplicate
    // references and pages that could overwrite headers or other index nodes.
    PRIVATE METHOD Reference(pos AS DWORD) AS LOGIC
        IF !SELF:InBounds(pos, (DWORD)SELF:PageSize) .OR. !SELF:OutsidePages(pos, (DWORD)SELF:PageSize, OUT VAR index)
            RETURN FALSE
        ENDIF
        SELF:_references:Insert(index, pos)
        RETURN TRUE

    PRIVATE METHOD Load(pos AS DWORD, byLength AS LOGIC) AS IndexNode
        IF !SELF:Valid
            RETURN NULL
        ENDIF
        IF SELF:_pages:TryGetValue(pos, OUT VAR cached)
            RETURN cached
        ENDIF
        VAR node := IndexNode{pos, byLength, FALSE}
        IF (INT64)pos + IndexNode.INDEXNODE_SIZE > SELF:_area:Stream:Length .OR. !node:Read(SELF:_area)
            SELF:Valid := FALSE
            RETURN NULL
        ENDIF
        VAR previous := IndexKey{}
        FOR VAR i := 0 TO node:Count - 1
            VAR key := node:KeyAt(i)
            VAR start := IIF(byLength, key:Second, key:First)
            VAR size := IIF(byLength, key:First, key:Second)
            IF key:Compare(previous) <= 0 .OR. !SELF:InBounds(start, size) .OR. ;
                    (!byLength .AND. (INT64)previous:First + previous:Second > start) .OR. ;
                    (!node:Leaf .AND. !SELF:Reference(key:Child))
                SELF:Valid := FALSE
                RETURN NULL
            ENDIF
            previous := key
        NEXT
        SELF:_pages:Add(pos, node)
        RETURN node

    PRIVATE METHOD Child(parent AS IndexNode, index AS INT) AS IndexNode
        VAR key := parent:KeyAt(index)
        VAR node := SELF:Load(key:Child, parent:ByLength)
        IF node == NULL .OR. node:Count == 0 .OR. node:HighKey():Compare(key) != 0 .OR. ;
                (index > 0 .AND. node:KeyAt(0):Compare(parent:KeyAt(index - 1)) <= 0)
            SELF:Valid := FALSE
            RETURN NULL
        ENDIF
        RETURN node

    PRIVATE METHOD Reserve(byLength AS LOGIC, leaf AS LOGIC) AS IndexNode
        IF !SELF:PopDetached(OUT VAR pos)
            IF SELF:_end > UInt32.MaxValue .OR. (SELF:_end + SELF:PageSize) / SELF:_area:BlockSize > Int32.MaxValue
                SELF:Valid := FALSE
                RETURN NULL
            ENDIF
            pos := (DWORD)SELF:_end
            SELF:_end += SELF:PageSize
        ENDIF
        IF !SELF:Reference(pos)
            SELF:Valid := FALSE
            RETURN NULL
        ENDIF
        VAR node := IndexNode{pos, byLength, leaf}
        SELF:_pages:Add(pos, node)
        RETURN node

    PRIVATE METHOD Detach(node AS IndexNode) AS VOID
        SELF:_pages:Remove(node:Position)
        SELF:_references:Remove(node:Position)
        SELF:_detached ??= Stack<DWORD>{}
        SELF:_detached:Push(node:Position)
        RETURN

    INTERNAL METHOD PopDetached(pos OUT DWORD) AS LOGIC
        IF SELF:_detached != NULL .AND. SELF:_detached:Count != 0
            pos := SELF:_detached:Pop()
            RETURN TRUE
        ENDIF
        pos := 0u
        RETURN FALSE

    INTERNAL METHOD Flush() AS LOGIC
        IF !SELF:Valid .OR. !SELF:Changed
            RETURN SELF:Valid
        ENDIF
        FOREACH VAR node IN SELF:_pages:Values
            IF node:Dirty .AND. !node:Write(SELF:_area)
                RETURN FALSE
            ENDIF
            node:Dirty := FALSE
        NEXT
        IF SELF:_area:LocIndexRoot != SELF:_location:Position
            SELF:_area:LocIndexRoot := SELF:_location:Position
        ENDIF
        IF SELF:_area:LenIndexRoot != SELF:_length:Position
            SELF:_area:LenIndexRoot := SELF:_length:Position
        ENDIF
        SELF:Changed := FALSE
        RETURN TRUE
END CLASS

END NAMESPACE
