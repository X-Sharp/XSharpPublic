//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System

BEGIN NAMESPACE XSharp.RDD.FlexFile

// Order the same extents by (length, position) for best fit and by
// (position, length) to coalesce adjacent releases. All values are bytes.
INTERNAL SEALED PARTIAL CLASS FlexFreeIndex
    PRIVATE CONST MAX_DEPTH := 10 AS INT

    // A branch key is also the predecessor when the search lands on the
    // first key in the next child. No backtracking or sibling links needed.
    PRIVATE METHOD Seek(node AS IndexNode, key AS IndexKey, previous OUT IndexKey, current OUT IndexKey) AS LOGIC
        previous := IndexKey{}
        current := IndexKey{}
        IF !SELF:Valid .OR. node == NULL
            RETURN SELF:Valid
        ENDIF
        FOR VAR depth := 1 TO MAX_DEPTH
            VAR i := node:LowerBound(key)
            IF i > 0
                previous := node:KeyAt(i - 1)
            ENDIF
            IF i == node:Count
                RETURN TRUE
            ENDIF
            IF node:Leaf
                current := node:KeyAt(i)
                RETURN TRUE
            ENDIF
            node := SELF:Child(node, i)
            IF node == NULL
                RETURN FALSE
            ENDIF
        NEXT
        RETURN SELF:Invalid()

    INTERNAL METHOD Neighbors(pos AS DWORD, leftPos OUT DWORD, leftLen OUT DWORD, rightPos OUT DWORD, rightLen OUT DWORD) AS LOGIC
        VAR ok := SELF:Seek(SELF:_location, IndexKey{pos, 0u}, OUT VAR before, OUT VAR after)
        leftPos := before:First
        leftLen := before:Second
        rightPos := after:First
        rightLen := after:Second
        IF rightPos != 0 .AND. (INT64)leftPos + leftLen > rightPos
            RETURN SELF:Invalid()
        ENDIF
        RETURN ok

    INTERNAL METHOD Find(size AS DWORD, pos OUT DWORD, len OUT DWORD) AS LOGIC
        pos := 0u
        len := 0u
        IF !SELF:Seek(SELF:_length, IndexKey{size, 0u}, OUT NULL, OUT VAR key) .OR. key:First == 0
            RETURN FALSE
        ENDIF
        IF !SELF:Neighbors(key:Second, OUT NULL, OUT NULL, OUT VAR start, OUT VAR length) .OR. ;
                start != key:Second .OR. length != key:First .OR. !SELF:OutsidePages(start, length, OUT NULL)
            RETURN SELF:Invalid()
        ENDIF
        pos := start
        len := length
        RETURN TRUE

    INTERNAL METHOD Insert(pos AS DWORD, len AS DWORD) AS LOGIC
        IF !SELF:Valid .OR. !SELF:InBounds(pos, len) .OR. ;
                !SELF:Neighbors(pos, OUT VAR leftPos, OUT VAR leftLen, OUT VAR rightPos, OUT NULL) .OR. ;
                (INT64)leftPos + leftLen > pos .OR. (rightPos != 0 .AND. (INT64)pos + len > rightPos)
            RETURN SELF:Invalid()
        ENDIF
        RETURN SELF:Change(pos, len, TRUE)

    INTERNAL METHOD Remove(pos AS DWORD, len AS DWORD) AS LOGIC
        IF !SELF:Valid .OR. !SELF:Seek(SELF:_location, IndexKey{pos, UInt32.MaxValue}, OUT VAR key, OUT VAR after) .OR. ;
                key:First != pos .OR. key:Second != len .OR. (after:First != 0 .AND. (INT64)pos + len > after:First)
            RETURN SELF:Invalid()
        ENDIF
        RETURN SELF:Change(pos, len, FALSE)

    PRIVATE METHOD Change(pos AS DWORD, len AS DWORD, adding AS LOGIC) AS LOGIC
        IF !SELF:ChangeTree(REF SELF:_location, FALSE, IndexKey{pos, len}, adding) .OR. ;
                !SELF:ChangeTree(REF SELF:_length, TRUE, IndexKey{len, pos}, adding) .OR. ;
                !SELF:OutsidePages(pos, len, OUT NULL)
            RETURN SELF:Invalid()
        ENDIF
        SELF:Changed := TRUE
        RETURN TRUE

    PRIVATE METHOD ChangeTree(root REF IndexNode, byLength AS LOGIC, key AS IndexKey, adding AS LOGIC) AS LOGIC
        IF root == NULL .AND. adding
            root := SELF:Reserve(byLength, TRUE)
        ENDIF
        IF root == NULL .OR. !SELF:Update(root, key, adding, 1, OUT VAR right)
            RETURN FALSE
        ENDIF
        IF right != NULL
            VAR parent := SELF:Reserve(byLength, FALSE)
            IF parent == NULL
                RETURN FALSE
            ENDIF
            parent:Insert(0, root:HighKey())
            parent:Insert(1, right:HighKey())
            root := parent
        ELSE
            // Retain the final two empty leaf pages for the next release.
            DO WHILE !root:Leaf .AND. root:Count == 1
                VAR child := SELF:Child(root, 0)
                IF child == NULL
                    RETURN FALSE
                ENDIF
                SELF:Detach(root)
                root := child
            ENDDO
            IF root:Count == 0
                root:Leaf := TRUE
            ENDIF
        ENDIF
        RETURN TRUE

    PRIVATE METHOD Update(node AS IndexNode, key AS IndexKey, adding AS LOGIC, depth AS INT, right OUT IndexNode) AS LOGIC
        right := NULL
        VAR i := node:LowerBound(key)
        IF node:Leaf
            VAR found := i < node:Count .AND. node:KeyAt(i):Compare(key) == 0
            IF found == adding
                RETURN FALSE
            ENDIF
            IF adding
                node:Insert(i, key)
            ELSE
                node:RemoveAt(i)
            ENDIF
        ELSE
            IF depth == MAX_DEPTH
                RETURN FALSE
            ENDIF
            IF i == node:Count
                i--
            ENDIF
            VAR child := SELF:Child(node, i)
            IF child == NULL .OR. !SELF:Update(child, key, adding, depth + 1, OUT VAR split)
                RETURN FALSE
            ENDIF
            IF child:Count == 0
                SELF:Detach(child)
                node:RemoveAt(i)
            ELSE
                VAR high := child:HighKey()
                IF high:Compare(node:KeyAt(i)) != 0
                    node:Replace(i, high)
                ENDIF
                IF split != NULL
                    node:Insert(i + 1, split:HighKey())
                ENDIF
            ENDIF
        ENDIF
        IF node:Count > node:Capacity
            right := SELF:Reserve(node:ByLength, node:Leaf)
            IF right == NULL
                RETURN FALSE
            ENDIF
            node:Split(right)
        ENDIF
        RETURN TRUE
END CLASS

END NAMESPACE
