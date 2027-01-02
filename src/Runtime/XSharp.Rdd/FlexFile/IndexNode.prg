//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING STATIC XSharp.Conversions
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.RDD.FlexFile

// Branch entries store the highest key in each child, followed by its byte offset.
INTERNAL STRUCTURE IndexKey
    INTERNAL First AS DWORD
    INTERNAL Second AS DWORD
    INTERNAL Child AS DWORD

    INTERNAL CONSTRUCTOR(first AS DWORD, second AS DWORD, child := 0u AS DWORD)
        SELF:First := first
        SELF:Second := second
        SELF:Child := child

    INTERNAL METHOD Compare(other AS IndexKey) AS INT
        RETURN IIF(SELF:First == other:First, SELF:Second:CompareTo(other:Second), SELF:First:CompareTo(other:First))
END STRUCTURE

INTERNAL SEALED CLASS IndexNode
    // The FPT token is big endian. Node flags, count and keys are little endian.
    INTERNAL CONST INDEXNODE_SIZE := 1018 AS INT
    PRIVATE CONST KEYS_OFFSET := FlexMemoToken.TokenLength + 2 AS INT
    PRIVATE CONST LEAF_SIZE := 8 AS INT
    PRIVATE CONST BRANCH_SIZE := 12 AS INT
    // Reserve room for one extra key so a split can include the incoming key.
    PRIVATE INITONLY _bytes := BYTE[]{INDEXNODE_SIZE + BRANCH_SIZE} AS BYTE[]
    INTERNAL INITONLY Position AS DWORD
    INTERNAL INITONLY ByLength AS LOGIC
    INTERNAL Leaf AS LOGIC
    INTERNAL Count AS INT
    INTERNAL Dirty AS LOGIC
    PRIVATE PROPERTY Stride AS INT GET IIF(SELF:Leaf, LEAF_SIZE, BRANCH_SIZE)
    INTERNAL PROPERTY Capacity AS INT GET (INDEXNODE_SIZE - KEYS_OFFSET) / SELF:Stride

    INTERNAL CONSTRUCTOR(pos AS DWORD, byLength AS LOGIC, leaf AS LOGIC)
        SELF:Position := pos
        SELF:ByLength := byLength
        SELF:Leaf := leaf

    INTERNAL METHOD Read(area AS FlexArea) AS LOGIC
        IF !area:Stream:SafeReadAt(SELF:Position, SELF:_bytes, INDEXNODE_SIZE)
            area:Error(FException(), Subcodes.ERDD_READ, Gencode.EG_READ, "FlexFile.IndexNode.Read")
            RETURN FALSE
        ENDIF
        VAR token := FlexMemoToken{SELF:_bytes, area:Stream}
        IF token:DataType != FlexFieldType.IndexBlock .OR. token:Length != INDEXNODE_SIZE - FlexMemoToken.TokenLength
            RETURN FALSE
        ENDIF
        VAR flags := BuffToWord(SELF:_bytes, FlexMemoToken.TokenLength)
        SELF:Leaf := (flags & 1) != 0
        SELF:Count := flags >> 2
        RETURN SELF:Count <= SELF:Capacity .AND. (SELF:Leaf .OR. SELF:Count != 0)

    INTERNAL METHOD Write(area AS FlexArea) AS LOGIC
        VAR token := FlexMemoToken{SELF:_bytes, area:Stream}
        token:DataType := FlexFieldType.IndexBlock
        token:Length := INDEXNODE_SIZE - FlexMemoToken.TokenLength
        WordToBuff((WORD)((SELF:Count << 2) + IIF(SELF:Leaf, 1, 0)), SELF:_bytes, FlexMemoToken.TokenLength)
        FOR VAR i := KEYS_OFFSET + SELF:Count * SELF:Stride TO INDEXNODE_SIZE - 1
            SELF:_bytes[i] := 0xAD
        NEXT
        IF !area:Stream:SafeWriteAt(SELF:Position, SELF:_bytes, INDEXNODE_SIZE)
            area:Error(FException(), Subcodes.ERDD_WRITE, Gencode.EG_WRITE, "FlexFile.IndexNode.Write")
            RETURN FALSE
        ENDIF
        RETURN TRUE

    INTERNAL METHOD KeyAt(index AS INT) AS IndexKey
        VAR offset := KEYS_OFFSET + index * SELF:Stride
        RETURN IndexKey{BuffToDword(SELF:_bytes, offset), BuffToDword(SELF:_bytes, offset + 4), ;
            IIF(SELF:Leaf, 0u, BuffToDword(SELF:_bytes, offset + 8))}

    INTERNAL METHOD HighKey() AS IndexKey
        VAR key := SELF:KeyAt(SELF:Count - 1)
        key:Child := SELF:Position
        RETURN key

    INTERNAL METHOD LowerBound(key AS IndexKey) AS INT
        LOCAL lo := 0 AS INT
        VAR hi := SELF:Count
        DO WHILE lo < hi
            VAR mid := (lo + hi) >> 1
            IF SELF:KeyAt(mid):Compare(key) < 0
                lo := mid + 1
            ELSE
                hi := mid
            ENDIF
        ENDDO
        RETURN lo

    INTERNAL METHOD Replace(index AS INT, key AS IndexKey) AS VOID
        VAR offset := KEYS_OFFSET + index * SELF:Stride
        DWordToBuff(key:First, SELF:_bytes, offset)
        DWordToBuff(key:Second, SELF:_bytes, offset + 4)
        IF !SELF:Leaf
            DWordToBuff(key:Child, SELF:_bytes, offset + 8)
        ENDIF
        SELF:Dirty := TRUE
        RETURN

    INTERNAL METHOD Insert(index AS INT, key AS IndexKey) AS VOID
        VAR stride := SELF:Stride
        VAR offset := KEYS_OFFSET + index * stride
        Array.Copy(SELF:_bytes, offset, SELF:_bytes, offset + stride, (SELF:Count - index) * stride)
        SELF:Replace(index, key)
        SELF:Count++
        RETURN

    INTERNAL METHOD RemoveAt(index AS INT) AS VOID
        VAR stride := SELF:Stride
        VAR offset := KEYS_OFFSET + index * stride
        SELF:Count--
        Array.Copy(SELF:_bytes, offset + stride, SELF:_bytes, offset, (SELF:Count - index) * stride)
        SELF:Dirty := TRUE
        RETURN

    INTERNAL METHOD Split(right AS IndexNode) AS VOID
        VAR stride := SELF:Stride
        VAR middle := SELF:Count >> 1
        right:Count := SELF:Count - middle
        Array.Copy(SELF:_bytes, KEYS_OFFSET + middle * stride, right:_bytes, KEYS_OFFSET, right:Count * stride)
        SELF:Count := middle
        right:Dirty := TRUE
        SELF:Dirty := TRUE
        RETURN
END CLASS

END NAMESPACE
