//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlKeySet
    PRIVATE INITONLY _memory AS HashSet<USUAL[]>
    PRIVATE INITONLY _index AS SqlHashIndex
    INTERNAL PROPERTY Count AS INT GET SELF:_memory?:Count ?? SELF:_index:Count

    INTERNAL CONSTRUCTOR(comparer AS SqlEqualityKeyComparer)
        IF SqlTemporaryStorage.HashStorage == NULL
            SELF:_memory := HashSet<USUAL[]>{comparer}
        ELSE
            SELF:_index := SqlHashIndex{TRUE, comparer}
        ENDIF
        RETURN

    INTERNAL METHOD Add(key AS USUAL[]) AS LOGIC
        RETURN IIF(SELF:_memory != NULL, SELF:_memory:Add(key), SELF:_index:Add(key))

    INTERNAL METHOD Contains(key AS USUAL[]) AS LOGIC
        RETURN IIF(SELF:_memory != NULL, SELF:_memory:Contains(key), SELF:_index:Contains(key))
END CLASS

// Mutable payloads have stable ordinals even when the keys and values spill
// at different times. With spilling disabled retain the direct dictionary.
INTERNAL SEALED CLASS SqlHashMap<T>
    PRIVATE _memory AS Dictionary<USUAL[],T>
    PRIVATE _index AS SqlHashIndex
    PRIVATE INITONLY _rows AS SqlStoredRows<T>
    INTERNAL PROPERTY Count AS INT GET SELF:_memory?:Count ?? SELF:_rows:Count
    INTERNAL PROPERTY Stored AS LOGIC GET SELF:_rows?:Spilled == TRUE

    INTERNAL CONSTRUCTOR(rows AS SqlStoredRows<T>, ordered := FALSE AS LOGIC)
        IF SqlTemporaryStorage.HashStorage == NULL
            SELF:_memory := Dictionary<USUAL[],T>{SqlEqualityKeyComparer{}}
            IF ordered
                SELF:_rows := rows
            ENDIF
        ELSE
            SELF:_rows := rows
            SELF:_index := SqlHashIndex{TRUE}
        ENDIF
        RETURN

    INTERNAL METHOD TryGetValue(key AS USUAL[], item OUT T) AS LOGIC
        IF SELF:_memory != NULL
            RETURN SELF:_memory:TryGetValue(key, OUT item)
        ENDIF
        VAR entry := SELF:_index:Find(key)
        IF entry == NULL
            item := DEFAULT(T)
            RETURN FALSE
        ENDIF
        item := SELF:_rows[entry:First]
        RETURN TRUE

    INTERNAL METHOD Add(key AS USUAL[], item AS T) AS VOID
        IF SELF:_memory != NULL
            SELF:_memory:Add(key, item)
            SELF:_rows?:Add(item)
        ELSE
            SELF[key] := item
        ENDIF
        RETURN

    INTERNAL PROPERTY SELF[key AS USUAL[]] AS T
        SET
            IF SELF:_memory != NULL
                SELF:_memory[key] := value
                RETURN
            ENDIF
            VAR entry := SELF:_index:GetOrAdd(key, OUT VAR added)
            IF added
                entry:Append(SELF:_rows:Count, TRUE)
                SELF:_rows:Add(value)
            ELSE
                SELF:_rows[entry:First] := value
            ENDIF
        END SET
    END PROPERTY

    INTERNAL METHOD Clear() AS VOID
        IF SELF:_memory != NULL
            SELF:_memory:Clear()
        ELSE
            SELF:_index := SqlHashIndex{TRUE}
            SELF:_rows:Truncate(0)
        ENDIF
        RETURN
END CLASS

// One composite index for all sets belonging to an operator. This avoids
// opening a file or allocating a directory per group.
INTERNAL SEALED CLASS SqlGroupedSet
    PRIVATE INITONLY _index AS SqlHashIndex
    PRIVATE _key := USUAL[]{2} AS USUAL[]
    INTERNAL NextId AS INT

    INTERNAL CONSTRUCTOR(comparer AS SqlEqualityValueComparer)
        SELF:_index := SqlHashIndex{TRUE, SqlEqualityKeyComparer{comparer}}
        RETURN

    INTERNAL METHOD Add(id AS INT, item AS USUAL) AS LOGIC
        SELF:_key[1] := id
        SELF:_key[2] := item
        IF !SELF:_index:Add(SELF:_key)
            RETURN FALSE
        ENDIF
        SELF:_key := USUAL[]{2}
        RETURN TRUE

    INTERNAL METHOD Contains(id AS INT, item AS USUAL) AS LOGIC
        SELF:_key[1] := id
        SELF:_key[2] := item
        RETURN SELF:_index:Contains(SELF:_key)
END CLASS

INTERNAL SEALED CLASS SqlScalarRows INHERIT SqlStoredRows<USUAL> IMPLEMENTS IList<USUAL>
    PUBLIC PROPERTY IsReadOnly AS LOGIC GET FALSE
    PUBLIC METHOD Contains(item AS USUAL) AS LOGIC
        RETURN SELF:IndexOf(item) >= 0
    PUBLIC METHOD IndexOf(item AS USUAL) AS INT
        FOR VAR i := 0 TO SELF:Count - 1
            IF EqualityComparer<USUAL>.Default:Equals(SELF[i], item)
                RETURN i
            ENDIF
        NEXT
        RETURN -1
    PUBLIC METHOD CopyTo(target AS USUAL[], start AS INT) AS VOID
        FOR VAR i := 1 TO SELF:Count
            target[start + i] := SELF[i - 1]
        NEXT
        RETURN
    PUBLIC METHOD Insert(index AS INT, item AS USUAL) AS VOID
        THROW NotSupportedException{}
    PUBLIC METHOD Remove(item AS USUAL) AS LOGIC
        THROW NotSupportedException{}
    PUBLIC METHOD RemoveAt(index AS INT) AS VOID
        THROW NotSupportedException{}

    PROTECTED OVERRIDE METHOD Encode(item AS USUAL) AS USUAL[]
        RETURN <USUAL>{item}
    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS USUAL
        RETURN values[1]
END CLASS
END NAMESPACE
