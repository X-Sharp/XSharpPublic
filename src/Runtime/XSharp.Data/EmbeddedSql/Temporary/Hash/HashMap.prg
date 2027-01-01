//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

// Mutable payloads have stable ordinals even when the keys and values spill
// at different times. With spilling disabled retain the direct dictionary.
INTERNAL SEALED CLASS SqlHashMap<T>
    PRIVATE _memory AS Dictionary<USUAL[],T>
    PRIVATE _index AS SqlHashIndex
    PRIVATE INITONLY _rows AS SqlStoredRows<T>
    INTERNAL PROPERTY Count AS INT GET SELF:_memory?:Count ?? SELF:_rows:Count

    INTERNAL CONSTRUCTOR(rows AS SqlStoredRows<T>, ordered := FALSE AS LOGIC)
        IF !SqlTemporaryStorage.SpillEnabled
            SELF:_memory := Dictionary<USUAL[],T>{SqlEqualityKeyComparer{}}
            IF ordered
                SELF:_rows := rows
            ENDIF
        ELSE
            SELF:_rows := rows
            SELF:_index := SqlHashIndex{}
        ENDIF
        RETURN

    INTERNAL METHOD TryGetValue(key AS USUAL[], item OUT T) AS LOGIC
        RETURN SELF:TryGetValue(key, OUT item, OUT VAR _)

    INTERNAL METHOD TryGetValue(key AS USUAL[], item OUT T, index OUT INT) AS LOGIC
        index := -1
        IF SELF:_memory != NULL
            RETURN SELF:_memory:TryGetValue(key, OUT item)
        ENDIF
        VAR entry := SELF:_index:Find(key)
        IF entry == NULL
            item := DEFAULT(T)
            RETURN FALSE
        ENDIF
        index := entry:First
        item := SELF:_rows[index]
        RETURN TRUE

    INTERNAL METHOD Save(index AS INT, item AS T) AS VOID
        IF index >= 0
            SELF:_rows:Save(index, item)
        ENDIF
        RETURN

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

    // The ordered payload buffer can outlive the lookup during projection.
    INTERNAL METHOD ReleaseKeys() AS VOID
        SELF:_index?:Discard()
        SELF:_index := NULL
        SELF:_memory := NULL
        RETURN

    INTERNAL METHOD Clear() AS VOID
        IF SELF:_memory != NULL
            SELF:_memory:Clear()
        ELSE
            SELF:_index:Discard()
            SELF:_index := SqlHashIndex{}
        ENDIF
        SELF:_rows?:Clear()
        RETURN
END CLASS
END NAMESPACE
