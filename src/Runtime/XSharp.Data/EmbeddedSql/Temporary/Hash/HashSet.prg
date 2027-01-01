//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlKeySet IMPLEMENTS IDisposable
    PRIVATE INITONLY _memory AS HashSet<USUAL[]>
    PRIVATE INITONLY _index AS SqlHashIndex
    INTERNAL PROPERTY Count AS INT GET SELF:_memory?:Count ?? SELF:_index:Count

    INTERNAL CONSTRUCTOR(comparer AS SqlEqualityKeyComparer)
        IF !SqlTemporaryStorage.SpillEnabled
            SELF:_memory := HashSet<USUAL[]>{comparer}
        ELSE
            SELF:_index := SqlHashIndex{comparer}
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:_index?:Discard()
        RETURN

    INTERNAL METHOD Add(key AS USUAL[]) AS LOGIC
        RETURN IIF(SELF:_memory != NULL, SELF:_memory:Add(key), SELF:_index:Add(key))

    INTERNAL METHOD Deduplicate<T>(rows AS SqlStoredRows<T>, key AS Func<T,USUAL[]>) AS VOID
        // A preceding UNION boundary may have already marked a unique prefix.
        VAR write := SELF:Count
        FOR VAR i := write TO rows:Count - 1
            VAR row := rows[i]
            IF SELF:Add(key(row))
                IF write != i
                    rows[write] := row
                ENDIF
                write++
            ENDIF
        NEXT
        rows:Truncate(write)
        RETURN

    INTERNAL METHOD Contains(key AS USUAL[]) AS LOGIC
        RETURN IIF(SELF:_memory != NULL, SELF:_memory:Contains(key), SELF:_index:Contains(key))
END CLASS

// One composite index for all sets belonging to an operator. This avoids
// opening a file or allocating a directory per group.
INTERNAL SEALED CLASS SqlGroupedSet IMPLEMENTS IDisposable
    PRIVATE INITONLY _index AS SqlHashIndex
    PRIVATE _key := USUAL[]{2} AS USUAL[]
    PRIVATE _integers AS HashSet<ValueTuple<INT, INT>>
    PRIVATE INITONLY _storage AS SqlTemporaryResource
    INTERNAL NextId AS INT

    INTERNAL CONSTRUCTOR(comparer AS SqlEqualityValueComparer, integerGroups := FALSE AS LOGIC)
        SELF:_index := SqlHashIndex{SqlEqualityKeyComparer{comparer}}
        IF integerGroups
            SELF:_storage := SqlTemporaryStorage.NewResource()
            SELF:_integers := HashSet<ValueTuple<INT, INT>>{}
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:_storage?:Dispose()
        SELF:_index:Discard()
        RETURN

    INTERNAL METHOD Add(id AS INT, item AS USUAL) AS LOGIC
        IF SELF:_integers != NULL
            VAR integer := UsualType(item) == __UsualType.Long
            IF integer
                IF !SELF:_integers:Add(ValueTuple<INT, INT>{id, (INT)item})
                    RETURN FALSE
                ENDIF
                IF SELF:_storage:Reserve(48)
                    RETURN TRUE
                ENDIF
            ENDIF
            SELF:Promote()
            IF integer
                RETURN TRUE
            ENDIF
        ENDIF
        RETURN SELF:AddKey(id, item)

    PRIVATE METHOD Promote() AS VOID
        SELF:_storage:Resize(0)
        FOREACH VAR pair IN SELF:_integers
            SELF:AddKey(pair:Item1, pair:Item2)
        NEXT
        SELF:_integers := NULL
        RETURN

    PRIVATE METHOD AddKey(id AS INT, item AS USUAL) AS LOGIC
        SELF:_key[1] := id
        SELF:_key[2] := item
        IF !SELF:_index:Add(SELF:_key)
            RETURN FALSE
        ENDIF
        SELF:_key := USUAL[]{2}
        RETURN TRUE

    INTERNAL METHOD Contains(id AS INT, item AS USUAL) AS LOGIC
        IF SELF:_integers != NULL
            IF UsualType(item) == __UsualType.Long
                RETURN SELF:_integers:Contains(ValueTuple<INT, INT>{id, (INT)item})
            ENDIF
            SELF:Promote()
        ENDIF
        SELF:_key[1] := id
        SELF:_key[2] := item
        RETURN SELF:_index:Contains(SELF:_key)
END CLASS

// A scalar set leaves the projection buffer free for the next row or TOP candidate.
INTERNAL SEALED CLASS SqlDistinctValues IMPLEMENTS IDisposable
    PRIVATE _integers := HashSet<INT>{} AS HashSet<INT>
    PRIVATE INITONLY _values AS HashSet<USUAL>
    PRIVATE INITONLY _storage := SqlTemporaryStorage.NewResource() AS SqlTemporaryResource
    PRIVATE INITONLY _disk AS SqlGroupedSet

    INTERNAL CONSTRUCTOR(comparer AS SqlEqualityValueComparer)
        IF SELF:_storage == NULL
            SELF:_values := HashSet<USUAL>{comparer}
        ELSE
            SELF:_disk := SqlGroupedSet{comparer}
        ENDIF

    PUBLIC METHOD Dispose() AS VOID
        SELF:_storage?:Dispose()
        SELF:_disk?:Dispose()
        RETURN

    INTERNAL METHOD Add(value AS USUAL) AS LOGIC
        IF SELF:_integers != NULL .AND. !SqlValue.IsUnknown(value)
            IF UsualType(value) == __UsualType.Long
                IF !SELF:_integers:Add((INT)value)
                    RETURN FALSE
                ENDIF
                // Allow for hash buckets, slots and spare capacity per distinct integer.
                IF SELF:_storage == NULL .OR. SELF:_storage:Reserve(40)
                    RETURN TRUE
                ENDIF
                SELF:Promote()
                RETURN TRUE
            ENDIF
            // Expressions can change numeric type. Compare all keys in the same set from here on.
            SELF:Promote()
        ENDIF
        RETURN SELF:AddValue(value)

    PRIVATE METHOD Promote() AS VOID
        SELF:_storage?:Resize(0)
        FOREACH VAR key IN SELF:_integers
            SELF:AddValue(key)
        NEXT
        SELF:_integers := NULL
        RETURN

    PRIVATE METHOD AddValue(value AS USUAL) AS LOGIC
        RETURN IIF(SELF:_disk != NULL, SELF:_disk:Add(0, value), SELF:_values:Add(value))
END CLASS

// Grouped rows have dense zero-based ordinals. Physical records can be sparse.
INTERNAL SEALED CLASS SqlMatchedRecords IMPLEMENTS IDisposable
    PRIVATE INITONLY _resource := SqlTemporaryStorage.NewResource() AS SqlTemporaryResource
    PRIVATE INITONLY _bits AS System.Collections.BitArray
    PRIVATE INITONLY _records AS HashSet<LONG>
    PRIVATE INITONLY _index AS SqlHashIndex
    PRIVATE _key AS USUAL[]

    INTERNAL CONSTRUCTOR(count := -1 AS INT, records := NULL AS IList<LONG>)
        VAR storage := SELF:_resource
        IF count >= 0 .AND. (storage == NULL .OR. storage:Reserve((count >> 3) + 32))
            SELF:_bits := System.Collections.BitArray{count}
        ELSEIF storage == NULL
            SELF:_records := IIF(records == NULL, HashSet<LONG>{}, HashSet<LONG>{records})
        ELSE
            SELF:_index := SqlHashIndex{}
            SELF:_key := USUAL[]{1}
            IF records != NULL
                FOREACH VAR record IN records
                    SELF:Add(record)
                NEXT
            ENDIF
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:_index?:Discard()
        SELF:_resource?:Dispose()
        RETURN

    INTERNAL METHOD Add(record AS LONG) AS VOID
        IF SELF:_bits != NULL
            SELF:_bits[record] := TRUE
        ELSEIF SELF:_records != NULL
            SELF:_records:Add(record)
        ELSE
            SELF:_key[1] := record
            IF SELF:_index:Add(SELF:_key)
                SELF:_key := USUAL[]{1}
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD Contains(record AS LONG) AS LOGIC
        IF SELF:_bits != NULL
            RETURN SELF:_bits[record]
        ELSEIF SELF:_records != NULL
            RETURN SELF:_records:Contains(record)
        ENDIF
        SELF:_key[1] := record
        RETURN SELF:_index:Contains(SELF:_key)
END CLASS
END NAMESPACE
