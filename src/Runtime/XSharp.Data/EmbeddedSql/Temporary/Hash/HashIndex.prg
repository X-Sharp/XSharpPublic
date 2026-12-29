//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Threading

BEGIN NAMESPACE XSharp.Data.Sql

// Keys are borrowed for probes and owned on insertion. First is an ordinal,
// so only Matches distinguishes an empty bucket from a match at position zero.
INTERNAL SEALED CLASS SqlHashIndex
    PRIVATE _entries AS Dictionary<USUAL[],SqlHashEntry>
    PRIVATE INITONLY _parts AS SqlHashPartition[]
    PRIVATE INITONLY _comparer AS SqlEqualityKeyComparer
    PRIVATE INITONLY _storage AS SqlTemporaryStorage
    PRIVATE INITONLY _optional AS LOGIC
    PRIVATE _count AS INT
    PRIVATE _single AS List<LONG>

    INTERNAL CONSTRUCTOR(comparer := NULL AS SqlEqualityKeyComparer, optionalBuild := FALSE AS LOGIC)
        SELF:_comparer := comparer ?? SqlEqualityKeyComparer{}
        IF SqlTemporaryStorage.SpillEnabled
            SELF:_storage := SqlTemporaryStorage.Current
            SELF:_optional := optionalBuild
            SELF:_parts := SqlHashPartition[]{8}
        ELSE
            SELF:_entries := Dictionary<USUAL[],SqlHashEntry>{SELF:_comparer}
        ENDIF
        RETURN

    INTERNAL PROPERTY Count AS INT GET SELF:_entries?:Count ?? SELF:_count
    INTERNAL PROPERTY Keys AS IEnumerable<USUAL[]> GET IIF(SELF:_entries != NULL, ;
        (IEnumerable<USUAL[]>)SELF:_entries:Keys, SELF:_parts:Where({ part => part != NULL }):SelectMany({ part => part:Keys }))

    INTERNAL METHOD Find(key AS USUAL[], append := FALSE AS LOGIC) AS SqlHashEntry
        IF SELF:_entries == NULL
            VAR hash := SELF:_comparer:GetHashCode(key)
            RETURN SELF:_parts[(hash & 7) + 1]?:Lookup(key, hash, FALSE, append, OUT VAR _)
        ENDIF
        SELF:_entries:TryGetValue(key, OUT VAR entry)
        RETURN entry

    INTERNAL METHOD GetOrAdd(key AS USUAL[], added OUT LOGIC, append := FALSE AS LOGIC) AS SqlHashEntry
        IF SELF:_entries == NULL
            VAR hash := SELF:_comparer:GetHashCode(key)
            VAR slot := (hash & 7) + 1
            SELF:_parts[slot] ??= SqlHashPartition{SELF:_storage, SELF:_comparer, SELF:_optional}
            VAR bucket := SELF:_parts[slot]:Lookup(key, hash, TRUE, append, OUT added)
            IF added
                SELF:_count++
            ENDIF
            RETURN bucket
        ENDIF
        added := !SELF:_entries:TryGetValue(key, OUT VAR entry)
        IF added
            entry := SqlHashEntry{}
            SELF:_entries:Add(key, entry)
        ENDIF
        RETURN entry

    INTERNAL METHOD Add(key AS USUAL[]) AS LOGIC
        SELF:GetOrAdd(key, OUT VAR added)
        RETURN added

    INTERNAL METHOD Contains(key AS USUAL[]) AS LOGIC
        RETURN SELF:Find(key) != NULL

    INTERNAL METHOD Discard() AS VOID
        IF SELF:_parts != NULL
            FOREACH VAR part IN SELF:_parts
                part?:Discard()
            NEXT
        ENDIF
        RETURN

    // A probe borrows its matches until the next probe on this index.
    INTERNAL METHOD FindMatches(key AS USUAL[]) AS IReadOnlyList<LONG>
        SELF:_single ??= List<LONG>{1}
        SELF:_single:Clear()
        VAR bucket := IIF(key == NULL, NULL, SELF:Find(key))
        IF bucket == NULL .OR. bucket:Matches == 0
            RETURN SELF:_single
        ENDIF
        RETURN bucket:GetRows(SELF:_single)

    INTERNAL METHOD TryIntersectKeys(later AS SqlHashIndex) AS LOGIC
        // The planner limits the later side to 64 keys. Publish the compact
        // lookup only after all probes succeed. The partitions still own any files.
        VAR common := Dictionary<USUAL[],SqlHashEntry>{later:Count, SELF:_comparer}
        FOREACH VAR key IN later:Keys
            VAR entry := SELF:Find(key)
            IF entry != NULL
                common:Add(key, entry)
            ENDIF
        NEXT
        SELF:_entries := common
        IF SELF:_parts != NULL
            FOREACH VAR part IN SELF:_parts
                IF part != NULL
                    part:Entries := NULL
                ENDIF
            NEXT
        ENDIF
        RETURN TRUE
END CLASS

// Migrate one partition at a time. Publish only after all of its entries
// have been copied. Stateful operators keep an intact partition on failure.
INTERNAL SEALED CLASS SqlHashPartition
    INTERNAL Entries AS Dictionary<USUAL[],SqlHashEntry>
    INTERNAL Disk AS SqlDiskHash
    INTERNAL PROPERTY Keys AS IEnumerable<USUAL[]> GET IIF(SELF:Disk == NULL, ;
        (IEnumerable<USUAL[]>)SELF:Entries:Keys, SELF:Disk:Keys())
    PRIVATE INITONLY _storage AS SqlTemporaryResource
    PRIVATE INITONLY _comparer AS SqlEqualityKeyComparer
    PRIVATE INITONLY _optional AS LOGIC
    PRIVATE _resident AS LOGIC

    INTERNAL CONSTRUCTOR(storage AS SqlTemporaryStorage, comparer AS SqlEqualityKeyComparer, optionalBuild AS LOGIC)
        SELF:_storage := SqlTemporaryResource{storage}
        SELF:_comparer := comparer
        SELF:_optional := optionalBuild
        SELF:Entries := Dictionary<USUAL[],SqlHashEntry>{comparer}
        RETURN

    INTERNAL METHOD Discard() AS VOID
        SELF:_storage:Dispose()
        SELF:Entries := NULL
        SELF:Disk := NULL
        RETURN

    INTERNAL METHOD Lookup(key AS USUAL[], hash AS INT, create AS LOGIC, append AS LOGIC, added OUT LOGIC) AS SqlHashEntry
        added := FALSE
        IF SELF:Disk == NULL
            SELF:Entries:TryGetValue(key, OUT VAR entry)
            IF (entry == NULL .AND. !create) .OR. (entry != NULL .AND. (!append .OR. entry:Matches == 0))
                RETURN entry
            ENDIF
            IF !SELF:_resident
                VAR size := IIF(entry == NULL, SqlTemporaryRecordCodec.ValueBytes(key), 0L)
                VAR bytes := IIF(entry == NULL, 140L + size, IIF(entry:Matches == 1, 80L, 8L))
                IF size < 0
                    SELF:_resident := TRUE
                ELSEIF !SELF:_storage:Reserve(bytes)
                    VAR result := SELF:Spill(key, hash, create, OUT added)
                    IF result != NULL
                        RETURN result
                    ENDIF
                ENDIF
            ENDIF
            IF entry == NULL
                added := TRUE
                entry := SqlHashEntry{}
                SELF:Entries:Add(key, entry)
            ENDIF
            RETURN entry
        ENDIF
        TRY
            RETURN SELF:Disk:Find(key, hash, create, OUT added)
        CATCH failure AS Exception WHEN failure IS IOException .OR. failure IS UnauthorizedAccessException
            THROW SqlSpillException{"SQL hash access failed", failure}
        END TRY

    PRIVATE METHOD Spill(key AS USUAL[], hash AS INT, create AS LOGIC, added OUT LOGIC) AS SqlHashEntry
        LOCAL result := NULL AS SqlHashEntry
        added := FALSE
        LOCAL disk := NULL AS SqlDiskHash
        TRY
            disk := SqlDiskHash{SELF:_storage, SELF:_comparer}
            FOREACH VAR pair IN SELF:Entries
                VAR target := (SqlDiskHashEntry)disk:Find(pair:Key, SELF:_comparer:GetHashCode(pair:Key), TRUE, OUT VAR _)
                VAR source := pair:Value
                IF source:Rows == NULL
                    target:First := source:First
                    target:Matches := source:Matches
                    target:Store()
                ELSE
                    FOREACH VAR row IN source:Rows
                        target:Append(row, FALSE)
                    NEXT
                ENDIF
            NEXT
            result := disk:Find(key, hash, create, OUT added)
        CATCH failure AS Exception WHEN failure IS IOException .OR. failure IS UnauthorizedAccessException
            disk?:File:Dispose()
            IF SELF:_optional
                THROW SqlSpillException{"SQL hash build failed", failure}
            ENDIF
            Interlocked.Increment(REF SqlOptimizationDiagnostics.HashFallbacks)
            SELF:_resident := TRUE
            RETURN NULL
        END TRY
        SELF:Disk := disk
        SELF:Entries := NULL
        SELF:_storage:Resize(0)
        Interlocked.Increment(REF SqlOptimizationDiagnostics.HashPartitionSpills)
        RETURN result
END CLASS
END NAMESPACE
