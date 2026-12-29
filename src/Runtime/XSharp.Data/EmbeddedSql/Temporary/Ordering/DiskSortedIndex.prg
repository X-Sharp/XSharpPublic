//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Threading

BEGIN NAMESPACE XSharp.Data.Sql

// Immutable variable-length blocks, addressed by sorted ordinal. Binary
// searches narrow a half-open interval, including across block boundaries.
INTERNAL SEALED CLASS SqlDiskSortedIndex INHERIT SqlSortedIndex
    INTERNAL OVERRIDE PROPERTY IsDisk AS LOGIC GET TRUE
    PRIVATE _reader AS BinaryReader
    PRIVATE _offsets AS INT64[]
    PRIVATE _first AS USUAL[]
    PRIVATE _slots AS INT[]
    PRIVATE _order AS INT[]
    PRIVATE _keys AS USUAL[][]
    PRIVATE _block := -1 AS INT

    INTERNAL CONSTRUCTOR(rules AS SqlSortKeys, count AS INT)
        SUPER(rules, count)
        RETURN

    INTERNAL METHOD TryMaterialize(storage AS SqlTemporaryResource, sorter AS SqlExternalSorter, largest AS INT64, workspace AS INT64) AS LOGIC
        TRY
            RETURN SELF:Materialize(storage, sorter, largest, workspace)
        CATCH failure AS Exception WHEN SqlExternalSorter.CanDiscard(failure)
            RETURN FALSE
        END TRY

    PRIVATE METHOD Materialize(storage AS SqlTemporaryResource, sorter AS SqlExternalSorter, largest AS INT64, workspace AS INT64) AS LOGIC
        VAR stride := (INT)Math.Min((INT64)128, workspace / (4 * largest))
        IF stride == 0
            RETURN FALSE
        ENDIF
        VAR blocks := (SELF:Count - 1) / stride + 1
        SELF:Bytes := (INT64)blocks * 8 + (stride + 1) * largest + 2048
        IF SELF:Bytes > workspace .OR. !sorter:PrepareMerge()
            RETURN FALSE
        ENDIF
        VAR scratch := storage:CreateFile(sorter:Bytes)
        IF scratch == NULL
            RETURN FALSE
        ENDIF
        TRY
            SELF:_offsets := INT64[]{blocks}
            // Cache leading separators when affordable. Wide keys can always
            // use the offset directory alone.
            IF !SELF:Rules:Ordered .AND. (INT64)blocks * largest <= workspace - SELF:Bytes
                SELF:_first := USUAL[]{blocks}
                SELF:Bytes += (INT64)blocks * largest
            ENDIF
            // A compact permutation avoids decoding keys again to collect a range.
            IF (INT64)4 * SELF:Count <= workspace - SELF:Bytes
                SELF:_order := INT[]{SELF:Count}
                SELF:Bytes += (INT64)4 * SELF:Count
            ENDIF
            VAR output := BinaryWriter{scratch:Stream}
            VAR written := 0
            sorter:ReadOrdered({ keys, slot =>
                IF written % stride == 0
                    VAR block := written / stride + 1
                    SELF:_offsets[block] := scratch:Stream:Position
                    IF SELF:_first != NULL
                        SELF:_first[block] := keys[1]
                    ENDIF
                ENDIF
                SqlTemporaryRecordCodec.Write(output, keys, slot)
                written++
                IF SELF:_order != NULL
                    SELF:_order[written] := slot
                ENDIF
            })
            output:Flush()
            SqlOptimizationDiagnostics.RecordWrite(scratch:Bytes)
            SELF:_slots := INT[]{stride}
            SELF:_keys := USUAL[][]{stride}
            FOR VAR i := 1 TO stride
                SELF:_keys[i] := USUAL[]{SELF:Rules:Width}
            NEXT
            SELF:_reader := BinaryReader{scratch:Stream}
            RETURN TRUE
        FINALLY
            IF SELF:_reader == NULL
                storage:Release(scratch)
            ENDIF
        END TRY

    PRIVATE METHOD Load(ordinal AS INT) AS INT
        VAR stride := SELF:_slots:Length
        VAR block := (ordinal - 1) / stride
        IF block != SELF:_block
            SqlTemporaryStorage.Fault?:Invoke("read")
            VAR offset := SELF:_offsets[block + 1]
            SELF:_reader:BaseStream:Position := offset
            FOR VAR i := 1 TO Math.Min(stride, SELF:Count - block * stride)
                SELF:_slots[i] := SqlTemporaryRecordCodec.Read(SELF:_reader, SELF:_keys[i])
            NEXT
            SqlOptimizationDiagnostics.RecordRead(SELF:_reader:BaseStream:Position - offset)
            SELF:_block := block
        ENDIF
        RETURN ordinal - block * stride

    INTERNAL OVERRIDE METHOD SlotAt(ordinal AS INT) AS INT
        RETURN IIF(SELF:_order == NULL, SELF:_slots[SELF:Load(ordinal)], SELF:_order[ordinal])

    INTERNAL OVERRIDE METHOD TopWithTies(limit AS INT) AS INT
        IF limit > 0 .AND. limit < SELF:Count
            VAR last := (USUAL[])SELF:_keys[SELF:Load(limit)]:Clone()
            DO WHILE limit < SELF:Count .AND. SELF:Rules:CompareKeys(last, SELF:_keys[SELF:Load(limit + 1)]) == 0
                limit++
            ENDDO
        ENDIF
        RETURN limit

    INTERNAL OVERRIDE METHOD Boundary(column AS INT, val AS USUAL, after AS LOGIC, lo AS INT, hi AS INT) AS INT
        Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskProbes)
        IF column == 1 .AND. SELF:_first != NULL .AND. lo < hi
            VAR stride := SELF:_slots:Length
            VAR first := (lo - 1) / stride + 1
            VAR last := (hi - 2) / stride + 1
            DO WHILE first <= last
                VAR block := first + ((last - first) >> 1)
                VAR cmp := SELF:Rules:CompareValue(SELF:_first[block], val)
                IF cmp < 0 .OR. (after .AND. cmp == 0)
                    first := block + 1
                ELSE
                    last := block - 1
                ENDIF
            ENDDO
            // The preceding block can contain the first qualifying row.
            lo := Math.Max(lo, (first - 2) * stride + 1)
            hi := (INT)Math.Min((INT64)hi, (INT64)(first - 1) * stride + 1)
        ENDIF
        DO WHILE lo < hi
            VAR mid := lo + ((hi - lo) >> 1)
            VAR cmp := SELF:Rules:CompareValue(SELF:_keys[SELF:Load(mid)][column], val)
            IF cmp < 0 .OR. (after .AND. cmp == 0)
                lo := mid + 1
            ELSE
                hi := mid
            ENDIF
        ENDDO
        RETURN lo
END CLASS
END NAMESPACE
