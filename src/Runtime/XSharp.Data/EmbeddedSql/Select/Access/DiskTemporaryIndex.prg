//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO

BEGIN NAMESPACE XSharp.Data.Sql

// Immutable variable-length blocks, addressed by sorted ordinal. Binary
// searches narrow a half-open interval, including across block boundaries.
INTERNAL SEALED CLASS SqlDiskTemporaryIndex INHERIT SqlTemporaryIndex
    PRIVATE _reader AS BinaryReader
    PRIVATE _offsets AS INT64[]
    PRIVATE _slots AS INT[]
    PRIVATE _keys AS USUAL[][]
    PRIVATE _block := -1 AS INT

    INTERNAL CONSTRUCTOR(source AS OBJECT, records AS IList<LONG>, keys AS STRING[], count AS INT, descending AS LOGIC[])
        SUPER(source, records, keys, count, descending)
        RETURN

    INTERNAL METHOD Materialize(storage AS SqlTemporaryStorage, sorter AS SqlExternalSorter, largest AS INT64, workspace AS INT64) AS LOGIC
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
            VAR output := BinaryWriter{scratch:Stream}
            VAR written := 0
            sorter:ReadOrdered({ keys, slot =>
                IF written % stride == 0
                    SELF:_offsets[written / stride + 1] := scratch:Stream:Position
                ENDIF
                SqlTemporaryRecordCodec.Write(output, keys, slot)
                written++
            })
            output:Flush()
            SqlOptimizationDiagnostics.TemporaryBytesWritten += scratch:Bytes
            SELF:_slots := INT[]{stride}
            SELF:_keys := USUAL[][]{stride}
            FOR VAR i := 1 TO stride
                SELF:_keys[i] := USUAL[]{SELF:Keys:Length}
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
            VAR offset := SELF:_offsets[block + 1]
            SELF:_reader:BaseStream:Position := offset
            FOR VAR i := 1 TO Math.Min(stride, SELF:Count - block * stride)
                SELF:_slots[i] := SqlTemporaryRecordCodec.Read(SELF:_reader, SELF:_keys[i])
            NEXT
            SqlOptimizationDiagnostics.TemporaryBytesRead += SELF:_reader:BaseStream:Position - offset
            SELF:_block := block
        ENDIF
        RETURN ordinal - block * stride

    INTERNAL OVERRIDE METHOD SlotAt(ordinal AS INT) AS INT
        RETURN SELF:_slots[SELF:Load(ordinal)]

    INTERNAL OVERRIDE METHOD TopWithTies(limit AS INT) AS INT
        IF limit > 0 .AND. limit < SELF:Count
            VAR last := (USUAL[])SELF:_keys[SELF:Load(limit)]:Clone()
            DO WHILE limit < SELF:Count .AND. CompareKeys(last, SELF:_keys[SELF:Load(limit + 1)], SELF:_descending) == 0
                limit++
            ENDDO
        ENDIF
        RETURN limit

    INTERNAL OVERRIDE METHOD Boundary(column AS INT, val AS USUAL, after AS LOGIC, lo AS INT, hi AS INT) AS INT
        DO WHILE lo < hi
            VAR mid := lo + ((hi - lo) >> 1)
            VAR cmp := CompareValue(SELF:_keys[SELF:Load(mid)][column], val)
            IF cmp < 0 .OR. (after .AND. cmp == 0)
                lo := mid + 1
            ELSE
                hi := mid
            ENDIF
        ENDDO
        RETURN lo
END CLASS
END NAMESPACE
