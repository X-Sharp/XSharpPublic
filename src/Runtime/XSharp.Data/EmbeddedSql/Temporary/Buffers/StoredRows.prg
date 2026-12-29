//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Threading

BEGIN NAMESPACE XSharp.Data.Sql

// The ordinal directory is itself on disk. A growing record can move without
// changing references held by a hash, a sort run or a deferred DML operation.
INTERNAL ABSTRACT PARTIAL CLASS SqlStoredRows<T> IMPLEMENTS IReadOnlyList<T>, IDisposable
    PRIVATE _storage := SqlTemporaryStorage.NewResource() AS SqlTemporaryResource
    PRIVATE _rows := List<T>{} AS List<T>
    PRIVATE _directory AS SqlSpillFile
    PRIVATE _data AS SqlSpillFile
    PRIVATE _resident AS LOGIC
    PRIVATE _count AS INT
    PRIVATE _capacity AS INT
    PROTECTED ABSTRACT METHOD Encode(item AS T) AS USUAL[]
    PROTECTED ABSTRACT METHOD Decode(values AS USUAL[]) AS T

    PUBLIC PROPERTY Count AS INT GET SELF:_rows?:Count ?? SELF:_count

    PROTECTED METHOD KeepInMemory() AS VOID
        SELF:_storage := NULL
        RETURN

    INTERNAL PROPERTY Capacity AS INT
        SET
            IF SELF:_storage == NULL
                SELF:_rows:Capacity := value
            ENDIF
        END SET
    END PROPERTY

    PUBLIC METHOD Dispose() AS VOID
        IF SELF:_storage != NULL
            SELF:_storage:Dispose()
            SELF:_rows := NULL
            SELF:_directory := NULL
            SELF:_data := NULL
        ENDIF
        RETURN

    // Includes typed value slots and their variable data. Specialized buffers
    // can size the native row directly and encode only when writing to disk.
    PROTECTED VIRTUAL METHOD Estimate(item AS T) AS INT64
        RETURN SqlTemporaryRecordCodec.ValueBytes(SELF:Encode(item))

    PUBLIC METHOD Add(item AS T) AS VOID
        IF SELF:_storage != NULL .AND. !SELF:_resident
            IF SELF:_rows == NULL
                SELF:Write(SELF:_count, SELF:Encode(item))
                SELF:_count++
                RETURN
            ENDIF
            VAR bytes := SELF:Estimate(item)
            IF bytes < 0
                SELF:_resident := TRUE
            ELSEIF !SELF:_storage:Reserve(52L + bytes)
                SELF:Spill(SELF:Encode(item))
                IF SELF:_rows == NULL
                    RETURN
                ENDIF
            ENDIF
        ENDIF
        SELF:_rows:Add(item)
        RETURN

    PRIVATE METHOD Spill(values AS USUAL[]) AS VOID
        TRY
            SELF:_directory := SqlSpillFile{SELF:_storage}
            SELF:_data := SqlSpillFile{SELF:_storage}
            FOREACH VAR item IN SELF:_rows
                SELF:Write(SELF:_count, SELF:Encode(item))
                SELF:_count++
            NEXT
            SELF:Write(SELF:_count, values)
            SELF:_count++
        CATCH failure AS Exception WHEN failure IS IOException .OR. failure IS UnauthorizedAccessException
            SELF:_directory?:Dispose()
            SELF:_data?:Dispose()
            SELF:_resident := TRUE
            Interlocked.Increment(REF SqlOptimizationDiagnostics.HashFallbacks)
            RETURN
        END TRY
        SELF:_rows := NULL
        SELF:_storage:Resize(0)
        Interlocked.Increment(REF SqlOptimizationDiagnostics.HashRowSpills)
        RETURN

    PRIVATE METHOD Write(index AS INT, values AS USUAL[]) AS VOID
        VAR length := SqlTemporaryRecordCodec.Size(values)
        VAR bytes := Math.Max((INT64)4, length)
        VAR slot := 1 + (INT64)index * 16
        LOCAL offset := 0 AS INT64
        IF index < SELF:_count
            VAR input := SELF:_directory:Reader(slot, 16)
            VAR previous := input:ReadInt64()
            SELF:_data:Forget(previous)
            IF input:ReadInt64() >= bytes
                offset := previous
            ENDIF
        ELSEIF index == SELF:_capacity
            SELF:_directory:Allocate(16)
            SELF:_capacity++
        ENDIF
        IF offset == 0
            offset := SELF:_data:Allocate(bytes)
            VAR output := SELF:_directory:Writer(slot, 16)
            output:Write(offset)
            output:Write(bytes)
        ENDIF
        SELF:_data:WriteRow(SELF:_data:Writer(offset, bytes), values, length)
        RETURN

    PUBLIC PROPERTY SELF[index AS INT] AS T
        GET
            IF SELF:_rows != NULL
                RETURN SELF:_rows[index]
            ENDIF
            IF index < 0 .OR. index >= SELF:_count
                THROW ArgumentOutOfRangeException{}
            ENDIF
            VAR input := SELF:_directory:Reader(1 + (INT64)index * 16, 16)
            VAR offset := input:ReadInt64()
            RETURN SELF:Decode(SELF:_data:ReadRow(SELF:_data:Reader(offset, input:ReadInt64())))
        END GET
        SET
            IF SELF:_rows != NULL
                SELF:_rows[index] := value
            ELSEIF index >= 0 .AND. index < SELF:_count
                SELF:Write(index, SELF:Encode(value))
            ELSE
                THROW ArgumentOutOfRangeException{}
            ENDIF
        END SET
    END PROPERTY

    // A row returned from disk is a copy. Resident reference types already
    // reflect in-place edits. Use the indexer for replacement in either mode.
    INTERNAL METHOD Save(index AS INT, item AS T) AS VOID
        IF SELF:_rows == NULL
            SELF[index] := item
        ENDIF
        RETURN

    INTERNAL METHOD Take(index AS INT) AS T
        VAR row := SELF[index]
        IF SELF:_rows != NULL
            SELF:_rows[index] := DEFAULT(T)
        ENDIF
        RETURN row

    PUBLIC METHOD Clear() AS VOID
        SELF:_storage?:Dispose()
        SELF:_rows ??= List<T>{}
        SELF:_rows:Clear()
        SELF:_count := 0
        SELF:_capacity := 0
        SELF:_directory := NULL
        SELF:_data := NULL
        SELF:_resident := FALSE
        RETURN

    INTERNAL METHOD Truncate(count AS INT) AS VOID
        IF count == 0
            SELF:Clear()
        ELSEIF SELF:_rows != NULL
            SELF:_rows:RemoveRange(count, SELF:_rows:Count - count)
        ELSE
            SELF:_count := count
        ENDIF
        RETURN

    PUBLIC METHOD GetEnumerator() AS IEnumerator<T>
        IF SELF:_rows != NULL
            RETURN SELF:_rows:GetEnumerator()
        ENDIF
        RETURN Enumerable.Range(0, SELF:_count):Select({ i => SELF[i] }):GetEnumerator()

    METHOD IEnumerable.GetEnumerator() AS IEnumerator
        RETURN SELF:GetEnumerator()
END CLASS
END NAMESPACE
