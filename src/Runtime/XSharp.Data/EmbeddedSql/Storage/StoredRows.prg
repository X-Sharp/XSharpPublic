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
INTERNAL ABSTRACT CLASS SqlStoredRows<T> IMPLEMENTS IReadOnlyList<T>
    PROTECTED _storage := SqlTemporaryStorage.HashStorage AS SqlTemporaryStorage
    PROTECTED _rows := List<T>{} AS List<T>
    PRIVATE _bytes AS INT64
    PRIVATE _directory AS SqlSpillFile
    PRIVATE _data AS SqlSpillFile
    PRIVATE _count AS INT
    PRIVATE _capacity AS INT
    PROTECTED ABSTRACT METHOD Encode(item AS T) AS USUAL[]
    PROTECTED ABSTRACT METHOD Decode(values AS USUAL[]) AS T

    PUBLIC PROPERTY Count AS INT GET SELF:_rows?:Count ?? SELF:_count
    INTERNAL PROPERTY Spilled AS LOGIC GET SELF:_rows == NULL

    PUBLIC METHOD Add(item AS T) AS VOID
        IF SELF:_storage != NULL
            VAR values := SELF:Encode(item)
            IF SELF:_rows != NULL
                VAR bytes := 48L + 24L * values:Length + SqlTemporaryRecordCodec.Size(values)
                IF !SqlTemporaryRecordCodec.Supported(values)
                    SELF:_storage := NULL
                ELSEIF SELF:_storage:Reserve(bytes)
                    SELF:_bytes += bytes
                ELSE
                    SELF:Spill(values)
                    IF SELF:Spilled
                        RETURN
                    ENDIF
                ENDIF
            ENDIF
            IF SELF:_rows == NULL
                SELF:Write(SELF:_count, values)
                SELF:_count++
                RETURN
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
            SELF:_storage := NULL
            Interlocked.Increment(REF SqlOptimizationDiagnostics.HashFallbacks)
            RETURN
        END TRY
        SELF:_rows := NULL
        SELF:_storage:Memory += SELF:_bytes
        Interlocked.Increment(REF SqlOptimizationDiagnostics.HashRowSpills)
        RETURN

    PRIVATE METHOD Write(index AS INT, values AS USUAL[]) AS VOID
        VAR bytes := SqlTemporaryRecordCodec.Size(values)
        VAR slot := 1 + (INT64)index * 16
        LOCAL offset := 0 AS INT64
        IF index < SELF:_count
            VAR input := SELF:_directory:Reader(slot, 16)
            VAR previous := input:ReadInt64()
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
        SqlTemporaryRecordCodec.Write(SELF:_data:Writer(offset, bytes), values, values:Length)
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
            RETURN SELF:Decode(SqlTemporaryRecordCodec.ReadRow(SELF:_data:Reader(offset, input:ReadInt64())))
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

    INTERNAL METHOD Deduplicate(seen AS SqlKeySet, key AS Func<T,USUAL[]>) AS VOID
        // A preceding UNION boundary may have already marked a unique prefix.
        VAR write := seen:Count
        FOR VAR i := write TO SELF:Count - 1
            VAR row := SELF[i]
            IF seen:Add(key(row))
                IF write != i
                    SELF[write] := row
                ENDIF
                write++
            ENDIF
        NEXT
        SELF:Truncate(write)
        RETURN

    PUBLIC METHOD Clear() AS VOID
        SELF:Truncate(0)
        RETURN

    // Stable merge of directory entries. Payloads never move or need to fit
    // in a sort run. Only two decoded rows are live during each comparison.
    INTERNAL METHOD Sort(compare AS Comparison<T>) AS VOID
        IF SELF:_rows != NULL
            SELF:_rows:Sort(compare)
            RETURN
        ENDIF
        VAR target := SqlSpillFile{SELF:_storage}
        target:Allocate((INT64)SELF:_capacity * 16)
        LOCAL width := 1 AS INT64
        DO WHILE width < SELF:_count
            VAR start := 0
            DO WHILE start < SELF:_count
                VAR middle := (INT)Math.Min(start + width, (INT64)SELF:_count)
                VAR finish := (INT)Math.Min(middle + width, (INT64)SELF:_count)
                VAR left := start
                VAR right := middle
                DO WHILE start < finish
                    VAR takeLeft := right == finish .OR. (left < middle .AND. compare(SELF[left], SELF[right]) <= 0)
                    VAR index := IIF(takeLeft, left++, right++)
                    VAR input := SELF:_directory:Reader(1 + (INT64)index * 16, 16)
                    VAR output := target:Writer(1 + (INT64)start * 16, 16)
                    output:Write(input:ReadInt64())
                    output:Write(input:ReadInt64())
                    start++
                ENDDO
            ENDDO
            VAR previous := SELF:_directory
            SELF:_directory := target
            target := previous
            width *= 2
        ENDDO
        target:Dispose()
        RETURN

    INTERNAL METHOD Truncate(count AS INT) AS VOID
        IF SELF:_rows != NULL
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

INTERNAL SEALED CLASS SqlValueRows INHERIT SqlStoredRows<USUAL[]>
    PROTECTED OVERRIDE METHOD Encode(item AS USUAL[]) AS USUAL[]
        RETURN item
    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS USUAL[]
        RETURN values
END CLASS

INTERNAL SEALED CLASS SqlTupleRows INHERIT SqlStoredRows<LONG[]>
    PROTECTED OVERRIDE METHOD Encode(item AS LONG[]) AS USUAL[]
        VAR values := USUAL[]{item:Length}
        FOR VAR i := 1 TO item:Length
            values[i] := item[i]
        NEXT
        RETURN values

    PROTECTED OVERRIDE METHOD Decode(values AS USUAL[]) AS LONG[]
        VAR item := LONG[]{values:Length}
        FOR VAR i := 1 TO item:Length
            item[i] := (LONG)values[i]
        NEXT
        RETURN item
END CLASS
END NAMESPACE
