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

INTERNAL SEALED CLASS SqlSortedRun
    INTERNAL File AS SqlTemporaryFile
    INTERNAL Count AS INT
    INTERNAL Level AS INT
    INTERNAL Reader AS BinaryReader
    INTERNAL Keys AS USUAL[]
    INTERNAL Slot AS INT

    INTERNAL METHOD Advance() AS VOID
        SELF:Slot := SqlTemporaryRecordCodec.Read(SELF:Reader, SELF:Keys)
        SELF:Count--
        RETURN
END CLASS

// Merge four runs at a time. Compact equal levels during input so that even
// many small runs need only logarithmically many streams and descriptors.
INTERNAL SEALED CLASS SqlExternalSorter IMPLEMENTS IDisposable
    PRIVATE CONST FanIn := 4 AS INT
    PRIVATE _storage AS SqlTemporaryStorage
    PRIVATE _descending AS LOGIC[]
    PRIVATE _width AS INT
    PRIVATE _runs := List<SqlSortedRun>{} AS List<SqlSortedRun>
    PRIVATE _workspace AS INT64
    INTERNAL Bytes AS INT64

    INTERNAL CONSTRUCTOR(storage AS SqlTemporaryStorage, width AS INT, descending AS LOGIC[], workspace AS INT64)
        SELF:_storage := storage
        SELF:_width := width
        SELF:_descending := descending
        SELF:_workspace := workspace
        RETURN

    // Restrict recovery to private scratch I/O. Source positioning and key
    // evaluation run in the caller and must always propagate their errors.
    PRIVATE METHOD CanDiscard(failure AS Exception) AS LOGIC
        IF !SELF:_storage:Consumed .AND. (failure IS IOException .OR. failure IS UnauthorizedAccessException)
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskIoFallbacks)
            RETURN TRUE
        ENDIF
        RETURN FALSE

    INTERNAL METHOD Finish(index AS SqlDiskTemporaryIndex, largest AS INT64, workspace AS INT64) AS LOGIC
        TRY
            RETURN index:Materialize(SELF:_storage, SELF, largest, workspace)
        CATCH failure AS Exception WHEN SELF:CanDiscard(failure)
            RETURN FALSE
        END TRY

    INTERNAL METHOD AddRun(buffer AS SqlMemoryTemporaryIndex, used AS INT, offset AS INT, bytes AS INT64, largest AS INT64) AS LOGIC
        TRY
            RETURN SELF:WriteRun(buffer, used, offset, bytes, largest)
        CATCH failure AS Exception WHEN SELF:CanDiscard(failure)
            RETURN FALSE
        END TRY

    PRIVATE METHOD WriteRun(buffer AS SqlMemoryTemporaryIndex, used AS INT, offset AS INT, bytes AS INT64, largest AS INT64) AS LOGIC
        // Allow for open stream buffers, merge heads and one output writer.
        DO WHILE (SELF:_runs:Count + 2) * 2048 + (FanIn + 2) * largest > SELF:_workspace
            IF SELF:_runs:Count < FanIn .OR. !SELF:Compact(SELF:_runs:Count - FanIn)
                RETURN FALSE
            ENDIF
        ENDDO
        VAR scratch := SELF:_storage:CreateFile(bytes)
        IF scratch == NULL
            RETURN FALSE
        ENDIF
        SqlOptimizationDiagnostics.TemporaryPeakMemory := Math.Max(SqlOptimizationDiagnostics.TemporaryPeakMemory, ;
            RuntimeState.SqlTemporaryIndexMemoryLimit - SELF:_storage:Memory + buffer:Bytes + SELF:_workspace)
        SELF:_runs:Add(SqlSortedRun{}{File := scratch, Count := used})
        SELF:Bytes += bytes
        VAR output := BinaryWriter{scratch:Stream}
        SqlTemporaryStorage.Fault?:Invoke("write")
        VAR keys := USUAL[]{SELF:_width}
        FOR VAR i := 1 TO used
            VAR slot := buffer:SlotAt(i)
            buffer:TakeKeys(slot, keys)
            SqlTemporaryRecordCodec.Write(output, keys, offset + slot)
        NEXT
        output:Flush()
        Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporarySortedRuns)
        SqlOptimizationDiagnostics.TemporaryBytesWritten += bytes
        DO WHILE SELF:_runs:Count >= FanIn
            VAR start := SELF:_runs:Count - FanIn
            IF SELF:_runs[start]:Level != SELF:_runs[start + FanIn - 1]:Level
                EXIT
            ENDIF
            IF !SELF:Compact(start)
                RETURN FALSE
            ENDIF
        ENDDO
        RETURN TRUE

    PRIVATE METHOD Compact(start AS INT) AS LOGIC
        LOCAL bytes := 0 AS INT64
        VAR count := 0
        FOR VAR i := start TO SELF:_runs:Count - 1
            bytes += SELF:_runs[i]:File:Bytes
            count += SELF:_runs[i]:Count
        NEXT
        VAR scratch := SELF:_storage:CreateFile(bytes)
        IF scratch == NULL
            RETURN FALSE
        ENDIF
        VAR output := BinaryWriter{scratch:Stream}
        VAR level := SELF:_runs[start]:Level + 1
        TRY
            SELF:Merge(start, { keys, slot => SqlTemporaryRecordCodec.Write(output, keys, slot) })
            output:Flush()
        CATCH
            SELF:_storage:Release(scratch)
            THROW
        END TRY
        SELF:_runs:Add(SqlSortedRun{}{File := scratch, Count := count, Level := level})
        SqlOptimizationDiagnostics.TemporaryBytesWritten += bytes
        RETURN TRUE

    // Finish intermediate passes before reserving space for the final file.
    INTERNAL METHOD PrepareMerge() AS LOGIC
        DO WHILE SELF:_runs:Count > FanIn
            IF !SELF:Compact(SELF:_runs:Count - FanIn)
                RETURN FALSE
            ENDIF
        ENDDO
        RETURN TRUE

    // Consumers can process the final merge directly. Keys are valid only
    // during the callback, and the original slot breaks ties across runs.
    INTERNAL METHOD ReadOrdered(consume AS Action<USUAL[], INT>) AS VOID
        SELF:Merge(0, consume)
        RETURN

    PRIVATE METHOD Merge(start AS INT, consume AS Action<USUAL[], INT>) AS VOID
        SqlTemporaryStorage.Fault?:Invoke("merge")
        Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryMerges)
        FOR VAR i := start TO SELF:_runs:Count - 1
            VAR run := SELF:_runs[i]
            run:File:Stream:Position := 0
            run:Reader := BinaryReader{run:File:Stream}
            run:Keys := USUAL[]{SELF:_width}
            run:Advance()
            SqlOptimizationDiagnostics.TemporaryBytesRead += run:File:Bytes
        NEXT
        DO WHILE SELF:_runs:Count > start
            VAR first := start
            FOR VAR i := start + 1 TO SELF:_runs:Count - 1
                VAR a := SELF:_runs[i]
                VAR b := SELF:_runs[first]
                VAR cmp := SqlTemporaryIndex.CompareKeys(a:Keys, b:Keys, SELF:_descending)
                IF cmp < 0 .OR. (cmp == 0 .AND. a:Slot < b:Slot)
                    first := i
                ENDIF
            NEXT
            VAR best := SELF:_runs[first]
            consume(best:Keys, best:Slot)
            IF best:Count == 0
                SELF:_storage:Release(best:File)
                SELF:_runs:RemoveAt(first)
            ELSE
                best:Advance()
            ENDIF
        ENDDO
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        FOREACH VAR run IN SELF:_runs
            SELF:_storage:Release(run:File)
        NEXT
        RETURN
END CLASS
END NAMESPACE
