//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.Data.Query

BEGIN NAMESPACE XSharp.Data.Sql

// Nested SQL operators share the statement budget. A reentrant command owns
// a separate scope even when it runs on the same thread and data session.
INTERNAL SEALED CLASS SqlTemporaryStorage IMPLEMENTS IDisposable
    [ThreadStatic];
    INTERNAL STATIC Current AS SqlTemporaryStorage
    PRIVATE _previous AS SqlTemporaryStorage
    PRIVATE _files AS List<SqlTemporaryFile>
    PRIVATE INITONLY _memoryLimit := RuntimeState.SqlTemporaryIndexMemoryLimit AS INT64
    PRIVATE INITONLY _diskLimit := RuntimeState.SqlTemporaryIndexDiskLimit AS INT64
    PRIVATE _memory AS INT64
    PRIVATE _disk AS INT64
    PRIVATE _disposed AS LOGIC
    PRIVATE _failures AS List<Exception>
    INTERNAL PROPERTY Memory AS INT64 GET SELF:_memoryLimit - SELF:_memory
    INTERNAL PROPERTY Disk AS INT64 GET SELF:_diskLimit - SELF:_disk
    [ThreadStatic];
    INTERNAL STATIC Fault AS Action<STRING>

    INTERNAL STATIC PROPERTY SpillEnabled AS LOGIC GET Current != NULL .AND. ;
        RuntimeState.SqlOptimizeTemporaryDiskIndexes .AND. RuntimeState.SqlTemporaryIndexMemoryLimit > 0 .AND. ;
        RuntimeState.Optimize .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled()

    INTERNAL STATIC METHOD NewResource() AS SqlTemporaryResource
        RETURN IIF(SpillEnabled, SqlTemporaryResource{Current}, NULL)

    INTERNAL METHOD Resize(previous AS INT64, bytes AS INT64) AS LOGIC
        IF bytes < 0 .OR. bytes - previous > SELF:Memory
            RETURN FALSE
        ENDIF
        SELF:_memory += bytes - previous
        SqlOptimizationDiagnostics.TemporaryPeakMemory := Math.Max(SqlOptimizationDiagnostics.TemporaryPeakMemory, SELF:_memory)
        RETURN TRUE

    INTERNAL STATIC METHOD BeginStatement(nested := FALSE AS LOGIC) AS SqlTemporaryStorage
        IF (nested .AND. Current != NULL) .OR. (Current == NULL .AND. ;
            !RuntimeState.SqlOptimizeTemporaryIndexes .AND. !RuntimeState.SqlOptimizeTemporaryDiskIndexes)
            RETURN NULL
        ENDIF
        SqlOptimizationDiagnostics.TemporaryPeakMemory := 0
        SqlOptimizationDiagnostics.TemporaryPeakDisk := 0
        Current := SqlTemporaryStorage{}{_previous := Current}
        RETURN Current

    INTERNAL METHOD CreateFile(bytes AS INT64) AS SqlTemporaryFile
        IF bytes < 0 .OR. bytes > SELF:Disk
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
            RETURN NULL
        ENDIF
        SELF:_files ??= List<SqlTemporaryFile>{}
        Fault?:Invoke("create")
        VAR result := SqlTemporaryFile{bytes}
        SELF:_files:Add(result)
        SELF:ChargeDisk(bytes)
        RETURN result

    PRIVATE METHOD ChargeDisk(bytes AS INT64) AS VOID
        SELF:_disk += bytes
        SqlOptimizationDiagnostics.TemporaryPeakDisk := Math.Max(SqlOptimizationDiagnostics.TemporaryPeakDisk, SELF:_disk)
        RETURN

    INTERNAL METHOD Grow(scratch AS SqlTemporaryFile, bytes AS INT64) AS VOID
        IF bytes < 0 .OR. bytes > SELF:Disk
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
            THROW SqlSpillException{"SQL temporary disk budget exhausted"}
        ENDIF
        scratch:Stream:SetLength(scratch:Bytes + bytes)
        scratch:Bytes += bytes
        SELF:ChargeDisk(bytes)
        RETURN

    INTERNAL METHOD Release(scratch AS SqlTemporaryFile) AS VOID
        IF !SELF:_disposed .AND. SELF:_files:Remove(scratch)
            SELF:_disk -= scratch:Bytes
            SELF:Close(scratch)
        ENDIF
        RETURN

    PRIVATE METHOD Close(scratch AS SqlTemporaryFile) AS VOID
        TRY
            scratch:Stream:Dispose()
            Fault?:Invoke("close")
        CATCH failure AS Exception
            // Report cleanup failures alongside any execution error.
            SqlCleanup.RecordFailure(REF SELF:_failures, failure)
        END TRY
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        IF SELF:_disposed
            RETURN
        ENDIF
        SELF:_disposed := TRUE
        Current := SELF:_previous
        IF SELF:_files != NULL
            FOREACH VAR scratch IN SELF:_files
                SELF:Close(scratch)
            NEXT
            SELF:_files:Clear()
        ENDIF
        SqlCleanup.ThrowFailures(SELF:_failures, NULL)
        RETURN
END CLASS

INTERNAL SEALED CLASS SqlTemporaryFile
    INTERNAL INITONLY Stream AS FileStream
    INTERNAL Bytes AS INT64

    INTERNAL CONSTRUCTOR(bytes AS INT64)
        SELF:Bytes := bytes
        SELF:Stream := FileStream{SqlTemporaryNames.NewTemporaryPath("xsql", ".tmp"), ;
            FileMode.CreateNew, FileAccess.ReadWrite, FileShare.None, 1024, FileOptions.DeleteOnClose}
        RETURN
END CLASS
END NAMESPACE
