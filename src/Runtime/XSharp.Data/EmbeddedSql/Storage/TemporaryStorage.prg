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
    INTERNAL Memory := RuntimeState.SqlTemporaryIndexMemoryLimit AS INT64
    [ThreadStatic];
    INTERNAL STATIC Fault AS Action<STRING>
    INTERNAL Consumed AS LOGIC
    INTERNAL Disk := RuntimeState.SqlTemporaryIndexDiskLimit AS INT64

    INTERNAL STATIC PROPERTY HashStorage AS SqlTemporaryStorage GET IIF(Current != NULL .AND. ;
        RuntimeState.SqlOptimizeTemporaryDiskIndexes .AND. RuntimeState.SqlTemporaryIndexMemoryLimit > 0 .AND. ;
        RuntimeState.Optimize .AND. ;
        EmbeddedSqlRuntimeOptions.OptimizationsEnabled(), Current, NULL)

    INTERNAL METHOD Reserve(bytes AS INT64) AS LOGIC
        IF bytes > SELF:Memory
            RETURN FALSE
        ENDIF
        SELF:Memory -= bytes
        SqlOptimizationDiagnostics.TemporaryPeakMemory := Math.Max(SqlOptimizationDiagnostics.TemporaryPeakMemory, ;
            RuntimeState.SqlTemporaryIndexMemoryLimit - SELF:Memory)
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
        IF bytes > SELF:Disk
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
            RETURN NULL
        ENDIF
        SELF:_files ??= List<SqlTemporaryFile>{}
        Fault?:Invoke("create")
        VAR result := SqlTemporaryFile{bytes}
        SELF:_files:Add(result)
        SELF:ChargeDisk(bytes)
        RETURN result

    INTERNAL METHOD ChargeDisk(bytes AS INT64) AS VOID
        SELF:Disk -= bytes
        SqlOptimizationDiagnostics.TemporaryPeakDisk := Math.Max(SqlOptimizationDiagnostics.TemporaryPeakDisk, ;
            RuntimeState.SqlTemporaryIndexDiskLimit - SELF:Disk)
        RETURN

    INTERNAL METHOD Release(scratch AS SqlTemporaryFile) AS VOID
        scratch:Stream:Dispose()
        SELF:_files:Remove(scratch)
        SELF:Disk += scratch:Bytes
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        Current := SELF:_previous
        IF SELF:_files != NULL
            LOCAL failures := NULL AS List<Exception>
            FOREACH VAR scratch IN SELF:_files
                TRY
                    scratch:Stream:Dispose()
                    Fault?:Invoke("close")
                CATCH failure AS Exception
                    SqlCleanup.RecordFailure(REF failures, failure)
                END TRY
            NEXT
            SqlCleanup.ThrowFailures(failures, NULL)
        ENDIF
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
