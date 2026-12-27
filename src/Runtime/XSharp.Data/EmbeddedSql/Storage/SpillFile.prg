//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.IO
USING System.Threading

BEGIN NAMESPACE XSharp.Data.Sql

// Only scratch failures can make a speculative build abandon its access path.
// Source, predicate and projection errors must always reach the caller.
INTERNAL SEALED CLASS SqlSpillException INHERIT IOException
    INTERNAL CONSTRUCTOR(reason AS STRING, cause := NULL AS Exception)
        SUPER(reason, cause)
        RETURN
END CLASS

// Grow in pages under the statement's disk reservation. FileStream supplies a
// bounded read/write buffer. Position zero is reserved for a missing link.
INTERNAL SEALED CLASS SqlSpillFile IMPLEMENTS IDisposable
    PRIVATE INITONLY _storage AS SqlTemporaryStorage
    PRIVATE INITONLY _file AS SqlTemporaryFile
    PRIVATE INITONLY _input AS BinaryReader
    PRIVATE INITONLY _output AS BinaryWriter
    PRIVATE _end := 1L AS INT64

    INTERNAL CONSTRUCTOR(storage AS SqlTemporaryStorage)
        SELF:_storage := storage
        IF storage:Disk == 0
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
            THROW SqlSpillException{"SQL temporary disk budget exhausted"}
        ENDIF
        SELF:_file := storage:CreateFile(0)
        SELF:_input := BinaryReader{SELF:_file:Stream}
        SELF:_output := BinaryWriter{SELF:_file:Stream}
        RETURN

    INTERNAL METHOD Allocate(bytes AS INT64) AS INT64
        VAR offset := SELF:_end
        VAR required := offset + bytes - SELF:_file:Bytes
        IF required > 0
            IF required > SELF:_storage:Disk
                Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
                THROW SqlSpillException{"SQL temporary disk budget exhausted"}
            ENDIF
            VAR growth := Math.Min(SELF:_storage:Disk, (required + 4095L) & -4096L)
            SELF:_storage:ChargeDisk(growth)
            SELF:_file:Bytes += growth
            SELF:_file:Stream:SetLength(SELF:_file:Bytes)
        ENDIF
        SELF:_end += bytes
        RETURN offset

    INTERNAL METHOD Reader(offset AS INT64, bytes AS INT64) AS BinaryReader
        SqlTemporaryStorage.Fault?:Invoke("hash-read")
        SqlOptimizationDiagnostics.TemporaryBytesRead += bytes
        SELF:_file:Stream:Position := offset
        RETURN SELF:_input

    INTERNAL METHOD Writer(offset AS INT64, bytes AS INT64) AS BinaryWriter
        SqlTemporaryStorage.Fault?:Invoke("hash-write")
        SqlOptimizationDiagnostics.TemporaryBytesWritten += bytes
        SELF:_file:Stream:Position := offset
        RETURN SELF:_output

    PUBLIC METHOD Dispose() AS VOID
        SELF:_storage:Release(SELF:_file)
        RETURN
END CLASS
END NAMESPACE
