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
    PRIVATE INITONLY _owner AS SqlTemporaryResource
    PRIVATE INITONLY _file AS SqlTemporaryFile
    PRIVATE INITONLY _input AS BinaryReader
    PRIVATE INITONLY _output AS BinaryWriter
    PRIVATE _end := 1L AS INT64
    PRIVATE _retained AS Dictionary<INT64, USUAL[]>

    INTERNAL CONSTRUCTOR(owner AS SqlTemporaryResource)
        SELF:_owner := owner
        IF owner:Storage:Disk == 0
            Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
            THROW SqlSpillException{"SQL temporary disk budget exhausted"}
        ENDIF
        SELF:_file := owner:CreateFile(0)
        SELF:_input := BinaryReader{SELF:_file:Stream}
        SELF:_output := BinaryWriter{SELF:_file:Stream}
        RETURN

    INTERNAL METHOD Allocate(bytes AS INT64) AS INT64
        VAR offset := SELF:_end
        VAR required := offset + bytes - SELF:_file:Bytes
        IF required > 0
            IF required > SELF:_owner:Storage:Disk
                Interlocked.Increment(REF SqlOptimizationDiagnostics.TemporaryDiskBudgetRejections)
                THROW SqlSpillException{"SQL temporary disk budget exhausted"}
            ENDIF
            VAR growth := Math.Min(SELF:_owner:Storage:Disk, (required + 4095L) & -4096L)
            SELF:_owner:Storage:Grow(SELF:_file, growth)
        ENDIF
        SELF:_end += bytes
        RETURN offset

    INTERNAL METHOD Reader(offset AS INT64, bytes AS INT64) AS BinaryReader
        SqlTemporaryStorage.Fault?:Invoke("hash-read")
        SqlOptimizationDiagnostics.RecordRead(bytes)
        IF SELF:_file:Stream:Position != offset
            SELF:_file:Stream:Position := offset
        ENDIF
        RETURN SELF:_input

    INTERNAL METHOD Writer(offset AS INT64, bytes AS INT64) AS BinaryWriter
        SqlTemporaryStorage.Fault?:Invoke("hash-write")
        SqlOptimizationDiagnostics.RecordWrite(bytes)
        IF SELF:_file:Stream:Position != offset
            SELF:_file:Stream:Position := offset
        ENDIF
        RETURN SELF:_output

    // A dynamic expression can first produce an opaque value after migration.
    // Keep that record by offset so directory sorts and hash splits preserve it.
    INTERNAL METHOD WriteRow(output AS BinaryWriter, values AS USUAL[], length AS INT64) AS VOID
        IF length < 0
            SELF:_retained ??= Dictionary<INT64, USUAL[]>{}
            SELF:_retained[output:BaseStream:Position] := (USUAL[])values:Clone()
            output:Write(-1)
        ELSE
            SqlTemporaryRecordCodec.Write(output, values, values:Length)
        ENDIF
        RETURN

    INTERNAL METHOD Forget(offset AS INT64) AS VOID
        SELF:_retained?:Remove(offset)
        RETURN

    INTERNAL METHOD ReadRow(input AS BinaryReader, scratch := NULL AS USUAL[]) AS USUAL[]
        VAR width := input:ReadInt32()
        IF width == -1
            RETURN (USUAL[])SELF:_retained[input:BaseStream:Position - 4]:Clone()
        ENDIF
        IF scratch == NULL .OR. scratch:Length != width
            scratch := USUAL[]{width}
        ENDIF
        SqlTemporaryRecordCodec.ReadValues(input, scratch)
        RETURN scratch

    PUBLIC METHOD Dispose() AS VOID
        SELF:_owner:Release(SELF:_file)
        RETURN
END CLASS
END NAMESPACE
