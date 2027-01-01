#pragma options ("az", ON)
USING System
USING System.IO
USING System.Collections.Generic
USING System.Linq
USING System.Runtime.InteropServices
USING System.Security.Cryptography
USING Microsoft.Win32.SafeHandles

BEGIN NAMESPACE XSharp.RDD

INTERNAL ENUM JournalRecord
    MEMBER TableFile := 1
    MEMBER AuxiliaryFile := 2
    MEMBER BeforeImage := 3
    MEMBER OriginalLength := 4
    MEMBER Replacement := 256
    MEMBER Snapshot := 257
    MEMBER SnapshotBytes := 258
END ENUM

// Stable envelope shared by control copies and locators. Extensions follow
// the fixed payload. A reader must retain them when marking a restore.
INTERNAL STATIC CLASS JournalFormat
    INTERNAL CONST Coordinator := 0x434A5358 AS INT
    INTERNAL CONST Locator := 0x4C4A5358 AS INT
    INTERNAL CONST Sector := 4096 AS INT
    INTERNAL CONST ControlSize := 100 AS INT
    INTERNAL CONST MaxFrame := 16777216 AS INT
    INTERNAL CONST Dml := 1 AS INT
    INTERNAL CONST Ddl := 2 AS INT
    PRIVATE STATIC INITONLY Utf8 := System.Text.UTF8Encoding{FALSE, TRUE} AS System.Text.UTF8Encoding

    INTERNAL STATIC METHOD Header(signature AS INT, id AS Guid) AS MemoryStream
        VAR buffer := MemoryStream{}
        WriteHeader(buffer, signature, id, Dml)
        RETURN buffer

    INTERNAL STATIC METHOD WriteHeader(buffer AS MemoryStream, signature AS INT, id AS Guid, operation AS INT) AS VOID
        buffer:Position := 0
        VAR writer := BinaryWriter{buffer}
        writer:Write(signature)
        writer:Write(0) // length filled by Finish
        writer:Write(1) // major
        writer:Write((INT)IIF(operation == Ddl, 1, 0)) // minor
        writer:Write((INT)IIF(operation == Ddl, 1, 0)) // required features
        writer:Write(0) // optional features
        writer:Write(operation)
        writer:Write(id:ToByteArray())
        RETURN

    INTERNAL STATIC METHOD Finish(buffer AS MemoryStream) AS BYTE[]
        VAR size := (INT)buffer:Length
        buffer:Position := 4
        VAR writer := BinaryWriter{buffer}
        writer:Write(size)
        buffer:Position := size
        USING VAR sha := SHA256.Create()
        writer:Write(sha:ComputeHash(buffer:GetBuffer(), 0, size))
        RETURN buffer:ToArray()

    INTERNAL STATIC METHOD ReadHeader(source AS FileStream, locator AS LOGIC, path AS STRING) AS BYTE[]
        VAR reader := BinaryReader{source}
        VAR start := source:Position
        IF source:Length - start < 8
            RETURN NULL
        ENDIF
        VAR signature := reader:ReadInt32()
        VAR size := reader:ReadInt32()
        IF size < 8 .OR. size > IIF(locator, MaxFrame, Sector - 32) .OR. size > source:Length - start - 32
            RETURN NULL
        ENDIF
        source:Position := start
        VAR data := reader:ReadBytes(size)
        USING VAR sha := SHA256.Create()
        IF !sha:ComputeHash(data):SequenceEqual(reader:ReadBytes(32))
            RETURN NULL
        ENDIF
        IF signature != IIF(locator, Locator, Coordinator) .OR. size < IIF(locator, 84, ControlSize)
            THROW InvalidDataException{"Invalid journal header in " + path}
        ENDIF
        VAR major := BitConverter.ToInt32(data, 8)
        VAR minor := BitConverter.ToInt32(data, 12)
        VAR required := BitConverter.ToUInt32(data, 16)
        VAR operation := BitConverter.ToInt32(data, 24)
        IF major != 1 .OR. minor < 0 .OR. !((required == 0 .AND. operation == Dml) .OR. ;
                (required == 1 .AND. minor >= 1 .AND. operation == Ddl))
            THROW InvalidDataException{i"Unsupported journal {major}.{minor}, required features {required}, operation {operation} in {path}"}
        ENDIF
        RETURN data

    INTERNAL STATIC METHOD WritePath(writer AS BinaryWriter, path AS STRING) AS VOID
        VAR bytes := Utf8:GetBytes(path)
        writer:Write(bytes:Length)
        writer:Write(bytes)
        RETURN

    INTERNAL STATIC METHOD ReadPath(reader AS BinaryReader, path AS STRING) AS STRING
        VAR stream := reader:BaseStream
        IF stream:Length - stream:Position >= 4
            VAR size := reader:ReadInt32()
            IF size > 0 .AND. size <= stream:Length - stream:Position .AND. size <= 131072
                TRY
                    VAR value := Utf8:GetString(reader:ReadBytes(size))
                    IF value:IndexOf((CHAR)0) < 0
                        RETURN value
                    ENDIF
                CATCH AS System.Text.DecoderFallbackException
                    NOP
                END TRY
            ENDIF
        ENDIF
        THROW InvalidDataException{"Invalid journal path in " + path}

    INTERNAL STATIC METHOD ReadLocator(source AS FileStream, full AS STRING, header AS BYTE[], manifest AS BYTE[]) AS STRING
        VAR data := ReadHeader(source, TRUE, source:Name)
        IF data == NULL .OR. source:Position != source:Length
            THROW InvalidDataException{"Invalid transaction marker " + source:Name}
        ENDIF
        USING VAR buffer := MemoryStream{data}
        VAR reader := BinaryReader{buffer}
        buffer:Position := 44
        VAR owner := ReadPath(reader, source:Name)
        VAR target := ReadPath(reader, source:Name)
        IF !String.Equals(target, full, StringComparison.OrdinalIgnoreCase) .OR. buffer:Length - buffer:Position < 32 .OR. ;
                (header != NULL .AND. (!data:Skip(8):Take(36):SequenceEqual(header:Skip(8):Take(36)) .OR. ;
                !reader:ReadBytes(32):SequenceEqual(manifest)))
            THROW InvalidDataException{"Inconsistent transaction marker " + source:Name}
        ENDIF
        RETURN owner

    INTERNAL STATIC METHOD Chain(sha AS SHA256, previous AS BYTE[], checksum AS BYTE[]) AS BYTE[]
        VAR pair := BYTE[]{64}
        Buffer.BlockCopy(previous, 0, pair, 0, 32)
        Buffer.BlockCopy(checksum, 0, pair, 32, 32)
        RETURN sha:ComputeHash(pair)

END CLASS
END NAMESPACE
