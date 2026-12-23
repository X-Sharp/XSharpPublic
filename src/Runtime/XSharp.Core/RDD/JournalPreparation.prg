#pragma options ("az", ON)
USING System
USING System.IO
USING System.Collections.Generic
USING System.Linq
USING System.Security.Cryptography
USING System.Runtime.InteropServices
USING Microsoft.Win32.SafeHandles

BEGIN NAMESPACE XSharp.RDD

SEALED CLASS JournalArtifact
    PUBLIC PROPERTY FileName AS STRING AUTO GET PRIVATE SET
    PUBLIC PROPERTY Description AS STRING AUTO GET PRIVATE SET
    INTERNAL CONSTRUCTOR(name AS STRING, reason AS STRING)
        SELF:FileName := name
        SELF:Description := reason
END CLASS

// The lease covers preparation only. No live file can be restored or deleted
// on the authority of this sidecar. All artifact names are derived locally.
SEALED CLASS JournalPreparation IMPLEMENTS IDisposable
    INTERNAL CONST Suffix := ".xs-preparing" AS STRING
    PRIVATE CONST Signature := 0x50534A58 AS INT
    [ThreadStatic];
    PRIVATE STATIC _stage AS JournalPreparation
    PRIVATE _lease AS FileStream
    PRIVATE _owner AS STRING
    PRIVATE _id AS Guid
    PRIVATE _operation AS INT
    PRIVATE INITONLY _files := Dictionary<INT, UINT64>{} AS Dictionary<INT, UINT64>
    INTERNAL PROPERTY Token AS Guid GET SELF:_id
    INTERNAL PROPERTY Coordinator AS STRING GET SELF:_owner + ".xs-pending." + SELF:_id:ToString("N")

    [DllImport("kernel32.dll", CharSet := CharSet.Unicode, ExactSpelling := TRUE, SetLastError := TRUE)];
    PRIVATE STATIC EXTERN METHOD CreateFileW(name AS STRING, desiredAccess AS DWORD, sharing AS DWORD, attributes AS IntPtr, ;
        disposition AS DWORD, flags AS DWORD, template AS IntPtr) AS SafeFileHandle

    [DllImport("kernel32.dll", SetLastError := TRUE)];
    PRIVATE STATIC EXTERN METHOD SetFileInformationByHandle(handle AS SafeFileHandle, kind AS INT, info AS BYTE[], size AS INT) AS LOGIC

    // Request DELETE access only so an existing journal stream sharing delete
    // can stay open. Bind both validation and disposition to the same handle.
    INTERNAL STATIC METHOD ChangeOwned(name AS STRING, expected AS UINT64, destination := NULL AS STRING) AS VOID
        DurableUndo.CheckPath(name)
        USING VAR handle := CreateFileW(name, 65664u, 3u, IntPtr.Zero, 3u, 0x00200000u, IntPtr.Zero)
        IF handle:IsInvalid
            VAR code := Marshal.GetLastWin32Error()
            THROW IOException{"Cannot reserve " + name, (INT)(0x80070000u | (DWORD)code)}
        ENDIF
        IF DurableUndo.HandleIdentity(handle, name) != expected
            THROW InvalidDataException{"Replaced journal artifact " + name}
        ENDIF
        LOCAL data AS BYTE[]
        IF destination == NULL
            data := <BYTE>{1}
        ELSE
            // FILE_RENAME_INFO with no replace and a null root handle.
            VAR encoded := System.Text.Encoding.Unicode:GetBytes(Path.GetFullPath(destination))
            VAR offset := 2 * IntPtr.Size
            data := BYTE[]{offset + 4 + encoded:Length + 2}
            Buffer.BlockCopy(BitConverter.GetBytes(encoded:Length), 0, data, offset, 4)
            Buffer.BlockCopy(encoded, 0, data, offset + 4, encoded:Length)
        ENDIF
        IF !SetFileInformationByHandle(handle, IIF(destination == NULL, 4, 3), data, data:Length)
            VAR errorCode := Marshal.GetLastWin32Error()
            THROW IOException{"Cannot change " + name + " " + destination, (INT)(0x80070000u | (DWORD)errorCode)}
        ENDIF
        RETURN

    PRIVATE CONSTRUCTOR()
        RETURN

    PUBLIC STATIC METHOD Start(target AS STRING, token AS Guid, schema AS LOGIC) AS JournalPreparation
        VAR owner := Path.GetFullPath(target)
        DurableUndo.Volume(owner)
        DurableUndo.CheckPath(Path.GetDirectoryName(owner))
        IF schema .AND. _stage != NULL
            THROW InvalidOperationException{"Nested schema preparation"}
        ENDIF
        JournalPreparation.Recover(owner)
        IF File.Exists(owner + ".xs-pending")
            THROW IOException{"Pending publication " + owner}
        ENDIF
        DurableUndo.FlushCount := 0
        VAR prep := JournalPreparation{}{_owner := owner, _id := token, _operation := IIF(schema, JournalFormat.Ddl, JournalFormat.Dml)}
        prep:_lease := FileStream{owner + Suffix, FileMode.CreateNew, FileAccess.ReadWrite, FileShare.Delete}
        TRY
            prep:Register(0, prep:_lease)
            IF schema
                _stage := prep
            ENDIF
            RETURN prep
        CATCH
            prep:Cancel()
            THROW
        END TRY

    PRIVATE METHOD Name(role AS INT) AS STRING
        IF role == 0
            RETURN SELF:_owner + Suffix
        ELSEIF role == 1
            RETURN SELF:Coordinator
        ELSEIF role >= 2 .AND. role <= 4 .AND. SELF:_operation == JournalFormat.Ddl
            VAR ext := IIF(role == 2, ".dbf", IIF(role == 3, ".fpt", ".cdx"))
            RETURN Path.Combine(Path.GetDirectoryName(SELF:_owner), "_SQLDDL" + SELF:_id:ToString("N") + ext)
        ENDIF
        THROW InvalidDataException{"Invalid preparation role " + SELF:_owner}

    INTERNAL STATIC METHOD Owns(path AS STRING) AS LOGIC
        RETURN _stage != NULL .AND. String.Equals(_stage:_owner, Path.GetFullPath(path), StringComparison.OrdinalIgnoreCase)

    INTERNAL STATIC METHOD StageRole(path AS STRING) AS INT
        IF _stage != NULL
            VAR full := Path.GetFullPath(path)
            FOR VAR role := 2 TO 4
                IF String.Equals(full, _stage:Name(role), StringComparison.OrdinalIgnoreCase)
                    RETURN role
                ENDIF
            NEXT
        ENDIF
        RETURN 0

    INTERNAL STATIC METHOD DeleteStage(path AS STRING) AS LOGIC
        VAR role := StageRole(path)
        IF role == 0
            RETURN FALSE
        ENDIF
        ChangeOwned(Path.GetFullPath(path), _stage:_files[role])
        RETURN TRUE

    INTERNAL STATIC METHOD RegisterStage(role AS INT, stream AS FileStream) AS VOID
        _stage:Register(role, stream)
        RETURN

    PUBLIC METHOD CopyIndex(source AS STRING) AS VOID
        USING VAR input := FileStream{source, FileMode.Open, FileAccess.Read, FileShare.Read}
        USING VAR output := FileStream{SELF:Name(4), FileMode.CreateNew, FileAccess.Write, FileShare.None}
        SELF:Register(4, output)
        input:CopyTo(output)
        RETURN

    INTERNAL METHOD VerifyStage(path AS STRING, identity AS UINT64) AS VOID
        VAR role := StageRole(path)
        SELF:_files:TryGetValue(role, OUT VAR expected)
        IF role == 0 .OR. identity != expected
            THROW InvalidDataException{"Unexpected stage " + path}
        ENDIF
        RETURN

    INTERNAL METHOD Register(role AS INT, stream AS FileStream) AS VOID
        VAR identity := DurableUndo.Identity(stream)
        SELF:_files[role] := identity
        USING VAR buffer := MemoryStream{}
        VAR writer := BinaryWriter{buffer}
        writer:Write(Signature)
        writer:Write(0)
        writer:Write(1)
        writer:Write(SELF:_operation)
        writer:Write(SELF:_id:ToByteArray())
        writer:Write(role)
        writer:Write(identity)
        JournalFormat.WritePath(writer, SELF:_owner)
        VAR data := JournalFormat.Finish(buffer)
        DurableUndo.PreparationProbe("prepare.write")
        SELF:_lease:Write(data, 0, data:Length)
        DurableUndo.PreparationProbe("prepare.flush")
        SELF:_lease:Flush(TRUE)
        DurableUndo.FlushCount++
        DurableUndo.PreparationProbe("prepare." + role:ToString())
        RETURN

    PRIVATE METHOD Read() AS VOID
        VAR stream := SELF:_lease
        VAR reader := BinaryReader{stream}
        USING VAR sha := SHA256.Create()
        DO WHILE stream:Position < stream:Length
            VAR start := stream:Position
            VAR signatureValue := reader:ReadInt32()
            VAR size := reader:ReadInt32()
            IF signatureValue != Signature .OR. size < 49 .OR. size > 131120 .OR. size > stream:Length - start - 32
                THROW InvalidDataException{"Invalid preparation record " + stream:Name}
            ENDIF
            stream:Position := start
            VAR bytes := reader:ReadBytes(size)
            IF !sha:ComputeHash(bytes):SequenceEqual(reader:ReadBytes(32))
                THROW InvalidDataException{"Damaged preparation " + stream:Name}
            ENDIF
            USING VAR buffer := MemoryStream{bytes}
            VAR item := BinaryReader{buffer}
            buffer:Position := 8
            VAR version := item:ReadInt32()
            VAR op := item:ReadInt32()
            VAR token := Guid{item:ReadBytes(16)}
            VAR role := item:ReadInt32()
            VAR identity := item:ReadUInt64()
            VAR owner := JournalFormat.ReadPath(item, stream:Name)
            IF version != 1 .OR. (op != JournalFormat.Dml .AND. op != JournalFormat.Ddl) .OR. token == Guid.Empty .OR. ;
                    identity == 0 .OR. !String.Equals(owner, SELF:_owner, StringComparison.OrdinalIgnoreCase) .OR. buffer:Position != size .OR. ;
                    (start == 0 .AND. (role != 0 .OR. identity != DurableUndo.Identity(stream))) .OR. ;
                    (start != 0 .AND. (op != SELF:_operation .OR. token != SELF:_id)) .OR. (role != 4 .AND. SELF:_files:ContainsKey(role))
                THROW InvalidDataException{"Inconsistent preparation " + stream:Name}
            ENDIF
            SELF:_id := token
            SELF:_operation := op
            SELF:Name(role)
            SELF:_files[role] := identity
        ENDDO
        IF SELF:_files:Count == 0
            THROW InvalidDataException{"Empty preparation " + stream:Name}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD Recover(owner AS STRING) AS VOID
        JournalPreparation.Recover(owner, Guid.Empty)
        RETURN

    INTERNAL STATIC METHOD Recover(owner AS STRING, expected AS Guid) AS VOID
        VAR name := owner + Suffix
        TRY
            File.GetAttributes(name)
        CATCH AS FileNotFoundException
            RETURN
        END TRY
        DurableUndo.Volume(owner)
        DurableUndo.CheckPath(name)
        USING VAR prep := JournalPreparation{}{_owner := owner}
        prep:_lease := FileStream{name, FileMode.Open, FileAccess.Read, FileShare.Delete}
        prep:Read()
        IF expected != Guid.Empty .AND. expected != prep:_id
            RETURN
        ENDIF
        IF File.Exists(owner + ".xs-pending")
            THROW IOException{"Pending publication " + owner}
        ENDIF
        prep:Cancel()
        RETURN

    PUBLIC METHOD Cancel() AS VOID
        IF SELF:_lease == NULL
            RETURN
        ENDIF
        TRY
            FOREACH VAR pair IN SELF:_files
                IF pair:Key != 0
                    SchemaFile.RemoveOwned(SELF:Name(pair:Key), pair:Value)
                    DurableUndo.PreparationProbe("prepare.cleanup")
                ENDIF
            NEXT
            SELF:Retire()
        FINALLY
            SELF:Dispose()
        END TRY
        RETURN

    INTERNAL METHOD Retire() AS VOID
        IF SELF:_lease != NULL
            ChangeOwned(SELF:_lease:Name, DurableUndo.Identity(SELF:_lease))
            SELF:Dispose()
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        IF _stage == SELF
            _stage := NULL
        ENDIF
        SELF:_lease?:Dispose()
        SELF:_lease := NULL
        RETURN
END CLASS
END NAMESPACE
