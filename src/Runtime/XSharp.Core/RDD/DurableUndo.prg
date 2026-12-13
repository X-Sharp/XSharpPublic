#pragma options ("az", ON)
USING System
USING System.IO
USING System.Collections.Generic
USING System.Linq
USING System.Runtime.InteropServices
USING System.Security.Cryptography
USING Microsoft.Win32.SafeHandles

BEGIN NAMESPACE XSharp.RDD

// One writer per trusted root. The two control sectors alternate so that an
// interrupted append leaves the previous durable prefix available for undo.
INTERNAL SEALED CLASS DurableUndo IMPLEMENTS IDisposable
    [ThreadStatic];
    PRIVATE STATIC _probe AS Action<STRING>
    INTERNAL STATIC METHOD SetProbe(callback AS Action<STRING>) AS VOID
        _probe := callback
        RETURN

    PRIVATE CONST Sector := 4096 AS INT
    PRIVATE CONST StartOffset := 8192 AS INT
    PRIVATE CONST Magic := 1481856001 AS INT
    PRIVATE INITONLY _root AS STRING
    PRIVATE INITONLY _log AS FileStream
    PRIVATE INITONLY _tables := List<STRING>{} AS List<STRING>
    PRIVATE INITONLY _streams := Dictionary<FileStream, UINT64>{} AS Dictionary<FileStream, UINT64>
    PRIVATE INITONLY _extended := HashSet<FileStream>{} AS HashSet<FileStream>
    PRIVATE _generation AS INT64
    PRIVATE _end := (INT64)StartOffset AS INT64
    PRIVATE _committed AS LOGIC
    PRIVATE _decisionPending AS LOGIC

    [DllImport("kernel32.dll", SetLastError := TRUE)];
    PRIVATE STATIC EXTERN METHOD GetFileInformationByHandle(handle AS SafeFileHandle, info AS DWORD[]) AS LOGIC

    PRIVATE STATIC METHOD Identity(stream AS FileStream) AS UINT64
        VAR info := DWORD[]{13}
        IF !GetFileInformationByHandle(stream:SafeFileHandle, info) .OR. info[10] != 1
            THROW IOException{"Cannot verify unique file identity " + stream:Name}
        ENDIF
        RETURN ((UINT64)info[11] << 32) + info[12]

    INTERNAL STATIC METHOD Normalize(folder AS STRING) AS STRING
        IF String.IsNullOrEmpty(folder)
            RETURN NULL
        ENDIF
        VAR full := Path.GetFullPath(folder)
        IF Environment.OSVersion:Platform != PlatformID.Win32NT .OR. full:StartsWith("\\") .OR. !Directory.Exists(full)
            THROW IOException{"Expected an existing local NTFS directory " + full}
        ENDIF
        VAR drive := DriveInfo{Path.GetPathRoot(full)}
        IF drive:DriveType != DriveType.Fixed .OR. drive:DriveFormat != "NTFS"
            THROW IOException{"Unsupported transaction volume " + full}
        ENDIF
        RETURN full:TrimEnd(Path.DirectorySeparatorChar) + Path.DirectorySeparatorChar:ToString()

    PRIVATE METHOD Validate(fileName AS STRING) AS STRING
        VAR full := Path.GetFullPath(fileName)
        IF !full:StartsWith(SELF:_root, StringComparison.OrdinalIgnoreCase) .OR. full:IndexOf(c':', 2) >= 0
            THROW IOException{"Outside durable transaction root " + full}
        ENDIF
        VAR part := full
        DO WHILE !String.IsNullOrEmpty(part)
            IF File.GetAttributes(part):HasFlag(FileAttributes.ReparsePoint)
                THROW IOException{"Unsafe transaction path " + part}
            ENDIF
            part := Path.GetDirectoryName(part)
        ENDDO
        RETURN full

    INTERNAL CONSTRUCTOR(folder AS STRING)
        SELF:_root := Normalize(folder)
        SELF:Validate(SELF:_root)
        VAR name := Path.Combine(SELF:_root, ".xsharp-undo")
        IF File.Exists(name)
            SELF:Validate(name)
        ENDIF
        SELF:_log := FileStream{name, FileMode.OpenOrCreate, FileAccess.ReadWrite, FileShare.None}
        TRY
            Identity(SELF:_log)
            IF SELF:_log:Length != 0
                SELF:ReadControl()
            ENDIF
        CATCH
            SELF:Dispose()
            THROW
        END TRY

    PRIVATE METHOD ReadControl() AS VOID
        VAR reader := BinaryReader{SELF:_log}
        USING VAR sha := SHA256.Create()
        FOR VAR slot := 0 TO 1
            SELF:_log:Position := slot * Sector
            VAR data := reader:ReadBytes(21)
            IF data:Length != 21 .OR. !sha:ComputeHash(data):SequenceEqual(reader:ReadBytes(32))
                LOOP
            ENDIF
            VAR serial := BitConverter.ToInt64(data, 4)
            IF serial > SELF:_generation .AND. BitConverter.ToInt32(data, 0) == Magic
                SELF:_generation := serial
                SELF:_end := BitConverter.ToInt64(data, 12)
                SELF:_committed := data[20] == 1
            ENDIF
        NEXT
        IF SELF:_generation == 0 .OR. SELF:_end < StartOffset .OR. SELF:_end > SELF:_log:Length
            THROW InvalidDataException{"Invalid transaction journal " + SELF:_log:Name}
        ENDIF
        RETURN

    PRIVATE METHOD Control(committed AS LOGIC) AS VOID
        USING VAR buffer := MemoryStream{}
        VAR writer := BinaryWriter{buffer}
        SELF:_generation++
        writer:Write(Magic)
        writer:Write(SELF:_generation)
        writer:Write(SELF:_end)
        writer:Write(committed)
        VAR data := buffer:ToArray()
        USING VAR sha := SHA256.Create()
        writer:Write(sha:ComputeHash(data))
        SELF:_log:Position := (SELF:_generation % 2) * Sector
        buffer:Position := 0
        buffer:CopyTo(SELF:_log)
        SELF:_log:Flush(TRUE)
        SELF:_committed := committed
        RETURN

    INTERNAL METHOD Begin(paths AS IEnumerable<STRING>, files AS IEnumerable<FileStream>) AS VOID
        IF SELF:_generation != 0
            THROW IOException{"Recover pending transaction first " + SELF:_log:Name}
        ENDIF
        FOREACH VAR item IN paths
            SELF:Validate(item)
            IF File.Exists(item + ".xs-pending")
                THROW IOException{"Pending transaction on " + item}
            ENDIF
        NEXT
        FOREACH VAR stream IN files
            SELF:Validate(stream:Name)
            SELF:_streams[stream] := Identity(stream)
        NEXT
        SELF:_log:SetLength(StartOffset)
        SELF:Control(FALSE)
        FOREACH VAR item IN paths
            VAR full := SELF:Validate(item)
            SELF:Append(full, 0, -1, 0, NULL)
            SELF:_tables:Add(full)
        NEXT
        FOREACH VAR stream IN files
            SELF:Append(stream:Name, SELF:_streams[stream], -2, 0, NULL)
        NEXT
        SELF:Seal()
        FOREACH VAR full IN SELF:_tables
            USING VAR marker := FileStream{full + ".xs-pending", FileMode.CreateNew, FileAccess.Write, FileShare.Read}
            marker:WriteByte(1)
            marker:Flush(TRUE)
        NEXT
        RETURN

    PRIVATE METHOD Append(full AS STRING, id AS UINT64, original AS INT64, offset AS INT64, bytes AS BYTE[]) AS VOID
        USING VAR buffer := MemoryStream{}
        VAR writer := BinaryWriter{buffer}
        writer:Write(full:Substring(SELF:_root:Length))
        writer:Write(id)
        writer:Write(original)
        writer:Write(offset)
        IF bytes != NULL
            writer:Write(bytes)
        ENDIF
        VAR data := buffer:ToArray()
        VAR dest := BinaryWriter{SELF:_log}
        SELF:_log:Position := SELF:_end
        dest:Write(data:Length)
        dest:Write(data)
        USING VAR sha := SHA256.Create()
        dest:Write(sha:ComputeHash(data))
        SELF:_end := SELF:_log:Position
        RETURN

    INTERNAL METHOD Seal() AS VOID
        SELF:_log:Flush(TRUE)
        SELF:Control(FALSE)
        RETURN

    INTERNAL METHOD Capture(stream AS FileStream, offset AS INT64, bytes AS BYTE[]) AS VOID
        IF !SELF:_streams:TryGetValue(stream, OUT VAR id)
            THROW IOException{"Unregistered durable transaction file " + stream:Name}
        ENDIF
        // A single saved length covers all appends past the original EOF.
        IF bytes != NULL .OR. SELF:_extended:Add(stream)
            SELF:Append(stream:Name, id, stream:Length, offset, bytes)
        ENDIF
        RETURN

    INTERNAL METHOD Decide() AS VOID
        FOREACH VAR stream IN SELF:_streams:Keys
            stream:Flush(TRUE)
        NEXT
        SELF:_decisionPending := TRUE
        TRY
            SELF:Control(TRUE)
        CATCH AS IOException
            SELF:_log:Flush(TRUE)
            SELF:_generation := 0
            SELF:ReadControl()
            IF !SELF:_committed
                THROW
            ENDIF
        END TRY
        SELF:_decisionPending := FALSE
        RETURN

    INTERNAL METHOD BeforeUndo() AS VOID
        IF SELF:_decisionPending
            SELF:Control(FALSE)
            SELF:_decisionPending := FALSE
        ENDIF
        RETURN

    INTERNAL METHOD Clear() AS VOID
        // Mark undo complete before removing any marker. Replay after a cleanup
        // interruption must never overwrite later writes to a released table.
        IF !SELF:_committed
            SELF:Control(TRUE)
        ENDIF
        _probe?:Invoke("cleanup")
        FOREACH VAR full IN SELF:_tables
            File.Delete(full + ".xs-pending")
        NEXT
        SELF:_log:SetLength(0)
        SELF:_log:Flush(TRUE)
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:_log:Dispose()
        RETURN

    INTERNAL METHOD Recover() AS VOID
        IF SELF:_generation == 0
            RETURN
        ENDIF
        VAR handles := Dictionary<STRING, FileStream>{StringComparer.OrdinalIgnoreCase}
        VAR entries := Stack<Tuple<FileStream, INT64, INT64, INT64, INT>>{}
        TRY
            VAR reader := BinaryReader{SELF:_log}
            USING VAR sha := SHA256.Create()
            SELF:_log:Position := StartOffset
            DO WHILE SELF:_log:Position < SELF:_end
                VAR size := reader:ReadInt32()
                IF size < 25 .OR. size > SELF:_end - SELF:_log:Position - 32
                    THROW InvalidDataException{SELF:_log:Name}
                ENDIF
                VAR start := SELF:_log:Position
                VAR data := reader:ReadBytes(size)
                IF !sha:ComputeHash(data):SequenceEqual(reader:ReadBytes(32))
                    THROW InvalidDataException{"Corrupt journal entry " + SELF:_log:Name}
                ENDIF
                USING VAR buffer := MemoryStream{data}
                VAR item := BinaryReader{buffer}
                VAR full := SELF:Validate(Path.Combine(SELF:_root, item:ReadString()))
                VAR id := item:ReadUInt64()
                VAR original := item:ReadInt64()
                VAR offset := item:ReadInt64()
                IF !handles:TryGetValue(full, OUT VAR stream)
                    stream := FileStream{full, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                    handles:Add(full, stream)
                ENDIF
                IF original == -1
                    stream:Lock(281474976710656L, 1)
                    SELF:_tables:Add(full)
                ELSEIF original == -2
                    IF Identity(stream) != id
                        THROW InvalidDataException{"Replaced transaction file " + full}
                    ENDIF
                ELSE
                    VAR count := (INT)(size - buffer:Position)
                    IF Identity(stream) != id .OR. offset < 0 .OR. original < 0 .OR. (count > 0 .AND. offset > original - count)
                        THROW InvalidDataException{"Invalid restore target " + full}
                    ENDIF
                    entries:Push(Tuple.Create(stream, original, offset, start + buffer:Position, count))
                ENDIF
            ENDDO
            IF !SELF:_committed
                FOREACH VAR entry IN entries
                    VAR target := entry:Item1
                    SELF:_log:Position := entry:Item4
                    VAR bytes := reader:ReadBytes(entry:Item5)
                    IF bytes:Length != entry:Item5
                        THROW EndOfStreamException{SELF:_log:Name}
                    ENDIF
                    target:Position := entry:Item3
                    target:Write(bytes, 0, bytes:Length)
                    IF target:Length != entry:Item2
                        target:SetLength(entry:Item2)
                    ENDIF
                    _probe?:Invoke("recover")
                NEXT
                FOREACH VAR target IN handles:Values
                    target:Flush(TRUE)
                NEXT
            ENDIF
            SELF:Clear()
        FINALLY
            FOREACH VAR stream IN handles:Values
                stream:Dispose()
            NEXT
        END TRY
        RETURN
END CLASS
END NAMESPACE
