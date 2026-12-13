#pragma options ("az", ON)
USING System
USING System.IO
USING System.Collections.Generic
USING System.Linq
USING System.Runtime.InteropServices
USING System.Security.Cryptography
USING Microsoft.Win32.SafeHandles

BEGIN NAMESPACE XSharp.RDD

INTERNAL ENUM JournalPhase
    MEMBER Preparing
    MEMBER Publishing
    MEMBER Committed
    MEMBER Restored
END ENUM

// One writer per trusted root. Three independently checksummed control copies
// describe the same sealed prefix of a transaction.
INTERNAL SEALED CLASS DurableUndo IMPLEMENTS IDisposable
    [ThreadStatic];
    PRIVATE STATIC _probe AS Action<STRING>
    INTERNAL STATIC METHOD SetProbe(callback AS Action<STRING>) AS VOID
        _probe := callback
        RETURN

    PRIVATE CONST Sector := 4096 AS INT
    PRIVATE CONST StartOffset := 12288 AS INT
    PRIVATE CONST Magic := 1481856002 AS INT
    PRIVATE INITONLY _root AS STRING
    PRIVATE INITONLY _log AS FileStream
    PRIVATE INITONLY _tables := List<STRING>{} AS List<STRING>
    PRIVATE INITONLY _streams := Dictionary<FileStream, UINT64>{} AS Dictionary<FileStream, UINT64>
    PRIVATE INITONLY _extended := HashSet<FileStream>{} AS HashSet<FileStream>
    PRIVATE _generation AS INT64
    PRIVATE _end := (INT64)StartOffset AS INT64
    PRIVATE CONST ControlSize := 76 AS INT
    PRIVATE CONST MaxFrame := 16777216 AS INT
    PRIVATE _id AS Guid
    PRIVATE _count AS INT
    PRIVATE _phase AS JournalPhase
    PRIVATE _digest := BYTE[]{32} AS BYTE[]
    INTERNAL PROPERTY Initializing AS LOGIC AUTO GET PRIVATE SET
    [ThreadStatic];
    INTERNAL STATIC FlushCount AS INT
    [ThreadStatic];
    INTERNAL STATIC JournalBytes AS INT64
    PRIVATE _activating AS LOGIC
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

    PRIVATE METHOD Invalid(reason AS STRING) AS InvalidDataException
        RETURN InvalidDataException{reason + " in " + SELF:_log:Name + " (" + SELF:_id:ToString() + ")"}

    // Never use an older majority if there is evidence of a newer decision.
    PRIVATE METHOD ReadControl() AS VOID
        VAR reader := BinaryReader{SELF:_log}
        USING VAR sha := SHA256.Create()
        LOCAL latest := 0L AS INT64
        LOCAL copies := 0 AS INT
        LOCAL winner := NULL AS BYTE[]
        FOR VAR slot := 0 TO 2
            SELF:_log:Position := slot * Sector
            VAR data := reader:ReadBytes(ControlSize)
            IF data:Length != ControlSize .OR. !sha:ComputeHash(data):SequenceEqual(reader:ReadBytes(32))
                LOOP
            ENDIF
            IF BitConverter.ToInt32(data, 0) != Magic
                THROW SELF:Invalid("Unknown journal signature")
            ENDIF
            VAR serial := BitConverter.ToInt64(data, 4)
            VAR transactionId := Guid{data:Skip(28):Take(16):ToArray()}
            IF transactionId == Guid.Empty .OR. (SELF:_id != Guid.Empty .AND. transactionId != SELF:_id)
                THROW SELF:Invalid("Conflicting transaction identifiers")
            ENDIF
            SELF:_id := transactionId
            IF serial > latest
                latest := serial
                winner := data
                copies := 1
            ELSEIF serial == latest
                IF winner == NULL .OR. !winner:SequenceEqual(data)
                    THROW SELF:Invalid("Conflicting control copies")
                ENDIF
                copies++
            ENDIF
        NEXT
        IF copies < 2 .OR. winner == NULL .OR. latest <= 0 .OR. latest == Int64.MaxValue
            THROW SELF:Invalid("Cannot establish latest transaction state")
        ENDIF
        SELF:_generation := latest
        SELF:_end := BitConverter.ToInt64(winner, 12)
        SELF:_count := BitConverter.ToInt32(winner, 20)
        SELF:_phase := (JournalPhase)BitConverter.ToInt32(winner, 24)
        SELF:_digest := winner:Skip(44):ToArray()
        IF SELF:_end < StartOffset .OR. SELF:_end > SELF:_log:Length .OR. SELF:_count < 0 .OR. ;
                !Enum.IsDefined(TYPEOF(JournalPhase), SELF:_phase)
            THROW SELF:Invalid("Invalid control fields")
        ENDIF
        RETURN

    PRIVATE METHOD Control(phase AS JournalPhase) AS VOID
        USING VAR buffer := MemoryStream{}
        VAR writer := BinaryWriter{buffer}
        SELF:_generation++
        writer:Write(Magic)
        writer:Write(SELF:_generation)
        writer:Write(SELF:_end)
        writer:Write(SELF:_count)
        writer:Write((INT)phase)
        writer:Write(SELF:_id:ToByteArray())
        writer:Write(SELF:_digest)
        USING VAR sha := SHA256.Create()
        writer:Write(sha:ComputeHash(buffer:ToArray()))
        VAR bytes := buffer:ToArray()
        FOR VAR slot := 0 TO 2
            SELF:_log:Position := slot * Sector
            SELF:_log:Write(bytes, 0, bytes:Length)
            IF _probe != NULL
                SELF:_log:Flush(FALSE)
                _probe:Invoke(phase:ToString() + "." + slot:ToString())
            ENDIF
        NEXT
        Sync(SELF:_log)
        SELF:_phase := phase
        IF _probe != NULL
            _probe:Invoke(phase:ToString() + ".flushed")
        ENDIF
        RETURN

    PRIVATE STATIC METHOD Chain(sha AS SHA256, previous AS BYTE[], checksum AS BYTE[]) AS BYTE[]
        VAR pair := BYTE[]{64}
        Buffer.BlockCopy(previous, 0, pair, 0, 32)
        Buffer.BlockCopy(checksum, 0, pair, 32, 32)
        RETURN sha:ComputeHash(pair)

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
        SELF:Initializing := TRUE
        FlushCount := 0
        SELF:_id := Guid.NewGuid()
        _probe?:Invoke("initialize")
        SELF:_log:SetLength(StartOffset)
        SELF:Control(JournalPhase.Preparing)
        FOREACH VAR item IN paths
            VAR full := SELF:Validate(item)
            SELF:Append(full, 0, -1, 0, NULL)
            SELF:_tables:Add(full)
        NEXT
        FOREACH VAR stream IN files
            SELF:Append(stream:Name, SELF:_streams[stream], -2, 0, NULL)
        NEXT
        Sync(SELF:_log)
        SELF:Control(JournalPhase.Preparing)
        FOREACH VAR full IN SELF:_tables
            USING VAR marker := FileStream{full + ".xs-pending", FileMode.CreateNew, FileAccess.Write, FileShare.Read}
            marker:Write(SELF:_id:ToByteArray(), 0, 16)
            Sync(marker)
            _probe?:Invoke("marker.created")
        NEXT
        SELF:_activating := TRUE
        SELF:Control(JournalPhase.Publishing)
        SELF:Initializing := FALSE
        RETURN

    PRIVATE STATIC METHOD Sync(stream AS FileStream) AS VOID
        stream:Flush(TRUE)
        FlushCount++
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
        IF data:Length > MaxFrame
            THROW SELF:Invalid("Journal frame too large")
        ENDIF
        VAR dest := BinaryWriter{SELF:_log}
        SELF:_log:Position := SELF:_end
        _probe?:Invoke("append")
        dest:Write(data:Length)
        dest:Write(data)
        USING VAR sha := SHA256.Create()
        VAR checksum := sha:ComputeHash(data)
        _probe?:Invoke("append.checksum")
        dest:Write(checksum)
        SELF:_digest := Chain(sha, SELF:_digest, checksum)
        SELF:_count++
        SELF:_end := SELF:_log:Position
        RETURN

    INTERNAL METHOD Seal() AS VOID
        _probe?:Invoke("seal")
        Sync(SELF:_log)
        SELF:Control(JournalPhase.Publishing)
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

    INTERNAL PROPERTY DecisionPending AS LOGIC GET SELF:_decisionPending

    INTERNAL METHOD Decide() AS VOID
        FOREACH VAR stream IN SELF:_streams:Keys
            Sync(stream)
        NEXT
        _probe?:Invoke("data.flushed")
        SELF:_decisionPending := TRUE
        TRY
            _probe?:Invoke("decision")
            SELF:Control(JournalPhase.Committed)
            SELF:_decisionPending := FALSE
        CATCH original AS Exception
            LOCAL committed AS LOGIC
            TRY
                committed := SELF:Resolve()
            CATCH failure AS Exception
                THROW AggregateException{"Unresolved commit in " + SELF:_log:Name, <Exception>{original, failure}}
            END TRY
            IF !committed
                THROW
            ENDIF
        END TRY
        RETURN

    INTERNAL METHOD Resolve() AS LOGIC
        _probe?:Invoke("resolve")
        Sync(SELF:_log)
        VAR expectedEnd := SELF:_end
        VAR expectedCount := SELF:_count
        VAR expectedDigest := SELF:_digest
        VAR expectedGeneration := SELF:_generation
        TRY
            SELF:ReadControl()
            IF SELF:_end != expectedEnd .OR. SELF:_count != expectedCount .OR. !SELF:_digest:SequenceEqual(expectedDigest) .OR. ;
                    (SELF:_phase != JournalPhase.Committed .AND. SELF:_phase != JournalPhase.Publishing) .OR. ;
                    SELF:_generation < expectedGeneration - 1 .OR. SELF:_generation > expectedGeneration
                THROW SELF:Invalid("Inconsistent commit decision")
            ENDIF
            SELF:VerifyEntries(NULL)
            FOREACH VAR full IN SELF:_tables
                SELF:CheckMarker(full, TRUE)
            NEXT
            SELF:_decisionPending := FALSE
            RETURN SELF:_phase == JournalPhase.Committed
        FINALLY
            IF SELF:_decisionPending
                SELF:_end := expectedEnd
                SELF:_count := expectedCount
                SELF:_digest := expectedDigest
                SELF:_generation := expectedGeneration
            ENDIF
        END TRY

    INTERNAL METHOD MarkRestored() AS VOID
        SELF:Control(JournalPhase.Restored)
        RETURN

    PRIVATE METHOD CheckMarker(full AS STRING, required AS LOGIC) AS LOGIC
        VAR marker := full + ".xs-pending"
        TRY
            SELF:Validate(marker)
        CATCH AS FileNotFoundException WHEN !required
            RETURN FALSE
        END TRY
        USING VAR source := FileStream{marker, FileMode.Open, FileAccess.Read, FileShare.Read}
        IF source:Length != 16 .OR. !BinaryReader{source}:ReadBytes(16):SequenceEqual(SELF:_id:ToByteArray())
            THROW SELF:Invalid("Wrong transaction marker " + marker)
        ENDIF
        RETURN TRUE

    INTERNAL METHOD Clear() AS VOID
        IF SELF:Initializing .AND. SELF:_activating
            // Only a failed transition to Publishing can leave a control
            // suggesting undo. Earlier preparation has no published writes.
            Sync(SELF:_log)
            SELF:Control(JournalPhase.Preparing)
        ENDIF
        IF SELF:_phase == JournalPhase.Publishing .OR. SELF:_decisionPending
            THROW SELF:Invalid("Transaction is not finalized")
        ENDIF
        JournalBytes := SELF:_end
        _probe?:Invoke("cleanup")
        FOREACH VAR full IN SELF:_tables
            IF SELF:CheckMarker(full, FALSE)
                File.Delete(full + ".xs-pending")
                _probe?:Invoke("marker.deleted")
            ENDIF
        NEXT
        _probe?:Invoke("truncate")
        SELF:_log:SetLength(0)
        Sync(SELF:_log)
        RETURN

    INTERNAL METHOD RetryClear() AS VOID
        // The original stream may already be disposed and another transaction
        // may have completed or taken ownership of this root.
        USING VAR current := DurableUndo{SELF:_root}
        IF current:_id == SELF:_id .AND. current:_generation > 0
            IF current:_phase == JournalPhase.Publishing
                THROW current:Invalid("Cleanup cannot replay publication")
            ENDIF
            current:Recover()
        ENDIF
        RETURN

    PUBLIC METHOD Dispose() AS VOID
        SELF:_log:Dispose()
        RETURN

    // Each digest includes all preceding frame hashes. Unsealed trailing
    // writes are never replayed and may be discarded after recovery.
    PRIVATE METHOD VerifyEntries(visit AS Action<STRING, UINT64, INT64, INT64, INT64, INT>) AS VOID
        VAR reader := BinaryReader{SELF:_log}
        USING VAR sha := SHA256.Create()
        VAR digest := BYTE[]{32}
        VAR files := Dictionary<STRING, UINT64>{StringComparer.OrdinalIgnoreCase}
        VAR tables := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL count := 0 AS INT
        LOCAL images := FALSE AS LOGIC
        SELF:_log:Position := StartOffset
        DO WHILE SELF:_log:Position < SELF:_end
            VAR size := reader:ReadInt32()
            IF size < 25 .OR. size > MaxFrame .OR. size > SELF:_end - SELF:_log:Position - 32
                THROW SELF:Invalid("Invalid frame length")
            ENDIF
            VAR start := SELF:_log:Position
            VAR data := reader:ReadBytes(size)
            VAR checksum := sha:ComputeHash(data)
            IF !checksum:SequenceEqual(reader:ReadBytes(32))
                THROW SELF:Invalid("Corrupt journal entry")
            ENDIF
            digest := Chain(sha, digest, checksum)
            count++
            USING VAR buffer := MemoryStream{data}
            VAR item := BinaryReader{buffer}
            VAR relative := item:ReadString()
            VAR full := Path.GetFullPath(Path.Combine(SELF:_root, relative))
            IF Path.IsPathRooted(relative) .OR. !full:StartsWith(SELF:_root, StringComparison.OrdinalIgnoreCase) .OR. ;
                    full:Substring(SELF:_root:Length) != relative .OR. relative:Contains(":")
                THROW SELF:Invalid("Unsafe journal path " + relative)
            ENDIF
            VAR id := item:ReadUInt64()
            VAR original := item:ReadInt64()
            VAR offset := item:ReadInt64()
            VAR length := (INT)(size - buffer:Position)
            IF original == -1
                IF files:Count != 0 .OR. id != 0 .OR. offset != 0 .OR. length != 0 .OR. !tables:Add(full)
                    THROW SELF:Invalid("Invalid participant " + full)
                ENDIF
            ELSEIF original == -2
                IF images .OR. id == 0 .OR. offset != 0 .OR. length != 0 .OR. files:ContainsKey(full)
                    THROW SELF:Invalid("Invalid file registration " + full)
                ENDIF
                files:Add(full, id)
            ELSE
                images := TRUE
                IF !files:TryGetValue(full, OUT VAR registered) .OR. registered != id .OR. offset < 0 .OR. original < 0 .OR. ;
                        (length > 0 .AND. offset > original - length)
                    THROW SELF:Invalid("Invalid restore target " + full)
                ENDIF
            ENDIF
            visit?:Invoke(full, id, original, offset, start + buffer:Position, length)
        ENDDO
        IF count != SELF:_count .OR. !digest:SequenceEqual(SELF:_digest) .OR. ;
                (SELF:_phase != JournalPhase.Preparing .AND. (tables:Count == 0 .OR. !tables:IsSubsetOf(files:Keys)))
            THROW SELF:Invalid("Incomplete transaction journal")
        ENDIF
        RETURN

    INTERNAL METHOD Recover() AS VOID
        IF SELF:_generation == 0
            RETURN
        ENDIF
        // A previous process may have died between writing and flushing its decision.
        Sync(SELF:_log)
        VAR handles := Dictionary<STRING, FileStream>{StringComparer.OrdinalIgnoreCase}
        VAR entries := Stack<Tuple<FileStream, INT64, INT64, INT64, INT>>{}
        VAR undo := SELF:_phase == JournalPhase.Publishing
        TRY
            SELF:VerifyEntries({full, id, original, offset, start, length =>
                IF original == -1
                    SELF:_tables:Add(full)
                    SELF:CheckMarker(full, undo)
                ENDIF
                IF undo
                    IF !handles:TryGetValue(full, OUT VAR stream)
                        SELF:Validate(full)
                        stream := FileStream{full, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                        handles:Add(full, stream)
                    ENDIF
                    IF original == -1
                        stream:Lock(281474976710656L, 1)
                    ELSEIF original == -2
                        IF Identity(stream) != id
                            THROW SELF:Invalid("Replaced transaction file " + full)
                        ENDIF
                    ELSE
                        entries:Push(Tuple.Create(stream, original, offset, start, length))
                    ENDIF
                ENDIF
            })
            IF undo
                VAR reader := BinaryReader{SELF:_log}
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
                    Sync(target)
                NEXT
                SELF:MarkRestored()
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
