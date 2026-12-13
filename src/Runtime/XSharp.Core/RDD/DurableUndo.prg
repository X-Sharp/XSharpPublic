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

// One coordinator per transaction. Three independently checksummed control copies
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
    PRIVATE INITONLY _volume AS STRING
    PRIVATE _log AS FileStream
    PRIVATE INITONLY _owner AS STRING
    PRIVATE CONST Suffix := ".xs-pending" AS STRING
    PRIVATE _manifest AS BYTE[]
    PRIVATE _installed AS LOGIC
    PRIVATE INITONLY _members := List<STRING>{} AS List<STRING>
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

    PRIVATE STATIC METHOD Volume(full AS STRING) AS STRING
        IF Environment.OSVersion:Platform != PlatformID.Win32NT .OR. full:StartsWith("\") .OR. ;
                !Path.IsPathRooted(full) .OR. full:IndexOf(c':', 2) >= 0 .OR. Path.GetFullPath(full) != full
            THROW InvalidDataException{"Invalid transaction path " + full}
        ENDIF
        VAR drive := DriveInfo{Path.GetPathRoot(full)}
        IF drive:DriveType != DriveType.Fixed .OR. drive:DriveFormat != "NTFS"
            THROW IOException{"Unsupported transaction volume " + full}
        ENDIF
        RETURN drive:Name

    PRIVATE METHOD Validate(fileName AS STRING) AS STRING
        VAR full := Path.GetFullPath(fileName)
        IF !full:StartsWith(SELF:_volume, StringComparison.OrdinalIgnoreCase) .OR. full:IndexOf(c':', 2) >= 0
            THROW InvalidDataException{"Outside transaction volume " + full}
        ENDIF
        CheckPath(full)
        RETURN full

    PRIVATE STATIC METHOD CheckPath(full AS STRING) AS VOID
        VAR part := full
        DO WHILE !String.IsNullOrEmpty(part)
            IF File.GetAttributes(part):HasFlag(FileAttributes.ReparsePoint)
                THROW InvalidDataException{"Unsafe transaction path " + part}
            ENDIF
            part := Path.GetDirectoryName(part)
        ENDDO
        RETURN

    INTERNAL CONSTRUCTOR(owner AS STRING, creating AS LOGIC)
        SELF:_owner := owner
        SELF:_volume := Volume(owner)
        SELF:Validate(owner)
        VAR name := owner + Suffix
        IF creating
            SELF:_id := Guid.NewGuid()
            SELF:_log := FileStream{name + "." + SELF:_id:ToString("N"), FileMode.CreateNew, FileAccess.ReadWrite, FileShare.Delete}
            RETURN
        ENDIF
        SELF:Validate(name)
        SELF:_log := FileStream{name, FileMode.Open, FileAccess.ReadWrite, FileShare.Delete}
        TRY
            Identity(SELF:_log)
            SELF:ReadControl()
            SELF:_installed := TRUE
        CATCH
            SELF:Dispose()
            THROW
        END TRY

    // A locator authorizes exactly one local file in one sealed manifest.
    PRIVATE METHOD Locator(full AS STRING) AS BYTE[]
        USING VAR buffer := MemoryStream{}
        VAR writer := BinaryWriter{buffer}
        writer:Write(Magic)
        writer:Write(SELF:_tables:First())
        writer:Write(full)
        writer:Write(SELF:_id:ToByteArray())
        writer:Write(SELF:_manifest)
        USING VAR sha := SHA256.Create()
        writer:Write(sha:ComputeHash(buffer:ToArray()))
        RETURN buffer:ToArray()

    INTERNAL STATIC METHOD RecoverTable(full AS STRING) AS VOID
        VAR name := full + Suffix
        TRY
            File.GetAttributes(name)
        CATCH AS FileNotFoundException
            RETURN
        END TRY
        VAR root := Volume(full)
        CheckPath(name)
        LOCAL owner := full AS STRING
        BEGIN USING VAR source := FileStream{name, FileMode.Open, FileAccess.Read, FileShare.Read}
            Identity(source)
            IF source:Length < StartOffset
                VAR reader := BinaryReader{source}
                IF source:Length < 86 .OR. reader:ReadInt32() != Magic
                    THROW InvalidDataException{"Invalid transaction marker " + name}
                ENDIF
                source:Position := 0
                VAR payload := reader:ReadBytes((INT)source:Length - 32)
                USING VAR sha := SHA256.Create()
                IF !sha:ComputeHash(payload):SequenceEqual(reader:ReadBytes(32))
                    THROW InvalidDataException{"Corrupt transaction marker " + name}
                ENDIF
                source:Position := 4
                owner := reader:ReadString()
                IF !owner:StartsWith(root, StringComparison.OrdinalIgnoreCase) .OR. ;
                        !String.Equals(reader:ReadString(), full, StringComparison.OrdinalIgnoreCase) .OR. ;
                        !String.Equals(Path.GetExtension(owner), ".dbf", StringComparison.OrdinalIgnoreCase)
                    THROW InvalidDataException{"Invalid coordinator for " + name}
                ENDIF
            ENDIF
        END USING
        USING VAR journal := DurableUndo{owner, FALSE}
        journal:Recover(full)
        RETURN

    PRIVATE METHOD Invalid(reason AS STRING) AS InvalidDataException
        RETURN InvalidDataException{reason + " in " + SELF:_owner + Suffix + " (" + SELF:_id:ToString() + ")"}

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
        SELF:Initializing := TRUE
        VAR unique := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR stream IN files
            SELF:Validate(stream:Name)
            IF !unique:Add(stream:Name) .OR. File.Exists(stream:Name + Suffix)
                THROW IOException{"Duplicate or pending transaction file " + stream:Name}
            ENDIF
            SELF:_streams[stream] := Identity(stream)
            IF !String.Equals(stream:Name, SELF:_owner, StringComparison.OrdinalIgnoreCase)
                SELF:_members:Add(stream:Name)
            ENDIF
        NEXT
        FlushCount := 0
        _probe?:Invoke("initialize")
        SELF:_log:SetLength(StartOffset)
        SELF:Control(JournalPhase.Preparing)
        FOREACH VAR item IN paths
            VAR full := item
            SELF:Append(full, 0, -1, 0, NULL)
            SELF:_tables:Add(full)
        NEXT
        FOREACH VAR stream IN files
            SELF:Append(stream:Name, SELF:_streams[stream], -2, 0, NULL)
        NEXT
        Sync(SELF:_log)
        SELF:Control(JournalPhase.Preparing)
        SELF:_manifest := SELF:_digest
        VAR name := SELF:_owner + Suffix
        File.Move(SELF:_log:Name, name)
        SELF:_installed := TRUE
        _probe?:Invoke("coordinator.created")
        FOREACH VAR full IN SELF:_members
            VAR temp := full + Suffix + "." + SELF:_id:ToString("N")
            VAR bytes := SELF:Locator(full)
            USING VAR marker := FileStream{temp, FileMode.CreateNew, FileAccess.Write, FileShare.Delete}
            TRY
                marker:Write(bytes, 0, bytes:Length)
                Sync(marker)
                _probe?:Invoke("marker.staged")
                File.Move(temp, full + Suffix)
            CATCH
                File.Delete(temp)
                THROW
            END TRY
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
        writer:Write(full:Substring(SELF:_volume:Length))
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
            FOREACH VAR full IN SELF:_members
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
        VAR marker := full + Suffix
        TRY
            SELF:Validate(marker)
        CATCH AS FileNotFoundException WHEN !required
            RETURN FALSE
        END TRY
        USING VAR source := FileStream{marker, FileMode.Open, FileAccess.Read, FileShare.Read}
        Identity(source)
        VAR expected := SELF:Locator(full)
        IF source:Length != expected:Length .OR. !BinaryReader{source}:ReadBytes(expected:Length):SequenceEqual(expected)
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
        IF SELF:_installed
            // Clear auxiliary markers before reopening their DBFs to other writers.
            VAR tables := HashSet<STRING>{SELF:_tables, StringComparer.OrdinalIgnoreCase}
            FOREACH VAR full IN SELF:_members:OrderBy({path => tables:Contains(path)})
                IF SELF:CheckMarker(full, FALSE)
                    File.Delete(full + Suffix)
                    _probe?:Invoke("marker.deleted")
                ENDIF
            NEXT
            _probe?:Invoke("truncate")
            File.Delete(SELF:_owner + Suffix)
        ELSE
            File.Delete(SELF:_log:Name)
        ENDIF
        RETURN

    INTERNAL METHOD RetryClear() AS VOID
        IF !SELF:_installed
            File.Delete(SELF:_log:Name)
            RETURN
        ENDIF
        TRY
            File.GetAttributes(SELF:_owner + Suffix)
        CATCH AS FileNotFoundException
            RETURN
        END TRY
        USING VAR current := DurableUndo{SELF:_owner, FALSE}
        IF current:_id == SELF:_id
            IF current:_phase == JournalPhase.Publishing
                THROW current:Invalid("Cleanup cannot replay publication")
            ENDIF
            current:Recover(SELF:_owner)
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
            VAR full := Path.GetFullPath(Path.Combine(SELF:_volume, relative))
            IF Path.IsPathRooted(relative) .OR. !full:StartsWith(SELF:_volume, StringComparison.OrdinalIgnoreCase) .OR. ;
                    full:Substring(SELF:_volume:Length) != relative .OR. relative:Contains(":")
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
                SELF:_manifest := digest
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

    INTERNAL METHOD Recover(trigger AS STRING) AS VOID
        IF SELF:_generation == 0
            RETURN
        ENDIF
        VAR handles := Dictionary<STRING, FileStream>{StringComparer.OrdinalIgnoreCase}
        VAR entries := Stack<Tuple<STRING, INT64, INT64, INT64, INT>>{}
        VAR undo := SELF:_phase == JournalPhase.Publishing
        VAR files := Dictionary<STRING, UINT64>{StringComparer.OrdinalIgnoreCase}
        TRY
            SELF:VerifyEntries({full, id, original, offset, start, length =>
                IF original == -1
                    SELF:_tables:Add(full)
                ELSEIF original == -2
                    files:Add(full, id)
                    IF !String.Equals(full, SELF:_owner, StringComparison.OrdinalIgnoreCase)
                        SELF:_members:Add(full)
                    ENDIF
                ELSEIF undo
                    entries:Push(Tuple.Create(full, original, offset, start, length))
                ENDIF
            })
            IF SELF:_tables:Count == 0 .OR. !String.Equals(SELF:_tables:First(), SELF:_owner, StringComparison.OrdinalIgnoreCase) .OR. ;
                    !SELF:_tables:Contains(trigger, StringComparer.OrdinalIgnoreCase) .OR. !files:ContainsKey(SELF:_owner)
                THROW SELF:Invalid("Wrong journal owner or participant")
            ENDIF
            FOREACH VAR full IN SELF:_members
                SELF:CheckMarker(full, undo .OR. String.Equals(full, trigger, StringComparison.OrdinalIgnoreCase))
            NEXT
            Sync(SELF:_log)
            IF undo
                FOREACH VAR full IN SELF:_tables:Concat(SELF:_members):Distinct(StringComparer.OrdinalIgnoreCase)
                    SELF:Validate(full)
                    VAR stream := FileStream{full, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                    handles:Add(full, stream)
                    IF Identity(stream) != files[full]
                        THROW SELF:Invalid("Replaced transaction file " + full)
                    ENDIF
                    IF SELF:_tables:Contains(full, StringComparer.OrdinalIgnoreCase)
                        stream:Lock(281474976710656L, 1)
                    ENDIF
                NEXT
                VAR reader := BinaryReader{SELF:_log}
                FOREACH VAR entry IN entries
                    VAR target := handles[entry:Item1]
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
