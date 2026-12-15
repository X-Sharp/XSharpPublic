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
    MEMBER Preparing := 0
    MEMBER Publishing := 1
    MEMBER Committed := 2
    MEMBER Restored := 3
END ENUM

// One coordinator per transaction. Three independently checksummed control copies
// describe the same sealed prefix of a transaction.
INTERNAL SEALED PARTIAL CLASS DurableUndo IMPLEMENTS IDisposable
    [ThreadStatic];
    PRIVATE STATIC _probe AS Action<STRING>
    INTERNAL STATIC METHOD SetProbe(callback AS Action<STRING>) AS VOID
        _probe := callback
        RETURN

    PRIVATE CONST StartOffset := 3 * JournalFormat.Sector AS INT
    PRIVATE _header AS BYTE[]
    PRIVATE INITONLY _volume AS STRING
    PRIVATE _log AS FileStream
    PRIVATE INITONLY _owner AS STRING
    PRIVATE CONST Suffix := ".xs-pending" AS STRING
    PRIVATE _manifest AS BYTE[]
    PRIVATE _installed AS LOGIC
    PRIVATE INITONLY _members := List<STRING>{} AS List<STRING>
    PRIVATE INITONLY _tables := List<STRING>{} AS List<STRING>
    PRIVATE INITONLY _streams := Dictionary<FileStream, INT>{} AS Dictionary<FileStream, INT>
    PRIVATE INITONLY _extended := HashSet<FileStream>{} AS HashSet<FileStream>
    PRIVATE _generation AS INT64
    PRIVATE _end := (INT64)StartOffset AS INT64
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

    INTERNAL STATIC METHOD Identity(stream AS FileStream) AS UINT64
        RETURN HandleIdentity(stream:SafeFileHandle, stream:Name)

    INTERNAL STATIC METHOD HandleIdentity(handle AS SafeFileHandle, name AS STRING) AS UINT64
        VAR info := DWORD[]{13}
        IF !GetFileInformationByHandle(handle, info) .OR. info[10] != 1 .OR. (info[0] & 1024u) != 0
            THROW IOException{"Cannot verify unique file identity " + name}
        ENDIF
        RETURN ((UINT64)info[11] << 32) + info[12]

    PRIVATE _preparation AS JournalPreparation
    INTERNAL STATIC METHOD PreparationProbe(step AS STRING) AS VOID
        _probe?:Invoke(step)
        RETURN

    INTERNAL STATIC METHOD Volume(full AS STRING) AS STRING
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

    INTERNAL STATIC METHOD CheckPath(full AS STRING) AS VOID
        VAR part := full
        DO WHILE !String.IsNullOrEmpty(part)
            IF File.GetAttributes(part):HasFlag(FileAttributes.ReparsePoint)
                THROW InvalidDataException{"Unsafe transaction path " + part}
            ENDIF
            part := Path.GetDirectoryName(part)
        ENDDO
        RETURN

    INTERNAL CONSTRUCTOR(owner AS STRING, creating AS LOGIC, prep := NULL AS JournalPreparation)
        SELF:_owner := owner
        SELF:_volume := Volume(owner)
        SELF:Validate(Path.GetDirectoryName(owner))
        VAR name := owner + Suffix
        IF creating
            IF prep == NULL
                prep := JournalPreparation.Start(owner, Guid.NewGuid(), FALSE)
            ENDIF
            SELF:_preparation := prep
            SELF:_id := prep:Token
            TRY
                SELF:_log := FileStream{prep:Coordinator, FileMode.CreateNew, FileAccess.ReadWrite, FileShare.Delete}
                prep:Register(1, SELF:_log)
                RETURN
            CATCH
                SELF:_log?:Dispose()
                prep:Cancel()
                THROW
            END TRY
        ENDIF
        SELF:Validate(name)
        SELF:_log := FileStream{name, FileMode.Open, FileAccess.ReadWrite, FileShare.Delete}
        TRY
            Identity(SELF:_log)
            SELF:ReadControl()
            SELF:_schema := BitConverter.ToInt32(SELF:_header, 24) == JournalFormat.Ddl
            SELF:_installed := TRUE
        CATCH
            SELF:Dispose()
            THROW
        END TRY

    // A locator authorizes exactly one local file in one sealed manifest.
    PRIVATE METHOD Locator(full AS STRING) AS BYTE[]
        USING VAR buffer := MemoryStream{}
        JournalFormat.WriteHeader(buffer, JournalFormat.Locator, SELF:_id, IIF(SELF:_schema, JournalFormat.Ddl, JournalFormat.Dml))
        VAR writer := BinaryWriter{buffer}
        JournalFormat.WritePath(writer, SELF:_tables:First())
        JournalFormat.WritePath(writer, full)
        writer:Write(SELF:_manifest)
        RETURN JournalFormat.Finish(buffer)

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
            IF source:Length < 4
                THROW InvalidDataException{"Truncated journal " + name}
            ENDIF
            VAR signature := BinaryReader{source}:ReadInt32()
            IF signature == 1481856002 .OR. signature == 1481856001 .OR. source:Length == 16
                THROW InvalidDataException{"Pre-production journal, recover with the originating runtime before upgrading " + name}
            ENDIF
            IF signature == JournalFormat.Locator
                source:Position := 0
                owner := JournalFormat.ReadLocator(source, full, NULL, NULL)
                IF !owner:StartsWith(root, StringComparison.OrdinalIgnoreCase) .OR. ;
                        !String.Equals(Path.GetExtension(owner), ".dbf", StringComparison.OrdinalIgnoreCase)
                    THROW InvalidDataException{"Invalid coordinator for " + name}
                ENDIF
            ENDIF
        END USING
        LOCAL token AS Guid
        BEGIN USING VAR journal := DurableUndo{owner, FALSE}
            token := journal:_id
            journal:Recover(full)
        END USING
        IF !String.Equals(owner, full, StringComparison.OrdinalIgnoreCase)
            JournalPreparation.Recover(owner, token)
        ENDIF
        RETURN

    PRIVATE METHOD Invalid(reason AS STRING) AS InvalidDataException
        RETURN InvalidDataException{reason + " in " + SELF:_owner + Suffix + " (" + SELF:_id:ToString() + ")"}

    // Never use an older majority if there is evidence of a newer decision.
    PRIVATE METHOD ReadControl() AS VOID
        LOCAL latest := 0L AS INT64
        LOCAL copies := 0 AS INT
        LOCAL winner := NULL AS BYTE[]
        FOR VAR slot := 0 TO 2
            SELF:_log:Position := slot * JournalFormat.Sector
            VAR data := JournalFormat.ReadHeader(SELF:_log, FALSE, SELF:_owner + Suffix)
            IF data == NULL
                LOOP
            ENDIF
            IF SELF:_header != NULL .AND. (!SELF:_header:Take(44):SequenceEqual(data:Take(44)) .OR. ;
                    !SELF:_header:Skip(JournalFormat.ControlSize):SequenceEqual(data:Skip(JournalFormat.ControlSize)))
                THROW SELF:Invalid("Conflicting journal headers")
            ENDIF
            SELF:_header := data
            VAR serial := BitConverter.ToInt64(data, 44)
            VAR transactionId := Guid{data:Skip(28):Take(16):ToArray()}
            IF serial <= 0 .OR. transactionId == Guid.Empty .OR. (SELF:_id != Guid.Empty .AND. transactionId != SELF:_id)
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
        SELF:_end := BitConverter.ToInt64(winner, 52)
        SELF:_count := BitConverter.ToInt32(winner, 60)
        SELF:_phase := (JournalPhase)BitConverter.ToInt32(winner, 64)
        SELF:_digest := winner:Skip(68):Take(32):ToArray()
        IF SELF:_end < StartOffset .OR. SELF:_end > SELF:_log:Length .OR. SELF:_count < 0 .OR. ;
                !Enum.IsDefined(TYPEOF(JournalPhase), SELF:_phase)
            THROW SELF:Invalid("Invalid control fields")
        ENDIF
        RETURN

    PRIVATE METHOD Control(phase AS JournalPhase) AS VOID
        USING VAR buffer := MemoryStream{}
        JournalFormat.WriteHeader(buffer, JournalFormat.Coordinator, SELF:_id, IIF(SELF:_schema, JournalFormat.Ddl, JournalFormat.Dml))
        IF SELF:_header != NULL
            buffer:Position := 0
            buffer:Write(SELF:_header, 0, SELF:_header:Length)
            buffer:Position := 44
        ENDIF
        VAR writer := BinaryWriter{buffer}
        SELF:_generation++
        writer:Write(SELF:_generation)
        writer:Write(SELF:_end)
        writer:Write(SELF:_count)
        writer:Write((INT)phase)
        writer:Write(SELF:_digest)
        VAR bytes := JournalFormat.Finish(buffer)
        IF SELF:_header == NULL
            SELF:_header := bytes:Take(JournalFormat.ControlSize):ToArray()
        ENDIF
        FOR VAR slot := 0 TO 2
            SELF:_log:Position := slot * JournalFormat.Sector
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

    INTERNAL METHOD Begin(paths AS IEnumerable<STRING>, files AS Dictionary<FileStream, STRING>) AS VOID
        SELF:Initializing := TRUE
        VAR unique := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR stream IN files:Keys
            SELF:Validate(stream:Name)
            IF !String.Equals(stream:Name, SELF:_owner, StringComparison.OrdinalIgnoreCase) .AND. File.Exists(stream:Name + JournalPreparation.Suffix)
                JournalPreparation.Recover(stream:Name)
            ENDIF
            IF !unique:Add(stream:Name) .OR. File.Exists(stream:Name + Suffix)
                THROW IOException{"Duplicate or pending transaction file " + stream:Name}
            ENDIF
            SELF:_streams[stream] := SELF:_streams:Count + 1
            IF !String.Equals(stream:Name, SELF:_owner, StringComparison.OrdinalIgnoreCase)
                SELF:_members:Add(stream:Name)
            ENDIF
        NEXT
        _probe?:Invoke("initialize")
        SELF:_log:SetLength(StartOffset)
        SELF:Control(JournalPhase.Preparing)
        SELF:_tables:AddRange(paths)
        VAR owners := Dictionary<STRING, INT>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR stream IN files:Keys:OrderBy({file => files[file] != NULL}):ThenBy({file => file:Name}, StringComparer.OrdinalIgnoreCase)
            VAR number := SELF:_streams[stream]
            VAR table := files[stream] == NULL
            IF table
                owners:Add(stream:Name, number)
            ENDIF
            VAR owner := IIF(table, number, owners[files[stream]])
            USING VAR record := MemoryStream{}
            VAR writer := BinaryWriter{record}
            writer:Write((INT)IIF(table, JournalRecord.TableFile, JournalRecord.AuxiliaryFile))
            writer:Write(0)
            writer:Write(number)
            writer:Write(owner)
            writer:Write(Identity(stream))
            JournalFormat.WritePath(writer, stream:Name:Substring(SELF:_volume:Length))
            SELF:Append(record:ToArray())
        NEXT
        Sync(SELF:_log)
        SELF:Control(JournalPhase.Preparing)
        SELF:InstallMarkers()
        RETURN

    PRIVATE METHOD InstallMarkers() AS VOID
        SELF:_manifest := SELF:_digest
        VAR name := SELF:_owner + Suffix
        JournalPreparation.ChangeOwned(SELF:_log:Name, Identity(SELF:_log), name)
        SELF:_installed := TRUE
        _probe?:Invoke("coordinator.moved")
        _probe?:Invoke("coordinator.created")
        FOREACH VAR full IN SELF:_members
            VAR temp := full + Suffix + "." + SELF:_id:ToString("N")
            VAR bytes := SELF:Locator(full)
            USING VAR marker := FileStream{temp, FileMode.CreateNew, FileAccess.Write, FileShare.Delete}
            TRY
                marker:Write(bytes, 0, bytes:Length)
                Sync(marker)
                _probe?:Invoke("marker.staged")
                JournalPreparation.ChangeOwned(temp, Identity(marker), full + Suffix)
            CATCH
                JournalPreparation.ChangeOwned(temp, Identity(marker))
                THROW
            END TRY
            _probe?:Invoke("marker.created")
        NEXT
        SELF:_preparation:Retire()
        SELF:_activating := TRUE
        SELF:Control(JournalPhase.Publishing)
        SELF:Initializing := FALSE
        RETURN

    PRIVATE STATIC METHOD Sync(stream AS FileStream) AS VOID
        stream:Flush(TRUE)
        FlushCount++
        RETURN

    PRIVATE METHOD Append(data AS BYTE[]) AS VOID
        IF data:Length > JournalFormat.MaxFrame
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
        SELF:_digest := JournalFormat.Chain(sha, SELF:_digest, checksum)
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
            USING VAR record := MemoryStream{}
            VAR writer := BinaryWriter{record}
            writer:Write((INT)IIF(bytes == NULL, JournalRecord.OriginalLength, JournalRecord.BeforeImage))
            writer:Write(0)
            writer:Write(id)
            writer:Write(stream:Length)
            IF bytes != NULL
                writer:Write(offset)
                writer:Write(bytes)
            ENDIF
            SELF:Append(record:ToArray())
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
            SELF:VerifyEntries(NULL, NULL)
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

    PRIVATE METHOD CheckMarker(full AS STRING, required AS LOGIC, extra := "" AS STRING, remove := FALSE AS LOGIC) AS LOGIC
        VAR marker := full + Suffix + extra
        TRY
            SELF:Validate(marker)
        CATCH AS FileNotFoundException WHEN !required
            RETURN FALSE
        END TRY
        USING VAR source := FileStream{marker, FileMode.Open, FileAccess.Read, FileShare.Read | FileShare.Delete}
        Identity(source)
        VAR owner := JournalFormat.ReadLocator(source, full, SELF:_header, SELF:_manifest)
        IF !String.Equals(owner, SELF:_owner, StringComparison.OrdinalIgnoreCase)
            THROW SELF:Invalid("Wrong transaction marker " + marker)
        ENDIF
        IF remove
            JournalPreparation.ChangeOwned(marker, Identity(source))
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
            // Constructor failures after coordinator installation also own
            // staged files, even if the SQL caller never received a journal.
            IF SELF:_schema .AND. SELF:Initializing
                SELF:_plan:Cleanup(FALSE)
            ENDIF
            // Clear auxiliary markers before reopening their DBFs to other writers.
            VAR tables := HashSet<STRING>{SELF:_tables, StringComparer.OrdinalIgnoreCase}
            FOREACH VAR full IN SELF:_members:OrderBy({path => tables:Contains(path)})
                IF SELF:_phase == JournalPhase.Preparing
                    VAR extra := "." + SELF:_id:ToString("N")
                    IF File.Exists(full + Suffix + extra)
                        SELF:CheckMarker(full, FALSE, extra, TRUE)
                    ENDIF
                ENDIF
                IF SELF:CheckMarker(full, FALSE, "", TRUE)
                    _probe?:Invoke("marker.deleted")
                ENDIF
            NEXT
            _probe?:Invoke("truncate")
            SELF:_preparation?:Retire()
            JournalPreparation.ChangeOwned(SELF:_owner + Suffix, Identity(SELF:_log))
        ELSE
            SELF:_log:Dispose()
            SELF:_preparation:Cancel()
        ENDIF
        RETURN

    INTERNAL METHOD RetryClear() AS VOID
        IF !SELF:_installed
            JournalPreparation.Recover(SELF:_owner, SELF:_id)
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
        SELF:_preparation?:Dispose()
        SELF:_log:Dispose()
        RETURN

    // Each digest includes all preceding frame hashes. Unsealed trailing
    // writes are never replayed and may be discarded after recovery.
    PRIVATE METHOD VerifyEntries(files AS Dictionary<STRING, UINT64>, entries AS Stack<Tuple<STRING, INT64, INT64, INT64, INT>>) AS VOID
        VAR reader := BinaryReader{SELF:_log}
        USING VAR sha := SHA256.Create()
        VAR digest := BYTE[]{32}
        VAR names := Dictionary<INT, STRING>{}
        VAR paths := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        VAR tables := HashSet<INT>{}
        LOCAL count := 0 AS INT
        LOCAL images := FALSE AS LOGIC
        VAR schema := IIF(SELF:_schema, SchemaManifest{SELF:_owner, SELF:_id}, NULL)
        SELF:_log:Position := StartOffset
        DO WHILE SELF:_log:Position < SELF:_end
            IF SELF:_end - SELF:_log:Position < 44 .OR. count >= SELF:_count
                THROW SELF:Invalid("Truncated or excess record")
            ENDIF
            VAR size := reader:ReadInt32()
            IF size < 8 .OR. size > JournalFormat.MaxFrame .OR. size > SELF:_end - SELF:_log:Position - 32
                THROW SELF:Invalid("Invalid frame length")
            ENDIF
            VAR start := SELF:_log:Position
            VAR data := reader:ReadBytes(size)
            VAR checksum := sha:ComputeHash(data)
            IF !checksum:SequenceEqual(reader:ReadBytes(32))
                THROW SELF:Invalid("Corrupt journal entry")
            ENDIF
            digest := JournalFormat.Chain(sha, digest, checksum)
            count++
            USING VAR buffer := MemoryStream{data}
            VAR item := BinaryReader{buffer}
            VAR kind := (JournalRecord)item:ReadInt32()
            VAR flags := item:ReadInt32()
            IF flags == 1 .AND. (INT)kind >= 32768
                LOOP // Optional metadata remains covered by the sealed digest.
            ENDIF
            IF flags != 0 .OR. (schema == NULL .AND. size < 12)
                THROW SELF:Invalid("Invalid record flags or length")
            ENDIF
            IF schema != NULL
                schema:Read(item, kind, start)
                LOOP
            ENDIF
            VAR number := item:ReadInt32()
            IF kind == JournalRecord.TableFile .OR. kind == JournalRecord.AuxiliaryFile
                IF images .OR. size < 29 .OR. number <= 0 .OR. names:ContainsKey(number)
                    THROW SELF:Invalid("Invalid file registration")
                ENDIF
                VAR owner := item:ReadInt32()
                VAR identity := item:ReadUInt64()
                VAR relative := JournalFormat.ReadPath(item, SELF:_owner)
                VAR full := Path.GetFullPath(Path.Combine(SELF:_volume, relative))
                IF Path.IsPathRooted(relative) .OR. !full:StartsWith(SELF:_volume, StringComparison.OrdinalIgnoreCase) .OR. ;
                        full:Substring(SELF:_volume:Length) != relative .OR. relative:Contains(":") .OR. ;
                        buffer:Position != size .OR. identity == 0 .OR. !paths:Add(full)
                    THROW SELF:Invalid("Invalid transaction file " + relative)
                ENDIF
                IF kind == JournalRecord.TableFile
                    IF owner != number .OR. tables:Count != names:Count
                        THROW SELF:Invalid("Invalid table registration")
                    ENDIF
                    tables:Add(number)
                    IF files != NULL
                        SELF:_tables:Add(full)
                    ENDIF
                ELSEIF !tables:Contains(owner)
                    THROW SELF:Invalid("Unknown table owner")
                ENDIF
                names:Add(number, full)
                IF files != NULL
                    files:Add(full, identity)
                    IF !String.Equals(full, SELF:_owner, StringComparison.OrdinalIgnoreCase)
                        SELF:_members:Add(full)
                    ENDIF
                ENDIF
                SELF:_manifest := digest
            ELSE
                images := TRUE
                IF !(kind == JournalRecord.BeforeImage .AND. size > 28 .OR. kind == JournalRecord.OriginalLength .AND. size == 20)
                    THROW SELF:Invalid("Unsupported or malformed journal record " + kind:ToString())
                ENDIF
                IF !names:TryGetValue(number, OUT VAR target)
                    THROW SELF:Invalid("Unknown file number")
                ENDIF
                VAR original := item:ReadInt64()
                VAR offset := IIF(kind == JournalRecord.BeforeImage, item:ReadInt64(), 0L)
                VAR length := (INT)(size - buffer:Position)
                IF original < length .OR. offset < 0 .OR. offset > original - length
                    THROW SELF:Invalid("Invalid restore target " + target)
                ENDIF
                entries?:Push(Tuple.Create(target, original, offset, start + buffer:Position, length))
            ENDIF
        ENDDO
        IF count != SELF:_count .OR. !digest:SequenceEqual(SELF:_digest) .OR. (schema == NULL .AND. tables:Count == 0)
            THROW SELF:Invalid("Incomplete transaction journal")
        ENDIF
        IF schema != NULL
            schema:Validate()
            SELF:_manifest := digest
            SELF:_plan := schema
        ENDIF
        RETURN

    INTERNAL METHOD Recover(trigger AS STRING) AS VOID
        IF SELF:_generation == 0
            RETURN
        ENDIF
        IF SELF:_schema
            SELF:RecoverSchema(trigger)
            RETURN
        ENDIF
        VAR handles := Dictionary<STRING, FileStream>{StringComparer.OrdinalIgnoreCase}
        VAR entries := Stack<Tuple<STRING, INT64, INT64, INT64, INT>>{}
        VAR undo := SELF:_phase == JournalPhase.Publishing
        VAR files := Dictionary<STRING, UINT64>{StringComparer.OrdinalIgnoreCase}
        TRY
            SELF:VerifyEntries(files, IIF(undo, entries, NULL))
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
