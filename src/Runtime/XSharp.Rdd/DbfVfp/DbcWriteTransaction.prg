//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Security.Cryptography
USING System.Text
USING System.Threading
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

    /// <summary>
    /// DBC-specific coordinator for the generic RDD file mutation observer.
    /// The caller must enlist every workarea that can be changed before the first write.
    /// </summary>
    INTERNAL SEALED CLASS DbcWriteTransaction
        PRIVATE CONST JournalVersion := 2 AS INT
        INTERNAL CONST MaxParticipantCount := 4096 AS INT

        INTERNAL METHOD Begin(databasePath AS STRING, areas AS IRdd[]) AS DbcWriteTransactionScope
            IF String.IsNullOrWhiteSpace(databasePath)
                THROW ArgumentException{"A DBC path is required.", nameof(databasePath)}
            ENDIF
            IF areas == NULL .OR. areas:Length == 0
                THROW ArgumentException{"At least one DBFVFP workarea must be enlisted.", nameof(areas)}
            ENDIF

            VAR fullDatabasePath := Path.GetFullPath(databasePath)
            IF FileMutationRegistry.IsDatabaseActive(fullDatabasePath)
                THROW InvalidOperationException{"A DBC transaction is already active. Create a nested scope from the existing transaction."}
            ENDIF
            RecoverDatabase(fullDatabasePath)
            RETURN DbcWriteTransactionScope{SELF, fullDatabasePath, SELF:NormalizeAreas(fullDatabasePath, areas)}

        INTERNAL METHOD BeginExplicit(databasePath AS STRING, area AS IRdd) AS DbcWriteTransactionScope
            IF String.IsNullOrWhiteSpace(databasePath) .OR. area == NULL
                THROW ArgumentException{"A DBC path and workarea are required."}
            ENDIF
            VAR fullDatabasePath := Path.GetFullPath(databasePath)
            IF FileMutationRegistry.IsDatabaseActive(fullDatabasePath)
                THROW InvalidOperationException{"A DBC transaction is already active."}
            ENDIF
            RecoverDatabase(fullDatabasePath)
            RETURN DbcWriteTransactionScope{SELF, fullDatabasePath, SELF:NormalizeAreas(fullDatabasePath, {area}), FALSE, FALSE}

        INTERNAL METHOD NormalizeAreas(databasePath AS STRING, areas AS IRdd[]) AS IRdd[]
            VAR unique := List<KeyValuePair<STRING,IRdd>>{}
            FOREACH VAR area IN areas
                IF area == NULL
                    THROW ArgumentException{"A transaction workarea cannot be null.", nameof(areas)}
                ENDIF
                VAR areaPath := Path.GetFullPath((STRING)area:Info(DbInfo.DBI_FULLPATH, NULL))
                VAR isDatabase := String.Equals(areaPath, databasePath, StringComparison.OrdinalIgnoreCase)
                LOCAL isLinked := FALSE AS LOGIC
                IF area IS IVfpLinked VAR linked .AND. !String.IsNullOrWhiteSpace(linked:DbcName)
                    isLinked := String.Equals(Path.GetFullPath(linked:DbcName), databasePath, StringComparison.OrdinalIgnoreCase)
                ENDIF
                IF !isDatabase .AND. !isLinked
                    THROW ArgumentException{"Every transaction workarea must belong to the specified DBC.", nameof(areas)}
                ENDIF
                IF !unique:Any({entry => Object.ReferenceEquals(entry:Value, area)})
                    unique:Add(KeyValuePair<STRING,IRdd>{areaPath, area})
                ENDIF
            NEXT
            VAR ordered := unique:OrderBy({entry => entry:Key}, StringComparer.OrdinalIgnoreCase)
            VAR result := List<IRdd>{}
            FOREACH VAR entry IN ordered
                result:Add(entry:Value)
            NEXT
            RETURN result:ToArray()

        INTERNAL METHOD CollectParticipantStreams(areas AS IRdd[]) AS List<KeyValuePair<STRING,FileStream>>
            VAR streams := List<KeyValuePair<STRING,FileStream>>{}
            FOREACH VAR area IN areas
                VAR dbfStream := area:Info(DbInfo.DBI_FILESTREAM, NULL)
                IF dbfStream IS FileStream VAR dbfFileStream
                    streams:Add(KeyValuePair<STRING,FileStream>{FileMutationRegistry.GetFullPath(dbfFileStream), dbfFileStream})
                ENDIF
                VAR memoStream := area:Info(DbInfo.DBI_MEMOSTREAM, NULL)
                IF memoStream IS FileStream VAR memoFileStream
                    streams:Add(KeyValuePair<STRING,FileStream>{FileMutationRegistry.GetFullPath(memoFileStream), memoFileStream})
                ENDIF

                VAR orderInfo := DbOrderInfo{}
                VAR orderCount := Convert.ToInt32(area:OrderInfo(DbOrder_Info.DBOI_ORDERCOUNT, orderInfo))
                FOR LOCAL orderNumber := 1 AS INT TO orderCount
                    orderInfo := DbOrderInfo{}
                    orderInfo:Order := orderNumber
                    VAR indexStream := area:OrderInfo(DbOrder_Info.DBOI_FILESTREAM, orderInfo)
                    IF indexStream IS FileStream VAR indexFileStream
                        streams:Add(KeyValuePair<STRING,FileStream>{FileMutationRegistry.GetFullPath(indexFileStream), indexFileStream})
                    ENDIF
                NEXT
            NEXT
            RETURN streams

        INTERNAL METHOD RecoverForOpen(fileName AS STRING) AS VOID
            IF String.IsNullOrWhiteSpace(fileName)
                RETURN
            ENDIF
            VAR fullPath := Path.GetFullPath(fileName)
            LOCAL dbcPath := fullPath AS STRING
            IF !String.Equals(Path.GetExtension(fullPath), ".dbc", StringComparison.OrdinalIgnoreCase)
                IF !File.Exists(fullPath)
                    RETURN
                ENDIF
                dbcPath := ReadBacklink(fullPath)
                IF String.IsNullOrWhiteSpace(dbcPath)
                    RETURN
                ENDIF
            ENDIF
            IF FileMutationRegistry.IsDatabaseActive(dbcPath)
                RETURN
            ENDIF
            RecoverDatabase(dbcPath)
            RETURN

        INTERNAL STATIC METHOD RecoverDatabase(databasePath AS STRING) AS VOID
            VAR journalPath := GetJournalPath(databasePath)
            VAR mutex := CreateMutex(databasePath)
            LOCAL acquired := FALSE AS LOGIC
            TRY
                TRY
                    acquired := mutex:WaitOne(TimeSpan.FromSeconds(30))
                CATCH AS AbandonedMutexException
                    acquired := TRUE
                END TRY
                IF !acquired
                    THROW IOException{"Timed out waiting for DBC transaction recovery."}
                ENDIF
                IF !File.Exists(journalPath)
                    RETURN
                ENDIF
                VAR journal := ReadJournal(journalPath)
                IF journal:Committed
                    File.Delete(journalPath)
                    RETURN
                ENDIF
                VAR notifications := FileMutationRegistry.PrepareRestore(journal:Participants)
                RestoreJournal(journalPath, journal:RecordOffsets, NULL)
                FileMutationRegistry.CompleteRestore(notifications)
                File.Delete(journalPath)
            FINALLY
                IF acquired
                    mutex:ReleaseMutex()
                ENDIF
                mutex:Dispose()
            END TRY
            RETURN

        PRIVATE STATIC METHOD ReadBacklink(fileName AS STRING) AS STRING
            TRY
                USING VAR stream := FileStream{fileName, FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
                IF stream:Length < 32
                    RETURN String.Empty
                ENDIF
                VAR header := BYTE[]{32}
                stream:Position := 0
                ReadFully(stream, header)
                VAR version := header[0]
                IF version != 0x30 .AND. version != 0x31 .AND. version != 0x32 .AND. version != 0xF5
                    RETURN String.Empty
                ENDIF
                VAR headerLength := BitConverter.ToUInt16(header, 8)
                IF headerLength <= 262 .OR. stream:Length < headerLength
                    RETURN String.Empty
                ENDIF
                VAR backlink := BYTE[]{262}
                stream:Position := headerLength - 262 - 1
                ReadFully(stream, backlink)
                VAR name := Encoding.Default:GetString(backlink):Replace(e"\0", String.Empty)
                name := name:Trim()
                IF String.IsNullOrWhiteSpace(name)
                    RETURN String.Empty
                ENDIF
                IF !Path.IsPathRooted(name)
                    name := Path.Combine(Path.GetDirectoryName(fileName), name)
                ENDIF
                RETURN Path.GetFullPath(name)
            CATCH
                RETURN String.Empty
            END TRY

        INTERNAL STATIC METHOD ReadFully(stream AS Stream, buffer AS BYTE[]) AS VOID
            LOCAL offset := 0 AS INT
            WHILE offset < buffer:Length
                VAR count := stream:Read(buffer, offset, buffer:Length - offset)
                IF count <= 0
                    THROW EndOfStreamException{}
                ENDIF
                offset += count
            END WHILE
            RETURN

        PRIVATE STATIC METHOD GetJournalPath(databasePath AS STRING) AS STRING
            RETURN Path.GetFullPath(databasePath) + ".xsharp-txn"

        INTERNAL STATIC METHOD CreateMutex(databasePath AS STRING) AS Mutex
            LOCAL bytes AS BYTE[]
            BEGIN USING VAR sha := SHA256.Create()
                bytes := sha:ComputeHash(Encoding.UTF8:GetBytes(Path.GetFullPath(databasePath):ToUpperInvariant()))
            END USING
            VAR name := StringBuilder{"XSharp.DBC.Transaction."}
            FOR LOCAL index := 0 AS INT TO 15
                name:Append(bytes[index]:ToString("X2"))
            NEXT
            RETURN Mutex{FALSE, name:ToString()}

        INTERNAL STATIC METHOD RestoreJournal(journalPath AS STRING, offsets AS List<INT64>, openStreams AS Dictionary<STRING,FileStream>) AS VOID
            VAR files := Dictionary<STRING,FileStream>{StringComparer.OrdinalIgnoreCase}
            LOCAL opened AS List<FileStream>
            opened := List<FileStream>{}
            VAR journal := FileStream{journalPath, FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
            TRY
                FOR VAR index := offsets:Count - 1 DOWNTO 0
                    VAR offset := offsets[index]
                    journal:Position := offset
                    VAR reader := BinaryReader{journal, Encoding.UTF8, TRUE}
                    VAR frameLength := reader:ReadInt32()
                    VAR payload := reader:ReadBytes(frameLength)
                    reader:ReadUInt32()
                    VAR payloadReader := BinaryReader{MemoryStream{payload}, Encoding.UTF8}
                    VAR kind := payloadReader:ReadByte()
                    IF kind != 1
                        payloadReader:Dispose()
                        LOOP
                    ENDIF
                    VAR path := payloadReader:ReadString()
                    VAR position := payloadReader:ReadInt64()
                    VAR oldLength := payloadReader:ReadInt64()
                    VAR byteCount := payloadReader:ReadInt32()
                    VAR oldBytes := payloadReader:ReadBytes(byteCount)
                    payloadReader:Dispose()
                    LOCAL stream AS FileStream
                    stream := NULL
                    IF openStreams != NULL .AND. openStreams:TryGetValue(path, OUT VAR openStream)
                        TRY
                            IF openStream:CanWrite
                                stream := openStream
                            ENDIF
                        CATCH
                            stream := NULL
                        END TRY
                    ENDIF
                    IF stream == NULL .AND. !files:TryGetValue(path, OUT stream)
                        stream := FileStream{path, FileMode.Open, FileAccess.ReadWrite, FileShare.ReadWrite}
                        files:Add(path, stream)
                        opened:Add(stream)
                    ENDIF
                    VAR savedPosition := stream:Position
                    TRY
                        VAR requiredLength := Math.Max(oldLength, position + oldBytes:Length)
                        IF stream:Length < requiredLength
                            stream:SetLength(requiredLength)
                        ENDIF
                        IF oldBytes:Length > 0
                            stream:Position := position
                            stream:Write(oldBytes, 0, oldBytes:Length)
                        ENDIF
                        stream:SetLength(oldLength)
                        stream:Flush(TRUE)
                    FINALLY
                        stream:Position := Math.Min(savedPosition, stream:Length)
                    END TRY
                NEXT
            FINALLY
                journal:Dispose()
                FOREACH VAR stream IN opened
                    stream:Dispose()
                NEXT
            END TRY
            RETURN

        INTERNAL STATIC METHOD ReadJournal(journalPath AS STRING) AS DbcJournalReadResult
            VAR offsets := List<INT64>{}
            VAR participants := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
            LOCAL committed := FALSE AS LOGIC
            VAR stream := FileStream{journalPath, FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
            TRY
                VAR reader := BinaryReader{stream, Encoding.UTF8, TRUE}
                VAR magic := reader:ReadBytes(8)
                IF magic:Length != 8 .OR. Encoding.ASCII:GetString(magic) != "XDBCTXN1"
                    THROW InvalidDataException{"Invalid DBC transaction journal header."}
                ENDIF
                VAR journalVersion := reader:ReadInt32()
                IF journalVersion != 1 .AND. journalVersion != JournalVersion
                    THROW InvalidDataException{"Unsupported DBC transaction journal version."}
                ENDIF
                VAR databasePath := Path.GetFullPath(reader:ReadString())
                VAR expectedDatabasePath := Path.GetFullPath(journalPath.Substring(0, journalPath:Length - ".xsharp-txn":Length))
                IF !String.Equals(databasePath, expectedDatabasePath, StringComparison.OrdinalIgnoreCase)
                    THROW InvalidDataException{"DBC transaction journal path does not match its file name."}
                ENDIF
                VAR fileCount := reader:ReadInt32()
                IF fileCount < 1 .OR. fileCount > MaxParticipantCount
                    THROW InvalidDataException{"Invalid DBC transaction participant count."}
                ENDIF
                FOR VAR index := 1 TO fileCount
                    VAR participantPath := Path.GetFullPath(reader:ReadString())
                    IF !participants:Add(participantPath)
                        THROW InvalidDataException{"Duplicate DBC transaction participant."}
                    ENDIF
                    IF !reader:ReadBoolean()
                        THROW InvalidDataException{"Unsupported DBC transaction participant type."}
                    ENDIF
                    IF reader:ReadInt64() < 0
                        THROW InvalidDataException{"Invalid DBC transaction participant length."}
                    ENDIF
                NEXT
                WHILE stream:Position < stream:Length
                    VAR frameStart := stream:Position
                    IF stream:Length - frameStart < 4
                        EXIT
                    ENDIF
                    VAR frameLength := reader:ReadInt32()
                    IF frameLength < 1 .OR. frameLength > 64 * 1024 * 1024
                        THROW InvalidDataException{"Invalid DBC transaction journal record length."}
                    ENDIF
                    IF stream:Length - stream:Position < frameLength + 4
                        EXIT // A torn final frame cannot precede its corresponding data write.
                    ENDIF
                    VAR payloadStart := stream:Position
                    VAR payload := reader:ReadBytes(frameLength)
                    VAR crc := reader:ReadUInt32()
                    IF Crc32(payload) != crc
                        THROW InvalidDataException{"Corrupt DBC transaction journal record."}
                    ENDIF
                    IF payload[0] == 2
                        IF payload:Length != 1 .OR. committed
                            THROW InvalidDataException{"Invalid DBC transaction commit record."}
                        ENDIF
                        committed := TRUE
                    ELSEIF payload[0] == 3
                        IF committed
                            THROW InvalidDataException{"Participant record follows DBC transaction commit."}
                        ENDIF
                        IF journalVersion < 2
                            THROW InvalidDataException{"Unsupported DBC transaction participant record."}
                        ENDIF
                        VAR participantReader := BinaryReader{MemoryStream{payload}, Encoding.UTF8}
                        participantReader:ReadByte()
                        VAR participantPath := Path.GetFullPath(participantReader:ReadString())
                        VAR participantLength := participantReader:ReadInt64()
                        IF participantLength < 0 .OR. participantReader:BaseStream:Position != participantReader:BaseStream:Length .OR. ;
                            !participants:Add(participantPath)
                            participantReader:Dispose()
                            THROW InvalidDataException{"Invalid DBC transaction participant record."}
                        ENDIF
                        participantReader:Dispose()
                    ELSEIF payload[0] == 1
                        IF committed
                            THROW InvalidDataException{"Undo record follows DBC transaction commit."}
                        ENDIF
                        VAR recordReader := BinaryReader{MemoryStream{payload}, Encoding.UTF8}
                        recordReader:ReadByte()
                        VAR recordPath := Path.GetFullPath(recordReader:ReadString())
                        VAR position := recordReader:ReadInt64()
                        VAR oldLength := recordReader:ReadInt64()
                        VAR byteCount := recordReader:ReadInt32()
                        IF !participants:Contains(recordPath) .OR. position < 0 .OR. oldLength < 0 .OR. byteCount < 0 .OR. ;
                            byteCount > payload:Length .OR. position > oldLength .AND. byteCount != 0 .OR. ;
                            byteCount > oldLength - Math.Min(oldLength, position) .OR. ;
                            recordReader:ReadBytes(byteCount):Length != byteCount .OR. recordReader:BaseStream:Position != recordReader:BaseStream:Length
                            recordReader:Dispose()
                            THROW InvalidDataException{"Invalid DBC transaction undo record."}
                        ENDIF
                        recordReader:Dispose()
                        offsets:Add(frameStart)
                    ELSE
                        THROW InvalidDataException{"Unknown DBC transaction journal record."}
                    ENDIF
                    IF stream:Position <= payloadStart
                        THROW InvalidDataException{"Invalid DBC transaction journal position."}
                    ENDIF
                END WHILE
                reader:Dispose()
            FINALLY
                stream:Dispose()
            END TRY
            RETURN DbcJournalReadResult{offsets, committed, participants}

        PRIVATE STATIC METHOD Crc32(bytes AS BYTE[]) AS DWORD
            LOCAL crc := 0xFFFFFFFF AS DWORD
            FOREACH VAR value IN bytes
                crc ^= value
                FOR LOCAL bit := 0 AS INT TO 7
                    IF (crc & 1) != 0
                        crc := (crc >> 1) ^ 0xEDB88320
                    ELSE
                        crc >>= 1
                    ENDIF
                NEXT
            NEXT
            RETURN ~crc

        INTERNAL STATIC METHOD AppendFrame(stream AS FileStream, payload AS BYTE[]) AS INT64
            VAR offset := stream:Length
            stream:Position := offset
            VAR lengthBytes := BitConverter.GetBytes(payload:Length)
            stream:Write(lengthBytes, 0, lengthBytes:Length)
            stream:Write(payload, 0, payload:Length)
            VAR crcBytes := BitConverter.GetBytes(Crc32(payload))
            stream:Write(crcBytes, 0, crcBytes:Length)
            stream:Flush(TRUE)
            RETURN offset

        INTERNAL STATIC METHOD CreateHeader(stream AS FileStream, databasePath AS STRING, files AS IList<KeyValuePair<STRING,INT64>>) AS VOID
            VAR writer := BinaryWriter{stream, Encoding.UTF8, TRUE}
            writer:Write(Encoding.ASCII:GetBytes("XDBCTXN1"))
            writer:Write(JournalVersion)
            writer:Write(databasePath)
            writer:Write(files:Count)
            FOREACH VAR entry IN files
                writer:Write(entry:Key)
                writer:Write(TRUE)
                writer:Write(entry:Value)
            NEXT
            stream:Flush(TRUE)
            writer:Dispose()
            RETURN

    END CLASS

    INTERNAL SEALED CLASS DbcJournalReadResult
        INTERNAL PROPERTY RecordOffsets AS List<INT64> AUTO
        INTERNAL PROPERTY Committed AS LOGIC AUTO
        INTERNAL PROPERTY Participants AS HashSet<STRING> AUTO
        INTERNAL CONSTRUCTOR(offsets AS List<INT64>, committed AS LOGIC, participants AS HashSet<STRING>)
            SELF:RecordOffsets := offsets
            SELF:Committed := committed
            SELF:Participants := participants
            RETURN
    END CLASS

    INTERNAL SEALED CLASS DbcWriteTransactionScope IMPLEMENTS IDisposable, IFileMutationObserver
        PRIVATE CONST MaxUndoChunk := 8 * 1024 * 1024 AS INT
        INTERNAL PROPERTY Coordinator AS DbcWriteTransaction AUTO
        INTERNAL PROPERTY Root AS DbcWriteTransactionScope AUTO
        INTERNAL PROPERTY IsRoot AS LOGIC AUTO
        INTERNAL PROPERTY DatabasePath AS STRING AUTO
        INTERNAL PROPERTY Depth AS INT AUTO
        INTERNAL PROPERTY NestingLevel AS INT AUTO
        INTERNAL PROPERTY IsRestoring AS LOGIC AUTO
        INTERNAL _journalPath AS STRING
        INTERNAL _journal AS FileStream
        INTERNAL _mutex AS Mutex
        INTERNAL _areas AS List<IRdd>
        PRIVATE _areaLocks AS HashSet<IRdd>
        INTERNAL _streams AS Dictionary<STRING,FileStream>
        INTERNAL _participantPaths AS List<STRING>
        INTERNAL _streamRegistrations AS List<IDisposable>
        INTERNAL _databaseRegistration AS IDisposable
        INTERNAL _recordOffsets AS List<INT64>
        INTERNAL _completed AS LOGIC
        PRIVATE _journalSync AS OBJECT
        PRIVATE _areaPositions AS Dictionary<IRdd,DbcTransactionAreaPosition>
        PRIVATE _nestedScopes AS List<DbcWriteTransactionScope>
        PRIVATE _lockAreas AS LOGIC
        PRIVATE _registerStreams AS LOGIC
        PRIVATE _undoStart AS INT
        PRIVATE _savepointPositions AS Dictionary<IRdd,DbcTransactionAreaPosition>

        INTERNAL CONSTRUCTOR(coordinator AS DbcWriteTransaction, databasePath AS STRING, areas AS IRdd[], ;
            lockAreas := TRUE AS LOGIC, registerStreams := TRUE AS LOGIC)
            SELF:Coordinator := coordinator
            SELF:Root := SELF
            SELF:IsRoot := TRUE
            SELF:DatabasePath := databasePath
            SELF:Depth := 1
            SELF:NestingLevel := 1
            SELF:_areas := List<IRdd>{}
            SELF:_areaLocks := HashSet<IRdd>{}
            SELF:_areaPositions := Dictionary<IRdd,DbcTransactionAreaPosition>{}
            SELF:_nestedScopes := List<DbcWriteTransactionScope>{}
            SELF:_lockAreas := lockAreas
            SELF:_registerStreams := registerStreams
            SELF:_streams := Dictionary<STRING,FileStream>{StringComparer.OrdinalIgnoreCase}
            SELF:_participantPaths := List<STRING>{}
            SELF:_streamRegistrations := List<IDisposable>{}
            SELF:_recordOffsets := List<INT64>{}
            SELF:_journalSync := OBJECT{}
            SELF:_journalPath := databasePath + ".xsharp-txn"
            SELF:_mutex := DbcWriteTransaction.CreateMutex(databasePath)
            LOCAL acquired := FALSE AS LOGIC
            TRY
                TRY
                    acquired := SELF:_mutex:WaitOne(TimeSpan.FromSeconds(30))
                CATCH AS AbandonedMutexException
                    acquired := TRUE
                END TRY
                IF !acquired
                    THROW IOException{"Timed out waiting for the DBC transaction lock."}
                ENDIF
                IF File.Exists(SELF:_journalPath)
                    VAR oldJournal := DbcWriteTransaction.ReadJournal(SELF:_journalPath)
                    IF oldJournal:Committed
                        File.Delete(SELF:_journalPath)
                    ELSE
                        VAR notifications := FileMutationRegistry.PrepareRestore(oldJournal:Participants)
                        DbcWriteTransaction.RestoreJournal(SELF:_journalPath, oldJournal:RecordOffsets, NULL)
                        FileMutationRegistry.CompleteRestore(notifications)
                        File.Delete(SELF:_journalPath)
                    ENDIF
                ENDIF
                LOCAL streamEntries := List<KeyValuePair<STRING,FileStream>>{} AS List<KeyValuePair<STRING,FileStream>>
                VAR lockedPaths := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
                FOR LOCAL areaIndex := 0 AS INT TO areas:Length - 1
                    VAR area := areas[areaIndex]
                    SELF:_areas:Add(area)
                    SELF:_areaPositions:Add(area, DbcTransactionAreaPosition{area})
                    VAR areaPath := Path.GetFullPath((STRING)area:Info(DbInfo.DBI_FULLPATH, NULL))
                    IF lockAreas .AND. area:Shared .AND. lockedPaths:Add(areaPath) .AND. !(LOGIC)area:Info(DbInfo.DBI_ISFLOCK, NULL)
                        LOCAL lockInfo := DbLockInfo{} AS DbLockInfo
                        lockInfo:Method := DbLockInfo.LockMethod.File
                        IF !area:Lock(REF lockInfo) .OR. !lockInfo:Result
                            THROW IOException{"Could not lock DBC transaction participant: " + areaPath}
                        ENDIF
                        SELF:_areaLocks:Add(area)
                    ENDIF
                    IF lockAreas .AND. !area:Flush()
                        THROW IOException{"Could not flush DBC transaction participant: " + areaPath}
                    ENDIF
                NEXT

                streamEntries := SELF:Coordinator:CollectParticipantStreams(areas)
                VAR participantLengths := Dictionary<STRING,INT64>{StringComparer.OrdinalIgnoreCase}
                participantLengths:Add(databasePath, FileInfo{databasePath}:Length)
                FOREACH VAR entry IN streamEntries
                    VAR path := Path.GetFullPath(entry:Key)
                    IF !participantLengths:ContainsKey(path)
                        participantLengths:Add(path, entry:Value:Length)
                    ENDIF
                    IF !SELF:_streams:ContainsKey(path)
                        SELF:_streams:Add(path, entry:Value)
                    ENDIF
                NEXT
                VAR headerFiles := List<KeyValuePair<STRING,INT64>>{}
                FOREACH VAR entry IN participantLengths:OrderBy({item => item:Key}, StringComparer.OrdinalIgnoreCase)
                    headerFiles:Add(KeyValuePair<STRING,INT64>{entry:Key, entry:Value})
                    SELF:_participantPaths:Add(entry:Key)
                NEXT
                VAR tempPath := SELF:_journalPath + ".tmp"
                IF File.Exists(tempPath)
                    File.Delete(tempPath)
                ENDIF
                BEGIN USING VAR headerStream := FileStream{tempPath, FileMode.CreateNew, FileAccess.ReadWrite, FileShare.None}
                    DbcWriteTransaction.CreateHeader(headerStream, databasePath, headerFiles)
                END USING
                File.Move(tempPath, SELF:_journalPath)
                SELF:_journal := FileStream{SELF:_journalPath, FileMode.Open, FileAccess.ReadWrite, FileShare.Read}
                VAR seenStreams := HashSet<FileStream>{}
                IF registerStreams
                    FOREACH VAR entry IN streamEntries
                        IF seenStreams:Add(entry:Value)
                            SELF:_streamRegistrations:Add(FileMutationRegistry.RegisterStream(entry:Value, SELF))
                        ENDIF
                    NEXT
                ENDIF
                SELF:_databaseRegistration := FileMutationRegistry.RegisterDatabase(databasePath, SELF)
                RETURN
            CATCH
                IF acquired
                    SELF:ReleaseResources()
                ELSE
                    SELF:_mutex:Dispose()
                ENDIF
                THROW
            END TRY

        INTERNAL CONSTRUCTOR(root AS DbcWriteTransactionScope)
            SELF:Coordinator := root:Root:Coordinator
            SELF:Root := root:Root
            SELF:IsRoot := FALSE
            SELF:DatabasePath := SELF:Root:DatabasePath
            SELF:Root:Depth++
            SELF:NestingLevel := SELF:Root:Depth
            SELF:_undoStart := SELF:Root:_recordOffsets:Count
            SELF:_savepointPositions := Dictionary<IRdd,DbcTransactionAreaPosition>{}
            FOREACH VAR area IN SELF:Root:_areas
                SELF:_savepointPositions:Add(area, DbcTransactionAreaPosition{area})
            NEXT
            SELF:Root:_nestedScopes:Add(SELF)
            RETURN

        INTERNAL METHOD BeginNested() AS DbcWriteTransactionScope
            IF SELF:Root:_completed
                THROW InvalidOperationException{"The DBC transaction has already completed."}
            ENDIF
            RETURN DbcWriteTransactionScope{SELF:Root}

        INTERNAL METHOD ContainsArea(area AS IRdd) AS LOGIC
            RETURN SELF:Root:_areas:Any({item => Object.ReferenceEquals(item, area)})

        INTERNAL METHOD EnlistArea(area AS IRdd) AS VOID
            VAR root := SELF:Root
            IF root:_areas:Any({item => Object.ReferenceEquals(item, area)})
                RETURN
            ENDIF
            root:Coordinator:NormalizeAreas(root:DatabasePath, {area})
            IF root:_lockAreas .AND. !area:Flush()
                THROW IOException{"Could not flush a DBC transaction participant before enlistment."}
            ENDIF
            VAR streams := root:Coordinator:CollectParticipantStreams({area})
            VAR areaPath := Path.GetFullPath((STRING)area:Info(DbInfo.DBI_FULLPATH, NULL))
            IF root:_lockAreas .AND. area:Shared .AND. !(LOGIC)area:Info(DbInfo.DBI_ISFLOCK, NULL)
                IF !root:_areaLocks:Any({lockedArea => String.Equals( ;
                    Path.GetFullPath((STRING)lockedArea:Info(DbInfo.DBI_FULLPATH, NULL)), areaPath, StringComparison.OrdinalIgnoreCase)})
                    LOCAL lockInfo := DbLockInfo{} AS DbLockInfo
                    lockInfo:Method := DbLockInfo.LockMethod.File
                    IF !area:Lock(REF lockInfo) .OR. !lockInfo:Result
                        THROW IOException{"Could not lock DBC transaction participant: " + areaPath}
                    ENDIF
                    root:_areaLocks:Add(area)
                ENDIF
            ENDIF

            FOREACH VAR entry IN streams
                VAR path := Path.GetFullPath(entry:Key)
                IF !root:_participantPaths:Any({item => String.Equals(item, path, StringComparison.OrdinalIgnoreCase)})
                    root:AppendParticipant(path, entry:Value:Length)
                ENDIF
                IF !root:_streams:ContainsKey(path)
                    root:_streams:Add(path, entry:Value)
                    IF root:_registerStreams
                        root:_streamRegistrations:Add(FileMutationRegistry.RegisterStream(entry:Value, root))
                    ENDIF
                ENDIF
            NEXT

            root:_areas:Add(area)
            root:_areaPositions:Add(area, DbcTransactionAreaPosition{area})
            FOREACH VAR nestedScope IN root:_nestedScopes
                IF !nestedScope:_savepointPositions:ContainsKey(area)
                    nestedScope:_savepointPositions:Add(area, DbcTransactionAreaPosition{area})
                ENDIF
            NEXT
            RETURN

        PRIVATE METHOD AppendParticipant(path AS STRING, length AS INT64) AS VOID
            VAR root := SELF:Root
            BEGIN LOCK root:_journalSync
                IF root:_participantPaths:Count >= DbcWriteTransaction.MaxParticipantCount
                    THROW InvalidOperationException{"A DBC transaction cannot enlist more than 4096 files."}
                ENDIF
                VAR payloadStream := MemoryStream{}
                VAR writer := BinaryWriter{payloadStream, Encoding.UTF8, TRUE}
                writer:Write((BYTE)3)
                writer:Write(path)
                writer:Write(length)
                writer:Flush()
                DbcWriteTransaction.AppendFrame(root:_journal, payloadStream:ToArray())
                root:_participantPaths:Add(path)
                writer:Dispose()
                payloadStream:Dispose()
            END LOCK
            RETURN

        PUBLIC METHOD BeforeWrite(path AS STRING, stream AS FileStream, position AS INT64, count AS LONG) AS VOID
            VAR root := SELF:Root
            IF root:IsRestoring .OR. count <= 0
                RETURN
            ENDIF
            VAR fullPath := Path.GetFullPath(path)
            IF !root:_participantPaths:Any({item => String.Equals(item, fullPath, StringComparison.OrdinalIgnoreCase)})
                THROW InvalidDataException{"A DBC transaction write targeted a file that was not enlisted."}
            ENDIF
            VAR oldLength := stream:Length
            VAR available := Math.Max((INT64)0, Math.Min((INT64)count, oldLength - position))
            VAR oldBytes := BYTE[]{(INT)available}
            VAR savedPosition := stream:Position
            TRY
                IF available > 0
                    stream:Position := position
                    DbcWriteTransaction.ReadFully(stream, oldBytes)
                ENDIF
            FINALLY
                stream:Position := savedPosition
            END TRY
            root:AppendUndo(path, position, oldLength, oldBytes)
            RETURN

        PUBLIC METHOD BeforeSetLength(path AS STRING, stream AS FileStream, newLength AS INT64) AS VOID
            VAR root := SELF:Root
            IF root:IsRestoring
                RETURN
            ENDIF
            VAR oldLength := stream:Length
            IF newLength < oldLength
                VAR savedPosition := stream:Position
                TRY
                    LOCAL position := newLength AS INT64
                    WHILE position < oldLength
                        VAR count := (INT)Math.Min((INT64)MaxUndoChunk, oldLength - position)
                        VAR oldBytes := BYTE[]{count}
                        stream:Position := position
                        DbcWriteTransaction.ReadFully(stream, oldBytes)
                        root:AppendUndo(path, position, oldLength, oldBytes)
                        position += count
                    END WHILE
                FINALLY
                    stream:Position := savedPosition
                END TRY
            ELSE
                root:AppendUndo(path, 0, oldLength, Array.Empty<BYTE>())
            ENDIF
            RETURN

        INTERNAL METHOD AppendUndo(path AS STRING, position AS INT64, oldLength AS INT64, oldBytes AS BYTE[]) AS VOID
            VAR root := SELF:Root
            BEGIN LOCK root:_journalSync
                VAR payloadStream := MemoryStream{}
                VAR writer := BinaryWriter{payloadStream, Encoding.UTF8, TRUE}
                writer:Write((BYTE)1)
                writer:Write(path)
                writer:Write(position)
                writer:Write(oldLength)
                writer:Write(oldBytes:Length)
                writer:Write(oldBytes)
                writer:Flush()
                VAR payload := payloadStream:ToArray()
                VAR offset := DbcWriteTransaction.AppendFrame(root:_journal, payload)
                root:_recordOffsets:Add(offset)
                writer:Dispose()
                payloadStream:Dispose()
            END LOCK
            RETURN

        INTERNAL METHOD CommitJournal() AS VOID
            IF SELF:_completed
                RETURN
            ENDIF
            FOREACH VAR area IN SELF:_areas
                IF !area:Flush()
                    THROW IOException{"Could not flush a DBC transaction participant before commit."}
                ENDIF
            NEXT
            VAR payload := BYTE[]{2}
            DbcWriteTransaction.AppendFrame(SELF:_journal, payload)
            SELF:_journal:Dispose()
            SELF:_journal := NULL
            File.Delete(SELF:_journalPath)
            SELF:_completed := TRUE
            RETURN

        INTERNAL METHOD RollbackJournal() AS VOID
            IF SELF:_completed
                RETURN
            ENDIF
            TRY
                FOREACH VAR area IN SELF:_areas
                    IF !area:Flush()
                        THROW IOException{"Could not flush a DBC transaction participant before rollback."}
                    ENDIF
                NEXT
                VAR notifications := FileMutationRegistry.PrepareRestore(SELF:_participantPaths)
                IF SELF:_journal != NULL
                    SELF:_journal:Flush(TRUE)
                    SELF:_journal:Dispose()
                    SELF:_journal := NULL
                ENDIF
                SELF:IsRestoring := TRUE
                VAR journal := DbcWriteTransaction.ReadJournal(SELF:_journalPath)
                DbcWriteTransaction.RestoreJournal(SELF:_journalPath, journal:RecordOffsets, SELF:_streams)
                FileMutationRegistry.CompleteRestore(notifications)
                FOR LOCAL index := 0 AS INT TO SELF:_areas:Count - 1
                    VAR area := SELF:_areas[index]
                    IF !area:Refresh()
                        THROW IOException{"Could not refresh a DBC transaction participant after rollback."}
                    ENDIF
                    VAR position := SELF:_areaPositions[area]
                    IF position:WasEof
                        area:GoTo(area:RecCount + 1)
                    ELSEIF position:WasBof
                        area:GoTo(0)
                    ELSE
                        area:GoTo(position:RecordNumber)
                    ENDIF
                NEXT
                File.Delete(SELF:_journalPath)
                SELF:_completed := TRUE
            FINALLY
                SELF:IsRestoring := FALSE
            END TRY
            RETURN

        INTERNAL METHOD ReleaseResources() AS VOID
            IF SELF:_journal != NULL
                SELF:_journal:Dispose()
                SELF:_journal := NULL
            ENDIF
            IF SELF:_databaseRegistration != NULL
                SELF:_databaseRegistration:Dispose()
                SELF:_databaseRegistration := NULL
            ENDIF
            IF SELF:_streamRegistrations != NULL
                FOREACH VAR registration IN SELF:_streamRegistrations
                    registration:Dispose()
                NEXT
                SELF:_streamRegistrations:Clear()
            ENDIF
            IF SELF:_areas != NULL .AND. SELF:_areaLocks != NULL
                FOR VAR index := SELF:_areas:Count - 1 DOWNTO 0
                    VAR area := SELF:_areas[index]
                    IF SELF:_areaLocks:Contains(area)
                        area:UnLock((DWORD)0)
                    ENDIF
                NEXT
            ENDIF
            IF SELF:_mutex != NULL
                TRY
                    SELF:_mutex:ReleaseMutex()
                CATCH
                    // The mutex may not have been acquired if construction failed early.
                    NOP
                END TRY
                SELF:_mutex:Dispose()
                SELF:_mutex := NULL
            ENDIF
            RETURN

        METHOD Commit() AS VOID
            IF SELF:_completed
                RETURN
            ENDIF
            SELF:Complete(TRUE)
            RETURN

        METHOD Rollback() AS VOID
            IF SELF:_completed
                RETURN
            ENDIF
            SELF:Complete(FALSE)
            RETURN

        METHOD Dispose() AS VOID
            IF !SELF:_completed
                SELF:Complete(FALSE)
            ENDIF
            RETURN

        INTERNAL METHOD Abort() AS VOID
            VAR root := SELF:Root
            IF !root:IsRoot .OR. root:_completed
                RETURN
            ENDIF
            TRY
                root:RollbackJournal()
            FINALLY
                FOREACH VAR nestedScope IN root:_nestedScopes
                    nestedScope:_completed := TRUE
                NEXT
                root:_nestedScopes:Clear()
                root:Depth := 0
                root:ReleaseResources()
                root:_completed := TRUE
            END TRY
            RETURN

        PRIVATE METHOD Complete(commit AS LOGIC) AS VOID
            VAR root := SELF:Root
            IF root:_completed
                THROW InvalidOperationException{"The DBC transaction has already completed."}
            ENDIF
            IF !SELF:IsRoot
                IF SELF:NestingLevel != root:Depth
                    THROW InvalidOperationException{"Transaction scopes must be completed in stack order."}
                ENDIF
                IF !commit
                    root:RollbackToCount(SELF:_undoStart, SELF:_savepointPositions)
                ENDIF
                root:Depth--
                root:_nestedScopes:RemoveAt(root:_nestedScopes:Count - 1)
                SELF:_completed := TRUE
                RETURN
            ENDIF
            IF root:Depth != 1
                THROW InvalidOperationException{"Nested DBC transaction scopes must be completed before the outer scope."}
            ENDIF
            TRY
                IF commit
                    root:CommitJournal()
                ELSE
                    root:RollbackJournal()
                ENDIF
            FINALLY
                root:ReleaseResources()
                root:_completed := TRUE
            END TRY
            SELF:_completed := TRUE
            RETURN

        INTERNAL METHOD RollbackToCount(undoCount AS INT, positions AS Dictionary<IRdd,DbcTransactionAreaPosition>) AS VOID
            IF undoCount < 0 .OR. undoCount > SELF:_recordOffsets:Count
                THROW ArgumentOutOfRangeException{nameof(undoCount)}
            ENDIF
            FOREACH VAR area IN SELF:_areas
                IF !area:Flush()
                    THROW IOException{"Could not flush a DBC transaction participant before rollback."}
                ENDIF
            NEXT
            VAR notifications := FileMutationRegistry.PrepareRestore(SELF:_participantPaths)
            IF SELF:_journal != NULL
                SELF:_journal:Flush(TRUE)
            ENDIF
            SELF:IsRestoring := TRUE
            TRY
                VAR offsets := SELF:_recordOffsets:GetRange(undoCount, SELF:_recordOffsets:Count - undoCount)
                DbcWriteTransaction.RestoreJournal(SELF:_journalPath, offsets, SELF:_streams)
                FileMutationRegistry.CompleteRestore(notifications)
                FOR LOCAL index := 0 AS INT TO SELF:_areas:Count - 1
                    VAR area := SELF:_areas[index]
                    IF !area:Refresh()
                        THROW IOException{"Could not refresh a DBC transaction participant after rollback."}
                    ENDIF
                    IF positions:TryGetValue(area, OUT VAR position) .AND. position:WasEof
                        area:GoTo(area:RecCount + 1)
                    ELSEIF position != NULL .AND. position:WasBof
                        area:GoTo(0)
                    ELSEIF position != NULL
                        area:GoTo(position:RecordNumber)
                    ENDIF
                NEXT
            FINALLY
                SELF:IsRestoring := FALSE
            END TRY
            RETURN
    END CLASS

    INTERNAL SEALED CLASS DbcTransactionAreaPosition
        INTERNAL PROPERTY RecordNumber AS DWORD AUTO
        INTERNAL PROPERTY WasBof AS LOGIC AUTO
        INTERNAL PROPERTY WasEof AS LOGIC AUTO
        INTERNAL CONSTRUCTOR(area AS IRdd)
            SELF:RecordNumber := area:RecNo
            SELF:WasBof := area:BoF
            SELF:WasEof := area:EoF
            RETURN
    END CLASS

END NAMESPACE
