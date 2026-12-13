#pragma options ("az", ON)
USING System
USING System.IO
USING System.Collections.Generic
USING System.Linq
USING System.Security.Cryptography
USING System.Threading

BEGIN NAMESPACE XSharp.RDD

INTERFACE ISchemaStorage
    METHOD SchemaStreams() AS List<FileStream>
END INTERFACE

INTERNAL SEALED CLASS SchemaFile
    INTERNAL Target AS STRING
    INTERNAL Stage AS STRING
    INTERNAL Backup AS STRING
    INTERNAL Original AS UINT64
    INTERNAL Replacement AS UINT64
    INTERNAL Length AS INT64
    INTERNAL Saved AS INT64
    INTERNAL Chunks AS List<Tuple<INT64, INT>>

    INTERNAL STATIC METHOD Inspect(name AS STRING, flush := FALSE AS LOGIC) AS UINT64
        TRY
            DurableUndo.CheckPath(name)
        CATCH AS FileNotFoundException
            RETURN 0
        END TRY
        USING VAR stream := FileStream{name, FileMode.Open, IIF(flush, FileAccess.ReadWrite, FileAccess.Read), FileShare.Delete}
        IF flush
            stream:Flush(TRUE)
        ENDIF
        RETURN DurableUndo.Identity(stream)

    INTERNAL METHOD Check(undo AS LOGIC) AS VOID
        VAR targetId := Inspect(SELF:Target)
        VAR backupId := Inspect(SELF:Backup)
        VAR stageId := Inspect(SELF:Stage)
        IF (!undo .AND. targetId != SELF:Replacement) .OR. ;
                (targetId != 0 .AND. targetId != SELF:Original .AND. targetId != SELF:Replacement) .OR. ;
                (stageId != 0 .AND. stageId != SELF:Replacement) .OR. (backupId != 0 .AND. backupId != SELF:Original) .OR. ;
                (undo .AND. SELF:Original != 0 .AND. targetId != SELF:Original .AND. backupId != SELF:Original)
            THROW InvalidDataException{"Unexpected schema file or missing original " + SELF:Target + " backup " + SELF:Backup}
        ENDIF
        RETURN

    INTERNAL METHOD Restore() AS VOID
        IF SELF:Replacement != 0 .AND. Inspect(SELF:Target) == SELF:Replacement
            JournalPreparation.ChangeOwned(SELF:Target, SELF:Replacement)
        ENDIF
        IF SELF:Original != 0 .AND. Inspect(SELF:Backup) == SELF:Original
            JournalPreparation.ChangeOwned(SELF:Backup, SELF:Original, SELF:Target)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RemoveOwned(name AS STRING, id AS UINT64) AS VOID
        VAR found := Inspect(name)
        IF found != 0
            IF found != id
                THROW InvalidDataException{"Replaced schema artifact " + name}
            ENDIF
            JournalPreparation.ChangeOwned(name, id)
        ENDIF
        RETURN
END CLASS

// Physical undo for catalog streams and the detached SELECT destination.
INTERNAL SEALED CLASS SchemaManifest
    INTERNAL INITONLY Swaps := List<SchemaFile>{} AS List<SchemaFile>
    INTERNAL INITONLY Snapshots := List<SchemaFile>{} AS List<SchemaFile>
    INTERNAL INITONLY Paths := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
    PRIVATE INITONLY _owner AS STRING
    PRIVATE INITONLY _volume AS STRING
    PRIVATE INITONLY _token AS STRING
    PRIVATE _current AS SchemaFile

    INTERNAL CONSTRUCTOR(owner AS STRING, id AS Guid)
        SELF:_owner := owner
        SELF:_volume := Path.GetPathRoot(owner)
        SELF:_token := id:ToString("N")

    INTERNAL METHOD Read(reader AS BinaryReader, kind AS JournalRecord, start AS INT64) AS VOID
        VAR stream := reader:BaseStream
        IF kind == JournalRecord.SnapshotBytes
            VAR count := (INT)(stream:Length - stream:Position)
            VAR current := SELF:_current
            IF current == NULL .OR. count <= 0 .OR. count > current:Length - current:Saved
                THROW InvalidDataException{"Invalid schema snapshot chunk"}
            ENDIF
            current:Chunks:Add(Tuple.Create(start + stream:Position, count))
            current:Saved += count
            RETURN
        ENDIF
        IF kind != JournalRecord.Replacement .AND. kind != JournalRecord.Snapshot
            THROW InvalidDataException{"Unsupported schema record " + kind:ToString()}
        ENDIF
        VAR relative := JournalFormat.ReadPath(reader, SELF:_owner)
        VAR full := Path.GetFullPath(Path.Combine(SELF:_volume, relative))
        IF Path.IsPathRooted(relative) .OR. relative:Contains(":") .OR. !String.Equals(full, SELF:_volume + relative, StringComparison.Ordinal) .OR. ;
                !SELF:Paths:Add(full) .OR. stream:Length - stream:Position != 16
            THROW InvalidDataException{"Invalid schema path " + relative}
        ENDIF
        VAR file := SchemaFile{}{Target := full, Original := reader:ReadUInt64()}
        VAR ext := Path.GetExtension(full):ToLowerInvariant()
        IF kind == JournalRecord.Replacement
            IF SELF:_current != NULL .OR. !(ext == ".dbf" .OR. ext == ".fpt" .OR. ext == ".cdx") .OR. ;
                    !String.Equals(Path.ChangeExtension(SELF:_owner, ext), full, StringComparison.OrdinalIgnoreCase)
                THROW InvalidDataException{"Unexpected replacement " + full}
            ENDIF
            file:Replacement := reader:ReadUInt64()
            IF file:Original != 0 .AND. file:Original == file:Replacement
                THROW InvalidDataException{"Conflicting replacement identities " + full}
            ENDIF
            VAR folder := Path.GetDirectoryName(full)
            file:Stage := Path.Combine(folder, "_SQLDDL" + SELF:_token + ext)
            file:Backup := Path.Combine(folder, "_SQLBAK" + SELF:_token + ext)
            IF String.Equals(file:Stage, full, StringComparison.OrdinalIgnoreCase) .OR. String.Equals(file:Backup, full, StringComparison.OrdinalIgnoreCase)
                THROW InvalidDataException{"Conflicting schema paths " + full}
            ENDIF
            SELF:Swaps:Add(file)
        ELSE
            IF file:Original == 0 .OR. !(ext == ".dbc" .OR. ext == ".dct" .OR. ext == ".dcx" .OR. ext == ".dbf")
                THROW InvalidDataException{"Invalid schema snapshot " + full}
            ENDIF
            file:Length := reader:ReadInt64()
            file:Chunks := List<Tuple<INT64, INT>>{}
            SELF:Snapshots:Add(file)
            SELF:_current := file
        ENDIF
        RETURN

    INTERNAL METHOD Validate() AS VOID
        IF SELF:Swaps:Count != 3 .OR. !String.Equals(SELF:Swaps:First():Target, SELF:_owner, StringComparison.OrdinalIgnoreCase) .OR. ;
                SELF:Snapshots:Any({file => file:Length != file:Saved})
            THROW InvalidDataException{"Incomplete schema manifest " + SELF:_owner}
        ENDIF
        RETURN

    INTERNAL METHOD Cleanup(committed AS LOGIC) AS VOID
        FOREACH VAR file IN SELF:Swaps
            SchemaFile.RemoveOwned(file:Stage, file:Replacement)
            IF committed
                SchemaFile.RemoveOwned(file:Backup, file:Original)
            ENDIF
        NEXT
        RETURN
END CLASS

INTERNAL SEALED PARTIAL CLASS DurableUndo
    PRIVATE _schema AS LOGIC
    PRIVATE _plan AS SchemaManifest
    INTERNAL PROPERTY UndoRequired AS LOGIC GET SELF:_phase == JournalPhase.Publishing

    INTERNAL METHOD MoveFile(path AS STRING, stage AS LOGIC) AS VOID
        VAR file := SELF:_plan:Swaps:First({item => String.Equals(IIF(stage, item:Stage, item:Target), path, StringComparison.OrdinalIgnoreCase)})
        VAR id := IIF(stage, file:Replacement, file:Original)
        IF id == 0
            IF File.Exists(path)
                THROW SELF:Invalid("Unexpected file " + path)
            ENDIF
            RETURN
        ENDIF
        JournalPreparation.ChangeOwned(path, id, IIF(stage, file:Target, file:Backup))
        RETURN

    INTERNAL METHOD BeginSchema(token AS Guid, snapshots AS List<FileStream>) AS VOID
        SELF:_schema := TRUE
        SELF:_id := token
        SELF:Initializing := TRUE
        SELF:_tables:Add(SELF:_owner)
        SELF:_log:SetLength(StartOffset)
        SELF:Control(JournalPhase.Preparing)
        VAR folder := Path.GetDirectoryName(SELF:_owner)
        FOREACH VAR ext IN <STRING>{".dbf", ".fpt", ".cdx"}
            VAR target := Path.ChangeExtension(SELF:_owner, ext)
            VAR stage := Path.Combine(folder, "_SQLDDL" + token:ToString("N") + ext)
            VAR backup := Path.Combine(folder, "_SQLBAK" + token:ToString("N") + ext)
            IF File.Exists(backup) .OR. File.Exists(target + Suffix)
                THROW IOException{"Schema file is busy " + target}
            ENDIF
            IF ext != ".dbf"
                SELF:_members:Add(target)
            ENDIF
            USING VAR buffer := MemoryStream{}
            VAR writer := BinaryWriter{buffer}
            writer:Write((INT)JournalRecord.Replacement)
            writer:Write(0)
            JournalFormat.WritePath(writer, target:Substring(SELF:_volume:Length))
            writer:Write(SchemaFile.Inspect(target))
            VAR replacement := SchemaFile.Inspect(stage, TRUE)
            SELF:_preparation:VerifyStage(stage, replacement)
            writer:Write(replacement)
            SELF:Append(buffer:ToArray())
        NEXT
        FOREACH VAR stream IN snapshots
            VAR full := SELF:Validate(stream:Name)
            SELF:_members:Add(full)
            USING VAR buffer := MemoryStream{}
            VAR writer := BinaryWriter{buffer}
            writer:Write((INT)JournalRecord.Snapshot)
            writer:Write(0)
            JournalFormat.WritePath(writer, full:Substring(SELF:_volume:Length))
            writer:Write(Identity(stream))
            writer:Write(stream:Length)
            SELF:Append(buffer:ToArray())
            VAR pos := stream:Position
            TRY
                stream:Position := 0
                DO WHILE stream:Position < stream:Length
                    VAR count := (INT)Math.Min((INT64)1048576, stream:Length - stream:Position)
                    VAR chunk := BYTE[]{count + 8}
                    System.Buffer.BlockCopy(BitConverter.GetBytes((INT)JournalRecord.SnapshotBytes), 0, chunk, 0, 4)
                    IF stream:Read(chunk, 8, count) != count
                        THROW EndOfStreamException{full}
                    ENDIF
                    SELF:Append(chunk)
                ENDDO
            FINALLY
                stream:Position := pos
            END TRY
        NEXT
        Sync(SELF:_log)
        SELF:Control(JournalPhase.Preparing)
        SELF:VerifyEntries(NULL, NULL)
        SELF:InstallMarkers()
        RETURN

    INTERNAL METHOD RetrySchema(live AS List<FileStream>, database AS DbcDatabase) AS VOID
        TRY
            File.GetAttributes(SELF:_owner + Suffix)
        CATCH AS FileNotFoundException
            RETURN
        END TRY
        USING VAR current := DurableUndo{SELF:_owner, FALSE}
        IF current:_id == SELF:_id .AND. current:_schema
            current:RecoverSchema(SELF:_owner, live, database)
        ENDIF
        RETURN

    PRIVATE METHOD RecoverSchema(trigger AS STRING, live := NULL AS List<FileStream>, database := NULL AS DbcDatabase) AS VOID
        SELF:VerifyEntries(NULL, NULL)
        IF !SELF:_plan:Paths:Contains(trigger)
            THROW SELF:Invalid("Foreign schema marker")
        ENDIF
        SELF:_tables:Add(SELF:_owner)
        FOREACH VAR full IN SELF:_plan:Paths
            IF !String.Equals(full, SELF:_owner, StringComparison.OrdinalIgnoreCase)
                SELF:_members:Add(full)
                SELF:CheckMarker(full, SELF:_phase == JournalPhase.Publishing .OR. String.Equals(full, trigger, StringComparison.OrdinalIgnoreCase))
            ENDIF
        NEXT
        USING VAR locks := SchemaLocks{SELF:_plan:Paths}
        IF SELF:_phase == JournalPhase.Committed .AND. live == NULL
            FOREACH VAR file IN SELF:_plan:Swaps
                file:Check(FALSE)
            NEXT
        ENDIF
        Sync(SELF:_log)
        SELF:FinishSchema(live, database)
        RETURN

    INTERNAL METHOD FinishSchema(live AS List<FileStream>, database AS DbcDatabase) AS VOID
        IF SELF:_installed .AND. !SELF:Initializing .AND. SELF:_phase == JournalPhase.Publishing
            FOREACH VAR full IN SELF:_members
                SELF:CheckMarker(full, TRUE)
            NEXT
            FOREACH VAR file IN SELF:_plan:Swaps
                file:Check(TRUE)
            NEXT
            VAR opened := List<FileStream>{}
            VAR streams := Dictionary<STRING, FileStream>{StringComparer.OrdinalIgnoreCase}
            TRY
                IF live != NULL
                    FOREACH VAR handle IN live
                        streams:Add(handle:Name, handle)
                    NEXT
                ENDIF
                FOREACH VAR file IN SELF:_plan:Snapshots
                    SELF:Validate(file:Target)
                    IF !streams:TryGetValue(file:Target, OUT VAR stream)
                        stream := FileStream{file:Target, FileMode.Open, FileAccess.ReadWrite, FileShare.None}
                        opened:Add(stream)
                        streams:Add(file:Target, stream)
                    ENDIF
                    IF Identity(stream) != file:Original
                        THROW SELF:Invalid("Replaced snapshot target " + file:Target)
                    ENDIF
                NEXT
                FOREACH VAR file IN SELF:_plan:Snapshots
                    VAR stream := streams[file:Target]
                    VAR pos := stream:Position
                    TRY
                        stream:Position := 0
                        FOREACH VAR chunk IN file:Chunks
                            SELF:_log:Position := chunk:Item1
                            VAR bytes := BinaryReader{SELF:_log}:ReadBytes(chunk:Item2)
                            IF bytes:Length != chunk:Item2
                                THROW SELF:Invalid("Truncated snapshot")
                            ENDIF
                            stream:Write(bytes, 0, bytes:Length)
                        NEXT
                        stream:SetLength(file:Length)
                        Sync(stream)
                        _probe?:Invoke("schema.snapshot")
                    FINALLY
                        stream:Position := pos
                    END TRY
                NEXT
                FOREACH VAR file IN SELF:_plan:Swaps:AsEnumerable():Reverse()
                    file:Restore()
                    _probe?:Invoke("schema.restore")
                NEXT
                IF database != NULL
                    DbcManager.RefreshSchema(database)
                ENDIF
                SELF:MarkRestored()
            FINALLY
                FOREACH VAR stream IN opened
                    stream:Dispose()
                NEXT
            END TRY
        ENDIF
        IF SELF:_installed
            SELF:_plan:Cleanup(SELF:_phase == JournalPhase.Committed)
        ENDIF
        SELF:Clear()
        RETURN
END CLASS

INTERNAL SEALED CLASS SchemaLocks IMPLEMENTS IDisposable
    PRIVATE INITONLY _locks := Stack<Mutex>{} AS Stack<Mutex>
    INTERNAL CONSTRUCTOR(paths AS IEnumerable<STRING>)
        TRY
            USING VAR sha := SHA256.Create()
            FOREACH VAR full IN paths:OrderBy({p => p}, StringComparer.OrdinalIgnoreCase)
                VAR hash := sha:ComputeHash(System.Text.Encoding.UTF8:GetBytes(full:ToUpperInvariant()))
                VAR gate := Mutex{FALSE, "Global\XSharp.Schema." + BitConverter.ToString(hash)}
                TRY
                    IF !gate:WaitOne(0)
                        gate:Dispose()
                        THROW IOException{"Schema publication busy " + full}
                    ENDIF
                CATCH AS AbandonedMutexException
                    NOP
                END TRY
                SELF:_locks:Push(gate)
            NEXT
        CATCH
            SELF:Dispose()
            THROW
        END TRY
    PUBLIC METHOD Dispose() AS VOID
        DO WHILE SELF:_locks:Count != 0
            USING VAR gate := SELF:_locks:Pop()
            gate:ReleaseMutex()
        ENDDO
        RETURN
END CLASS

// The catalog runs in a separate data session. Only internal opens on the
// publishing thread may see the staged generation before the decision.
SEALED CLASS DbSchemaChange
    [ThreadStatic];
    PRIVATE STATIC _active AS DbSchemaChange
    PRIVATE INITONLY _paths := HashSet<STRING>{StringComparer.OrdinalIgnoreCase} AS HashSet<STRING>
    PRIVATE INITONLY _catalog := List<FileStream>{} AS List<FileStream>
    PRIVATE INITONLY _session AS DbTransactionSession
    PRIVATE INITONLY _database AS DbcDatabase
    PRIVATE INITONLY _owner AS STRING
    PRIVATE _locks AS SchemaLocks
    PRIVATE _journal AS DurableUndo
    PRIVATE _monitor AS LOGIC
    PRIVATE _alternate AS STRING
    PUBLIC STATIC PROPERTY Enabled AS LOGIC GET DbTransactionManager.TransactionDurability .AND. DbTransactionManager.CurrentLevel == 0

    PUBLIC STATIC METHOD Owns(path AS STRING) AS LOGIC
        RETURN _active != NULL .AND. _active:_paths:Contains(Path.GetFullPath(path))

    PUBLIC STATIC METHOD CheckPending(path AS STRING) AS VOID
        IF String.IsNullOrEmpty(path) .OR. Owns(path)
            RETURN
        ENDIF
        IF File.Exists(path + ".xs-pending")
            DbTransactionManager.RecoverTable(path)
        ELSEIF File.Exists(path + JournalPreparation.Suffix) .AND. DbTransactionManager.CurrentLevel == 0 .AND. ;
                !DbTransactionManager.DecisionPending .AND. !DbTransactionManager.CleanupPending .AND. !JournalPreparation.Owns(path)
            TRY
                JournalPreparation.Recover(Path.GetFullPath(path))
            CATCH failure AS Exception
                // An unpublished stage cannot change live data. Publication
                // may have started while we were acquiring the lease.
                IF File.Exists(path + ".xs-pending")
                    DbTransactionManager.RecoverTable(path)
                ELSE
                    System.Diagnostics.Trace.TraceWarning("Preparation pending " + path + " " + failure:Message)
                ENDIF
            END TRY
        ENDIF
        RETURN

    PUBLIC STATIC METHOD ReserveTarget(path AS STRING) AS IDisposable
        IF Enabled
            RETURN SchemaLocks{<STRING>{Path.GetFullPath(path)}}
        ENDIF
        RETURN NULL

    PUBLIC CONSTRUCTOR(target AS STRING, prep AS JournalPreparation, database AS DbcDatabase, alternate AS STRING)
        SELF:_owner := Path.GetFullPath(target)
        IF !String.Equals(Path.GetExtension(SELF:_owner), ".dbf", StringComparison.OrdinalIgnoreCase)
            THROW IOException{"Durable schema changes require a DBF target " + target}
        ENDIF
        SELF:_session := DbTransactionManager.GetOrCreateSession()
        SELF:_database := database
        IF !Enabled .OR. _active != NULL .OR. SELF:_session:RecoveryPending
            THROW InvalidOperationException{"Cannot begin durable schema publication"}
        ENDIF
        SELF:_session:RetryCleanup()
        SELF:_session:SchemaOutcome(DbTransactionOutcome.RolledBack)
        TRY
            SELF:_paths:Add(SELF:_owner)
            IF database != NULL
                IF !Monitor.TryEnter(DbcManager.CatalogSync)
                    THROW IOException{"Catalog busy " + database:FileName}
                ENDIF
                SELF:_monitor := TRUE
                VAR catalog := DbcManager.SchemaCatalog(database)
                SELF:_catalog:AddRange(((ISchemaStorage)catalog):SchemaStreams())
                FOREACH VAR stream IN SELF:_catalog
                    SELF:_paths:Add(stream:Name)
                NEXT
            ENDIF
            IF !String.IsNullOrEmpty(alternate) .AND. File.Exists(alternate)
                SELF:_alternate := Path.GetFullPath(alternate)
                SELF:_paths:Add(SELF:_alternate)
            ENDIF
            SELF:_locks := SchemaLocks{SELF:_paths}
            FOREACH VAR full IN SELF:_paths
                CheckPending(full)
            NEXT
            VAR snapshots := List<FileStream>{SELF:_catalog}
            _active := SELF
            SELF:_journal := DurableUndo{SELF:_owner, TRUE, prep}
            IF SELF:_alternate != NULL
                USING VAR stream := FileStream{SELF:_alternate, FileMode.Open, FileAccess.Read, FileShare.None}
                snapshots:Add(stream)
                SELF:_journal:BeginSchema(prep:Token, snapshots)
            ELSE
                SELF:_journal:BeginSchema(prep:Token, snapshots)
            ENDIF
        CATCH
            TRY
                SELF:_journal?:Clear()
            FINALLY
                SELF:Release()
            END TRY
            THROW
        END TRY

    PRIVATE METHOD Release() AS VOID
        TRY
            SELF:_journal?:Dispose()
        FINALLY
            SELF:ReleaseLocks()
        END TRY
        RETURN

    PRIVATE METHOD ReleaseLocks() AS VOID
        _active := NULL
        SELF:_locks?:Dispose()
        SELF:_locks := NULL
        IF SELF:_monitor
            Monitor.Exit(DbcManager.CatalogSync)
            SELF:_monitor := FALSE
        ENDIF
        RETURN

    PUBLIC METHOD MoveFile(path AS STRING, stage AS LOGIC) AS VOID
        SELF:_journal:MoveFile(Path.GetFullPath(path), stage)
        RETURN

    PUBLIC METHOD Commit(result AS IRdd) AS VOID
        IF result != NULL
            FOREACH VAR handle IN ((ISchemaStorage)result):SchemaStreams()
                handle:Flush(TRUE)
            NEXT
        ENDIF
        IF SELF:_alternate != NULL
            SchemaFile.Inspect(SELF:_alternate, TRUE)
        ENDIF
        IF SELF:_database != NULL
            FOREACH VAR handle IN ((ISchemaStorage)DbcManager.SchemaCatalog(SELF:_database)):SchemaStreams()
                handle:Flush(TRUE)
            NEXT
        ENDIF
        SELF:_journal:Decide()
        SELF:Complete(TRUE)
        RETURN

    PUBLIC METHOD Rollback() AS VOID
        IF SELF:_journal:DecisionPending
            SELF:_session:PendingSchema := SELF
            // Keep the exclusive journal handle. Release thread-affine locks
            // so the owning session can resolve on another thread.
            SELF:ReleaseLocks()
            RETURN
        ENDIF
        SELF:Complete(FALSE)
        RETURN

    INTERNAL METHOD Resolve() AS DbTransactionOutcome
        SELF:_locks := SchemaLocks{SELF:_paths}
        LOCAL committed AS LOGIC
        TRY
            IF SELF:_database != NULL
                IF !Monitor.TryEnter(DbcManager.CatalogSync)
                    THROW IOException{"Catalog busy " + SELF:_database:FileName}
                ENDIF
                SELF:_monitor := TRUE
            ENDIF
            committed := SELF:_journal:Resolve()
        CATCH
            SELF:ReleaseLocks()
            THROW
        END TRY
        SELF:_session:PendingSchema := NULL
        _active := SELF
        SELF:Complete(committed)
        RETURN SELF:_session:LastOutcome

    PRIVATE METHOD Complete(committed AS LOGIC) AS VOID
        SELF:_session:SchemaOutcome(IIF(committed, DbTransactionOutcome.Committed, DbTransactionOutcome.RolledBack))
        TRY
            VAR errors := List<Exception>{}
            SELF:_session:RunCleanup({ => SELF:Finish() }, errors)
            IF errors:Count != 0
                IF committed
                    System.Diagnostics.Trace.TraceWarning("Committed schema cleanup pending " + errors:First():Message)
                ELSE
                    IF SELF:_journal:UndoRequired
                        SELF:_session:SchemaOutcome(DbTransactionOutcome.RecoveryPending)
                    ENDIF
                    THROW AggregateException{"Schema recovery failed " + SELF:_owner, errors}
                ENDIF
            ENDIF
        FINALLY
            SELF:Release()
        END TRY
        RETURN

    PRIVATE METHOD Finish() AS VOID
        IF _active == NULL
            _active := SELF
            TRY
                BEGIN LOCK DbcManager.CatalogSync
                    SELF:_journal:RetrySchema(SELF:_catalog, SELF:_database)
                    IF SELF:_session:LastOutcome == DbTransactionOutcome.RecoveryPending
                        SELF:_session:SchemaOutcome(DbTransactionOutcome.RolledBack)
                    ENDIF
                END LOCK
            FINALLY
                _active := NULL
            END TRY
            RETURN
        ENDIF
        TRY
            SELF:_journal:FinishSchema(SELF:_catalog, SELF:_database)
        CATCH first AS Exception
            TRY
                SELF:_journal:FinishSchema(SELF:_catalog, SELF:_database)
            CATCH second AS Exception
                THROW AggregateException{"Cannot finish schema change " + SELF:_owner, <Exception>{first, second}}
            END TRY
        END TRY
        RETURN
END CLASS
END NAMESPACE
