//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.RDD

/// <exclude/>
CLASS DbTableFileSwap
    PRIVATE CONST FlagsOffset := 28 AS INT
    PRIVATE CONST StructuralIndex := 1 AS INT
    PUBLIC PROPERTY OldFile AS STRING GET SELF:_files[0]:Target
    PUBLIC PROPERTY OldMemo AS STRING GET SELF:_files[1]:Target
    PUBLIC PROPERTY OldCdx AS STRING GET SELF:_files[2]:Target
    PUBLIC PROPERTY NewFile AS STRING GET SELF:_files[0]:Stage
    PUBLIC PROPERTY NewCdx AS STRING GET SELF:_files[2]:Stage
    PRIVATE INITONLY _files AS TableMutationFile[]
    PUBLIC PROPERTY Committed AS LOGIC AUTO GET PRIVATE SET
    PUBLIC INITONLY Durable AS LOGIC
    PUBLIC INITONLY Preparation AS JournalPreparation
    PRIVATE _schema AS DbSchemaChange
    PRIVATE INITONLY _fault AS Action<STRING, STRING>
    PRIVATE INITONLY _persistent AS LOGIC

    PROTECTED INTERNAL CONSTRUCTOR(oldFile AS STRING, memoExt AS STRING, uniqueToken AS STRING, stagedPrefix AS STRING, persistent AS LOGIC, fault AS Action<STRING, STRING>)
        SELF:_fault := fault
        SELF:_persistent := persistent
        SELF:Durable := persistent .AND. DbSchemaChange.Enabled
        IF SELF:Durable
            stagedPrefix := "_SQLDDL"
        ENDIF
        LOCAL directory := Path.GetDirectoryName(oldFile) AS STRING
        LOCAL dataExt := Path.GetExtension(oldFile) AS STRING
        LOCAL tempBase := Path.Combine(directory, stagedPrefix + uniqueToken) AS STRING
        LOCAL backupBase := Path.Combine(directory, "_SQLBAK" + uniqueToken) AS STRING

        SELF:_files := <TableMutationFile>{TableMutationFile{oldFile, tempBase, backupBase, dataExt}, ;
            TableMutationFile{oldFile, tempBase, backupBase, memoExt}, ;
            TableMutationFile{oldFile, tempBase, backupBase, ".CDX"}}
        IF SELF:Durable
            SELF:Preparation := JournalPreparation.Start(oldFile, Guid.Parse(uniqueToken), TRUE)
        ENDIF
        RETURN

    // File.Exists also returns false for access errors. Only absence is safe to ignore.
    PRIVATE STATIC METHOD Present(name AS STRING) AS LOGIC
        TRY
            IF File.GetAttributes(name):HasFlag(FileAttributes.Directory)
                THROW IOException{"Expected a table file: " + name}
            ENDIF
            RETURN TRUE
        CATCH AS FileNotFoundException
            RETURN FALSE
        END TRY

    // Inspect the persisted header before a writable RDD open can mark an unrelated CDX
    // as structural. Core cannot reference the DBF driver assembly.
    PUBLIC STATIC METHOD CheckCompanions(fileName AS STRING, opened := NULL AS IRdd) AS VOID
        VAR memo := Present(Path.ChangeExtension(fileName, ".fpt"))
        VAR index := Present(Path.ChangeExtension(fileName, ".cdx"))
        IF !memo .AND. !index
            RETURN
        ENDIF
        IF !Present(fileName)
            THROW IOException{"Table companions have no owning DBF: " + fileName}
        ENDIF
        IF opened != NULL .AND. opened:Info(DBI_FILESTREAM, NULL) IS FileStream VAR stream
            VAR saved := stream:Position
            TRY
                ValidateHeader(stream, fileName, memo, index)
            FINALLY
                stream:Position := saved
            END TRY
        ELSE
            USING VAR dbf := FileStream{fileName, FileMode.Open, FileAccess.Read, FileShare.ReadWrite}
            ValidateHeader(dbf, fileName, memo, index)
        ENDIF
        RETURN

    // Rebuilding a copied CDX can leave the structural flag set only in memory.
    // Synchronize the staged DBF after closing the index, including a last-tag drop.
    PUBLIC METHOD SyncStagedIndex() AS VOID
        VAR indexed := Present(SELF:NewCdx)
        USING VAR dbf := FileStream{SELF:NewFile, FileMode.Open, FileAccess.ReadWrite, FileShare.None}
        dbf:Position := FlagsOffset
        VAR flags := dbf:ReadByte()
        IF flags < 0
            THROW IOException{"Cannot read staged DBF header: " + SELF:NewFile}
        ENDIF
        VAR wanted := IIF(indexed, flags | StructuralIndex, flags & ~StructuralIndex)
        IF wanted != flags
            dbf:Position := FlagsOffset
            dbf:WriteByte((BYTE)wanted)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ValidateHeader(dbf AS FileStream, fileName AS STRING, memo AS LOGIC, index AS LOGIC) AS VOID
        VAR header := BYTE[]{32}
        IF !dbf:SafeReadAt(0, header, header:Length)
            THROW IOException{"Cannot read DBF header: " + fileName}
        ENDIF
        VAR size := (INT)BitConverter.ToUInt16(header, 8)
        VAR flags := header[FlagsOffset]
        IF size < 65 .OR. size > dbf:Length
            THROW IOException{"Invalid DBF header: " + fileName}
        ENDIF
        VAR fields := BYTE[]{size - header:Length}
        IF !dbf:SafeReadAt(header:Length, fields, fields:Length)
            THROW IOException{"Cannot read DBF fields: " + fileName}
        ENDIF
        LOCAL hasMemo := FALSE AS LOGIC
        LOCAL pos := 0 AS INT
        DO WHILE pos + 32 <= fields:Length .AND. fields[pos] != 0x0D
            VAR fieldType := (DbFieldType)fields[pos + 11]
            hasMemo := hasMemo .OR. fieldType:IsMemo()
            pos += 32
        ENDDO
        IF pos == 0 .OR. pos >= fields:Length .OR. fields[pos] != 0x0D
            THROW IOException{"Invalid DBF field descriptors: " + fileName}
        ENDIF
        // FoxPro 2.x identifies FPT storage by version. VFP also marks the table flags.
        VAR vfp := header[0] >= 0x30 .AND. header[0] <= 0x32
        VAR foxMemo := header[0] == 0xF5 .OR. (vfp .AND. (flags & 2) != 0)
        IF memo .AND. !(foxMemo .AND. hasMemo)
            THROW IOException{"Unclaimed memo file: " + Path.ChangeExtension(fileName, ".fpt")}
        ENDIF
        IF index .AND. ((flags & StructuralIndex) == 0 .OR. !(vfp .OR. header[0] == 0x03 .OR. header[0] == 0xF5))
            THROW IOException{"Unclaimed structural index: " + Path.ChangeExtension(fileName, ".cdx")}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD Matches(rdd AS IRdd, path AS STRING) AS LOGIC
        RETURN rdd != NULL .AND. String.Equals((STRING)rdd:Info(DBI_FULLPATH, NULL), path, StringComparison.OrdinalIgnoreCase)

    PUBLIC STATIC METHOD FindOpenTable(path AS STRING) AS IRdd
        FOREACH VAR area IN RuntimeState.Workareas:OpenAliases:Values
            VAR rdd := RuntimeState.Workareas:GetRDD(area)
            IF Matches(rdd, path)
                RETURN rdd
            ENDIF
        NEXT
        RETURN NULL

    PUBLIC STATIC METHOD CheckRegistration(path AS STRING, allowed AS DbcTable) AS VOID
        LOCAL owner := NULL AS DbcDatabase
        FOREACH VAR database IN DbcManager.Databases
            VAR registered := FindRegistrationByPath(database, path)
            IF registered != NULL .AND. !Object.ReferenceEquals(registered, allowed)
                THROW Error{"Table belongs to another database registration: " + path}
            ENDIF
            IF registered != NULL
                owner := database
            ENDIF
        NEXT
        IF !Present(path)
            RETURN
        ENDIF

        // A closed catalog is absent from Databases. Inspect the backlink before replacing its DBF.
        VAR openTable := FindOpenTable(path)
        IF openTable != NULL
            IF !(openTable:Info(DBI_ISTEMPORARY, NULL) IS LOGIC VAR temporary .AND. temporary)
                CheckCompanions(path, openTable)
            ENDIF
            ValidateLink(openTable, owner)
            RETURN
        ENDIF
        CheckCompanions(path)
        VAR savedArea := RuntimeState.CurrentWorkarea
        VAR previous := DbcManager.ActiveDatabase
        LOCAL probe := NULL AS IRdd
        TRY
            VAR aliasName := "_DBC" + Guid.NewGuid():ToString("N"):Substring(0, 6)
            IF !CoreDb.UseArea(TRUE, "DBFVFP", path, aliasName, TRUE, TRUE)
                VAR failure := Error{"Cannot verify table before schema change: " + path}
                failure:SubCode := 1705u
                THROW failure
            ENDIF
            probe := RuntimeState.Workareas:CurrentWorkarea
            ValidateLink(probe, owner)
        CATCH failure AS RddError WHEN failure:GetBaseException() IS IOException
            THROW failure:GetBaseException()
        FINALLY
            DbcManager.Activate(previous)
            TRY
                IF probe != NULL .AND. !RuntimeState.Workareas:CloseArea(probe:Area)
                    THROW Error{"Cannot close table after schema check: " + path}
                ENDIF
            FINALLY
                RuntimeState.Workareas:CurrentWorkareaNO := savedArea
            END TRY
        END TRY
        RETURN

    PRIVATE STATIC METHOD ValidateLink(rdd AS IRdd, owner AS DbcDatabase) AS VOID
        VAR link := IIF(rdd IS IDbCatalogLink VAR linked, linked:CatalogName, "")
        IF IIF(owner == NULL, !String.IsNullOrEmpty(link), !DbcManager.BelongsToDatabase(link, owner:FileName))
            THROW Error{"Unexpected database backlink for " + rdd:Alias}
        ENDIF
        RETURN

    PUBLIC STATIC METHOD FindRegistrationByPath(database AS DbcDatabase, tablePath AS STRING) AS DbcTable
        IF database == NULL_OBJECT .OR. String.IsNullOrWhiteSpace(tablePath)
            RETURN NULL_OBJECT
        ENDIF
        LOCAL fullTarget := Path.GetFullPath(tablePath) AS STRING
        FOREACH VAR registered IN database:Tables
            VAR registeredPath := DbcManager.ResolveTablePath(database, registered, registered:ObjectName)
            IF String.Equals(Path.GetFullPath(registeredPath), fullTarget, StringComparison.OrdinalIgnoreCase)
                RETURN registered
            ENDIF
        NEXT
        RETURN NULL_OBJECT

    PUBLIC STATIC METHOD CaptureArea(rdd AS IRdd, fault AS Action<STRING,STRING>, restoreCursor := NULL AS Action<IRdd>, ;
        restoreNames := NULL AS Action<IRdd>, candidateTags := NULL AS HashSet<STRING>) AS Action
        IF rdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1
            THROW Error{"Disable buffering before changing the schema of " + rdd:Alias}
        ENDIF
        // The recovery action cannot reopen attached aliases as independent exclusive files.
        IF CoreDb.HasAttachedStorage(rdd)
            THROW DbTransactionManager.CreateError(1708u, "File is open in another work area.")
        ENDIF
        VAR area := rdd:Area
        VAR aliasName := rdd:Alias
        VAR path := (STRING)rdd:Info(DBI_FULLPATH, NULL)
        VAR record := rdd:RecNo
        VAR wasBof := rdd:BoF
        VAR wasEof := rdd:EoF
        VAR focus := Convert.ToInt32(rdd:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
        VAR shared := rdd:Shared
        VAR readOnly := (LOGIC)rdd:Info(DBI_READONLY, NULL)
        RETURN { =>
            fault?:Invoke("area.restore", path)
            VAR areas := RuntimeState.Workareas
            VAR restored := areas:GetRDD(area)
            IF areas:OpenAliases:TryGetValue(aliasName, OUT VAR existing) .AND. existing != area
                THROW Error{"Cannot restore a reassigned alias: " + aliasName}
            ENDIF
            IF restored == NULL
                areas:CurrentWorkareaNO := area
                IF !CoreDb.UseArea(FALSE, rdd:GetType(), path, aliasName, shared, readOnly, restoreNames, IIF(restoreNames == NULL, NULL, candidateTags))
                    THROW Error{"Could not restore table " + aliasName}
                ENDIF
                restored := areas:GetRDD(area)
            ELSEIF !Object.ReferenceEquals(restored, rdd) .AND. (!Matches(restored, path) .OR. ;
                !String.Equals(restored:Alias, aliasName, StringComparison.OrdinalIgnoreCase))
                THROW Error{"Cannot restore an occupied work area: " + aliasName}
            ENDIF
            restoreCursor?:Invoke(restored)
            IF Convert.ToInt32(restored:OrderInfo(DBOI_NUMBER, DbOrderInfo{})) != focus
                VAR order := DbOrderInfo{}
                order:Order := focus
                IF !restored:OrderListFocus(order)
                    THROW Error{"Could not restore order for " + path}
                ENDIF
            ENDIF
            IF !restored:GoTo(record) .OR. (wasBof .AND. !wasEof .AND. !restored:Skip(-1))
                THROW Error{"Could not restore position for " + path}
            ENDIF
        }

    PRIVATE METHOD Reserve(name AS STRING) AS FileStream
        IF SELF:Durable .OR. !Present(name)
            RETURN NULL
        ENDIF
        RETURN FileStream{name, FileMode.Open, FileAccess.Read, FileShare.Delete}

    PUBLIC METHOD Drop(database AS DbcDatabase, linked AS DbcTable) AS VOID
        VAR areas := RuntimeState.Workareas
        VAR savedArea := areas:CurrentWorkareaNO
        VAR previous := DbcManager.ActiveDatabase
        VAR closed := List<Action>{}
        TRY
            CheckRegistration(SELF:OldFile, linked)
            FOR LOCAL area := 1u AS DWORD TO Workareas.MaxWorkareas
                VAR rdd := areas:GetRDD(area)
                IF Matches(rdd, SELF:OldFile)
                    IF rdd:Info(DBI_ISTEMPORARY, NULL) IS LOGIC VAR temporary .AND. temporary
                        THROW Error{"Cannot DROP TABLE on a temporary cursor: " + rdd:Alias}
                    ENDIF
                    closed:Add(CaptureArea(rdd, SELF:_fault))
                    IF !areas:CloseArea(area)
                        THROW Error{"Could not close work area: " + rdd:Alias}
                    ENDIF
                ENDIF
            NEXT
            SELF:Prepare(database)
            BEGIN USING VAR dbf := SELF:Reserve(SELF:OldFile)
                USING VAR memo := SELF:Reserve(SELF:OldMemo)
                USING VAR index := SELF:Reserve(SELF:OldCdx)
                IF linked == NULL
                    SELF:BackupOriginals()
                ELSE
                    DbcManager.RemoveTableRegistration(database, linked, { => SELF:BackupOriginals() })
                ENDIF
            END USING
            SELF:CommitBackups()
        CATCH failure AS Exception
            VAR errors := List<Exception>{}
            TRY
                SELF:Rollback()
            CATCH recovery AS Exception
                errors:Add(recovery)
            END TRY
            IF errors:Count == 0 .AND. !DbTransactionManager.DecisionPending
                FOREACH VAR restore IN closed
                    TRY
                        Retry(restore)
                    CATCH recovery AS Exception
                        errors:Add(recovery)
                    END TRY
                NEXT
            ENDIF
            IF errors:Count != 0
                errors:Insert(0, failure)
                THROW AggregateException{"Table removal recovery failed", errors}
            ENDIF
            THROW
        FINALLY
            DbcManager.Activate(previous)
            areas:CurrentWorkareaNO := savedArea
        END TRY
        RETURN

    PUBLIC METHOD Prepare(database AS DbcDatabase, alternate := NULL AS STRING) AS VOID
        IF SELF:_persistent
            FOREACH VAR item IN SELF:_files
                item:Existed := Present(item:Target)
            NEXT
            CheckCompanions(SELF:OldFile)
        ENDIF
        IF SELF:Durable
            SELF:_schema := DbSchemaChange{SELF:OldFile, SELF:Preparation, database, alternate}
        ENDIF
        RETURN

    PRIVATE METHOD BackupOriginals() AS VOID
        FOREACH VAR item IN SELF:_files
            VAR exists := Present(item:Target)
            IF SELF:_persistent .AND. exists != item:Existed
                THROW IOException{"Table files changed during schema operation: " + item:Target}
            ENDIF
            IF exists
                SELF:_fault?:Invoke("backup", item:Target)
                IF SELF:Durable
                    SELF:_schema:MoveFile(item:Target, FALSE)
                ELSE
                    File.Move(item:Target, item:Backup)
                ENDIF
                item:Moved := TRUE
                SELF:_fault?:Invoke("backup.done", item:Target)
            ELSEIF SELF:Durable
                SELF:_schema:MoveFile(item:Target, FALSE)
            ENDIF
        NEXT
        RETURN

    PUBLIC METHOD InstallStagedFiles() AS VOID
        SELF:BackupOriginals()
        FOR VAR index := SELF:_files:Length - 1 DOWNTO 0
            VAR item := SELF:_files[index]
            IF item == SELF:_files[0] .OR. File.Exists(item:Stage)
                SELF:_fault?:Invoke("install", item:Target)
                IF SELF:Durable
                    SELF:_schema:MoveFile(item:Stage, TRUE)
                ELSE
                    File.Move(item:Stage, item:Target)
                ENDIF
                item:Installed := TRUE
                SELF:_fault?:Invoke("install.done", item:Target)
            ELSEIF SELF:Durable
                SELF:_schema:MoveFile(item:Stage, TRUE)
            ENDIF
        NEXT
        RETURN

    PUBLIC METHOD CreatingIndex() AS VOID
        SELF:_files[2]:Installed := TRUE
        RETURN

    PUBLIC METHOD CommitBackups(result := NULL AS IRdd) AS VOID
        IF SELF:_schema != NULL
            SELF:_schema:Commit(result)
            SELF:Committed := TRUE
            RETURN
        ENDIF
        SELF:Committed := TRUE
        FOREACH VAR item IN SELF:_files
            IF item:Moved
                TRY
                    Retry({ => SELF:DeleteFile("cleanup", item:Backup) })
                CATCH failure AS Exception
                    System.Diagnostics.Trace.TraceWarning("Committed schema change left backup " + item:Backup + " " + failure:Message)
                END TRY
            ENDIF
        NEXT
        RETURN

    PUBLIC METHOD Rollback() AS VOID
        IF SELF:_schema != NULL
            SELF:_schema:Rollback()
            RETURN
        ELSEIF SELF:Durable
            SELF:Preparation:Cancel()
            RETURN
        ENDIF
        IF SELF:Committed
            RETURN
        ENDIF
        VAR errors := List<Exception>{}
        // Restore the DBF last. Never expose it with missing original sidecars.
        FOR VAR index := SELF:_files:Length - 1 DOWNTO 0
            VAR item := SELF:_files[index]
            TRY
                IF item:Installed
                    Retry({ => SELF:DeleteFile("undo.install", item:Target) })
                    item:Installed := FALSE
                ENDIF
                IF item:Moved .AND. (index != 0 .OR. errors:Count == 0)
                    Retry({ =>
                        SELF:_fault?:Invoke("restore", item:Target)
                        File.Move(item:Backup, item:Target)
                    })
                    item:Moved := FALSE
                ENDIF
            CATCH failure AS Exception
                errors:Add(failure)
            END TRY
        NEXT
        IF errors:Count > 0
            SELF:ReportBackups(errors)
            THROW AggregateException{"Table restoration failed", errors}
        ENDIF
        RETURN

    PUBLIC METHOD ReportBackups(errors AS List<Exception>) AS VOID
        FOREACH VAR item IN SELF:_files
            IF item:Moved
                errors:Add(IOException{"Unrestored backup " + item:Backup + " for " + item:Target})
            ENDIF
        NEXT
        RETURN

    PUBLIC METHOD CleanupStagedFiles() AS VOID
        VAR errors := List<Exception>{}
        FOREACH VAR item IN SELF:_files
            TRY
                Retry({ => SELF:DeleteFile("stage.cleanup", item:Stage) })
            CATCH failure AS Exception
                errors:Add(failure)
            END TRY
        NEXT
        IF errors:Count > 0
            THROW AggregateException{"Stage cleanup failed", errors}
        ENDIF
        RETURN

    PUBLIC STATIC METHOD Retry(action AS Action) AS VOID
        TRY
            action()
        CATCH first AS Exception
            TRY
                action()
            CATCH second AS Exception
                THROW AggregateException{first, second}
            END TRY
        END TRY
        RETURN

    PRIVATE METHOD DeleteFile(operation AS STRING, path AS STRING) AS VOID
        SELF:_fault?:Invoke(operation, path)
        File.Delete(path)
        RETURN
END CLASS

INTERNAL SEALED CLASS TableMutationFile
    INTERNAL INITONLY Target AS STRING
    INTERNAL INITONLY Stage AS STRING
    INTERNAL INITONLY Backup AS STRING
    INTERNAL Existed AS LOGIC
    INTERNAL Moved AS LOGIC
    INTERNAL Installed AS LOGIC

    INTERNAL CONSTRUCTOR(target AS STRING, stage AS STRING, backup AS STRING, extension AS STRING)
        SELF:Target := Path.ChangeExtension(target, extension)
        SELF:Stage := Path.ChangeExtension(stage, extension)
        SELF:Backup := Path.ChangeExtension(backup, extension)
        RETURN
END CLASS

END NAMESPACE
