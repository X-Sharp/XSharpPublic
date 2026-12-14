//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Linq
USING System.Text
BEGIN NAMESPACE XSharp.VFP

INTERNAL CLASS SqlTableFileSwap
    INTERNAL PROPERTY OldFile AS STRING GET SELF:_files[1]:Target
    INTERNAL PROPERTY OldMemo AS STRING GET SELF:_files[2]:Target
    INTERNAL PROPERTY OldCdx AS STRING GET SELF:_files[3]:Target
    INTERNAL PROPERTY NewFile AS STRING GET SELF:_files[1]:Stage
    INTERNAL PROPERTY NewCdx AS STRING GET SELF:_files[3]:Stage
    PRIVATE INITONLY _files AS SqlMutationFile[]
    INTERNAL Committed AS LOGIC
    INTERNAL Durable AS LOGIC
    INTERNAL INITONLY Preparation AS JournalPreparation
    PRIVATE _schema AS DbSchemaChange
    [ThreadStatic];
    INTERNAL STATIC Fault := NULL AS Action<STRING, STRING>

    INTERNAL STATIC METHOD Check(operation AS STRING, path AS STRING) AS VOID
        Fault?:Invoke(operation, path)
        RETURN

    INTERNAL CONSTRUCTOR(oldFile AS STRING, memoExt AS STRING, uniqueToken AS STRING, stagedPrefix := "_SQLALT" AS STRING, persistent := TRUE AS LOGIC)
        SELF:Durable := persistent .AND. DbSchemaChange.Enabled
        IF SELF:Durable
            stagedPrefix := "_SQLDDL"
        ENDIF
        LOCAL directory := Path.GetDirectoryName(oldFile) AS STRING
        LOCAL dataExt := Path.GetExtension(oldFile) AS STRING
        LOCAL tempBase := Path.Combine(directory, stagedPrefix + uniqueToken) AS STRING
        LOCAL backupBase := Path.Combine(directory, "_SQLBAK" + uniqueToken) AS STRING

        SELF:_files := <SqlMutationFile>{SqlMutationFile{oldFile, tempBase, backupBase, dataExt}, ;
            SqlMutationFile{oldFile, tempBase, backupBase, memoExt}, ;
            SqlMutationFile{oldFile, tempBase, backupBase, ".CDX"}}
        IF SELF:Durable
            SELF:Preparation := JournalPreparation.Start(oldFile, Guid.Parse(uniqueToken), TRUE)
        ENDIF
        RETURN

    INTERNAL METHOD Prepare(database AS DbcDatabase, alternate := NULL AS STRING) AS VOID
        IF SELF:Durable
            SELF:_schema := DbSchemaChange{SELF:OldFile, SELF:Preparation, database, alternate}
        ENDIF
        RETURN

    INTERNAL METHOD BackupOriginals() AS VOID
        FOREACH VAR item IN SELF:_files
            IF File.Exists(item:Target)
                Check("backup", item:Target)
                IF SELF:Durable
                    SELF:_schema:MoveFile(item:Target, FALSE)
                ELSE
                    File.Move(item:Target, item:Backup)
                ENDIF
                item:Moved := TRUE
                Check("backup.done", item:Target)
            ELSEIF SELF:Durable
                SELF:_schema:MoveFile(item:Target, FALSE)
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD InstallStagedFiles() AS VOID
        SELF:BackupOriginals()
        FOR VAR index := SELF:_files:Length DOWNTO 1
            VAR item := SELF:_files[index]
            IF item == SELF:_files[1] .OR. File.Exists(item:Stage)
                Check("install", item:Target)
                IF SELF:Durable
                    SELF:_schema:MoveFile(item:Stage, TRUE)
                ELSE
                    File.Move(item:Stage, item:Target)
                ENDIF
                item:Installed := TRUE
                Check("install.done", item:Target)
            ELSEIF SELF:Durable
                SELF:_schema:MoveFile(item:Stage, TRUE)
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD CreatingIndex() AS VOID
        SELF:_files[3]:Installed := TRUE
        RETURN

    INTERNAL METHOD CommitBackups(result := NULL AS IRdd) AS VOID
        IF SELF:_schema != NULL
            SELF:_schema:Commit(result)
            SELF:Committed := TRUE
            RETURN
        ENDIF
        SELF:Committed := TRUE
        FOREACH VAR item IN SELF:_files
            IF item:Moved
                TRY
                    Retry({ => DeleteFile("cleanup", item:Backup) })
                CATCH failure AS Exception
                    System.Diagnostics.Trace.TraceWarning("Committed SQL change left backup " + item:Backup + " " + failure:Message)
                END TRY
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD Rollback() AS VOID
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
        FOR VAR index := SELF:_files:Length DOWNTO 1
            VAR item := SELF:_files[index]
            TRY
                IF item:Installed
                    Retry({ => DeleteFile("undo.install", item:Target) })
                    item:Installed := FALSE
                ENDIF
                IF item:Moved .AND. (index != 1 .OR. errors:Count == 0)
                    Retry({ =>
                        Check("restore", item:Target)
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

    INTERNAL METHOD ReportBackups(errors AS List<Exception>) AS VOID
        FOREACH VAR item IN SELF:_files
            IF item:Moved
                errors:Add(IOException{"Unrestored backup " + item:Backup + " for " + item:Target})
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD CleanupStagedFiles() AS VOID
        VAR errors := List<Exception>{}
        FOREACH VAR item IN SELF:_files
            TRY
                Retry({ => DeleteFile("stage.cleanup", item:Stage) })
            CATCH failure AS Exception
                errors:Add(failure)
            END TRY
        NEXT
        IF errors:Count > 0
            THROW AggregateException{"Stage cleanup failed", errors}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD Retry(action AS Action) AS VOID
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

    PRIVATE STATIC METHOD DeleteFile(operation AS STRING, path AS STRING) AS VOID
        Check(operation, path)
        File.Delete(path)
        RETURN
END CLASS

INTERNAL SEALED CLASS SqlMutationFile
    INTERNAL INITONLY Target AS STRING
    INTERNAL INITONLY Stage AS STRING
    INTERNAL INITONLY Backup AS STRING
    INTERNAL Moved AS LOGIC
    INTERNAL Installed AS LOGIC

    INTERNAL CONSTRUCTOR(target AS STRING, stage AS STRING, backup AS STRING, extension AS STRING)
        SELF:Target := Path.ChangeExtension(target, extension)
        SELF:Stage := Path.ChangeExtension(stage, extension)
        SELF:Backup := Path.ChangeExtension(backup, extension)
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    // Capture cursor-only metadata before closing the original work area.
    // Publish the recovery action before changing the delete-on-close flag.
    PRIVATE STATIC METHOD SuspendMutationArea(rdd AS IRdd, restoreArea OUT System.Action, ;
        temporaryPath OUT STRING, capturedRules OUT DatabasePropertyCollection) AS VOID
        VAR area := rdd:Area
        VAR aliasName := rdd:Alias
        VAR path := (STRING)rdd:Info(DBI_FULLPATH, NULL)
        VAR driver := rdd:Driver
        VAR record := rdd:RecNo
        VAR wasBof := rdd:BoF
        VAR wasEof := rdd:EoF
        VAR focus := Convert.ToInt32(rdd:OrderInfo(DBOI_NUMBER, DbOrderInfo{}))
        VAR shared := rdd:Shared
        VAR readOnly := (LOGIC)rdd:Info(DBI_READONLY, NULL)
        VAR temporary := rdd:Info(DBI_ISTEMPORARY, NULL) IS LOGIC VAR flag .AND. flag
        VAR originalSchema := ReadSqlSchema(rdd)
        VAR candidateTags := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL hasCustomTags := FALSE AS LOGIC
        LOCAL properties := NULL AS DatabasePropertyCollection[]
        LOCAL recordRules := NULL AS DatabasePropertyCollection
        IF temporary
            VAR count := Convert.ToInt32(rdd:OrderInfo(DBOI_ORDERCOUNT, DbOrderInfo{}))
            FOR LOCAL index := 1 AS INT TO count
                VAR order := DbOrderInfo{}
                order:Order := index
                IF rdd:OrderInfo((DWORD)DbOrder_Info.DBOI_CANDIDATE, order) IS LOGIC VAR candidate .AND. candidate
                    candidateTags:Add((STRING)rdd:OrderInfo(DBOI_NAME, order))
                ELSEIF rdd:OrderInfo((DWORD)DbOrder_Info.DBOI_CUSTOM, order) IS LOGIC VAR isCustom .AND. isCustom
                    hasCustomTags := TRUE
                ENDIF
            NEXT
            properties := Enumerable.Range(1, rdd:FieldCount):Select({ position => rdd:GetField(position):Properties }):ToArray()
            IF rdd IS IDbWriteRules VAR originalRules
                recordRules := originalRules:RecordRuleProperties
            ENDIF
        ENDIF
        temporaryPath := IIF(temporary, path, "")
        capturedRules := recordRules
        restoreArea := { =>
            SqlTableFileSwap.Check("area.restore", path)
            VAR restored := SqlWorkarea.TryGetRdd(aliasName)
            IF restored != NULL .AND. !Object.ReferenceEquals(restored, rdd) .AND. ;
                    (restored:Area != area .OR. SqlDatabaseAdapter.MatchingArea(aliasName, path) == NULL)
                THROW Error{"Cannot restore a reassigned alias: " + aliasName}
            ENDIF
            IF restored == NULL
                IF RuntimeState.Workareas:GetRDD(area) != NULL
                    THROW Error{"Cannot restore an occupied work area: " + aliasName}
                ENDIF
                SqlWorkarea.SelectAreaFast(area)
                LOCAL opened AS LOGIC
                IF candidateTags:Count != 0 .OR. hasCustomTags
                    opened := CoreDb.UseArea(FALSE, rdd:GetType(), path, aliasName, shared, readOnly, ;
                        { cursor => ApplyCursorFieldNames(cursor, originalSchema) }, candidateTags)
                ELSE
                    opened := DbUseArea(FALSE, driver, path, aliasName, shared, readOnly)
                ENDIF
                IF !opened
                    THROW Error{"Could not restore table " + aliasName}
                ENDIF
                restored := SqlWorkarea.GetRddRequired(aliasName, "restored table")
            ENDIF
            IF temporary
                ApplyCursorFieldNames(restored, originalSchema)
                FOR LOCAL position := 1 AS INT TO properties:Length
                    restored:GetField(position):Properties := properties[position]
                NEXT
                IF restored IS IDbWriteRules VAR restoredRules
                    restoredRules:RecordRuleProperties := recordRules
                ENDIF
                restored:Info(DBI_ISTEMPORARY, TRUE)
            ENDIF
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
        IF temporary
            rdd:Info(DBI_ISTEMPORARY, FALSE)
        ENDIF
        SqlTableFiles.CloseOwned(rdd)
        RETURN

    PRIVATE STATIC METHOD SuspendTrackedArea(rdd AS IRdd, closed AS List<Action>) AS VOID
        LOCAL restore := NULL AS Action
        TRY
            SuspendMutationArea(rdd, OUT restore, OUT VAR _, OUT VAR _)
        FINALLY
            IF restore != NULL
                closed:Add(restore)
            ENDIF
        END TRY
        RETURN

    INTERNAL STATIC METHOD CloseMutationArea(aliasName AS STRING, path := NULL AS STRING) AS VOID
        SqlTableFiles.CloseOwned(IIF(path == NULL, SqlWorkarea.TryGetRdd(aliasName), SqlDatabaseAdapter.MatchingArea(aliasName, path)))
        RETURN

    PRIVATE STATIC METHOD RecoverTableMutation(command AS STRING, failure AS Exception, swap AS SqlTableFileSwap, ;
        stageAlias AS STRING, targetAlias AS STRING, opening AS LOGIC, restorePrevious AS System.Action, ;
        areaScope AS SqlWorkAreaScope, closed := NULL AS List<Action>) AS VOID
        IF swap != NULL .AND. swap:Committed
            RETURN
        ENDIF
        VAR errors := List<Exception>{}
        TryMutationRecovery({ => CloseMutationArea(stageAlias, swap?:NewFile) }, errors)
        IF opening
            TryMutationRecovery({ => CloseMutationArea(targetAlias, swap?:OldFile) }, errors)
        ENDIF
        IF swap != NULL .AND. (errors:Count == 0 .OR. swap:Durable)
            TryMutationRecovery({ => swap:Rollback() }, errors, FALSE)
        ELSEIF swap != NULL
            swap:ReportBackups(errors)
        ENDIF
        IF errors:Count == 0 .AND. !DbTransactionManager.DecisionPending
            TryMutationRecovery(restorePrevious, errors)
            IF closed != NULL
                FOREACH VAR restore IN closed
                    TryMutationRecovery(restore, errors)
                NEXT
            ENDIF
        ENDIF
        IF swap != NULL .AND. !swap:Durable .AND. !DbTransactionManager.DecisionPending .AND. !DbTransactionManager.CleanupPending
            TryMutationRecovery({ => swap:CleanupStagedFiles() }, errors, FALSE)
        ENDIF
        TryMutationRecovery({ => areaScope:Restore() }, errors)
        IF errors:Count != 0
            errors:Insert(0, failure)
            THROW AggregateException{command + " recovery failed", errors}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryMutationRecovery(action AS System.Action, errors AS List<Exception>, retryAction := TRUE AS LOGIC) AS VOID
        IF action != NULL
            TRY
                IF retryAction
                    SqlTableFileSwap.Retry(action)
                ELSE
                    action()
                ENDIF
            CATCH failure AS Exception
                errors:Add(failure)
            END TRY
        ENDIF
        RETURN

END CLASS

END NAMESPACE
