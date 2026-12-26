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
BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlTableFileSwap INHERIT DbTableFileSwap
    [ThreadStatic];
    INTERNAL STATIC Fault := NULL AS Action<STRING, STRING>

    INTERNAL STATIC METHOD Check(operation AS STRING, path AS STRING) AS VOID
        Fault?:Invoke(operation, path)
        RETURN

    INTERNAL CONSTRUCTOR(oldFile AS STRING, memoExt AS STRING, uniqueToken AS STRING, stagedPrefix := "_SQLALT" AS STRING, persistent := TRUE AS LOGIC)
        SUPER(oldFile, memoExt, uniqueToken, stagedPrefix, persistent, Fault)
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    PRIVATE STATIC METHOD InstallNewTable(swap AS SqlTableFileSwap, database AS DbcDatabase, ;
        path AS STRING, aliasName AS STRING, alternatePath := NULL AS STRING) AS VOID
        swap:Prepare(database, alternatePath)
        CheckNewTable(path, aliasName, Path.GetExtension(swap:OldMemo))
        swap:InstallStagedFiles()
        RETURN

    // Shared SQL has no SAFETY switch. Never replace a persistent destination,
    // including an unrelated memo or structural index with the same base name.
    PRIVATE STATIC METHOD CheckNewTable(path AS STRING, aliasName AS STRING, memoExtension AS STRING) AS VOID
        IF !SqlCommandPolicy.RequiresFreeTables
            VAR existing := DbTableFileSwap.FindOpenTable(path)
            IF SqlCursor.GetStorage(existing) != NULL
                CheckSingleOpenArea(existing, path)
            ENDIF
            RETURN
        ENDIF
        IF !String.Equals(Path.GetExtension(path), ".dbf", StringComparison.OrdinalIgnoreCase) .OR. ;
            path:Contains("!") .OR. String.IsNullOrEmpty(aliasName)
            THROW Error{"Expected a free DBF table: " + path}
        ENDIF
        IF File.Exists(path) .OR. Used(aliasName) .OR. DbTableFileSwap.FindOpenTable(path) != NULL
            THROW Error{"Table or alias already exists: " + path}
        ENDIF
        DbTableFileSwap.CheckCompanions(path)
        // The shared swap checks FPT and CDX. Never adopt existing classic companions.
        CheckAbsentCompanion(Path.ChangeExtension(path, ".dbt"))
        CheckAbsentCompanion(Path.ChangeExtension(path, ".ntx"))
        // A DBV can be a standalone DBFBLOB file. Only DBV output claims this path.
        IF memoExtension == ".dbv"
            CheckAbsentCompanion(Path.ChangeExtension(path, memoExtension))
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CheckAbsentCompanion(path AS STRING) AS VOID
        TRY
            File.GetAttributes(path)
        CATCH AS FileNotFoundException
            RETURN
        END TRY
        THROW Error{"Table companion already exists: " + path}

    PRIVATE STATIC METHOD CheckSingleOpenArea(rdd AS IRdd, path AS STRING) AS VOID
        FOREACH VAR area IN RuntimeState.Workareas:OpenAliases:Values
            VAR other := RuntimeState.Workareas:GetRDD(area)
            IF other != NULL .AND. !Object.ReferenceEquals(other, rdd) .AND. ;
                String.Equals((STRING)other:Info(DBI_FULLPATH, NULL), path, StringComparison.OrdinalIgnoreCase)
                THROW Error{"Table is open more than once: " + path}
            ENDIF
        NEXT
        RETURN

    // Closing a work area loses its locks. Validate ownership before suspending it.
    PRIVATE STATIC METHOD CheckSchemaTarget(rdd AS IRdd, allowCursor AS LOGIC, allowTable AS LOGIC) AS STRING
        IF rdd == NULL .OR. !String.Equals(rdd:Driver, SqlDatabaseAdapter.VfpDriver, StringComparison.OrdinalIgnoreCase) .OR. ;
            (LOGIC)rdd:Info(DBI_ISREADONLY, NULL) .OR. !String.IsNullOrEmpty(SqlTableCatalog.GetLinkedCatalogPath(rdd))
            THROW Error{"Expected a writable, open, free DBFVFP work area"}
        ENDIF
        VAR temporary := (LOGIC)rdd:Info(DBI_ISTEMPORARY, NULL)
        IF !IIF(temporary, allowCursor, allowTable)
            THROW Error{"Invalid table or cursor target: " + rdd:Alias}
        ENDIF
        IF (LOGIC)rdd:Info(DBI_ISFLOCK, NULL) .OR. System.Convert.ToInt32(rdd:Info(DBI_LOCKCOUNT, NULL)) != 0 .OR. ;
            (rdd IS IVfpHeaderLock VAR header .AND. header:HasExplicitHeaderLock)
            THROW Error{"Cannot close a locked work area: " + rdd:Alias}
        ENDIF
        VAR path := (STRING)rdd:Info(DBI_FULLPATH, NULL)
        CheckSingleOpenArea(rdd, path)

        // DBFVFP can also open older DBF formats. Check the version and database
        // container flag on the actual handle without disturbing its position.
        IF !String.Equals(Path.GetExtension(path), ".dbf", StringComparison.OrdinalIgnoreCase) .OR. ;
           !(rdd:Info(DBI_FILESTREAM, NULL) IS FileStream VAR stream)
            THROW Error{"Cannot verify DBF format: " + path}
        ENDIF
        VAR position := stream:Position
        TRY
            stream:Position := 0
            VAR version := stream:ReadByte()
            stream:Position := 28
            IF version < 0x30 .OR. version > 0x32 .OR. _AND(stream:ReadByte(), 4) != 0
                THROW Error{"Expected a free VFP-format table: " + path}
            ENDIF
        FINALLY
            stream:Position := position
        END TRY
        DbSchemaChange.CheckPending(path)
        RETURN path

    // Capture cursor-only metadata before closing the original work area.
    // Publish the recovery action before changing the delete-on-close flag.
    PRIVATE STATIC METHOD SuspendMutationArea(rdd AS IRdd, restoreArea OUT System.Action, ;
        temporaryPath OUT STRING, capturedRules OUT DatabasePropertyCollection) AS VOID
        VAR temporary := rdd:Info(DBI_ISTEMPORARY, NULL) IS LOGIC VAR flag .AND. flag
        LOCAL candidateTags := NULL AS HashSet<STRING>
        LOCAL restoreCursor := NULL AS Action<IRdd>
        LOCAL restoreNames := NULL AS Action<IRdd>
        LOCAL recordRules := NULL AS DatabasePropertyCollection
        IF temporary
            VAR originalSchema := SqlCursorSchema.Read(rdd)
            candidateTags := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
            LOCAL hasCustomTags := FALSE AS LOGIC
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
            VAR properties := Enumerable.Range(1, rdd:FieldCount):Select({ position => rdd:GetField(position):Properties }):ToArray()
            IF rdd IS IDbWriteRules VAR originalRules
                recordRules := originalRules:RecordRuleProperties
            ENDIF
            IF candidateTags:Count != 0 .OR. hasCustomTags
                restoreNames := { cursor => SqlCursorSchema.ApplyFieldNames(cursor, originalSchema) }
            ENDIF
            restoreCursor := { restored =>
                SqlCursorSchema.ApplyFieldNames(restored, originalSchema)
                FOR LOCAL position := 1 AS INT TO properties:Length
                    restored:GetField(position):Properties := properties[position]
                NEXT
                IF restored IS IDbWriteRules VAR restoredRules
                    restoredRules:RecordRuleProperties := recordRules
                ENDIF
                restored:Info(DBI_ISTEMPORARY, TRUE)
            }
        ENDIF
        temporaryPath := IIF(temporary, (STRING)rdd:Info(DBI_FULLPATH, NULL), "")
        IF temporary
            IF !SqlCommandPolicy.RequiresFreeTables
                CheckSingleOpenArea(rdd, temporaryPath)
            ENDIF
            // Validate before a writable reopen can adopt an unrelated structural index.
            DbTableFileSwap.CheckCompanions(temporaryPath, rdd)
        ENDIF
        capturedRules := recordRules
        restoreArea := DbTableFileSwap.CaptureArea(rdd, SqlTableFileSwap.Fault, restoreCursor, restoreNames, candidateTags)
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
