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
    INTERNAL OldFile AS STRING
    INTERNAL OldMemo AS STRING
    INTERNAL OldCdx AS STRING
    INTERNAL NewFile AS STRING
    INTERNAL NewMemo AS STRING
    INTERNAL NewCdx AS STRING
    INTERNAL BackupFile AS STRING
    INTERNAL BackupMemo AS STRING
    INTERNAL BackupCdx AS STRING
    INTERNAL OriginalMoved AS LOGIC
    INTERNAL MemoMoved AS LOGIC
    INTERNAL CdxMoved AS LOGIC
    INTERNAL ReplacementInstalled AS LOGIC
    INTERNAL ReplacementMemoInstalled AS LOGIC
    INTERNAL ReplacementCdxInstalled AS LOGIC
    INTERNAL Committed AS LOGIC

    INTERNAL CONSTRUCTOR(oldFile AS STRING, memoExt AS STRING, uniqueToken AS STRING, stagedPrefix := "_SQLALT" AS STRING)
        LOCAL directory := Path.GetDirectoryName(oldFile) AS STRING
        LOCAL dataExt := Path.GetExtension(oldFile) AS STRING
        LOCAL tempBase := Path.Combine(directory, stagedPrefix + uniqueToken) AS STRING
        LOCAL backupBase := Path.Combine(directory, "_SQLBAK" + uniqueToken) AS STRING

        SELF:OldFile := oldFile
        SELF:OldMemo := Path.ChangeExtension(oldFile, memoExt)
        SELF:OldCdx := Path.ChangeExtension(oldFile, ".CDX")
        SELF:NewFile := Path.ChangeExtension(tempBase, dataExt)
        SELF:NewMemo := Path.ChangeExtension(tempBase, memoExt)
        SELF:NewCdx := Path.ChangeExtension(tempBase, ".CDX")
        SELF:BackupFile := Path.ChangeExtension(backupBase, dataExt)
        SELF:BackupMemo := Path.ChangeExtension(backupBase, memoExt)
        SELF:BackupCdx := Path.ChangeExtension(backupBase, ".CDX")
        RETURN

    INTERNAL METHOD InstallStagedFiles() AS VOID
        IF File.Exists(SELF:OldFile)
            File.Move(SELF:OldFile, SELF:BackupFile)
            SELF:OriginalMoved := TRUE
        ENDIF
        IF File.Exists(SELF:OldMemo)
            File.Move(SELF:OldMemo, SELF:BackupMemo)
            SELF:MemoMoved := TRUE
        ENDIF
        IF File.Exists(SELF:OldCdx)
            File.Move(SELF:OldCdx, SELF:BackupCdx)
            SELF:CdxMoved := TRUE
        ENDIF
        File.Move(SELF:NewFile, SELF:OldFile)
        SELF:ReplacementInstalled := TRUE
        IF File.Exists(SELF:NewMemo)
            File.Move(SELF:NewMemo, SELF:OldMemo)
            SELF:ReplacementMemoInstalled := TRUE
        ENDIF
        IF File.Exists(SELF:NewCdx)
            File.Move(SELF:NewCdx, SELF:OldCdx)
            SELF:ReplacementCdxInstalled := TRUE
        ENDIF
        RETURN

    INTERNAL METHOD CommitBackups() AS VOID
        SELF:Committed := TRUE
        TryDeleteFile(SELF:BackupFile)
        IF SELF:MemoMoved
            TryDeleteFile(SELF:BackupMemo)
        ENDIF
        IF SELF:CdxMoved
            TryDeleteFile(SELF:BackupCdx)
        ENDIF
        RETURN

    INTERNAL METHOD Rollback() AS VOID
        IF SELF:ReplacementInstalled
            DeleteIfExists(SELF:OldFile)
        ENDIF
        IF SELF:ReplacementMemoInstalled
            DeleteIfExists(SELF:OldMemo)
        ENDIF
        IF SELF:ReplacementCdxInstalled
            DeleteIfExists(SELF:OldCdx)
        ENDIF
        IF SELF:OriginalMoved .AND. File.Exists(SELF:BackupFile)
            File.Move(SELF:BackupFile, SELF:OldFile)
        ENDIF
        IF SELF:MemoMoved .AND. File.Exists(SELF:BackupMemo)
            File.Move(SELF:BackupMemo, SELF:OldMemo)
        ENDIF
        IF SELF:CdxMoved .AND. File.Exists(SELF:BackupCdx)
            File.Move(SELF:BackupCdx, SELF:OldCdx)
        ENDIF
        RETURN

    INTERNAL METHOD CleanupStagedFiles() AS VOID
        DeleteIfExists(SELF:NewFile)
        DeleteIfExists(SELF:NewMemo)
        DeleteIfExists(SELF:NewCdx)
        RETURN

    PRIVATE STATIC METHOD DeleteIfExists(filePath AS STRING) AS VOID
        IF !String.IsNullOrEmpty(filePath) .AND. File.Exists(filePath)
            File.Delete(filePath)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryDeleteFile(filePath AS STRING) AS VOID
        TRY
            DeleteIfExists(filePath)
        CATCH
            NOP
        END TRY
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
            VAR restored := SqlWorkarea.TryGetRdd(aliasName)
            IF restored == NULL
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
            restored:GoTo(record)
        }
        IF temporary
            rdd:Info(DBI_ISTEMPORARY, FALSE)
        ENDIF
        CloseMutationArea(aliasName)
        RETURN

    PRIVATE STATIC METHOD CloseMutationArea(aliasName AS STRING) AS VOID
        VAR rdd := SqlWorkarea.TryGetRdd(aliasName)
        IF rdd != NULL .AND. !RuntimeState.Workareas:CloseArea(rdd:Area)
            THROW Error{"Could not close table " + aliasName}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD RecoverTableMutation(command AS STRING, failure AS Exception, swap AS SqlTableFileSwap, ;
        stageAlias AS STRING, targetAlias AS STRING, opening AS LOGIC, restorePrevious AS System.Action, ;
        areaScope AS SqlWorkAreaScope) AS VOID
        VAR errors := List<Exception>{}
        TryMutationRecovery({ => CloseMutationArea(stageAlias) }, errors)
        IF opening
            TryMutationRecovery({ => CloseMutationArea(targetAlias) }, errors)
        ENDIF
        IF swap != NULL
            TryMutationRecovery({ => swap:Rollback() }, errors)
        ENDIF
        TryMutationRecovery(restorePrevious, errors)
        IF swap != NULL
            TryMutationRecovery({ => swap:CleanupStagedFiles() }, errors)
        ENDIF
        TryMutationRecovery({ => areaScope:Restore() }, errors)
        IF errors:Count != 0
            errors:Insert(0, failure)
            THROW AggregateException{command + " recovery failed", errors}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryMutationRecovery(action AS System.Action, errors AS List<Exception>) AS VOID
        IF action != NULL
            TRY
                action()
            CATCH failure AS Exception
                errors:Add(failure)
            END TRY
        ENDIF
        RETURN

END CLASS

END NAMESPACE
