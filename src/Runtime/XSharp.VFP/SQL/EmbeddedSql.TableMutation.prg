//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data.Sql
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

PARTIAL STATIC CLASS FoxEmbeddedSQL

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
            VAR originalSchema := SqlEngine.ReadSqlSchema(rdd)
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
                restoreNames := { cursor => SqlEngine.ApplyCursorFieldNames(cursor, originalSchema) }
            ENDIF
            restoreCursor := { restored =>
                SqlEngine.ApplyCursorFieldNames(restored, originalSchema)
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
