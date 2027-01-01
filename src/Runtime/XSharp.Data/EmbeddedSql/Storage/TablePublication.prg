//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.IO

BEGIN NAMESPACE XSharp.Data.Sql

// Own one publication, including failures before staging and after the commit decision.
INTERNAL SEALED CLASS SqlTablePublication
    INTERNAL INITONLY AreaScope := SqlWorkAreaScope.Capture() AS SqlWorkAreaScope
    INTERNAL Swap AS SqlTableFileSwap
    INTERNAL StageAlias := "" AS STRING
    PRIVATE _alter AS LOGIC
    PRIVATE _opening AS LOGIC
    PRIVATE _restorePrevious AS Action
    PRIVATE _oldTemporaryPath AS STRING
    PRIVATE _closed AS List<Action>

    INTERNAL METHOD Stage(path AS STRING, memoExtension AS STRING, prefix AS STRING) AS SqlTableFileSwap
        VAR token := SqlTemporaryNames.NewToken()
        SELF:Swap := SqlTableFileSwap{path, memoExtension, token, "_" + prefix}
        SELF:StageAlias := SqlTemporaryNames.NewAliasWithToken(prefix, token)
        RETURN SELF:Swap

    // ALTER must capture the old cursor's rules and clear delete-on-close before staging.
    INTERNAL METHOD StageAlter(path AS STRING, memoExtension AS STRING, source AS IRdd, ;
        temporary AS LOGIC) AS DatabasePropertyCollection
        SELF:_alter := TRUE
        VAR token := SqlTemporaryNames.NewToken()
        SELF:StageAlias := SqlTemporaryNames.NewAliasWithToken("SQLALT", token)
        SqlTableMutation.SuspendMutationArea(source, OUT SELF:_restorePrevious, OUT VAR _, OUT VAR rules)
        SELF:Swap := SqlTableFileSwap{path, memoExtension, token, "_SQLALT", !temporary}
        RETURN rules

    INTERNAL METHOD SuspendPrevious(aliasName AS STRING) AS VOID
        IF !SqlCommandPolicy.RequiresFreeTables
            VAR previous := SqlWorkarea.TryGetRdd(aliasName)
            IF previous != NULL
                SqlTableMutation.SuspendMutationArea(previous, OUT SELF:_restorePrevious, OUT SELF:_oldTemporaryPath, OUT VAR _)
            ENDIF
        ENDIF
        RETURN

    INTERNAL METHOD SuspendDestinations(openAlias AS STRING, alternatePath AS STRING) AS VOID
        IF !SqlCommandPolicy.RequiresFreeTables
            SELF:_closed := List<Action>{}
            FOR LOCAL area := 1u AS DWORD TO Workareas.MaxWorkareas
                VAR rdd := RuntimeState.Workareas:GetRDD(area)
                IF rdd == NULL
                    LOOP
                ENDIF
                VAR path := (STRING)rdd:Info(DBI_FULLPATH, NULL)
                IF !String.Equals(rdd:Alias, openAlias, StringComparison.OrdinalIgnoreCase) .AND. ;
                    !String.Equals(path, SELF:Swap:OldFile, StringComparison.OrdinalIgnoreCase) .AND. ;
                    (String.IsNullOrEmpty(alternatePath) .OR. !String.Equals(path, alternatePath, StringComparison.OrdinalIgnoreCase))
                    LOOP
                ENDIF
                SELF:SuspendTrackedArea(rdd)
            NEXT
        ENDIF
        RETURN

    PRIVATE METHOD SuspendTrackedArea(rdd AS IRdd) AS VOID
        LOCAL restore := NULL AS Action
        TRY
            SqlTableMutation.SuspendMutationArea(rdd, OUT restore, OUT VAR _, OUT VAR _)
        FINALLY
            IF restore != NULL
                SELF:_closed:Add(restore)
            ENDIF
        END TRY
        RETURN

    INTERNAL METHOD Install(database AS DbcDatabase, targetAlias AS STRING, alternatePath := NULL AS STRING) AS VOID
        SELF:Swap:Prepare(database, alternatePath)
        IF !SELF:_alter
            SqlTableMutation.CheckNewTable(SELF:Swap:OldFile, targetAlias, Path.GetExtension(SELF:Swap:OldMemo))
        ENDIF
        SELF:Swap:InstallStagedFiles()
        SELF:_opening := TRUE
        RETURN

    INTERNAL METHOD Commit(aliasName AS STRING) AS VOID
        SELF:Swap:CommitBackups(SqlWorkarea.TryGetRdd(aliasName))
        IF !String.IsNullOrEmpty(SELF:_oldTemporaryPath) .AND. ;
           !String.Equals(SELF:Swap:OldFile, SELF:_oldTemporaryPath, StringComparison.OrdinalIgnoreCase)
            SqlTableFiles.CloseAndDeleteCursor("", SELF:_oldTemporaryPath)
        ENDIF
        RETURN

    // A table opened solely by ALTER must stay closed after rollback.
    INTERNAL METHOD Recover(command AS STRING, failure AS Exception, targetAlias AS STRING, opened := FALSE AS LOGIC) AS VOID
        IF SELF:Swap != NULL .AND. SELF:Swap:Committed
            RETURN
        ENDIF
        VAR errors := List<Exception>{}
        TryMutationRecovery({ => SqlTableMutation.CloseMutationArea(SELF:StageAlias, SELF:Swap?:NewFile) }, errors)
        IF SELF:_opening .OR. opened
            TryMutationRecovery({ => SqlTableMutation.CloseMutationArea(targetAlias, SELF:Swap?:OldFile) }, errors)
        ENDIF
        IF SELF:Swap != NULL .AND. (errors:Count == 0 .OR. SELF:Swap:Durable)
            TryMutationRecovery({ => SELF:Swap:Rollback() }, errors, FALSE)
        ELSEIF SELF:Swap != NULL
            SELF:Swap:ReportBackups(errors)
        ENDIF
        IF errors:Count == 0 .AND. !DbTransactionManager.DecisionPending
            IF !opened
                TryMutationRecovery(SELF:_restorePrevious, errors)
            ENDIF
            IF SELF:_closed != NULL
                FOREACH VAR restore IN SELF:_closed
                    TryMutationRecovery(restore, errors)
                NEXT
            ENDIF
        ENDIF
        IF SELF:Swap != NULL .AND. !SELF:Swap:Durable .AND. !DbTransactionManager.DecisionPending .AND. !DbTransactionManager.CleanupPending
            TryMutationRecovery({ => SELF:Swap:CleanupStagedFiles() }, errors, FALSE)
        ENDIF
        TryMutationRecovery({ => SELF:AreaScope:Restore() }, errors)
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
