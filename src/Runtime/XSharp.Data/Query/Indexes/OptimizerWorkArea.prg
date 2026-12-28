//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp
USING XSharp.Data.Sql
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL CLASS SqlOptimizerWorkAreaScope
    INTERNAL TargetRdd AS IRdd
    INTERNAL SavedOrder AS LONG
    INTERNAL Failure AS Exception
    PRIVATE _area AS SqlWorkAreaScope
    PRIVATE _opened AS SqlOwnedCursor
    PRIVATE _position AS SqlRecordPosition
    PRIVATE _filter AS DbFilterInfo

    INTERNAL STATIC METHOD TryEnter(tableName AS STRING, scope OUT SqlOptimizerWorkAreaScope) AS LOGIC
        scope := NULL
        VAR captured := SqlOptimizerWorkAreaScope{}
        captured:_area := SqlWorkAreaScope.Capture()
        LOCAL entryFailure := NULL AS Exception
        TRY
            VAR rdd := SqlWorkarea.TryGetRdd(tableName)
            IF rdd == NULL
                // Only DBFVFP publishes the owned reader before FileOpen callbacks.
                // Other drivers are optimized after normal source acquisition.
                IF !SqlCommandPolicy.CanOpen(TRUE) .OR. tableName:Contains("!") .OR. ;
                    SqlCommandPolicy.SourceDriver != SqlDatabaseAdapter.VfpDriver
                    RETURN FALSE
                ENDIF
                VAR openPath := SqlDatabaseAdapter.ActiveTablePath(tableName)
                IF DbTransactionManager.CurrentLevel > 0 .AND. DbTransactionManager.IsPathTransactable(openPath)
                    RETURN FALSE
                ENDIF
                IF !captured:OpenSource(openPath, tableName)
                    RETURN FALSE
                ENDIF
                rdd := captured:_opened:Rdd
            ELSE
                // CDX can treat a filtered BOF + EOF as an empty index. Let the scan restart it.
                IF rdd IS Workarea VAR area
                    IF area:HasActiveFilter .AND. area:BoF .AND. area:EoF
                        RETURN FALSE
                    ENDIF
                ELSEIF !String.IsNullOrEmpty(rdd:FilterText)
                    // Only Workarea can suspend a caller's filter without recompiling it.
                    RETURN FALSE
                ENDIF
                SqlWorkarea.SelectAreaFast(rdd:Area)
                captured:_position := SqlRecordPosition{rdd}
            ENDIF
            captured:SavedOrder := SqlWorkarea.CurrentOrder(rdd)
            IF rdd IS Workarea VAR workarea
                workarea:SuspendFilter(OUT VAR savedFilter)
                captured:_filter := savedFilter
            ENDIF
            // Publish borrowed state only after capture succeeds. RecNo can force a pending relation.
            captured:TargetRdd := rdd
            scope := captured
            RETURN TRUE
        CATCH failure AS Exception
            entryFailure := failure
            THROW
        FINALLY
            IF scope == NULL
                captured:Failure := entryFailure
                captured:Restore()
            ENDIF
        END TRY

    PRIVATE METHOD OpenSource(path AS STRING, name AS STRING) AS LOGIC
        // Capture the DBFVFP reader before FileOpen can change sessions, move it
        // or replace its alias. Keep DbUseArea's error block and retry behavior.
        LOCAL attempt := 1 AS INT
        DO WHILE !CoreDb.UseArea(TRUE, SqlDatabaseAdapter.VfpDriver, path, name, TRUE, TRUE, ;
                { reader => SELF:_opened := SqlOwnedCursor{reader} }, NULL)
            IF (INT)DoError("DBUSEAREA", attempt) != E_RETRY
                RETURN FALSE
            ENDIF
            attempt++
        ENDDO
        IF !SELF:_opened:InCurrentSession
            SELF:_area:Restore()
        ENDIF
        VAR rdd := SELF:_opened:Rdd
        IF rdd == NULL .OR. !Object.ReferenceEquals(rdd, SqlWorkarea.TryGetRdd(name))
            RETURN FALSE
        ENDIF
        SqlWorkarea.SelectAreaFast(rdd:Area)
        RETURN TRUE

    // Unsupported probes may fall back. Keep a read failure ahead of cleanup errors.
    INTERNAL METHOD CanDecline(error AS Exception) AS LOGIC
        IF !SqlErrors.IsFatalOrStorageException(error)
            RETURN TRUE
        ENDIF
        SELF:Failure := error
        RETURN FALSE

    INTERNAL METHOD Restore() AS VOID
        LOCAL failures := NULL AS List<Exception>
        TRY
            IF SELF:_opened:Rdd != NULL
                SELF:_opened:Close()
            ELSEIF SELF:TargetRdd != NULL
                SELF:RestoreBorrowed(REF failures)
            ENDIF
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            SELF:_area:Restore()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        SqlCleanup.ThrowFailures(failures, SELF:Failure, TRUE)
        RETURN

    PRIVATE METHOD RestoreBorrowed(failures REF List<Exception>) AS VOID
        VAR rdd := SELF:TargetRdd
        IF !Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, rdd)
            SELF:_area:Restore()
            SqlWorkarea.SelectAreaFast(rdd:Area)
            IF !Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, rdd)
                THROW RddError{"Optimizer source changed: " + rdd:Alias}
            ENDIF
        ENDIF
        TRY
            IF SqlWorkarea.CurrentOrder(rdd) != SELF:SavedOrder
                SqlWorkarea.SetOrderChecked(rdd, SELF:SavedOrder, TRUE)
            ENDIF
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            IF SELF:_filter != NULL .AND. rdd IS Workarea VAR workarea
                workarea:RestoreFilter(SELF:_filter)
            ELSEIF Object.ReferenceEquals(RuntimeState.DataSession:CurrentWorkarea, rdd)
                DbSetFilter(NULL)
            ELSEIF !rdd:ClearFilter()
                SqlWorkarea.ThrowRddError("Restore optimizer filter", rdd:Alias)
            ENDIF
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        TRY
            SELF:_position:RestoreIfChanged()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        rdd:Found := SELF:_position:Found
        RETURN
END CLASS

END NAMESPACE
