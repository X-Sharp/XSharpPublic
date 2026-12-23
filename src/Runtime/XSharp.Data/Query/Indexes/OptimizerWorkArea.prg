//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

INTERNAL CLASS SqlOptimizerWorkAreaScope
    INTERNAL TableName AS STRING
    INTERNAL TargetRdd AS IRdd
    INTERNAL SavedScope AS SqlWorkAreaScope
    INTERNAL OpenedByOptimizer AS LOGIC
    INTERNAL SavedFilter AS DbFilterInfo
    INTERNAL SavedRecordNumber AS LONG
    INTERNAL SavedOrder AS LONG

    INTERNAL STATIC METHOD TryEnter(tableName AS STRING, scope OUT SqlOptimizerWorkAreaScope) AS LOGIC
        scope := NULL
        LOCAL savedScope := SqlWorkAreaScope.Capture() AS SqlWorkAreaScope
        LOCAL openedByOptimizer := FALSE AS LOGIC
        LOCAL rdd := SqlWorkarea.TryGetRdd(tableName) AS IRdd
        IF rdd != NULL
            // CDX can treat a filtered BOF + EOF as an empty index. Let the scan restart it.
            IF rdd IS Workarea VAR area .AND. area:HasActiveFilter .AND. area:BoF .AND. area:EoF
                RETURN FALSE
            ENDIF
            SqlWorkarea.SelectAreaFast(rdd:Area)
        ELSE
            IF XSharp.Data.Sql.SqlCommandPolicy.RequiresOpenAliases
                RETURN FALSE
            ENDIF
            VAR openPath := XSharp.Data.Sql.SqlDatabaseAdapter.ActiveTablePath(tableName)
            IF DbTransactionManager.CurrentLevel > 0 .AND. DbTransactionManager.IsPathTransactable(openPath)
                savedScope:Restore()
                RETURN FALSE
            ENDIF
            IF !DbUseArea(TRUE, XSharp.Data.Sql.SqlDatabaseAdapter.VfpDriver, openPath, tableName, TRUE, TRUE)
                savedScope:Restore()
                RETURN FALSE
            ENDIF
            openedByOptimizer := TRUE
            rdd := RuntimeState.DataSession:CurrentWorkarea
            IF rdd == NULL
                savedScope:Restore()
                RETURN FALSE
            ENDIF
        ENDIF

        VAR captured := SqlOptimizerWorkAreaScope{}
        captured:TableName := tableName
        captured:TargetRdd := rdd
        captured:SavedScope := savedScope
        captured:OpenedByOptimizer := openedByOptimizer
        captured:SavedRecordNumber := (LONG)rdd:RecNo
        captured:SavedOrder := (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL)
        IF rdd IS Workarea VAR workarea
            // Candidate generation evaluates the SQL predicate over the full table,
            // independent of a pre-existing workarea filter. Restore in FINALLY.
            workarea:SuspendFilter(OUT VAR savedFilter)
            captured:SavedFilter := savedFilter
        ELSE
            DbSetFilter(NULL)
        ENDIF
        scope := captured
        RETURN TRUE

    INTERNAL METHOD Restore() AS VOID
        TRY
            IF SELF:OpenedByOptimizer
                IF SELF:TargetRdd != NULL
                    SqlWorkarea.SelectAreaFast(SELF:TargetRdd:Area)
                    DbCloseArea()
                ENDIF
            ELSEIF SELF:TargetRdd != NULL
                SqlWorkarea.SelectAreaFast(SELF:TargetRdd:Area)
                IF (LONG)DbOrderInfo(DBOI_NUMBER, "", NIL) != SELF:SavedOrder
                    DbSetOrder(SELF:SavedOrder)
                ENDIF
                IF SELF:SavedFilter != NULL .AND. SELF:TargetRdd IS Workarea VAR workarea
                    workarea:RestoreFilter(SELF:SavedFilter)
                ELSE
                    DbSetFilter(NULL)
                ENDIF
                IF SELF:SavedRecordNumber > 0
                    SqlWorkarea.GoToChecked(SELF:TargetRdd, (DWORD)SELF:SavedRecordNumber)
                ENDIF
            ENDIF
        FINALLY
            SELF:SavedScope:Restore()
        END TRY
        RETURN
END CLASS

END NAMESPACE
