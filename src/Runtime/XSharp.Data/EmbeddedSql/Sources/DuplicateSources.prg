//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING System.IO
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlSourceWorkAreaEntry
    INTERNAL SourceIndex AS INT
    INTERNAL SourceAlias AS STRING
    INTERNAL OriginalTableName AS STRING
    INTERNAL OriginalAliasTarget AS STRING
    INTERNAL OriginalJoinTableName AS STRING
    INTERNAL Clone AS IRdd
END CLASS

/// <summary>
/// Opens separate read-only workareas (USE ... AGAIN semantics) for duplicate
/// source occurrences in self-joins and for inner sources that collide with
/// reserved outer workareas in correlated subqueries or UPDATE FROM statements.
/// Patches the owning FoxSelectContext for execution and restores original
/// metadata while closing opened workareas on Dispose.
/// </summary>
INTERNAL CLASS SqlSourceWorkAreaScope
    PRIVATE _owner AS FoxSelectContext
    PRIVATE _entries AS List<SqlSourceWorkAreaEntry>
    PRIVATE _dmlSources AS SqlSelectSourceSet

    INTERNAL METHOD OpenDmlSource(tableName AS STRING) AS VOID
        SELF:_dmlSources ??= SqlSelectSourceSet{}
        SELF:_dmlSources:OpenSource(tableName)
        RETURN

    PRIVATE _positions AS List<Tuple<IRdd, LONG, LOGIC, LOGIC>>

    INTERNAL CONSTRUCTOR(owner AS FoxSelectContext, preservePositions := FALSE AS LOGIC)
        SELF:_owner := owner
        SELF:_entries := List<SqlSourceWorkAreaEntry>{}
        IF preservePositions .AND. owner != NULL
            SELF:_positions := List<Tuple<IRdd, LONG, LOGIC, LOGIC>>{}
        ENDIF
        RETURN

    INTERNAL METHOD OpenDuplicateSources(reservedWorkAreas := NULL AS IEnumerable<STRING>, allowReaders := FALSE AS LOGIC, ;
        preferredOriginalIndex := -1 AS INT, updateStorage := NULL AS OBJECT) AS VOID
        IF SELF:_owner == NULL .OR. SELF:_owner:TableList == NULL .OR. SELF:_owner:TableList:Count == 0
            RETURN
        ENDIF

        LOCAL tableCount := SELF:_owner:TableList:Count AS INT
        VAR seenSourceAliases := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOR LOCAL i := 0 AS INT TO tableCount - 1
            VAR sourceAlias := SELF:GetSourceAlias(i)
            IF !seenSourceAliases:Add(sourceAlias)
                THROW Error{"Duplicate source alias in FROM clause: " + sourceAlias}
            ENDIF
        NEXT

        VAR claimedNames := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        VAR claimedAreas := HashSet<DWORD>{}
        IF reservedWorkAreas != NULL
            FOREACH VAR reserved IN reservedWorkAreas
                IF !String.IsNullOrWhiteSpace(reserved)
                    claimedNames:Add(reserved)
                    VAR reservedRdd := SqlWorkarea.TryGetRdd(reserved)
                    IF reservedRdd != NULL .AND. reservedRdd:Area > 0
                        claimedAreas:Add(reservedRdd:Area)
                    ENDIF
                ENDIF
            NEXT
        ENDIF

        IF preferredOriginalIndex >= 0 .AND. preferredOriginalIndex < tableCount
            // The DML target keeps its statement position, even when it also appears in FROM.
            SELF:ProcessSourceIndex(preferredOriginalIndex, claimedNames, claimedAreas, FALSE)
        ENDIF
        FOR LOCAL sourceIndex := 0 AS INT TO tableCount - 1
            IF sourceIndex == preferredOriginalIndex
                LOOP
            ENDIF
            SELF:ProcessSourceIndex(sourceIndex, claimedNames, claimedAreas, TRUE, allowReaders, updateStorage)
        NEXT
        RETURN

    PRIVATE METHOD GetSourceAlias(sourceIndex AS INT) AS STRING
        IF SELF:_owner:SourceAliases != NULL .AND. sourceIndex < SELF:_owner:SourceAliases:Count .AND. ;
           !String.IsNullOrEmpty(SELF:_owner:SourceAliases[sourceIndex])
            RETURN SELF:_owner:SourceAliases[sourceIndex]
        ENDIF
        RETURN (STRING)SELF:_owner:TableList[sourceIndex]

    PRIVATE METHOD ProcessSourceIndex(sourceIndex AS INT, claimedNames AS HashSet<STRING>, ;
        claimedAreas AS HashSet<DWORD>, preservePosition AS LOGIC, ;
        allowReaders := FALSE AS LOGIC, updateStorage := NULL AS OBJECT) AS VOID
        VAR tableName := (STRING)SELF:_owner:TableList[sourceIndex]
        IF SELF:_owner:DerivedTables != NULL .AND. SELF:_owner:DerivedTables:ContainsKey(tableName)
            RETURN
        ENDIF
        VAR sourceAlias := SELF:GetSourceAlias(sourceIndex)
        VAR existingRdd := SqlWorkarea.TryGetRdd(tableName)
        LOCAL requiresAliasRewrite := existingRdd == NULL .AND. ;
            (SqlDatabaseAdapter.IsFilePathSpec(tableName) .OR. tableName:IndexOf(c'!') > 0) AS LOGIC
        // A separate USE AGAIN alias can still read the rows being updated.
        VAR snapshot := updateStorage != NULL .AND. Object.ReferenceEquals(updateStorage, SqlDatabaseAdapter.CursorStorage(existingRdd))
        LOCAL collides := snapshot .OR. requiresAliasRewrite .OR. claimedNames:Contains(tableName) .OR. ;
            (existingRdd != NULL .AND. existingRdd:Area > 0 .AND. claimedAreas:Contains(existingRdd:Area)) AS LOGIC

        IF !collides
            claimedNames:Add(tableName)
            IF existingRdd != NULL .AND. existingRdd:Area > 0
                claimedAreas:Add(existingRdd:Area)
                IF preservePosition
                    SELF:_positions?:Add(Tuple.Create(existingRdd, (LONG)existingRdd:RecNo, existingRdd:BoF, existingRdd:EoF))
                ENDIF
            ENDIF
            RETURN
        ENDIF

        VAR cloneAlias := SqlTemporaryNames.NewAlias("SA")
        OpenAgainWorkArea(tableName, existingRdd, cloneAlias, snapshot, allowReaders)

        VAR entry := SqlSourceWorkAreaEntry{}
        entry:SourceIndex := sourceIndex
        entry:SourceAlias := sourceAlias
        entry:OriginalTableName := tableName
        entry:OriginalAliasTarget := IIF(SELF:_owner:TableAliases:TryGetValue(sourceAlias, OUT VAR currentTarget), ;
            currentTarget, tableName)
        IF sourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups .AND. sourceIndex - 1 < SELF:_owner:Joins:Count
            entry:OriginalJoinTableName := SELF:_owner:Joins[sourceIndex - 1]:TableName
        ENDIF
        entry:Clone := SqlWorkarea.TryGetRdd(cloneAlias)
        SELF:_entries:Add(entry)

        SELF:_owner:TableList[sourceIndex] := cloneAlias
        SELF:_owner:TableAliases[sourceAlias] := cloneAlias
        IF sourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups .AND. sourceIndex - 1 < SELF:_owner:Joins:Count
            SELF:_owner:Joins[sourceIndex - 1]:TableName := cloneAlias
        ENDIF

        claimedNames:Add(cloneAlias)
        IF entry:Clone != NULL .AND. entry:Clone:Area > 0
            claimedAreas:Add(entry:Clone:Area)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD OpenAgainWorkArea(tableName AS STRING, baseRdd AS IRdd, cloneAlias AS STRING, ;
        snapshot AS LOGIC, allowReaders AS LOGIC) AS VOID
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            IF baseRdd != NULL
                IF allowReaders .AND. !snapshot .AND. baseRdd IS Workarea VAR cursor .AND. SqlDatabaseAdapter.CursorStorage(cursor) != NULL .AND. ;
                   SqlDatabaseAdapter.TryOpenCursorReader(cursor, cloneAlias)
                    RETURN
                ENDIF
                IF !baseRdd:Flush()
                    SqlWorkarea.ThrowRddError("Flush SQL source", tableName)
                ENDIF
                LOCAL canShare := baseRdd IS Workarea VAR wa .AND. wa:Shared AS LOGIC
                LOCAL fullPath := (STRING)baseRdd:Info(DBI_FULLPATH, NULL) AS STRING
                LOCAL driver := IIF(String.IsNullOrEmpty(baseRdd:Driver), SqlDatabaseAdapter.VfpDriver, baseRdd:Driver) AS STRING
                LOCAL cloneRdd := NULL AS IRdd
                IF canShare .AND. !String.IsNullOrEmpty(fullPath) .AND. File.Exists(fullPath)
                    TRY
                        IF DbUseArea(TRUE, driver, fullPath, cloneAlias, TRUE, TRUE)
                            cloneRdd := SqlWorkarea.TryGetRdd(cloneAlias)
                        ENDIF
                    CATCH AS Exception
                        cloneRdd := NULL
                    END TRY
                ENDIF
                VAR copyRows := cloneRdd == NULL
                IF copyRows
                    SqlWorkarea.SelectAreaFast(baseRdd:Area)
                    cloneRdd := SqlDatabaseAdapter.CreateTemporaryCursor(SqlEngine.ReadSqlSchema(baseRdd), TRUE, cloneAlias)
                ENDIF
                TRY
                    SqlEngine.CopyCursorFieldNames(baseRdd, cloneRdd)
                    IF copyRows
                        CopySnapshotRows(baseRdd, cloneRdd, snapshot)
                    ENDIF
                CATCH
                    SqlTableFiles.CloseOwned(cloneRdd)
                    THROW
                END TRY
                RETURN
            ENDIF

            IF SqlDatabaseAdapter.OpenSourcesOnly
                THROW Error{"SELECT source is not open: " + tableName}
            ENDIF
            SqlDatabaseAdapter.ResolveSourceSpec(tableName, OUT VAR openPath, OUT VAR _)
            IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, openPath, cloneAlias, TRUE, TRUE) .OR. ;
               SqlWorkarea.TryGetRdd(cloneAlias) == NULL
                THROW Error{"Could not open table: " + tableName}
            ENDIF
        FINALLY
            areaScope:Restore()
        END TRY
        RETURN

    PRIVATE STATIC METHOD CopySnapshotRows(baseRdd AS IRdd, cloneRdd AS IRdd, physical AS LOGIC) AS VOID
        LOCAL savedRecNo := (LONG)baseRdd:RecNo AS LONG
        LOCAL wasBof := baseRdd:BoF AS LOGIC
        LOCAL wasEof := baseRdd:EoF AS LOGIC
        TRY
            LOCAL fieldCount := baseRdd:FieldCount AS INT
            IF physical
                // UPDATE FROM needs the original physical record numbers and deletion flags.
                SqlWorkarea.GoToChecked(baseRdd, 1)
            ELSE
                SqlWorkarea.GoTopChecked(baseRdd)
            ENDIF
            DO WHILE !baseRdd:EoF
                SqlWorkarea.AppendChecked(cloneRdd, TRUE)
                FOR LOCAL col := 1 AS INT TO fieldCount
                    VAR val := baseRdd:GetValue(col)
                    SqlWorkarea.PutValueChecked(cloneRdd, col, IIF(val == NULL .OR. val == DBNull.Value, NULL, val))
                NEXT
                IF physical
                    IF baseRdd:Deleted .AND. !cloneRdd:Delete()
                        SqlWorkarea.ThrowRddError("Copy deleted row", cloneRdd:Alias)
                    ENDIF
                    SqlWorkarea.GoToChecked(baseRdd, baseRdd:RecNo + 1u)
                ELSE
                    SqlWorkarea.SkipChecked(baseRdd, 1)
                ENDIF
            ENDDO
            SqlWorkarea.GoTopChecked(cloneRdd)
        FINALLY
            SqlEngine.RestoreRecordPosition(baseRdd, savedRecNo, wasBof, wasEof)
        END TRY
        RETURN

    INTERNAL METHOD Dispose() AS VOID
        LOCAL failures := NULL AS List<Exception>
        FOR LOCAL entryIndex := SELF:_entries:Count - 1 AS INT DOWNTO 0
            VAR entry := SELF:_entries[entryIndex]
            IF SELF:_owner != NULL
                SELF:_owner:TableList[entry:SourceIndex] := entry:OriginalTableName
                SELF:_owner:TableAliases[entry:SourceAlias] := entry:OriginalAliasTarget
                IF entry:SourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups .AND. ;
                   entry:SourceIndex - 1 < SELF:_owner:Joins:Count
                    SELF:_owner:Joins[entry:SourceIndex - 1]:TableName := entry:OriginalJoinTableName
                ENDIF
            ENDIF
            TRY
                SqlTableFiles.CloseOwned(entry:Clone)
            CATCH failure AS Exception
                SqlEngine.RecordCleanupFailure(REF failures, failure)
            END TRY
        NEXT
        SELF:_entries:Clear()
        TRY
            SELF:_dmlSources?:CloseNewlyOpenedSources()
        CATCH failure AS Exception
            SqlEngine.RecordCleanupFailure(REF failures, failure)
        END TRY
        IF SELF:_positions != NULL
            VAR restoreOnly := failures == NULL
            FOREACH VAR saved IN SELF:_positions
                VAR rdd := saved:Item1
                TRY
                    IF Object.ReferenceEquals(SqlWorkarea.TryGetRdd(rdd:Alias), rdd) .AND. ;
                        (rdd:RecNo != saved:Item2 .OR. rdd:BoF != saved:Item3 .OR. rdd:EoF != saved:Item4)
                        SqlEngine.RestoreRecordPosition(rdd, saved:Item2, saved:Item3, saved:Item4)
                    ENDIF
                CATCH failure AS Exception
                    SqlEngine.RecordCleanupFailure(REF failures, failure)
                END TRY
            NEXT
            SELF:_positions:Clear()
            IF restoreOnly .AND. failures?:Count == 1
                System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(failures[0]):Throw()
            ENDIF
        ENDIF
        SqlEngine.ThrowCleanupFailures(failures)
        RETURN
END CLASS

END NAMESPACE
