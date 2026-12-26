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

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlSourceWorkAreaEntry
    INTERNAL Binding AS SqlSourceBinding
    INTERNAL Clone AS SqlOwnedCursor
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
    PRIVATE _originalAliases AS Dictionary<STRING,STRING>
    INTERNAL DmlTarget AS STRING
    INTERNAL WorkAreaFields AS Dictionary<SqlNameExpressionContext,STRING>
    PRIVATE _fixedAreas AS Dictionary<STRING,SqlOwnedCursor>
    PRIVATE _dmlSources AS SqlSelectSourceSet

    INTERNAL METHOD OpenDmlSource(tableName AS STRING) AS VOID
        SELF:_dmlSources ??= SqlSelectSourceSet{}
        SELF:_dmlSources:OpenSource(tableName)
        RETURN

    PRIVATE _positions AS List<SqlRecordPosition>

    INTERNAL CONSTRUCTOR(owner AS FoxSelectContext, preservePositions := FALSE AS LOGIC)
        SELF:_owner := owner
        SELF:_entries := List<SqlSourceWorkAreaEntry>{}
        IF preservePositions .AND. owner != NULL
            SELF:_positions := List<SqlRecordPosition>{}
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
            VAR sourceAlias := SqlSourceBinding.SourceAlias(SELF:_owner, i)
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

    PRIVATE METHOD ProcessSourceIndex(sourceIndex AS INT, claimedNames AS HashSet<STRING>, ;
        claimedAreas AS HashSet<DWORD>, preservePosition AS LOGIC, ;
        allowReaders := FALSE AS LOGIC, updateStorage := NULL AS OBJECT) AS VOID
        VAR tableName := (STRING)SELF:_owner:TableList[sourceIndex]
        IF SELF:_owner:DerivedTables != NULL .AND. SELF:_owner:DerivedTables:ContainsKey(tableName)
            RETURN
        ENDIF
        VAR sourceAlias := SqlSourceBinding.SourceAlias(SELF:_owner, sourceIndex)
        VAR existingRdd := SqlWorkarea.TryGetRdd(tableName)
        LOCAL requiresAliasRewrite := existingRdd == NULL .AND. ;
            (SqlDatabaseAdapter.IsFilePathSpec(tableName) .OR. tableName:IndexOf(c'!') > 0) AS LOGIC
        // A separate USE AGAIN alias can still read the rows being updated.
        VAR snapshot := updateStorage != NULL .AND. Object.ReferenceEquals(updateStorage, SqlCursor.GetStorage(existingRdd))
        VAR sequential := existingRdd != NULL .AND. SqlRddDrivers.Capabilities(existingRdd):HasFlag(SqlRddCapabilities.Sequential)
        LOCAL collides := sequential .OR. snapshot .OR. requiresAliasRewrite .OR. claimedNames:Contains(tableName) .OR. ;
            (existingRdd != NULL .AND. existingRdd:Area > 0 .AND. claimedAreas:Contains(existingRdd:Area)) AS LOGIC

        IF !collides
            claimedNames:Add(tableName)
            IF existingRdd != NULL .AND. existingRdd:Area > 0
                claimedAreas:Add(existingRdd:Area)
                IF preservePosition
                    SELF:_positions?:Add(SqlRecordPosition{existingRdd})
                ENDIF
            ENDIF
            RETURN
        ENDIF

        VAR cloneAlias := SqlTemporaryNames.NewAlias("SA")
        OpenAgainWorkArea(tableName, existingRdd, cloneAlias, snapshot, allowReaders, sequential)

        VAR entry := SqlSourceWorkAreaEntry{}
        VAR target := IIF(SELF:_owner:TableAliases:TryGetValue(sourceAlias, OUT VAR currentTarget), ;
            currentTarget, tableName)
        entry:Binding := SqlSourceBinding{SELF:_owner, sourceIndex, sourceAlias, target}
        entry:Clone := SqlOwnedCursor{SqlWorkarea.GetRddRequired(cloneAlias, "SQL source clone")}
        SELF:_entries:Add(entry)

        SELF:BindAliases()
        entry:Binding:Apply(SELF:_owner, cloneAlias)
        claimedNames:Add(cloneAlias)
        claimedAreas:Add(entry:Clone:Rdd:Area)
        RETURN

    PRIVATE METHOD BindAliases() AS VOID
        IF SELF:_originalAliases == NULL
            SELF:_originalAliases := SELF:_owner:TableAliases
            SELF:_owner:TableAliases := SqlBoundSourceAliases{SELF:_originalAliases, SELF}
        ENDIF
        RETURN

    // A work-area reference reads the starting record even as the SQL reader moves.
    INTERNAL METHOD BindWorkAreaField(field AS SqlNameExpressionContext) AS VOID
        SELF:_fixedAreas ??= Dictionary<STRING,SqlOwnedCursor>{StringComparer.OrdinalIgnoreCase}
        IF !SELF:_fixedAreas:TryGetValue(field:Table, OUT VAR fixedArea)
            VAR original := SqlWorkarea.GetRddRequired(field:Table, "SQL work area")
            VAR saved := SqlWorkAreaScope.Capture()
            TRY
                VAR copy := SqlCursor.CreateTemporaryCursor(SqlCursorSchema.Read(original), TRUE, SqlTemporaryNames.NewAlias("WA"))
                fixedArea := SqlOwnedCursor{copy}
                SELF:_fixedAreas:Add(field:Table, fixedArea)
                SqlCursorSchema.CopyFieldNames(original, copy)
                IF !original:EoF
                    CopyRow(original, copy)
                    SqlWorkarea.GoTopChecked(copy)
                ENDIF
            FINALLY
                saved:Restore()
            END TRY
        ENDIF
        IF SELF:DmlTarget == NULL
            SELF:BindAliases()
        ENDIF
        SELF:WorkAreaFields ??= Dictionary<SqlNameExpressionContext,STRING>{}
        SELF:WorkAreaFields[field] := fixedArea:Rdd:Alias
        RETURN

    PRIVATE STATIC METHOD CopyRow(source AS IRdd, target AS IRdd) AS VOID
        SqlWorkarea.AppendChecked(target, TRUE)
        FOR LOCAL col := 1 AS INT TO source:FieldCount
            VAR val := source:GetValue(col)
            SqlWorkarea.PutValueChecked(target, col, IIF(val == NULL .OR. val == DBNull.Value, NULL, val))
        NEXT
        RETURN

    PRIVATE STATIC METHOD OpenAgainWorkArea(tableName AS STRING, baseRdd AS IRdd, cloneAlias AS STRING, ;
        snapshot AS LOGIC, allowReaders AS LOGIC, sequential AS LOGIC) AS VOID
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            IF baseRdd != NULL
                IF !sequential .AND. allowReaders .AND. !snapshot .AND. baseRdd IS Workarea VAR cursor .AND. SqlCursor.GetStorage(cursor) != NULL .AND. ;
                   SqlCursor.TryOpenCursorReader(cursor, cloneAlias)
                    RETURN
                ENDIF
                VAR reopen := !sequential .AND. !snapshot .AND. baseRdd:Shared .AND. ;
                    SqlRddDrivers.Capabilities(baseRdd):HasFlag(SqlRddCapabilities.IndependentReaders)
                LOCAL cloneRdd := NULL AS IRdd
                VAR fullPath := IIF(reopen, baseRdd:Info(DBI_FULLPATH, NULL) ASTYPE STRING, NULL)
                IF !String.IsNullOrEmpty(fullPath)
                    IF !baseRdd:Flush()
                        SqlWorkarea.ThrowRddError("Flush SQL source", tableName)
                    ENDIF
                    TRY
                        IF DbUseArea(TRUE, baseRdd:Driver, fullPath, cloneAlias, TRUE, TRUE)
                            cloneRdd := SqlWorkarea.TryGetRdd(cloneAlias)
                        ENDIF
                    CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
                        cloneRdd := NULL
                    END TRY
                ENDIF
                VAR copyRows := cloneRdd == NULL
                IF copyRows
                    SqlWorkarea.SelectAreaFast(baseRdd:Area)
                    cloneRdd := SqlCursor.CreateTemporaryCursor(SqlCursorSchema.Read(baseRdd), TRUE, cloneAlias)
                ENDIF
                VAR clone := SqlOwnedCursor{cloneRdd}
                TRY
                    SqlCursorSchema.CopyFieldNames(baseRdd, cloneRdd)
                    IF sequential
                        CopySequentialRows(baseRdd, cloneRdd)
                    ELSEIF copyRows
                        CopySnapshotRows(baseRdd, cloneRdd, snapshot)
                    ENDIF
                CATCH failure AS Exception
                    clone:Close(failure)
                    THROW
                END TRY
                RETURN
            ENDIF

            IF !SqlCommandPolicy.CanOpen(TRUE)
                THROW Error{"SELECT source is not open: " + tableName}
            ENDIF
            VAR sourceDriver := SqlDatabaseAdapter.SourceDriver(tableName, SqlRddCapabilities.None)
            SqlDatabaseAdapter.ResolveSourceSpec(tableName, OUT VAR openPath, OUT VAR _)
            IF !DbUseArea(TRUE, sourceDriver, openPath, cloneAlias, TRUE, TRUE) .OR. ;
               SqlWorkarea.TryGetRdd(cloneAlias) == NULL
                THROW Error{"Could not open table: " + tableName}
            ENDIF
        FINALLY
            areaScope:Restore()
        END TRY
        RETURN

    // These sources expose an exact row count and can restart, but cannot GoTo.
    // Avoid skipping beyond the last row. Some text RDDs cannot clear EOF.
    PRIVATE STATIC METHOD CopySequentialRows(source AS IRdd, target AS IRdd) AS VOID
        VAR saved := source:RecNo
        VAR count := source:RecCount
        IF count == 0
            RETURN
        ENDIF
        IF source:EoF .OR. saved < 1 .OR. saved > count
            THROW Error{"Cannot restore sequential SQL source: " + source:Alias}
        ENDIF
        TRY
            SqlWorkarea.GoTopChecked(source)
            FOR VAR row := 1u TO count
                IF row > 1
                    SqlWorkarea.SkipChecked(source, 1)
                ENDIF
                IF source:EoF .OR. source:RecNo != row
                    SqlWorkarea.ThrowRddError("Read sequential SQL source", source:Alias)
                ENDIF
                CopyRow(source, target)
            NEXT
            SqlWorkarea.GoTopChecked(target)
        FINALLY
            SqlWorkarea.GoTopChecked(source)
            FOR VAR row := 2u TO saved
                // A lazy reader consumes the current record on its first field read.
                source:GetValue(1)
                SqlWorkarea.SkipChecked(source, 1)
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD CopySnapshotRows(baseRdd AS IRdd, cloneRdd AS IRdd, physical AS LOGIC) AS VOID
        VAR saved := SqlRecordPosition{baseRdd}
        TRY
            IF physical
                // UPDATE FROM needs the original physical record numbers and deletion flags.
                SqlWorkarea.GoToChecked(baseRdd, 1)
            ELSE
                SqlWorkarea.GoTopChecked(baseRdd)
            ENDIF
            DO WHILE !baseRdd:EoF
                CopyRow(baseRdd, cloneRdd)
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
            saved:Restore()
            baseRdd:Found := saved:Found
        END TRY
        RETURN

    INTERNAL METHOD Dispose() AS VOID
        LOCAL failures := NULL AS List<Exception>
        FOR LOCAL entryIndex := SELF:_entries:Count - 1 AS INT DOWNTO 0
            VAR entry := SELF:_entries[entryIndex]
            entry:Binding:Restore(SELF:_owner)
            entry:Clone:TryClose(REF failures)
        NEXT
        SELF:_entries:Clear()
        IF SELF:_fixedAreas != NULL
            FOREACH VAR fixedArea IN SELF:_fixedAreas:Values
                fixedArea:TryClose(REF failures)
            NEXT
            SELF:_fixedAreas := NULL
        ENDIF
        IF SELF:_originalAliases != NULL
            SELF:_owner:TableAliases := SELF:_originalAliases
            SELF:_originalAliases := NULL
        ENDIF
        TRY
            SELF:_dmlSources?:CloseNewlyOpenedSources()
        CATCH failure AS Exception
            SqlCleanup.RecordFailure(REF failures, failure)
        END TRY
        VAR restoreOnly := failures == NULL
        IF SELF:_positions != NULL
            FOREACH VAR saved IN SELF:_positions
                VAR rdd := saved:Rdd
                TRY
                    IF Object.ReferenceEquals(SqlWorkarea.TryGetRdd(rdd:Alias), rdd)
                        saved:RestoreIfChanged()
                        rdd:Found := saved:Found
                    ENDIF
                CATCH failure AS Exception
                    SqlCleanup.RecordFailure(REF failures, failure)
                END TRY
            NEXT
            SELF:_positions:Clear()
        ENDIF
        SqlCleanup.ThrowFailures(failures, NULL, restoreOnly)
        RETURN
END CLASS

END NAMESPACE
