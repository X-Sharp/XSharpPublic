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

/// <summary>
/// Opens separate read-only workareas (USE ... AGAIN semantics) for duplicate
/// source occurrences in self-joins and for inner sources that collide with
/// reserved outer workareas in correlated subqueries or UPDATE FROM statements.
/// Patches the owning FoxSelectContext for execution and restores original
/// metadata while closing opened workareas on Dispose.
/// </summary>
INTERNAL CLASS SqlSourceWorkAreaScope
    PRIVATE _owner AS FoxSelectContext
    PRIVATE _entries AS List<SqlBoundReader>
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
        SELF:_entries := List<SqlBoundReader>{}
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
            SELF:ProcessSourceIndex(preferredOriginalIndex, claimedNames, claimedAreas, TRUE)
        ENDIF
        FOR LOCAL sourceIndex := 0 AS INT TO tableCount - 1
            IF sourceIndex == preferredOriginalIndex
                LOOP
            ENDIF
            SELF:ProcessSourceIndex(sourceIndex, claimedNames, claimedAreas, FALSE, allowReaders, updateStorage)
        NEXT
        RETURN

    PRIVATE METHOD ProcessSourceIndex(sourceIndex AS INT, claimedNames AS HashSet<STRING>, ;
        claimedAreas AS HashSet<DWORD>, isTarget AS LOGIC, ;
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
        VAR buffered := !isTarget .AND. !SqlCommandPolicy.IsCommon .AND. ;
            existingRdd IS IVfpBuffering VAR buffer .AND. buffer:BufferMode > 1
        LOCAL collides := buffered .OR. sequential .OR. snapshot .OR. requiresAliasRewrite .OR. claimedNames:Contains(tableName) .OR. ;
            (existingRdd != NULL .AND. existingRdd:Area > 0 .AND. claimedAreas:Contains(existingRdd:Area)) AS LOGIC

        IF !collides
            claimedNames:Add(tableName)
            IF existingRdd != NULL .AND. existingRdd:Area > 0
                claimedAreas:Add(existingRdd:Area)
                IF !isTarget
                    SELF:_positions?:Add(SqlRecordPosition{existingRdd})
                ENDIF
            ENDIF
            RETURN
        ENDIF

        VAR cloneAlias := SqlTemporaryNames.NewAlias("SA")
        IF buffered
            VAR includeEdits := RequestedBuffering(SELF:_owner, sourceIndex)
            VAR source := (IVfpBuffering)existingRdd
            // A true row-mode occurrence submits the row before either reader takes its copy.
            VAR submit := includeEdits .OR. (source:BufferMode < 4 .AND. HasBufferedReader(SELF:_owner, existingRdd, sourceIndex + 1))
            RuntimeState.LastRddError := NULL
            IF !source:ReadBufferView(submit, ;
                    { => SqlDuplicateReader.Open(tableName, existingRdd, cloneAlias, TRUE, FALSE, FALSE, includeEdits) })
                SqlWorkarea.ThrowRddError("Read buffered SQL source", tableName)
            ENDIF
        ELSE
            SqlDuplicateReader.Open(tableName, existingRdd, cloneAlias, snapshot, allowReaders, sequential)
        ENDIF

        VAR entry := SqlBoundReader{}
        VAR target := IIF(SELF:_owner:TableAliases:TryGetValue(sourceAlias, OUT VAR currentTarget), ;
            currentTarget, tableName)
        entry:Binding := SqlSourceBinding{SELF:_owner, sourceIndex, sourceAlias, target}
        entry:Cursor := SqlOwnedCursor{SqlWorkarea.GetRddRequired(cloneAlias, "SQL source clone")}
        SELF:_entries:Add(entry)

        SELF:BindAliases()
        entry:Binding:Apply(SELF:_owner, cloneAlias)
        claimedNames:Add(cloneAlias)
        claimedAreas:Add(entry:Cursor:Rdd:Area)
        RETURN

    PRIVATE STATIC METHOD RequestedBuffering(query AS FoxSelectContext, index AS INT) AS LOGIC
        VAR hints := query:SourceBufferingExpressions
        VAR hint := IIF(index < hints:Count, hints[index], NULL)
        IF hint != NULL .AND. SqlCommandPolicy.BufferHints != NULL .AND. SqlCommandPolicy.BufferHints:TryGetValue(hint, OUT VAR requested)
            RETURN requested
        ENDIF
        RETURN RuntimeState.GetValue<LOGIC>(Set.SqlBuffering)

    // Look ahead within this branch only. Its derived sources are already materialized,
    // but a nested SELECT still has to open its own derived sources.
    PRIVATE STATIC METHOD HasBufferedReader(query AS FoxSelectContext, source AS IRdd, start := 0 AS INT) AS LOGIC
        FOR VAR i := start TO query:TableList:Count - 1
            VAR name := (STRING)query:TableList[i]
            IF query:DerivedTables != NULL .AND. query:DerivedTables:TryGetValue(name, OUT VAR derived)
                IF start == 0 .AND. HasBufferedReader(derived, source)
                    RETURN TRUE
                ENDIF
            ELSEIF RequestedBuffering(query, i) .AND. Object.ReferenceEquals(source, SqlWorkarea.TryGetRdd(name))
                RETURN TRUE
            ENDIF
        NEXT
        RETURN SqlBranchExpressions.Any(query, query:WhereClause, { expression, allowAlias => HasBufferedSubquery(expression, source) })

    PRIVATE STATIC METHOD HasBufferedSubquery(expression AS SqlExpressionContext, source AS IRdd) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR nested .AND. HasBufferedReader(nested:Subquery, source)
            RETURN TRUE
        ENDIF
        LOCAL found := FALSE AS LOGIC
        expression:ForEachChild({ child => found := found .OR. HasBufferedSubquery(child, source) })
        RETURN found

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
                VAR copy := SqlCursor.CreateTemporaryCursor(SqlSchemaReader.Read(original, TRUE), TRUE, SqlTemporaryNames.NewAlias("WA"))
                fixedArea := SqlOwnedCursor{copy}
                SELF:_fixedAreas:Add(field:Table, fixedArea)
                SqlCursorSchema.CopyFieldNames(original, copy)
                IF !original:EoF
                    SqlSourceSnapshot.CopyRow(original, copy)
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

    INTERNAL METHOD Dispose() AS VOID
        LOCAL failures := NULL AS List<Exception>
        SqlBoundReader.Release(SELF:_owner, SELF:_entries, REF failures)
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
