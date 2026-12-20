//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlFieldDefinition
    INTERNAL INITONLY Name AS STRING
    INTERNAL INITONLY Descriptor AS STRING
    INTERNAL INITONLY Width AS INT
    INTERNAL INITONLY Decimals AS INT
    INTERNAL INITONLY Alias AS STRING
    INTERNAL INITONLY Flags AS DBFFieldFlags
    INTERNAL PROPERTY TypeCode AS STRING GET IIF(String.IsNullOrEmpty(SELF:Descriptor), "", SELF:Descriptor:Substring(0, 1):ToUpperInvariant())
    INTERNAL PROPERTY FieldType AS DbFieldType GET IIF(String.IsNullOrEmpty(SELF:TypeCode), DbFieldType.Unknown, (DbFieldType)(BYTE)SELF:TypeCode[0])

    INTERNAL CONSTRUCTOR(name AS STRING, descriptor AS STRING, width AS INT, decimals AS INT, alias AS STRING, flags AS LONG)
        SELF:Name := name
        SELF:Descriptor := descriptor
        SELF:Width := width
        SELF:Decimals := decimals
        SELF:Alias := alias
        SELF:Flags := (DBFFieldFlags)flags
        RETURN

    INTERNAL STATIC METHOD ValidSize(column AS RddFieldInfo) AS LOGIC
        VAR width := column:Length
        VAR decimals := column:Decimals
        IF width < 0 .OR. decimals < 0 .OR. decimals > 18
            RETURN FALSE
        ENDIF
        SWITCH column:FieldType
        CASE DbFieldType.Character
        CASE DbFieldType.VarChar
        CASE DbFieldType.VarBinary
            RETURN width >= 1 .AND. width <= 254 .AND. decimals == 0
        CASE DbFieldType.Number
        CASE DbFieldType.Float
            RETURN width >= 1 .AND. width <= 20 .AND. (decimals == 0 .OR. decimals + 2 <= width)
        END SWITCH
        RETURN TRUE

    INTERNAL STATIC METHOD FromLegacy(field AS ARRAY) AS SqlFieldDefinition
        IF field == NULL
            RETURN NULL
        ENDIF
        RETURN SqlFieldDefinition{(STRING)field[1], (STRING)field[2], (INT)field[3], (INT)field[4], ;
            IIF(field:Length >= 5, (STRING)field[5], (STRING)field[1]), ;
            IIF(field:Length >= 6, (LONG)field[6], 0)}

    INTERNAL METHOD ToLegacy() AS ARRAY
        RETURN {SELF:Name, SELF:Descriptor, SELF:Width, SELF:Decimals, SELF:Alias, (LONG)SELF:Flags}
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD ReadSqlField(rdd AS IRdd, position AS INT) AS SqlFieldDefinition
        VAR field := rdd:GetField(position)
        IF field != NULL
            RETURN SqlFieldDefinition{field:Name, field:FieldTypeStr, field:Length, field:Decimals, ;
                field:Alias ?? field:Name, (LONG)field:Flags}
        ENDIF
        VAR scope := SqlWorkAreaScope.Capture()
        TRY
            SqlWorkarea.SelectAreaFast(rdd:Area)
            RETURN SqlFieldDefinition.FromLegacy(DbStruct()[position])
        FINALLY
            scope:Restore()
        END TRY

    INTERNAL STATIC METHOD ReadSqlSchema(rdd AS IRdd) AS SqlFieldDefinition[]
        VAR fields := SqlFieldDefinition[]{rdd:FieldCount}
        FOR LOCAL position := 1 AS INT TO fields:Length
            fields[position] := ReadSqlField(rdd, position)
        NEXT
        RETURN fields

    PRIVATE STATIC METHOD ReadLegacySchema(schema AS ARRAY) AS SqlFieldDefinition[]
        VAR fields := SqlFieldDefinition[]{ALen(schema)}
        FOR LOCAL position := 1 AS INT TO fields:Length
            fields[position] := SqlFieldDefinition.FromLegacy(schema[position])
        NEXT
        RETURN fields

    INTERNAL STATIC METHOD CopyCursorFieldNames(source AS IRdd, target AS IRdd) AS VOID
        IF source:FieldCount != target:FieldCount
            THROW ArgumentException{"Cursor field counts do not match.", NAMEOF(target)}
        ENDIF
        VAR names := List<STRING>{source:FieldCount}
        LOCAL needsMapping := FALSE AS LOGIC
        FOR LOCAL index := 1 AS INT TO source:FieldCount
            VAR name := source:FieldName(index)
            VAR targetField := target:GetField(index)
            names:Add(name)
            needsMapping := needsMapping .OR. !String.Equals(name, targetField:Name, StringComparison.OrdinalIgnoreCase)
            needsMapping := needsMapping .OR. (!String.IsNullOrEmpty(targetField:Alias) .AND. !String.Equals(name, targetField:Alias, StringComparison.OrdinalIgnoreCase))
        NEXT
        IF needsMapping
            ApplyCursorFieldAliases(target, names)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ApplyCursorFieldNames(rdd AS IRdd, fields AS IEnumerable<SqlFieldDefinition>) AS VOID
        VAR names := List<STRING>{rdd:FieldCount}
        LOCAL needsMapping := FALSE AS LOGIC
        FOREACH VAR field IN fields
            VAR name := IIF(String.IsNullOrEmpty(field:Alias), field:Name, field:Alias)
            needsMapping := needsMapping .OR. !String.Equals(name, field:Name, StringComparison.OrdinalIgnoreCase)
            names:Add(name)
        NEXT
        IF names:Count != rdd:FieldCount
            THROW ArgumentException{"Field alias count does not match the schema.", NAMEOF(fields)}
        ENDIF
        FOR LOCAL index := 1 AS INT TO names:Count
            VAR rddField := rdd:GetField(index)
            needsMapping := needsMapping .OR. !String.Equals(names[index - 1], rddField:Name, StringComparison.OrdinalIgnoreCase)
            needsMapping := needsMapping .OR. (!String.IsNullOrEmpty(rddField:Alias) .AND. !String.Equals(names[index - 1], rddField:Alias, StringComparison.OrdinalIgnoreCase))
        NEXT
        IF needsMapping
            ApplyCursorFieldAliases(rdd, names)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ApplyCursorFieldAliases(rdd AS IRdd, names AS IList<STRING>) AS VOID
        IF names == NULL
            THROW ArgumentNullException{NAMEOF(names)}
        ENDIF
        IF names:Count != rdd:FieldCount
            THROW ArgumentException{"Field alias count does not match the schema.", NAMEOF(names)}
        ENDIF
        VAR fieldNames := Dictionary<STRING, INT>{rdd:FieldCount * 2, StringComparer.OrdinalIgnoreCase}
        FOR LOCAL index := 1 AS INT TO rdd:FieldCount
            VAR field := rdd:GetField(index)
            VAR physicalName := field:Name:Trim()
            VAR aliasName := names[index - 1]?.Trim()
            IF String.IsNullOrEmpty(aliasName)
                aliasName := physicalName
            ENDIF
            AddCursorFieldName(fieldNames, physicalName, index)
            AddCursorFieldName(fieldNames, aliasName, index)
        NEXT

        // Clear old aliases first so replacing aliases across fields cannot collide with stale names.
        FOR LOCAL index := 1 AS INT TO rdd:FieldCount
            VAR field := rdd:GetField(index)
            IF !String.IsNullOrEmpty(field:Alias) .AND. !String.Equals(field:Alias:Trim(), field:Name:Trim(), StringComparison.OrdinalIgnoreCase)
                rdd:FieldInfo(index, DbFieldInfo.DBS_ALIAS, String.Empty)
            ENDIF
        NEXT
        FOR LOCAL index := 1 AS INT TO rdd:FieldCount
            VAR field := rdd:GetField(index)
            VAR aliasName := names[index - 1]?.Trim()
            IF !String.IsNullOrEmpty(aliasName) .AND. !String.Equals(aliasName, field:Name:Trim(), StringComparison.OrdinalIgnoreCase)
                rdd:FieldInfo(index, DbFieldInfo.DBS_ALIAS, aliasName)
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD AddCursorFieldName(names AS Dictionary<STRING, INT>, name AS STRING, position AS INT) AS VOID
        IF String.IsNullOrEmpty(name)
            RETURN
        ENDIF
        IF names:TryGetValue(name, OUT VAR existingPosition)
            IF existingPosition != position
                THROW ArgumentException{"Duplicate cursor field name: " + name, NAMEOF(name)}
            ENDIF
        ELSE
            names:Add(name, position)
        ENDIF
        RETURN
END CLASS

// Ownership follows the RDD instance. A callback can reuse the same alias or area.
INTERNAL STRUCTURE SqlOwnedCursor
    PRIVATE _session AS DataSession
    PRIVATE _rdd AS IRdd

    INTERNAL CONSTRUCTOR(rdd AS IRdd)
        SELF:_session := RuntimeState.DataSession
        SELF:_rdd := rdd

    INTERNAL METHOD GetRddRequired() AS IRdd
        IF !Object.ReferenceEquals(SELF:_session, RuntimeState.DataSession) .OR. SELF:_rdd == NULL .OR. ;
           SELF:_rdd:Area == 0 .OR. !Object.ReferenceEquals(SELF:_rdd, RuntimeState.Workareas:GetRDD(SELF:_rdd:Area))
            THROW Error{"SQL temporary cursor changed during execution"}
        ENDIF
        RETURN SELF:_rdd

    INTERNAL METHOD Close() AS VOID
        IF SELF:_rdd == NULL
            RETURN
        ENDIF
        VAR previous := RuntimeState.DataSession
        TRY
            IF !Object.ReferenceEquals(previous, SELF:_session)
                RuntimeState.SetDataSession(SELF:_session)
            ENDIF
            SqlTableFiles.CloseOwned(SELF:_rdd)
        FINALLY
            IF !Object.ReferenceEquals(previous, RuntimeState.DataSession)
                RuntimeState.SetDataSession(previous)
            ENDIF
        END TRY
        RETURN
END STRUCTURE

/// <summary>
/// Centralized file resolution and temporary DBF/FPT/CDX cleanup helpers
/// shared across all embedded SQL commands.
/// </summary>
INTERNAL STATIC CLASS SqlTableFiles
    PRIVATE STATIC INITONLY SidecarExtensions := <STRING>{".DBF", ".FPT", ".CDX"} AS STRING[]

    INTERNAL STATIC METHOD CloseAndDeleteCursor(aliasName AS STRING, dbfPath AS STRING) AS VOID
        IF String.IsNullOrEmpty(dbfPath)
            RETURN
        ENDIF
        IF !String.IsNullOrEmpty(aliasName)
            CloseOwned(SqlDatabaseAdapter.MatchingArea(aliasName, dbfPath))
        ENDIF
        FOREACH VAR extension IN SidecarExtensions
            VAR filePath := Path.ChangeExtension(dbfPath, extension)
            IF File.Exists(filePath)
                File.Delete(filePath)
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD CloseOwned(rdd AS IRdd) AS VOID
        IF rdd != NULL .AND. rdd:Area > 0 .AND. Object.ReferenceEquals(RuntimeState.Workareas:GetRDD(rdd:Area), rdd)
            IF !RuntimeState.Workareas:CloseArea(rdd:Area)
                THROW Error{"Could not close SQL work area: " + rdd:Alias}
            ENDIF
        ENDIF
        RETURN

    INTERNAL STATIC METHOD CloseSources(opened AS List<IRdd>, statementFailure := NULL AS Exception) AS VOID
        LOCAL failures := NULL AS List<Exception>
        FOR LOCAL i := opened:Count - 1 AS INT DOWNTO 0
            TRY
                CloseOwned(opened[i])
            CATCH failure AS Exception
                SqlEngine.RecordCleanupFailure(REF failures, failure)
            END TRY
        NEXT
        opened:Clear()
        SqlEngine.ThrowCleanupFailures(failures, statementFailure)
        RETURN

    INTERNAL STATIC METHOD ResolveFilePath(fileName AS STRING, defaultExtension AS STRING) AS STRING
        LOCAL resolvedPath := AllTrim(fileName) AS STRING
        IF String.IsNullOrEmpty(Path.GetExtension(resolvedPath))
            resolvedPath += defaultExtension
        ENDIF
        IF !Path.IsPathRooted(resolvedPath)
            LOCAL defaultPath := SetDefault() AS STRING
            IF String.IsNullOrEmpty(defaultPath)
                defaultPath := Directory.GetCurrentDirectory()
            ENDIF
            resolvedPath := Path.Combine(defaultPath, resolvedPath)
        ENDIF
        RETURN resolvedPath

    INTERNAL STATIC METHOD ResolveTablePath(tableName AS STRING) AS STRING
        RETURN ResolveFilePath(tableName, ".DBF")

    INTERNAL STATIC METHOD ResolveDatabasePath(databaseName AS STRING) AS STRING
        RETURN ResolveFilePath(databaseName, ".DBC")

END CLASS

INTERNAL CLASS SqlSuspendedFilterEntry
    INTERNAL WorkArea AS Workarea
    INTERNAL SavedFilter AS DbFilterInfo

    INTERNAL CONSTRUCTOR(wa AS Workarea, savedFilter AS DbFilterInfo)
        SELF:WorkArea := wa
        SELF:SavedFilter := savedFilter
        RETURN
END CLASS

/// <summary>
/// Temporarily suspends active work-area SET FILTER flags without mutating or
/// recompiling caller filter expressions/codeblocks, restoring them on Restore().
/// </summary>
INTERNAL CLASS SqlFilterSuspensionScope
    PRIVATE _suspendedFilters AS List<SqlSuspendedFilterEntry>

    PRIVATE CONSTRUCTOR(suspendedFilters AS List<SqlSuspendedFilterEntry>)
        SELF:_suspendedFilters := suspendedFilters
        RETURN

    INTERNAL STATIC METHOD Capture() AS SqlFilterSuspensionScope
        LOCAL suspended := NULL AS List<SqlSuspendedFilterEntry>
        FOR LOCAL area := 1u AS DWORD TO Workareas.MaxWorkareas
            VAR rdd := RuntimeState.Workareas:GetRDD(area)
            IF rdd IS Workarea VAR wa .AND. wa:SuspendFilter(OUT VAR savedFilter)
                IF suspended == NULL
                    suspended := List<SqlSuspendedFilterEntry>{}
                ENDIF
                suspended:Add(SqlSuspendedFilterEntry{wa, savedFilter})
            ENDIF
        NEXT
        RETURN SqlFilterSuspensionScope{suspended}

    INTERNAL METHOD Restore() AS VOID
        IF SELF:_suspendedFilters == NULL
            RETURN
        ENDIF
        FOREACH VAR entry IN SELF:_suspendedFilters
            entry:WorkArea:RestoreFilter(entry:SavedFilter)
        NEXT
        SELF:_suspendedFilters:Clear()
        RETURN
END CLASS

INTERNAL CLASS SqlDerivedTableMaterialization
    INTERNAL Query AS FoxSelectContext
    INTERNAL SourceIndex AS INT
    INTERNAL Alias AS STRING
    INTERNAL CursorName AS STRING
    INTERNAL Cursor AS SqlOwnedCursor
    INTERNAL OriginalTableName AS STRING
    INTERNAL OriginalAliasTarget AS STRING
    INTERNAL OriginalJoinTableName AS STRING
    INTERNAL OriginalTargetCursor AS STRING
END CLASS

/// <summary>
/// Materializes derived-table subqueries into temporary cursors, patches the
/// owning FoxSelectContext for execution, and restores original source metadata
/// while closing and deleting temporary cursor files on Dispose.
/// </summary>
INTERNAL CLASS SqlDerivedTableScope
    PRIVATE _owner AS FoxSelectContext
    PRIVATE _entries AS List<SqlDerivedTableMaterialization>

    INTERNAL CONSTRUCTOR(owner AS FoxSelectContext)
        SELF:_owner := owner
        SELF:_entries := List<SqlDerivedTableMaterialization>{}
        RETURN

    INTERNAL METHOD Materialize(aliasPrefix AS STRING, ;
        validateStructure := TRUE AS LOGIC, ;
        prepareQuery := NULL AS Action<FoxSelectContext>, ;
        missingCursorError := "Derived table subquery did not produce a result cursor" AS STRING) AS VOID
        IF SELF:_owner == NULL .OR. SELF:_owner:DerivedTables == NULL .OR. SELF:_owner:DerivedTables:Count == 0
            RETURN
        ENDIF
        IF validateStructure .AND. SELF:_owner:TableList:Count != SELF:_owner:Joins:Count + 1
            THROW Error{"Derived tables require a valid ordered FROM source list"}
        ENDIF

        FOR LOCAL sourceIndex := 0 AS INT TO SELF:_owner:TableList:Count - 1
            VAR sourceAlias := (STRING)SELF:_owner:TableList[sourceIndex]
            IF !SELF:_owner:DerivedTables:TryGetValue(sourceAlias, OUT VAR derivedQuery)
                LOOP
            ENDIF

            VAR entry := SqlDerivedTableMaterialization{}
            entry:Query := derivedQuery
            entry:SourceIndex := sourceIndex
            entry:Alias := sourceAlias
            entry:CursorName := SqlTemporaryNames.NewAlias(aliasPrefix)
            entry:OriginalTableName := sourceAlias
            entry:OriginalAliasTarget := SELF:_owner:TableAliases[sourceAlias]
            entry:OriginalTargetCursor := derivedQuery:TargetCursor
            IF sourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups
                entry:OriginalJoinTableName := SELF:_owner:Joins[sourceIndex - 1]:TableName
            ENDIF
            SELF:_entries:Add(entry)

            IF prepareQuery != NULL
                prepareQuery(derivedQuery)
            ENDIF
            TRY
                derivedQuery:TargetCursor := entry:CursorName
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DerivedTableExecutions)
                SqlEngine.ExecuteSelect(derivedQuery)
            FINALLY
                derivedQuery:TargetCursor := entry:OriginalTargetCursor
            END TRY
            VAR derivedRdd := SqlWorkarea.TryGetRdd(entry:CursorName)
            IF derivedRdd == NULL
                THROW Error{missingCursorError}
            ENDIF
            entry:Cursor := SqlOwnedCursor{derivedRdd}
            SELF:_owner:TableList[sourceIndex] := entry:CursorName
            SELF:_owner:TableAliases[sourceAlias] := entry:CursorName
            IF sourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups
                SELF:_owner:Joins[sourceIndex - 1]:TableName := entry:CursorName
            ENDIF
        NEXT

        IF validateStructure .AND. SELF:_entries:Count != SELF:_owner:DerivedTables:Count
            THROW Error{"A derived table alias was not found in the FROM source list"}
        ENDIF
        RETURN

    INTERNAL METHOD Dispose() AS VOID
        LOCAL failures := NULL AS List<Exception>
        FOR LOCAL entryIndex := SELF:_entries:Count - 1 AS INT DOWNTO 0
            VAR entry := SELF:_entries[entryIndex]
            IF SELF:_owner != NULL
                SELF:_owner:TableList[entry:SourceIndex] := entry:OriginalTableName
                SELF:_owner:TableAliases[entry:Alias] := entry:OriginalAliasTarget
                IF entry:SourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups
                    SELF:_owner:Joins[entry:SourceIndex - 1]:TableName := entry:OriginalJoinTableName
                ENDIF
            ENDIF
            TRY
                entry:Cursor:Close()
            CATCH failure AS Exception
                SqlEngine.RecordCleanupFailure(REF failures, failure)
            END TRY
        NEXT
        SELF:_entries:Clear()
        SqlEngine.ThrowCleanupFailures(failures)
        RETURN
END CLASS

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

    PRIVATE STATIC METHOD CanCopyFilter(source AS Workarea) AS LOGIC
        IF source:HasActiveFilter .AND. !String.IsNullOrEmpty(source:FilterText)
            // An explicit alias in the filter would still evaluate against the original area.
            VAR lexer := XBaseLexer{source:FilterText}
            LOCAL token AS XToken
            DO WHILE (token := lexer:NextToken()) != NULL
                IF token:Type == XTokenType.ALIAS .OR. token:Type == XTokenType.DOT .OR. token:Type == XTokenType.AMP
                    RETURN FALSE
                ENDIF
            ENDDO
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD OpenAgainWorkArea(tableName AS STRING, baseRdd AS IRdd, cloneAlias AS STRING, ;
        snapshot AS LOGIC, allowReaders AS LOGIC) AS VOID
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            IF baseRdd != NULL
                IF allowReaders .AND. !snapshot .AND. baseRdd IS Workarea VAR cursor .AND. SqlDatabaseAdapter.CursorStorage(cursor) != NULL .AND. ;
                   CanCopyFilter(cursor) .AND. SqlDatabaseAdapter.TryOpenCursorReader(cursor, cloneAlias)
                    RETURN
                ENDIF
                IF !baseRdd:Flush()
                    SqlWorkarea.ThrowRddError("Flush SQL source", tableName)
                ENDIF
                LOCAL canShare := baseRdd IS Workarea VAR wa .AND. wa:Shared AS LOGIC
                LOCAL fullPath := (STRING)baseRdd:Info(DBI_FULLPATH, NULL) AS STRING
                LOCAL driver := IIF(String.IsNullOrEmpty(baseRdd:Driver), SqlDatabaseAdapter.VfpDriver, baseRdd:Driver) AS STRING
                LOCAL filterText := "" AS STRING
                LOCAL copyFilter := TRUE AS LOGIC
                IF baseRdd IS Workarea VAR filterWa
                    copyFilter := filterWa:HasActiveFilter
                ENDIF
                IF copyFilter
                    VAR filterObj := baseRdd:Info(DBI_DBFILTER, NULL)
                    IF filterObj != NULL
                        filterText := filterObj:ToString()
                    ENDIF
                ENDIF

                IF canShare .AND. !String.IsNullOrEmpty(fullPath) .AND. File.Exists(fullPath)
                    LOCAL opened := FALSE AS LOGIC
                    TRY
                        opened := DbUseArea(TRUE, driver, fullPath, cloneAlias, TRUE, TRUE) .AND. ;
                                  SqlWorkarea.TryGetRdd(cloneAlias) != NULL
                    CATCH AS Exception
                        opened := FALSE
                    END TRY
                    IF opened
                        VAR cloneRdd := SqlWorkarea.GetRddRequired(cloneAlias, "SQL source clone")
                        TRY
                            SqlEngine.CopyCursorFieldNames(baseRdd, cloneRdd)
                            IF !String.IsNullOrWhiteSpace(filterText)
                                SqlWorkarea.SelectAreaFast(cloneRdd:Area)
                                DbSetFilter(filterText)
                            ENDIF
                        CATCH
                            SqlTableFiles.CloseOwned(cloneRdd)
                            THROW
                        END TRY
                        RETURN
                    ENDIF
                ENDIF

                CreateSnapshotFromRdd(baseRdd, cloneAlias, snapshot)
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

    PRIVATE STATIC METHOD CreateSnapshotFromRdd(baseRdd AS IRdd, cloneAlias AS STRING, physical AS LOGIC) AS VOID
        LOCAL cloneRdd := NULL AS IRdd
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL savedRecNo := (LONG)baseRdd:RecNo AS LONG
        LOCAL wasBof := baseRdd:BoF AS LOGIC
        LOCAL wasEof := baseRdd:EoF AS LOGIC
        TRY
            SqlWorkarea.SelectAreaFast(baseRdd:Area)
            VAR sourceStruct := SqlEngine.ReadSqlSchema(baseRdd)
            cloneRdd := SqlDatabaseAdapter.CreateTemporaryCursor(sourceStruct, TRUE, cloneAlias)
            SqlEngine.CopyCursorFieldNames(baseRdd, cloneRdd)
            LOCAL fieldCount := baseRdd:FieldCount AS INT
            IF physical
                // UPDATE FROM evaluates physical rows independently of the caller's filter.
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
                        SqlWorkarea.ThrowRddError("Copy deleted row", cloneAlias)
                    ENDIF
                    SqlWorkarea.GoToChecked(baseRdd, baseRdd:RecNo + 1u)
                ELSE
                    SqlWorkarea.SkipChecked(baseRdd, 1)
                ENDIF
            ENDDO
            SqlWorkarea.GoTopChecked(cloneRdd)
        CATCH
            SqlTableFiles.CloseOwned(cloneRdd)
            THROW
        FINALLY
            SqlEngine.RestoreSourcePosition(baseRdd, savedRecNo, wasBof, wasEof, areaScope)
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
        TRY
            SELF:_dmlSources?:CloseNewlyOpenedSources()
        CATCH failure AS Exception
            SqlEngine.RecordCleanupFailure(REF failures, failure)
        END TRY
        IF SELF:_positions != NULL
            FOREACH VAR saved IN SELF:_positions
                VAR rdd := saved:Item1
                IF Object.ReferenceEquals(SqlWorkarea.TryGetRdd(rdd:Alias), rdd) .AND. ;
                    (rdd:RecNo != saved:Item2 .OR. rdd:BoF != saved:Item3 .OR. rdd:EoF != saved:Item4)
                    SqlEngine.RestoreRecordPosition(rdd, saved:Item2, saved:Item3, saved:Item4)
                ENDIF
            NEXT
            SELF:_positions:Clear()
        ENDIF
        SELF:_entries:Clear()
        SqlEngine.ThrowCleanupFailures(failures)
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine

    /// <summary>
    /// Resolves a table alias to its backing work-area name without overwriting
    /// the original identifier when the alias map does not contain it.
    /// </summary>
    INTERNAL STATIC METHOD ResolveSourceTable(aliasOrTable AS STRING, ;
        aliases AS IDictionary<STRING,STRING>) AS STRING
        IF String.IsNullOrEmpty(aliasOrTable) .OR. aliases == NULL
            RETURN aliasOrTable
        ENDIF
        IF aliases:TryGetValue(aliasOrTable, OUT VAR resolved) .AND. !String.IsNullOrEmpty(resolved)
            RETURN resolved
        ENDIF
        RETURN aliasOrTable

    INTERNAL STATIC METHOD SetSqlTally(count AS LONG) AS VOID
        RuntimeState.Tally := count
        RETURN

END CLASS

/// <summary>
/// Tracks enclosing lexical query scopes (innermost enclosing scope first) for
/// correlated subquery analysis, work-area isolation, and NULL-extended propagation.
/// </summary>
INTERNAL CLASS SqlCorrelationScope
    INTERNAL IsDml AS LOGIC
    INTERNAL CanProbeCorrelation AS LOGIC
    INTERNAL OutputQuery AS FoxSelectContext
    INTERNAL OuterPredicate AS SqlExpressionContext
    INTERNAL OuterSource AS IRdd
    INTERNAL OuterCount AS LONG
    INTERNAL OuterRecords AS List<LONG>
    INTERNAL LastLookup AS SqlCorrelationRecords
    INTERNAL HasVolatileExpressions AS LOGIC
    INTERNAL INITONLY OwnAliases AS Dictionary<STRING,STRING>
    INTERNAL INITONLY AliasScope AS SqlAliasScope
    INTERNAL INITONLY NullExtendedTables AS Dictionary<STRING,LOGIC>
    INTERNAL INITONLY Parent AS SqlCorrelationScope

    PRIVATE CONSTRUCTOR(ownAliases AS Dictionary<STRING,STRING>, ;
        nullExtendedTables AS Dictionary<STRING,LOGIC>, parent AS SqlCorrelationScope)
        SELF:OwnAliases := ownAliases
        SELF:Parent := parent
        SELF:IsDml := parent != NULL .AND. parent:IsDml
        SELF:HasVolatileExpressions := parent != NULL .AND. parent:HasVolatileExpressions
        SELF:AliasScope := SqlAliasScope{ownAliases, parent?:AliasScope}
        SELF:NullExtendedTables := nullExtendedTables
        RETURN

    INTERNAL STATIC METHOD Create(ownAliases AS Dictionary<STRING,STRING>, ;
        nullExtendedTables := NULL AS Dictionary<STRING,LOGIC>, ;
        parent := NULL AS SqlCorrelationScope) AS SqlCorrelationScope
        IF ownAliases == NULL .AND. parent == NULL
            RETURN NULL
        ENDIF
        RETURN SqlCorrelationScope{ownAliases, nullExtendedTables, parent}

    INTERNAL METHOD CollectAllTableNames() AS List<STRING>
        RETURN SELF:AliasScope:CollectAllTableNames()

    INTERNAL METHOD BuildInheritedNullExtendedTables(shadowedTables AS IList<STRING>) AS Dictionary<STRING,LOGIC>
        IF SELF:NullExtendedTables == NULL .OR. SELF:NullExtendedTables:Count == 0
            RETURN NULL
        ENDIF
        VAR inherited := Dictionary<STRING,LOGIC>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR entry IN SELF:NullExtendedTables
            LOCAL shadowed := FALSE AS LOGIC
            IF shadowedTables != NULL
                FOREACH VAR innerTable IN shadowedTables
                    IF String.Equals((STRING)innerTable, entry:Key, StringComparison.OrdinalIgnoreCase)
                        shadowed := TRUE
                        EXIT
                    ENDIF
                NEXT
            ENDIF
            IF !shadowed
                inherited[entry:Key] := entry:Value
            ENDIF
        NEXT
        RETURN IIF(inherited:Count > 0, inherited, NULL)
END CLASS

/// <summary>
/// Runtime-only outer-join and work-area snapshot state kept outside parsed
/// FoxSelectContext ASTs so parsed query trees remain immutable across runs.
/// </summary>
INTERNAL CLASS SqlOuterJoinRuntimeState
    INTERNAL OuterJoinRows AS ISqlSelectRowSource
    INTERNAL DirectFieldScope AS SqlAliasScope
    INTERNAL NullExtendedTables AS Dictionary<STRING,LOGIC>
    INTERNAL WorkAreaRecordSnapshot AS Dictionary<STRING,LONG>

    INTERNAL METHOD SetNullExtended(tableName AS STRING, isNull AS LOGIC) AS VOID
        IF SELF:NullExtendedTables != NULL .AND. !String.IsNullOrEmpty(tableName) .AND. ;
           SELF:NullExtendedTables:ContainsKey(tableName)
            SELF:NullExtendedTables[tableName] := isNull
        ENDIF
        RETURN

    INTERNAL METHOD IsNullExtended(tableName AS STRING) AS LOGIC
        RETURN SELF:NullExtendedTables != NULL .AND. !String.IsNullOrEmpty(tableName) .AND. ;
               SELF:NullExtendedTables:TryGetValue(tableName, OUT VAR isNull) .AND. isNull

    INTERNAL METHOD ResetNullState(tables AS IList<STRING>) AS VOID
        IF SELF:NullExtendedTables == NULL .OR. SELF:NullExtendedTables:Count == 0
            RETURN
        ENDIF
        // A correlated join must preserve NULLs inherited from its enclosing query.
        FOREACH VAR tableName IN tables
            SELF:SetNullExtended(tableName, FALSE)
        NEXT
        RETURN
END CLASS

/// <summary>
/// Single-value equality comparer matching VFP SQL key semantics
/// (NULL == NULL, trailing-space-trimmed ordinal string comparison,
/// cross-type numeric equality/hashing).
/// </summary>
INTERNAL CLASS SqlEqualityValueComparer IMPLEMENTS IEqualityComparer<USUAL>
    PRIVATE STATIC INITONLY ordinalComparer := SqlEqualityValueComparer{FALSE} AS SqlEqualityValueComparer
    PRIVATE STATIC INITONLY generalComparer := SqlEqualityValueComparer{TRUE} AS SqlEqualityValueComparer
    PRIVATE INITONLY _ignoreCase AS LOGIC

    PRIVATE CONSTRUCTOR(ignoreCase AS LOGIC)
        SELF:_ignoreCase := ignoreCase
        RETURN

    // Hash collections must retain the same collation for their whole lifetime.
    INTERNAL STATIC PROPERTY Instance AS SqlEqualityValueComparer GET IIF(General, generalComparer, ordinalComparer)

    INTERNAL STATIC PROPERTY General AS LOGIC GET String.Equals(RuntimeState.GetValue<STRING>(Set.CollateFox), ;
        "GENERAL", StringComparison.OrdinalIgnoreCase)

    INTERNAL METHOD EqualText(left AS STRING, right AS STRING) AS LOGIC
        IF SELF:_ignoreCase
            RETURN String.Equals(left:TrimEnd(c' '), right:TrimEnd(c' '), StringComparison.OrdinalIgnoreCase)
        ENDIF
        RETURN ExactStringHelpers.EqualsIgnoringTrailingBlanks(left, right)

    PUBLIC METHOD Equals(left AS USUAL, right AS USUAL) AS LOGIC
        LOCAL leftNull := IsNil(left) .OR. left:IsNull AS LOGIC
        LOCAL rightNull := IsNil(right) .OR. right:IsNull AS LOGIC
        IF leftNull .OR. rightNull
            RETURN leftNull == rightNull
        ENDIF
        VAR leftType := UsualType(left)
        VAR rightType := UsualType(right)
        IF (leftType == __UsualType.String .OR. leftType == __UsualType.Memo) .AND. ;
           (rightType == __UsualType.String .OR. rightType == __UsualType.Memo)
            RETURN SELF:EqualText(left:ToString(), right:ToString())
        ENDIF
        IF left:IsNumeric .AND. right:IsNumeric
            VAR leftIsDecimal := TryGetDecimalKey(left, OUT VAR leftDecimal)
            VAR rightIsDecimal := TryGetDecimalKey(right, OUT VAR rightDecimal)
            IF leftIsDecimal .AND. rightIsDecimal
                RETURN leftDecimal == rightDecimal
            ENDIF
            RETURN !leftIsDecimal .AND. !rightIsDecimal .AND. ((REAL8)left):Equals((REAL8)right)
        ENDIF
        IF (leftType == __UsualType.Date .OR. leftType == __UsualType.DateTime) .AND. ;
           (rightType == __UsualType.Date .OR. rightType == __UsualType.DateTime)
            RETURN TemporalKey(left) == TemporalKey(right)
        ENDIF
        RETURN leftType == rightType .AND. EqualityComparer<USUAL>.Default:Equals(left, right)

    PUBLIC METHOD GetHashCode(value AS USUAL) AS INT
        IF IsNil(value) .OR. value:IsNull
            RETURN 0
        ENDIF
        VAR valueType := UsualType(value)
        IF valueType == __UsualType.String .OR. valueType == __UsualType.Memo
            RETURN SELF:HashTextKey(value:ToString())
        ENDIF
        IF value:IsNumeric
            IF TryGetDecimalKey(value, OUT VAR decimalKey)
                RETURN decimalKey:GetHashCode()
            ENDIF
            RETURN ((REAL8)value):GetHashCode()
        ENDIF
        IF valueType == __UsualType.Date .OR. valueType == __UsualType.DateTime
            RETURN TemporalKey(value):GetHashCode()
        ENDIF
        RETURN EqualityComparer<USUAL>.Default:GetHashCode(value)

    PRIVATE STATIC METHOD TryGetDecimalKey(value AS USUAL, key OUT System.Decimal) AS LOGIC
        IF UsualType(value) != __UsualType.Float
            key := (System.Decimal)value
            RETURN TRUE
        ENDIF

        LOCAL number := (REAL8)value AS REAL8
        IF !(Math.Abs(number) < (REAL8)System.Decimal.MaxValue)
            key := 0
            RETURN FALSE
        ENDIF
        key := Convert.ToDecimal(number)
        RETURN Convert.ToDouble(key) == number

    PRIVATE STATIC METHOD TemporalKey(value AS USUAL) AS DateTime
        IF UsualType(value) == __UsualType.DateTime
            RETURN (DateTime)value
        ENDIF
        LOCAL day := (DATE)value AS DATE
        RETURN IIF(day:IsEmpty, DateTime.MinValue, (DateTime)day)

    PRIVATE METHOD HashTextKey(text AS STRING) AS INT
        IF SELF:_ignoreCase
            RETURN StringComparer.OrdinalIgnoreCase:GetHashCode(text:TrimEnd(c' '))
        ENDIF
        VAR length := ExactStringHelpers.LengthWithoutTrailingBlanks(text)
        LOCAL hash := 5381 AS INT
        // Mix each significant UTF-16 code unit without creating a substring.
        BEGIN UNCHECKED
            FOR LOCAL i := 0 AS INT TO length - 1
                hash := hash * 65599 + (INT)text[i]
            NEXT
            RETURN hash
        END UNCHECKED
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // Keep cleanup failures visible without losing the statement error.
    // Allocate the error list only on the exceptional path.
    INTERNAL STATIC METHOD ReleaseSqlSources(statementFailure AS Exception, sources AS SqlSourceWorkAreaScope, ;
        derived AS SqlDerivedTableScope, area AS SqlWorkAreaScope, restoreArea := TRUE AS LOGIC, ;
        filters := NULL AS SqlFilterSuspensionScope, opened := NULL AS List<IRdd>, reads := NULL AS IDisposable) AS VOID
        LOCAL failures := NULL AS List<Exception>
        IF opened != NULL
            TRY
                SqlTableFiles.CloseSources(opened)
            CATCH failure AS Exception
                RecordCleanupFailure(REF failures, failure)
            END TRY
        ENDIF
        TRY
            sources:Dispose()
        CATCH failure AS Exception
            RecordCleanupFailure(REF failures, failure)
        END TRY
        TRY
            derived:Dispose()
        CATCH failure AS Exception
            RecordCleanupFailure(REF failures, failure)
        END TRY
        TRY
            filters?:Restore()
        CATCH failure AS Exception
            RecordCleanupFailure(REF failures, failure)
        END TRY
        IF restoreArea
            TRY
                area:Restore()
            CATCH failure AS Exception
                RecordCleanupFailure(REF failures, failure)
            END TRY
        ENDIF
        TRY
            reads?:Dispose()
        CATCH failure AS Exception
            RecordCleanupFailure(REF failures, failure)
        END TRY
        ThrowCleanupFailures(failures, statementFailure)
        RETURN

    INTERNAL STATIC METHOD ThrowCleanupFailures(failures AS List<Exception>, statementFailure := NULL AS Exception) AS VOID
        IF failures != NULL
            IF statementFailure != NULL
                failures:Insert(0, statementFailure)
            ENDIF
            THROW AggregateException{"SQL source cleanup failed", failures}
        ENDIF
        RETURN

    INTERNAL STATIC METHOD RecordCleanupFailure(failures REF List<Exception>, failure AS Exception) AS VOID
        IF failures == NULL
            failures := List<Exception>{}
        ENDIF
        failures:Add(failure)
        RETURN
END CLASS

END NAMESPACE
