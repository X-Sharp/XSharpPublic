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

BEGIN NAMESPACE XSharp.VFP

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

PARTIAL STATIC CLASS FoxEmbeddedSQL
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

    INTERNAL STATIC METHOD ToLegacySchema(fields AS IEnumerable<SqlFieldDefinition>) AS ARRAY
        LOCAL schema := {} AS ARRAY
        FOREACH VAR field IN fields
            AAdd(schema, field:ToLegacy())
        NEXT
        RETURN schema
END CLASS

/// <summary>
/// Centralized file resolution and temporary DBF/FPT/CDX cleanup helpers
/// shared across all embedded SQL commands.
/// </summary>
INTERNAL STATIC CLASS SqlTableFiles
    PRIVATE STATIC INITONLY SidecarExtensions := <STRING>{".DBF", ".FPT", ".CDX"} AS STRING[]

    INTERNAL STATIC METHOD DeleteTableFiles(dbfPath AS STRING) AS VOID
        IF String.IsNullOrEmpty(dbfPath)
            RETURN
        ENDIF
        FOREACH VAR extension IN SidecarExtensions
            VAR filePath := Path.ChangeExtension(dbfPath, extension)
            IF File.Exists(filePath)
                File.Delete(filePath)
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD CloseAndDeleteCursor(aliasName AS STRING, dbfPath := "" AS STRING) AS VOID
        LOCAL resolvedPath := dbfPath AS STRING
        VAR rdd := SqlWorkarea.TryGetRdd(aliasName)
        IF rdd != NULL
            IF String.IsNullOrEmpty(resolvedPath)
                TRY
                    resolvedPath := (STRING)rdd:Info(DBI_FULLPATH, NULL)
                CATCH AS Exception
                    resolvedPath := ""
                END TRY
            ENDIF
            TRY
                RuntimeState.Workareas:CloseArea(rdd:Area)
            CATCH AS Exception
                NOP
            END TRY
        ENDIF
        IF !String.IsNullOrEmpty(resolvedPath)
            FOREACH VAR extension IN SidecarExtensions
                TRY
                    VAR filePath := Path.ChangeExtension(resolvedPath, extension)
                    IF File.Exists(filePath)
                        File.Delete(filePath)
                    ENDIF
                CATCH AS Exception
                    NOP
                END TRY
            NEXT
        ENDIF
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

    INTERNAL STATIC METHOD ResolveDbcTablePath(dbc AS XSharp.RDD.DbcDatabase, ;
        dbcTable AS XSharp.RDD.DbcTable, fallbackName AS STRING) AS STRING
        IF dbc == NULL_OBJECT
            RETURN ResolveTablePath(fallbackName)
        ENDIF
        LOCAL dbcDir := Path.GetDirectoryName(dbc:FileName) AS STRING
        LOCAL tablePath := dbcTable?:Path AS STRING
        IF String.IsNullOrEmpty(tablePath)
            RETURN Path.Combine(dbcDir, fallbackName + ".DBF")
        ENDIF
        IF !Path.IsPathRooted(tablePath)
            RETURN Path.Combine(dbcDir, tablePath)
        ENDIF
        RETURN tablePath

    INTERNAL STATIC METHOD CloseWorkAreasForPath(dbfPath AS STRING) AS VOID
        IF String.IsNullOrWhiteSpace(dbfPath)
            RETURN
        ENDIF
        LOCAL fullTarget AS STRING
        TRY
            fullTarget := Path.GetFullPath(dbfPath)
        CATCH AS Exception
            RETURN
        END TRY
        FOR LOCAL area := 1u AS DWORD TO Workareas.MaxWorkareas
            VAR rdd := RuntimeState.Workareas:GetRDD(area)
            IF rdd == NULL
                LOOP
            ENDIF
            LOCAL rddPath := NULL AS STRING
            TRY
                rddPath := (STRING)rdd:Info(DBI_FULLPATH, NULL)
            CATCH AS Exception
                rddPath := NULL
            END TRY
            IF !String.IsNullOrWhiteSpace(rddPath)
                TRY
                    IF String.Equals(Path.GetFullPath(rddPath), fullTarget, StringComparison.OrdinalIgnoreCase)
                        RuntimeState.Workareas:CloseArea(area)
                    ENDIF
                CATCH AS Exception
                    NOP
                END TRY
            ENDIF
        NEXT
        RETURN

END CLASS

INTERNAL CLASS SqlSuspendedFilterEntry
    INTERNAL WorkArea AS Workarea
    INTERNAL FilterBlock AS ICodeblock
    INTERNAL FilterText AS STRING
    INTERNAL Optimized AS LOGIC

    INTERNAL CONSTRUCTOR(wa AS Workarea, info AS DbFilterInfo)
        SELF:WorkArea := wa
        SELF:FilterBlock := info:FilterBlock
        SELF:FilterText := info:FilterText
        SELF:Optimized := info:Optimized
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
            IF rdd IS Workarea VAR wa .AND. wa:FilterInfo != NULL .AND. wa:FilterInfo:Active
                IF suspended == NULL
                    suspended := List<SqlSuspendedFilterEntry>{}
                ENDIF
                suspended:Add(SqlSuspendedFilterEntry{wa, wa:FilterInfo})
                wa:FilterInfo:Active := FALSE
            ENDIF
        NEXT
        RETURN SqlFilterSuspensionScope{suspended}

    INTERNAL METHOD Restore() AS VOID
        IF SELF:_suspendedFilters == NULL
            RETURN
        ENDIF
        FOREACH VAR entry IN SELF:_suspendedFilters
            VAR info := entry:WorkArea:FilterInfo
            IF info != NULL
                info:FilterBlock := entry:FilterBlock
                info:FilterText := entry:FilterText
                info:Optimized := entry:Optimized
                info:Active := TRUE
            ENDIF
        NEXT
        SELF:_suspendedFilters:Clear()
        RETURN
END CLASS

INTERNAL CLASS SqlDerivedTableMaterialization
    INTERNAL Query AS FoxSelectContext
    INTERNAL SourceIndex AS INT
    INTERNAL Alias AS STRING
    INTERNAL CursorName AS STRING
    INTERNAL CursorPath AS STRING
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
                FoxEmbeddedSQL.ExecuteSelect(derivedQuery)
            FINALLY
                derivedQuery:TargetCursor := entry:OriginalTargetCursor
            END TRY
            VAR derivedRdd := SqlWorkarea.TryGetRdd(entry:CursorName)
            IF derivedRdd == NULL
                THROW Error{missingCursorError}
            ENDIF
            entry:CursorPath := (STRING)derivedRdd:Info(DBI_FULLPATH, NULL)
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
        FOR LOCAL entryIndex := SELF:_entries:Count - 1 AS INT DOWNTO 0
            VAR entry := SELF:_entries[entryIndex]
            IF SELF:_owner != NULL
                SELF:_owner:TableList[entry:SourceIndex] := entry:OriginalTableName
                SELF:_owner:TableAliases[entry:Alias] := entry:OriginalAliasTarget
                IF entry:SourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups
                    SELF:_owner:Joins[entry:SourceIndex - 1]:TableName := entry:OriginalJoinTableName
                ENDIF
            ENDIF
            SqlTableFiles.CloseAndDeleteCursor(entry:CursorName, entry:CursorPath)
        NEXT
        SELF:_entries:Clear()
        RETURN
END CLASS

INTERNAL CLASS SqlSourceWorkAreaEntry
    INTERNAL SourceIndex AS INT
    INTERNAL SourceAlias AS STRING
    INTERNAL OriginalTableName AS STRING
    INTERNAL OriginalAliasTarget AS STRING
    INTERNAL OriginalJoinTableName AS STRING
    INTERNAL CloneAlias AS STRING
    INTERNAL IsSnapshot AS LOGIC
    INTERNAL TempPath AS STRING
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

    INTERNAL CONSTRUCTOR(owner AS FoxSelectContext)
        SELF:_owner := owner
        SELF:_entries := List<SqlSourceWorkAreaEntry>{}
        RETURN

    INTERNAL METHOD OpenDuplicateSources(reservedWorkAreas := NULL AS IEnumerable<STRING>, ;
        preferredOriginalIndex := -1 AS INT) AS VOID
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
            SELF:ProcessSourceIndex(preferredOriginalIndex, claimedNames, claimedAreas)
        ENDIF
        FOR LOCAL sourceIndex := 0 AS INT TO tableCount - 1
            IF sourceIndex == preferredOriginalIndex
                LOOP
            ENDIF
            SELF:ProcessSourceIndex(sourceIndex, claimedNames, claimedAreas)
        NEXT
        RETURN

    PRIVATE METHOD GetSourceAlias(sourceIndex AS INT) AS STRING
        IF SELF:_owner:SourceAliases != NULL .AND. sourceIndex < SELF:_owner:SourceAliases:Count .AND. ;
           !String.IsNullOrEmpty(SELF:_owner:SourceAliases[sourceIndex])
            RETURN SELF:_owner:SourceAliases[sourceIndex]
        ENDIF
        RETURN (STRING)SELF:_owner:TableList[sourceIndex]

    PRIVATE METHOD ProcessSourceIndex(sourceIndex AS INT, claimedNames AS HashSet<STRING>, ;
        claimedAreas AS HashSet<DWORD>) AS VOID
        VAR tableName := (STRING)SELF:_owner:TableList[sourceIndex]
        IF SELF:_owner:DerivedTables != NULL .AND. SELF:_owner:DerivedTables:ContainsKey(tableName)
            RETURN
        ENDIF
        VAR sourceAlias := SELF:GetSourceAlias(sourceIndex)
        VAR existingRdd := SqlWorkarea.TryGetRdd(tableName)
        LOCAL collides := claimedNames:Contains(tableName) .OR. ;
            (existingRdd != NULL .AND. existingRdd:Area > 0 .AND. claimedAreas:Contains(existingRdd:Area)) AS LOGIC

        IF !collides
            claimedNames:Add(tableName)
            IF existingRdd != NULL .AND. existingRdd:Area > 0
                claimedAreas:Add(existingRdd:Area)
            ENDIF
            RETURN
        ENDIF

        VAR cloneAlias := SqlTemporaryNames.NewAlias("SA")
        OpenAgainWorkArea(tableName, cloneAlias, OUT VAR isSnapshot, OUT VAR tempPath)

        VAR entry := SqlSourceWorkAreaEntry{}
        entry:SourceIndex := sourceIndex
        entry:SourceAlias := sourceAlias
        entry:OriginalTableName := tableName
        entry:OriginalAliasTarget := IIF(SELF:_owner:TableAliases:TryGetValue(sourceAlias, OUT VAR currentTarget), ;
            currentTarget, tableName)
        IF sourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups .AND. sourceIndex - 1 < SELF:_owner:Joins:Count
            entry:OriginalJoinTableName := SELF:_owner:Joins[sourceIndex - 1]:TableName
        ENDIF
        entry:CloneAlias := cloneAlias
        entry:IsSnapshot := isSnapshot
        entry:TempPath := tempPath
        SELF:_entries:Add(entry)

        SELF:_owner:TableList[sourceIndex] := cloneAlias
        SELF:_owner:TableAliases[sourceAlias] := cloneAlias
        IF sourceIndex > 0 .AND. !SELF:_owner:HasNestedJoinGroups .AND. sourceIndex - 1 < SELF:_owner:Joins:Count
            SELF:_owner:Joins[sourceIndex - 1]:TableName := cloneAlias
        ENDIF

        claimedNames:Add(cloneAlias)
        VAR cloneRdd := SqlWorkarea.TryGetRdd(cloneAlias)
        IF cloneRdd != NULL .AND. cloneRdd:Area > 0
            claimedAreas:Add(cloneRdd:Area)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD OpenAgainWorkArea(tableName AS STRING, cloneAlias AS STRING, ;
        isSnapshot OUT LOGIC, tempPath OUT STRING) AS VOID
        isSnapshot := FALSE
        tempPath := ""
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            VAR baseRdd := SqlWorkarea.TryGetRdd(tableName)
            IF baseRdd != NULL
                baseRdd:Flush()
                LOCAL canShare := baseRdd IS Workarea VAR wa .AND. wa:Shared AS LOGIC
                LOCAL fullPath := (STRING)baseRdd:Info(DBI_FULLPATH, NULL) AS STRING
                LOCAL driver := IIF(String.IsNullOrEmpty(baseRdd:Driver), "DBFVFP", baseRdd:Driver) AS STRING
                LOCAL filterText := "" AS STRING
                LOCAL copyFilter := TRUE AS LOGIC
                IF baseRdd IS Workarea VAR filterWa
                    copyFilter := filterWa:FilterInfo != NULL .AND. filterWa:FilterInfo:Active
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
                        FoxEmbeddedSQL.CopyCursorFieldNames(baseRdd, SqlWorkarea.GetRddRequired(cloneAlias, "SQL source clone"))
                        IF !String.IsNullOrWhiteSpace(filterText)
                            VAR cloneRdd := SqlWorkarea.TryGetRdd(cloneAlias)
                            SqlWorkarea.SelectAreaFast(cloneRdd:Area)
                            DbSetFilter(filterText)
                        ENDIF
                        RETURN
                    ENDIF
                ENDIF

                isSnapshot := TRUE
                CreateSnapshotFromRdd(baseRdd, cloneAlias, OUT tempPath)
                RETURN
            ENDIF

            IF !DbUseArea(TRUE, "DBFVFP", tableName, cloneAlias, TRUE, TRUE) .OR. ;
               SqlWorkarea.TryGetRdd(cloneAlias) == NULL
                THROW Error{"Could not open table: " + tableName}
            ENDIF
        FINALLY
            areaScope:Restore()
        END TRY
        RETURN

    PRIVATE STATIC METHOD CreateSnapshotFromRdd(baseRdd AS IRdd, cloneAlias AS STRING, ;
        tempPath OUT STRING) AS VOID
        tempPath := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL savedRecNo := (LONG)baseRdd:RecNo AS LONG
        LOCAL wasBof := baseRdd:BoF AS LOGIC
        LOCAL wasEof := baseRdd:EoF AS LOGIC
        TRY
            SqlWorkarea.SelectAreaFast(baseRdd:Area)
            VAR sourceStruct := FoxEmbeddedSQL.ReadSqlSchema(baseRdd)
            IF !DbCreate(tempPath, FoxEmbeddedSQL.ToLegacySchema(sourceStruct), "DBFVFP", TRUE, cloneAlias)
                THROW Error{"Could not create temporary snapshot for source: " + baseRdd:Alias}
            ENDIF
            VAR cloneRdd := SqlWorkarea.GetRddRequired(cloneAlias, "source snapshot")
            FoxEmbeddedSQL.CopyCursorFieldNames(baseRdd, cloneRdd)
            LOCAL fieldCount := baseRdd:FieldCount AS INT
            baseRdd:GoTop()
            DO WHILE !baseRdd:EoF
                SqlWorkarea.AppendChecked(cloneRdd, TRUE)
                FOR LOCAL col := 1 AS INT TO fieldCount
                    VAR val := baseRdd:GetValue(col)
                    SqlWorkarea.PutValueChecked(cloneRdd, col, IIF(val == NULL .OR. val == DBNull.Value, NULL, val))
                NEXT
                baseRdd:Skip(1)
            ENDDO
            cloneRdd:GoTop()
        CATCH
            SqlTableFiles.CloseAndDeleteCursor(cloneAlias, tempPath)
            THROW
        FINALLY
            IF wasBof .AND. !wasEof
                baseRdd:GoTop()
                baseRdd:Skip(-1)
            ELSEIF wasEof
                baseRdd:GoBottom()
                baseRdd:Skip(1)
            ELSEIF savedRecNo > 0
                baseRdd:GoTo((DWORD)savedRecNo)
            ENDIF
            areaScope:Restore()
        END TRY
        RETURN

    INTERNAL METHOD Dispose() AS VOID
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
            IF entry:IsSnapshot
                SqlTableFiles.CloseAndDeleteCursor(entry:CloneAlias, entry:TempPath)
            ELSE
                VAR cloneRdd := SqlWorkarea.TryGetRdd(entry:CloneAlias)
                IF cloneRdd != NULL
                    TRY
                        RuntimeState.Workareas:CloseArea(cloneRdd:Area)
                    CATCH AS Exception
                        NOP
                    END TRY
                ENDIF
            ENDIF
        NEXT
        SELF:_entries:Clear()
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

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
        _TALLY := count
        RETURN

END CLASS

/// <summary>
/// Tracks enclosing lexical query scopes (innermost enclosing scope first) for
/// correlated subquery analysis, work-area isolation, and NULL-extended propagation.
/// </summary>
INTERNAL CLASS SqlCorrelationScope
    INTERNAL INITONLY OwnAliases AS Dictionary<STRING,STRING>
    INTERNAL INITONLY AliasScope AS SqlAliasScope
    INTERNAL INITONLY NullExtendedTables AS Dictionary<STRING,LOGIC>
    INTERNAL INITONLY Parent AS SqlCorrelationScope

    PRIVATE CONSTRUCTOR(ownAliases AS Dictionary<STRING,STRING>, ;
        nullExtendedTables AS Dictionary<STRING,LOGIC>, parent AS SqlCorrelationScope)
        SELF:OwnAliases := ownAliases
        SELF:Parent := parent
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
    INTERNAL OuterJoinRows AS List<LONG[]>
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

    INTERNAL METHOD ResetNullState() AS VOID
        IF SELF:NullExtendedTables == NULL .OR. SELF:NullExtendedTables:Count == 0
            RETURN
        ENDIF
        VAR keys := List<STRING>{SELF:NullExtendedTables:Keys}
        FOREACH VAR key IN keys
            SELF:NullExtendedTables[key] := FALSE
        NEXT
        RETURN
END CLASS

/// <summary>
/// Single-value equality comparer matching VFP SQL key semantics
/// (NULL == NULL, trailing-space-trimmed ordinal string comparison,
/// cross-type numeric equality/hashing).
/// </summary>
INTERNAL CLASS SqlEqualityValueComparer IMPLEMENTS IEqualityComparer<USUAL>
    INTERNAL STATIC INITONLY Instance := SqlEqualityValueComparer{} AS SqlEqualityValueComparer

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
            RETURN ExactStringHelpers.EqualsIgnoringTrailingBlanks(left:ToString(), right:ToString())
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
            RETURN HashTextKey(value:ToString())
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
            key := Convert.ToDecimal(value:Value)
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

    PRIVATE STATIC METHOD HashTextKey(text AS STRING) AS INT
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

PARTIAL STATIC CLASS FoxEmbeddedSQL
    // Keep cleanup failures visible without losing the statement error.
    // Allocate the error list only on the exceptional path.
    PRIVATE STATIC METHOD ReleaseSqlSources(statementFailure AS Exception, sources AS SqlSourceWorkAreaScope, ;
        derived AS SqlDerivedTableScope, area AS SqlWorkAreaScope, restoreArea := TRUE AS LOGIC, ;
        filters := NULL AS SqlFilterSuspensionScope, opened := NULL AS List<STRING>) AS VOID
        LOCAL failures := NULL AS List<Exception>
        IF opened != NULL
            FOR LOCAL i := opened:Count - 1 AS INT DOWNTO 0
                TRY
                    VAR rdd := SqlWorkarea.TryGetRdd(opened[i])
                    IF rdd != NULL
                        RuntimeState.Workareas:CloseArea(rdd:Area)
                    ENDIF
                CATCH failure AS Exception
                    RecordCleanupFailure(REF failures, failure)
                END TRY
            NEXT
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
        IF failures != NULL
            IF statementFailure != NULL
                failures:Insert(0, statementFailure)
            ENDIF
            THROW AggregateException{"SQL source cleanup failed", failures}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD RecordCleanupFailure(failures REF List<Exception>, failure AS Exception) AS VOID
        IF failures == NULL
            failures := List<Exception>{}
        ENDIF
        failures:Add(failure)
        RETURN
END CLASS

END NAMESPACE
