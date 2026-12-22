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
    INTERNAL INITONLY FieldType AS DbFieldType

    INTERNAL CONSTRUCTOR(name AS STRING, descriptor AS STRING, width AS INT, decimals AS INT, alias AS STRING, flags AS LONG)
        SELF:Name := name
        SELF:Descriptor := descriptor
        SELF:FieldType := IIF(String.IsNullOrEmpty(descriptor), DbFieldType.Unknown, (DbFieldType)(BYTE)Char.ToUpperInvariant(descriptor[0]))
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

INTERNAL PARTIAL STATIC CLASS SqlEngine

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

END NAMESPACE
