//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.VFP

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
        IF !String.IsNullOrEmpty(aliasName) .AND. Used(aliasName)
            IF String.IsNullOrEmpty(resolvedPath)
                TRY
                    resolvedPath := (STRING)(aliasName)->DbInfo(DBI_FULLPATH)
                CATCH AS Exception
                    resolvedPath := ""
                END TRY
            ENDIF
            TRY
                (aliasName)->DbCloseArea()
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

    INTERNAL STATIC METHOD ResolveTablePath(tableName AS STRING) AS STRING
        LOCAL tablePath := AllTrim(tableName) AS STRING
        IF String.IsNullOrEmpty(Path.GetExtension(tablePath))
            tablePath += ".DBF"
        ENDIF
        IF !Path.IsPathRooted(tablePath)
            LOCAL defaultPath := SetDefault() AS STRING
            IF String.IsNullOrEmpty(defaultPath)
                defaultPath := Directory.GetCurrentDirectory()
            ENDIF
            tablePath := Path.Combine(defaultPath, tablePath)
        ENDIF
        RETURN tablePath

END CLASS

/// <summary>
/// Saves and restores the currently selected work area across a TRY/FINALLY scope.
/// </summary>
INTERNAL STRUCTURE SqlWorkAreaScope
    PRIVATE _savedArea AS DWORD

    INTERNAL PROPERTY SavedArea AS DWORD GET SELF:_savedArea

    INTERNAL STATIC METHOD Capture() AS SqlWorkAreaScope
        LOCAL scope := SqlWorkAreaScope{} AS SqlWorkAreaScope
        scope:_savedArea := VoDbGetSelect()
        RETURN scope

    INTERNAL METHOD Restore() AS VOID
        IF SELF:_savedArea > 0
            DbSelectArea(SELF:_savedArea)
        ENDIF
        RETURN
END STRUCTURE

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
            IF !Used(entry:CursorName)
                THROW Error{missingCursorError}
            ENDIF
            entry:CursorPath := (STRING)(entry:CursorName)->DbInfo(DBI_FULLPATH)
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
        LOCAL resolved AS STRING
        IF aliases:TryGetValue(aliasOrTable, OUT resolved) .AND. !String.IsNullOrEmpty(resolved)
            RETURN resolved
        ENDIF
        RETURN aliasOrTable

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
        LOCAL isNull AS LOGIC
        RETURN SELF:NullExtendedTables != NULL .AND. !String.IsNullOrEmpty(tableName) .AND. ;
               SELF:NullExtendedTables:TryGetValue(tableName, OUT isNull) .AND. isNull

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
            RETURN String.Equals(left:ToString():TrimEnd(), right:ToString():TrimEnd(), StringComparison.Ordinal)
        ENDIF
        RETURN EqualityComparer<USUAL>.Default:Equals(left, right)

    PUBLIC METHOD GetHashCode(value AS USUAL) AS INT
        IF IsNil(value) .OR. value:IsNull
            RETURN 0
        ENDIF
        VAR valueType := UsualType(value)
        IF valueType == __UsualType.String .OR. valueType == __UsualType.Memo
            RETURN StringComparer.Ordinal:GetHashCode(value:ToString():TrimEnd())
        ENDIF
        IF value:IsNumeric
            RETURN Convert.ToDouble(value:Value):GetHashCode()
        ENDIF
        RETURN EqualityComparer<USUAL>.Default:GetHashCode(value)
END CLASS

END NAMESPACE
