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

END NAMESPACE
