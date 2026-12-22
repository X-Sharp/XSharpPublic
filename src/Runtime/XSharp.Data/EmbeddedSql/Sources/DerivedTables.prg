//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlDerivedTableMaterialization
    INTERNAL Binding AS SqlSourceBinding
    INTERNAL Cursor AS SqlOwnedCursor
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
            VAR cursorName := SqlTemporaryNames.NewAlias(aliasPrefix)
            entry:Binding := SqlSourceBinding{SELF:_owner, sourceIndex, sourceAlias, SELF:_owner:TableAliases[sourceAlias]}
            VAR originalTarget := derivedQuery:TargetCursor
            SELF:_entries:Add(entry)

            IF prepareQuery != NULL
                prepareQuery(derivedQuery)
            ENDIF
            TRY
                derivedQuery:TargetCursor := cursorName
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.DerivedTableExecutions)
                SqlEngine.ExecuteSelect(derivedQuery)
            FINALLY
                derivedQuery:TargetCursor := originalTarget
            END TRY
            VAR derivedRdd := SqlWorkarea.TryGetRdd(cursorName)
            IF derivedRdd == NULL
                THROW Error{missingCursorError}
            ENDIF
            entry:Cursor := SqlOwnedCursor{derivedRdd}
            entry:Binding:Apply(SELF:_owner, cursorName)
        NEXT

        IF validateStructure .AND. SELF:_entries:Count != SELF:_owner:DerivedTables:Count
            THROW Error{"A derived table alias was not found in the FROM source list"}
        ENDIF
        RETURN

    INTERNAL METHOD Dispose() AS VOID
        LOCAL failures := NULL AS List<Exception>
        FOR LOCAL entryIndex := SELF:_entries:Count - 1 AS INT DOWNTO 0
            VAR entry := SELF:_entries[entryIndex]
            entry:Binding:Restore(SELF:_owner)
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
