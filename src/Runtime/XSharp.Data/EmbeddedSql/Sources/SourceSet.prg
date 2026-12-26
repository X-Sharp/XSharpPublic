//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlSelectSourceSet
    INTERNAL TableNames AS IList<STRING>
    PRIVATE _openedAreas AS List<SqlOwnedCursor>

    INTERNAL CONSTRUCTOR()
        SELF:TableNames := List<STRING>{}
        SELF:_openedAreas := List<SqlOwnedCursor>{}
        RETURN

    // Schema discovery leaves an existing alias unselected. Row execution
    // selects it, just as opening a new work area would.
    INTERNAL STATIC METHOD TryAcquire(tableName AS STRING, opened AS IList<SqlOwnedCursor>, context AS STRING, ;
        actual OUT STRING, selectExisting := FALSE AS LOGIC) AS LOGIC
        IF Used(tableName)
            IF selectExisting
                DbSelectArea(tableName)
            ENDIF
            actual := tableName
            RETURN TRUE
        ENDIF
        IF !SqlDatabaseAdapter.OpenTable(tableName, TRUE, OUT actual, OUT VAR owned)
            RETURN FALSE
        ENDIF
        IF owned
            opened:Add(SqlOwnedCursor{SqlWorkarea.GetRddRequired(actual, context)})
        ENDIF
        RETURN TRUE

    INTERNAL METHOD OpenSource(tableName AS STRING) AS VOID
        IF !TryAcquire(tableName, SELF:_openedAreas, "SELECT source", OUT VAR actual, TRUE)
            THROW Error{"Could not open table: " + tableName}
        ENDIF
        SELF:TableNames:Add(actual)
        RETURN

    INTERNAL METHOD CloseNewlyOpenedSources(statementFailure := NULL AS Exception) AS VOID
        SqlTableFiles.CloseSources(SELF:_openedAreas, statementFailure)
        RETURN

    INTERNAL STATIC METHOD OpenAll(tableList AS IList<STRING>) AS SqlSelectSourceSet
        VAR sources := SqlSelectSourceSet{}
        TRY
            FOREACH VAR tableName IN tableList
                sources:OpenSource(tableName)
            NEXT
            RETURN sources
        CATCH failure AS Exception
            sources:CloseNewlyOpenedSources(failure)
            THROW
        END TRY
END CLASS

END NAMESPACE
