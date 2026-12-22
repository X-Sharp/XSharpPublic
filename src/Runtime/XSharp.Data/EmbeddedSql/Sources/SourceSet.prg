//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL CLASS SqlSelectSourceSet
    INTERNAL TableNames AS IList<STRING>
    PRIVATE _openedAreas AS List<IRdd>

    INTERNAL CONSTRUCTOR()
        SELF:TableNames := List<STRING>{}
        SELF:_openedAreas := List<IRdd>{}
        RETURN

    INTERNAL METHOD OpenSource(tableName AS STRING) AS VOID
        IF Used(tableName)
            DbSelectArea(tableName)
            SELF:TableNames:Add(tableName)
            RETURN
        ENDIF
        IF !SqlDatabaseAdapter.OpenTable(tableName, TRUE, OUT VAR openedAlias, OUT VAR owned)
            THROW Error{"Could not open table: " + tableName}
        ENDIF
        IF owned
            SELF:_openedAreas:Add(SqlWorkarea.GetRddRequired(openedAlias, "SELECT source"))
        ENDIF
        SELF:TableNames:Add(openedAlias)
        RETURN

    INTERNAL METHOD CloseNewlyOpenedSources(statementFailure := NULL AS Exception) AS VOID
        SqlTableFiles.CloseSources(SELF:_openedAreas, statementFailure)
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD PrepareSelectSources(tableList AS IList<STRING>) AS SqlSelectSourceSet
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
