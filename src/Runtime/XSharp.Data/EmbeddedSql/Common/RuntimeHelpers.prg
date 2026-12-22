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

END NAMESPACE
