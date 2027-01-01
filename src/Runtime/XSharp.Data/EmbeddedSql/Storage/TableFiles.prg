//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

/// <summary>
/// Centralized file resolution and temporary DBF/FPT/CDX cleanup helpers
/// shared across all embedded SQL commands.
/// </summary>
INTERNAL STATIC CLASS SqlTableFiles
    INTERNAL STATIC METHOD CreateTableFile(filePath AS STRING, fields AS IEnumerable<SqlFieldDefinition>, ;
        openInNewArea AS LOGIC, aliasName AS STRING, keepOpen := TRUE AS LOGIC, codePage := -1 AS INT, isTemporary := FALSE AS LOGIC) AS LOGIC
        RETURN CreateTableFile(filePath, SqlFieldDefinition.ToRddFields(fields), SqlTableDriver.Vfp, openInNewArea, aliasName, keepOpen, codePage, isTemporary)

    INTERNAL STATIC METHOD CreateTableFile(filePath AS STRING, fields AS RddFieldInfo[], driver AS SqlTableDriver, ;
        openInNewArea AS LOGIC, aliasName AS STRING, keepOpen := TRUE AS LOGIC, codePage := -1 AS INT, isTemporary := FALSE AS LOGIC) AS LOGIC
        SqlCommandPolicy.EnsureRuleEvaluatorRegistered()
        RETURN CoreDb.Create(filePath, fields, driver:Name, openInNewArea, aliasName, "", keepOpen, FALSE, codePage, isTemporary)
    PRIVATE STATIC INITONLY SidecarExtensions := <STRING>{".DBF", ".FPT", ".CDX"} AS STRING[]

    INTERNAL STATIC METHOD CloseAndDeleteCursor(aliasName AS STRING, dbfPath AS STRING) AS VOID
        IF String.IsNullOrEmpty(dbfPath)
            RETURN
        ENDIF
        IF !String.IsNullOrEmpty(aliasName)
            CloseOwned(SqlDatabaseAdapter.MatchingArea(aliasName, dbfPath))
        ENDIF
        IF !File.Exists(dbfPath)
            RETURN
        ENDIF
        DbTableFileSwap.CheckCompanions(dbfPath)
        FOREACH VAR extension IN SidecarExtensions
            VAR filePath := Path.ChangeExtension(dbfPath, extension)
            IF File.Exists(filePath)
                File.Delete(filePath)
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD CloseOwned(rdd AS IRdd) AS VOID
        IF rdd != NULL .AND. rdd:Area > 0 .AND. Object.ReferenceEquals(RuntimeState.Workareas:GetRDD(rdd:Area), rdd)
            RuntimeState.LastRddError := NULL
            IF !RuntimeState.Workareas:CloseArea(rdd:Area)
                SqlWorkarea.ThrowRddError("Close SQL work area", rdd:Alias)
            ENDIF
        ENDIF
        RETURN

    INTERNAL STATIC METHOD CloseSources(opened AS List<SqlOwnedCursor>, statementFailure := NULL AS Exception) AS VOID
        LOCAL failures := NULL AS List<Exception>
        CloseSources(opened, REF failures)
        SqlCleanup.ThrowFailures(failures, statementFailure)
        RETURN

    INTERNAL STATIC METHOD CloseSources(opened AS List<SqlOwnedCursor>, failures REF List<Exception>) AS VOID
        FOR LOCAL i := opened:Count - 1 AS INT DOWNTO 0
            opened[i]:TryClose(REF failures)
        NEXT
        opened:Clear()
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

END NAMESPACE
