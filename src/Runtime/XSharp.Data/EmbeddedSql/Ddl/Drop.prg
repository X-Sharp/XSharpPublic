//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.Globalization
USING System.IO
USING System.Linq
USING System.Text
BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD DropTable(sTable AS STRING, lRecycle AS LOGIC) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL trimmed := AllTrim(sTable) AS STRING
        TRY
            IF String.IsNullOrEmpty(trimmed)
                THROW Error{"DROP TABLE requires a table name"}
            ENDIF
            IF SqlCommandPolicy.RequiresFreeTables
                VAR path := SqlTableMutation.CheckSchemaTarget(SqlWorkarea.TryGetRdd(trimmed), FALSE, TRUE)
                SqlTableCatalog.ThrowIfTargetInTransaction("DROP TABLE", NULL, path, trimmed)
                DropTableFiles(path, NULL)
                RETURN TRUE
            ENDIF
            LOCAL tableAlias := SqlDatabaseAdapter.DeriveAliasFromSpec(trimmed) AS STRING
            VAR activeDbc := DbcManager.ActiveDatabase
            LOCAL dbcTable := IIF(activeDbc != NULL_OBJECT, activeDbc:FindTable(trimmed), NULL_OBJECT) AS DbcTable
            VAR explicitPath := SqlDatabaseAdapter.IsFilePathSpec(trimmed) .OR. trimmed:Contains("!")
            VAR openRdd := IIF(explicitPath, NULL, SqlWorkarea.TryGetRdd(tableAlias))
            LOCAL freePath AS STRING
            IF explicitPath
                SqlDatabaseAdapter.ResolveSourceSpec(trimmed, OUT freePath, OUT VAR _)
            ELSEIF openRdd != NULL
                freePath := (STRING)openRdd:Info(DBI_FULLPATH, NULL)
            ELSE
                freePath := SqlTableFiles.ResolveTablePath(trimmed)
            ENDIF
            IF explicitPath .OR. dbcTable == NULL
                dbcTable := DbTableFileSwap.FindRegistrationByPath(activeDbc, freePath)
            ENDIF
            IF dbcTable != NULL_OBJECT
                DbTransactionManager.ThrowIfInTransaction("DROP TABLE")
                VAR child := activeDbc:FindReferencingTable(dbcTable)
                IF child != NULL
                    THROW SqlErrors.Create(SqlErrorCode.RelationshipDependency, ;
                        "Table " + dbcTable:ObjectName + " is referenced in a relation.")
                ENDIF
                LOCAL dbcPath := DbcManager.ResolveTablePath(activeDbc, dbcTable, trimmed) AS STRING
                DropTableFiles(dbcPath, dbcTable)
                RETURN TRUE
            ENDIF

            DbSchemaChange.CheckPending(freePath)
            IF !File.Exists(freePath)
                THROW SqlErrors.Create(SqlErrorCode.FileNotFound, "Could not drop table: " + sTable)
            ENDIF
            SqlTableCatalog.ThrowIfTargetInTransaction("DROP TABLE", NULL_OBJECT, freePath, tableAlias)
            DropTableFiles(freePath, NULL)
            RETURN TRUE
        FINALLY
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD DropTableFiles(dbfPath AS STRING, linked AS DbcTable) AS VOID
        dbfPath := Path.GetFullPath(dbfPath)
        DbSchemaChange.CheckPending(dbfPath)
        TRY
            VAR swap := SqlTableFileSwap{dbfPath, ".fpt", SqlTemporaryNames.NewToken(), "_SQLDROP"}
            swap:Drop(IIF(linked == NULL, NULL, DbcManager.ActiveDatabase), linked)
        CATCH failure AS IOException WHEN _AND(failure:HResult, 65535) == 32
            THROW SqlErrors.Create(SqlErrorCode.FileAccessDenied, "File access is denied: " + dbfPath)
        END TRY
        RETURN
END CLASS

END NAMESPACE
