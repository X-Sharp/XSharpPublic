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
BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL
    INTERNAL STATIC METHOD DropTable(sTable AS STRING, lRecycle AS LOGIC) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL trimmed := AllTrim(sTable) AS STRING
        TRY
            IF String.IsNullOrEmpty(trimmed)
                THROW Error{"DROP TABLE requires a table name"}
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
                dbcTable := SqlDatabaseAdapter.FindRegistrationByPath(activeDbc, freePath)
            ENDIF
            IF dbcTable != NULL_OBJECT
                DbTransactionManager.ThrowIfInTransaction("DROP TABLE")
                VAR child := activeDbc:FindReferencingTable(dbcTable)
                IF child != NULL
                    THROW CreateKeyError(1577u, "Table " + dbcTable:ObjectName + " is referenced in a relation.")
                ENDIF
                LOCAL dbcPath := DbcManager.ResolveTablePath(activeDbc, dbcTable, trimmed) AS STRING
                DropTableFiles(dbcPath, dbcTable, areaScope)
                RETURN TRUE
            ENDIF

            DbSchemaChange.CheckPending(freePath)
            IF !File.Exists(freePath)
                THROW CreateKeyError(1u, "Could not drop table: " + sTable)
            ENDIF
            SqlDatabaseAdapter.ThrowIfTargetInTransaction("DROP TABLE", NULL_OBJECT, freePath, tableAlias)
            DropTableFiles(freePath, NULL, areaScope)
            RETURN TRUE
        FINALLY
            areaScope:Restore()
        END TRY

    // Keep the entire file set reserved through catalog removal and the backup moves.
    PRIVATE STATIC METHOD DropTableFiles(dbfPath AS STRING, linked AS DbcTable, areaScope AS SqlWorkAreaScope) AS VOID
        dbfPath := Path.GetFullPath(dbfPath)
        DbSchemaChange.CheckPending(dbfPath)
        VAR swap := SqlTableFileSwap{dbfPath, ".fpt", SqlTemporaryNames.NewToken(), "_SQLDROP"}
        VAR closed := List<Action>{}
        TRY
            SqlDatabaseAdapter.CheckRegistration(dbfPath, linked)
            FOR LOCAL area := 1u AS DWORD TO Workareas.MaxWorkareas
                VAR rdd := RuntimeState.Workareas:GetRDD(area)
                IF rdd != NULL .AND. String.Equals((STRING)rdd:Info(DBI_FULLPATH, NULL), dbfPath, StringComparison.OrdinalIgnoreCase)
                    IF rdd:Info(DBI_ISTEMPORARY, NULL) IS LOGIC VAR temporary .AND. temporary
                        THROW Error{"Cannot DROP TABLE on a temporary cursor: " + rdd:Alias}
                    ENDIF
                    SuspendTrackedArea(rdd, closed)
                ENDIF
            NEXT
            swap:Prepare(IIF(linked == NULL, NULL, DbcManager.ActiveDatabase))
            BEGIN USING VAR dbf := ReserveDropFile(dbfPath)
                USING VAR memo := ReserveDropFile(swap:OldMemo)
                USING VAR index := ReserveDropFile(swap:OldCdx)
                IF linked == NULL
                    swap:BackupOriginals()
                ELSE
                    DbcManager.RemoveTableRegistration(DbcManager.ActiveDatabase, linked, { => swap:BackupOriginals() })
                ENDIF
            END USING
            swap:CommitBackups()
        CATCH failure AS Exception
            RecoverTableMutation("DROP TABLE", failure, swap, "", "", FALSE, NULL, areaScope, closed)
            IF failure IS IOException VAR io .AND. _AND(io:HResult, 65535) == 32
                THROW CreateKeyError(1705u, "File access is denied: " + dbfPath)
            ENDIF
            THROW
        END TRY
        RETURN

    PRIVATE STATIC METHOD ReserveDropFile(fileName AS STRING) AS FileStream
        IF DbSchemaChange.Enabled .OR. !File.Exists(fileName)
            RETURN NULL
        ENDIF
        RETURN FileStream{fileName, FileMode.Open, FileAccess.Read, FileShare.Delete}

END CLASS

END NAMESPACE
