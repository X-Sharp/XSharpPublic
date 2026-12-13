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
            IF dbcTable != NULL_OBJECT
                DbTransactionManager.ThrowIfInTransaction("DROP TABLE")
                VAR child := activeDbc:FindReferencingTable(dbcTable)
                IF child != NULL
                    THROW CreateKeyError(1577u, "Table " + dbcTable:ObjectName + " is referenced in a relation.")
                ENDIF
                LOCAL dbcPath := DbcManager.ResolveTablePath(activeDbc, dbcTable, trimmed) AS STRING
                SqlTableFiles.CloseWorkAreasForPath(dbcPath)
                IF Used(tableAlias)
                    DbCloseArea(tableAlias)
                ENDIF
                DropTableFiles(dbcPath, trimmed, lRecycle)
                RETURN TRUE
            ENDIF

            LOCAL freePath := "" AS STRING
            VAR openRdd := SqlWorkarea.TryGetRdd(tableAlias)
            IF openRdd != NULL
                LOCAL isTempObj := openRdd:Info(DBI_ISTEMPORARY, NULL) AS OBJECT
                IF isTempObj IS LOGIC VAR isTemp .AND. isTemp
                    THROW Error{"Cannot DROP TABLE on a temporary cursor: " + sTable}
                ENDIF
                freePath := (STRING)openRdd:Info(DBI_FULLPATH, NULL)
            ENDIF
            IF String.IsNullOrEmpty(freePath)
                freePath := SqlTableFiles.ResolveTablePath(trimmed)
            ENDIF
            IF !File.Exists(freePath)
                THROW Error{"Could not drop table: " + sTable}
            ENDIF
            SqlDatabaseAdapter.ThrowIfTargetInTransaction("DROP TABLE", NULL_OBJECT, freePath, tableAlias)
            SqlTableFiles.CloseWorkAreasForPath(freePath)
            DropTableFiles(freePath, NULL, FALSE)
            RETURN TRUE
        FINALLY
            areaScope:Restore()
        END TRY

    // Keep the entire file set reserved until catalog removal and deletion finish.
    PRIVATE STATIC METHOD DropTableFiles(dbfPath AS STRING, linkedName AS STRING, recycle AS LOGIC) AS VOID
        TRY
            USING VAR dbf := ReserveDropFile(dbfPath)
            USING VAR memo := ReserveDropFile(Path.ChangeExtension(dbfPath, ".fpt"))
            USING VAR index := ReserveDropFile(Path.ChangeExtension(dbfPath, ".cdx"))
            IF linkedName == NULL
                SqlTableFiles.DeleteTableFiles(dbfPath)
            ELSEIF !DbcManager.RemoveTable(linkedName, TRUE, recycle)
                THROW Error{"Could not drop table: " + linkedName}
            ENDIF
        CATCH failure AS IOException WHEN _AND(failure:HResult, 65535) == 32
            THROW CreateKeyError(1705u, "File access is denied: " + dbfPath)
        END TRY
        RETURN

    PRIVATE STATIC METHOD ReserveDropFile(fileName AS STRING) AS FileStream
        IF !File.Exists(fileName)
            RETURN NULL
        ENDIF
        RETURN FileStream{fileName, FileMode.Open, FileAccess.Read, FileShare.Delete}

END CLASS

END NAMESPACE
