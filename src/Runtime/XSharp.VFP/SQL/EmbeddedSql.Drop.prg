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
PARTIAL STATIC CLASS FoxEmbeddedSQL
    INTERNAL STATIC METHOD DropTable(sTable AS STRING, lRecycle AS LOGIC) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL trimmed := AllTrim(sTable) AS STRING
        TRY
            IF String.IsNullOrEmpty(trimmed)
                THROW Error{"DROP TABLE requires a table name"}
            ENDIF
            LOCAL tableAlias := Path.GetFileNameWithoutExtension(trimmed) AS STRING
            VAR activeDbc := XSharp.RDD.DbcManager.ActiveDatabase
            LOCAL dbcTable := IIF(activeDbc != NULL_OBJECT, activeDbc:FindTable(trimmed), NULL_OBJECT) AS XSharp.RDD.DbcTable
            IF dbcTable != NULL_OBJECT
                DbTransactionManager.ThrowIfInTransaction("DROP TABLE")
                VAR child := activeDbc:FindReferencingTable(dbcTable)
                IF child != NULL
                    THROW CreateKeyError(1577u, "Table " + dbcTable:ObjectName + " is referenced in a relation.")
                ENDIF
                LOCAL dbcPath := SqlTableFiles.ResolveDbcTablePath(activeDbc, dbcTable, trimmed) AS STRING
                SqlTableFiles.CloseWorkAreasForPath(dbcPath)
                IF Used(tableAlias)
                    DbCloseArea(tableAlias)
                ENDIF
                IF !XSharp.RDD.DbcManager.RemoveTable(trimmed, TRUE, lRecycle)
                    THROW Error{"Could not drop table: " + sTable}
                ENDIF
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
            IF (openRdd != NULL .AND. DbTransactionManager.IsRddTransactable(openRdd)) .OR. ;
               DbTransactionManager.IsPathTransactable(freePath)
                DbTransactionManager.ThrowIfInTransaction("DROP TABLE")
            ENDIF
            SqlTableFiles.CloseWorkAreasForPath(freePath)
            SqlTableFiles.DeleteTableFiles(freePath)
            RETURN TRUE
        FINALLY
            areaScope:Restore()
        END TRY

END CLASS
