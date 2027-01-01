//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlDuplicateReader
    INTERNAL STATIC METHOD Open(tableName AS STRING, baseRdd AS IRdd, cloneAlias AS STRING, ;
        snapshot AS LOGIC, allowReaders AS LOGIC, sequential AS LOGIC, includeEdits := FALSE AS LOGIC) AS VOID
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            IF baseRdd != NULL
                IF !sequential .AND. allowReaders .AND. !snapshot .AND. baseRdd IS Workarea VAR cursor .AND. SqlCursor.GetStorage(cursor) != NULL .AND. ;
                   SqlCursor.TryOpenCursorReader(cursor, cloneAlias)
                    RETURN
                ENDIF
                VAR cloneRdd := TryReopen(tableName, baseRdd, cloneAlias, !sequential .AND. !snapshot)
                VAR copyRows := cloneRdd == NULL
                IF copyRows
                    SqlWorkarea.SelectAreaFast(baseRdd:Area)
                    VAR codePage := IIF(includeEdits, Convert.ToInt32(baseRdd:Info(DBI_CODEPAGE, NULL)), -1)
                    cloneRdd := SqlCursor.CreateTemporaryCursor(SqlSchemaReader.Read(baseRdd, TRUE), TRUE, cloneAlias, codePage)
                ENDIF
                VAR clone := SqlOwnedCursor{cloneRdd}
                TRY
                    SqlCursorSchema.CopyFieldNames(baseRdd, cloneRdd)
                    IF sequential
                        SqlSourceSnapshot.CopySequentialRows(baseRdd, cloneRdd)
                    ELSEIF includeEdits .AND. baseRdd IS IVfpBufferAccess VAR buffer
                        IF !buffer:CopyBufferSnapshot(cloneRdd, { => SqlSourceSnapshot.CopySnapshotRows(baseRdd, cloneRdd, TRUE) })
                            SqlWorkarea.ThrowRddError("Copy buffered SQL source", tableName)
                        ENDIF
                    ELSEIF copyRows
                        SqlSourceSnapshot.CopySnapshotRows(baseRdd, cloneRdd, snapshot)
                    ENDIF
                CATCH failure AS Exception
                    clone:Close(failure)
                    THROW
                END TRY
                RETURN
            ENDIF

            IF !SqlCommandPolicy.CanOpen(TRUE)
                THROW Error{"SELECT source is not open: " + tableName}
            ENDIF
            VAR sourceDriver := SqlDatabaseAdapter.SourceDriver(tableName, SqlRddCapabilities.None)
            SqlDatabaseAdapter.ResolveSourceSpec(tableName, OUT VAR openPath, OUT VAR _)
            IF !SqlDatabaseAdapter.OpenArea(sourceDriver, openPath, cloneAlias, TRUE, TRUE) .OR. ;
               SqlWorkarea.TryGetRdd(cloneAlias) == NULL
                THROW Error{"Could not open table: " + tableName}
            ENDIF
        FINALLY
            areaScope:Restore()
        END TRY
        RETURN

    PRIVATE STATIC METHOD TryReopen(tableName AS STRING, baseRdd AS IRdd, cloneAlias AS STRING, allowed AS LOGIC) AS IRdd
        VAR reopen := allowed .AND. baseRdd:Shared .AND. ;
            SqlRddDrivers.Capabilities(baseRdd):HasFlag(SqlRddCapabilities.IndependentReaders)
        LOCAL cloneRdd := NULL AS IRdd
        VAR fullPath := IIF(reopen, baseRdd:Info(DBI_FULLPATH, NULL) ASTYPE STRING, NULL)
        IF !String.IsNullOrEmpty(fullPath)
            IF !baseRdd:Flush()
                SqlWorkarea.ThrowRddError("Flush SQL source", tableName)
            ENDIF
            TRY
                IF SqlDatabaseAdapter.OpenArea(baseRdd:Driver, fullPath, cloneAlias, TRUE, TRUE)
                    cloneRdd := SqlWorkarea.TryGetRdd(cloneAlias)
                ENDIF
            CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
                cloneRdd := NULL
            END TRY
        ENDIF
        RETURN cloneRdd
END CLASS

END NAMESPACE
