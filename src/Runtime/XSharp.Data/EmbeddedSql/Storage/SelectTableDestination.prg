//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL SEALED CLASS SqlSelectTableDestination
    PRIVATE driver AS SqlTableDriver
    PRIVATE tablePath AS STRING
    PRIVATE longTableName AS STRING
    PRIVATE openAlias AS STRING
    PRIVATE alternatePath := "" AS STRING
    PRIVATE previousDbc AS DbcDatabase
    PRIVATE targetDbc AS DbcDatabase
    PRIVATE existingDbcTable AS DbcTable
    PRIVATE openedTargetDbc AS LOGIC
    PRIVATE switchedDbc AS LOGIC

    INTERNAL CONSTRUCTOR(name AS STRING, tableDriver AS SqlTableDriver)
        SELF:driver := tableDriver
        SELF:tablePath := Path.GetFullPath(SqlTableFiles.ResolveTablePath(name))
        SELF:previousDbc := DbcManager.ActiveDatabase
        SELF:longTableName := Path.GetFileNameWithoutExtension(tablePath)
        SELF:openAlias := longTableName
        RETURN

    INTERNAL METHOD Publish(cursorName AS STRING, selectCtx AS FoxSelectContext, resolvedLongFieldNames AS List<STRING>) AS VOID
        VAR publication := SqlTablePublication{}
        LOCAL statementFailure := NULL AS Exception
        TRY
            SELF:Resolve(selectCtx)
            VAR cursorRdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO TABLE cursor")
            SqlWorkarea.SelectAreaFast(cursorRdd:Area)
            VAR fieldList := SqlSchemaReader.Read(cursorRdd)
            LOCAL rowCount := (LONG)cursorRdd:RecCount AS LONG
            VAR longFieldNames := SELF:CatalogFieldNames(cursorRdd, fieldList:Length, resolvedLongFieldNames)
            VAR columns := driver:PrepareFields(fieldList)
            publication:Stage(tablePath, driver:SwapMemoExtension, "SQLSEL")
            VAR targetRdd := SqlTableStage.CreateFile(publication, columns, driver, "SELECT INTO TABLE stage")
            IF targetRdd == NULL
                THROW Error{"Could not stage SELECT INTO TABLE target: " + tablePath}
            ENDIF
            SqlTableStage.CopyTableRows(cursorRdd, targetRdd, fieldList)
            SqlTableFiles.CloseOwned(targetRdd)
            publication:SuspendDestinations(openAlias, alternatePath)
            publication:Install(targetDbc, openAlias, alternatePath)
            SELF:OpenDestination(longFieldNames)
            publication:Commit(openAlias)
            SqlEngine.SetSqlTally(rowCount)
        CATCH failure AS Exception
            statementFailure := failure
            TRY
                publication:Recover("SELECT INTO TABLE", failure, openAlias)
            CATCH recovery AS Exception
                statementFailure := recovery
                THROW
            END TRY
            THROW
        FINALLY
            SELF:RestoreCatalog(statementFailure)
        END TRY
        RETURN

    PRIVATE METHOD Resolve(selectCtx AS FoxSelectContext) AS VOID
        IF !String.IsNullOrEmpty(selectCtx:TargetDatabase)
            targetDbc := SqlDatabaseAdapter.ResolveDatabaseOrOpen(selectCtx:TargetDatabase, OUT openedTargetDbc)
            IF !String.IsNullOrEmpty(selectCtx:TargetTableLongName)
                longTableName := AllTrim(selectCtx:TargetTableLongName)
                openAlias := longTableName
            ENDIF
        ENDIF
        SqlTableMutation.CheckNewTable(tablePath, openAlias, driver:SwapMemoExtension)
        openAlias := SqlDatabaseAdapter.DestinationAlias(openAlias, tablePath)
        DbSchemaChange.CheckPending(tablePath)
        SqlTableCatalog.ThrowIfTargetInTransaction("SELECT INTO TABLE", targetDbc, tablePath, openAlias)

        SELF:existingDbcTable := IIF(targetDbc != NULL, targetDbc:FindTable(longTableName), NULL)
        IF SqlCommandPolicy.ProtectDestination
            IF File.Exists(tablePath)
                THROW Error{"File exists: " + tablePath}
            ENDIF
            IF existingDbcTable != NULL
                THROW Error{"Table '" + longTableName + "' already exists in database " + targetDbc:Name}
            ENDIF
        ENDIF

        IF existingDbcTable != NULL
            VAR registeredPath := DbcManager.ResolveTablePath(targetDbc, existingDbcTable, longTableName)
            IF !String.Equals(registeredPath, Path.GetFullPath(tablePath), StringComparison.OrdinalIgnoreCase)
                alternatePath := registeredPath
            ENDIF
        ENDIF
        DbTableFileSwap.CheckRegistration(tablePath, existingDbcTable)
        RETURN

    PRIVATE METHOD CatalogFieldNames(cursorRdd AS IRdd, colCount AS INT, resolvedLongFieldNames AS List<STRING>) AS List<STRING>
        IF targetDbc == NULL
            RETURN NULL
        ENDIF
        IF resolvedLongFieldNames != NULL .AND. resolvedLongFieldNames:Count == colCount
            RETURN resolvedLongFieldNames
        ENDIF
        VAR longFieldNames := List<STRING>{colCount}
        FOR LOCAL columnIndex := 1 AS INT TO colCount
            VAR fieldInfo := cursorRdd:GetField(columnIndex)
            LOCAL longFieldName := IIF(fieldInfo != NULL .AND. !String.IsNullOrEmpty(fieldInfo:Alias), ;
                fieldInfo:Alias, cursorRdd:FieldName(columnIndex)) AS STRING
            longFieldNames:Add(longFieldName)
        NEXT
        RETURN longFieldNames

    PRIVATE METHOD OpenDestination(longFieldNames AS List<STRING>) AS VOID
        IF targetDbc != NULL
            DbcManager.Activate(targetDbc)
            switchedDbc := TRUE
            DbcManager.ReplaceTableRegistration(targetDbc, existingDbcTable, tablePath, longTableName, longFieldNames, ;
                { => SELF:OpenTable() })
        ELSE
            SELF:OpenTable()
        ENDIF
        RETURN

    PRIVATE METHOD RestoreCatalog(statementFailure AS Exception) AS VOID
        LOCAL failures := NULL AS List<Exception>
        IF statementFailure != NULL .AND. openedTargetDbc .AND. targetDbc != NULL .AND. !DbTransactionManager.DecisionPending
            TRY
                IF !DbcManager.Close(targetDbc:Name)
                    SqlWorkarea.ThrowRddError("Close SELECT INTO TABLE database", targetDbc:Name)
                ENDIF
            CATCH cleanup AS Exception
                SqlCleanup.RecordFailure(REF failures, cleanup)
            END TRY
        ENDIF
        IF switchedDbc .OR. openedTargetDbc
            TRY
                DbcManager.Activate(previousDbc)
            CATCH cleanup AS Exception
                SqlCleanup.RecordFailure(REF failures, cleanup)
            END TRY
        ENDIF
        SqlCleanup.ThrowFailures(failures, statementFailure, TRUE)
        RETURN

    PRIVATE METHOD OpenTable() AS VOID
        IF !DbUseArea(TRUE, driver:Name, tablePath, openAlias, TRUE, FALSE)
            THROW Error{"Could not reopen SELECT INTO TABLE target: " + openAlias}
        ENDIF
        VAR result := SqlWorkarea.GetRddRequired(openAlias, "SELECT INTO TABLE destination")
        IF !result:GoTop()
            THROW Error{"Could not position SELECT INTO TABLE target: " + openAlias}
        ENDIF
        IF !String.IsNullOrEmpty(alternatePath) .AND. File.Exists(alternatePath)
            VAR alternateAlias := SqlTemporaryNames.NewAlias("SQLOLD")
            VAR scope := SqlWorkAreaScope.Capture()
            TRY
                IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, alternatePath, alternateAlias, FALSE, FALSE)
                    THROW Error{"Could not detach the previous SELECT destination: " + alternatePath}
                ENDIF
                VAR alternate := SqlWorkarea.GetRddRequired(alternateAlias, "previous SELECT destination")
                IF !(alternate IS IDbCatalogLink VAR linked)
                    THROW Error{"Could not detach the previous SELECT destination: " + alternatePath}
                ENDIF
                VAR previousLink := linked:CatalogName
                TRY
                    SqlTableCatalog.ClearBacklink(alternate)
                CATCH failure AS Exception
                    TRY
                        SqlTableCatalog.WriteRelativeBacklink(alternate, previousLink)
                    CATCH recovery AS Exception
                        THROW AggregateException{failure, recovery}
                    END TRY
                    THROW
                END TRY
            FINALLY
                TRY
                    SqlTableMutation.CloseMutationArea(alternateAlias, alternatePath)
                FINALLY
                    scope:Restore()
                END TRY
            END TRY
        ENDIF
        RETURN
END CLASS

END NAMESPACE
