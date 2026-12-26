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

INTERNAL PARTIAL STATIC CLASS SqlEngine
    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        CopySelectCursorToTable(cursorName, selectCtx, resolvedLongFieldNames, SqlTableDriver.Vfp)
        RETURN

    PRIVATE STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames AS List<STRING>, driver AS SqlTableDriver) AS VOID
        IF driver:Factory != NULL
            VAR source := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO TABLE cursor")
            PublishCustomTable(driver, selectCtx:TargetTable, SqlCursorSchema.Read(source), source)
            SetSqlTally((LONG)source:RecCount)
            RETURN
        ENDIF
        LOCAL tablePath := Path.GetFullPath(SqlTableFiles.ResolveTablePath(selectCtx:TargetTable)) AS STRING
        LOCAL hasTargetDatabase := !String.IsNullOrEmpty(selectCtx:TargetDatabase) AS LOGIC
        LOCAL targetDbc := NULL_OBJECT AS XSharp.RDD.DbcDatabase
        LOCAL openedTargetDbc := FALSE AS LOGIC
        LOCAL previousDbc := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
        LOCAL switchedDbc := FALSE AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL swap := NULL AS SqlTableFileSwap
        LOCAL stageAlias := "" AS STRING
        LOCAL targetOpening := FALSE AS LOGIC
        LOCAL statementFailure := NULL AS Exception
        LOCAL alternatePath := "" AS STRING
        VAR closedAreas := List<System.Action>{}
        LOCAL longTableName := Path.GetFileNameWithoutExtension(tablePath) AS STRING
        LOCAL openAlias := longTableName AS STRING

        TRY
            IF hasTargetDatabase
                targetDbc := SqlDatabaseAdapter.ResolveDatabaseOrOpen(selectCtx:TargetDatabase, OUT openedTargetDbc)
                IF !String.IsNullOrEmpty(selectCtx:TargetTableLongName)
                    longTableName := AllTrim(selectCtx:TargetTableLongName)
                    openAlias := longTableName
                ENDIF
            ENDIF
            CheckNewTable(tablePath, openAlias, driver:SwapMemoExtension)
            openAlias := SqlDatabaseAdapter.DestinationAlias(openAlias, tablePath)
            DbSchemaChange.CheckPending(tablePath)
            SqlTableCatalog.ThrowIfTargetInTransaction("SELECT INTO TABLE", targetDbc, tablePath, openAlias)

            LOCAL existingDbcTable := IIF(targetDbc != NULL_OBJECT, targetDbc:FindTable(longTableName), NULL_OBJECT) AS DbcTable
            IF SqlCommandPolicy.ProtectDestination
                IF File.Exists(tablePath)
                    THROW Error{"File exists: " + tablePath}
                ENDIF
                IF existingDbcTable != NULL_OBJECT
                    THROW Error{"Table '" + longTableName + "' already exists in database " + targetDbc:Name}
                ENDIF
            ENDIF

            IF existingDbcTable != NULL_OBJECT
                VAR registeredPath := DbcManager.ResolveTablePath(targetDbc, existingDbcTable, longTableName)
                IF !String.Equals(registeredPath, Path.GetFullPath(tablePath), StringComparison.OrdinalIgnoreCase)
                    alternatePath := registeredPath
                ENDIF
            ENDIF
            DbTableFileSwap.CheckRegistration(tablePath, existingDbcTable)

            VAR cursorRdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO TABLE cursor")
            SqlWorkarea.SelectAreaFast(cursorRdd:Area)
            VAR fieldList := SqlCursorSchema.Read(cursorRdd)
            LOCAL rowCount := (LONG)cursorRdd:RecCount AS LONG
            LOCAL colCount := fieldList:Length AS INT

            LOCAL longFieldNames := NULL AS List<STRING>
            IF targetDbc != NULL_OBJECT
                IF resolvedLongFieldNames != NULL .AND. resolvedLongFieldNames:Count == colCount
                    longFieldNames := resolvedLongFieldNames
                ELSE
                    longFieldNames := List<STRING>{colCount}
                    FOR LOCAL columnIndex := 1 AS INT TO colCount
                        VAR fieldInfo := cursorRdd:GetField(columnIndex)
                        LOCAL longFieldName := IIF(fieldInfo != NULL .AND. !String.IsNullOrEmpty(fieldInfo:Alias), ;
                            fieldInfo:Alias, cursorRdd:FieldName(columnIndex)) AS STRING
                        longFieldNames:Add(longFieldName)
                    NEXT
                ENDIF
            ENDIF

            VAR token := SqlTemporaryNames.NewToken()
            VAR columns := driver:PrepareFields(fieldList)
            swap := SqlTableFileSwap{tablePath, driver:SwapMemoExtension, token, "_SQLSEL"}
            stageAlias := SqlTemporaryNames.NewAliasWithToken("SQLSEL", token)
            IF !SqlTableFiles.CreateTableFile(swap:NewFile, columns, driver, TRUE, stageAlias)
                THROW Error{"Could not stage SELECT INTO TABLE target: " + tablePath}
            ENDIF

            VAR targetRdd := SqlWorkarea.GetRddRequired(stageAlias, "SELECT INTO TABLE stage")
            driver:CheckStagedMemo(targetRdd, swap:NewFile)
            CopyTableRows(cursorRdd, targetRdd, fieldList)
            SqlTableFiles.CloseOwned(targetRdd)
            IF !SqlCommandPolicy.RequiresFreeTables
                FOR LOCAL area := 1u AS DWORD TO Workareas.MaxWorkareas
                    VAR rdd := RuntimeState.Workareas:GetRDD(area)
                    IF rdd == NULL
                        LOOP
                    ENDIF
                    VAR path := (STRING)rdd:Info(DBI_FULLPATH, NULL)
                    IF !String.Equals(rdd:Alias, openAlias, StringComparison.OrdinalIgnoreCase) .AND. ;
                        !String.Equals(path, tablePath, StringComparison.OrdinalIgnoreCase) .AND. ;
                        (String.IsNullOrEmpty(alternatePath) .OR. !String.Equals(path, alternatePath, StringComparison.OrdinalIgnoreCase))
                        LOOP
                    ENDIF
                    SuspendTrackedArea(rdd, closedAreas)
                NEXT
            ENDIF
            InstallNewTable(swap, targetDbc, tablePath, openAlias, alternatePath)
            targetOpening := TRUE
            IF targetDbc != NULL_OBJECT
                XSharp.RDD.DbcManager.Activate(targetDbc)
                switchedDbc := TRUE
                XSharp.RDD.DbcManager.ReplaceTableRegistration(targetDbc, existingDbcTable, tablePath, longTableName, longFieldNames, ;
                    { => OpenSelectTableDestination(tablePath, openAlias, alternatePath, driver) })
            ELSE
                OpenSelectTableDestination(tablePath, openAlias, "", driver)
            ENDIF
            swap:CommitBackups(SqlWorkarea.TryGetRdd(openAlias))
            SetSqlTally(rowCount)
        CATCH failure AS Exception
            statementFailure := failure
            TRY
                // Recovery owns stage cleanup, including retries and pending transaction checks.
                RecoverTableMutation("SELECT INTO TABLE", failure, swap, stageAlias, openAlias, ;
                    targetOpening, NULL, areaScope, closedAreas)
            CATCH recovery AS Exception
                statementFailure := recovery
                THROW
            END TRY
            THROW
        FINALLY
            LOCAL failures := NULL AS List<Exception>
            IF statementFailure != NULL .AND. openedTargetDbc .AND. targetDbc != NULL_OBJECT .AND. !DbTransactionManager.DecisionPending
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
        END TRY
        RETURN

    PRIVATE STATIC METHOD PublishCustomTable(driver AS SqlTableDriver, name AS STRING, fields AS SqlFieldDefinition[], source AS IRdd) AS VOID
        VAR aliasName := Path.GetFileNameWithoutExtension(name)
        IF String.IsNullOrEmpty(aliasName) .OR. Used(aliasName) .OR. name:Contains("!") .OR. DbSchemaChange.Enabled
            THROW Error{"Invalid or unavailable SQL destination: " + name}
        ENDIF
        VAR area := SqlWorkAreaScope.Capture()
        TRY
            USING VAR stage := driver:Factory:Invoke(name, aliasName, SqlFieldDefinition.ToRddFields(fields))
            VAR target := stage:Target
            IF target == NULL .OR. target:GetType() != RegisteredRDD.Find(driver:Name):RddType .OR. ;
                !Object.ReferenceEquals(target, SqlWorkarea.TryGetRdd(aliasName)) .OR. ;
                target:FieldCount != fields:Length .OR. target:RecCount != 0
                THROW Error{"Invalid SQL table stage: " + name}
            ENDIF
            SqlWorkarea.SelectAreaFast(target:Area)
            CopyTableRows(source, target, fields)
            SqlWorkarea.GoTopChecked(target)
            stage:Publish()
        CATCH
            area:Restore()
            THROW
        END TRY
        RETURN

    PRIVATE STATIC METHOD CopyTableRows(cursorRdd AS IRdd, targetRdd AS IRdd, fieldList AS SqlFieldDefinition[]) AS VOID
        IF cursorRdd != NULL
            VAR colCount := fieldList:Length
            VAR rowCount := (LONG)cursorRdd:RecCount
            LOCAL rowValues := USUAL[]{colCount} AS USUAL[]
            SqlWorkarea.GoTopChecked(cursorRdd)
            FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                FOR LOCAL columnIndex := 1 AS INT TO colCount
                    rowValues[columnIndex] := SqlValue.FromField(cursorRdd:GetValue(columnIndex))
                NEXT
                SqlCursor.AppendResult(targetRdd, fieldList, rowValues)
                IF rowIndex < rowCount
                    SqlWorkarea.SkipChecked(cursorRdd, 1)
                ENDIF
            NEXT
        ENDIF
        RuntimeState.LastRddError := NULL
        IF !targetRdd:Flush()
            SqlWorkarea.ThrowRddError("Flush SQL table stage", targetRdd:Alias)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD OpenSelectTableDestination(tablePath AS STRING, openAlias AS STRING, alternatePath AS STRING, ;
        driver AS SqlTableDriver) AS VOID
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
                    CloseMutationArea(alternateAlias, alternatePath)
                FINALLY
                    scope:Restore()
                END TRY
            END TRY
        ENDIF
        RETURN
END CLASS

END NAMESPACE
