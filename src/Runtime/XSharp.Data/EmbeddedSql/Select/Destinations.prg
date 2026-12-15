//
// Copyright (c) XSharp B.V.  All Rights Reserved.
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
    PRIVATE STATIC METHOD ValidateSelectTableBuffering(query AS FoxSelectContext) AS VOID
        IF query == NULL .OR. query:SourceBufferingExpressions == NULL .OR. query:SourceBufferingExpressions:Count == 0
            RETURN
        ENDIF
        VAR emptyContext := SqlExpressionEvaluationContext{NULL}
        FOREACH VAR bufferingExpr IN query:SourceBufferingExpressions
            IF bufferingExpr == NULL
                LOOP
            ENDIF
            IF SqlExpressionAnalysis.Analyze(bufferingExpr):ContainsSubquery
                THROW Error{"WITH (BUFFERING = ...) expression cannot contain subqueries"}
            ENDIF
            VAR aggregates := List<SqlAggregateExpressionContext>{}
            CollectAggregates(bufferingExpr, aggregates)
            IF aggregates:Count > 0
                THROW Error{"WITH (BUFFERING = ...) expression cannot contain aggregate functions"}
            ENDIF
            VAR plan := SqlExpressionExecutor.CompileValue(bufferingExpr, emptyContext)
            VAR value := plan:Value()
            IF IsNil(value) .OR. value:IsNull .OR. UsualType(value) != __UsualType.Logic
                THROW Error{"WITH (BUFFERING = ...) requires a logical expression"}
            ENDIF
            IF (LOGIC)value
                THROW Error{"WITH (BUFFERING = .T.) is not supported because table and row buffering are not implemented"}
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD SelectDestination(command AS STRING, area AS SqlWorkAreaScope, ;
        copyArray AS Action<STRING, STRING>) AS VOID
        VAR defaultDriver := IIF(SqlDatabaseAdapter.OpenSourcesOnly, RuntimeState.DefaultRDD, SqlDatabaseAdapter.VfpDriver)
        VAR context := ParseSqlSelect(command)
        IF !String.IsNullOrEmpty(context:TargetArray)
            ExecuteSelectIntoTemporaryCursor(context, "SQLARRAY", ;
                "SELECT INTO ARRAY did not produce a result cursor", TRUE, area, ;
                { cursorAlias => copyArray(cursorAlias, context:TargetArray) })
        ELSEIF !String.IsNullOrEmpty(context:TargetTable)
            IF SqlDatabaseAdapter.OpenSourcesOnly .AND. (!String.IsNullOrEmpty(context:TargetDatabase) .OR. ;
                !String.IsNullOrEmpty(context:TargetTableLongName))
                THROW Error{"SELECT INTO TABLE requires a free table"}
            ENDIF
            VAR driver := SqlTableDriver.Resolve(defaultDriver)
            LOCAL longNames := IIF(!String.IsNullOrEmpty(context:TargetDatabase), List<STRING>{}, NULL) AS List<STRING>
            ExecuteSelectIntoTemporaryCursor(context, "SQLTABLE", ;
                "SELECT INTO TABLE did not produce a result cursor", FALSE, area, ;
                { cursorAlias => CopySelectCursorToTable(cursorAlias, context, longNames, driver) }, longNames)
        ELSE
            SelectCursor(context)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD ExecuteSelectIntoTemporaryCursor(selectCtx AS FoxSelectContext, ;
        aliasPrefix AS STRING, missingCursorError AS STRING, restoreWorkArea AS LOGIC, ;
        areaScope AS SqlWorkAreaScope, consumer AS Action<STRING>, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        LOCAL originalTargetCursor := selectCtx:TargetCursor AS STRING
        LOCAL tempCursor := SqlTemporaryNames.NewAlias(aliasPrefix) AS STRING
        VAR sourceCursor := SqlOwnedCursor{}
        TRY
            selectCtx:TargetCursor := tempCursor
            SqlEngine.ExecuteSelect(selectCtx, NULL, FALSE, NULL, resolvedLongFieldNames)
            VAR cursorRdd := SqlWorkarea.TryGetRdd(tempCursor)
            IF cursorRdd == NULL
                THROW Error{missingCursorError}
            ENDIF
            sourceCursor := SqlOwnedCursor{cursorRdd}
            USING VAR checkedReads := DbStatementReads.BeginCheckedReads()
            consumer(tempCursor)
        FINALLY
            selectCtx:TargetCursor := originalTargetCursor
            TRY
                sourceCursor:Close()
            FINALLY
                IF restoreWorkArea
                    areaScope:Restore()
                ENDIF
            END TRY
        END TRY
        RETURN

    INTERNAL STATIC METHOD CopySelectCursorToArray(cursorName AS STRING, arrayName AS STRING) AS VOID
        VAR rdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO ARRAY cursor")
        VAR count := (INT)rdd:RecCount
        VAR columns := rdd:FieldCount
        VAR found := XSharp.MemVar.TryGet(arrayName, OUT VAR current)
        IF found .AND. !IsArray(current) .AND. !IsNil(current)
            THROW Error{"Expected an array: " + arrayName}
        ENDIF
        IF count == 0
            SetSqlTally(0)
            RETURN
        ENDIF
        IF (INT64)count * columns > Int32.MaxValue
            THROW Error{"SELECT result exceeds array capacity"}
        ENDIF
        VAR result := ARRAY{(DWORD)count, TRUE}
        SqlWorkarea.GoTopChecked(rdd)
        FOR LOCAL row := 1 AS INT TO count
            IF columns == 1
                result[row] := SqlValue.FromField(rdd:GetValue(1))
            ELSE
                VAR values := ARRAY{(DWORD)columns, TRUE}
                FOR LOCAL col := 1 AS INT TO columns
                    values[col] := SqlValue.FromField(rdd:GetValue(col))
                NEXT
                result[row] := values
            ENDIF
            IF row < count
                SqlWorkarea.SkipChecked(rdd, 1)
            ENDIF
        NEXT

        // Publish only after all reads succeeded. Keep references to existing arrays valid.
        IF found .AND. current IS ARRAY VAR existing
            existing:CheckLock()
            existing:_internalList := result:_internalList
        ELSE
            XSharp.MemVar.Put(arrayName, result)
        ENDIF
        SetSqlTally(count)
        RETURN

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        CopySelectCursorToTable(cursorName, selectCtx, resolvedLongFieldNames, SqlTableDriver.Vfp)
        RETURN

    PRIVATE STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames AS List<STRING>, driver AS SqlTableDriver) AS VOID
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
            CheckNewTable(tablePath, openAlias)
            openAlias := SqlDatabaseAdapter.DestinationAlias(openAlias, tablePath)
            DbSchemaChange.CheckPending(tablePath)
            SqlDatabaseAdapter.ThrowIfTargetInTransaction("SELECT INTO TABLE", targetDbc, tablePath, openAlias)

            LOCAL existingDbcTable := IIF(targetDbc != NULL_OBJECT, targetDbc:FindTable(longTableName), NULL_OBJECT) AS DbcTable
            IF SqlDatabaseAdapter.OpenSourcesOnly .OR. SetSafety()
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
            VAR fieldList := SqlEngine.ReadSqlSchema(cursorRdd)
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
            VAR columns := driver:PrepareFields(fieldList, TRUE)
            swap := SqlTableFileSwap{tablePath, driver:SwapMemoExtension, token, "_SQLSEL"}
            stageAlias := SqlTemporaryNames.NewAliasWithToken("SQLSEL", token)
            IF !SqlDatabaseAdapter.CreateTableFile(swap:NewFile, columns, driver, TRUE, stageAlias)
                THROW Error{"Could not stage SELECT INTO TABLE target: " + tablePath}
            ENDIF

            VAR targetRdd := SqlWorkarea.GetRddRequired(stageAlias, "SELECT INTO TABLE stage")
            VAR columnTypes := SqlEngine.BuildColumnFieldTypes(fieldList)
            LOCAL rowValues := USUAL[]{colCount} AS USUAL[]
            SqlWorkarea.GoTopChecked(cursorRdd)
            FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                FOR LOCAL columnIndex := 1 AS INT TO colCount
                    rowValues[columnIndex] := SqlValue.FromField(cursorRdd:GetValue(columnIndex))
                NEXT
                SqlEngine.AppendSelectResult(targetRdd, columnTypes, rowValues)
                IF rowIndex < rowCount
                    SqlWorkarea.SkipChecked(cursorRdd, 1)
                ENDIF
            NEXT

            IF !targetRdd:Flush()
                THROW Error{"Could not flush SELECT INTO TABLE stage: " + tablePath}
            ENDIF
            IF !RuntimeState.Workareas:CloseArea(targetRdd:Area)
                THROW Error{"Could not close the staged SELECT destination"}
            ENDIF
            IF !SqlDatabaseAdapter.OpenSourcesOnly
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
            swap:Prepare(targetDbc, alternatePath)
            CheckNewTable(tablePath, openAlias)
            swap:InstallStagedFiles()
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
            TRY
                RecoverTableMutation("SELECT INTO TABLE", failure, swap, stageAlias, openAlias, ;
                    targetOpening, NULL, areaScope, closedAreas)
            FINALLY
                IF openedTargetDbc .AND. targetDbc != NULL_OBJECT .AND. !DbTransactionManager.DecisionPending
                    XSharp.RDD.DbcManager.Close(targetDbc:Name)
                ENDIF
            END TRY
            THROW
        FINALLY
            IF swap != NULL .AND. !swap:Durable .AND. !DbTransactionManager.DecisionPending .AND. !DbTransactionManager.CleanupPending
                SqlTableFiles.CloseAndDeleteCursor(stageAlias, swap:NewFile)
            ENDIF
            IF switchedDbc .OR. openedTargetDbc
                XSharp.RDD.DbcManager.Activate(previousDbc)
            ENDIF
        END TRY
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
                    SqlDatabaseAdapter.ClearBacklink(alternate)
                CATCH failure AS Exception
                    TRY
                        SqlDatabaseAdapter.WriteRelativeBacklink(alternate, previousLink)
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
