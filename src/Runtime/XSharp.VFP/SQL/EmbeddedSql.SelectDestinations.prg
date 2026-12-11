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

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL
    STATIC METHOD CopySelectCursorToArray(cursorName AS STRING, arrayName AS STRING) AS VOID
        VAR cursorRdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO ARRAY cursor")

        LOCAL rowCount := (LONG)cursorRdd:RecCount AS LONG
        LOCAL columnCount := (LONG)cursorRdd:FieldCount AS LONG
        LOCAL targetExists := XSharp.MemVar.TryGet(arrayName, OUT VAR currentValue) AS LOGIC

        IF targetExists .AND. !IsArray(currentValue)
            THROW Error{__VfpStr(VFPErrors.VFP_VARIABLE_NOT_ARRAY, arrayName)}
        ENDIF

        SetSqlTally(rowCount)

        // VFP leaves both undefined targets and existing arrays untouched when
        // the SELECT produces no rows.
        IF rowCount <= 0
            RETURN
        ENDIF

        LOCAL targetArray AS __FoxArray
        IF targetExists
            targetArray := __FoxRedim(currentValue, (DWORD)rowCount, (DWORD)columnCount)
        ELSE
            targetArray := __FoxArray{(DWORD)rowCount, (DWORD)columnCount}
        ENDIF

        cursorRdd:GoTop()
        FOR LOCAL rowIndex := 1 AS LONG TO rowCount
            FOR LOCAL columnIndex := 1 AS LONG TO columnCount
                targetArray[rowIndex, columnIndex] := USUAL{cursorRdd:GetValue(columnIndex)}
            NEXT
            IF rowIndex < rowCount
                cursorRdd:Skip(1)
            ENDIF
        NEXT

        XSharp.MemVar.Put(arrayName, targetArray)
        RETURN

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

    PRIVATE STATIC METHOD ResolveSelectTargetDatabase(databaseSpec AS STRING, openedDatabase OUT LOGIC) AS XSharp.RDD.DbcDatabase
        openedDatabase := FALSE
        LOCAL trimmed := AllTrim(databaseSpec) AS STRING
        IF String.IsNullOrEmpty(trimmed)
            THROW Error{"INTO TABLE DATABASE requires a database name"}
        ENDIF
        LOCAL dbAlias := Path.GetFileNameWithoutExtension(trimmed) AS STRING
        LOCAL dbPath := SqlTableFiles.ResolveDatabasePath(trimmed) AS STRING
        LOCAL targetDbc := XSharp.RDD.DbcManager.FindDatabaseByName(dbAlias) AS XSharp.RDD.DbcDatabase
        IF targetDbc == NULL_OBJECT
            targetDbc := XSharp.RDD.DbcManager.FindDatabase(dbPath)
        ENDIF
        IF targetDbc == NULL_OBJECT
            IF !File.Exists(dbPath)
                THROW Error{"Database not found: " + databaseSpec}
            ENDIF
            IF !XSharp.RDD.DbcManager.Open(dbPath, TRUE, FALSE, FALSE)
                THROW Error{"Could not open database: " + databaseSpec}
            ENDIF
            openedDatabase := TRUE
            targetDbc := XSharp.RDD.DbcManager.FindDatabase(dbPath)
            IF targetDbc == NULL_OBJECT
                targetDbc := XSharp.RDD.DbcManager.FindDatabaseByName(dbAlias)
            ENDIF
            IF targetDbc == NULL_OBJECT
                THROW Error{"Could not locate opened database: " + databaseSpec}
            ENDIF
        ENDIF
        RETURN targetDbc

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, targetTable AS STRING) AS VOID
        VAR ctx := FoxSelectContext{}
        ctx:TargetTable := targetTable
        CopySelectCursorToTable(cursorName, ctx, NULL)
        RETURN

    STATIC METHOD CopySelectCursorToTable(cursorName AS STRING, selectCtx AS FoxSelectContext, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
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
        VAR closedAreas := List<Tuple<DWORD,STRING,STRING,DWORD,LOGIC,LOGIC,STRING>>{}
        LOCAL succeeded := FALSE AS LOGIC
        LOCAL longTableName := Path.GetFileNameWithoutExtension(tablePath) AS STRING
        LOCAL openAlias := longTableName AS STRING

        TRY
            IF hasTargetDatabase
                targetDbc := ResolveSelectTargetDatabase(selectCtx:TargetDatabase, OUT openedTargetDbc)
                IF !String.IsNullOrEmpty(selectCtx:TargetTableLongName)
                    longTableName := AllTrim(selectCtx:TargetTableLongName)
                    openAlias := longTableName
                ENDIF
            ENDIF

            LOCAL existingDbcTable := IIF(targetDbc != NULL_OBJECT, targetDbc:FindTable(longTableName), NULL_OBJECT) AS XSharp.RDD.DbcTable
            IF SetSafety()
                IF File.Exists(tablePath)
                    THROW Error{"File exists: " + tablePath}
                ENDIF
                IF existingDbcTable != NULL_OBJECT
                    THROW Error{"Table '" + longTableName + "' already exists in database " + targetDbc:Name}
                ENDIF
            ENDIF

            IF existingDbcTable != NULL_OBJECT
                VAR registeredPath := Path.GetFullPath(SqlTableFiles.ResolveDbcTablePath(targetDbc, existingDbcTable, longTableName))
                IF !String.Equals(registeredPath, Path.GetFullPath(tablePath), StringComparison.OrdinalIgnoreCase)
                    alternatePath := registeredPath
                ENDIF
            ENDIF
            IF targetDbc != NULL_OBJECT
                FOREACH VAR registered IN targetDbc:Tables
                    IF registered != existingDbcTable
                        VAR registeredPath := SqlTableFiles.ResolveDbcTablePath(targetDbc, registered, registered:ObjectName)
                        IF String.Equals(Path.GetFullPath(registeredPath), Path.GetFullPath(tablePath), StringComparison.OrdinalIgnoreCase)
                            THROW Error{"SELECT destination belongs to another database table: " + registered:ObjectName}
                        ENDIF
                    ENDIF
                NEXT
            ENDIF

            VAR cursorRdd := SqlWorkarea.GetRddRequired(cursorName, "SELECT INTO TABLE cursor")
            SqlWorkarea.SelectAreaFast(cursorRdd:Area)
            VAR fieldList := ReadSqlSchema(cursorRdd)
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
            swap := SqlTableFileSwap{tablePath, ".FPT", token, "_SQLSEL"}
            stageAlias := SqlTemporaryNames.NewAliasWithToken("SQLSEL", token)
            IF !DbCreate(swap:NewFile, ToLegacySchema(fieldList), "DBFVFP", TRUE, stageAlias)
                THROW Error{"Could not stage SELECT INTO TABLE target: " + tablePath}
            ENDIF

            VAR targetRdd := SqlWorkarea.GetRddRequired(stageAlias, "SELECT INTO TABLE stage")
            VAR columnTypes := BuildColumnFieldTypes(fieldList)
            LOCAL rowValues := USUAL[]{colCount} AS USUAL[]
            cursorRdd:GoTop()
            FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                FOR LOCAL columnIndex := 1 AS INT TO colCount
                    rowValues[columnIndex] := USUAL{cursorRdd:GetValue(columnIndex)}
                NEXT
                AppendSelectResult(targetRdd, columnTypes, rowValues)
                IF rowIndex < rowCount
                    cursorRdd:Skip(1)
                ENDIF
            NEXT

            IF !targetRdd:Flush()
                THROW Error{"Could not flush SELECT INTO TABLE stage: " + tablePath}
            ENDIF
            IF !RuntimeState.Workareas:CloseArea(targetRdd:Area)
                THROW Error{"Could not close the staged SELECT destination"}
            ENDIF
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
                closedAreas:Add(Tuple.Create(area, rdd:Alias, path, rdd:RecNo, rdd:Shared, (LOGIC)rdd:Info(DBI_READONLY, NULL), rdd:Driver))
                IF !RuntimeState.Workareas:CloseArea(area)
                    THROW Error{"Could not close a SELECT destination work area: " + rdd:Alias}
                ENDIF
            NEXT
            swap:InstallStagedFiles()
            targetOpening := TRUE
            IF targetDbc != NULL_OBJECT
                XSharp.RDD.DbcManager.Activate(targetDbc)
                switchedDbc := TRUE
                XSharp.RDD.DbcManager.ReplaceTableRegistration(targetDbc, existingDbcTable, tablePath, longTableName, longFieldNames, ;
                    { => OpenSelectTableDestination(tablePath, openAlias, alternatePath) })
            ELSE
                OpenSelectTableDestination(tablePath, openAlias, "")
            ENDIF
            swap:CommitBackups()
            SetSqlTally(rowCount)
            succeeded := TRUE
        CATCH failure AS Exception
            TRY
                IF targetOpening
                    VAR failedRdd := SqlWorkarea.TryGetRdd(openAlias)
                    IF failedRdd != NULL
                        RuntimeState.Workareas:CloseArea(failedRdd:Area)
                    ENDIF
                ENDIF
                swap?:Rollback()
                FOREACH VAR closed IN closedAreas
                    SqlWorkarea.SelectAreaFast(closed:Item1)
                    IF !DbUseArea(FALSE, closed:Item7, closed:Item3, closed:Item2, closed:Item5, closed:Item6)
                        THROW Error{"Could not restore SELECT destination work area: " + closed:Item2}
                    ENDIF
                    SqlWorkarea.GetRddRequired(closed:Item2, "restored SELECT destination"):GoTo(closed:Item4)
                NEXT
            CATCH recovery AS Exception
                THROW AggregateException{"SELECT INTO TABLE recovery failed", failure, recovery}
            FINALLY
                areaScope:Restore()
                IF openedTargetDbc .AND. targetDbc != NULL_OBJECT
                    XSharp.RDD.DbcManager.Close(targetDbc:Name)
                ENDIF
            END TRY
            THROW
        FINALLY
            IF swap != NULL
                SqlTableFiles.CloseAndDeleteCursor(stageAlias, swap:NewFile)
            ENDIF
            IF switchedDbc
                IF !succeeded .OR. previousDbc != NULL_OBJECT .OR. !openedTargetDbc
                    XSharp.RDD.DbcManager.Activate(previousDbc)
                ENDIF
            ELSEIF succeeded .AND. openedTargetDbc .AND. previousDbc == NULL_OBJECT
                XSharp.RDD.DbcManager.Activate(targetDbc)
            ENDIF
        END TRY
        RETURN

    PRIVATE STATIC METHOD OpenSelectTableDestination(tablePath AS STRING, openAlias AS STRING, alternatePath AS STRING) AS VOID
        IF !DbUseArea(TRUE, "DBFVFP", tablePath, openAlias, TRUE, FALSE)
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
                IF !DbUseArea(TRUE, "DBFVFP", alternatePath, alternateAlias, FALSE, FALSE)
                    THROW Error{"Could not detach the previous SELECT destination: " + alternatePath}
                ENDIF
                VAR alternate := SqlWorkarea.GetRddRequired(alternateAlias, "previous SELECT destination")
                IF !(alternate IS IVfpLinked VAR linked)
                    THROW Error{"Could not detach the previous SELECT destination: " + alternatePath}
                ENDIF
                VAR previousLink := linked:DbcName
                TRY
                    linked:WriteBacklink("")
                    IF !alternate:Flush()
                        THROW Error{"Could not flush the previous SELECT destination: " + alternatePath}
                    ENDIF
                CATCH
                    linked:WriteBacklink(previousLink)
                    alternate:Flush()
                    THROW
                END TRY
            FINALLY
                DbCloseArea(alternateAlias)
                scope:Restore()
            END TRY
        ENDIF
        RETURN

END CLASS

END NAMESPACE
