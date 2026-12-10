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
[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlResolveName(nameSource AS STRING) AS STRING
    VAR parser := SQLParser.FromCommand(nameSource)
    IF !parser:ParseCommandName(OUT VAR name)
        THROW Error{"Invalid SQL name: " + nameSource + ". " + parser:Error}
    ENDIF
    RETURN name

FUNCTION __SqlResolveDbcInsertTarget(databaseName AS STRING, tableName AS STRING) AS STRING
    VAR database := XSharp.RDD.DbcManager.FindDatabaseByName(databaseName)
    IF database == NULL_OBJECT
        VAR databasePath := SqlTableFiles.ResolveDatabasePath(databaseName)
        IF !File.Exists(databasePath) .OR. !XSharp.RDD.DbcManager.Open(databasePath, TRUE, FALSE, FALSE)
            THROW Error{"INSERT target database is not open: " + databaseName}
        ENDIF
        database := XSharp.RDD.DbcManager.FindDatabase(databasePath)
    ENDIF
    IF database == NULL_OBJECT
        THROW Error{"Could not resolve INSERT target database: " + databaseName}
    ENDIF
    VAR dbcTable := database:FindTable(tableName)
    IF dbcTable == NULL_OBJECT
        THROW Error{"INSERT target table was not found in database " + databaseName + ": " + tableName}
    ENDIF
    VAR tablePath := SqlTableFiles.ResolveDbcTablePath(database, dbcTable, tableName)
    IF Used(tableName)
        VAR openRdd := SqlWorkarea.TryGetRdd(tableName)
        IF openRdd == NULL .OR. !String.Equals(Path.GetFullPath((STRING)openRdd:Info(DBI_FULLPATH, NULL)), ;
            Path.GetFullPath(tablePath), StringComparison.OrdinalIgnoreCase)
            THROW Error{"INSERT target alias is already in use: " + tableName}
        ENDIF
    ELSE
        DbUseArea(TRUE, "DBFVFP", tablePath, tableName, TRUE, FALSE)
        IF !Used(tableName)
            THROW Error{"Could not open INSERT target table: " + tableName}
        ENDIF
    ENDIF
    RETURN tableName

FUNCTION __SqlDropTable(sTable AS STRING, lRecycle := FALSE AS LOGIC) AS LOGIC
    RETURN FoxEmbeddedSQL.DropTable(sTable, lRecycle)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateView(sCommand AS STRING) AS LOGIC
    VfpTransactionManager.ThrowIfInTransaction("CREATE VIEW")
    VAR parser := SQLParser.FromCommand(sCommand)
    IF !parser:ParseCreateViewStatement(OUT VAR viewContext)
        THROW Error{"Invalid CREATE VIEW command: " + parser:Error + CRLF + sCommand}
    ENDIF
    IF viewContext:HasUnsupportedRemoteOptions
        THROW Error{"CREATE VIEW currently supports local views without REMOTE, CONNECTION, or SHARE options"}
    ENDIF
    VAR context := viewContext:SelectContext
    FoxEmbeddedSQL.ExpandDatabaseViews(context, HashSet<STRING>{StringComparer.OrdinalIgnoreCase})
    VAR fields := FoxEmbeddedSQL.ResolveCreateViewFieldNames(context)
    IF !XSharp.RDD.DbcManager.AddView(viewContext:Name, viewContext:SelectSql, fields)
        THROW Error{"Could not create view: " + viewContext:Name}
    ENDIF
    RETURN TRUE

FUNCTION __SqlDropView(sView AS STRING) AS LOGIC
    VfpTransactionManager.ThrowIfInTransaction("DROP VIEW")
    VAR areaScope := SqlWorkAreaScope.Capture()
    LOCAL viewAlias := AllTrim(sView) AS STRING
    TRY
        IF Used(viewAlias)
            DbCloseArea(viewAlias)
        ENDIF
        IF !XSharp.RDD.DbcManager.RemoveView(viewAlias)
            THROW Error{"Could not drop view: " + viewAlias}
        ENDIF
        RETURN TRUE
    FINALLY
        areaScope:Restore()
    END TRY

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlUpdate(sCommand AS STRING) AS LOGIC
    VAR parser := SQLParser.FromCommand(sCommand)
    IF !parser:ParseUpdateStatement(OUT VAR updateContext)
        THROW Error{"Could not parse UPDATE command: " + parser:Error}
    ENDIF
    RETURN FoxEmbeddedSQL.ExecuteUpdate(updateContext)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlDelete(sCommand AS STRING) AS LOGIC
    VAR parser := SQLParser.FromCommand(sCommand)
    IF !parser:ParseDeleteStatement(OUT VAR deleteContext)
        THROW Error{"Could not parse DELETE command: " + parser:Error}
    ENDIF
    RETURN FoxEmbeddedSQL.ExecuteDelete(deleteContext)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertMemVar(sTable AS STRING) AS LOGIC
    // FoxPro opens the table when needed and keeps it open.
    // FoxPro only writes memvars/locals that exist and uses optimistic type conversions.
    IF !FoxEmbeddedSQL.OpenArea(sTable)
        RETURN FALSE
    ENDIF
    VAR targetRdd := SqlWorkarea.GetRddRequired(sTable, "INSERT FROM MEMVAR target")
    FoxEmbeddedSQL.AppendInsertRow(targetRdd, { position => FoxEmbeddedSQL.TryGetInsertMemVar(targetRdd:GetField(position), OUT VAR _) }, { =>
        LOCAL nMax := targetRdd:FieldCount AS LONG
        FOR LOCAL nFld := 1 AS LONG TO nMax
            VAR fieldInfo := targetRdd:GetField(nFld)
            IF FoxEmbeddedSQL.TryGetInsertMemVar(fieldInfo, OUT VAR value)
                FoxEmbeddedSQL.WriteInsertFieldValue(targetRdd, nFld, fieldInfo, value, FALSE)
            ENDIF
        NEXT
    })
    FoxEmbeddedSQL.SetSqlTally(1)
    RETURN Used()


FUNCTION __SqlInsertFromObject(sTable AS STRING, oValues AS OBJECT) AS LOGIC
    // FoxPro opens the table when needed and keeps it open.
    // Enumerates properties from Empty, VFP subclasses, or .NET/X# objects and writes
    // matching fields using optimistic type conversions.
    IF oValues == NULL_OBJECT
        THROW Error{"INSERT FROM NAME requires a non-null object"}
    ENDIF
    IF !FoxEmbeddedSQL.OpenArea(sTable)
        RETURN FALSE
    ENDIF
    VAR targetRdd := SqlWorkarea.GetRddRequired(sTable, "INSERT FROM NAME target")
    LOCAL propertyNames := NULL AS List<STRING>
    LOCAL supplied AS System.Predicate<INT>
    IF oValues IS XSharp.VFP.Empty VAR eValue
        supplied := { position => eValue:Properties:Any({ prop => targetRdd:FieldIndex(prop:Name) == position }) }
    ELSE
        propertyNames := FoxEmbeddedSQL.CollectObjectPropertyNames(oValues)
        supplied := { position => propertyNames:Any({ name => targetRdd:FieldIndex(name) == position }) }
    ENDIF
    FoxEmbeddedSQL.AppendInsertRow(targetRdd, supplied, { =>
        IF oValues IS XSharp.VFP.Empty VAR emptyValue
            FOREACH VAR prop IN emptyValue:Properties
                VAR pos := targetRdd:FieldIndex(prop:Name)
                IF pos > 0
                    FoxEmbeddedSQL.WriteInsertFieldValue(targetRdd, pos, targetRdd:GetField(pos), prop:Value, FALSE)
                ENDIF
            NEXT
        ELSE
            FOREACH VAR propName IN propertyNames
                VAR pos := targetRdd:FieldIndex(propName)
                IF pos > 0
                    VAR propValue := IVarGet(oValues, propName)
                    FoxEmbeddedSQL.WriteInsertFieldValue(targetRdd, pos, targetRdd:GetField(pos), propValue, FALSE)
                ENDIF
            NEXT
        ENDIF
    })
    FoxEmbeddedSQL.SetSqlTally(1)
    RETURN Used()

FUNCTION __SqlInsertFromArray(sTable AS STRING, aValues AS ARRAY) AS LOGIC
    // FoxPro opens the table when needed and keeps it open.
    // Supports 1D arrays, multi-dimensional __FoxArray, and nested 2D arrays.
    IF aValues == NULL_ARRAY
        THROW Error{"INSERT FROM ARRAY requires a non-null array"}
    ENDIF
    IF !FoxEmbeddedSQL.OpenArea(sTable)
        RETURN FALSE
    ENDIF
    VAR targetRdd := SqlWorkarea.GetRddRequired(sTable, "INSERT FROM ARRAY target")
    LOCAL fieldCount := targetRdd:FieldCount AS LONG
    LOCAL insertedCount := 0 AS LONG

    IF aValues IS __FoxArray VAR foxArr .AND. foxArr:MultiDimensional
        LOCAL rowCount := foxArr:Rows AS LONG
        LOCAL colCount := Math.Min(fieldCount, foxArr:Columns) AS LONG
        FOR LOCAL row := 1 AS LONG TO rowCount
            FoxEmbeddedSQL.AppendInsertRow(targetRdd, { position => position <= colCount }, { =>
                FOR LOCAL col := 1 AS LONG TO colCount
                    FoxEmbeddedSQL.WriteInsertFieldValue(targetRdd, col, targetRdd:GetField(col), ;
                        foxArr[row, col], FALSE)
                NEXT
            })
            insertedCount++
        NEXT
    ELSEIF ALen(aValues) > 0 .AND. IsArray(aValues[1])
        LOCAL rowCount := (LONG)ALen(aValues) AS LONG
        FOR LOCAL row := 1 AS LONG TO rowCount
            VAR rowElement := aValues[(DWORD)row]
            IF !IsArray(rowElement)
                THROW Error{__VfpStr(VFPErrors.VFP_MULTI_DIM_EXPECTED, nameof(aValues))}
            ENDIF
            LOCAL rowValues := (ARRAY)rowElement AS ARRAY
            LOCAL colCount := (LONG)Math.Min((DWORD)fieldCount, ALen(rowValues)) AS LONG
            FoxEmbeddedSQL.AppendInsertRow(targetRdd, { position => position <= colCount }, { =>
                FOR LOCAL col := 1 AS LONG TO colCount
                    FoxEmbeddedSQL.WriteInsertFieldValue(targetRdd, col, targetRdd:GetField(col), ;
                        rowValues[(DWORD)col], FALSE)
                NEXT
            })
            insertedCount++
        NEXT
    ELSE
        LOCAL nMax := (LONG)Math.Min((DWORD)fieldCount, ALen(aValues)) AS LONG
        FoxEmbeddedSQL.AppendInsertRow(targetRdd, { position => position <= nMax }, { =>
            FOR LOCAL nFld := 1 AS LONG TO nMax
                FoxEmbeddedSQL.WriteInsertFieldValue(targetRdd, nFld, targetRdd:GetField(nFld), ;
                    aValues[(DWORD)nFld], FALSE)
            NEXT
        })
        insertedCount := 1
    ENDIF

    FoxEmbeddedSQL.SetSqlTally(insertedCount)
    RETURN Used()

FUNCTION __SqlInsertValues(sTable AS STRING, aFields AS ARRAY, aValues AS ARRAY) AS LOGIC
    // FoxPro opens the table when needed and keeps it open.
    IF !FoxEmbeddedSQL.OpenArea(sTable)
        RETURN FALSE
    ENDIF
    VAR targetRdd := SqlWorkarea.GetRddRequired(sTable, "INSERT VALUES target")
    LOCAL explicitColumnCount := (LONG)ALen(aFields) AS LONG
    LOCAL valueCount := (LONG)ALen(aValues) AS LONG
    IF explicitColumnCount > 0
        IF valueCount != explicitColumnCount
            THROW Error{"The number of VALUES does not match the number of INSERT columns"}
        ENDIF
    ELSEIF valueCount > targetRdd:FieldCount
        THROW Error{"Too many values specified for INSERT INTO " + sTable}
    ELSEIF valueCount < targetRdd:FieldCount
        THROW Error{"Not enough values specified for INSERT INTO " + sTable}
    ENDIF
    VAR columns := FoxEmbeddedSQL.BindInsertColumns(targetRdd, aFields, valueCount)

    FoxEmbeddedSQL.AppendInsertRow(targetRdd, { position => columns:Any({ col => col:Key == position }) }, { =>
        FOR LOCAL i := 1 AS LONG TO valueCount
            FoxEmbeddedSQL.WriteInsertFieldValue(targetRdd, columns[i]:Key, columns[i]:Value, ;
                aValues[(DWORD)i], TRUE)
        NEXT
    })
    FoxEmbeddedSQL.SetSqlTally(1)
    RETURN TRUE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertFromSQL(cUdc AS STRING, sTable AS STRING, aFields AS ARRAY, sSelect AS STRING) AS LOGIC
    VAR areaScope := SqlWorkAreaScope.Capture()
    LOCAL resultAlias := SqlTemporaryNames.NewAlias("SQLINSERT") AS STRING
    LOCAL resultPath := "" AS STRING
    LOCAL insertedCount := 0 AS LONG

    TRY
        VAR selectContext := FoxEmbeddedSQL.ParseSqlSelect(sSelect)
        IF selectContext == NULL
            THROW Error{"Invalid SELECT clause in INSERT command: " + sSelect}
        ENDIF
        selectContext:TargetCursor := resultAlias
        FoxEmbeddedSQL.ExecuteSelect(selectContext)
        VAR resultRdd := SqlWorkarea.TryGetRdd(resultAlias)
        IF resultRdd == NULL
            THROW Error{"INSERT SELECT did not produce a result cursor"}
        ENDIF
        resultPath := (STRING)resultRdd:Info(DBI_FULLPATH, NULL)

        IF !FoxEmbeddedSQL.OpenArea(sTable)
            THROW Error{"Could not open INSERT target: " + sTable}
        ENDIF
        VAR targetRdd := SqlWorkarea.GetRddRequired(sTable, "INSERT SELECT target")

        LOCAL resultColumnCount := resultRdd:FieldCount AS LONG
        LOCAL targetColumnCount := IIF(ALen(aFields) > 0, (LONG)ALen(aFields), targetRdd:FieldCount) AS LONG
        IF resultColumnCount != targetColumnCount
            THROW Error{"The number of SELECT values doesn't match the number of INSERT columns"}
        ENDIF

        VAR columns := FoxEmbeddedSQL.BindInsertColumns(targetRdd, aFields, targetColumnCount)

        LOCAL rowCount := (LONG)resultRdd:RecCount AS LONG
        IF rowCount > 0
            LOCAL values := USUAL[]{resultColumnCount} AS USUAL[]
            resultRdd:GoTop()
            FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                FOR LOCAL columnIndex := 1 AS LONG TO resultColumnCount
                    values[columnIndex] := USUAL{resultRdd:GetValue(columnIndex)}
                NEXT

                FoxEmbeddedSQL.AppendInsertRow(targetRdd, { position => columns:Any({ col => col:Key == position }) }, { =>
                    FOR LOCAL columnIndex := 1 AS LONG TO resultColumnCount
                        FoxEmbeddedSQL.WriteInsertFieldValue(targetRdd, columns[columnIndex]:Key, ;
                            columns[columnIndex]:Value, values[columnIndex], TRUE)
                    NEXT
                })
                insertedCount++

                IF rowIndex < rowCount
                    resultRdd:Skip(1)
                ENDIF
            NEXT
        ENDIF
        FoxEmbeddedSQL.SetSqlTally(insertedCount)
        RETURN TRUE
    FINALLY
        SqlTableFiles.CloseAndDeleteCursor(resultAlias, resultPath)
        areaScope:Restore()
    END TRY

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlAlterTable(sCommand as STRING) AS LOGIC
    var oContext := FoxEmbeddedSQL.ParseSqlAlter(sCommand)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.SqlAlterTable(oContext)
    endif
    RETURN FALSE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateCursor(sCommand as STRING) AS LOGIC
    var oContext := FoxEmbeddedSQL.ParseSqlCreate(sCommand, TRUE)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.CreateTableCursor(oContext)
    endif
    RETURN FALSE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateTable(sCommand as STRING) AS LOGIC
    // FoxPro creates the table and keeps it open
    var oContext := FoxEmbeddedSQL.ParseSqlCreate(sCommand, FALSE)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.CreateTableCursor(oContext)
    endif
    THROW Error{"Syntax error in command: "+sCommand}

[NeedsAccessToLocals(TRUE)];
FUNCTION __SqlSelect(sCommand as STRING) AS VOID
    VAR areaScope := SqlWorkAreaScope.Capture()
    TRY
        VAR oContext := FoxEmbeddedSQL.ParseSqlSelect(sCommand)
        IF oContext != NULL
            IF !String.IsNullOrEmpty(oContext:TargetArray)
                FoxEmbeddedSQL.ExecuteSelectIntoTemporaryCursor(oContext, "SQLARRAY", ;
                    "SELECT INTO ARRAY did not produce a result cursor", TRUE, areaScope, ;
                    { cursorAlias => FoxEmbeddedSQL.CopySelectCursorToArray(cursorAlias, oContext:TargetArray) })
            ELSEIF !String.IsNullOrEmpty(oContext:TargetTable)
                LOCAL longFieldNames := IIF(!String.IsNullOrEmpty(oContext:TargetDatabase), List<STRING>{}, NULL) AS List<STRING>
                FoxEmbeddedSQL.ExecuteSelectIntoTemporaryCursor(oContext, "SQLTABLE", ;
                    "SELECT INTO TABLE did not produce a result cursor", FALSE, areaScope, ;
                    { cursorAlias => FoxEmbeddedSQL.CopySelectCursorToTable(cursorAlias, oContext, longFieldNames) }, ;
                    longFieldNames)
            ELSE
                FoxEmbeddedSQL.ExecuteSelect(oContext)
                LOCAL finalAlias := IIF(String.IsNullOrEmpty(oContext:TargetCursor), ;
                    "QUERYRESULT", AllTrim(oContext:TargetCursor)) AS STRING
                IF !String.IsNullOrEmpty(oContext:TargetCursor) .AND. !oContext:TargetCursorReadWrite
                    VAR cursorRdd := SqlWorkarea.GetRddRequired(finalAlias, "SELECT read-only cursor")
                    VAR cursorSchema := FoxEmbeddedSQL.ReadSqlSchema(cursorRdd)
                    LOCAL cursorArea := cursorRdd:Area AS DWORD
                    LOCAL cursorPath := (STRING)cursorRdd:Info(DBI_FULLPATH, NULL) AS STRING
                    RuntimeState.Workareas:CloseArea(cursorArea)
                    IF cursorArea > 0
                        SqlWorkarea.SelectAreaFast(cursorArea)
                    ENDIF
                    IF !DbUseArea(cursorArea == 0, "DBFVFP", cursorPath, finalAlias, TRUE, TRUE)
                        THROW Error{"Could not reopen SELECT cursor as read-only: " + finalAlias}
                    ENDIF
                    FoxEmbeddedSQL.ApplyCursorFieldNames(SqlWorkarea.GetRddRequired(finalAlias, "reopened SELECT cursor"), cursorSchema)
                ENDIF
                VAR finalRdd := SqlWorkarea.TryGetRdd(finalAlias)
                IF finalRdd != NULL
                    SqlWorkarea.SelectAreaFast(finalRdd:Area)
                    finalRdd:Info(DBI_ISTEMPORARY, TRUE)
                    finalRdd:GoTop()
                ENDIF
            ENDIF
        ENDIF
    CATCH
        areaScope:Restore()
        THROW
    END TRY
    RETURN


INTERNAL CLASS SqlTableFileSwap
    INTERNAL OldFile AS STRING
    INTERNAL OldMemo AS STRING
    INTERNAL OldCdx AS STRING
    INTERNAL NewFile AS STRING
    INTERNAL NewMemo AS STRING
    INTERNAL NewCdx AS STRING
    INTERNAL BackupFile AS STRING
    INTERNAL BackupMemo AS STRING
    INTERNAL BackupCdx AS STRING
    INTERNAL OriginalMoved AS LOGIC
    INTERNAL MemoMoved AS LOGIC
    INTERNAL CdxMoved AS LOGIC
    INTERNAL ReplacementInstalled AS LOGIC
    INTERNAL ReplacementMemoInstalled AS LOGIC
    INTERNAL ReplacementCdxInstalled AS LOGIC
    INTERNAL Committed AS LOGIC

    INTERNAL CONSTRUCTOR(oldFile AS STRING, memoExt AS STRING, uniqueToken AS STRING, stagedPrefix := "_SQLALT" AS STRING)
        LOCAL directory := Path.GetDirectoryName(oldFile) AS STRING
        LOCAL dataExt := Path.GetExtension(oldFile) AS STRING
        LOCAL tempBase := Path.Combine(directory, stagedPrefix + uniqueToken) AS STRING
        LOCAL backupBase := Path.Combine(directory, "_SQLBAK" + uniqueToken) AS STRING

        SELF:OldFile := oldFile
        SELF:OldMemo := Path.ChangeExtension(oldFile, memoExt)
        SELF:OldCdx := Path.ChangeExtension(oldFile, ".CDX")
        SELF:NewFile := Path.ChangeExtension(tempBase, dataExt)
        SELF:NewMemo := Path.ChangeExtension(tempBase, memoExt)
        SELF:NewCdx := Path.ChangeExtension(tempBase, ".CDX")
        SELF:BackupFile := Path.ChangeExtension(backupBase, dataExt)
        SELF:BackupMemo := Path.ChangeExtension(backupBase, memoExt)
        SELF:BackupCdx := Path.ChangeExtension(backupBase, ".CDX")
        RETURN

    INTERNAL METHOD InstallStagedFiles() AS VOID
        IF File.Exists(SELF:OldFile)
            File.Move(SELF:OldFile, SELF:BackupFile)
            SELF:OriginalMoved := TRUE
        ENDIF
        IF File.Exists(SELF:OldMemo)
            File.Move(SELF:OldMemo, SELF:BackupMemo)
            SELF:MemoMoved := TRUE
        ENDIF
        IF File.Exists(SELF:OldCdx)
            File.Move(SELF:OldCdx, SELF:BackupCdx)
            SELF:CdxMoved := TRUE
        ENDIF
        File.Move(SELF:NewFile, SELF:OldFile)
        SELF:ReplacementInstalled := TRUE
        IF File.Exists(SELF:NewMemo)
            File.Move(SELF:NewMemo, SELF:OldMemo)
            SELF:ReplacementMemoInstalled := TRUE
        ENDIF
        IF File.Exists(SELF:NewCdx)
            File.Move(SELF:NewCdx, SELF:OldCdx)
            SELF:ReplacementCdxInstalled := TRUE
        ENDIF
        RETURN

    INTERNAL METHOD CommitBackups() AS VOID
        SELF:Committed := TRUE
        TryDeleteFile(SELF:BackupFile)
        IF SELF:MemoMoved
            TryDeleteFile(SELF:BackupMemo)
        ENDIF
        IF SELF:CdxMoved
            TryDeleteFile(SELF:BackupCdx)
        ENDIF
        RETURN

    INTERNAL METHOD Rollback() AS VOID
        IF SELF:ReplacementInstalled
            DeleteIfExists(SELF:OldFile)
        ENDIF
        IF SELF:ReplacementMemoInstalled
            DeleteIfExists(SELF:OldMemo)
        ENDIF
        IF SELF:ReplacementCdxInstalled
            DeleteIfExists(SELF:OldCdx)
        ENDIF
        IF SELF:OriginalMoved .AND. File.Exists(SELF:BackupFile)
            File.Move(SELF:BackupFile, SELF:OldFile)
        ENDIF
        IF SELF:MemoMoved .AND. File.Exists(SELF:BackupMemo)
            File.Move(SELF:BackupMemo, SELF:OldMemo)
        ENDIF
        IF SELF:CdxMoved .AND. File.Exists(SELF:BackupCdx)
            File.Move(SELF:BackupCdx, SELF:OldCdx)
        ENDIF
        RETURN

    INTERNAL METHOD CleanupStagedFiles() AS VOID
        DeleteIfExists(SELF:NewFile)
        DeleteIfExists(SELF:NewMemo)
        DeleteIfExists(SELF:NewCdx)
        RETURN

    PRIVATE STATIC METHOD DeleteIfExists(filePath AS STRING) AS VOID
        IF !String.IsNullOrEmpty(filePath) .AND. File.Exists(filePath)
            File.Delete(filePath)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryDeleteFile(filePath AS STRING) AS VOID
        TRY
            DeleteIfExists(filePath)
        CATCH
            NOP
        END TRY
        RETURN
END CLASS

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
                VfpTransactionManager.ThrowIfInTransaction("DROP TABLE")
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
            IF (openRdd != NULL .AND. VfpTransactionManager.IsRddTransactable(openRdd)) .OR. ;
               VfpTransactionManager.IsPathTransactable(freePath)
                VfpTransactionManager.ThrowIfInTransaction("DROP TABLE")
            ENDIF
            SqlTableFiles.CloseWorkAreasForPath(freePath)
            SqlTableFiles.DeleteTableFiles(freePath)
            RETURN TRUE
        FINALLY
            areaScope:Restore()
        END TRY

    INTERNAL STATIC METHOD BindInsertColumns(targetRdd AS IRdd, fields AS ARRAY, count AS INT) AS KeyValuePair<INT,RddFieldInfo>[]
        VAR columns := KeyValuePair<INT,RddFieldInfo>[]{count}
        LOCAL hasExplicitColumns := ALen(fields) > 0 AS LOGIC
        FOR LOCAL i := 1 AS INT TO count
            LOCAL position := i AS INT
            IF hasExplicitColumns
                LOCAL name := (STRING)fields[(DWORD)i] AS STRING
                position := targetRdd:FieldIndex(name)
                IF position == 0
                    THROW Error{"INSERT target column not found: " + name}
                ENDIF
            ENDIF
            columns[i] := KeyValuePair<INT,RddFieldInfo>{position, targetRdd:GetField(position)}
        NEXT
        RETURN columns

    INTERNAL STATIC METHOD CompileCheckPredicate(source AS STRING) AS Func<OBJECT>
        VAR expression := SQLParser.ParseStoredRule(source)
        IF expression == NULL
            THROW Error{"Invalid CHECK expression: " + source}
        ENDIF
        VAR rdd := RuntimeState.Workareas:CurrentWorkarea
        VAR aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        aliases:Add(rdd:Alias, rdd:Alias)
        VAR context := SqlExpressionEvaluationContext{aliases}
        context:CheckTarget := rdd
        context:UseSqlComparison := FALSE
        VAR predicate := SqlExpressionExecutor.CompilePredicate(expression, context)
        RETURN { => CheckPredicateValue(predicate) }

    PRIVATE STATIC METHOD CheckPredicateValue(predicate AS SqlExpressionPlan) AS OBJECT
        VAR result := predicate:Value()
        IF result:IsNull
            RETURN DBNull.Value
        ENDIF
        RETURN (OBJECT)result

    INTERNAL STATIC METHOD AppendInsertRow(rdd AS IRdd, supplied AS System.Predicate<INT>, assignments AS System.Action) AS VOID
        IF rdd IS IVfpWriteRules VAR rules .AND. rules:HasWriteRules
            RuntimeState.LastRddError := NULL
            IF !rules:AppendValues(assignments)
                SqlWorkarea.ThrowRddError("DbAppend", rdd:Alias)
            ENDIF
            rdd:UnLock(0)
            RETURN
        ENDIF
        SqlWorkarea.AppendChecked(rdd, TRUE, supplied)
        TRY
            assignments()
        FINALLY
            rdd:UnLock(0)
        END TRY
        RETURN

    INTERNAL STATIC METHOD WriteInsertFieldValue(targetRdd AS IRdd, fieldPos AS INT, ;
        fieldInfo AS RddFieldInfo, rawValue AS USUAL, preserveNullConstraint := FALSE AS LOGIC) AS VOID
        IF preserveNullConstraint .AND. rawValue:IsNull
            SqlWorkarea.PutValueChecked(targetRdd, fieldPos, NULL)
            RETURN
        ENDIF
        VAR converted := ConvertForField(fieldInfo, rawValue)
        SqlWorkarea.PutValueChecked(targetRdd, fieldPos, IIF(converted:IsNull, NULL, (OBJECT)converted))
        RETURN

    INTERNAL STATIC METHOD CollectObjectPropertyNames(oValues AS OBJECT) AS List<STRING>
        VAR names := List<STRING>{}
        VAR seen := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        IF oValues IS XSharp.IDynamicProperties VAR dynamicProperties
            AddObjectMemberNames(dynamicProperties:GetPropertyNames():Select({name => name:ToUpper()}), seen, names)
        ENDIF
        AddObjectMemberNames(OOPHelpers.IVarNames(oValues:GetType()), seen, names)
        RETURN names

    PRIVATE STATIC METHOD AddObjectMemberNames(members AS IEnumerable<STRING>, seen AS HashSet<STRING>, ;
        names AS List<STRING>) AS VOID
        IF members == NULL
            RETURN
        ENDIF
        FOREACH VAR name IN members
            IF !String.IsNullOrEmpty(name) .AND. seen:Add(name)
                names:Add(name)
            ENDIF
        NEXT
        RETURN

    INTERNAL STATIC METHOD ExecuteSelectIntoTemporaryCursor(selectCtx AS FoxSelectContext, ;
        aliasPrefix AS STRING, missingCursorError AS STRING, restoreWorkArea AS LOGIC, ;
        areaScope AS SqlWorkAreaScope, consumer AS Action<STRING>, ;
        resolvedLongFieldNames := NULL AS List<STRING>) AS VOID
        LOCAL originalTargetCursor := selectCtx:TargetCursor AS STRING
        LOCAL tempCursor := SqlTemporaryNames.NewAlias(aliasPrefix) AS STRING
        LOCAL cursorPath := "" AS STRING
        TRY
            selectCtx:TargetCursor := tempCursor
            FoxEmbeddedSQL.ExecuteSelect(selectCtx, NULL, FALSE, NULL, resolvedLongFieldNames)
            VAR cursorRdd := SqlWorkarea.TryGetRdd(tempCursor)
            IF cursorRdd == NULL
                THROW Error{missingCursorError}
            ENDIF
            cursorPath := (STRING)cursorRdd:Info(DBI_FULLPATH, NULL)
            consumer(tempCursor)
        FINALLY
            SqlTableFiles.CloseAndDeleteCursor(tempCursor, cursorPath)
            selectCtx:TargetCursor := originalTargetCursor
            IF restoreWorkArea
                areaScope:Restore()
            ENDIF
        END TRY
        RETURN

    PRIVATE STATIC METHOD PositionVisibleSqlRecord(oRdd AS IRdd, recordNumber AS LONG, respectDeleted AS LOGIC) AS LOGIC
        oRdd:GoTo((DWORD)recordNumber)
        RETURN !oRdd:EoF .AND. (!respectDeleted .OR. !oRdd:Deleted)

    PRIVATE STATIC METHOD CollectPhysicalSqlRecords(tableName AS STRING, excludedRecord := 0 AS LONG) AS List<LONG>
        VAR records := List<LONG>{}
        VAR oRdd := SqlWorkarea.GetRddRequired(tableName, "physical record scan")
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL recordCount := (LONG)oRdd:RecCount AS LONG
        FOR LOCAL recordNumber := 1 AS LONG TO recordCount
            IF recordNumber != excludedRecord .AND. PositionVisibleSqlRecord(oRdd, recordNumber, respectDeleted)
                records:Add(recordNumber)
            ENDIF
        NEXT
        RETURN records

    STATIC METHOD TryGetInsertMemVar(field AS RddFieldInfo, value OUT USUAL) AS LOGIC
        IF !String.IsNullOrEmpty(field:Alias) .AND. XSharp.MemVar.TryGet(field:Alias, OUT value)
            RETURN !IsNil(value)
        ENDIF
        RETURN XSharp.MemVar.TryGet(field:Name, OUT value) .AND. !IsNil(value)

    STATIC METHOD CreateTableCursor(oTable AS FoxCreateTableContext) AS LOGIC
        IF oTable != NULL
            VfpRuleEvaluation.CompilePredicate := CompileCheckPredicate
            VAR fields := List<SqlFieldDefinition>{oTable:Columns:Count}
            // Build long-name list for DBC registration alongside the struct array
            VAR aLongNames := List<STRING>{}
            FOREACH col AS FoxColumnContext IN oTable:Columns
                // Position 5 = DBS_ALIAS: prefer the long field name from the SQL parser;
                // fall back to the (possibly truncated) physical name when no alias set.
                VAR cFieldAlias := IIF(String.IsNullOrEmpty(col:Alias), col:Name, col:Alias)
                fields:Add(SqlFieldDefinition{col:Name, ((Char)col:FieldType):ToString(), col:Length, col:Decimals, cFieldAlias, (LONG)col:Flags})
                aLongNames:Add(cFieldAlias)
            NEXT

            VAR keys := BuildCreateKeys(oTable)
            VAR fieldProperties := oTable:Columns:Select({col => BuildWriteProperties(col:DefaultValue, col:RuleExpression, col:RuleText)}):ToArray()
            VAR recordProperties := BuildWriteProperties(NULL, oTable:RuleExpression?:ToString(), oTable:RuleText)
            IF !oTable:IsCursor
                CreatePersistentTable(oTable, fields, aLongNames, fieldProperties, recordProperties, keys)
                RETURN TRUE
            ENDIF
            VAR cTable := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
            VAR cAlias := oTable:Name
            VAR areaScope := SqlWorkAreaScope.Capture()
            LOCAL cFullPath := SqlTableFiles.ResolveTablePath(cTable) AS STRING
            LOCAL existed := File.Exists(cFullPath) AS LOGIC
            LOCAL initialized := FALSE AS LOGIC
            LOCAL ownsAlias := FALSE AS LOGIC
            LOCAL restorePrevious := NULL AS System.Action
            LOCAL oldTemporaryPath := "" AS STRING
            LOCAL createFailure := NULL AS Exception
            TRY
                VAR previous := SqlWorkarea.TryGetRdd(cAlias)
                IF previous != NULL
                    restorePrevious := CaptureMutationArea(previous)
                    IF previous:Info(DBI_ISTEMPORARY, NULL) IS LOGIC VAR temporary .AND. temporary
                        oldTemporaryPath := (STRING)previous:Info(DBI_FULLPATH, NULL)
                        previous:Info(DBI_ISTEMPORARY, FALSE)
                    ENDIF
                    CloseMutationArea(cAlias)
                ENDIF
                ownsAlias := TRUE
                IF !DbCreate(cTable, ToLegacySchema(fields), "DBFVFP", TRUE, cAlias)
                    THROW Error{"Could not create " + cTable}
                ENDIF
                InitializeAutoIncrementColumns(oTable, cAlias)
                DbCloseArea(cAlias)

                IF !DbUseArea(TRUE, "DBFVFP", cFullPath, cAlias, FALSE, FALSE)
                    THROW Error{"Could not reopen " + cTable}
                ENDIF
                FOR VAR nI := 1 TO oTable:Columns:Count
                    DbFieldInfo(DBS_CAPTION, nI, oTable:Columns[nI - 1]:Caption)
                NEXT
                IF oTable:IsCursor
                    VAR rdd := SqlWorkarea.GetRddRequired(cAlias, "created cursor")
                    FOR LOCAL index := 1 AS INT TO fields:Count
                        IF fieldProperties[index] != NULL
                            rdd:GetField(index):Properties := fieldProperties[index]
                        ENDIF
                    NEXT
                    ApplyCursorFieldNames(rdd, fields)
                    DbInfo(DBI_ISTEMPORARY, TRUE)
                    CreateSqlTags(rdd, cFullPath, keys)
                    IF rdd IS IVfpWriteRules VAR rules
                        rules:RecordRuleProperties := recordProperties
                    ENDIF
                ENDIF
                initialized := TRUE
                IF !String.IsNullOrEmpty(oldTemporaryPath)
                    SqlTableFiles.CloseAndDeleteCursor("", oldTemporaryPath)
                ENDIF
            CATCH failure AS Exception
                createFailure := failure
                THROW
            FINALLY
                IF !initialized
                    TRY
                        IF ownsAlias
                            IF !existed
                                SqlTableFiles.CloseAndDeleteCursor(cAlias, cFullPath)
                            ELSEIF Used(cAlias)
                                DbCloseArea(cAlias)
                            ENDIF
                        ENDIF
                    FINALLY
                        TRY
                            restorePrevious?:Invoke()
                        CATCH recoveryFailure AS Exception
                            IF createFailure != NULL
                                THROW AggregateException{"Could not restore the previous cursor", createFailure, recoveryFailure}
                            ENDIF
                            THROW
                        FINALLY
                            areaScope:Restore()
                        END TRY
                    END TRY
                ENDIF
            END TRY
            RETURN TRUE
        ENDIF
        RETURN FALSE

    PRIVATE STATIC METHOD BuildCreateKeys(table AS FoxCreateTableContext) AS List<FoxKeyContext>
        VAR keys := List<FoxKeyContext>{}
        FOREACH VAR column IN table:Columns
            IF column:PrimaryKey .OR. column:IsUnique .OR. !String.IsNullOrEmpty(column:Foreign)
                VAR key := FoxKeyContext{}
                key:Tag := column:Alias
                key:Expression := column:Alias
                key:Primary := column:PrimaryKey
                key:Collation := column:KeyCollation
                key:NoDup := column:IsUnique
                key:ParentTable := column:Foreign
                key:ParentTag := column:ForeignTag
                keys:Add(key)
            ENDIF
        NEXT
        keys:AddRange(table:Keys)
        VAR names := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL hasPrimary := FALSE AS LOGIC
        FOREACH VAR key IN keys
            IF table:IsCursor .AND. !String.IsNullOrEmpty(key:ParentTable)
                THROW CreateKeyError(1580u, "REFERENCES requires a database table")
            ENDIF
            IF key:Primary
                IF table:IsCursor
                    THROW CreateKeyError(1580u, "PRIMARY KEY requires a database table")
                ENDIF
                IF hasPrimary
                    THROW Error{"Only one PRIMARY KEY is allowed"}
                ENDIF
                hasPrimary := TRUE
            ENDIF
            IF String.IsNullOrEmpty(key:Tag)
                VAR column := table:Columns:FirstOrDefault({col => String.Equals(col:Alias, key:Expression, StringComparison.OrdinalIgnoreCase)})
                IF column == NULL
                    THROW Error{"A computed key requires a TAG name"}
                ENDIF
                key:Tag := column:Alias
            ENDIF
            IF key:Tag:Length > 10
                THROW CreateKeyError(1888u, "Tag name is too long: " + key:Tag)
            ENDIF
            IF !names:Add(key:Tag)
                THROW Error{"Duplicate key tag: " + key:Tag}
            ENDIF
            IF String.IsNullOrWhiteSpace(key:Collation)
                key:Collation := RuntimeState.GetValue<STRING>(Set.CollateFox)
            ENDIF
            key:Collation := key:Collation?:ToUpperInvariant()
        NEXT
        RETURN keys

    PRIVATE STATIC METHOD CreateKeyError(code AS DWORD, message AS STRING) AS Error
        VAR failure := Error{message}
        failure:SubCode := code
        RETURN failure

    PRIVATE STATIC METHOD CreateSqlTags(rdd AS IRdd, path AS STRING, keys AS List<FoxKeyContext>) AS VOID
        IF keys:Count == 0
            RETURN
        ENDIF
        FOREACH VAR key IN keys
            VAR info := DbOrderCreateInfo{}
            info:BagName := Path.ChangeExtension(path, ".cdx")
            info:Order := key:Tag
            info:Expression := key:Expression
            info:Candidate := key:Candidate
            info:Collation := key:Collation
            RuntimeState.LastRddError := NULL
            IF !rdd:OrderCreate(info)
                SqlWorkarea.ThrowRddError("CREATE key", rdd:Alias)
            ENDIF
        NEXT
        VAR noOrder := DbOrderInfo{}
        noOrder:Order := 0
        rdd:OrderListFocus(noOrder)
        RETURN

    PRIVATE STATIC METHOD BuildWriteProperties(defaultValue AS STRING, rule AS STRING, ruleText AS STRING) AS DatabasePropertyCollection
        IF String.IsNullOrWhiteSpace(defaultValue) .AND. String.IsNullOrWhiteSpace(rule)
            RETURN NULL
        ENDIF
        VAR properties := DatabasePropertyCollection{}
        IF !String.IsNullOrWhiteSpace(defaultValue)
            properties:Add(DatabasePropertyType.DefaultValue, defaultValue)
        ENDIF
        IF !String.IsNullOrWhiteSpace(rule)
            properties:Add(DatabasePropertyType.RuleExpression, rule)
            IF !String.IsNullOrWhiteSpace(ruleText)
                properties:Add(DatabasePropertyType.RuleText, ruleText)
            ENDIF
        ENDIF
        RETURN properties

    PRIVATE STATIC METHOD CreatePersistentTable(table AS FoxCreateTableContext, ;
        fields AS List<SqlFieldDefinition>, longNames AS List<STRING>, fieldProperties AS DatabasePropertyCollection[], ;
        recordProperties AS DatabasePropertyCollection, keys AS List<FoxKeyContext>) AS VOID
        VAR path := SqlTableFiles.ResolveTablePath(table:Name)
        VAR aliasName := Path.GetFileNameWithoutExtension(table:Name)
        VAR tableName := IIF(String.IsNullOrEmpty(table:LongName), aliasName, table:LongName)
        VAR database := XSharp.RDD.DbcManager.ActiveDatabase
        IF database != NULL .AND. !table:Free
            VfpTransactionManager.ThrowIfInTransaction("CREATE TABLE")
        ENDIF
        VAR primary := keys:FirstOrDefault({key => key:Primary})
        IF (database == NULL .OR. table:Free)
            IF keys:Any({key => !String.IsNullOrEmpty(key:ParentTable)})
                THROW CreateKeyError(1580u, "REFERENCES requires a database table")
            ENDIF
            IF primary != NULL
                THROW CreateKeyError(1580u, "PRIMARY KEY requires a database table")
            ENDIF
            IF keys:Count != 0
                THROW Error{"Persistent UNIQUE constraints require a database table"}
            ENDIF
            IF recordProperties != NULL .OR. table:Columns:Any({col => !String.IsNullOrEmpty(col:RuleExpression)})
                VAR failure := Error{"CHECK requires a database table or cursor"}
                failure:SubCode := 1580u
                THROW failure
            ENDIF
            IF fieldProperties:Any({properties => properties != NULL})
                THROW Error{"DEFAULT requires a database table or cursor"}
            ENDIF
        ENDIF
        IF database != NULL .AND. ((!table:Free .AND. database:FindTable(tableName) != NULL) .OR. ;
            FindRegistrationByPath(database, path) != NULL)
            THROW Error{"A database table already uses the name or path " + tableName}
        ENDIF
        IF primary != NULL
            IF recordProperties == NULL
                recordProperties := DatabasePropertyCollection{}
            ENDIF
            // VFP requires this marker for primary-key tables in the DBC.
            recordProperties:Add(DatabasePropertyType.Class, (BYTE)1)
            recordProperties:Add(DatabasePropertyType.PrimaryKey, primary:Tag)
        ENDIF
        VAR relations := ResolveCreateRelations(database, keys)
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR token := SqlTemporaryNames.NewToken()
        VAR swap := SqlTableFileSwap{path, ".fpt", token, "_SQLCREATE"}
        VAR stageAlias := SqlTemporaryNames.NewAliasWithToken("SQLCREATE", token)
        LOCAL restorePrevious := NULL AS System.Action
        LOCAL oldTemporaryPath := "" AS STRING
        LOCAL opening := FALSE AS LOGIC
        TRY
            IF !DbCreate(swap:NewFile, ToLegacySchema(fields), "DBFVFP", TRUE, stageAlias)
                THROW Error{"Could not stage " + table:Name}
            ENDIF
            InitializeAutoIncrementColumns(table, stageAlias)
            CloseMutationArea(stageAlias)

            VAR previous := SqlWorkarea.TryGetRdd(aliasName)
            IF previous != NULL
                restorePrevious := CaptureMutationArea(previous)
                IF previous:Info(DBI_ISTEMPORARY, NULL) IS LOGIC VAR isTemporary .AND. isTemporary
                    oldTemporaryPath := (STRING)previous:Info(DBI_FULLPATH, NULL)
                    previous:Info(DBI_ISTEMPORARY, FALSE)
                ENDIF
                CloseMutationArea(aliasName)
            ENDIF
            swap:InstallStagedFiles()
            opening := TRUE
            LOCAL openResult := { =>
                OpenCreatedTable(table, path, aliasName)
                IF database != NULL .AND. !table:Free .AND. keys:Count != 0
                    // The linked work area can resolve DBC field names in key expressions.
                    swap:ReplacementCdxInstalled := TRUE
                    CreateSqlTags(SqlWorkarea.GetRddRequired(aliasName, "created database table"), path, keys)
                ENDIF
            } AS System.Action
            IF database != NULL .AND. !table:Free
                XSharp.RDD.DbcManager.ReplaceTableRegistration(database, NULL, path, tableName, longNames, openResult, fieldProperties, recordProperties, keys:Where({key => key:Candidate}):Select({key => key:Tag}):ToList(), relations)
            ELSE
                openResult()
            ENDIF
            swap:CommitBackups()
            IF !String.IsNullOrEmpty(oldTemporaryPath) .AND. ;
                !String.Equals(path, oldTemporaryPath, StringComparison.OrdinalIgnoreCase)
                SqlTableFiles.CloseAndDeleteCursor("", oldTemporaryPath)
            ENDIF
        CATCH failure AS Exception
            VAR errors := List<Exception>{}
            TryMutationRecovery({ => CloseMutationArea(stageAlias) }, errors)
            IF opening
                TryMutationRecovery({ => CloseMutationArea(aliasName) }, errors)
            ENDIF
            TryMutationRecovery({ => swap:Rollback() }, errors)
            TryMutationRecovery(restorePrevious, errors)
            TryMutationRecovery({ => swap:CleanupStagedFiles() }, errors)
            TryMutationRecovery({ => areaScope:Restore() }, errors)
            IF errors:Count != 0
                errors:Insert(0, failure)
                THROW AggregateException{"CREATE TABLE recovery failed", errors}
            ENDIF
            THROW
        END TRY
        RETURN

    PRIVATE STATIC METHOD ResolveCreateRelations(database AS DbcDatabase, keys AS List<FoxKeyContext>) AS List<DatabasePropertyCollection>
        VAR relations := List<DatabasePropertyCollection>{}
        FOREACH VAR key IN keys
            IF String.IsNullOrEmpty(key:ParentTable)
                LOOP
            ENDIF
            VAR parent := database:FindTable(key:ParentTable)
            IF parent == NULL
                THROW Error{"Referenced table is not in the active database: " + key:ParentTable}
            ENDIF
            VAR tag := key:ParentTag
            IF String.IsNullOrEmpty(tag)
                tag := parent:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey)
                IF String.IsNullOrEmpty(tag)
                    THROW Error{"Referenced table has no primary key: " + key:ParentTable}
                ENDIF
            ENDIF
            VAR path := SqlTableFiles.ResolveDbcTablePath(database, parent, parent:ObjectName)
            tag := ResolveParentTag(path, tag)
            VAR properties := DatabasePropertyCollection{}
            properties:Add(DatabasePropertyType.RelatedChild, key:Tag:ToLowerInvariant())
            properties:Add(DatabasePropertyType.RelatedTable, parent:ObjectName:ToLowerInvariant())
            properties:Add(DatabasePropertyType.RelatedTag, tag:ToLowerInvariant())
            relations:Add(properties)
        NEXT
        RETURN relations

    PRIVATE STATIC METHOD ResolveParentTag(path AS STRING, tag AS STRING) AS STRING
        VAR scope := SqlWorkAreaScope.Capture()
        VAR aliasName := SqlTemporaryNames.NewAliasWithToken("SQLPARENT", SqlTemporaryNames.NewToken())
        LOCAL opened := FALSE AS LOGIC
        TRY
            LOCAL rdd := NULL AS IRdd
            path := Path.GetFullPath(path)
            FOREACH VAR number IN RuntimeState.Workareas:OpenAliases:Values
                VAR area := RuntimeState.Workareas:GetRDD(number)
                IF area != NULL .AND. String.Equals((STRING)area:Info(DBI_FULLPATH, NULL), path, StringComparison.OrdinalIgnoreCase)
                    rdd := area
                    EXIT
                ENDIF
            NEXT
            IF rdd == NULL
                opened := DbUseArea(TRUE, "DBFVFP", path, aliasName, TRUE, TRUE)
                IF !opened
                    THROW Error{"Could not open referenced table: " + path}
                ENDIF
                rdd := SqlWorkarea.GetRddRequired(aliasName, "referenced table")
            ENDIF
            VAR order := DbOrderInfo{}
            order:Order := tag
            order:BagName := Path.ChangeExtension(path, ".cdx")
            VAR actual := rdd:OrderInfo(DBOI_NAME, order)
            IF actual IS STRING VAR name .AND. String.Equals(name, tag, StringComparison.OrdinalIgnoreCase)
                RETURN name
            ENDIF
            THROW Error{"Referenced structural tag does not exist: " + tag}
        FINALLY
            TRY
                IF opened
                    CloseMutationArea(aliasName)
                ENDIF
            FINALLY
                scope:Restore()
            END TRY
        END TRY

    PRIVATE STATIC METHOD FindRegistrationByPath(database AS DbcDatabase, path AS STRING) AS DbcTable
        RETURN database:Tables:FirstOrDefault({entry => ;
            String.Equals(Path.GetFullPath(SqlTableFiles.ResolveDbcTablePath(database, entry, entry:ObjectName)), ;
                path, StringComparison.OrdinalIgnoreCase)})

    PRIVATE STATIC METHOD OpenCreatedTable(table AS FoxCreateTableContext, path AS STRING, aliasName AS STRING) AS VOID
        IF !DbUseArea(TRUE, "DBFVFP", path, aliasName, FALSE, FALSE)
            THROW Error{"Could not reopen " + table:Name}
        ENDIF
        FOR VAR index := 1 TO table:Columns:Count
            DbFieldInfo(DBS_CAPTION, index, table:Columns[index - 1]:Caption)
        NEXT
        RETURN

    PRIVATE STATIC METHOD CaptureMutationArea(rdd AS IRdd) AS System.Action
        VAR area := rdd:Area
        VAR aliasName := rdd:Alias
        VAR path := (STRING)rdd:Info(DBI_FULLPATH, NULL)
        VAR driver := rdd:Driver
        VAR record := rdd:RecNo
        VAR shared := rdd:Shared
        VAR readOnly := (LOGIC)rdd:Info(DBI_READONLY, NULL)
        VAR temporary := rdd:Info(DBI_ISTEMPORARY, NULL)
        VAR originalSchema := ReadSqlSchema(rdd)
        VAR candidateTags := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        LOCAL properties := NULL AS DatabasePropertyCollection[]
        LOCAL recordRules := NULL AS DatabasePropertyCollection
        IF temporary IS LOGIC VAR isTemporary .AND. isTemporary
            VAR count := Convert.ToInt32(rdd:OrderInfo(DBOI_ORDERCOUNT, DbOrderInfo{}))
            FOR LOCAL index := 1 AS INT TO count
                VAR order := DbOrderInfo{}
                order:Order := index
                IF rdd:OrderInfo((DWORD)DbOrder_Info.DBOI_CANDIDATE, order) IS LOGIC VAR candidate .AND. candidate
                    candidateTags:Add((STRING)rdd:OrderInfo(DBOI_NAME, order))
                ENDIF
            NEXT
            properties := Enumerable.Range(1, rdd:FieldCount):Select({ position => rdd:GetField(position):Properties }):ToArray()
            IF rdd IS IVfpWriteRules VAR originalRules
                recordRules := originalRules:RecordRuleProperties
            ENDIF
        ENDIF
        RETURN { =>
            VAR restored := SqlWorkarea.TryGetRdd(aliasName)
            IF restored == NULL
                SqlWorkarea.SelectAreaFast(area)
                LOCAL opened AS LOGIC
                IF candidateTags:Count != 0
                    opened := CoreDb.UseArea(FALSE, rdd:GetType(), path, aliasName, shared, readOnly, ;
                        { cursor => ApplyCursorFieldNames(cursor, originalSchema) }, candidateTags)
                ELSE
                    opened := DbUseArea(FALSE, driver, path, aliasName, shared, readOnly)
                ENDIF
                IF !opened
                    THROW Error{"Could not restore table " + aliasName}
                ENDIF
                restored := SqlWorkarea.GetRddRequired(aliasName, "restored table")
            ENDIF
            IF temporary IS LOGIC VAR wasTemporary .AND. wasTemporary
                ApplyCursorFieldNames(restored, originalSchema)
                FOR LOCAL position := 1 AS INT TO properties:Length
                    restored:GetField(position):Properties := properties[position]
                NEXT
                IF restored IS IVfpWriteRules VAR restoredRules
                    restoredRules:RecordRuleProperties := recordRules
                ENDIF
                restored:Info(DBI_ISTEMPORARY, TRUE)
            ENDIF
            restored:GoTo(record)
        }

    PRIVATE STATIC METHOD CloseMutationArea(aliasName AS STRING) AS VOID
        VAR rdd := SqlWorkarea.TryGetRdd(aliasName)
        IF rdd != NULL .AND. !RuntimeState.Workareas:CloseArea(rdd:Area)
            THROW Error{"Could not close table " + aliasName}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryMutationRecovery(action AS System.Action, errors AS List<Exception>) AS VOID
        IF action != NULL
            TRY
                action()
            CATCH failure AS Exception
                errors:Add(failure)
            END TRY
        ENDIF
        RETURN

    PRIVATE STATIC METHOD InitializeAutoIncrementColumns(table AS FoxCreateTableContext, aliasName AS STRING) AS VOID
        FOR VAR index := 0 TO table:Columns:Count - 1
            VAR column := table:Columns[index]
            IF column:IsAutoIncrement .AND. (column:NextValue != 1 .OR. column:StepValue != 1)
                VAR rdd := SqlWorkarea.GetRddRequired(aliasName, "CREATE AUTOINC")
                LOCAL fieldPosition := index + 1 AS LONG
                IF column:NextValue != 1
                    rdd:FieldInfo(fieldPosition, DBS_COUNTER, column:NextValue)
                ENDIF
                IF column:StepValue != 1
                    rdd:FieldInfo(fieldPosition, DBS_STEP, column:StepValue)
                ENDIF
                IF System.Convert.ToInt32(rdd:FieldInfo(fieldPosition, DBS_COUNTER, NULL)) != column:NextValue .OR. ;
                    System.Convert.ToInt32(rdd:FieldInfo(fieldPosition, DBS_STEP, NULL)) != column:StepValue
                    THROW Error{"Could not initialize AUTOINC for " + column:Name}
                ENDIF
            ENDIF
        NEXT
        RETURN

    STATIC METHOD ParseSqlCreate(sCommand AS STRING, lCursor AS LOGIC) AS FoxCreateTableContext
        VAR parser := SQLParser.FromCommand(sCommand)
        IF lCursor
            IF !parser:ParseCreateCursor(OUT VAR cursorTable)
                THROW Error{"Syntax error in command: " + parser:Error + CRLF + sCommand}
            ENDIF
            RETURN cursorTable
        ENDIF
        IF !parser:ParseCreateTable(OUT VAR table)
            THROW Error{"Syntax error in command: " + parser:Error + CRLF + sCommand}
        ENDIF
        RETURN table

    STATIC METHOD ParseSqlAlter(sCommand AS STRING) AS FoxAlterTableContext
        VAR parser := SQLParser.FromCommand(sCommand)
        VAR table := parser:ParseAlterTable()
        IF table == NULL
            THROW Error{parser:Error + " in command: " + sCommand}
        ENDIF
        RETURN table

    STATIC METHOD OpenArea(sTable AS STRING) AS LOGIC
        IF Used(sTable)
            RETURN DbSelectArea(sTable)
        ENDIF
        DbUseArea(TRUE, "DBFVFP", sTable, sTable, TRUE, FALSE)
        RETURN Used(sTable)

    STATIC METHOD ConvertForField(fieldInfo AS RddFieldInfo, newVal AS USUAL) AS USUAL
        IF fieldInfo == NULL
            RETURN newVal
        ENDIF
        LOCAL isNullable := ((LONG)fieldInfo:Flags & (LONG)DBFFieldFlags.Nullable) != 0 AS LOGIC
        RETURN ConvertToFieldType(fieldInfo:FieldType, isNullable, newVal)

    STATIC METHOD Convert(currentVal AS USUAL, newVal AS USUAL) AS USUAL
        IF IsNil(newVal) .OR. newVal:IsNull
            RETURN USUAL{DBNull.Value}
        ENDIF
        IF IsNil(currentVal) .OR. currentVal:IsNull .OR. UsualType(currentVal) == UsualType(newVal)
            RETURN newVal
        ENDIF
        LOCAL targetType := DbFieldType.Unknown AS DbFieldType
        SWITCH UsualType(currentVal)
        CASE __UsualType.Long
        CASE __UsualType.Int64
            targetType := DbFieldType.Integer
        CASE __UsualType.Float
        CASE __UsualType.Decimal
            targetType := DbFieldType.Double
        CASE __UsualType.Currency
            targetType := DbFieldType.Currency
        CASE __UsualType.Logic
            targetType := DbFieldType.Logic
        CASE __UsualType.Date
            targetType := DbFieldType.Date
        CASE __UsualType.DateTime
            targetType := DbFieldType.DateTime
        CASE __UsualType.String
        CASE __UsualType.Memo
            targetType := DbFieldType.Character
        CASE __UsualType.Binary
            targetType := DbFieldType.Blob
        OTHERWISE
            RETURN newVal
        END SWITCH
        RETURN ConvertToFieldType(targetType, FALSE, newVal)

    PRIVATE STATIC METHOD ConvertToFieldType(targetType AS DbFieldType, isNullable AS LOGIC, newVal AS USUAL) AS USUAL
        IF IsNil(newVal) .OR. newVal:IsNull
            IF isNullable
                RETURN USUAL{DBNull.Value}
            ENDIF
            SWITCH targetType
            CASE DbFieldType.Integer
                RETURN 0
            CASE DbFieldType.Number
            CASE DbFieldType.Float
            CASE DbFieldType.Double
                RETURN 0.0
            CASE DbFieldType.Currency
                RETURN (CURRENCY)0
            CASE DbFieldType.Logic
                RETURN FALSE
            CASE DbFieldType.Date
                RETURN DATE{}
            CASE DbFieldType.DateTime
                RETURN System.DateTime.MinValue
            CASE DbFieldType.Character
            CASE DbFieldType.VarChar
            CASE DbFieldType.Memo
                RETURN ""
            CASE DbFieldType.Blob
            CASE DbFieldType.VarBinary
            CASE DbFieldType.General
            CASE DbFieldType.Picture
                RETURN (BINARY)""
            OTHERWISE
                RETURN NIL
            END SWITCH
        ENDIF

        SWITCH targetType
        CASE DbFieldType.Integer
            IF newVal:IsNumeric
                RETURN System.Convert.ToInt32(Math.Round( ;
                    System.Convert.ToDouble(newVal:Value, CultureInfo.InvariantCulture), ;
                    MidpointRounding.AwayFromZero))
            ENDIF
            VAR intText := newVal:ToString():Trim()
            IF Int32.TryParse(intText, NumberStyles.Integer, CultureInfo.InvariantCulture, OUT VAR parsedInt)
                RETURN parsedInt
            ENDIF
            IF Double.TryParse(intText, NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR parsedIntFloat)
                RETURN System.Convert.ToInt32(Math.Round(parsedIntFloat, MidpointRounding.AwayFromZero))
            ENDIF
            RETURN 0
        CASE DbFieldType.Number
        CASE DbFieldType.Float
        CASE DbFieldType.Double
            IF newVal:IsNumeric
                RETURN System.Convert.ToDouble(newVal:Value, CultureInfo.InvariantCulture)
            ENDIF
            IF Double.TryParse(newVal:ToString():Trim(), NumberStyles.Float, CultureInfo.InvariantCulture, OUT VAR parsedDouble)
                RETURN parsedDouble
            ENDIF
            RETURN 0.0
        CASE DbFieldType.Currency
            IF UsualType(newVal) == __UsualType.Currency
                RETURN newVal
            ENDIF
            IF newVal:IsNumeric
                RETURN (CURRENCY)System.Convert.ToDecimal(newVal:Value, CultureInfo.InvariantCulture)
            ENDIF
            IF Decimal.TryParse(newVal:ToString():Trim(), NumberStyles.Number, CultureInfo.InvariantCulture, OUT VAR parsedDecimal)
                RETURN (CURRENCY)parsedDecimal
            ENDIF
            RETURN (CURRENCY)0
        CASE DbFieldType.Logic
            IF UsualType(newVal) == __UsualType.Logic
                RETURN (LOGIC)newVal
            ENDIF
            IF newVal:IsNumeric
                RETURN System.Convert.ToDouble(newVal:Value, CultureInfo.InvariantCulture) != 0.0
            ENDIF
            VAR logicText := newVal:ToString():Trim():ToUpperInvariant()
            RETURN logicText == ".T." .OR. logicText == "T" .OR. logicText == "TRUE" .OR. ;
                   logicText == "Y" .OR. logicText == "YES" .OR. logicText == "1"
        CASE DbFieldType.Date
            IF UsualType(newVal) == __UsualType.Date
                RETURN (DATE)newVal
            ENDIF
            IF UsualType(newVal) == __UsualType.DateTime
                RETURN DATE{(System.DateTime)newVal}
            ENDIF
            VAR dateText := newVal:ToString():Trim()
            VAR parsedDate := CToD(dateText)
            IF !parsedDate:IsEmpty
                RETURN parsedDate
            ENDIF
            IF System.DateTime.TryParse(dateText, CultureInfo.InvariantCulture, DateTimeStyles.None, OUT VAR invariantDate)
                RETURN DATE{invariantDate}
            ENDIF
            RETURN DATE{}
        CASE DbFieldType.DateTime
            IF UsualType(newVal) == __UsualType.DateTime
                RETURN (System.DateTime)newVal
            ENDIF
            IF UsualType(newVal) == __UsualType.Date
                VAR d := (DATE)newVal
                RETURN IIF(d:IsEmpty, System.DateTime.MinValue, (System.DateTime)d)
            ENDIF
            VAR dateTimeText := newVal:ToString():Trim()
            VAR parsedDateTime := CToT(dateTimeText)
            IF parsedDateTime != System.DateTime.MinValue
                RETURN parsedDateTime
            ENDIF
            IF System.DateTime.TryParse(dateTimeText, CultureInfo.InvariantCulture, DateTimeStyles.None, OUT VAR invariantDateTime)
                RETURN invariantDateTime
            ENDIF
            RETURN System.DateTime.MinValue
        CASE DbFieldType.Character
        CASE DbFieldType.VarChar
        CASE DbFieldType.Memo
            IF UsualType(newVal) == __UsualType.String
                RETURN (STRING)newVal
            ENDIF
            RETURN System.Convert.ToString(newVal:Value, CultureInfo.InvariantCulture)
        CASE DbFieldType.Blob
        CASE DbFieldType.VarBinary
        CASE DbFieldType.General
        CASE DbFieldType.Picture
            IF UsualType(newVal) == __UsualType.Binary
                RETURN newVal
            ENDIF
            IF newVal:Value IS BYTE[] VAR rawBytes
                RETURN BINARY{rawBytes}
            ENDIF
            RETURN (BINARY)newVal:ToString()
        OTHERWISE
            RETURN newVal
        END SWITCH

    STATIC METHOD SqlAlterTable(table AS FoxAlterTableContext) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL oldFile := "" AS STRING
        LOCAL tempAlias := "" AS STRING
        LOCAL fileSwap := NULL AS SqlTableFileSwap
        LOCAL restorePrevious := NULL AS System.Action
        LOCAL opening := FALSE AS LOGIC
        LOCAL wasTemporary := FALSE AS LOGIC

        TRY
            IF table == NULL
                THROW Error{"Invalid ALTER TABLE command"}
            ENDIF
            IF table:Mode == FoxAlterMode.AlterTable .OR. table:ColumnInfo == NULL
                THROW Error{"ALTER TABLE table rules are not supported yet: " + table:TableRules}
            ENDIF
            IF !FoxEmbeddedSQL.OpenArea(table:Name)
                THROW Error{"Table " + table:Name + " not found"}
            ENDIF

            VAR oRdd := SqlWorkarea.TryGetRdd(table:Name)
            IF oRdd == NULL
                THROW Error{"Table " + table:Name + " not found"}
            ENDIF
            IF VfpTransactionManager.IsRddTransactable(oRdd)
                VfpTransactionManager.ThrowIfInTransaction("ALTER TABLE")
            ENDIF
            LOCAL column := table:ColumnInfo AS FoxColumnContext
            IF !String.IsNullOrEmpty(column:Foreign)
                THROW Error{"ALTER TABLE REFERENCES is not supported"}
            ENDIF
            LOCAL index := oRdd:FieldIndex(column:Name) AS LONG
            LOCAL recordRules := NULL AS DatabasePropertyCollection
            IF wasTemporary .AND. oRdd IS IVfpWriteRules VAR originalRules
                recordRules := originalRules:RecordRuleProperties
            ENDIF
            LOCAL oldFields := NULL AS RddFieldInfo[]
            IF oRdd IS XSharp.RDD.Workarea VAR oldWorkarea
                oldFields := oldWorkarea:_Fields
            ENDIF

            LOCAL newStruct := BuildAlteredTableStructure(table, ReadSqlSchema(oRdd), index) AS List<SqlFieldDefinition>
            LOCAL linkedDbc := ValidateAlterTableLinkedDbc(oRdd) AS STRING

            oldFile := (STRING)oRdd:Info(DBI_FULLPATH, NULL)
            LOCAL memoExt := (STRING)oRdd:Info(DBI_MEMOEXT, NULL) AS STRING
            LOCAL uniquePart := SqlTemporaryNames.NewToken() AS STRING
            tempAlias := SqlTemporaryNames.NewAliasWithToken("SQLALT", uniquePart)
            fileSwap := SqlTableFileSwap{oldFile, memoExt, uniquePart}

            restorePrevious := CaptureMutationArea(oRdd)
            LOCAL temporary := oRdd:Info(DBI_ISTEMPORARY, NULL) AS OBJECT
            wasTemporary := temporary IS LOGIC VAR deleteOnClose .AND. deleteOnClose
            IF wasTemporary
                oRdd:Info(DBI_ISTEMPORARY, FALSE)
            ENDIF
            CloseMutationArea(table:Name)

            StageAlteredTable(fileSwap, newStruct, tempAlias, table:Name)
            fileSwap:InstallStagedFiles()
            opening := TRUE
            SyncAlteredTableMetadata(table, oldFile, linkedDbc, index, oldFields, wasTemporary, newStruct, recordRules)
            fileSwap:CommitBackups()
            areaScope:Restore()
            RETURN TRUE
        CATCH failure AS Exception
            IF fileSwap != NULL .AND. fileSwap:Committed
                THROW
            ENDIF
            VAR errors := List<Exception>{}
            TryMutationRecovery({ => CloseMutationArea(tempAlias) }, errors)
            IF opening
                TryMutationRecovery({ => CloseMutationArea(table:Name) }, errors)
            ENDIF
            IF fileSwap != NULL
                TryMutationRecovery({ => fileSwap:Rollback() }, errors)
            ENDIF
            TryMutationRecovery(restorePrevious, errors)
            IF fileSwap != NULL
                TryMutationRecovery({ => fileSwap:CleanupStagedFiles() }, errors)
            ENDIF
            TryMutationRecovery({ => areaScope:Restore() }, errors)
            IF errors:Count != 0
                errors:Insert(0, failure)
                THROW AggregateException{"ALTER TABLE recovery failed", errors}
            ENDIF
            THROW
        END TRY

    PRIVATE STATIC METHOD BuildAlteredTableStructure(table AS FoxAlterTableContext, ;
        oldStruct AS SqlFieldDefinition[], index AS LONG) AS List<SqlFieldDefinition>
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        VAR newStruct := List<SqlFieldDefinition>{oldStruct}
        SWITCH table:Mode
        CASE FoxAlterMode.AddColumn
            IF index > 0
                THROW Error{"Column " + column:Name + " already exists"}
            ENDIF
            newStruct:Add(SqlFieldDefinition{column:Name, column:FieldTypeStr, column:Length, column:Decimals, column:Alias, (LONG)column:Flags})
        CASE FoxAlterMode.DropColumn
            IF index == 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            IF FoxEmbeddedSQL.IndexReferencesField(column:Name, column:Alias)
                THROW Error{"The table changes cannot be performed because an index or filter expression uses column " + column:Name}
            ENDIF
            newStruct:RemoveAt((INT)index - 1)
        CASE FoxAlterMode.AlterColumn
            IF index == 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            newStruct[(INT)index - 1] := SqlFieldDefinition{column:Name, column:FieldTypeStr, column:Length, column:Decimals, column:Alias, (LONG)column:Flags}
        OTHERWISE
            THROW Error{"Unsupported ALTER TABLE operation"}
        END SWITCH
        RETURN newStruct

    PRIVATE STATIC METHOD ValidateAlterTableLinkedDbc(oRdd AS IRdd) AS STRING
        LOCAL linkedDbc := "" AS STRING
        IF oRdd IS XSharp.RDD.IVfpLinked VAR linkedTable
            linkedDbc := linkedTable:DbcName
        ENDIF
        IF !String.IsNullOrEmpty(linkedDbc)
            LOCAL activeDbc := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
            IF activeDbc == NULL_OBJECT .OR. ;
               String.Compare(Path.GetFullPath(activeDbc:FileName), Path.GetFullPath(linkedDbc), TRUE) != 0
                THROW Error{"ALTER TABLE requires the linked DBC to be active: " + linkedDbc}
            ENDIF
        ENDIF
        RETURN linkedDbc

    PRIVATE STATIC METHOD StageAlteredTable(fileSwap AS SqlTableFileSwap, ;
        newStruct AS List<SqlFieldDefinition>, tempAlias AS STRING, tableName AS STRING) AS VOID
        IF !DbCreate(fileSwap:NewFile, ToLegacySchema(newStruct))
            THROW Error{"Could not create staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        IF !DbUseArea(TRUE, "DBFVFP", fileSwap:NewFile, tempAlias, FALSE, FALSE)
            THROW Error{"Could not open staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        LOCAL savedAutoOrder := RuntimeState.AutoOrder AS LONG
        TRY
            SetDeleted(FALSE)
            RuntimeState.AutoOrder := 0
            IF !DbApp(fileSwap:OldFile)
                THROW Error{"Could not copy records while altering table: " + tableName}
            ENDIF
        FINALLY
            RuntimeState.AutoOrder := savedAutoOrder
            SetDeleted(savedDeleted)
        END TRY
        DbCloseArea(tempAlias)

        // The DBF record numbers are unchanged by DbApp, so an unaffected structural
        // CDX remains valid when copied beside the staged DBF.
        IF File.Exists(fileSwap:OldCdx)
            File.Copy(fileSwap:OldCdx, fileSwap:NewCdx)
            IF !DbUseArea(TRUE, "DBFVFP", fileSwap:NewFile, tempAlias, FALSE, FALSE)
                THROW Error{"Could not open staged CDX for rebuild: " + fileSwap:NewFile}
            ENDIF
            IF !OrdListRebuild()
                THROW Error{"Could not rebuild indexes for altered table: " + tableName}
            ENDIF
            DbCloseArea(tempAlias)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD SyncAlteredTableMetadata(table AS FoxAlterTableContext, ;
        oldFile AS STRING, linkedDbc AS STRING, index AS LONG, oldFields AS RddFieldInfo[], wasTemporary AS LOGIC, newStruct AS List<SqlFieldDefinition>, ;
        recordRules AS DatabasePropertyCollection) AS VOID
        IF !String.IsNullOrEmpty(linkedDbc)
            IF !DbUseArea(TRUE, "DBFVFP", oldFile, table:Name, FALSE, FALSE)
                THROW Error{"Could not reopen altered table: " + table:Name}
            ENDIF
            VAR reopened := SqlWorkarea.GetRddRequired(table:Name, "altered table")
            IF !(reopened IS XSharp.RDD.IVfpLinked VAR linkedTable)
                THROW Error{"The altered table driver cannot restore its DBC backlink"}
            ENDIF
            linkedTable:WriteBacklink(linkedDbc)
            IF !reopened:Flush()
                THROW Error{"Could not flush the altered table backlink"}
            ENDIF
            CloseMutationArea(table:Name)

            IF table:Mode == FoxAlterMode.AddColumn .OR. table:Mode == FoxAlterMode.DropColumn
                VAR database := XSharp.RDD.DbcManager.ActiveDatabase
                VAR registered := FindRegistrationByPath(database, oldFile)
                IF registered == NULL
                    THROW Error{"Could not find registration for altered table " + table:Name}
                ENDIF
                XSharp.RDD.DbcManager.ChangeTableFieldRegistration(database, registered:ObjectName, table:ColumnInfo:Alias, ;
                    IIF(table:Mode == FoxAlterMode.DropColumn, (INT)index, 0), ;
                    { => OpenAlteredTable(table, oldFile, oldFields, wasTemporary, newStruct, recordRules) })
                RETURN
            ENDIF
        ENDIF
        OpenAlteredTable(table, oldFile, oldFields, wasTemporary, newStruct, recordRules)
        RETURN

    PRIVATE STATIC METHOD OpenAlteredTable(table AS FoxAlterTableContext, oldFile AS STRING, ;
        oldFields AS RddFieldInfo[], wasTemporary AS LOGIC, newStruct AS List<SqlFieldDefinition>, ;
        recordRules AS DatabasePropertyCollection) AS VOID
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        IF !DbUseArea(TRUE, "DBFVFP", oldFile, table:Name, FALSE, FALSE)
            THROW Error{"Could not reopen altered table with updated metadata: " + table:Name}
        ENDIF
        LOCAL area := RuntimeState.Workareas:FindAlias(table:Name) AS DWORD
        LOCAL oRdd := RuntimeState.Workareas:GetRDD(area) AS IRdd
        IF oldFields != NULL .AND. oRdd IS XSharp.RDD.Workarea VAR newWorkarea
            FOREACH VAR field IN newWorkarea:_Fields
                LOCAL oldField := oldFields:FirstOrDefault({f => String.Equals(f:Name, field:Name, StringComparison.OrdinalIgnoreCase)}) AS RddFieldInfo
                IF oldField != NULL
                    field:Caption := oldField:Caption
                    IF wasTemporary .AND. oldField:HasProperties
                        field:Properties := oldField:Properties
                    ENDIF
                ELSEIF table:Mode == FoxAlterMode.AddColumn
                    field:Caption := column:Caption
                ENDIF
            NEXT
        ENDIF
        IF wasTemporary
            IF oRdd IS IVfpWriteRules VAR restoredRules
                restoredRules:RecordRuleProperties := recordRules
            ENDIF
            ApplyCursorFieldNames(oRdd, newStruct)
            oRdd:Info(DBI_ISTEMPORARY, TRUE)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IndexReferencesField(cFieldName AS STRING, cFieldAlias AS STRING) AS LOGIC
        LOCAL count := (LONG)OrdCount() AS LONG
        FOR LOCAL orderIndex := 1 AS LONG TO count
            LOCAL keyExpression := OrdKey(orderIndex):ToString() AS STRING
            LOCAL filterExpression := OrdFor(orderIndex):ToString() AS STRING
            IF FoxEmbeddedSQL.ExpressionReferencesField(keyExpression, cFieldName, cFieldAlias) .OR. ;
               FoxEmbeddedSQL.ExpressionReferencesField(filterExpression, cFieldName, cFieldAlias)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD ExpressionReferencesField(expression AS STRING, cFieldName AS STRING, cFieldAlias AS STRING) AS LOGIC
        IF String.IsNullOrWhiteSpace(expression)
            RETURN FALSE
        ENDIF
        LOCAL checkAlias := !String.IsNullOrEmpty(cFieldAlias) .AND. ;
            !String.Equals(cFieldAlias, cFieldName, StringComparison.OrdinalIgnoreCase) AS LOGIC
        VAR tokens := XSqlLexer{expression}:AllTokens()
        FOREACH VAR token IN tokens
            IF token:Type == XTokenType.ID .OR. ;
               (token:Type > XTokenType.FIRST_KEYWORD .AND. token:Type < XTokenType.LAST_KEYWORD)
                IF !String.IsNullOrEmpty(cFieldName) .AND. ;
                   String.Equals(token:Text, cFieldName, StringComparison.OrdinalIgnoreCase)
                    RETURN TRUE
                ENDIF
                IF checkAlias .AND. ;
                   String.Equals(token:Text, cFieldAlias, StringComparison.OrdinalIgnoreCase)
                    RETURN TRUE
                ENDIF
            ENDIF
        NEXT
        RETURN FALSE
END CLASS

