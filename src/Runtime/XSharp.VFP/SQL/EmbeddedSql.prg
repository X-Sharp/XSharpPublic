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
    DbTransactionManager.ThrowIfInTransaction("CREATE VIEW")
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
    DbTransactionManager.ThrowIfInTransaction("DROP VIEW")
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

PARTIAL STATIC CLASS FoxEmbeddedSQL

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

    STATIC METHOD OpenArea(sTable AS STRING) AS LOGIC
        IF Used(sTable)
            RETURN DbSelectArea(sTable)
        ENDIF
        DbUseArea(TRUE, "DBFVFP", sTable, sTable, TRUE, FALSE)
        RETURN Used(sTable)

END CLASS
