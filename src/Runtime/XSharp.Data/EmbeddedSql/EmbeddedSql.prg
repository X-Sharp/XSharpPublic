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
USING XSharp.Data.Sql

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlSelectCommon(command AS STRING) AS VOID
    VAR area := SqlWorkAreaScope.Capture()
    VAR tally := RuntimeState.Tally
    USING VAR mode := SqlOpenAliasScope.Enter()
    TRY
        VAR context := SqlEngine.ParseSqlSelect(command)
        IF !String.IsNullOrEmpty(context:TargetArray) .OR. !String.IsNullOrEmpty(context:TargetTable)
            THROW Error{"Shared SELECT only supports cursor results"}
        ENDIF
        SqlEngine.SelectCursor(context)
    CATCH
        RuntimeState.Tally := tally
        area:Restore()
        THROW
    END TRY
    RETURN

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlUpdateCommon(command AS STRING) AS LOGIC
    USING VAR mode := SqlOpenAliasScope.Enter()
    RETURN SqlEngine.ExecuteUpdate(command)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlDeleteCommon(command AS STRING) AS LOGIC
    USING VAR mode := SqlOpenAliasScope.Enter()
    RETURN SqlEngine.ExecuteDelete(command)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertValuesCommon(target AS STRING, fields AS STRING[], values AS USUAL[]) AS LOGIC
    USING VAR mode := SqlOpenAliasScope.Enter()
    RETURN SqlEngine.InsertValues(SqlEngine.ResolveName(target), fields, values)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertSelectCommon(target AS STRING, fields AS STRING[], query AS STRING) AS LOGIC
    USING VAR mode := SqlOpenAliasScope.Enter()
    LOCAL tally := -1 AS LONG
    RETURN SqlEngine.InsertSelect(SqlEngine.ResolveName(target), fields, query, REF tally)

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STRUCTURE SqlOpenAliasScope IMPLEMENTS IDisposable
    PRIVATE previous AS LOGIC

    INTERNAL STATIC METHOD Enter() AS SqlOpenAliasScope
        VAR scope := SqlOpenAliasScope{}
        scope:previous := SqlDatabaseAdapter.OpenSourcesOnly
        SqlDatabaseAdapter.OpenSourcesOnly := TRUE
        RETURN scope

    PUBLIC METHOD Dispose() AS VOID
        SqlDatabaseAdapter.OpenSourcesOnly := SELF:previous
        RETURN
END STRUCTURE

INTERNAL PARTIAL STATIC CLASS SqlEngine
    INTERNAL STATIC METHOD ResolveName(nameSource AS STRING) AS STRING
        VAR parser := SQLParser.FromCommand(nameSource)
        IF !parser:ParseCommandName(OUT VAR name)
            THROW Error{"Invalid SQL name: " + nameSource + ". " + parser:Error}
        ENDIF
        RETURN name

    INTERNAL STATIC METHOD SelectCursor(oContext AS FoxSelectContext) AS VOID
        SqlEngine.ExecuteSelect(oContext)
        LOCAL finalAlias := IIF(String.IsNullOrEmpty(oContext:TargetCursor), ;
            "QUERYRESULT", AllTrim(oContext:TargetCursor)) AS STRING
        IF !String.IsNullOrEmpty(oContext:TargetCursor) .AND. !oContext:TargetCursorReadWrite
            VAR cursorRdd := SqlWorkarea.GetRddRequired(finalAlias, "SELECT read-only cursor")
            VAR cursorSchema := SqlEngine.ReadSqlSchema(cursorRdd)
            SqlDatabaseAdapter.ReopenCursorReadOnly(finalAlias, cursorSchema)
        ENDIF
        VAR finalRdd := SqlWorkarea.TryGetRdd(finalAlias)
        IF finalRdd != NULL
            SqlWorkarea.SelectAreaFast(finalRdd:Area)
            finalRdd:Info(DBI_ISTEMPORARY, TRUE)
            SqlWorkarea.GoTopChecked(finalRdd)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD CompileCheckPredicate(source AS STRING) AS Func<OBJECT>
        VAR expression := SQLParser.ParseStoredRule(source)
        IF expression == NULL
            THROW Error{"Invalid CHECK expression: " + source}
        ENDIF
        RETURN CompileCheckPredicate(expression)

    INTERNAL STATIC METHOD CompileCheckPredicate(expression AS SqlExpressionContext) AS Func<OBJECT>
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

    INTERNAL STATIC METHOD PositionVisibleSqlRecord(oRdd AS IRdd, recordNumber AS LONG, respectDeleted AS LOGIC) AS LOGIC
        SqlWorkarea.GoToChecked(oRdd, (DWORD)recordNumber)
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

END CLASS
END NAMESPACE
