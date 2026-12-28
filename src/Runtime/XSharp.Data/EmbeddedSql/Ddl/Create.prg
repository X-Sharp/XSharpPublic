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
BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    STATIC METHOD CreateTableCursor(oTable AS FoxCreateTableContext) AS LOGIC
        RETURN CreateTableCursor(oTable, SqlTableDriver.Vfp)

    STATIC METHOD CreateTableCursor(oTable AS FoxCreateTableContext, driver AS SqlTableDriver) AS LOGIC
        IF oTable == NULL
            RETURN FALSE
        ENDIF
        VAR creation := SqlCreateExecution{oTable}
        creation:Execute(driver)
        RETURN TRUE

    STATIC METHOD ParseSqlCreate(sCommand AS STRING, lCursor AS LOGIC, ;
        readFields AS Action<FoxCreateTableContext, USUAL>) AS FoxCreateTableContext
        VAR parser := SQLParser.FromCommand(sCommand)
        LOCAL table AS FoxCreateTableContext
        IF !IIF(lCursor, parser:ParseCreateCursor(OUT table), parser:ParseCreateTable(OUT table))
            THROW SqlErrors.Create(SqlErrorCode.SyntaxError, "Syntax error in command: " + parser:Error + CRLF + sCommand)
        ENDIF
        IF !String.IsNullOrEmpty(table:ArrayName)
            IF !XSharp.MemVar.TryGet(table:ArrayName, OUT VAR source)
                THROW SqlErrors.Create(SqlErrorCode.VariableNotFound, "Variable not found: " + table:ArrayName)
            ENDIF
            IF readFields == NULL
                SqlArrayColumns.ReadCreateArray(table, source)
            ELSE
                readFields(table, source)
            ENDIF
            IF !parser:PrepareCreateColumns(table)
                THROW Error{parser:Error}
            ENDIF
        ELSE
            FOREACH VAR column IN table:Columns
                SqlAutoIncrement.ResolveAutoIncrement(column)
            NEXT
        ENDIF
        RETURN table

END CLASS

INTERNAL SEALED PARTIAL CLASS SqlCreateExecution
    PRIVATE table AS FoxCreateTableContext
    PRIVATE fields AS List<SqlFieldDefinition>
    PRIVATE longNames AS List<STRING>
    PRIVATE keys AS List<FoxKeyContext>
    PRIVATE fieldProperties AS DatabasePropertyCollection[]
    PRIVATE recordProperties AS DatabasePropertyCollection

    INTERNAL CONSTRUCTOR(command AS FoxCreateTableContext)
        SELF:table := command
        SqlCommandPolicy.EnsureRuleEvaluatorRegistered()
        SELF:fields := List<SqlFieldDefinition>{table:Columns:Count}
        // Build long-name list for DBC registration alongside the struct array
        SELF:longNames := List<STRING>{}
        FOREACH col AS FoxColumnContext IN table:Columns
            // Position 5 = DBS_ALIAS: prefer the long field name from the SQL parser;
            // fall back to the (possibly truncated) physical name when no alias set.
            VAR cFieldAlias := IIF(String.IsNullOrEmpty(col:Alias), col:Name, col:Alias)
            fields:Add(SqlFieldDefinition{col:Name, ((Char)col:FieldType):ToString(), col:Length, col:Decimals, cFieldAlias, (LONG)col:Flags})
            longNames:Add(cFieldAlias)
        NEXT

        SELF:keys := SqlConstraints.PrepareKeys(table:Columns, table:Keys, table:IsCursor)
        SELF:fieldProperties := table:Columns:Select({col => DbcManager.BuildWriteRuleProperties(col:DefaultValue, col:RuleExpression, col:RuleText)}):ToArray()
        SELF:recordProperties := DbcManager.BuildWriteRuleProperties(NULL, table:RuleExpression?:ToString(), table:RuleText)
        RETURN

    INTERNAL METHOD Execute(driver AS SqlTableDriver) AS VOID
        IF table:IsCursor
            SELF:CreateCursor()
        ELSEIF driver:Factory != NULL
            IF !String.IsNullOrEmpty(table:LongName) .OR. table:HasCodePage .OR. keys:Count != 0 .OR. ;
                recordProperties != NULL .OR. fieldProperties:Any({properties => properties != NULL})
                THROW Error{"Custom storage requires a free table without keys, rules or CODEPAGE"}
            ENDIF
            SqlTableStage.PublishCustomTable(driver, table:Name, fields:ToArray(), NULL)
        ELSE
            SELF:CreatePersistentTable(driver)
        ENDIF
        RETURN

    PRIVATE METHOD ApplyCaptions() AS VOID
        FOR VAR index := 1 TO table:Columns:Count
            DbFieldInfo(DBS_CAPTION, index, table:Columns[index - 1]:Caption)
        NEXT
        RETURN
END CLASS

END NAMESPACE
