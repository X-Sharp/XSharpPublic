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
        IF oTable != NULL
            SqlCommandPolicy.EnsureRuleEvaluatorRegistered()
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

            VAR keys := SqlConstraints.PrepareKeys(oTable:Columns, oTable:Keys, oTable:IsCursor)
            VAR fieldProperties := oTable:Columns:Select({col => DbcManager.BuildWriteRuleProperties(col:DefaultValue, col:RuleExpression, col:RuleText)}):ToArray()
            VAR recordProperties := DbcManager.BuildWriteRuleProperties(NULL, oTable:RuleExpression?:ToString(), oTable:RuleText)
            IF !oTable:IsCursor
                IF driver:Factory != NULL
                    IF !String.IsNullOrEmpty(oTable:LongName) .OR. oTable:HasCodePage .OR. keys:Count != 0 .OR. ;
                        recordProperties != NULL .OR. fieldProperties:Any({properties => properties != NULL})
                        THROW Error{"Custom storage requires a free table without keys, rules or CODEPAGE"}
                    ENDIF
                    SqlTableStage.PublishCustomTable(driver, oTable:Name, fields:ToArray(), NULL)
                    RETURN TRUE
                ENDIF
                CreatePersistentTable(oTable, fields, aLongNames, fieldProperties, recordProperties, keys, driver)
                RETURN TRUE
            ENDIF
            VAR cTable := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
            VAR cAlias := oTable:Name
            VAR areaScope := SqlWorkAreaScope.Capture()
            LOCAL cFullPath := SqlTableFiles.ResolveTablePath(cTable) AS STRING
            SqlTableMutation.CheckAbsentCompanion(cFullPath)
            DbTableFileSwap.CheckCompanions(cFullPath)
            LOCAL initialized := FALSE AS LOGIC
            LOCAL ownsAlias := FALSE AS LOGIC
            LOCAL restorePrevious := NULL AS System.Action
            LOCAL oldTemporaryPath := "" AS STRING
            LOCAL createFailure := NULL AS Exception
            TRY
                VAR previous := SqlWorkarea.TryGetRdd(cAlias)
                IF previous != NULL
                    IF SqlCommandPolicy.RequiresFreeTables
                        VAR previousPath := SqlTableMutation.CheckSchemaTarget(previous, TRUE, FALSE)
                        DbTableFileSwap.CheckRegistration(previousPath, NULL)
                    ENDIF
                    SqlTableMutation.SuspendMutationArea(previous, OUT restorePrevious, OUT oldTemporaryPath, OUT VAR _)
                ENDIF
                ownsAlias := TRUE
                IF !SqlTableFiles.CreateTableFile(cTable, fields, TRUE, cAlias, TRUE, IIF(oTable:HasCodePage, oTable:CodePage, -1))
                    SqlWorkarea.ThrowRddError("CREATE CURSOR", cAlias)
                ENDIF
                SqlAutoIncrement.InitializeAutoIncrementColumns(oTable, cAlias)
                SqlTableMutation.CloseMutationArea(cAlias, cFullPath)

                IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, cFullPath, cAlias, FALSE, FALSE)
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
                    SqlCursorSchema.ApplyFieldNames(rdd, fields)
                    SqlSchemaRules.CompileCreateRules(rdd, oTable)
                    DbInfo(DBI_ISTEMPORARY, TRUE)
                    SqlConstraints.CreateSqlTags(rdd, cFullPath, keys)
                    IF rdd IS IDbWriteRules VAR rules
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
                            SqlTableFiles.CloseAndDeleteCursor(cAlias, cFullPath)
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

    PRIVATE STATIC METHOD CreatePersistentTable(table AS FoxCreateTableContext, ;
        fields AS List<SqlFieldDefinition>, longNames AS List<STRING>, fieldProperties AS DatabasePropertyCollection[], ;
        recordProperties AS DatabasePropertyCollection, keys AS List<FoxKeyContext>, driver AS SqlTableDriver) AS VOID
        VAR path := SqlTableFiles.ResolveTablePath(table:Name)
        DbSchemaChange.CheckPending(path)
        VAR aliasName := Path.GetFileNameWithoutExtension(table:Name)
        VAR tableName := IIF(String.IsNullOrEmpty(table:LongName), aliasName, table:LongName)
        IF SqlCommandPolicy.RequiresFreeTables
            IF !String.IsNullOrEmpty(table:LongName)
                THROW Error{"NAME requires a database table"}
            ENDIF
            table:Free := TRUE
            SqlTableMutation.CheckNewTable(path, aliasName, driver:SwapMemoExtension)
        ENDIF
        VAR database := SqlCommandPolicy.ActiveDatabase
        IF database != NULL .AND. !table:Free
            DbTransactionManager.ThrowIfInTransaction("CREATE TABLE")
        ENDIF
        VAR primary := keys:FirstOrDefault({key => key:Primary})
        IF (database == NULL .OR. table:Free)
            IF keys:Any({key => !String.IsNullOrEmpty(key:ParentTable)})
                THROW SqlErrors.Create(SqlErrorCode.DatabaseTableRequired, "REFERENCES requires a database table")
            ENDIF
            IF primary != NULL
                THROW SqlErrors.Create(SqlErrorCode.DatabaseTableRequired, "PRIMARY KEY requires a database table")
            ENDIF
            IF recordProperties != NULL .OR. table:Columns:Any({col => !String.IsNullOrEmpty(col:RuleExpression)})
                THROW SqlErrors.Create(SqlErrorCode.DatabaseTableRequired, "CHECK requires a database table or cursor")
            ENDIF
            IF fieldProperties:Any({properties => properties != NULL})
                THROW Error{"DEFAULT requires a database table or cursor"}
            ENDIF
        ENDIF
        IF database != NULL .AND. ((!table:Free .AND. database:FindTable(tableName) != NULL) .OR. ;
            DbTableFileSwap.FindRegistrationByPath(database, path) != NULL)
            THROW Error{"A database table already uses the name or path " + tableName}
        ENDIF
        IF primary != NULL
            recordProperties := DbcManager.BuildTableCatalogProperties(primary:Tag, recordProperties)
        ENDIF
        SqlTableCatalog.ThrowIfTargetInTransaction("CREATE TABLE", IIF(table:Free, NULL, database), path, aliasName)
        DbTableFileSwap.CheckRegistration(path, NULL)
        aliasName := SqlDatabaseAdapter.DestinationAlias(aliasName, path)
        VAR relations := SqlConstraints.ResolveCreateRelations(database, keys, tableName)
        VAR publication := SqlTablePublication{}
        IF driver != SqlTableDriver.Vfp .AND. (table:HasCodePage .OR. keys:Count != 0)
            THROW Error{"Explicit CODEPAGE and SQL keys require DBFVFP"}
        ENDIF
        VAR columns := driver:PrepareFields(fields)
        TRY
            VAR swap := publication:Stage(path, driver:SwapMemoExtension, "SQLCREATE")
            VAR stageAlias := publication:StageAlias
            IF !SqlTableFiles.CreateTableFile(swap:NewFile, columns, driver, TRUE, stageAlias, TRUE, IIF(table:HasCodePage, table:CodePage, -1))
                SqlWorkarea.ThrowRddError("CREATE TABLE", table:Name)
            ENDIF
            VAR staged := SqlWorkarea.GetRddRequired(stageAlias, "staged table")
            driver:CheckStagedMemo(staged, swap:NewFile)
            SqlTableFileSwap.Check("create.stage", path)
            SqlAutoIncrement.InitializeAutoIncrementColumns(table, stageAlias)
            SqlCursorSchema.ApplyFieldNames(staged, fields)
            SqlSchemaRules.CompileCreateRules(staged, table)
            IF swap:Durable .AND. keys:Count != 0
                SqlConstraints.CreateSqlTags(staged, swap:NewFile, keys)
            ENDIF
            SqlTableMutation.CloseMutationArea(stageAlias, swap:NewFile)

            publication:SuspendPrevious(aliasName)
            publication:Install(IIF(table:Free, NULL, database), aliasName)
            LOCAL openResult := { =>
                OpenCreatedTable(table, path, aliasName, driver)
                SqlTableFileSwap.Check("create.open", path)
                IF !swap:Durable .AND. keys:Count != 0
                    // The opened work area resolves DBC or physical field names in key expressions.
                    swap:CreatingIndex()
                    SqlConstraints.CreateSqlTags(SqlWorkarea.GetRddRequired(aliasName, "created table"), path, keys)
                ENDIF
            } AS System.Action
            IF database != NULL .AND. !table:Free
                DbcManager.ReplaceTableRegistration(database, NULL, path, tableName, longNames, openResult, fieldProperties, recordProperties, keys:Where({key => key:Candidate}):Select({key => key:Tag}):ToList(), relations)
            ELSE
                openResult()
            ENDIF
            publication:Commit(aliasName)
        CATCH failure AS Exception
            publication:Recover("CREATE TABLE", failure, aliasName)
            THROW
        END TRY
        RETURN

    PRIVATE STATIC METHOD OpenCreatedTable(table AS FoxCreateTableContext, path AS STRING, aliasName AS STRING, driver AS SqlTableDriver) AS VOID
        IF !DbUseArea(TRUE, driver:Name, path, aliasName, FALSE, FALSE)
            THROW Error{"Could not reopen " + table:Name}
        ENDIF
        FOR VAR index := 1 TO table:Columns:Count
            DbFieldInfo(DBS_CAPTION, index, table:Columns[index - 1]:Caption)
        NEXT
        RETURN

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

END NAMESPACE
