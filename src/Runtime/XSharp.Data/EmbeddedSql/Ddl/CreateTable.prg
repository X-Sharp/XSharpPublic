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

INTERNAL SEALED PARTIAL CLASS SqlCreateExecution
    PRIVATE METHOD CreatePersistentTable(driver AS SqlTableDriver) AS VOID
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
END CLASS

END NAMESPACE
