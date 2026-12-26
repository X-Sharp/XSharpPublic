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
    // Resolve options before opening or staging the target. Expressions see the
    // caller's current record, and a failed option must stop later evaluations.
    PRIVATE STATIC METHOD ResolveAutoIncrement(column AS FoxColumnContext) AS VOID
        IF !column:IsAutoIncrement
            RETURN
        ENDIF
        IF column:NextValueExpression != NULL
            column:NextValue := EvaluateAutoIncrement(column:NextValueExpression)
        ENDIF
        IF column:NextValue == Int32.MinValue
            THROW SqlErrors.Create(SqlErrorCode.NumericOverflow, "AUTOINC NEXTVALUE overflow")
        ENDIF
        IF column:StepExpression != NULL
            column:StepValue := EvaluateAutoIncrement(column:StepExpression)
        ENDIF
        IF column:StepValue < 1 .OR. column:StepValue > Byte.MaxValue
            THROW SqlErrors.Create(SqlErrorCode.InvalidFunctionArgument, "AUTOINC STEP must be between 1 and 255")
        ENDIF
        RETURN

    PRIVATE STATIC METHOD EvaluateAutoIncrement(expression AS SqlExpressionContext) AS LONG
        LOCAL value AS USUAL
        TRY
            VAR aliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
            VAR caller := RuntimeState.Workareas:CurrentWorkarea
            IF caller != NULL
                aliases:Add(caller:Alias, caller:Alias)
            ENDIF
            VAR context := SqlExpressionEvaluationContext{aliases}
            context:UseSqlComparison := FALSE
            value := SqlExpressionExecutor.CompileValue(expression, context):Value()
        CATCH failure AS Error
            IF failure:Gencode == EG_NOVAR .OR. failure:SubCode == EDB_FIELDNAME
                THROW SqlErrors.Create(SqlErrorCode.VariableNotFound, failure:Message)
            ENDIF
            THROW
        END TRY
        IF IsNil(value) .OR. value:IsNull .OR. !value:IsNumeric
            THROW SqlErrors.Create(SqlErrorCode.InvalidFunctionArgument, "AUTOINC requires a numeric value")
        ENDIF
        // VFP truncates to a signed 64-bit integer and keeps its low 32 bits.
        // Values outside that conversion's range yield zero on both targets.
        VAR number := Math.Truncate((REAL8)value)
        IF Double.IsNaN(number) .OR. Double.IsInfinity(number)
            THROW SqlErrors.Create(SqlErrorCode.NumericOverflow, "AUTOINC numeric overflow")
        ENDIF
        IF number >= 9223372036854775808.0 .OR. number < -9223372036854775808.0
            RETURN 0
        ENDIF
        BEGIN UNCHECKED
            RETURN (LONG)(INT64)number
        END UNCHECKED

    INTERNAL STATIC METHOD SchemaNumber(value AS USUAL) AS INT
        IF !value:IsNumeric .OR. (REAL8)value != (REAL8)(INT)value
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid numeric field definition")
        ENDIF
        RETURN (INT)value

    PRIVATE STATIC METHOD ReadArrayFieldType(col AS FoxColumnContext, descriptor AS STRING) AS VOID
        IF String.IsNullOrEmpty(descriptor) .OR. !"CVQNFIBYDTLMGW":Contains(descriptor:Substring(0, 1))
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field type: " + col:Alias)
        ENDIF
        VAR kind := descriptor:Substring(0, 1)
        col:FieldType := RddFieldInfo.FindType(kind)
        IF descriptor:Length == 1
            RETURN
        ENDIF

        // RddFieldInfo deliberately ignores unknown flags. Reject malformed schema
        // input before decoding the same descriptors that DBSTRUCT produces.
        IF descriptor:Length < 3 .OR. descriptor[1] != c':' .OR. ;
           descriptor:Substring(2):Any({ flag => "0NB+ZEU":IndexOf(flag) < 0 })
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field descriptor: " + descriptor)
        ENDIF
        VAR decoded := RddFieldInfo{col:Alias, descriptor, 0, 0}
        col:Flags := decoded:Flags
        RETURN

    INTERNAL STATIC METHOD ReadArrayColumn(names AS HashSet<STRING>, fieldName AS USUAL, fieldType AS USUAL, ;
        width AS USUAL, decimals AS USUAL) AS FoxColumnContext
        IF !fieldName:IsString .OR. !fieldType:IsString
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Expected field name and type")
        ENDIF
        VAR col := FoxColumnContext{}
        col:Alias := fieldName:ToString():Trim()
        IF String.IsNullOrEmpty(col:Alias) .OR. col:Alias:Length > 128 .OR. !names:Add(col:Alias)
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field name: " + col:Alias)
        ENDIF
        col:Name := col:Alias:Substring(0, Math.Min(10, col:Alias:Length))
        col:Caption := col:Alias
        ReadArrayFieldType(col, fieldType:ToString():Trim():ToUpperInvariant())
        col:Length := SchemaNumber(width)
        col:Decimals := SchemaNumber(decimals)
        IF !SqlFieldDefinition.ValidSize(col)
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field width or decimals: " + col:Alias)
        ENDIF
        RETURN col

    INTERNAL STATIC METHOD AddArrayColumn(table AS FoxCreateTableContext, col AS FoxColumnContext) AS VOID
        IF col:IsUnicode .AND. (col:FieldType != DbFieldType.Character .OR. col:IsBinary .OR. col:Length % 2 != 0)
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, ;
                "Unicode requires a nonbinary character field with an even byte width")
        ENDIF
        IF col:IsAutoIncrement .AND. col:StepValue == 0
            col:NextValue := 1
            col:StepValue := 1
        ENDIF
        col:Validate()
        table:Columns:Add(col)
        RETURN

    PRIVATE STATIC METHOD ReadCreateArray(table AS FoxCreateTableContext, source AS USUAL) AS VOID
        IF !IsArray(source)
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Expected a field definition array")
        ENDIF
        VAR fields := (ARRAY)source
        IF ALen(fields) < 1 .OR. ALen(fields) > 255
            THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Expected 1 to 255 field definitions")
        ENDIF
        VAR names := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR item IN fields:_internalList
            IF !IsArray(item)
                THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Expected a DbStruct row")
            ENDIF
            VAR row := (ARRAY)item
            VAR count := ALen(row)
            IF count < 4 .OR. count > 6 .OR. (count >= 5 .AND. !row[5]:IsString)
                THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid DbStruct row")
            ENDIF
            VAR col := ReadArrayColumn(names, row[1], row[2], row[3], row[4])
            IF count >= 5 .AND. !String.IsNullOrWhiteSpace((STRING)row[5])
                VAR fieldAlias := row[5]:ToString():Trim()
                IF fieldAlias:Length > 128 .OR. (!String.Equals(fieldAlias, col:Alias, StringComparison.OrdinalIgnoreCase) .AND. ;
                    !names:Add(fieldAlias))
                    THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid field alias: " + fieldAlias)
                ENDIF
                col:Alias := fieldAlias
                col:Caption := fieldAlias
            ENDIF
            IF count == 6
                // Accept the user field flags, excluding the internal system-column bit.
                VAR flags := SchemaNumber(row[6])
                IF _AND(flags, 0x7E) != flags
                    THROW SqlErrors.Create(SqlErrorCode.InvalidFieldDefinition, "Invalid DbStruct flags")
                ENDIF
                col:Flags |= (DBFFieldFlags)flags
            ENDIF
            AddArrayColumn(table, col)
        NEXT
        RETURN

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

            VAR keys := PrepareKeys(oTable:Columns, oTable:Keys, oTable:IsCursor)
            VAR fieldProperties := oTable:Columns:Select({col => DbcManager.BuildWriteRuleProperties(col:DefaultValue, col:RuleExpression, col:RuleText)}):ToArray()
            VAR recordProperties := DbcManager.BuildWriteRuleProperties(NULL, oTable:RuleExpression?:ToString(), oTable:RuleText)
            IF !oTable:IsCursor
                IF driver:Factory != NULL
                    IF !String.IsNullOrEmpty(oTable:LongName) .OR. oTable:HasCodePage .OR. keys:Count != 0 .OR. ;
                        recordProperties != NULL .OR. fieldProperties:Any({properties => properties != NULL})
                        THROW Error{"Custom storage requires a free table without keys, rules or CODEPAGE"}
                    ENDIF
                    PublishCustomTable(driver, oTable:Name, fields:ToArray(), NULL)
                    RETURN TRUE
                ENDIF
                CreatePersistentTable(oTable, fields, aLongNames, fieldProperties, recordProperties, keys, driver)
                RETURN TRUE
            ENDIF
            VAR cTable := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
            VAR cAlias := oTable:Name
            VAR areaScope := SqlWorkAreaScope.Capture()
            LOCAL cFullPath := SqlTableFiles.ResolveTablePath(cTable) AS STRING
            CheckAbsentCompanion(cFullPath)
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
                        VAR previousPath := CheckSchemaTarget(previous, TRUE, FALSE)
                        DbTableFileSwap.CheckRegistration(previousPath, NULL)
                    ENDIF
                    SuspendMutationArea(previous, OUT restorePrevious, OUT oldTemporaryPath, OUT VAR _)
                ENDIF
                ownsAlias := TRUE
                IF !SqlTableFiles.CreateTableFile(cTable, fields, TRUE, cAlias, TRUE, IIF(oTable:HasCodePage, oTable:CodePage, -1))
                    SqlWorkarea.ThrowRddError("CREATE CURSOR", cAlias)
                ENDIF
                InitializeAutoIncrementColumns(oTable, cAlias)
                CloseMutationArea(cAlias, cFullPath)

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
                    CompileCreateRules(rdd, oTable)
                    DbInfo(DBI_ISTEMPORARY, TRUE)
                    CreateSqlTags(rdd, cFullPath, keys)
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
            CheckNewTable(path, aliasName, driver:SwapMemoExtension)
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
        VAR relations := ResolveCreateRelations(database, keys, tableName)
        VAR areaScope := SqlWorkAreaScope.Capture()
        VAR token := SqlTemporaryNames.NewToken()
        IF driver != SqlTableDriver.Vfp .AND. (table:HasCodePage .OR. keys:Count != 0)
            THROW Error{"Explicit CODEPAGE and SQL keys require DBFVFP"}
        ENDIF
        VAR columns := driver:PrepareFields(fields)
        VAR swap := SqlTableFileSwap{path, driver:SwapMemoExtension, token, "_SQLCREATE"}
        VAR stageAlias := SqlTemporaryNames.NewAliasWithToken("SQLCREATE", token)
        LOCAL restorePrevious := NULL AS System.Action
        LOCAL oldTemporaryPath := "" AS STRING
        LOCAL opening := FALSE AS LOGIC
        TRY
            IF !SqlTableFiles.CreateTableFile(swap:NewFile, columns, driver, TRUE, stageAlias, TRUE, IIF(table:HasCodePage, table:CodePage, -1))
                SqlWorkarea.ThrowRddError("CREATE TABLE", table:Name)
            ENDIF
            VAR staged := SqlWorkarea.GetRddRequired(stageAlias, "staged table")
            driver:CheckStagedMemo(staged, swap:NewFile)
            SqlTableFileSwap.Check("create.stage", path)
            InitializeAutoIncrementColumns(table, stageAlias)
            SqlCursorSchema.ApplyFieldNames(staged, fields)
            CompileCreateRules(staged, table)
            IF swap:Durable .AND. keys:Count != 0
                CreateSqlTags(staged, swap:NewFile, keys)
            ENDIF
            CloseMutationArea(stageAlias, swap:NewFile)

            IF !SqlCommandPolicy.RequiresFreeTables
                VAR previous := SqlWorkarea.TryGetRdd(aliasName)
                IF previous != NULL
                    SuspendMutationArea(previous, OUT restorePrevious, OUT oldTemporaryPath, OUT VAR _)
                ENDIF
            ENDIF
            InstallNewTable(swap, IIF(table:Free, NULL, database), path, aliasName)
            opening := TRUE
            LOCAL openResult := { =>
                OpenCreatedTable(table, path, aliasName, driver)
                SqlTableFileSwap.Check("create.open", path)
                IF !swap:Durable .AND. keys:Count != 0
                    // The opened work area resolves DBC or physical field names in key expressions.
                    swap:CreatingIndex()
                    CreateSqlTags(SqlWorkarea.GetRddRequired(aliasName, "created table"), path, keys)
                ENDIF
            } AS System.Action
            IF database != NULL .AND. !table:Free
                DbcManager.ReplaceTableRegistration(database, NULL, path, tableName, longNames, openResult, fieldProperties, recordProperties, keys:Where({key => key:Candidate}):Select({key => key:Tag}):ToList(), relations)
            ELSE
                openResult()
            ENDIF
            swap:CommitBackups(SqlWorkarea.TryGetRdd(aliasName))
            IF !String.IsNullOrEmpty(oldTemporaryPath) .AND. ;
                !String.Equals(path, oldTemporaryPath, StringComparison.OrdinalIgnoreCase)
                SqlTableFiles.CloseAndDeleteCursor("", oldTemporaryPath)
            ENDIF
        CATCH failure AS Exception
            RecoverTableMutation("CREATE TABLE", failure, swap, stageAlias, aliasName, ;
                opening, restorePrevious, areaScope)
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
                ReadCreateArray(table, source)
            ELSE
                readFields(table, source)
            ENDIF
            IF !parser:PrepareCreateColumns(table)
                THROW Error{parser:Error}
            ENDIF
        ELSE
            FOREACH VAR column IN table:Columns
                ResolveAutoIncrement(column)
            NEXT
        ENDIF
        RETURN table

END CLASS

END NAMESPACE
