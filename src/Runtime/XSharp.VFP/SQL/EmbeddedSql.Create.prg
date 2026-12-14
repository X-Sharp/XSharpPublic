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
BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL
    PRIVATE STATIC METHOD SchemaNumber(value AS USUAL) AS INT
        IF !value:IsNumeric .OR. (REAL8)value != (REAL8)(INT)value
            THROW CreateKeyError(47u, "Invalid numeric field definition")
        ENDIF
        RETURN (INT)value

    PRIVATE STATIC METHOD ReadArrayFieldType(col AS FoxColumnContext, descriptor AS STRING) AS STRING
        IF String.IsNullOrEmpty(descriptor) .OR. !"CVQNFIBYDTLMGW":Contains(descriptor:Substring(0, 1))
            THROW CreateKeyError(47u, "Invalid field type: " + col:Alias)
        ENDIF
        VAR kind := descriptor:Substring(0, 1)
        col:FieldType := RddFieldInfo.FindType(kind)
        IF descriptor:Length == 1
            RETURN kind
        ENDIF

        // RddFieldInfo deliberately ignores unknown flags. Reject malformed schema
        // input before decoding the same descriptors that DBSTRUCT produces.
        IF descriptor:Length < 3 .OR. descriptor[1] != c':' .OR. ;
           descriptor:Substring(2):Any({ flag => "0NB+ZEU":IndexOf(flag) < 0 })
            THROW CreateKeyError(47u, "Invalid field descriptor: " + descriptor)
        ENDIF
        VAR decoded := RddFieldInfo{col:Alias, descriptor, 0, 0}
        col:Flags := decoded:Flags
        RETURN kind

    PRIVATE STATIC METHOD ReadCreateArray(table AS FoxCreateTableContext, parser AS SQLParser) AS VOID
        IF !XSharp.MemVar.TryGet(table:ArrayName, OUT VAR source)
            THROW CreateKeyError(12u, "Variable not found: " + table:ArrayName)
        ENDIF
        IF !(source IS __FoxArray VAR fields) .OR. !fields:MultiDimensional .OR. ;
           fields:Rows < 1 .OR. fields:Rows > 255 .OR. fields:Columns < 4
            THROW CreateKeyError(47u, "Expected a field definition array")
        ENDIF
        VAR names := HashSet<STRING>{StringComparer.OrdinalIgnoreCase}
        FOR LOCAL row := 1 AS INT TO fields:Rows
            IF !fields[row, 1]:IsString .OR. !fields[row, 2]:IsString
                THROW CreateKeyError(47u, "Expected field name and type")
            ENDIF
            VAR col := FoxColumnContext{}
            col:Alias := fields[row, 1]:ToString():Trim()
            IF String.IsNullOrEmpty(col:Alias) .OR. col:Alias:Length > 128 .OR. !names:Add(col:Alias)
                THROW CreateKeyError(47u, "Invalid field name: " + col:Alias)
            ENDIF
            col:Name := col:Alias:Substring(0, Math.Min(10, col:Alias:Length))
            col:Caption := col:Alias
            VAR kind := ReadArrayFieldType(col, fields[row, 2]:ToString():Trim():ToUpperInvariant())
            col:Length := SchemaNumber(fields[row, 3])
            col:Decimals := SchemaNumber(fields[row, 4])
            IF col:Length < 0 .OR. col:Decimals < 0 .OR. col:Decimals > 18 .OR. ;
               ("CVQ":Contains(kind) .AND. (col:Length < 1 .OR. col:Length > 254 .OR. col:Decimals != 0)) .OR. ;
               ("NF":Contains(kind) .AND. (col:Length < 1 .OR. col:Length > 20 .OR. ;
                (col:Decimals > 0 .AND. col:Decimals + 2 > col:Length)))
                THROW CreateKeyError(47u, "Invalid field width or decimals: " + col:Alias)
            ENDIF
            IF (fields:Columns >= 5 .AND. !IsLogic(fields[row, 5])) .OR. ;
               (fields:Columns >= 6 .AND. !IsLogic(fields[row, 6]))
                THROW CreateKeyError(9u, "Invalid field flags")
            ENDIF
            IF fields:Columns >= 5 .AND. (LOGIC)fields[row, 5]
                col:Flags |= DBFFieldFlags.Nullable
            ENDIF
            IF fields:Columns >= 6 .AND. (LOGIC)fields[row, 6]
                col:Flags |= DBFFieldFlags.Binary
            ENDIF
            IF col:IsUnicode .AND. (col:FieldType != DbFieldType.Character .OR. col:IsBinary .OR. col:Length % 2 != 0)
                THROW CreateKeyError(47u, "Unicode requires a nonbinary character field with an even byte width")
            ENDIF
            IF fields:Columns >= 7 .AND. fields[row, 7]:IsString
                col:RuleExpression := fields[row, 7]:ToString()
            ENDIF
            IF fields:Columns >= 8 .AND. fields[row, 8]:IsString
                col:RuleText := fields[row, 8]:ToString()
            ENDIF
            IF fields:Columns >= 9 .AND. fields[row, 9]:IsString
                col:DefaultValue := fields[row, 9]:ToString()
            ENDIF
            IF fields:Columns >= 18
                IF !fields[row, 17]:IsNumeric .OR. !fields[row, 18]:IsNumeric
                    THROW CreateKeyError(9u, "Invalid AUTOINC definition")
                ENDIF
                col:StepValue := SchemaNumber(fields[row, 18])
                IF col:StepValue < 0 .OR. col:StepValue > 255
                    THROW CreateKeyError(47u, "Invalid AUTOINC step")
                ENDIF
                IF col:StepValue > 0
                    col:NextValue := SchemaNumber(fields[row, 17])
                    col:Flags |= DBFFieldFlags.AutoIncrement
                ENDIF
            ENDIF
            IF col:IsAutoIncrement .AND. col:StepValue == 0
                col:NextValue := 1
                col:StepValue := 1
            ENDIF
            col:Validate()
            table:Columns:Add(col)
        NEXT
        IF !parser:PrepareCreateColumns(table)
            THROW Error{parser:Error}
        ENDIF
        RETURN

    STATIC METHOD CreateTableCursor(oTable AS FoxCreateTableContext) AS LOGIC
        IF oTable != NULL
            SqlDatabaseAdapter.EnsureRuleEvaluatorRegistered()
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
            VAR fieldProperties := oTable:Columns:Select({col => DbcManager.BuildWriteRuleProperties(col:DefaultValue, col:RuleExpression, col:RuleText)}):ToArray()
            VAR recordProperties := DbcManager.BuildWriteRuleProperties(NULL, oTable:RuleExpression?:ToString(), oTable:RuleText)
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
                    SuspendMutationArea(previous, OUT restorePrevious, OUT oldTemporaryPath, OUT VAR _)
                ENDIF
                ownsAlias := TRUE
                IF !SqlDatabaseAdapter.CreateTableFile(cTable, fields, TRUE, cAlias, TRUE, IIF(oTable:HasCodePage, oTable:CodePage, -1))
                    SqlWorkarea.ThrowRddError("CREATE CURSOR", cAlias)
                ENDIF
                InitializeAutoIncrementColumns(oTable, cAlias)
                DbCloseArea(cAlias)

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
                    ApplyCursorFieldNames(rdd, fields)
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
            IF !String.IsNullOrWhiteSpace(key:FilterExpression)
                info:OrdCondInfo := DbOrderCondInfo{}
                info:OrdCondInfo:ForExpression := key:FilterExpression
                info:OrdCondInfo:Compile(rdd)
            ENDIF
            info:Collation := key:Collation
            RuntimeState.LastRddError := NULL
            SqlTableFileSwap.Check("create.tag", path)
            IF !rdd:OrderCreate(info)
                SqlWorkarea.ThrowRddError("CREATE key", rdd:Alias)
            ENDIF
        NEXT
        VAR noOrder := DbOrderInfo{}
        noOrder:Order := 0
        rdd:OrderListFocus(noOrder)
        RETURN

    PRIVATE STATIC METHOD CreatePersistentTable(table AS FoxCreateTableContext, ;
        fields AS List<SqlFieldDefinition>, longNames AS List<STRING>, fieldProperties AS DatabasePropertyCollection[], ;
        recordProperties AS DatabasePropertyCollection, keys AS List<FoxKeyContext>) AS VOID
        VAR path := SqlTableFiles.ResolveTablePath(table:Name)
        DbSchemaChange.CheckPending(path)
        VAR aliasName := Path.GetFileNameWithoutExtension(table:Name)
        VAR tableName := IIF(String.IsNullOrEmpty(table:LongName), aliasName, table:LongName)
        VAR database := DbcManager.ActiveDatabase
        IF database != NULL .AND. !table:Free
            DbTransactionManager.ThrowIfInTransaction("CREATE TABLE")
        ENDIF
        VAR primary := keys:FirstOrDefault({key => key:Primary})
        IF (database == NULL .OR. table:Free)
            IF keys:Any({key => !String.IsNullOrEmpty(key:ParentTable)})
                THROW CreateKeyError(1580u, "REFERENCES requires a database table")
            ENDIF
            IF primary != NULL
                THROW CreateKeyError(1580u, "PRIMARY KEY requires a database table")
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
            SqlDatabaseAdapter.FindRegistrationByPath(database, path) != NULL)
            THROW Error{"A database table already uses the name or path " + tableName}
        ENDIF
        IF primary != NULL
            recordProperties := DbcManager.BuildTableCatalogProperties(primary:Tag, recordProperties)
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
            IF !SqlDatabaseAdapter.CreateTableFile(swap:NewFile, fields, TRUE, stageAlias, TRUE, IIF(table:HasCodePage, table:CodePage, -1))
                SqlWorkarea.ThrowRddError("CREATE TABLE", table:Name)
            ENDIF
            SqlTableFileSwap.Check("create.stage", path)
            InitializeAutoIncrementColumns(table, stageAlias)
            IF swap:Durable .AND. keys:Count != 0
                CreateSqlTags(SqlWorkarea.GetRddRequired(stageAlias, "staged keys"), swap:NewFile, keys)
            ENDIF
            CloseMutationArea(stageAlias)

            VAR previous := SqlWorkarea.TryGetRdd(aliasName)
            IF previous != NULL
                SuspendMutationArea(previous, OUT restorePrevious, OUT oldTemporaryPath, OUT VAR _)
            ENDIF
            swap:Prepare(IIF(table:Free, NULL, database))
            swap:InstallStagedFiles()
            opening := TRUE
            LOCAL openResult := { =>
                OpenCreatedTable(table, path, aliasName)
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
            VAR path := DbcManager.ResolveTablePath(database, parent, parent:ObjectName)
            tag := ResolveParentTag(path, tag)
            relations:Add(DbcManager.BuildRelationCatalogProperties(key:Tag, parent:ObjectName, tag))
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
                opened := DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, path, aliasName, TRUE, TRUE)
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

    PRIVATE STATIC METHOD OpenCreatedTable(table AS FoxCreateTableContext, path AS STRING, aliasName AS STRING) AS VOID
        IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, path, aliasName, FALSE, FALSE)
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

    STATIC METHOD ParseSqlCreate(sCommand AS STRING, lCursor AS LOGIC) AS FoxCreateTableContext
        VAR parser := SQLParser.FromCommand(sCommand)
        LOCAL table AS FoxCreateTableContext
        IF !IIF(lCursor, parser:ParseCreateCursor(OUT table), parser:ParseCreateTable(OUT table))
            THROW Error{"Syntax error in command: " + parser:Error + CRLF + sCommand}
        ENDIF
        IF !String.IsNullOrEmpty(table:ArrayName)
            ReadCreateArray(table, parser)
        ENDIF
        RETURN table

END CLASS

END NAMESPACE
