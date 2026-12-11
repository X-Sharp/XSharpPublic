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
PARTIAL STATIC CLASS FoxEmbeddedSQL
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
                    SuspendMutationArea(previous, OUT restorePrevious, OUT oldTemporaryPath, OUT VAR _)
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
                SuspendMutationArea(previous, OUT restorePrevious, OUT oldTemporaryPath, OUT VAR _)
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

END CLASS
