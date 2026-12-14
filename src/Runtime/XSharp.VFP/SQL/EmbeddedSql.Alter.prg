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
    STATIC METHOD ParseSqlAlter(sCommand AS STRING) AS FoxAlterTableContext
        VAR parser := SQLParser.FromCommand(sCommand)
        VAR table := parser:ParseAlterTable()
        IF table == NULL
            THROW Error{parser:Error + " in command: " + sCommand}
        ENDIF
        RETURN table

    STATIC METHOD SqlAlterTable(table AS FoxAlterTableContext) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL oldFile := "" AS STRING
        LOCAL tempAlias := "" AS STRING
        LOCAL fileSwap := NULL AS SqlTableFileSwap
        LOCAL restorePrevious := NULL AS System.Action
        LOCAL opened := FALSE AS LOGIC
        LOCAL opening := FALSE AS LOGIC
        LOCAL targetAlias := "" AS STRING

        TRY
            IF table == NULL
                THROW Error{"Invalid ALTER TABLE command"}
            ENDIF
            IF !SqlDatabaseAdapter.OpenTable(table:Name, FALSE, OUT targetAlias, OUT opened)
                THROW Error{"Table " + table:Name + " not found"}
            ENDIF

            VAR oRdd := SqlWorkarea.TryGetRdd(targetAlias)
            IF oRdd == NULL
                THROW Error{"Table " + table:Name + " not found"}
            ENDIF
            IF DbTransactionManager.IsRddTransactable(oRdd)
                DbTransactionManager.ThrowIfInTransaction("ALTER TABLE")
            ENDIF
            LOCAL column := table:ColumnInfo AS FoxColumnContext
            IF !String.IsNullOrEmpty(column:Foreign)
                THROW Error{"ALTER TABLE REFERENCES is not supported"}
            ENDIF
            VAR linkedDbc := ValidateAlterTableLinkedDbc(oRdd)
            VAR codePage := Convert.ToInt32(oRdd:Info(DBI_CODEPAGE, NULL))
            VAR tableLevel := table:Mode == FoxAlterMode.AlterTable .OR. table:Key != NULL
            VAR index := IIF(tableLevel, 0, oRdd:FieldIndex(column:Name))
            VAR oldFields := SqlDatabaseAdapter.CaptureFieldSnapshot(oRdd)
            VAR newStruct := BuildAlteredTableStructure(table, ReadSqlSchema(oRdd), index)
            IF String.IsNullOrEmpty(linkedDbc) .AND. (table:ChangeDefault .OR. table:ChangeCheck .OR. ;
               (table:Key != NULL .AND. (table:Key:Primary .OR. table:Key:ParentTable != NULL)))
                THROW CreateKeyError(1580u, "Feature requires a database table")
            ENDIF
            VAR registration := IIF(String.IsNullOrEmpty(linkedDbc), NULL, SqlDatabaseAdapter.FindRegistrationByPath(DbcManager.ActiveDatabase, (STRING)oRdd:Info(DBI_FULLPATH, NULL)))
            IF registration != NULL
                registration:GetData()
            ENDIF
            IF table:Mode == FoxAlterMode.RenameColumn
                ValidateRename(oldFields, index, oRdd)
            ENDIF
            IF table:Key != NULL
                PrepareAlterKey(table, registration, oRdd)
            ENDIF
            IF table:ChangeCheck .AND. !String.IsNullOrEmpty(column:RuleExpression)
                ValidateAlterRule(table, oRdd)
            ENDIF

            oldFile := (STRING)oRdd:Info(DBI_FULLPATH, NULL)
            LOCAL memoExt := (STRING)oRdd:Info(DBI_MEMOEXT, NULL) AS STRING
            LOCAL uniquePart := SqlTemporaryNames.NewToken() AS STRING
            tempAlias := SqlTemporaryNames.NewAliasWithToken("SQLALT", uniquePart)

            VAR columnWriteProps := DbcManager.BuildWriteRuleProperties(column:DefaultValue, column:RuleExpression, column:RuleText)

            SuspendMutationArea(oRdd, OUT restorePrevious, OUT VAR temporaryPath, OUT VAR recordRules)
            VAR wasTemporary := !String.IsNullOrEmpty(temporaryPath)
            fileSwap := SqlTableFileSwap{oldFile, memoExt, uniquePart, "_SQLALT", !wasTemporary}
            IF String.IsNullOrEmpty(linkedDbc) .AND. !wasTemporary .AND. columnWriteProps != NULL .AND. ;
               (table:Mode == FoxAlterMode.AddColumn .OR. table:Mode == FoxAlterMode.AlterColumn)
                IF !String.IsNullOrWhiteSpace(column:RuleExpression)
                    THROW CreateKeyError(1580u, "CHECK requires a database table or cursor")
                ENDIF
                IF !String.IsNullOrWhiteSpace(column:DefaultValue)
                    THROW Error{"DEFAULT requires a database table or cursor"}
                ENDIF
            ENDIF

            USING VAR reservation := DbSchemaChange.ReserveTarget(oldFile)
            StageAlteredTable(fileSwap, newStruct, tempAlias, table, codePage, index)
            fileSwap:Prepare(IIF(String.IsNullOrEmpty(linkedDbc), NULL, DbcManager.ActiveDatabase))
            fileSwap:InstallStagedFiles()
            opening := TRUE
            SyncAlteredTableMetadata(table, targetAlias, oldFile, linkedDbc, index, oldFields, wasTemporary, newStruct, recordRules, columnWriteProps)
            fileSwap:CommitBackups(SqlWorkarea.TryGetRdd(targetAlias))
            areaScope:Restore()
            RETURN TRUE
        CATCH failure AS Exception
            IF fileSwap != NULL .AND. fileSwap:Committed
                THROW
            ENDIF
            IF opened
                restorePrevious := NULL
                opening := TRUE
            ENDIF
            RecoverTableMutation("ALTER TABLE", failure, fileSwap, tempAlias, ;
                IIF(String.IsNullOrEmpty(targetAlias), table?:Name, targetAlias), ;
                opening, restorePrevious, areaScope)
            IF failure:GetBaseException() IS IOException VAR io .AND. _AND(io:HResult, 65535) == 32
                THROW CreateKeyError(1705u, "File access is denied: " + oldFile)
            ENDIF
            THROW
        END TRY

    PRIVATE STATIC METHOD ValidateRename(fields AS RddFieldInfo[], index AS INT, rdd AS IRdd) AS VOID
        VAR field := fields[index]
        IF IndexReferencesField(field:Name, field:Alias)
            THROW CreateKeyError(1531u, "An index depends on " + field:Name)
        ENDIF
        FOREACH VAR other IN fields
            IF ExpressionReferencesField(other:RuleExpression, field:Name, field:Alias) .OR. ;
               ExpressionReferencesField(other:DefaultValue, field:Name, field:Alias)
                THROW Error{"A column expression depends on " + field:Name}
            ENDIF
        NEXT
        IF rdd IS IDbWriteRules VAR rules .AND. ;
           ExpressionReferencesField(rules:RecordRuleProperties?:GetValue<STRING>(DatabasePropertyType.RuleExpression), field:Name, field:Alias)
            THROW Error{"A table rule depends on " + field:Name}
        ENDIF
        RETURN

    PRIVATE STATIC METHOD ValidateAlterRule(table AS FoxAlterTableContext, rdd AS IRdd) AS VOID
        VAR predicate := CompileCheckPredicate(table:ColumnInfo:RuleExpression)
        IF table:NoValidate
            RETURN
        ENDIF
        VAR saved := rdd:RecNo
        TRY
            FOR LOCAL row := 1u AS DWORD TO rdd:RecCount
                IF !rdd:GoTo(row)
                    SqlWorkarea.ThrowRddError("ALTER CHECK", rdd:Alias)
                ENDIF
                VAR result := predicate()
                IF result != DBNull.Value .AND. !(result IS LOGIC VAR passed .AND. passed)
                    THROW CreateKeyError(IIF(table:Mode == FoxAlterMode.AlterTable, 1583u, 1582u), "Existing record violates CHECK")
                ENDIF
            NEXT
        FINALLY
            rdd:GoTo(saved)
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareAlterKey(table AS FoxAlterTableContext, registered AS DbcTable, rdd AS IRdd) AS VOID
        VAR key := table:Key
        VAR adding := table:Mode == FoxAlterMode.AddKey
        VAR primary := registered?:Properties:GetValue<STRING>(DatabasePropertyType.PrimaryKey)
        IF key:Primary
            IF adding .AND. !String.IsNullOrEmpty(primary)
                THROW Error{"Table already has a primary key"}
            ENDIF
            IF !adding
                key:Tag := primary
            ENDIF
        ELSEIF !adding .AND. String.Equals(primary, key:Tag, StringComparison.OrdinalIgnoreCase)
            THROW Error{"Use DROP PRIMARY KEY"}
        ENDIF
        IF adding
            IF String.IsNullOrEmpty(key:Tag) .AND. rdd:FieldIndex(key:Expression) > 0
                key:Tag := key:Expression
            ENDIF
            VAR definition := FoxCreateTableContext{}
            definition:Keys:Add(key)
            BuildCreateKeys(definition)
        ENDIF
        IF String.IsNullOrEmpty(key:Tag)
            THROW Error{"Missing index tag"}
        ENDIF
        VAR order := DbOrderInfo{}
        order:Order := key:Tag
        order:BagName := Path.ChangeExtension((STRING)rdd:Info(DBI_FULLPATH, NULL), ".cdx")
        VAR exists := rdd:OrderInfo(DBOI_NAME, order) IS STRING VAR actual .AND. ;
            String.Equals(actual, key:Tag, StringComparison.OrdinalIgnoreCase)
        VAR reuseTag := adding .AND. String.IsNullOrEmpty(key:Expression)
        IF reuseTag .AND. registered != NULL .AND. ;
           registered:Relations:Exists({ relation => String.Equals(relation:ChildTag, key:Tag, StringComparison.OrdinalIgnoreCase) })
            THROW Error{"Tag is already used by a relation"}
        ENDIF
        IF (adding .AND. !reuseTag) == exists
            THROW Error{"Unexpected index state for tag " + key:Tag}
        ENDIF
        IF !adding .AND. key:ParentTable == NULL .AND. !(LOGIC)rdd:OrderInfo(DbOrder_Info.DBOI_CANDIDATE, order)
            THROW Error{"Expected a candidate tag"}
        ENDIF
        IF registered != NULL .AND. !adding
            FOREACH VAR child IN registered:Database:Tables
                child:GetData()
                IF child:Relations:Exists({ relation => ;
                    String.Equals(relation:ParentTable, registered:ObjectName, StringComparison.OrdinalIgnoreCase) .AND. ;
                    String.Equals(relation:ParentTag, key:Tag, StringComparison.OrdinalIgnoreCase) })
                    THROW CreateKeyError(1577u, "Tag is referenced by a relation")
                ENDIF
            NEXT
        ENDIF
        RETURN

    PRIVATE STATIC METHOD BuildAlteredTableStructure(table AS FoxAlterTableContext, ;
        oldStruct AS SqlFieldDefinition[], index AS LONG) AS List<SqlFieldDefinition>
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        VAR newStruct := List<SqlFieldDefinition>{oldStruct}
        SWITCH table:Mode
        CASE FoxAlterMode.AlterTable
        CASE FoxAlterMode.AddKey
        CASE FoxAlterMode.DropKey
            RETURN newStruct
        CASE FoxAlterMode.ModifyColumn
        CASE FoxAlterMode.RenameColumn
            IF index <= 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            VAR original := oldStruct[index]
            VAR flags := original:Flags
            VAR physical := original:Name
            VAR logicalName := original:Alias
            IF table:ChangeNull
                flags &= _NOT(DBFFieldFlags.Nullable)
                IF column:IsNullable
                    IF flags:HasFlag(DBFFieldFlags.AutoIncrement)
                        THROW Error{"AUTOINC cannot be nullable"}
                    ENDIF
                    flags |= DBFFieldFlags.Nullable
                ENDIF
            ENDIF
            IF table:NewName != NULL
                logicalName := table:NewName
                physical := logicalName:Substring(0, Math.Min(10, logicalName:Length))
                FOREACH VAR other IN oldStruct
                    IF other != original .AND. (String.Equals(other:Name, physical, StringComparison.OrdinalIgnoreCase) .OR. ;
                       String.Equals(other:Alias, logicalName, StringComparison.OrdinalIgnoreCase))
                        THROW Error{"Duplicate column name: " + logicalName}
                    ENDIF
                NEXT
            ENDIF
            newStruct[index - 1] := SqlFieldDefinition{physical, original:Descriptor, original:Width, original:Decimals, logicalName, (LONG)flags}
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
        LOCAL linkedDbc := SqlDatabaseAdapter.GetLinkedCatalogPath(oRdd) AS STRING
        IF !String.IsNullOrEmpty(linkedDbc)
            LOCAL activeDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF activeDbc == NULL_OBJECT .OR. ;
               String.Compare(Path.GetFullPath(activeDbc:FileName), Path.GetFullPath(linkedDbc), TRUE) != 0
                THROW Error{"ALTER TABLE requires the linked DBC to be active: " + linkedDbc}
            ENDIF
        ENDIF
        RETURN linkedDbc

    PRIVATE STATIC METHOD StageAlteredTable(fileSwap AS SqlTableFileSwap, ;
        newStruct AS List<SqlFieldDefinition>, tempAlias AS STRING, table AS FoxAlterTableContext, codePage AS INT, index AS INT) AS VOID
        IF !SqlDatabaseAdapter.CreateTableFile(fileSwap:NewFile, newStruct, TRUE, tempAlias, FALSE, codePage)
            THROW Error{"Could not create staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        LOCAL newAutoInc := IIF(table:ColumnInfo != NULL .AND. table:ColumnInfo:IsAutoIncrement .AND. ;
            (table:Mode == FoxAlterMode.AddColumn .OR. table:Mode == FoxAlterMode.AlterColumn), table:ColumnInfo, NULL) AS FoxColumnContext
        SqlDatabaseAdapter.CopyTableRowsPreservingDeleted(fileSwap:OldFile, fileSwap:NewFile, tempAlias, newStruct, newAutoInc, IIF(table:NewName == NULL, 0, index))

        // Record numbers are preserved identically, so an unaffected structural CDX
        // remains valid when copied beside the staged DBF and rebuilt.
        IF File.Exists(fileSwap:OldCdx)
            SqlTableFileSwap.Check("alter.index", fileSwap:OldFile)
            IF fileSwap:Durable
                fileSwap:Preparation:CopyIndex(fileSwap:OldCdx)
            ELSE
                File.Copy(fileSwap:OldCdx, fileSwap:NewCdx)
            ENDIF
        ENDIF
        IF File.Exists(fileSwap:NewCdx) .OR. table:Key != NULL
            IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, fileSwap:NewFile, tempAlias, FALSE, FALSE)
                THROW Error{"Could not open staged CDX for rebuild: " + fileSwap:NewFile}
            ENDIF
            TRY
                VAR staged := SqlWorkarea.GetRddRequired(tempAlias, "ALTER TABLE index")
                IF File.Exists(fileSwap:NewCdx) .AND. !OrdListRebuild()
                    THROW Error{"Could not rebuild indexes for altered table: " + table:Name}
                ENDIF
                IF table:Mode == FoxAlterMode.AddKey .AND. !String.IsNullOrEmpty(table:Key:Expression)
                    ApplyCursorFieldNames(staged, newStruct)
                    CreateSqlTags(staged, fileSwap:NewFile, List<FoxKeyContext>{} { table:Key })
                ELSEIF table:Mode == FoxAlterMode.DropKey .AND. !table:SaveTag
                    VAR order := DbOrderInfo{}
                    order:Order := table:Key:Tag
                    order:BagName := fileSwap:NewCdx
                    IF !(staged IS IVfpSchemaIndex VAR schemaIndex) .OR. !schemaIndex:DropStagedKey(order)
                        SqlWorkarea.ThrowRddError("DROP key", tempAlias)
                    ENDIF
                ENDIF
            FINALLY
                CloseMutationArea(tempAlias)
            END TRY
        ENDIF
        RETURN

    PRIVATE STATIC METHOD SyncAlteredTableMetadata(table AS FoxAlterTableContext, targetAlias AS STRING, ;
        oldFile AS STRING, linkedDbc AS STRING, index AS LONG, oldFields AS RddFieldInfo[], wasTemporary AS LOGIC, ;
        newStruct AS List<SqlFieldDefinition>, recordRules AS DatabasePropertyCollection, ;
        columnWriteProps AS DatabasePropertyCollection) AS VOID
        IF !String.IsNullOrEmpty(linkedDbc)
            IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, oldFile, targetAlias, FALSE, FALSE)
                THROW Error{"Could not reopen altered table: " + targetAlias}
            ENDIF
            TRY
                VAR reopened := SqlWorkarea.GetRddRequired(targetAlias, "altered table")
                SqlDatabaseAdapter.WriteRelativeBacklink(reopened, linkedDbc)
            FINALLY
                CloseMutationArea(targetAlias)
            END TRY

            VAR database := DbcManager.ActiveDatabase
            VAR registered := SqlDatabaseAdapter.FindRegistrationByPath(database, oldFile)
            IF registered == NULL
                THROW Error{"Could not find registration for altered table " + table:Name}
            ENDIF
            IF table:Mode == FoxAlterMode.ModifyColumn .OR. table:Mode == FoxAlterMode.RenameColumn .OR. ;
               table:Mode == FoxAlterMode.AlterTable .OR. table:Key != NULL
                UpdateAlterRegistration(table, registered, index, { => ;
                    OpenAlteredTable(table, targetAlias, oldFile, oldFields, wasTemporary, newStruct, recordRules, columnWriteProps) })
                RETURN
            ENDIF
            IF table:Mode == FoxAlterMode.AddColumn .OR. table:Mode == FoxAlterMode.DropColumn
                DbcManager.ChangeTableFieldRegistration(database, registered:ObjectName, table:ColumnInfo:Alias, ;
                    IIF(table:Mode == FoxAlterMode.DropColumn, (INT)index, 0), ;
                    { => OpenAlteredTable(table, targetAlias, oldFile, oldFields, wasTemporary, newStruct, recordRules, columnWriteProps) }, ;
                    IIF(table:Mode == FoxAlterMode.AddColumn, columnWriteProps, NULL))
                RETURN
            ELSEIF table:Mode == FoxAlterMode.AlterColumn .AND. columnWriteProps != NULL
                DbcManager.UpdateTableFieldProperties(database, registered:ObjectName, (INT)index, columnWriteProps, ;
                    { => OpenAlteredTable(table, targetAlias, oldFile, oldFields, wasTemporary, newStruct, recordRules, columnWriteProps) })
                RETURN
            ENDIF
        ENDIF
        OpenAlteredTable(table, targetAlias, oldFile, oldFields, wasTemporary, newStruct, recordRules, columnWriteProps)
        RETURN

    PRIVATE STATIC METHOD UpdateAlterRegistration(table AS FoxAlterTableContext, registered AS DbcTable, ;
        index AS INT, reopen AS Action) AS VOID
        VAR key := table:Key
        LOCAL candidate := NULL AS STRING
        LOCAL relation := NULL AS DatabasePropertyCollection
        LOCAL retired := 0 AS INT
        registered:GetData()
        IF table:Mode == FoxAlterMode.AddKey
            IF key:Candidate
                candidate := key:Tag
            ENDIF
            IF !String.IsNullOrEmpty(key:ParentTable)
                relation := ResolveCreateRelations(registered:Database, List<FoxKeyContext>{} { key })[0]
            ENDIF
        ELSEIF table:Mode == FoxAlterMode.DropKey
            VAR child := registered:Relations:Find({ item => String.Equals(item:ChildTag, key:Tag, StringComparison.OrdinalIgnoreCase) })
            IF key:ParentTable != NULL
                IF child == NULL
                    THROW Error{"Foreign key not found"}
                ENDIF
                retired := child:ObjectID
            ELSE
                IF child != NULL
                    THROW Error{"Tag is used by a foreign key"}
                ENDIF
                VAR tag := registered:Indexes:Find({ item => String.Equals(item:ObjectName, key:Tag, StringComparison.OrdinalIgnoreCase) })
                IF tag != NULL
                    retired := tag:ObjectID
                ENDIF
            ENDIF
        ENDIF
        LOCAL updateProps := NULL AS Action<DatabasePropertyCollection>
        IF table:ChangeDefault .OR. table:ChangeCheck .OR. (key != NULL .AND. key:Primary)
            updateProps := { properties =>
                IF table:ChangeDefault
                    properties:Remove(DatabasePropertyType.DefaultValue)
                ENDIF
                IF table:ChangeCheck
                    properties:Remove(DatabasePropertyType.RuleExpression)
                    properties:Remove(DatabasePropertyType.RuleText)
                ENDIF
                VAR column := table:ColumnInfo
                VAR changes := DbcManager.BuildWriteRuleProperties(column:DefaultValue, column:RuleExpression, column:RuleText)
                IF changes != NULL
                    FOREACH VAR entry IN changes
                        properties:Add(entry:Key, entry:Value)
                    NEXT
                ENDIF
                IF key != NULL .AND. key:Primary
                    properties:Remove(DatabasePropertyType.PrimaryKey)
                    IF candidate != NULL
                        DbcManager.BuildTableCatalogProperties(candidate, properties)
                    ENDIF
                ENDIF
            }
        ENDIF
        DbcManager.AlterTableRegistration(registered:Database, registered:ObjectName, index, table:NewName, ;
            updateProps, candidate, relation, retired, reopen)
        RETURN

    PRIVATE STATIC METHOD OpenAlteredTable(table AS FoxAlterTableContext, targetAlias AS STRING, oldFile AS STRING, ;
        oldFields AS RddFieldInfo[], wasTemporary AS LOGIC, newStruct AS List<SqlFieldDefinition>, ;
        recordRules AS DatabasePropertyCollection, columnWriteProps AS DatabasePropertyCollection) AS VOID
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, oldFile, targetAlias, FALSE, FALSE)
            THROW Error{"Could not reopen altered table with updated metadata: " + targetAlias}
        ENDIF
        SqlTableFileSwap.Check("alter.open", oldFile)
        VAR oRdd := SqlWorkarea.GetRddRequired(targetAlias, "reopened altered table")
        SqlDatabaseAdapter.ApplyRestoredFieldMetadata(oRdd, oldFields, wasTemporary, ;
            IIF(table:Mode == FoxAlterMode.AddColumn, column:Name, NULL), ;
            IIF(table:Mode == FoxAlterMode.AddColumn, column:Caption, NULL), ;
            IIF(table:Mode == FoxAlterMode.AddColumn, columnWriteProps, NULL), ;
            IIF(table:Mode == FoxAlterMode.AlterColumn, column:Name, NULL), ;
            IIF(table:Mode == FoxAlterMode.AlterColumn, column:Caption, NULL), ;
            IIF(table:Mode == FoxAlterMode.AlterColumn, columnWriteProps, NULL))
        IF wasTemporary
            IF oRdd IS IDbWriteRules VAR restoredRules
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
            IF token:Type == XTokenType.ID .OR. token:Type:IsSqlKeyword()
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

END NAMESPACE
