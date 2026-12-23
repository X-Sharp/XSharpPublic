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
    STATIC METHOD ParseSqlAlter(sCommand AS STRING) AS FoxAlterTableContext
        VAR parser := SQLParser.FromCommand(sCommand)
        VAR table := parser:ParseAlterTable()
        IF table == NULL
            THROW SqlErrors.Create(SqlErrorCode.SyntaxError, parser:Error + " in command: " + sCommand)
        ENDIF
        ResolveAutoIncrement(table:ColumnInfo)
        RETURN table

    STATIC METHOD SqlAlterTable(table AS FoxAlterTableContext) AS LOGIC
        USING VAR checkedReads := DbStatementReads.BeginCheckedReads()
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
            IF !SqlDatabaseAdapter.OpenTable(table:Name, FALSE, OUT targetAlias, OUT opened, TRUE)
                THROW Error{"Table " + table:Name + " not found"}
            ENDIF

            VAR oRdd := SqlWorkarea.TryGetRdd(targetAlias)
            IF oRdd == NULL
                THROW Error{"Table " + table:Name + " not found"}
            ENDIF
            IF DbTransactionManager.IsRddTransactable(oRdd)
                DbTransactionManager.ThrowIfInTransaction("ALTER TABLE")
            ENDIF
            IF SqlCommandPolicy.RequiresFreeTables
                CheckSchemaTarget(oRdd, TRUE, TRUE)
            ENDIF
            LOCAL column := table:ColumnInfo AS FoxColumnContext
            VAR linkedDbc := ValidateAlterTableLinkedDbc(oRdd)
            VAR codePage := Convert.ToInt32(oRdd:Info(DBI_CODEPAGE, NULL))
            VAR tableLevel := table:Mode == FoxAlterMode.AlterTable .OR. table:Key != NULL
            VAR lookup := IIF(String.IsNullOrEmpty(column:Alias), column:Name, column:Alias)
            VAR index := IIF(tableLevel, 0, oRdd:FieldIndex(lookup))
            VAR oldFields := SqlFieldDefinition.CaptureFieldSnapshot(oRdd)
            VAR newStruct := BuildAlteredTableStructure(table, SqlCursorSchema.Read(oRdd), index)
            VAR change := SqlSchemaChange{table, newStruct}
            IF table:Mode == FoxAlterMode.AddColumn .OR. table:Mode == FoxAlterMode.AlterColumn
                change:Key := PrepareKeys(<FoxColumnContext>{column}, Enumerable.Empty<FoxKeyContext>(), FALSE):FirstOrDefault()
            ENDIF
            IF String.IsNullOrEmpty(linkedDbc) .AND. change:Key != NULL .AND. ;
               (change:Key:Primary .OR. change:Key:ParentTable != NULL)
                THROW SqlErrors.Create(SqlErrorCode.DatabaseTableRequired, "Feature requires a database table")
            ENDIF
            VAR registration := IIF(String.IsNullOrEmpty(linkedDbc), NULL, DbTableFileSwap.FindRegistrationByPath(DbcManager.ActiveDatabase, (STRING)oRdd:Info(DBI_FULLPATH, NULL)))
            IF !String.IsNullOrEmpty(linkedDbc) .AND. registration == NULL
                THROW Error{"Missing database registration for " + table:Name}
            ENDIF
            DbTableFileSwap.CheckRegistration((STRING)oRdd:Info(DBI_FULLPATH, NULL), registration)
            IF registration != NULL
                registration:GetData()
                IF table:Mode == FoxAlterMode.AlterColumn
                    ValidateRelationshipFields(registration, oRdd, oldFields[index], newStruct[index - 1])
                ENDIF
            ENDIF
            IF table:Mode == FoxAlterMode.RenameColumn
                ValidateRename(oldFields, index, oRdd)
            ENDIF
            IF change:Key != NULL
                PrepareAlterKey(change, registration, oRdd)
            ENDIF

            oldFile := (STRING)oRdd:Info(DBI_FULLPATH, NULL)
            LOCAL memoExt := (STRING)oRdd:Info(DBI_MEMOEXT, NULL) AS STRING
            LOCAL uniquePart := SqlTemporaryNames.NewToken() AS STRING
            tempAlias := SqlTemporaryNames.NewAliasWithToken("SQLALT", uniquePart)

            VAR wasTemporary := oRdd:Info(DBI_ISTEMPORARY, NULL) IS LOGIC VAR flag .AND. flag
            IF String.IsNullOrEmpty(linkedDbc) .AND. !wasTemporary .AND. ;
               (change:WriteProperties != NULL .OR. table:ChangeDefault .OR. table:ChangeCheck)
                THROW SqlErrors.Create(SqlErrorCode.DatabaseTableRequired, ;
                    "CHECK and DEFAULT require a database table or cursor")
            ENDIF

            SuspendMutationArea(oRdd, OUT restorePrevious, OUT VAR _, OUT VAR recordRules)
            fileSwap := SqlTableFileSwap{oldFile, memoExt, uniquePart, "_SQLALT", !wasTemporary}
            USING VAR reservation := DbSchemaChange.ReserveTarget(oldFile)
            StageAlteredTable(fileSwap, change, tempAlias, codePage, index)
            fileSwap:Prepare(IIF(String.IsNullOrEmpty(linkedDbc), NULL, DbcManager.ActiveDatabase))
            fileSwap:InstallStagedFiles()
            opening := TRUE
            SyncAlteredTableMetadata(change, targetAlias, oldFile, linkedDbc, index, oldFields, wasTemporary, recordRules)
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
            // The CDX sort writer wraps candidate violations in ERDD_SORT_END.
            IF failure IS RddError .AND. failure:GetBaseException() IS Error VAR cause .AND. ;
               (SqlErrorCode)cause:SubCode == SqlErrorCode.IndexUniquenessViolation
                THROW cause
            ENDIF
            IF failure:GetBaseException() IS IOException VAR io .AND. _AND(io:HResult, 65535) == 32
                THROW SqlErrors.Create(SqlErrorCode.FileAccessDenied, "File access is denied: " + oldFile)
            ENDIF
            THROW
        END TRY

    PRIVATE STATIC METHOD ValidateRename(fields AS RddFieldInfo[], index AS INT, rdd AS IRdd) AS VOID
        VAR field := fields[index]
        IF IndexReferencesField(field:Name, field:Alias)
            THROW SqlErrors.Create(SqlErrorCode.FieldReferencedByIndex, "An index depends on " + field:Name)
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
            LOCAL suffix := 0 AS INT
            DO WHILE newStruct:Exists({ field => String.Equals(field:Name, column:Name, StringComparison.OrdinalIgnoreCase) })
                VAR digits := suffix:ToString()
                column:Name := column:Alias:Substring(0, Math.Min(column:Alias:Length, 10 - digits:Length)) + digits
                suffix++
            ENDDO
            newStruct:Add(SqlFieldDefinition{column:Name, column:FieldTypeStr, column:Length, column:Decimals, column:Alias, (LONG)column:Flags})
        CASE FoxAlterMode.DropColumn
            IF index == 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            IF SqlEngine.IndexReferencesField(oldStruct[index]:Name, oldStruct[index]:Alias)
                THROW Error{"The table changes cannot be performed because an index or filter expression uses column " + column:Name}
            ENDIF
            newStruct:RemoveAt((INT)index - 1)
        CASE FoxAlterMode.AlterColumn
            IF index == 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            column:Name := oldStruct[index]:Name
            column:Alias := oldStruct[index]:Alias
            IF String.IsNullOrEmpty(column:Alias)
                column:Alias := column:Name
            ENDIF
            newStruct[(INT)index - 1] := SqlFieldDefinition{column:Name, column:FieldTypeStr, column:Length, column:Decimals, column:Alias, (LONG)column:Flags}
        OTHERWISE
            THROW Error{"Unsupported ALTER TABLE operation"}
        END SWITCH
        RETURN newStruct

    PRIVATE STATIC METHOD ValidateAlterTableLinkedDbc(oRdd AS IRdd) AS STRING
        LOCAL linkedDbc := SqlTableCatalog.GetLinkedCatalogPath(oRdd) AS STRING
        IF !String.IsNullOrEmpty(linkedDbc)
            LOCAL activeDbc := DbcManager.ActiveDatabase AS DbcDatabase
            IF activeDbc == NULL_OBJECT .OR. ;
               String.Compare(Path.GetFullPath(activeDbc:FileName), Path.GetFullPath(linkedDbc), TRUE) != 0
                THROW Error{"ALTER TABLE requires the linked DBC to be active: " + linkedDbc}
            ENDIF
        ENDIF
        RETURN linkedDbc

    PRIVATE STATIC METHOD OpenSchemaArea(path AS STRING, aliasName AS STRING, fields AS List<SqlFieldDefinition>) AS LOGIC
        // Structural expressions can use long field names before the backlink exists.
        RETURN CoreDb.UseArea(TRUE, SqlDatabaseAdapter.VfpDriver, path, aliasName, FALSE, FALSE, ;
            { rdd => SqlCursorSchema.ApplyFieldNames(rdd, fields) }, NULL)

    PRIVATE STATIC METHOD StageAlteredTable(fileSwap AS SqlTableFileSwap, ;
        change AS SqlSchemaChange, tempAlias AS STRING, codePage AS INT, index AS INT) AS VOID
        VAR table := change:Command
        VAR newStruct := change:Fields
        VAR key := change:Key
        IF !SqlTableFiles.CreateTableFile(fileSwap:NewFile, newStruct, TRUE, tempAlias, FALSE, codePage)
            THROW Error{"Could not create staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        CopyTableRowsPreservingDeleted(fileSwap:OldFile, fileSwap:NewFile, tempAlias, change, index)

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
        IF File.Exists(fileSwap:NewCdx) .OR. key != NULL
            IF !OpenSchemaArea(fileSwap:NewFile, tempAlias, newStruct)
                THROW Error{"Could not open staged CDX for rebuild: " + fileSwap:NewFile}
            ENDIF
            TRY
                VAR staged := SqlWorkarea.GetRddRequired(tempAlias, "ALTER TABLE index")
                IF change:ReplaceTag .OR. (table:Mode == FoxAlterMode.DropKey .AND. !change:SaveTag)
                    VAR order := DbOrderInfo{}
                    order:Order := key:Tag
                    order:BagName := fileSwap:NewCdx
                    IF !(staged IS IVfpSchemaIndex VAR schemaIndex) .OR. !schemaIndex:DropStagedKey(order)
                        SqlWorkarea.ThrowRddError("DROP key", tempAlias)
                    ENDIF
                ENDIF
                IF OrdCount() > 0 .AND. !OrdListRebuild()
                    THROW Error{"Could not rebuild indexes for altered table: " + table:Name}
                ENDIF
                IF key != NULL .AND. table:Mode != FoxAlterMode.DropKey .AND. !String.IsNullOrEmpty(key:Expression)
                    CreateSqlTags(staged, fileSwap:NewFile, List<FoxKeyContext>{} { key })
                ENDIF
            FINALLY
                CloseMutationArea(tempAlias, fileSwap:NewFile)
            END TRY
            fileSwap:SyncStagedIndex()
        ENDIF
        RETURN

    PRIVATE STATIC METHOD SyncAlteredTableMetadata(change AS SqlSchemaChange, targetAlias AS STRING, ;
        oldFile AS STRING, linkedDbc AS STRING, index AS LONG, oldFields AS RddFieldInfo[], wasTemporary AS LOGIC, ;
        recordRules AS DatabasePropertyCollection) AS VOID
        VAR table := change:Command
        LOCAL reopen := { => OpenAlteredTable(change, targetAlias, oldFile, oldFields, wasTemporary, index, recordRules) } AS Action
        IF !String.IsNullOrEmpty(linkedDbc)
            IF !OpenSchemaArea(oldFile, targetAlias, change:Fields)
                THROW Error{"Could not reopen altered table: " + targetAlias}
            ENDIF
            TRY
                VAR reopened := SqlWorkarea.GetRddRequired(targetAlias, "altered table")
                SqlTableCatalog.WriteRelativeBacklink(reopened, linkedDbc)
            FINALLY
                CloseMutationArea(targetAlias, oldFile)
            END TRY

            VAR database := DbcManager.ActiveDatabase
            VAR registered := DbTableFileSwap.FindRegistrationByPath(database, oldFile)
            IF registered == NULL
                THROW Error{"Could not find registration for altered table " + table:Name}
            ENDIF
            IF table:Mode == FoxAlterMode.DropColumn
                DbcManager.ChangeTableFieldRegistration(database, registered:ObjectName, NULL, index, reopen)
                RETURN
            ENDIF
            LOCAL updateRules := NULL AS Action<DatabasePropertyCollection>
            LOCAL updatePrimary := NULL AS Action<DatabasePropertyCollection>
            IF table:ChangeDefault .OR. table:ChangeCheck .OR. table:Mode == FoxAlterMode.AlterColumn
                updateRules := change:UpdateRules
            ENDIF
            IF change:Key != NULL .AND. change:Key:Primary
                updatePrimary := { properties =>
                    properties:Remove(DatabasePropertyType.PrimaryKey)
                    IF table:Mode != FoxAlterMode.DropKey
                        DbcManager.BuildTableCatalogProperties(change:Key:Tag, properties)
                    ENDIF
                }
            ENDIF
            DbcManager.AlterTableRegistration(database, registered:ObjectName, index, table:NewName, ;
                updateRules, change:Candidate, change:Relation, change:Retired, reopen, ;
                IIF(table:Mode == FoxAlterMode.AddColumn, table:ColumnInfo:Alias, NULL), change:WriteProperties, updatePrimary)
            RETURN
        ENDIF
        reopen()
        RETURN

    PRIVATE STATIC METHOD OpenAlteredTable(change AS SqlSchemaChange, targetAlias AS STRING, oldFile AS STRING, ;
        oldFields AS RddFieldInfo[], wasTemporary AS LOGIC, index AS INT, recordRules AS DatabasePropertyCollection) AS VOID
        VAR table := change:Command
        VAR column := table:ColumnInfo
        IF !OpenSchemaArea(oldFile, targetAlias, change:Fields)
            THROW Error{"Could not reopen altered table with updated metadata: " + targetAlias}
        ENDIF
        SqlTableFileSwap.Check("alter.open", oldFile)
        VAR oRdd := SqlWorkarea.GetRddRequired(targetAlias, "reopened altered table")
        SqlFieldDefinition.ApplyRestoredFieldMetadata(oRdd, oldFields, wasTemporary, ;
            IIF(table:Mode == FoxAlterMode.AddColumn, column:Name, NULL), ;
            IIF(table:Mode == FoxAlterMode.AddColumn, column:Caption, NULL), ;
            IIF(table:Mode == FoxAlterMode.AddColumn, change:WriteProperties, NULL))
        IF wasTemporary
            IF table:Mode == FoxAlterMode.AlterTable
                recordRules := change:UpdatedRules(recordRules)
            ELSEIF table:Mode == FoxAlterMode.ModifyColumn .OR. table:Mode == FoxAlterMode.AlterColumn
                oRdd:GetField(index):Properties := change:UpdatedRules(oldFields[index]:Properties)
            ELSEIF table:Mode == FoxAlterMode.RenameColumn
                oRdd:GetField(index):Properties := oldFields[index]:Properties
            ENDIF
            IF oRdd IS IDbWriteRules VAR restoredRules
                restoredRules:RecordRuleProperties := recordRules
            ENDIF
            SqlCursorSchema.ApplyFieldNames(oRdd, change:Fields)
            oRdd:Info(DBI_ISTEMPORARY, TRUE)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD IndexReferencesField(cFieldName AS STRING, cFieldAlias AS STRING) AS LOGIC
        LOCAL count := (LONG)OrdCount() AS LONG
        FOR LOCAL orderIndex := 1 AS LONG TO count
            LOCAL keyExpression := OrdKey(orderIndex):ToString() AS STRING
            LOCAL filterExpression := OrdFor(orderIndex):ToString() AS STRING
            IF SqlEngine.ExpressionReferencesField(keyExpression, cFieldName, cFieldAlias) .OR. ;
               SqlEngine.ExpressionReferencesField(filterExpression, cFieldName, cFieldAlias)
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
