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
            IF table:Mode == FoxAlterMode.AlterTable .OR. table:ColumnInfo == NULL
                THROW Error{"ALTER TABLE table rules are not supported yet: " + table:TableRules}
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
            LOCAL index := oRdd:FieldIndex(column:Name) AS LONG
            LOCAL oldFields := SqlDatabaseAdapter.CaptureFieldSnapshot(oRdd) AS RddFieldInfo[]
            LOCAL newStruct := BuildAlteredTableStructure(table, ReadSqlSchema(oRdd), index) AS List<SqlFieldDefinition>
            LOCAL linkedDbc := ValidateAlterTableLinkedDbc(oRdd) AS STRING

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
            StageAlteredTable(fileSwap, newStruct, tempAlias, table)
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

    PRIVATE STATIC METHOD BuildAlteredTableStructure(table AS FoxAlterTableContext, ;
        oldStruct AS SqlFieldDefinition[], index AS LONG) AS List<SqlFieldDefinition>
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        VAR newStruct := List<SqlFieldDefinition>{oldStruct}
        SWITCH table:Mode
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
        newStruct AS List<SqlFieldDefinition>, tempAlias AS STRING, table AS FoxAlterTableContext) AS VOID
        IF !SqlDatabaseAdapter.CreateTableFile(fileSwap:NewFile, newStruct, TRUE, tempAlias, FALSE)
            THROW Error{"Could not create staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        LOCAL newAutoInc := IIF(table:ColumnInfo != NULL .AND. table:ColumnInfo:IsAutoIncrement .AND. ;
            (table:Mode == FoxAlterMode.AddColumn .OR. table:Mode == FoxAlterMode.AlterColumn), table:ColumnInfo, NULL) AS FoxColumnContext
        SqlDatabaseAdapter.CopyTableRowsPreservingDeleted(fileSwap:OldFile, fileSwap:NewFile, tempAlias, newStruct, newAutoInc)

        // Record numbers are preserved identically, so an unaffected structural CDX
        // remains valid when copied beside the staged DBF and rebuilt.
        IF File.Exists(fileSwap:OldCdx)
            SqlTableFileSwap.Check("alter.index", fileSwap:OldFile)
            IF fileSwap:Durable
                fileSwap:Preparation:CopyIndex(fileSwap:OldCdx)
            ELSE
                File.Copy(fileSwap:OldCdx, fileSwap:NewCdx)
            ENDIF
            IF !DbUseArea(TRUE, SqlDatabaseAdapter.VfpDriver, fileSwap:NewFile, tempAlias, FALSE, FALSE)
                THROW Error{"Could not open staged CDX for rebuild: " + fileSwap:NewFile}
            ENDIF
            TRY
                IF !OrdListRebuild()
                    THROW Error{"Could not rebuild indexes for altered table: " + table:Name}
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
