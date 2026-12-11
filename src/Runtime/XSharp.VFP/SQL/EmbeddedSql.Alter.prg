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
        LOCAL opening := FALSE AS LOGIC

        TRY
            IF table == NULL
                THROW Error{"Invalid ALTER TABLE command"}
            ENDIF
            IF table:Mode == FoxAlterMode.AlterTable .OR. table:ColumnInfo == NULL
                THROW Error{"ALTER TABLE table rules are not supported yet: " + table:TableRules}
            ENDIF
            IF !FoxEmbeddedSQL.OpenArea(table:Name)
                THROW Error{"Table " + table:Name + " not found"}
            ENDIF

            VAR oRdd := SqlWorkarea.TryGetRdd(table:Name)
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
            LOCAL oldFields := NULL AS RddFieldInfo[]
            IF oRdd IS XSharp.RDD.Workarea VAR oldWorkarea
                oldFields := oldWorkarea:_Fields
            ENDIF

            LOCAL newStruct := BuildAlteredTableStructure(table, ReadSqlSchema(oRdd), index) AS List<SqlFieldDefinition>
            LOCAL linkedDbc := ValidateAlterTableLinkedDbc(oRdd) AS STRING

            oldFile := (STRING)oRdd:Info(DBI_FULLPATH, NULL)
            LOCAL memoExt := (STRING)oRdd:Info(DBI_MEMOEXT, NULL) AS STRING
            LOCAL uniquePart := SqlTemporaryNames.NewToken() AS STRING
            tempAlias := SqlTemporaryNames.NewAliasWithToken("SQLALT", uniquePart)
            fileSwap := SqlTableFileSwap{oldFile, memoExt, uniquePart}

            SuspendMutationArea(oRdd, OUT restorePrevious, OUT VAR temporaryPath, OUT VAR recordRules)
            VAR wasTemporary := !String.IsNullOrEmpty(temporaryPath)
            StageAlteredTable(fileSwap, newStruct, tempAlias, table:Name)
            fileSwap:InstallStagedFiles()
            opening := TRUE
            SyncAlteredTableMetadata(table, oldFile, linkedDbc, index, oldFields, wasTemporary, newStruct, recordRules)
            fileSwap:CommitBackups()
            areaScope:Restore()
            RETURN TRUE
        CATCH failure AS Exception
            IF fileSwap != NULL .AND. fileSwap:Committed
                THROW
            ENDIF
            RecoverTableMutation("ALTER TABLE", failure, fileSwap, tempAlias, table:Name, ;
                opening, restorePrevious, areaScope)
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
        LOCAL linkedDbc := "" AS STRING
        IF oRdd IS XSharp.RDD.IVfpLinked VAR linkedTable
            linkedDbc := linkedTable:DbcName
        ENDIF
        IF !String.IsNullOrEmpty(linkedDbc)
            LOCAL activeDbc := XSharp.RDD.DbcManager.ActiveDatabase AS XSharp.RDD.DbcDatabase
            IF activeDbc == NULL_OBJECT .OR. ;
               String.Compare(Path.GetFullPath(activeDbc:FileName), Path.GetFullPath(linkedDbc), TRUE) != 0
                THROW Error{"ALTER TABLE requires the linked DBC to be active: " + linkedDbc}
            ENDIF
        ENDIF
        RETURN linkedDbc

    PRIVATE STATIC METHOD StageAlteredTable(fileSwap AS SqlTableFileSwap, ;
        newStruct AS List<SqlFieldDefinition>, tempAlias AS STRING, tableName AS STRING) AS VOID
        IF !DbCreate(fileSwap:NewFile, ToLegacySchema(newStruct))
            THROW Error{"Could not create staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        IF !DbUseArea(TRUE, "DBFVFP", fileSwap:NewFile, tempAlias, FALSE, FALSE)
            THROW Error{"Could not open staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        LOCAL savedDeleted := SetDeleted() AS LOGIC
        LOCAL savedAutoOrder := RuntimeState.AutoOrder AS LONG
        TRY
            SetDeleted(FALSE)
            RuntimeState.AutoOrder := 0
            IF !DbApp(fileSwap:OldFile)
                THROW Error{"Could not copy records while altering table: " + tableName}
            ENDIF
        FINALLY
            RuntimeState.AutoOrder := savedAutoOrder
            SetDeleted(savedDeleted)
        END TRY
        DbCloseArea(tempAlias)

        // The DBF record numbers are unchanged by DbApp, so an unaffected structural
        // CDX remains valid when copied beside the staged DBF.
        IF File.Exists(fileSwap:OldCdx)
            File.Copy(fileSwap:OldCdx, fileSwap:NewCdx)
            IF !DbUseArea(TRUE, "DBFVFP", fileSwap:NewFile, tempAlias, FALSE, FALSE)
                THROW Error{"Could not open staged CDX for rebuild: " + fileSwap:NewFile}
            ENDIF
            IF !OrdListRebuild()
                THROW Error{"Could not rebuild indexes for altered table: " + tableName}
            ENDIF
            DbCloseArea(tempAlias)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD SyncAlteredTableMetadata(table AS FoxAlterTableContext, ;
        oldFile AS STRING, linkedDbc AS STRING, index AS LONG, oldFields AS RddFieldInfo[], wasTemporary AS LOGIC, newStruct AS List<SqlFieldDefinition>, ;
        recordRules AS DatabasePropertyCollection) AS VOID
        IF !String.IsNullOrEmpty(linkedDbc)
            IF !DbUseArea(TRUE, "DBFVFP", oldFile, table:Name, FALSE, FALSE)
                THROW Error{"Could not reopen altered table: " + table:Name}
            ENDIF
            VAR reopened := SqlWorkarea.GetRddRequired(table:Name, "altered table")
            IF !(reopened IS XSharp.RDD.IVfpLinked VAR linkedTable)
                THROW Error{"The altered table driver cannot restore its DBC backlink"}
            ENDIF
            linkedTable:WriteBacklink(linkedDbc)
            IF !reopened:Flush()
                THROW Error{"Could not flush the altered table backlink"}
            ENDIF
            CloseMutationArea(table:Name)

            IF table:Mode == FoxAlterMode.AddColumn .OR. table:Mode == FoxAlterMode.DropColumn
                VAR database := XSharp.RDD.DbcManager.ActiveDatabase
                VAR registered := FindRegistrationByPath(database, oldFile)
                IF registered == NULL
                    THROW Error{"Could not find registration for altered table " + table:Name}
                ENDIF
                XSharp.RDD.DbcManager.ChangeTableFieldRegistration(database, registered:ObjectName, table:ColumnInfo:Alias, ;
                    IIF(table:Mode == FoxAlterMode.DropColumn, (INT)index, 0), ;
                    { => OpenAlteredTable(table, oldFile, oldFields, wasTemporary, newStruct, recordRules) })
                RETURN
            ENDIF
        ENDIF
        OpenAlteredTable(table, oldFile, oldFields, wasTemporary, newStruct, recordRules)
        RETURN

    PRIVATE STATIC METHOD OpenAlteredTable(table AS FoxAlterTableContext, oldFile AS STRING, ;
        oldFields AS RddFieldInfo[], wasTemporary AS LOGIC, newStruct AS List<SqlFieldDefinition>, ;
        recordRules AS DatabasePropertyCollection) AS VOID
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        IF !DbUseArea(TRUE, "DBFVFP", oldFile, table:Name, FALSE, FALSE)
            THROW Error{"Could not reopen altered table with updated metadata: " + table:Name}
        ENDIF
        LOCAL area := RuntimeState.Workareas:FindAlias(table:Name) AS DWORD
        LOCAL oRdd := RuntimeState.Workareas:GetRDD(area) AS IRdd
        IF oldFields != NULL .AND. oRdd IS XSharp.RDD.Workarea VAR newWorkarea
            FOREACH VAR field IN newWorkarea:_Fields
                LOCAL oldField := oldFields:FirstOrDefault({f => String.Equals(f:Name, field:Name, StringComparison.OrdinalIgnoreCase)}) AS RddFieldInfo
                IF oldField != NULL
                    field:Caption := oldField:Caption
                    IF wasTemporary .AND. oldField:HasProperties
                        field:Properties := oldField:Properties
                    ENDIF
                ELSEIF table:Mode == FoxAlterMode.AddColumn
                    field:Caption := column:Caption
                ENDIF
            NEXT
        ENDIF
        IF wasTemporary
            IF oRdd IS IVfpWriteRules VAR restoredRules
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
            IF token:Type == XTokenType.ID .OR. ;
               (token:Type > XTokenType.FIRST_KEYWORD .AND. token:Type < XTokenType.LAST_KEYWORD)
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
