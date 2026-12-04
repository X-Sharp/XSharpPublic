//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING XSharp.Data
USING XSharp.Parsers
USING XSharp.Internal
USING XSharp.RDD
USING XSharp.RDD.Support
USING XSharp.Data.Query
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlDropTable(sTable AS STRING) AS LOGIC
    VAR areaScope := SqlWorkAreaScope.Capture()
    LOCAL tableAlias := System.IO.Path.GetFileNameWithoutExtension(AllTrim(sTable)) AS STRING
    TRY
        IF Used(tableAlias)
            DbCloseArea(tableAlias)
        ENDIF
        IF !XSharp.RDD.DbcManager.RemoveTable(AllTrim(sTable), TRUE, FALSE)
            THROW Error{"Could not drop table: " + sTable}
        ENDIF
        RETURN TRUE
    FINALLY
        areaScope:Restore()
    END TRY

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateView(sCommand AS STRING) AS LOGIC
    VAR parser := SQLParser.FromCommand(sCommand)
    IF !parser:ParseCreateViewStatement(OUT VAR viewContext)
        THROW Error{"Invalid CREATE VIEW command: " + parser:Error + CRLF + sCommand}
    ENDIF
    IF viewContext:HasUnsupportedRemoteOptions
        THROW Error{"CREATE VIEW currently supports local views without REMOTE, CONNECTION, or SHARE options"}
    ENDIF
    VAR context := FoxEmbeddedSQL.ParseSqlSelect(viewContext:SelectSql)
    LOCAL fields := List<STRING>{} AS List<STRING>
    IF context:FieldSelectionList != NULL
        FOREACH VAR selection IN context:FieldSelectionList
            IF !String.IsNullOrWhiteSpace(selection:Alias)
                fields:Add(selection:Alias)
            ELSEIF selection:Expression IS SqlNameExpressionContext VAR nameExpression .AND. ;
                   !String.IsNullOrWhiteSpace(nameExpression:Name) .AND. nameExpression:Name != "*"
                fields:Add(nameExpression:Name)
            ELSE
                fields:Add(FoxEmbeddedSQL.SqlExpressionToFieldName(selection:Expression))
            ENDIF
        NEXT
    ENDIF
    IF !XSharp.RDD.DbcManager.AddView(viewContext:Name, viewContext:SelectSql, fields)
        THROW Error{"Could not create view: " + viewContext:Name}
    ENDIF
    RETURN TRUE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlDropView(sView AS STRING) AS LOGIC
    VAR areaScope := SqlWorkAreaScope.Capture()
    LOCAL viewAlias := AllTrim(sView) AS STRING
    TRY
        IF Used(viewAlias)
            DbCloseArea(viewAlias)
        ENDIF
        IF !XSharp.RDD.DbcManager.RemoveView(viewAlias)
            THROW Error{"Could not drop view: " + viewAlias}
        ENDIF
        RETURN TRUE
    FINALLY
        areaScope:Restore()
    END TRY

[NeedsAccessToLocals(TRUE)];
FUNCTION __SqlUpdate(sCommand AS STRING) AS LOGIC
    VAR parser := SQLParser.FromCommand(sCommand)
    IF !parser:ParseUpdateStatement(OUT VAR updateContext)
        THROW Error{"Could not parse UPDATE command: " + parser:Error}
    ENDIF
    RETURN FoxEmbeddedSQL.ExecuteUpdate(updateContext)

[NeedsAccessToLocals(TRUE)];
FUNCTION __SqlDelete(sCommand AS STRING) AS LOGIC
    VAR parser := SQLParser.FromCommand(sCommand)
    IF !parser:ParseDeleteStatement(OUT VAR deleteContext)
        THROW Error{"Could not parse DELETE command: " + parser:Error}
    ENDIF
    RETURN FoxEmbeddedSQL.ExecuteDelete(deleteContext)

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertMemVar(sTable as STRING) AS LOGIC
    // FoxPro opens the table when needed and keeps it open
    // FoxPro only writes memvars that exist and also uses locals
    // Note that FoxPro does "optimistic" type conversions
    IF ! FoxEmbeddedSQL.OpenArea(sTable)
        return FALSE
    ENDIF
    DbAppend()
    local nMax    := FCount() as DWORD
    local nFld as DWORD
    FOR nFld := 1 to nMax
        var fName := FieldName(nFld)
        var uValue :=  XSharp.MemVar.GetSafe(fName)
        if uValue != nil
            FieldPut(nFld, FoxEmbeddedSQL.Convert(FieldGet(nFld), uValue))
        ENDIF
    NEXT
    DbUnLock()
    RETURN Used()


FUNCTION __SqlInsertFromObject(sTable as STRING, oValues as Object) AS Logic
    // FoxPro opens the table when needed and keeps it open
    // FoxPro enumerates the properties from the object and writes the properties that
    // have a name in the current area
    // Note that FoxPro does "optimistic" type conversions
    IF ! FoxEmbeddedSQL.OpenArea(sTable)
        return FALSE
    ENDIF
    DbAppend()
    if oValues IS XSharp.VFP.Empty VAR eValue
        var props := eValue:Properties
        foreach var prop in props
            var pos := FieldPos(prop:Name)
            IF pos > 0
                FieldPut(pos, FoxEmbeddedSQL.Convert(FieldGet(pos), prop:Value))
            endif
        next
    endif
    DbUnLock()
    RETURN Used()

FUNCTION __SqlInsertFromArray(sTable as STRING, aValues as ARRAY) AS LOGIC
    // FoxPro opens the table when needed and keeps it open
    // FoxPro walks the array and assigns values
    // Note that FoxPro does "optimistic" type conversions
    IF ! FoxEmbeddedSQL.OpenArea(sTable)
        return FALSE
    ENDIF
    DbAppend()
    local nMax := Min(FCount(), ALen(aValues)) as DWORD
    local nFld as DWORD
    FOR nFld := 1 to nMax
        FieldPut(nFld, FoxEmbeddedSQL.Convert(FieldGet(nFld), aValues[nFld]))
    NEXT
    DbUnLock()
    RETURN Used()

FUNCTION __SqlInsertValues(sTable as STRING, aFields as ARRAY, aValues as ARRAY) AS LOGIC
    // FoxPro opens the table when needed and keeps it open
    // what does foxpro do when aValues > # of fields
    // what does foxpro do when aValues < # of fields
    local i as DWORD
    local nMax as DWORD
    IF ! FoxEmbeddedSQL.OpenArea(sTable)
        return FALSE
    ENDIF
    IF ALen(aFields) == 0 .and. ALen(aValues) > 0
        nMax := ALen(aValues)
        aFields := ArrayNew(ALen(aValues))
        FOR i := 1 to nMax
            aFields[i] := FieldName(i)
        NEXT
    ELSE
        nMax := Min(ALen(aFields), ALen(aValues))
    ENDIF
    DbAppend()
    FOR i := 1 to nMax
        __FieldSet(aFields[i], aValues[i])
    NEXT
    DbUnLock()
    RETURN TRUE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlInsertFromSQL(cUdc AS STRING, sTable AS STRING, aFields AS ARRAY, sSelect AS STRING) AS LOGIC
    VAR areaScope := SqlWorkAreaScope.Capture()
    LOCAL resultAlias := SqlTemporaryNames.NewAlias("SQLINSERT") AS STRING
    LOCAL resultPath := "" AS STRING
    LOCAL insertedCount := 0 AS LONG

    TRY
        VAR selectContext := FoxEmbeddedSQL.ParseSqlSelect(sSelect)
        IF selectContext == NULL
            THROW Error{"Invalid SELECT clause in INSERT command: " + sSelect}
        ENDIF
        selectContext:TargetCursor := resultAlias
        FoxEmbeddedSQL.ExecuteSelect(selectContext)
        IF !Used(resultAlias)
            THROW Error{"INSERT SELECT did not produce a result cursor"}
        ENDIF
        resultPath := (resultAlias)->DbInfo(DBI_FULLPATH)

        IF !FoxEmbeddedSQL.OpenArea(sTable)
            THROW Error{"Could not open INSERT target: " + sTable}
        ENDIF

        LOCAL resultColumnCount := (resultAlias)->FCount() AS DWORD
        LOCAL targetColumnCount := IIF(ALen(aFields) > 0, ALen(aFields), FCount()) AS DWORD
        IF resultColumnCount != targetColumnCount
            THROW Error{"The number of SELECT values doesn't match the number of INSERT columns"}
        ENDIF

        LOCAL targetPositions := DWORD[]{targetColumnCount} AS DWORD[]
        FOR LOCAL columnIndex := 1 AS DWORD TO targetColumnCount
            LOCAL fieldName := IIF(ALen(aFields) > 0, (STRING)aFields[columnIndex], FieldName(columnIndex)) AS STRING
            targetPositions[columnIndex] := FieldPos(fieldName)
            IF targetPositions[columnIndex] == 0
                THROW Error{"INSERT target column not found: " + fieldName}
            ENDIF
        NEXT

        LOCAL rowCount := (LONG)(resultAlias)->RecCount() AS LONG
        IF rowCount > 0
            (resultAlias)->DbGoTop()
            FOR LOCAL rowIndex := 1 AS LONG TO rowCount
                LOCAL values := USUAL[]{resultColumnCount} AS USUAL[]
                FOR LOCAL columnIndex := 1 AS DWORD TO resultColumnCount
                    values[columnIndex] := (resultAlias)->FieldGet(columnIndex)
                NEXT

                DbSelectArea(sTable)
                DbAppend()
                FOR LOCAL columnIndex := 1 AS DWORD TO resultColumnCount
                    LOCAL targetPosition := targetPositions[columnIndex] AS DWORD
                    LOCAL targetValue := FieldGet(targetPosition) AS USUAL
                    LOCAL sourceValue := values[columnIndex] AS USUAL
                    IF sourceValue:IsNull
                        FieldPut(targetPosition, NULL)
                    ELSE
                        FieldPut(targetPosition, FoxEmbeddedSQL.Convert(targetValue, sourceValue))
                    ENDIF
                NEXT
                DbUnLock()
                insertedCount++

                IF rowIndex < rowCount
                    (resultAlias)->DbSkip(1)
                ENDIF
            NEXT
        ENDIF
        RuntimeState.Tally := insertedCount
        _TALLY := insertedCount
        RETURN TRUE
    FINALLY
        SqlTableFiles.CloseAndDeleteCursor(resultAlias, resultPath)
        areaScope:Restore()
    END TRY

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlAlterTable(sCommand as STRING) AS LOGIC
    var oContext := FoxEmbeddedSQL.ParseSqlAlter(sCommand)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.SqlAlterTable(oContext)
    endif
    RETURN FALSE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateCursor(sCommand as STRING) AS LOGIC
    var oContext := FoxEmbeddedSQL.ParseSqlCreate(sCommand, TRUE)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.CreateTableCursor(oContext)
    endif
    RETURN FALSE

[NeedsAccessToLocals(FALSE)];
FUNCTION __SqlCreateTable(sCommand as STRING) AS LOGIC
    // FoxPro creates the table and keeps it open
    var oContext := FoxEmbeddedSQL.ParseSqlCreate(sCommand, FALSE)
    if (oContext != NULL)
        RETURN FoxEmbeddedSQL.CreateTableCursor(oContext)
    endif
    THROW Error{"Syntax error in command: "+sCommand}

[NeedsAccessToLocals(TRUE)];
FUNCTION __SqlSelect(sCommand as STRING) AS VOID
    VAR areaScope := SqlWorkAreaScope.Capture()
    TRY
        VAR oContext := FoxEmbeddedSQL.ParseSqlSelect(sCommand)
        IF oContext != NULL
            IF !String.IsNullOrEmpty(oContext:TargetArray)
                FoxEmbeddedSQL.ExecuteSelectIntoTemporaryCursor(oContext, "SQLARRAY", ;
                    "SELECT INTO ARRAY did not produce a result cursor", TRUE, areaScope, ;
                    { cursorAlias => FoxEmbeddedSQL.CopySelectCursorToArray(cursorAlias, oContext:TargetArray) })
            ELSEIF !String.IsNullOrEmpty(oContext:TargetTable)
                FoxEmbeddedSQL.ExecuteSelectIntoTemporaryCursor(oContext, "SQLTABLE", ;
                    "SELECT INTO TABLE did not produce a result cursor", FALSE, areaScope, ;
                    { cursorAlias => FoxEmbeddedSQL.CopySelectCursorToTable(cursorAlias, oContext:TargetTable) })
            ELSE
                FoxEmbeddedSQL.ExecuteSelect(oContext)
                LOCAL finalAlias := IIF(String.IsNullOrEmpty(oContext:TargetCursor), ;
                    "QUERYRESULT", AllTrim(oContext:TargetCursor)) AS STRING
                IF !String.IsNullOrEmpty(oContext:TargetCursor) .AND. !oContext:TargetCursorReadWrite
                    LOCAL cursorArea := (DWORD)Select(finalAlias) AS DWORD
                    LOCAL cursorPath := (finalAlias)->DbInfo(DBI_FULLPATH) AS STRING
                    DbCloseArea(finalAlias)
                    IF cursorArea > 0
                        DbSelectArea(cursorArea)
                    ENDIF
                    IF !DbUseArea(cursorArea == 0, "DBFVFP", cursorPath, finalAlias, TRUE, TRUE)
                        THROW Error{"Could not reopen SELECT cursor as read-only: " + finalAlias}
                    ENDIF
                ENDIF
                IF Used(finalAlias)
                    DbSelectArea(finalAlias)
                    DbInfo(DBI_ISTEMPORARY, TRUE)
                    DbGoTop()
                ENDIF
            ENDIF
        ENDIF
    CATCH
        areaScope:Restore()
        THROW
    END TRY
    RETURN


INTERNAL CLASS SqlAlterFileSwapState
    INTERNAL OldFile AS STRING
    INTERNAL OldMemo AS STRING
    INTERNAL OldCdx AS STRING
    INTERNAL NewFile AS STRING
    INTERNAL NewMemo AS STRING
    INTERNAL NewCdx AS STRING
    INTERNAL BackupFile AS STRING
    INTERNAL BackupMemo AS STRING
    INTERNAL BackupCdx AS STRING
    INTERNAL OriginalMoved AS LOGIC
    INTERNAL MemoMoved AS LOGIC
    INTERNAL CdxMoved AS LOGIC
    INTERNAL ReplacementInstalled AS LOGIC
    INTERNAL Committed AS LOGIC

    INTERNAL CONSTRUCTOR(oldFile AS STRING, memoExt AS STRING, uniqueToken AS STRING)
        LOCAL directory := Path.GetDirectoryName(oldFile) AS STRING
        LOCAL dataExt := Path.GetExtension(oldFile) AS STRING
        LOCAL tempBase := Path.Combine(directory, "_SQLALT" + uniqueToken) AS STRING
        LOCAL backupBase := Path.Combine(directory, "_SQLBAK" + uniqueToken) AS STRING

        SELF:OldFile := oldFile
        SELF:OldMemo := Path.ChangeExtension(oldFile, memoExt)
        SELF:OldCdx := Path.ChangeExtension(oldFile, ".CDX")
        SELF:NewFile := Path.ChangeExtension(tempBase, dataExt)
        SELF:NewMemo := Path.ChangeExtension(tempBase, memoExt)
        SELF:NewCdx := Path.ChangeExtension(tempBase, ".CDX")
        SELF:BackupFile := Path.ChangeExtension(backupBase, dataExt)
        SELF:BackupMemo := Path.ChangeExtension(backupBase, memoExt)
        SELF:BackupCdx := Path.ChangeExtension(backupBase, ".CDX")
        RETURN

    INTERNAL METHOD InstallStagedFiles() AS VOID
        File.Move(SELF:OldFile, SELF:BackupFile)
        SELF:OriginalMoved := TRUE
        IF File.Exists(SELF:OldMemo)
            File.Move(SELF:OldMemo, SELF:BackupMemo)
            SELF:MemoMoved := TRUE
        ENDIF
        IF File.Exists(SELF:OldCdx)
            File.Move(SELF:OldCdx, SELF:BackupCdx)
            SELF:CdxMoved := TRUE
        ENDIF
        File.Move(SELF:NewFile, SELF:OldFile)
        SELF:ReplacementInstalled := TRUE
        IF File.Exists(SELF:NewMemo)
            File.Move(SELF:NewMemo, SELF:OldMemo)
        ENDIF
        IF File.Exists(SELF:NewCdx)
            File.Move(SELF:NewCdx, SELF:OldCdx)
        ENDIF
        RETURN

    INTERNAL METHOD CommitBackups() AS VOID
        SELF:Committed := TRUE
        TryDeleteFile(SELF:BackupFile)
        IF SELF:MemoMoved
            TryDeleteFile(SELF:BackupMemo)
        ENDIF
        IF SELF:CdxMoved
            TryDeleteFile(SELF:BackupCdx)
        ENDIF
        RETURN

    INTERNAL METHOD Rollback() AS VOID
        IF SELF:ReplacementInstalled
            DeleteIfExists(SELF:OldFile)
            DeleteIfExists(SELF:OldMemo)
            DeleteIfExists(SELF:OldCdx)
        ENDIF
        IF SELF:OriginalMoved .AND. File.Exists(SELF:BackupFile)
            File.Move(SELF:BackupFile, SELF:OldFile)
        ENDIF
        IF SELF:MemoMoved .AND. File.Exists(SELF:BackupMemo)
            File.Move(SELF:BackupMemo, SELF:OldMemo)
        ENDIF
        IF SELF:CdxMoved .AND. File.Exists(SELF:BackupCdx)
            File.Move(SELF:BackupCdx, SELF:OldCdx)
        ENDIF
        RETURN

    INTERNAL METHOD CleanupStagedFiles() AS VOID
        DeleteIfExists(SELF:NewFile)
        DeleteIfExists(SELF:NewMemo)
        DeleteIfExists(SELF:NewCdx)
        RETURN

    PRIVATE STATIC METHOD DeleteIfExists(filePath AS STRING) AS VOID
        IF !String.IsNullOrEmpty(filePath) .AND. File.Exists(filePath)
            File.Delete(filePath)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD TryDeleteFile(filePath AS STRING) AS VOID
        TRY
            DeleteIfExists(filePath)
        CATCH
            NOP
        END TRY
        RETURN
END CLASS

PARTIAL STATIC CLASS FoxEmbeddedSQL

    INTERNAL STATIC METHOD ExecuteSelectIntoTemporaryCursor(selectCtx AS FoxSelectContext, ;
        aliasPrefix AS STRING, missingCursorError AS STRING, restoreWorkArea AS LOGIC, ;
        areaScope AS SqlWorkAreaScope, consumer AS Action<STRING>) AS VOID
        LOCAL originalTargetCursor := selectCtx:TargetCursor AS STRING
        LOCAL tempCursor := SqlTemporaryNames.NewAlias(aliasPrefix) AS STRING
        LOCAL cursorPath := "" AS STRING
        TRY
            selectCtx:TargetCursor := tempCursor
            FoxEmbeddedSQL.ExecuteSelect(selectCtx)
            IF !Used(tempCursor)
                THROW Error{missingCursorError}
            ENDIF
            cursorPath := (STRING)(tempCursor)->DbInfo(DBI_FULLPATH)
            consumer(tempCursor)
        FINALLY
            SqlTableFiles.CloseAndDeleteCursor(tempCursor, cursorPath)
            selectCtx:TargetCursor := originalTargetCursor
            IF restoreWorkArea
                areaScope:Restore()
            ENDIF
        END TRY
        RETURN

    INTERNAL STATIC METHOD ExecuteDelete(deleteContext AS FoxDeleteContext) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        TRY
            IF deleteContext:JoinList:Count != 0
                THROW Error{"DELETE requires comma-separated sources"}
            ENDIF
            LOCAL targetAlias := AllTrim(deleteContext:TableName) AS STRING
            LOCAL sourceAlias := NULL AS STRING
            IF String.IsNullOrEmpty(targetAlias)
                IF deleteContext:TableList:Count != 1
                    THROW Error{"DELETE without an explicit target requires exactly one source"}
                ENDIF
                targetAlias := AllTrim(deleteContext:TableList[0])
            ELSE
                FOREACH VAR tableName IN deleteContext:TableList
                    VAR aliasName := AllTrim(tableName)
                    IF !String.Equals(aliasName, targetAlias, StringComparison.OrdinalIgnoreCase)
                        IF sourceAlias != NULL
                            THROW Error{"DELETE supports at most one source besides the target"}
                        ENDIF
                        sourceAlias := aliasName
                    ENDIF
                NEXT
            ENDIF

            IF !OpenArea(targetAlias)
                THROW Error{"Could not open DELETE target table: " + targetAlias}
            ENDIF
            LOCAL deletedCount AS LONG
            IF sourceAlias == NULL
                deletedCount := ExecuteSingleTableDelete(targetAlias, deleteContext:WhereClause)
            ELSE
                deletedCount := ExecuteSourceListDelete(targetAlias, sourceAlias, deleteContext:WhereClause)
            ENDIF

            RuntimeState.Tally := deletedCount
            _TALLY := deletedCount
            RETURN TRUE
        FINALLY
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD PositionVisibleSqlRecord(tableName AS STRING, recordNumber AS LONG, respectDeleted AS LOGIC) AS LOGIC
        DbSelectArea(tableName)
        DbGoto(recordNumber)
        RETURN !Eof() .AND. (!respectDeleted .OR. !Deleted())

    PRIVATE STATIC METHOD CollectPhysicalSqlRecords(tableName AS STRING, excludedRecord := 0 AS LONG) AS List<LONG>
        VAR records := List<LONG>{}
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL recordCount := (LONG)(tableName)->RecCount() AS LONG
        FOR LOCAL recordNumber := 1 AS LONG TO recordCount
            IF recordNumber != excludedRecord .AND. PositionVisibleSqlRecord(tableName, recordNumber, respectDeleted)
                records:Add(recordNumber)
            ENDIF
        NEXT
        RETURN records

    PRIVATE STATIC METHOD ExecuteSingleTableDelete(targetAlias AS STRING, whereClause AS SqlExpressionContext) AS LONG
        VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
        aliases[targetAlias] := targetAlias
        DbSelectArea(targetAlias)
        LOCAL finalRecord := (LONG)RecNo() AS LONG
        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL recordCount := (LONG)RecCount() AS LONG
        LOCAL predicate := NULL AS SqlExpressionPlan
        LOCAL candidates := NULL AS RecordBitmap
        LOCAL correlatedIn := NULL AS SqlCorrelatedInPlan
        LOCAL matchingRecords := NULL AS List<LONG>
        LOCAL subqueryResults := NULL AS SqlSubqueryResultStore
        VAR optimize := RuntimeState.Optimize .AND. SqlOptimizationsEnabled()

        IF whereClause != NULL
            VAR analysis := SqlExpressionAnalysis.Analyze(whereClause)
            IF analysis:ContainsSubquery
                ValidateNestedSubqueries(whereClause, aliases)
                ValidateDeleteCorrelation(whereClause, aliases, targetAlias)
                VAR correlated := HasCorrelatedInSubquery(whereClause, aliases)
                IF correlated
                    matchingRecords := List<LONG>{}
                    IF optimize .AND. UnwrapParens(whereClause) IS SqlSubqueryExpressionContext VAR inExpression .AND. ;
                       inExpression:IsIn() .AND. !inExpression:IsNegated
                        correlatedIn := TryCreateCorrelatedInPlan(inExpression, aliases, targetAlias)
                    ENDIF
                ENDIF
                IF correlatedIn == NULL
                    subqueryResults := SqlSubqueryResultStore{}
                    VAR preparationMode := IIF(correlated, SqlSubqueryPreparationMode.DeferCorrelated, ;
                        SqlSubqueryPreparationMode.ExecuteImmediately)
                    PrepareSubqueryExpression(whereClause, aliases, preparationMode, NULL, subqueryResults)
                ENDIF
            ELSEIF optimize .AND. recordCount > 0 .AND. !analysis:ContainsPotentiallyVolatileOperation
                VAR bitmap := QueryOptimizer.OptimizeQuery(whereClause, recordCount, aliases, TRUE)
                IF !bitmap:IsAllMatch()
                    candidates := bitmap
                ENDIF
            ENDIF
            IF correlatedIn == NULL
                predicate := SqlExpressionExecutor.CompilePredicate(whereClause, ;
                    SqlExpressionEvaluationContext{aliases, NULL, subqueryResults})
            ENDIF
        ENDIF

        LOCAL deletedCount := 0 AS LONG
        LOCAL recordNumber := 1 AS LONG
        DO WHILE recordNumber <= recordCount
            IF candidates != NULL
                recordNumber := candidates:NextMatch(recordNumber)
                IF recordNumber <= 0
                    EXIT
                ENDIF
            ENDIF
            IF PositionVisibleSqlRecord(targetAlias, recordNumber, respectDeleted)
                IF matchingRecords != NULL .AND. correlatedIn == NULL
                    PrepareSubqueryExpression(whereClause, aliases, SqlSubqueryPreparationMode.RefreshCorrelated, ;
                        NULL, subqueryResults)
                ENDIF
                VAR matches := IIF(correlatedIn != NULL, correlatedIn:Matches(), ;
                    predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                IF matches
                    IF matchingRecords != NULL
                        matchingRecords:Add(recordNumber)
                    ELSEIF DeleteSqlRecord(targetAlias, recordNumber)
                        deletedCount++
                        finalRecord := recordNumber
                    ENDIF
                ENDIF
            ENDIF
            recordNumber++
        ENDDO
        IF matchingRecords != NULL
            FOREACH VAR matchedRecord IN matchingRecords
                IF DeleteSqlRecord(targetAlias, matchedRecord)
                    deletedCount++
                    finalRecord := matchedRecord
                ENDIF
            NEXT
        ENDIF
        IF (targetAlias)->RecNo() != finalRecord
            DbGoto(finalRecord, targetAlias)
        ENDIF
        RETURN deletedCount

    PRIVATE STATIC METHOD ValidateDeleteCorrelation(expression AS SqlExpressionContext, ;
        aliases AS Dictionary<STRING,STRING>, targetAlias AS STRING) AS VOID
        IF expression IS SqlSubqueryExpressionContext VAR subqueryExpression .AND. ;
           HasExternalSubqueryReference(subqueryExpression:Subquery, aliases)
            VAR query := subqueryExpression:Subquery
            IF query:TableList:Count != 1 .OR. query:DerivedTables:Count != 0
                THROW Error{"Correlated DELETE subqueries require one base source"}
            ENDIF
            VAR source := (STRING)query:TableList[0]
            IF String.Equals(source, targetAlias, StringComparison.OrdinalIgnoreCase) .OR. ;
               (Used(source) .AND. Select(source) == Select(targetAlias)) .OR. ;
               String.Equals(Path.GetFileNameWithoutExtension(source), targetAlias, StringComparison.OrdinalIgnoreCase)
                THROW Error{"Correlated DELETE subqueries require a source distinct from the target"}
            ENDIF
        ENDIF
        expression:ForEachChild({ child => ValidateDeleteCorrelation(child, aliases, targetAlias) })
        RETURN

    PRIVATE STATIC METHOD DeleteSqlRecord(targetAlias AS STRING, recordNumber AS LONG) AS LOGIC
        DbSelectArea(targetAlias)
        IF RecNo() != recordNumber
            DbGoto(recordNumber)
        ENDIF
        RETURN __DbDelete()

    PRIVATE STATIC METHOD ExecuteSourceListDelete(targetAlias AS STRING, sourceAlias AS STRING, ;
        whereClause AS SqlExpressionContext) AS LONG
        IF !OpenArea(sourceAlias)
            THROW Error{"Could not open DELETE source table: " + sourceAlias}
        ENDIF

        LOCAL predicate := NULL AS SqlExpressionPlan
        IF whereClause != NULL
            IF SqlExpressionAnalysis.Analyze(whereClause):ContainsSubquery
                THROW Error{"DELETE with a separate source does not support WHERE subqueries"}
            ENDIF
            VAR aliases := Dictionary<STRING, STRING>{StringComparer.OrdinalIgnoreCase}
            aliases[targetAlias] := targetAlias
            aliases[sourceAlias] := sourceAlias
            predicate := SqlExpressionExecutor.CompilePredicate(whereClause, SqlExpressionEvaluationContext{aliases, NULL, NULL})
        ENDIF

        LOCAL respectDeleted := SetDeleted() AS LOGIC
        LOCAL targetRowCount := (LONG)(targetAlias)->RecCount() AS LONG
        LOCAL sourceRowCount := (LONG)(sourceAlias)->RecCount() AS LONG
        IF predicate == NULL .AND. !HasDeleteSourceMatch(sourceAlias, sourceRowCount, respectDeleted, NULL)
            RETURN 0
        ENDIF

        LOCAL deletedCount := 0 AS LONG
        FOR LOCAL targetRecord := 1 AS LONG TO targetRowCount
            IF PositionVisibleSqlRecord(targetAlias, targetRecord, respectDeleted) .AND. ;
               (predicate == NULL .OR. HasDeleteSourceMatch(sourceAlias, sourceRowCount, respectDeleted, predicate))
                DbSelectArea(targetAlias)
                IF RecNo() != targetRecord
                    DbGoto(targetRecord)
                ENDIF
                IF __DbDelete()
                    deletedCount++
                ENDIF
            ENDIF
        NEXT
        RETURN deletedCount

    PRIVATE STATIC METHOD HasDeleteSourceMatch(sourceAlias AS STRING, sourceRowCount AS LONG, ;
        respectDeleted AS LOGIC, predicate AS SqlExpressionPlan) AS LOGIC
        FOR LOCAL sourceRecord := 1 AS LONG TO sourceRowCount
            IF PositionVisibleSqlRecord(sourceAlias, sourceRecord, respectDeleted) .AND. ;
               (predicate == NULL .OR. predicate:Evaluate() == SqlTriState.True)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    STATIC METHOD CreateTableCursor(oTable AS FoxCreateTableContext) AS LOGIC
        IF oTable != NULL
            LOCAL aStruct AS ARRAY
            aStruct := {}
            // Build long-name list for DBC registration alongside the struct array
            VAR aLongNames := List<STRING>{}
            FOREACH col AS FoxColumnContext IN oTable:Columns
                // Position 5 = DBS_ALIAS: prefer the long field name from the SQL parser;
                // fall back to the (possibly truncated) physical name when no alias set.
                VAR cFieldAlias := IIF(String.IsNullOrEmpty(col:Alias), col:Name, col:Alias)
                VAR aField := {col:Name, ((Char)col:FieldType):ToString(), col:Length, col:Decimals, cFieldAlias, col:Flags}
                AAdd(aStruct, aField)
                aLongNames:Add(cFieldAlias)
            NEXT

            VAR cTable := oTable:Name
            VAR cAlias := Path.GetFileNameWithoutExtension(oTable:Name)
            IF oTable:IsCursor
                cTable := SqlTemporaryNames.NewTemporaryPath("", ".dbf")
                cAlias := oTable:Name
            ENDIF
            IF RuntimeState.Workareas:FindAlias(cAlias) != 0
                DbCloseArea(cAlias)
            ENDIF
            DbCreate(cTable, aStruct, "DBFVFP", TRUE, cAlias)
            // Compute the full absolute path from the SQL-parsed name and SET DEFAULT.
            // We cannot rely on FPathName() here because subsequent internal opens
            // (AddTable, Reload) shift the current work area before DbUseArea is called.
            LOCAL cFullPath := SqlTableFiles.ResolveTablePath(cTable) AS STRING
            DbCloseArea(cAlias)

            // Register the newly created table in the active DBC when it is a persistent
            // (non-cursor, non-FREE) table and a database is currently active.
            IF !oTable:IsCursor .AND. !oTable:Free
                VAR oActiveDbc := XSharp.RDD.DbcManager.ActiveDatabase
                IF oActiveDbc != NULL_OBJECT
                    VAR cTableLong := IIF(String.IsNullOrEmpty(oTable:LongName), ;
                        Path.GetFileNameWithoutExtension(cFullPath), oTable:LongName)
                    XSharp.RDD.DbcManager.AddTable(cFullPath, cTableLong, aLongNames)
                ENDIF
            ENDIF

            // Use the resolved absolute path and shared mode so the open succeeds
            // even when an exclusively-locked DBC is active in DbcDataSession.
            DbUseArea(TRUE, "DBFVFP", cFullPath, cAlias, TRUE, FALSE)
            FOR VAR nI := 1 TO oTable:Columns:Count
                VAR oCol := oTable:Columns[nI - 1]
                DbFieldInfo(DBS_CAPTION, nI, oCol:Caption)
            NEXT
            IF oTable:IsCursor
                DbInfo(DBI_ISTEMPORARY, TRUE)
            ENDIF
            RETURN TRUE
        ENDIF
        RETURN FALSE

    STATIC METHOD ParseSqlCreate(sCommand AS STRING, lCursor AS LOGIC) AS FoxCreateTableContext
        VAR parser := SQLParser.FromCommand(sCommand)
        LOCAL table AS FoxCreateTableContext
        IF lCursor
            IF !parser:ParseCreateCursor(OUT table)
                THROW Error{"Syntax error in command: " + parser:Error + CRLF + sCommand}
            ENDIF
        ELSE
            IF !parser:ParseCreateTable(OUT table)
                THROW Error{"Syntax error in command: " + parser:Error + CRLF + sCommand}
            ENDIF
        ENDIF
        RETURN table

    STATIC METHOD ParseSqlAlter(sCommand AS STRING) AS FoxAlterTableContext
        VAR parser := SQLParser.FromCommand(sCommand)
        VAR table := parser:ParseAlterTable()
        IF table == NULL
            THROW Error{parser:Error + " in command: " + sCommand}
        ENDIF
        RETURN table

    STATIC METHOD OpenArea(sTable AS STRING) AS LOGIC
        IF Used(sTable)
            RETURN DbSelectArea(sTable)
        ENDIF
        DbUseArea(TRUE, "DBFVFP", sTable, sTable, TRUE, FALSE)
        RETURN Used(sTable)

    STATIC METHOD Convert(currentVal AS USUAL, newVal AS USUAL) AS USUAL
        IF UsualType(currentVal) == UsualType(newVal)
            RETURN newVal
        ENDIF
        LOCAL oValue AS OBJECT
        oValue := __castclass(OBJECT, newVal)
        VAR sValue := oValue:ToString()
        SWITCH UsualType(currentVal)
        CASE __UsualType.Long
            IF Int32.TryParse(sValue, OUT VAR result)
                RETURN result
            ENDIF
            RETURN 0
        CASE __UsualType.Float
        CASE __UsualType.Currency
            IF Double.TryParse(sValue, OUT VAR result)
                RETURN result
            ENDIF
            RETURN 0.0
        CASE __UsualType.Date
            RETURN CToD(sValue)
        CASE __UsualType.String
        CASE __UsualType.Memo
            RETURN sValue
        CASE __UsualType.Binary
            RETURN (Binary)sValue
        END SWITCH
        RETURN NIL

    STATIC METHOD SqlAlterTable(table AS FoxAlterTableContext) AS LOGIC
        VAR areaScope := SqlWorkAreaScope.Capture()
        IF table == NULL
            THROW Error{"Invalid ALTER TABLE command"}
        ENDIF
        IF table:Mode == FoxAlterMode.AlterTable .OR. table:ColumnInfo == NULL
            THROW Error{"ALTER TABLE table rules are not supported yet: " + table:TableRules}
        ENDIF
        IF !FoxEmbeddedSQL.OpenArea(table:Name)
            THROW Error{"Table " + table:Name + " not found"}
        ENDIF

        LOCAL area := RuntimeState.Workareas:FindAlias(table:Name) AS DWORD
        IF area == 0
            THROW Error{"Table " + table:Name + " not found"}
        ENDIF
        LOCAL oRdd := RuntimeState.Workareas:GetRDD(area) AS IRdd
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        LOCAL index := oRdd:FieldIndex(column:Name) AS LONG
        LOCAL oldFields := NULL AS RddFieldInfo[]
        IF oRdd IS XSharp.RDD.Workarea VAR oldWorkarea
            oldFields := oldWorkarea:_Fields
        ENDIF

        LOCAL newStruct := BuildAlteredTableStructure(table, DbStruct(), index) AS ARRAY
        LOCAL linkedDbc := ValidateAlterTableLinkedDbc(oRdd) AS STRING

        LOCAL oldFile := (STRING)oRdd:Info(DBI_FULLPATH, NULL) AS STRING
        LOCAL memoExt := (STRING)oRdd:Info(DBI_MEMOEXT, NULL) AS STRING
        LOCAL uniquePart := SqlTemporaryNames.NewToken() AS STRING
        LOCAL tempAlias := SqlTemporaryNames.NewAliasWithToken("SQLALT", uniquePart) AS STRING
        VAR fileSwap := SqlAlterFileSwapState{oldFile, memoExt, uniquePart}
        LOCAL tableWasClosed := FALSE AS LOGIC

        TRY
            DbCloseArea(table:Name)
            tableWasClosed := TRUE

            StageAlteredTable(fileSwap, newStruct, tempAlias, table:Name)
            fileSwap:InstallStagedFiles()
            SyncAlteredTableMetadata(table, oldFile, linkedDbc, index, oldFields)

            fileSwap:CommitBackups()
            RETURN TRUE
        CATCH
            IF fileSwap:Committed
                THROW
            ENDIF
            IF Used(tempAlias)
                DbCloseArea(tempAlias)
            ENDIF
            IF Used(table:Name)
                DbCloseArea(table:Name)
            ENDIF
            fileSwap:Rollback()
            THROW
        FINALLY
            fileSwap:CleanupStagedFiles()
            IF tableWasClosed .AND. File.Exists(oldFile) .AND. !Used(table:Name)
                DbUseArea(TRUE, "DBFVFP", oldFile, table:Name, FALSE, FALSE)
            ENDIF
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD BuildAlteredTableStructure(table AS FoxAlterTableContext, ;
        oldStruct AS ARRAY, index AS LONG) AS ARRAY
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        LOCAL newStruct := AClone(oldStruct) AS ARRAY
        SWITCH table:Mode
        CASE FoxAlterMode.AddColumn
            IF index > 0
                THROW Error{"Column " + column:Name + " already exists"}
            ENDIF
            AAdd(newStruct, {column:Name, column:FieldTypeStr, column:Length, column:Decimals, column:Alias, column:Flags})
        CASE FoxAlterMode.DropColumn
            IF index == 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            IF FoxEmbeddedSQL.IndexReferencesField(column:Name, column:Alias)
                THROW Error{"The table changes cannot be performed because an index or filter expression uses column " + column:Name}
            ENDIF
            ADel(newStruct, (DWORD)index)
            ASize(newStruct, ALen(newStruct) - 1)
        CASE FoxAlterMode.AlterColumn
            IF index == 0
                THROW Error{"Column " + column:Name + " does not exist"}
            ENDIF
            newStruct[index] := {column:Name, column:FieldTypeStr, column:Length, column:Decimals, column:Alias, column:Flags}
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

    PRIVATE STATIC METHOD StageAlteredTable(fileSwap AS SqlAlterFileSwapState, ;
        newStruct AS ARRAY, tempAlias AS STRING, tableName AS STRING) AS VOID
        IF !DbCreate(fileSwap:NewFile, newStruct)
            THROW Error{"Could not create staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        IF !DbUseArea(TRUE, "DBFVFP", fileSwap:NewFile, tempAlias, FALSE, FALSE)
            THROW Error{"Could not open staged table for ALTER TABLE: " + fileSwap:NewFile}
        ENDIF
        IF !DbApp(fileSwap:OldFile)
            THROW Error{"Could not copy records while altering table: " + tableName}
        ENDIF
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
        oldFile AS STRING, linkedDbc AS STRING, index AS LONG, oldFields AS RddFieldInfo[]) AS VOID
        LOCAL column := table:ColumnInfo AS FoxColumnContext
        IF !DbUseArea(TRUE, "DBFVFP", oldFile, table:Name, FALSE, FALSE)
            THROW Error{"Could not reopen altered table: " + table:Name}
        ENDIF
        IF !String.IsNullOrEmpty(linkedDbc)
            LOCAL reopenedArea := RuntimeState.Workareas:FindAlias(table:Name) AS DWORD
            LOCAL reopenedRdd := RuntimeState.Workareas:GetRDD(reopenedArea) AS IRdd
            IF !(reopenedRdd IS XSharp.RDD.IVfpLinked VAR newLinkedTable)
                THROW Error{"The altered table driver cannot restore its DBC backlink"}
            ENDIF
            newLinkedTable:WriteBacklink(linkedDbc)
            reopenedRdd:Flush()

            IF table:Mode == FoxAlterMode.AddColumn .AND. ;
               !XSharp.RDD.DbcManager.AddTableField(table:Name, column:Alias)
                THROW Error{"Could not update DBC metadata for added field " + column:Alias}
            ELSEIF table:Mode == FoxAlterMode.DropColumn .AND. ;
                   !XSharp.RDD.DbcManager.RemoveTableField(table:Name, (INT)index)
                THROW Error{"Could not update DBC metadata for dropped field " + column:Name}
            ENDIF
        ENDIF

        DbCloseArea(table:Name)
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
                ELSEIF table:Mode == FoxAlterMode.AddColumn
                    field:Caption := column:Caption
                ENDIF
            NEXT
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

