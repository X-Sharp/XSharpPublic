//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD ExecuteOuterJoinSelect(source AS FoxSelectContext, ;
        workAreaSnapshot AS Dictionary<STRING,LONG>) AS VOID
        LOCAL temporaryAliases := List<STRING>{} AS List<STRING>
        LOCAL temporaryPaths := List<STRING>{} AS List<STRING>
        LOCAL sourceSet := PrepareSelectSources(source:TableList) AS SqlSelectSourceSet
        LOCAL resultAlias := IIF(String.IsNullOrEmpty(source:TargetCursor), ;
            "QUERYRESULT", AllTrim(source:TargetCursor)) AS STRING
        LOCAL execution AS FoxSelectContext
        LOCAL runtimeState AS SqlOuterJoinRuntimeState
        TRY
            execution := CreateOuterJoinExecutionContext(source, -1, FALSE, workAreaSnapshot, ;
                OUT runtimeState, OUT temporaryAliases, OUT temporaryPaths)
            runtimeState:OuterJoinRows := BuildLeftJoinRows(execution, FALSE, runtimeState)
            ExecuteSelect(execution, runtimeState)
            DbSelectArea(resultAlias)
        FINALLY
            sourceSet:CloseNewlyOpenedSources()
            FOR LOCAL i := 0 AS INT TO temporaryAliases:Count - 1
                LOCAL tempPath := IIF(i < temporaryPaths:Count, temporaryPaths[i], "") AS STRING
                SqlTableFiles.CloseAndDeleteCursor(temporaryAliases[i], tempPath)
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD CreateOuterJoinExecutionContext(source AS FoxSelectContext, ;
        preservedSourceIndex AS INT, physicalRecordOrder AS LOGIC, ;
        workAreaSnapshot AS Dictionary<STRING,LONG>, ;
        runtimeState OUT SqlOuterJoinRuntimeState, ;
        temporaryAliases OUT List<STRING>, temporaryPaths OUT List<STRING>) AS FoxSelectContext
        temporaryAliases := List<STRING>{}
        temporaryPaths := List<STRING>{}
        runtimeState := SqlOuterJoinRuntimeState{}
        IF source:Joins:Count != source:TableList:Count - 1
            THROW Error{"Outer joins require an ordered FROM source list"}
        ENDIF

        VAR execution := CopySelectBranch(source, source:TargetCursor, TRUE, FALSE)
        runtimeState:OuterJoinRows := NULL
        runtimeState:OuterNullRecordNumbers := LONG[]{source:TableList:Count}
        runtimeState:WorkAreaRecordSnapshot := workAreaSnapshot
        execution:TableList := List<STRING>{source:TableList:Count}
        execution:TableAliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR tableName IN source:TableList
            execution:TableList:Add(tableName)
        NEXT
        FOREACH VAR aliasEntry IN source:TableAliases
            execution:TableAliases[aliasEntry:Key] := aliasEntry:Value
        NEXT

        execution:Joins := List<FoxSelectJoinContext>{source:Joins:Count}
        LOCAL nullableSources := ComputeNullableJoinSources(source) AS LOGIC[]

        FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
            VAR sourceJoin := source:Joins[joinIndex]
            VAR executionJoin := FoxSelectJoinContext{}
            executionJoin:TableName := sourceJoin:TableName
            executionJoin:Alias := sourceJoin:Alias
            executionJoin:Kind := sourceJoin:Kind
            executionJoin:OnClause := sourceJoin:OnClause
            executionJoin:NullRecordNumber := 0
            executionJoin:IsCommaSource := sourceJoin:IsCommaSource
            execution:Joins:Add(executionJoin)
        NEXT

        FOR LOCAL sourceIndex := 0 AS INT TO source:TableList:Count - 1
            IF !nullableSources[sourceIndex + 1] .OR. sourceIndex == preservedSourceIndex
                LOOP
            ENDIF

            VAR sourceAlias := FindSelectSourceAlias(source, sourceIndex)
            IF String.IsNullOrEmpty(sourceAlias)
                THROW Error{"Could not resolve an alias for an outer-join source"}
            ENDIF
            LOCAL nullRecordNumber AS LONG
            LOCAL temporaryPath AS STRING
            VAR temporaryAlias := CreateNullableOuterJoinCopy( ;
                (STRING)source:TableList[sourceIndex], physicalRecordOrder, ;
                OUT nullRecordNumber, OUT temporaryPath)
            temporaryAliases:Add(temporaryAlias)
            temporaryPaths:Add(temporaryPath)
            execution:TableList[sourceIndex] := temporaryAlias
            execution:TableAliases[sourceAlias] := temporaryAlias
            runtimeState:OuterNullRecordNumbers[sourceIndex + 1] := nullRecordNumber
            IF sourceIndex > 0 .AND. !source:HasNestedJoinGroups
                execution:Joins[sourceIndex - 1]:TableName := temporaryAlias
            ENDIF
        NEXT
        RETURN execution

    PRIVATE STATIC METHOD FindSelectSourceAlias(source AS FoxSelectContext, sourceIndex AS INT) AS STRING
        IF source:SourceAliases != NULL .AND. sourceIndex >= 0 .AND. sourceIndex < source:SourceAliases:Count
            RETURN source:SourceAliases[sourceIndex]
        ENDIF
        IF sourceIndex > 0 .AND. sourceIndex - 1 < source:Joins:Count
            RETURN source:Joins[sourceIndex - 1]:Alias
        ENDIF
        VAR sourceName := (STRING)source:TableList[sourceIndex]
        FOREACH VAR aliasEntry IN source:TableAliases
            IF String.Equals(aliasEntry:Value, sourceName, StringComparison.OrdinalIgnoreCase)
                RETURN aliasEntry:Key
            ENDIF
        NEXT
        RETURN NULL

    PRIVATE STATIC METHOD CreateNullableOuterJoinCopy(sourceAlias AS STRING, physicalRecordOrder AS LOGIC, ;
        nullRecordNumber OUT LONG, temporaryPath OUT STRING) AS STRING
        VAR areaScope := SqlWorkAreaScope.Capture()
        LOCAL sourceWasOpen := DbSelectArea(sourceAlias) AS LOGIC
        IF !sourceWasOpen .AND. !FoxEmbeddedSQL.OpenArea(sourceAlias)
            THROW Error{"Could not open LEFT JOIN source table: " + sourceAlias}
        ENDIF

        VAR temporaryAlias := SqlTemporaryNames.NewAlias("FOXOUTER")
        temporaryPath := SqlTemporaryNames.NewTemporaryPath("foxouter_", ".dbf")
        LOCAL temporaryCreated := FALSE AS LOGIC
        nullRecordNumber := 0
        TRY
            VAR sourceSchema := (sourceAlias)->DbStruct()
            LOCAL nullableSchema := ArrayNew(ALen(sourceSchema)) AS ARRAY
            FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                nullableSchema[fieldIndex] := AClone(sourceSchema[fieldIndex])
                nullableSchema[fieldIndex][6] := (LONG)nullableSchema[fieldIndex][6] | (LONG)DBFFieldFlags.Nullable
            NEXT
            IF !DbCreate(temporaryPath, nullableSchema, "DBFVFP", TRUE, temporaryAlias)
                THROW Error{"Could not create LEFT JOIN work table: " + temporaryAlias}
            ENDIF
            temporaryCreated := TRUE

            VAR sourceRecords := List<LONG>{}
            IF physicalRecordOrder
                sourceRecords := CollectPhysicalSqlRecords(sourceAlias)
            ELSE
                (sourceAlias)->DbGoTop()
                DO WHILE !(sourceAlias)->Eof()
                    sourceRecords:Add((LONG)(sourceAlias)->RecNo())
                    (sourceAlias)->DbSkip(1)
                ENDDO
            ENDIF
            LOCAL fieldCount := (INT)ALen(sourceSchema) AS INT
            FOREACH VAR sourceRecord IN sourceRecords
                (sourceAlias)->DbGoto(sourceRecord)
                (temporaryAlias)->DbAppend()
                FOR LOCAL fieldIndex := 1 AS INT TO fieldCount
                    VAR sourceValue := (USUAL)(sourceAlias)->FieldGet(fieldIndex)
                    IF IsNull(sourceValue)
                        (temporaryAlias)->FieldPut(fieldIndex, NULL)
                    ELSE
                        (temporaryAlias)->FieldPut(fieldIndex, sourceValue)
                    ENDIF
                NEXT
            NEXT

            // An all-NULL record is the explicit row used for an unmatched outer join.
            (temporaryAlias)->DbAppend()
            FOR LOCAL fieldIndex := 1 AS INT TO fieldCount
                (temporaryAlias)->FieldPut(fieldIndex, NULL)
            NEXT
            nullRecordNumber := (LONG)(temporaryAlias)->RecNo()
            RETURN temporaryAlias
        CATCH
            IF temporaryCreated
                SqlTableFiles.CloseAndDeleteCursor(temporaryAlias, temporaryPath)
            ENDIF
            THROW
        FINALLY
            IF !sourceWasOpen .AND. Used(sourceAlias)
                (sourceAlias)->DbCloseArea()
            ENDIF
            areaScope:Restore()
        END TRY

    PRIVATE STATIC METHOD BuildLeftJoinRows(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC, ;
        runtimeState := NULL AS SqlOuterJoinRuntimeState) AS List<LONG[]>
        LOCAL rows := List<LONG[]>{} AS List<LONG[]>
        IF selectCtx:TableList:Count == 0
            RETURN rows
        ENDIF
        IF selectCtx:Joins:Count != selectCtx:TableList:Count - 1
            THROW Error{"JOIN execution requires an ordered FROM source list"}
        ENDIF
        IF selectCtx:HasNestedJoinGroups
            RETURN BuildGroupedJoinRows(selectCtx, physicalRecordOrder, runtimeState)
        ENDIF

        LOCAL tableCount := selectCtx:TableList:Count AS INT
        LOCAL tableNames := STRING[]{tableCount} AS STRING[]
        FOR LOCAL i := 0 AS INT TO tableCount - 1
            tableNames[i + 1] := (STRING)selectCtx:TableList[i]
        NEXT
        LOCAL hasPrefilteredSource := FALSE AS LOGIC
        VAR sourceRecords := CollectJoinSourceRecords(selectCtx, physicalRecordOrder, runtimeState, OUT hasPrefilteredSource)
        VAR joinCodeBlocks := CompileJoinPredicatePlans(selectCtx)
        LOCAL recordedPrefilteredJoin := FALSE AS LOGIC

        FOREACH VAR firstRecord IN sourceRecords[0]
            VAR row := LONG[]{tableCount}
            row[1] := firstRecord
            rows:Add(row)
        NEXT

        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR joinContext := selectCtx:Joins[joinIndex]
            VAR rightRecords := sourceRecords[joinIndex + 1]
            VAR rightTableName := tableNames[joinIndex + 2]
            VAR isCrossJoin := joinContext:Kind == FoxSelectJoinKind.Cross
            VAR joinedRows := List<LONG[]>{}
            VAR matchedRightRecords := HashSet<LONG>{}
            VAR rightAliasesLeft := ContainsTableBefore(tableNames, rightTableName, joinIndex + 1)
            VAR outOfScopeTargets := BuildOutOfScopeJoinSnapshotTargets(selectCtx, joinIndex, runtimeState)

            LOCAL hashLookup AS SqlJoinHashLookup
            LOCAL indexLookup AS SqlJoinIndexLookup
            TryCreateStepJoinLookup(selectCtx, tableNames, joinIndex, physicalRecordOrder, ;
                rightAliasesLeft, outOfScopeTargets != NULL, rows:Count, rightRecords, ;
                OUT indexLookup, OUT hashLookup)
            IF !recordedPrefilteredJoin .AND. hasPrefilteredSource .AND. (indexLookup != NULL .OR. hashLookup != NULL)
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.WherePrefilteredJoins)
                recordedPrefilteredJoin := TRUE
            ENDIF

            VAR predicatePlan := joinCodeBlocks[joinIndex]
            FOREACH VAR leftRow IN rows
                LOCAL foundMatch := FALSE AS LOGIC
                LOCAL candidateRecords := rightRecords AS IList<LONG>

                IF !rightAliasesLeft .OR. indexLookup != NULL .OR. hashLookup != NULL
                    FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                        DbGoto(leftRow[sourceIndex], tableNames[sourceIndex])
                    NEXT
                    ApplyOutOfScopeJoinSnapshotTargets(outOfScopeTargets)
                ENDIF

                IF indexLookup != NULL
                    candidateRecords := indexLookup:FindMatches()
                ELSEIF hashLookup != NULL
                    candidateRecords := hashLookup:FindMatches()
                ENDIF

                FOREACH VAR rightRecord IN candidateRecords
                    IF rightAliasesLeft
                        FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                            DbGoto(leftRow[sourceIndex], tableNames[sourceIndex])
                        NEXT
                    ENDIF
                    DbGoto(rightRecord, rightTableName)

                    LOCAL matches := isCrossJoin AS LOGIC
                    IF !matches
                        TRY
                            ApplyOutOfScopeJoinSnapshotTargets(outOfScopeTargets)
                            matches := predicatePlan:Evaluate() == SqlTriState.True
                        CATCH AS Exception
                            matches := FALSE
                        END TRY
                    ENDIF

                    IF matches
                        VAR joinedRow := LONG[]{tableCount}
                        FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                            joinedRow[sourceIndex] := leftRow[sourceIndex]
                        NEXT
                        joinedRow[joinIndex + 2] := rightRecord
                        foundMatch := TRUE
                        matchedRightRecords:Add(rightRecord)
                        joinedRows:Add(joinedRow)
                    ENDIF
                NEXT

                IF !foundMatch .AND. ;
                   (joinContext:Kind == FoxSelectJoinKind.Left .OR. joinContext:Kind == FoxSelectJoinKind.Full)
                    LOCAL nullRecord AS LONG
                    IF runtimeState == NULL .OR. runtimeState:OuterNullRecordNumbers == NULL .OR. ;
                       (nullRecord := runtimeState:OuterNullRecordNumbers[joinIndex + 2]) <= 0
                        THROW Error{"Outer join is missing a NULL-extended source record"}
                    ENDIF
                    VAR unmatchedLeftRow := LONG[]{tableCount}
                    FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                        unmatchedLeftRow[sourceIndex] := leftRow[sourceIndex]
                    NEXT
                    unmatchedLeftRow[joinIndex + 2] := nullRecord
                    joinedRows:Add(unmatchedLeftRow)
                ENDIF
            NEXT

            IF joinContext:Kind == FoxSelectJoinKind.Right .OR. joinContext:Kind == FoxSelectJoinKind.Full
                AppendUnmatchedRightJoinRows(runtimeState, tableCount, joinIndex, rightRecords, ;
                    matchedRightRecords, joinedRows)
            ENDIF
            rows := joinedRows
        NEXT
        RETURN rows

    PRIVATE STATIC METHOD ContainsTableBefore(tableNames AS STRING[], targetTable AS STRING, ;
        leftCount AS INT) AS LOGIC
        FOR LOCAL i := 1 AS INT TO leftCount
            IF String.Equals(tableNames[i], targetTable, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD TryCreateStepJoinLookup(selectCtx AS FoxSelectContext, tableNames AS STRING[], ;
        joinIndex AS INT, physicalRecordOrder AS LOGIC, rightAliasesLeft AS LOGIC, hasOutOfScopeTargets AS LOGIC, ;
        leftRowCount AS INT, rightRecords AS IList<LONG>, ;
        indexLookup OUT SqlJoinIndexLookup, hashLookup OUT SqlJoinHashLookup) AS VOID
        indexLookup := NULL
        hashLookup := NULL
        IF physicalRecordOrder .OR. rightAliasesLeft .OR. leftRowCount <= 0 .OR. rightRecords:Count <= 0
            RETURN
        ENDIF
        VAR joinContext := selectCtx:Joins[joinIndex]
        VAR outerTables := List<STRING>{joinIndex + 1}
        FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
            outerTables:Add(tableNames[sourceIndex])
        NEXT
        VAR rightTableName := tableNames[joinIndex + 2]
        LOCAL allowWhereEquiKeys := !hasOutOfScopeTargets .AND. !HasOuterJoin(selectCtx) .AND. ;
            selectCtx:WhereClause != NULL .AND. ;
            !HasCorrelatedInSubquery(selectCtx:WhereClause, selectCtx:TableAliases) .AND. ;
            !ContainsPotentiallyVolatileExpression(selectCtx:WhereClause) AS LOGIC

        TrySelectJoinLookup(joinContext:OnClause, selectCtx:WhereClause, allowWhereEquiKeys, ;
            selectCtx:TableAliases, outerTables, rightTableName, leftRowCount, rightRecords:Count, ;
            rightRecords, NULL, NULL, OUT indexLookup, OUT hashLookup)
        IF indexLookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoins)
        ELSEIF hashLookup != NULL
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD AppendUnmatchedRightJoinRows(runtimeState AS SqlOuterJoinRuntimeState, tableCount AS INT, ;
        joinIndex AS INT, rightRecords AS IList<LONG>, matchedRightRecords AS HashSet<LONG>, ;
        joinedRows AS List<LONG[]>) AS VOID
        FOREACH VAR rightRecord IN rightRecords
            IF matchedRightRecords:Contains(rightRecord)
                LOOP
            ENDIF
            VAR unmatchedRightRow := LONG[]{tableCount}
            FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                LOCAL nullRecord AS LONG
                IF runtimeState == NULL .OR. runtimeState:OuterNullRecordNumbers == NULL .OR. ;
                   (nullRecord := runtimeState:OuterNullRecordNumbers[sourceIndex]) <= 0
                    THROW Error{"RIGHT/FULL JOIN is missing a NULL-extended source record"}
                ENDIF
                unmatchedRightRow[sourceIndex] := nullRecord
            NEXT
            unmatchedRightRow[joinIndex + 2] := rightRecord
            joinedRows:Add(unmatchedRightRow)
        NEXT
        RETURN

    PRIVATE STATIC METHOD ComputeNullableJoinSources(source AS FoxSelectContext) AS LOGIC[]
        LOCAL nullableSources := LOGIC[]{source:TableList:Count} AS LOGIC[]
        IF source:HasNestedJoinGroups
            MarkNullableJoinSources(source:FromRoot, FALSE, nullableSources)
        ELSE
            FOR LOCAL joinIndex := 0 AS INT TO source:Joins:Count - 1
                VAR joinKind := source:Joins[joinIndex]:Kind
                IF joinKind == FoxSelectJoinKind.Left
                    nullableSources[joinIndex + 2] := TRUE
                ELSEIF joinKind == FoxSelectJoinKind.Right
                    FOR LOCAL sourceIndex := 0 AS INT TO joinIndex
                        nullableSources[sourceIndex + 1] := TRUE
                    NEXT
                ELSEIF joinKind == FoxSelectJoinKind.Full
                    FOR LOCAL sourceIndex := 0 AS INT TO joinIndex + 1
                        nullableSources[sourceIndex + 1] := TRUE
                    NEXT
                ENDIF
            NEXT
        ENDIF
        RETURN nullableSources

    PRIVATE STATIC METHOD MarkNullableJoinSources(node AS FoxSelectFromNode, inheritedNullable AS LOGIC, ;
        nullableSources AS LOGIC[]) AS VOID
        IF node == NULL
            RETURN
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            IF inheritedNullable
                nullableSources[node:LeafIndex + 1] := TRUE
            ENDIF
            RETURN
        ENDIF
        LOCAL leftNullable := inheritedNullable AS LOGIC
        LOCAL rightNullable := inheritedNullable AS LOGIC
        IF node:JoinKind == FoxSelectJoinKind.Left
            rightNullable := TRUE
        ELSEIF node:JoinKind == FoxSelectJoinKind.Right
            leftNullable := TRUE
        ELSEIF node:JoinKind == FoxSelectJoinKind.Full
            leftNullable := TRUE
            rightNullable := TRUE
        ENDIF
        MarkNullableJoinSources(node:LeftNode, leftNullable, nullableSources)
        MarkNullableJoinSources(node:RightNode, rightNullable, nullableSources)
        RETURN

    PRIVATE STATIC METHOD BuildGroupedJoinRows(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC, ;
        runtimeState AS SqlOuterJoinRuntimeState) AS List<LONG[]>
        VAR sourceRecords := CollectJoinSourceRecords(selectCtx, physicalRecordOrder, runtimeState, OUT VAR _)
        VAR plans := CompileJoinPredicatePlans(selectCtx)
        RETURN BuildGroupedJoinNodeRows(selectCtx:FromRoot, selectCtx, sourceRecords, plans, runtimeState)

    PRIVATE STATIC METHOD HasRightOrFullJoin(selectCtx AS FoxSelectContext) AS LOGIC
        FOREACH VAR joinContext IN selectCtx:Joins
            IF joinContext:Kind == FoxSelectJoinKind.Right .OR. joinContext:Kind == FoxSelectJoinKind.Full
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD CollectJoinSourceRecords(selectCtx AS FoxSelectContext, ;
        physicalRecordOrder AS LOGIC, runtimeState AS SqlOuterJoinRuntimeState, ;
        hasPrefilteredSource OUT LOGIC) AS List<List<LONG>>
        hasPrefilteredSource := FALSE
        VAR sourceRecords := List<List<LONG>>{selectCtx:TableList:Count}
        LOCAL nullRecordNumbers := IIF(runtimeState != NULL, runtimeState:OuterNullRecordNumbers, NULL) AS LONG[]

        LOCAL whereBitmaps := NULL AS Dictionary<STRING, RecordBitmap>
        LOCAL hasOuter := HasOuterJoin(selectCtx) AS LOGIC
        LOCAL hasRightOrFull := HasRightOrFullJoin(selectCtx) AS LOGIC
        IF !physicalRecordOrder .AND. SqlOptimizationsEnabled() .AND. selectCtx:WhereClause != NULL .AND. ;
           !selectCtx:HasNestedJoinGroups .AND. ;
           (!hasOuter .OR. !hasRightOrFull) .AND. ;
           !HasCorrelatedInSubquery(selectCtx:WhereClause, selectCtx:TableAliases) .AND. ;
           !ContainsPotentiallyVolatileExpression(selectCtx:WhereClause)
            VAR tableRecordCounts := Dictionary<STRING, LONG>{StringComparer.OrdinalIgnoreCase}
            VAR areaScope := SqlWorkAreaScope.Capture()
            LOCAL hasDuplicateTable := FALSE AS LOGIC
            FOR LOCAL sourceIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                VAR tableName := (STRING)selectCtx:TableList[sourceIndex]
                IF tableRecordCounts:ContainsKey(tableName)
                    hasDuplicateTable := TRUE
                    EXIT
                ENDIF
                (tableName)->DbSelectArea()
                tableRecordCounts[tableName] := (LONG)(tableName)->RecCount()
            NEXT
            areaScope:Restore()
            IF !hasDuplicateTable
                VAR plan := QueryOptimizer.OptimizeMultiTableQuery( ;
                    selectCtx:WhereClause, selectCtx:TableAliases, tableRecordCounts)
                IF plan != NULL .AND. plan:CandidateBitmaps:Count > 0
                    whereBitmaps := plan:CandidateBitmaps
                ENDIF
            ENDIF
        ENDIF

        FOR LOCAL sourceIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            VAR tableName := (STRING)selectCtx:TableList[sourceIndex]
            LOCAL excludedRecNo := IIF(nullRecordNumbers != NULL, nullRecordNumbers[sourceIndex + 1], 0) AS LONG
            LOCAL canPrefilter := whereBitmaps != NULL .AND. (!hasOuter .OR. sourceIndex == 0) AS LOGIC
            LOCAL candidateBitmap := NULL AS RecordBitmap
            VAR tableRecords := List<LONG>{}
            IF canPrefilter .AND. whereBitmaps:TryGetValue(tableName, OUT candidateBitmap) .AND. ;
               !candidateBitmap:IsAllMatch()
                tableRecords := MaterializeCandidateRecordList(tableName, candidateBitmap, excludedRecNo)
                hasPrefilteredSource := TRUE
            ELSEIF physicalRecordOrder
                tableRecords := CollectPhysicalSqlRecords(tableName, excludedRecNo)
            ELSE
                (tableName)->DbGoTop()
                DO WHILE !(tableName)->Eof()
                    VAR sourceRecord := (LONG)(tableName)->RecNo()
                    IF excludedRecNo == 0 .OR. excludedRecNo != sourceRecord
                        tableRecords:Add(sourceRecord)
                    ENDIF
                    (tableName)->DbSkip(1)
                ENDDO
            ENDIF
            sourceRecords:Add(tableRecords)
        NEXT
        RETURN sourceRecords

    PRIVATE STATIC METHOD CompileJoinPredicatePlans(selectCtx AS FoxSelectContext) AS List<SqlExpressionPlan>
        VAR plans := List<SqlExpressionPlan>{selectCtx:Joins:Count}
        VAR subqueryResults := SqlSubqueryResultStore{}
        VAR evaluationContext := SqlExpressionEvaluationContext{selectCtx:TableAliases, NULL, subqueryResults}
        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR onClause := selectCtx:Joins[joinIndex]:OnClause
            IF onClause == NULL
                plans:Add(NULL)
            ELSE
                PrepareSubqueryExpression(onClause, selectCtx:TableAliases, ;
                    SqlSubqueryPreparationMode.ExecuteImmediately, NULL, subqueryResults)
                plans:Add(SqlExpressionExecutor.CompileValue(onClause, evaluationContext))
            ENDIF
        NEXT
        RETURN plans

    PRIVATE STATIC METHOD BuildGroupedJoinNodeRows(node AS FoxSelectFromNode, selectCtx AS FoxSelectContext, ;
        sourceRecords AS List<List<LONG>>, plans AS List<SqlExpressionPlan>, ;
        runtimeState AS SqlOuterJoinRuntimeState) AS List<LONG[]>
        VAR rows := List<LONG[]>{}
        IF node == NULL
            RETURN rows
        ENDIF
        IF node:Kind == FoxSelectFromNodeKind.Source
            FOREACH VAR recordNumber IN sourceRecords[node:LeafIndex]
                VAR row := LONG[]{selectCtx:TableList:Count}
                row[node:LeafIndex + 1] := recordNumber
                rows:Add(row)
            NEXT
            RETURN rows
        ENDIF

        VAR leftRows := BuildGroupedJoinNodeRows(node:LeftNode, selectCtx, sourceRecords, plans, runtimeState)
        VAR rightRows := BuildGroupedJoinNodeRows(node:RightNode, selectCtx, sourceRecords, plans, runtimeState)
        LOCAL nullRecordNumbers := IIF(runtimeState != NULL, runtimeState:OuterNullRecordNumbers, NULL) AS LONG[]
        VAR matchedRightRows := LOGIC[]{rightRows:Count}
        FOR LOCAL leftIndex := 0 AS INT TO leftRows:Count - 1
            VAR leftRow := leftRows[leftIndex]
            LOCAL foundMatch := FALSE AS LOGIC
            FOR LOCAL rightIndex := 0 AS INT TO rightRows:Count - 1
                VAR joinedRow := CombineJoinRows(leftRow, rightRows[rightIndex])
                PositionJoinRow(selectCtx, joinedRow)
                LOCAL matches := node:JoinKind == FoxSelectJoinKind.Cross AS LOGIC
                IF !matches
                    TRY
                        matches := plans[node:JoinIndex]:Evaluate() == SqlTriState.True
                    CATCH AS Exception
                        matches := FALSE
                    END TRY
                ENDIF
                IF matches
                    foundMatch := TRUE
                    matchedRightRows[rightIndex + 1] := TRUE
                    rows:Add(joinedRow)
                ENDIF
            NEXT
            IF !foundMatch .AND. (node:JoinKind == FoxSelectJoinKind.Left .OR. ;
                                   node:JoinKind == FoxSelectJoinKind.Full)
                LOCAL unmatchedLeft := CloneJoinRow(leftRow) AS LONG[]
                FillNullJoinSources(node:RightNode, unmatchedLeft, nullRecordNumbers)
                rows:Add(unmatchedLeft)
            ENDIF
        NEXT

        IF node:JoinKind == FoxSelectJoinKind.Right .OR. node:JoinKind == FoxSelectJoinKind.Full
            FOR LOCAL rightIndex := 0 AS INT TO rightRows:Count - 1
                IF matchedRightRows[rightIndex + 1]
                    LOOP
                ENDIF
                LOCAL unmatchedRight := CloneJoinRow(rightRows[rightIndex]) AS LONG[]
                FillNullJoinSources(node:LeftNode, unmatchedRight, nullRecordNumbers)
                rows:Add(unmatchedRight)
            NEXT
        ENDIF
        RETURN rows

    PRIVATE STATIC METHOD CombineJoinRows(leftRow AS LONG[], rightRow AS LONG[]) AS LONG[]
        VAR result := LONG[]{leftRow:Length}
        FOR LOCAL sourceIndex := 1 AS INT TO leftRow:Length
            IF leftRow[sourceIndex] != 0
                result[sourceIndex] := leftRow[sourceIndex]
            ENDIF
            IF rightRow[sourceIndex] != 0
                result[sourceIndex] := rightRow[sourceIndex]
            ENDIF
        NEXT
        RETURN result

    PRIVATE STATIC METHOD CloneJoinRow(sourceRow AS LONG[]) AS LONG[]
        VAR result := LONG[]{sourceRow:Length}
        FOR LOCAL sourceIndex := 1 AS INT TO sourceRow:Length
            result[sourceIndex] := sourceRow[sourceIndex]
        NEXT
        RETURN result

    PRIVATE STATIC METHOD PositionJoinRow(selectCtx AS FoxSelectContext, row AS LONG[]) AS VOID
        FOR LOCAL sourceIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            IF row[sourceIndex + 1] > 0
                DbGoto(row[sourceIndex + 1], selectCtx:TableList[sourceIndex])
            ENDIF
        NEXT
        RETURN

    PRIVATE STATIC METHOD FillNullJoinSources(node AS FoxSelectFromNode, row AS LONG[], ;
        nullRecordNumbers AS LONG[]) AS VOID
        IF node:Kind == FoxSelectFromNodeKind.Source
            LOCAL nullRecord AS LONG
            IF nullRecordNumbers == NULL .OR. (nullRecord := nullRecordNumbers[node:LeafIndex + 1]) <= 0
                THROW Error{"Grouped outer join is missing a NULL-extended source record"}
            ENDIF
            row[node:LeafIndex + 1] := nullRecord
            RETURN
        ENDIF
        FillNullJoinSources(node:LeftNode, row, nullRecordNumbers)
        FillNullJoinSources(node:RightNode, row, nullRecordNumbers)
        RETURN

    PRIVATE STATIC METHOD CaptureWorkAreaRecordNumbers(selectCtx AS FoxSelectContext) AS Dictionary<STRING,LONG>
        VAR result := Dictionary<STRING,LONG>{StringComparer.OrdinalIgnoreCase}
        VAR areaScope := SqlWorkAreaScope.Capture()
        FOREACH VAR sourceName IN selectCtx:TableList
            IF Used(sourceName) .AND. !result:ContainsKey(sourceName)
                result[sourceName] := (LONG)(sourceName)->RecNo()
            ENDIF
        NEXT
        areaScope:Restore()
        RETURN result

    /// Precomputes out-of-scope comma-group sources and their snapshot record
    /// numbers once per join step so inner row loops avoid repeated AST walks.
    PRIVATE STATIC METHOD BuildOutOfScopeJoinSnapshotTargets(selectCtx AS FoxSelectContext, ;
        joinIndex AS INT, runtimeState AS SqlOuterJoinRuntimeState) AS List<KeyValuePair<STRING,LONG>>
        IF !EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled() .OR. ;
           runtimeState == NULL .OR. runtimeState:WorkAreaRecordSnapshot == NULL .OR. ;
           joinIndex < 0 .OR. joinIndex >= selectCtx:Joins:Count .OR. ;
           selectCtx:Joins[joinIndex]:OnClause == NULL
            RETURN NULL
        ENDIF

        // A comma starts a new table expression. Earlier comma groups are outside
        // the operands of joins in the current group and VFP reads their current row.
        LOCAL scopeStart := 0 AS INT
        FOR LOCAL previousJoin := joinIndex - 1 AS INT DOWNTO 0
            IF selectCtx:Joins[previousJoin]:IsCommaSource
                scopeStart := previousJoin + 1
                EXIT
            ENDIF
        NEXT
        IF scopeStart == 0
            RETURN NULL
        ENDIF

        LOCAL targets := NULL AS List<KeyValuePair<STRING,LONG>>
        VAR dependencies := selectCtx:Joins[joinIndex]:OnClause:GetTableDependencies(selectCtx:TableAliases)
        FOREACH VAR dependency IN dependencies
            LOCAL sourceIndex := -1 AS INT
            FOR LOCAL candidateIndex := 0 AS INT TO selectCtx:TableList:Count - 1
                IF String.Equals((STRING)selectCtx:TableList[candidateIndex], dependency, StringComparison.OrdinalIgnoreCase)
                    sourceIndex := candidateIndex
                    EXIT
                ENDIF
            NEXT
            IF sourceIndex >= 0 .AND. sourceIndex < scopeStart
                LOCAL recordNumber AS LONG
                IF runtimeState:WorkAreaRecordSnapshot:TryGetValue(dependency, OUT recordNumber) .AND. recordNumber > 0
                    IF targets == NULL
                        targets := List<KeyValuePair<STRING,LONG>>{}
                    ENDIF
                    targets:Add(KeyValuePair<STRING,LONG>{dependency, recordNumber})
                ENDIF
            ENDIF
        NEXT
        RETURN targets

    PRIVATE STATIC METHOD ApplyOutOfScopeJoinSnapshotTargets(targets AS List<KeyValuePair<STRING,LONG>>) AS VOID
        IF targets == NULL
            RETURN
        ENDIF
        FOREACH VAR target IN targets
            DbGoto(target:Value, target:Key)
        NEXT
        RETURN

END CLASS

END NAMESPACE
