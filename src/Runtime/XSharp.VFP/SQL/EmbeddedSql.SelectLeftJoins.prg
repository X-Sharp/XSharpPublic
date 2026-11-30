//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using XSharp.Data
using XSharp.Data.Query
using XSharp.Parsers
using XSharp.Internal
using XSharp.RDD
using XSharp.RDD.Support
using XSharp.RDD.Enums
using System.Collections.Generic
using System.IO
using System.Linq
using System.Text
using System.Text.RegularExpressions

BEGIN NAMESPACE XSharp.VFP

PARTIAL STATIC CLASS FoxEmbeddedSQL

    PRIVATE STATIC METHOD ExecuteOuterJoinSelect(source AS FoxSelectContext) AS VOID
        LOCAL temporaryAliases := List<STRING>{} AS List<STRING>
        LOCAL temporaryPaths := List<STRING>{} AS List<STRING>
        LOCAL sourceSet := PrepareSelectSources(source:TableList) AS SqlSelectSourceSet
        LOCAL resultAlias := IIF(String.IsNullOrEmpty(source:TargetCursor), ;
            "QUERYRESULT", AllTrim(source:TargetCursor)) AS STRING
        LOCAL execution AS FoxSelectContext
        TRY
            execution := CreateOuterJoinExecutionContext(source, -1, FALSE, ;
                OUT temporaryAliases, OUT temporaryPaths)
            execution:OuterJoinRows := BuildLeftJoinRows(execution, FALSE)
            ExecuteSelect(execution)
            sourceSet:CloseNewlyOpenedSources()
            DbSelectArea(resultAlias)
        FINALLY
            FOREACH VAR temporaryAlias IN temporaryAliases
                IF Used(temporaryAlias)
                    (temporaryAlias)->DbCloseArea()
                ENDIF
            NEXT
            FOREACH VAR temporaryPath IN temporaryPaths
                IF System.IO.File.Exists(temporaryPath)
                    System.IO.File.Delete(temporaryPath)
                ENDIF
                VAR memoPath := System.IO.Path.ChangeExtension(temporaryPath, ".fpt")
                IF System.IO.File.Exists(memoPath)
                    System.IO.File.Delete(memoPath)
                ENDIF
            NEXT
        END TRY
        RETURN

    PRIVATE STATIC METHOD CreateOuterJoinExecutionContext(source AS FoxSelectContext, ;
        preservedSourceIndex AS INT, physicalRecordOrder AS LOGIC, ;
        temporaryAliases OUT List<STRING>, temporaryPaths OUT List<STRING>) AS FoxSelectContext
        temporaryAliases := List<STRING>{}
        temporaryPaths := List<STRING>{}
        IF source:Joins:Count != source:TableList:Count - 1
            THROW Error{"Outer joins require an ordered FROM source list"}
        ENDIF

        VAR execution := CopySelectBranch(source, source:TargetCursor)
        execution:OuterJoinRows := NULL
        execution:OuterNullRecordNumbers := LONG[]{source:TableList:Count}
        execution:WorkAreaRecordSnapshot := source:WorkAreaRecordSnapshot
        execution:TableList := List<STRING>{}
        execution:TableAliases := Dictionary<STRING,STRING>{StringComparer.OrdinalIgnoreCase}
        FOREACH VAR tableName IN source:TableList
            execution:TableList:Add(tableName)
        NEXT
        FOREACH VAR aliasEntry IN source:TableAliases
            execution:TableAliases[aliasEntry:Key] := aliasEntry:Value
        NEXT

        execution:Joins := List<FoxSelectJoinContext>{}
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
            execution:OuterNullRecordNumbers[sourceIndex + 1] := nullRecordNumber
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
                                                        nullRecordNumber OUT LONG, ;
                                                        temporaryPath OUT STRING) AS STRING
        LOCAL previousArea := DbSelect() AS DWORD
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
            (sourceAlias)->DbGoTop()
            DO WHILE !(sourceAlias)->Eof()
                sourceRecords:Add((LONG)(sourceAlias)->RecNo())
                (sourceAlias)->DbSkip(1)
            ENDDO
            IF physicalRecordOrder
                sourceRecords:Sort()
            ENDIF
            FOREACH VAR sourceRecord IN sourceRecords
                (sourceAlias)->DbGoto(sourceRecord)
                (temporaryAlias)->DbAppend()
                FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                    VAR sourceValue := (USUAL)(sourceAlias)->FieldGet(fieldIndex)
                    IF IsNull(sourceValue)
                        (temporaryAlias)->FieldPut(fieldIndex, NULL)
                    ELSE
                        (temporaryAlias)->FieldPut(fieldIndex, sourceValue)
                    ENDIF
                NEXT
            NEXT

            // An all-NULL record is the explicit row used for an unmatched LEFT JOIN.
            (temporaryAlias)->DbAppend()
            FOR LOCAL fieldIndex := 1 AS INT TO ALen(sourceSchema)
                (temporaryAlias)->FieldPut(fieldIndex, NULL)
            NEXT
            nullRecordNumber := (LONG)(temporaryAlias)->RecNo()
            RETURN temporaryAlias
        CATCH
            IF temporaryCreated .AND. Used(temporaryAlias)
                (temporaryAlias)->DbCloseArea()
            ENDIF
            THROW
        FINALLY
            IF !sourceWasOpen .AND. Used(sourceAlias)
                (sourceAlias)->DbCloseArea()
            ENDIF
            IF previousArea > 0
                DbSelectArea(previousArea)
            ENDIF
        END TRY

    PRIVATE STATIC METHOD BuildLeftJoinRows(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC) AS List<LONG[]>
        LOCAL rows := List<LONG[]>{} AS List<LONG[]>
        IF selectCtx:TableList:Count == 0
            RETURN rows
        ENDIF
        IF selectCtx:Joins:Count != selectCtx:TableList:Count - 1
            THROW Error{"JOIN execution requires an ordered FROM source list"}
        ENDIF
        IF selectCtx:HasNestedJoinGroups
            RETURN BuildGroupedJoinRows(selectCtx, physicalRecordOrder)
        ENDIF

        LOCAL tableNames AS ARRAY
        tableNames := {}
        FOREACH VAR sourceTable IN selectCtx:TableList
            AAdd(tableNames, sourceTable)
        NEXT
        VAR sourceRecords := CollectJoinSourceRecords(selectCtx, physicalRecordOrder)
        VAR joinCodeBlocks := CompileJoinPredicatePlans(selectCtx)

        FOREACH VAR firstRecord IN sourceRecords[0]
            VAR row := LONG[]{ALen(tableNames)}
            row[1] := firstRecord
            rows:Add(row)
        NEXT

        FOR LOCAL joinIndex := 0 AS INT TO selectCtx:Joins:Count - 1
            VAR joinContext := selectCtx:Joins[joinIndex]
            VAR rightRecords := sourceRecords[joinIndex + 1]
            VAR joinedRows := List<LONG[]>{}
            VAR matchedRightRecords := HashSet<LONG>{}
            VAR outerTables := List<STRING>{}
            FOR LOCAL sourceIndex := 0 AS INT TO joinIndex
                outerTables:Add((STRING)tableNames[sourceIndex + 1])
            NEXT
            LOCAL hashLookup := NULL AS SqlJoinHashLookup
            LOCAL indexLookup := NULL AS SqlJoinIndexLookup
            IF !physicalRecordOrder .AND. rows:Count > 0 .AND. rightRecords:Count > 0
                indexLookup := TryCreateJoinIndexLookup( ;
                    joinContext:OnClause, selectCtx:TableAliases, outerTables, ;
                    (STRING)tableNames[joinIndex + 2], rightRecords)
                IF indexLookup != NULL
                    System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexJoins)
                ELSE
                    hashLookup := TryCreateJoinHashLookup( ;
                        joinContext:OnClause, selectCtx:TableAliases, outerTables, ;
                        (STRING)tableNames[joinIndex + 2], rightRecords)
                ENDIF
            ENDIF
            IF hashLookup != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.HashJoins)
            ENDIF

            FOREACH VAR leftRow IN rows
                LOCAL foundMatch := FALSE AS LOGIC
                LOCAL candidateRecords := rightRecords AS IList<LONG>
                IF indexLookup != NULL .OR. hashLookup != NULL
                    FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                        DbGoto(leftRow[sourceIndex], tableNames[sourceIndex])
                    NEXT
                    // VFP can evaluate references outside the current comma
                    // group against the work area's entry record. Apply the
                    // same positioning rule before computing hash probe keys.
                    RestoreOutOfScopeJoinSources(selectCtx, joinIndex)
                    IF indexLookup != NULL
                        candidateRecords := indexLookup:FindMatches()
                    ELSE
                        candidateRecords := hashLookup:FindMatches()
                    ENDIF
                ENDIF
                FOREACH VAR rightRecord IN candidateRecords
                    VAR joinedRow := LONG[]{ALen(tableNames)}
                    FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                        joinedRow[sourceIndex] := leftRow[sourceIndex]
                    NEXT
                    joinedRow[joinIndex + 2] := rightRecord

                    FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 2
                        DbGoto(joinedRow[sourceIndex], tableNames[sourceIndex])
                    NEXT

                    LOCAL matches := joinContext:Kind == FoxSelectJoinKind.Cross AS LOGIC
                    IF !matches
                        TRY
                            RestoreOutOfScopeJoinSources(selectCtx, joinIndex)
                            matches := joinCodeBlocks[joinIndex]:Evaluate() == SqlTriState.True
                        CATCH AS Exception
                            matches := FALSE
                        END TRY
                    ENDIF
                    IF matches
                        foundMatch := TRUE
                        matchedRightRecords:Add(rightRecord)
                        joinedRows:Add(joinedRow)
                    ENDIF
                NEXT

                IF !foundMatch .AND. ;
                   (joinContext:Kind == FoxSelectJoinKind.Left .OR. joinContext:Kind == FoxSelectJoinKind.Full)
                    LOCAL nullRecord AS LONG
                    IF selectCtx:OuterNullRecordNumbers == NULL .OR. ;
                       (nullRecord := selectCtx:OuterNullRecordNumbers[joinIndex + 2]) <= 0
                        THROW Error{"Outer join is missing a NULL-extended source record"}
                    ENDIF
                    VAR unmatchedLeftRow := LONG[]{ALen(tableNames)}
                    FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                        unmatchedLeftRow[sourceIndex] := leftRow[sourceIndex]
                    NEXT
                    unmatchedLeftRow[joinIndex + 2] := nullRecord
                    joinedRows:Add(unmatchedLeftRow)
                ENDIF
            NEXT

            IF joinContext:Kind == FoxSelectJoinKind.Right .OR. joinContext:Kind == FoxSelectJoinKind.Full
                FOREACH VAR rightRecord IN rightRecords
                    IF matchedRightRecords:Contains(rightRecord)
                        LOOP
                    ENDIF
                    VAR unmatchedRightRow := LONG[]{ALen(tableNames)}
                    FOR LOCAL sourceIndex := 1 AS INT TO joinIndex + 1
                        LOCAL nullRecord AS LONG
                        IF selectCtx:OuterNullRecordNumbers == NULL .OR. ;
                           (nullRecord := selectCtx:OuterNullRecordNumbers[sourceIndex]) <= 0
                            THROW Error{"RIGHT/FULL JOIN is missing a NULL-extended source record"}
                        ENDIF
                        unmatchedRightRow[sourceIndex] := nullRecord
                    NEXT
                    unmatchedRightRow[joinIndex + 2] := rightRecord
                    joinedRows:Add(unmatchedRightRow)
                NEXT
            ENDIF
            rows := joinedRows
        NEXT
        RETURN rows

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

    PRIVATE STATIC METHOD BuildGroupedJoinRows(selectCtx AS FoxSelectContext, physicalRecordOrder AS LOGIC) AS List<LONG[]>
        VAR sourceRecords := CollectJoinSourceRecords(selectCtx, physicalRecordOrder)
        VAR plans := CompileJoinPredicatePlans(selectCtx)
        RETURN BuildGroupedJoinNodeRows(selectCtx:FromRoot, selectCtx, sourceRecords, plans)

    PRIVATE STATIC METHOD CollectJoinSourceRecords(selectCtx AS FoxSelectContext, ;
        physicalRecordOrder AS LOGIC) AS List<List<LONG>>
        VAR sourceRecords := List<List<LONG>>{}
        FOR LOCAL sourceIndex := 0 AS INT TO selectCtx:TableList:Count - 1
            VAR tableName := (STRING)selectCtx:TableList[sourceIndex]
            VAR tableRecords := List<LONG>{}
            (tableName)->DbGoTop()
            DO WHILE !(tableName)->Eof()
                VAR sourceRecord := (LONG)(tableName)->RecNo()
                IF selectCtx:OuterNullRecordNumbers == NULL .OR. ;
                   selectCtx:OuterNullRecordNumbers[sourceIndex + 1] != sourceRecord
                    tableRecords:Add(sourceRecord)
                ENDIF
                (tableName)->DbSkip(1)
            ENDDO
            IF physicalRecordOrder
                tableRecords:Sort()
            ENDIF
            sourceRecords:Add(tableRecords)
        NEXT
        RETURN sourceRecords

    PRIVATE STATIC METHOD CompileJoinPredicatePlans(selectCtx AS FoxSelectContext) AS List<SqlExpressionPlan>
        VAR plans := List<SqlExpressionPlan>{}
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
        sourceRecords AS List<List<LONG>>, plans AS List<SqlExpressionPlan>) AS List<LONG[]>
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

        VAR leftRows := BuildGroupedJoinNodeRows(node:LeftNode, selectCtx, sourceRecords, plans)
        VAR rightRows := BuildGroupedJoinNodeRows(node:RightNode, selectCtx, sourceRecords, plans)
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
                FillNullJoinSources(node:RightNode, unmatchedLeft, selectCtx:OuterNullRecordNumbers)
                rows:Add(unmatchedLeft)
            ENDIF
        NEXT

        IF node:JoinKind == FoxSelectJoinKind.Right .OR. node:JoinKind == FoxSelectJoinKind.Full
            FOR LOCAL rightIndex := 0 AS INT TO rightRows:Count - 1
                IF matchedRightRows[rightIndex + 1]
                    LOOP
                ENDIF
                LOCAL unmatchedRight := CloneJoinRow(rightRows[rightIndex]) AS LONG[]
                FillNullJoinSources(node:LeftNode, unmatchedRight, selectCtx:OuterNullRecordNumbers)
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
        VAR previousArea := DbSelect()
        FOREACH VAR sourceName IN selectCtx:TableList
            IF Used(sourceName) .AND. !result:ContainsKey(sourceName)
                result[sourceName] := (LONG)(sourceName)->RecNo()
            ENDIF
        NEXT
        IF previousArea > 0
            DbSelectArea(previousArea)
        ENDIF
        RETURN result

    PRIVATE STATIC METHOD RestoreOutOfScopeJoinSources(selectCtx AS FoxSelectContext, joinIndex AS INT) AS VOID
        IF !EmbeddedSqlRuntimeOptions.OutOfScopeJoinWorkAreaCompatibilityEnabled() .OR. ;
           selectCtx:WorkAreaRecordSnapshot == NULL .OR. joinIndex < 0 .OR. joinIndex >= selectCtx:Joins:Count
            RETURN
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
            RETURN
        ENDIF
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
                IF selectCtx:WorkAreaRecordSnapshot:TryGetValue(dependency, OUT recordNumber) .AND. recordNumber > 0
                    DbGoto(recordNumber, dependency)
                ENDIF
            ENDIF
        NEXT
        RETURN


END CLASS

END NAMESPACE
