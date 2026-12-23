//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.IO
USING System.Linq
USING System.Text
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlEngine
    // VFP 9 propagates evaluation failures consistently across WHERE, HAVING, and JOIN ON.
    PRIVATE STATIC METHOD MatchesPredicate(predicate AS SqlExpressionPlan) AS LOGIC
        RETURN predicate:Evaluate() == SqlTriState.True

    PRIVATE STATIC METHOD ExecuteSelectPlan(state AS SqlSelectExecutionState, aliasScope AS SqlAliasScope, ;
        subquery AS SqlSubqueryCursorExecution) AS VOID
        VAR outcome := RunOrderedTrial(state, aliasScope)
        IF outcome == SqlOrderedOutcome.TopBuffered
            RETURN
        ENDIF
        VAR outputPlan := state:OutputPlan
        VAR accessPlan := state:AccessPlan
        LOCAL indexedOrder := NULL AS SqlSelectIndexRows
        IF outputPlan:HasOrderBy .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
           !outputPlan:HasDynamicProjections .AND. !(state:AggregateMode .AND. outputPlan:IsDistinct)
            indexedOrder := PrepareOrderedAccess(state, aliasScope)
            IF indexedOrder != NULL .AND. indexedOrder:VisitLimit > 0
                IF subquery == NULL .AND. outputPlan:OriginalTarget == NULL .AND. TryAdaptiveTop(state, indexedOrder)
                    RETURN
                ENDIF
                indexedOrder := NULL
            ENDIF
            IF indexedOrder == NULL .AND. outputPlan:MaxRecords > 0
                outputPlan:TopRows := SqlTopRows{outputPlan, state:SelectContext:OrderByClause}
            ENDIF
        ENDIF
        outputPlan:BufferRows := outputPlan:TopPercent .OR. ;
            (outputPlan:HasOrderBy .AND. (indexedOrder == NULL .OR. outputPlan:MaxRecords > 0))
        IF indexedOrder != NULL
            accessPlan:RowSource := indexedOrder
            IF indexedOrder:Bounds != NULL
                accessPlan:RequiresWhereEvaluation := FALSE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexRangeOrderPlans)
            ELSEIF indexedOrder:Bitmap != NULL
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.BitmapIndexOrderPlans)
            ENDIF
            IF outputPlan:BufferRows
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexOrderedTopPlans)
            ELSE
                System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.IndexOrderedPlans)
            ENDIF
        ENDIF
        MaterializeWithOrder(state, subquery, indexedOrder, outcome == SqlOrderedOutcome.AggregateReady)
        RETURN

    PRIVATE STATIC METHOD MaterializeWithOrder(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution, ;
        indexedOrder AS SqlSelectIndexRows, aggregateReady AS LOGIC) AS VOID
        LOCAL readFailure := NULL AS Exception
        TRY
            MaterializeSelectRows(state, subquery, aggregateReady)
        CATCH failure AS Exception
            readFailure := failure
            THROW
        FINALLY
            indexedOrder?:Restore(readFailure)
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareCandidateScan(state AS SqlSelectExecutionState, aggregateReady AS LOGIC, ;
        countCursor AS SqlTwoTableJoinCursor, indexedOrder AS SqlSelectIndexRows) AS LOGIC
        VAR aggregationContext := state:AggregationContext
        VAR continueProcessing := !aggregateReady
        IF countCursor != NULL
            aggregationContext:Groups[0]:CountRowsOnly := TRUE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinCountPlans)
        ENDIF
        IF continueProcessing .AND. state:AggregateMode .AND. aggregationContext:CanReadDirect .AND. ;
           !state:ChildCorrelationScope:HasVolatileExpressions
            IF aggregationContext:CountOnly .OR. state:AccessPlan:CandidateStrategy != SqlSelectCandidateStrategy.NegatedBitmap
                aggregationContext:ExactBitmap := state:AccessPlan:ExactBitmap
            ENDIF
            continueProcessing := !TryReadDirectAggregate(state:SelectContext, aggregationContext, ;
                aggregationContext:Groups[0], state:WherePlan:Facts)
        ENDIF
        IF indexedOrder == NULL .AND. (continueProcessing .OR. state:AccessPlan:ExactBitmap != NULL)
            SqlOptimizationDiagnostics.RecordSelectAccessPlan(state:AccessPlan)
        ENDIF
        RETURN continueProcessing

    PRIVATE STATIC METHOD MaterializeSelectRows(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution, ;
        aggregateReady AS LOGIC) AS VOID
        // Hoist hot-path references to locals once outside the candidate scan loop.
        LOCAL selectCtx := state:SelectContext AS FoxSelectContext
        LOCAL tableNames := state:TableNames AS IList<STRING>
        LOCAL outerJoinState := state:OuterJoinState AS SqlOuterJoinRuntimeState
        LOCAL childCorrelationScope := state:ChildCorrelationScope AS SqlCorrelationScope
        LOCAL subqueryResults := state:SubqueryResults AS SqlSubqueryResultStore
        LOCAL wherePlan := state:WherePlan AS SqlSelectWherePlan
        LOCAL outputPlan := state:OutputPlan AS SqlSelectOutputPlan
        LOCAL writeRdd := outputPlan:WriteRdd AS IRdd
        LOCAL projections := outputPlan:Projections AS List<SqlSelectProjection>
        LOCAL whereCodeBlock := wherePlan:WhereCodeBlock AS CODEBLOCK
        LOCAL hasWhereClause := state:AccessPlan:RequiresWhereEvaluation AS LOGIC
        LOCAL needsWhereSubqueryRefresh := wherePlan:NeedsPerRowSubqueryRefresh AS LOGIC
        LOCAL threeValueWhere := wherePlan:ThreeValueWhere AS SqlExpressionPlan
        LOCAL onPredicates := state:JoinPlan:OnPredicates AS List<SqlJoinPredicate>
        LOCAL hasOuterJoinRows := state:OuterJoinState != NULL .AND. state:OuterJoinState:OuterJoinRows != NULL AS LOGIC
        LOCAL checkJoinOn := !hasOuterJoinRows .AND. onPredicates:Count > 0 AS LOGIC
        LOCAL isDistinct := outputPlan:IsDistinct AS LOGIC
        LOCAL maxRecords := outputPlan:MaxRecords AS LONG
        LOCAL hasOrderBy := outputPlan:HasOrderBy AS LOGIC
        LOCAL bufferRows := outputPlan:BufferRows AS LOGIC
        LOCAL orderCodeBlocks := outputPlan:OrderCodeBlocks AS List<SqlExpressionPlan>
        LOCAL orderNeedsRefresh := outputPlan:OrderNeedsSubqueryRefresh AS LOGIC[]
        LOCAL orderProjectionIndices := outputPlan:OrderProjectionIndices AS INT[]
        VAR shareSortValues := bufferRows .AND. hasOrderBy .AND. CanShareSortValues(orderProjectionIndices, projections:Count)
        LOCAL aggregationContext := state:AggregationContext AS SqlSelectAggregationContext
        LOCAL aggregateMode := state:AggregateMode AS LOGIC
        LOCAL hasRowHaving := state:HasRowHaving AS LOGIC
        LOCAL havingNeedsRefresh := state:HavingNeedsSubqueryRefresh AS LOGIC
        LOCAL havingCodeBlock := state:HavingCodeBlock AS SqlExpressionPlan
        LOCAL recordCount := 0 AS DWORD
        LOCAL rowSource := state:AccessPlan:RowSource AS ISqlSelectRowSource
        LOCAL prefixScan := NULL AS SqlSelectScanRows
        IF childCorrelationScope:HasVolatileExpressions .AND. checkJoinOn .AND. tableNames:Count > 2 .AND. ;
           onPredicates:Count == tableNames:Count - 1 .AND. childCorrelationScope:Parent == NULL .AND. ;
           EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. CanFilterJoinSources(selectCtx) .AND. StableJoinSources(selectCtx) .AND. ;
           HasSafeJoinPredicates(selectCtx, childCorrelationScope:AliasScope, TRUE)
            prefixScan := rowSource ASTYPE SqlSelectScanRows
        ENDIF
        outputPlan:PrepareDistinct(aggregateMode, OUT VAR distinctRows, OUT VAR distinctValues)
        VAR indexedOrder := rowSource ASTYPE SqlSelectIndexRows
        LOCAL primaryRdd := IIF(tableNames:Count >= 1, SqlWorkarea.TryGetRdd(tableNames[0]), NULL) AS IRdd
        LOCAL primarySourceArea := IIF(primaryRdd != NULL, primaryRdd:Area, 0) AS DWORD
        LOCAL streamingValues := NULL AS USUAL[]
        LOCAL spare := NULL AS SqlSelectResultRow
        VAR existsOnly := subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
        LOCAL firstValue := NULL AS USUAL
        LOCAL values := IIF(subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.ValueList, ;
            List<USUAL>{}, NULL) AS List<USUAL>

        VAR countCursor := IIF(state:JoinPlan:Cursor?:CountOnly == TRUE, state:JoinPlan:Cursor, NULL)
        VAR continueProcessing := PrepareCandidateScan(state, aggregateReady, countCursor, indexedOrder)
        DO WHILE continueProcessing .AND. rowSource:MoveNext()
            SqlWorkarea.SelectAreaFast(primarySourceArea)
            LOCAL includeRecord := TRUE AS LOGIC

            // Join predicates run before WHERE, matching row-combination semantics.
            IF checkJoinOn
                FOR LOCAL joinIndex := 0 AS INT TO onPredicates:Count - 1
                    VAR predicate := onPredicates[joinIndex]
                    IF predicate:RefreshExpression != NULL
                        PrepareSubqueryExpression(predicate:RefreshExpression, childCorrelationScope, ;
                            SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                    ENDIF
                    includeRecord := MatchesPredicate(predicate:Plan)
                    IF !includeRecord
                        IF prefixScan != NULL .AND. joinIndex + 2 < tableNames:Count
                            prefixScan:RejectPrefix(joinIndex + 2)
                        ENDIF
                        EXIT
                    ENDIF
                NEXT
            ENDIF

            IF includeRecord .AND. hasWhereClause
                IF needsWhereSubqueryRefresh
                    PrepareSubqueryExpression(selectCtx:WhereClause, childCorrelationScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
                IF threeValueWhere != NULL
                    includeRecord := threeValueWhere:Evaluate() == SqlTriState.True
                ELSE
                    includeRecord := whereCodeBlock:Eval()
                ENDIF
            ENDIF

            IF includeRecord .AND. hasRowHaving
                IF havingNeedsRefresh
                    PrepareSubqueryExpression(selectCtx:HavingClause, childCorrelationScope, ;
                        SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
                includeRecord := MatchesPredicate(havingCodeBlock)
            ENDIF

            IF !includeRecord
                LOOP
            ELSEIF existsOnly
                subquery:Result:HasRows := TRUE
                RETURN
            ENDIF

            IF countCursor != NULL
                aggregationContext:Groups[0]:InputCount += countCursor:MatchCount
                LOOP
            ELSEIF aggregateMode
                AccumulateSelectAggregationRow(aggregationContext, tableNames, outerJoinState)
                LOOP
            ENDIF

            LOCAL sourceValues AS USUAL[]
            VAR tieRow := IIF(!bufferRows .AND. indexedOrder != NULL, indexedOrder:PrepareTieRow(), NULL)
            IF tieRow != NULL
                sourceValues := tieRow:Values
            ELSEIF isDistinct .OR. (!bufferRows .AND. (writeRdd != NULL .OR. subquery != NULL))
                streamingValues ??= spare?:Values ?? USUAL[]{projections:Count}
                sourceValues := streamingValues
            ELSE
                sourceValues := spare?:Values ?? USUAL[]{projections:Count}
            ENDIF
            FOR LOCAL i := 1 AS DWORD TO projections:Count
                VAR projection := projections[(INT)i - 1]
                IF projection:HasCorrelatedSubquery
                    PrepareSubqueryExpression(projection:Expression, ;
                        childCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                ENDIF
                IF indexedOrder != NULL
                    sourceValues[i] := indexedOrder:ProjectionValue((INT)i)
                ELSEIF projection:Evaluator != NULL
                    sourceValues[i] := projection:Evaluator:Value()
                ELSE
                    sourceValues[i] := &(projection:ResolvedExpression)
                ENDIF
            NEXT

            IF isDistinct
                VAR added := IIF(distinctValues != NULL, distinctValues:Add(sourceValues[1]), distinctRows:Add(sourceValues))
                IF !added
                    LOOP
                ENDIF
                IF bufferRows .OR. distinctRows != NULL
                    streamingValues := NULL
                ENDIF
            ENDIF

            IF subquery != NULL
                IF values != NULL
                    values:Add(NormalizeInMemorySubqueryValue(sourceValues[1]))
                ELSEIF recordCount == 0
                    firstValue := NormalizeInMemorySubqueryValue(sourceValues[1])
                ENDIF
            ELSEIF bufferRows
                LOCAL sortValues := NULL AS USUAL[]
                IF shareSortValues
                    sortValues := sourceValues
                ELSEIF hasOrderBy
                    sortValues := spare?:SortValues ?? USUAL[]{orderCodeBlocks:Count}
                    FOR LOCAL i := 1 AS DWORD TO orderCodeBlocks:Count
                        VAR projIdx := orderProjectionIndices[(INT)i]
                        IF projIdx > 0
                            sortValues[i] := sourceValues[projIdx]
                        ELSEIF indexedOrder != NULL
                            sortValues[i] := indexedOrder:Key()
                        ELSE
                            IF orderNeedsRefresh != NULL .AND. orderNeedsRefresh[(INT)i]
                                PrepareSubqueryExpression(selectCtx:OrderByClause[(INT)i - 1]:Expression, ;
                                    childCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, subqueryResults)
                            ENDIF
                            sortValues[i] := orderCodeBlocks[(INT)i - 1]:Value()
                        ENDIF
                    NEXT
                ENDIF
                IF spare == NULL
                    spare := SqlSelectResultRow{sourceValues, sortValues, IIF(indexedOrder != NULL, indexedOrder:Sequence, (LONG)recordCount)}
                ELSE
                    spare:Sequence := (LONG)recordCount
                ENDIF
                spare := outputPlan:Collect(spare)
                // Array keys stay in the set even after TOP evicts the row.
                IF distinctRows != NULL
                    spare := NULL
                ENDIF
            ELSEIF tieRow == NULL
                EmitStreamingSelectRow(outputPlan, sourceValues, primarySourceArea, REF writeRdd)
            ENDIF

            recordCount++
            IF !bufferRows .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                continueProcessing := FALSE
            ENDIF
        ENDDO

        IF indexedOrder != NULL .AND. !bufferRows
            indexedOrder:FlushTies()
        ELSEIF subquery != NULL
            CompleteSubqueryRows(subquery, outputPlan, recordCount, firstValue, values)
        ELSEIF aggregateMode
            EmitAggregateRows(state, distinctRows)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CompleteSubqueryRows(subquery AS SqlSubqueryCursorExecution, outputPlan AS SqlSelectOutputPlan, ;
        recordCount AS DWORD, firstValue AS USUAL, values AS List<USUAL>) AS VOID
        IF subquery:Kind == SqlInMemorySubqueryKind.Exists
            subquery:Result:HasRows := FALSE
        ELSEIF values != NULL
            subquery:Result:Values := values
        ELSE
            // The cursor path finishes SELECT before checking scalar cardinality.
            IF recordCount > 1
                THROW Error{"Scalar subquery returned more than one record"}
            ENDIF
            subquery:Result:Value := firstValue
            subquery:Result:ResultFieldDefinition := outputPlan:FieldList[1]
        ENDIF
        RETURN

    PRIVATE STATIC METHOD EmitAggregateRows(state AS SqlSelectExecutionState, distinctRows AS HashSet<USUAL[]>) AS VOID
        VAR outputPlan := state:OutputPlan
        VAR writeRdd := outputPlan:WriteRdd
        LOCAL recordCount := 0 AS DWORD
        VAR aggregateRows := ProjectSelectAggregationRows(state)
        IF outputPlan:BufferRows
            IF outputPlan:TopRows == NULL
                IF distinctRows != NULL
                    // Compact in projection order so the first row retains its sort keys.
                    VAR seen := distinctRows
                    aggregateRows:RemoveAll({ row => !seen:Add(row:Values) })
                ENDIF
                outputPlan:OrderedRows := aggregateRows
            ENDIF
            RETURN
        ENDIF
        FOREACH VAR aggregateRow IN aggregateRows
            IF distinctRows != NULL .AND. !distinctRows:Add(aggregateRow:Values)
                LOOP
            ENDIF
            IF outputPlan:MaxRecords <= 0 .OR. recordCount < outputPlan:MaxRecords
                EmitStreamingSelectRow(outputPlan, aggregateRow:Values, 0, REF writeRdd)
            ENDIF
            recordCount++
        NEXT
        RETURN
END CLASS

END NAMESPACE
