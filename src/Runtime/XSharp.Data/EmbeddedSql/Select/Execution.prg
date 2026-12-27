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
        VAR outcome := PrepareSelectOrder(state, aliasScope, subquery)
        IF outcome == SqlOrderedOutcome.TopBuffered
            RETURN
        ENDIF
        VAR indexedOrder := state:AccessPlan:RowSource ASTYPE ISqlOrderedAccess
        MaterializeWithOrder(state, subquery, indexedOrder, outcome == SqlOrderedOutcome.AggregateReady)
        RETURN

    PRIVATE STATIC METHOD MaterializeWithOrder(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution, ;
        indexedOrder AS ISqlOrderedAccess, aggregateReady AS LOGIC) AS VOID
        LOCAL readFailure := NULL AS Exception
        TRY
            MaterializeSelectRows(state, subquery, indexedOrder, aggregateReady)
        CATCH failure AS Exception
            readFailure := failure
            THROW
        FINALLY
            indexedOrder?:Restore(readFailure)
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareCandidateScan(state AS SqlSelectExecutionState, aggregateReady AS LOGIC, ;
        countCursor AS SqlTwoTableJoinCursor, indexedOrder AS ISqlOrderedAccess) AS LOGIC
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
        indexedOrder AS ISqlOrderedAccess, aggregateReady AS LOGIC) AS VOID
        // Hoist hot-path references to locals once outside the candidate scan loop.
        LOCAL selectCtx := state:SelectContext AS FoxSelectContext
        LOCAL tableNames := state:TableNames AS IList<STRING>
        LOCAL outerJoinState := state:OuterJoinState AS SqlOuterJoinRuntimeState
        LOCAL childCorrelationScope := state:ChildCorrelationScope AS SqlCorrelationScope
        LOCAL subqueryResults := state:SubqueryResults AS SqlSubqueryResultStore
        LOCAL wherePlan := state:WherePlan AS SqlSelectWherePlan
        LOCAL outputPlan := state:OutputPlan AS SqlSelectOutputPlan
        LOCAL writeRdd := outputPlan:Writer:WriteRdd AS IRdd
        VAR collector := outputPlan:Collector
        LOCAL hasWhereClause := state:AccessPlan:RequiresWhereEvaluation AS LOGIC
        LOCAL needsWhereSubqueryRefresh := wherePlan:NeedsPerRowSubqueryRefresh AS LOGIC
        LOCAL threeValueWhere := wherePlan:ThreeValueWhere AS SqlExpressionPlan
        LOCAL onPredicates := state:JoinPlan:OnPredicates AS List<SqlJoinPredicate>
        LOCAL hasOuterJoinRows := state:OuterJoinState != NULL .AND. state:OuterJoinState:OuterJoinRows != NULL AS LOGIC
        LOCAL checkJoinOn := !hasOuterJoinRows .AND. onPredicates:Count > 0 AS LOGIC
        VAR bufferRows := outputPlan:Collector:BufferRows
        LOCAL maxRecords := outputPlan:MaxRecords AS LONG
        LOCAL aggregationContext := state:AggregationContext AS SqlSelectAggregationContext
        LOCAL aggregateMode := state:AggregateMode AS LOGIC
        LOCAL hasRowHaving := state:HasRowHaving AS LOGIC
        LOCAL havingNeedsRefresh := state:HavingNeedsSubqueryRefresh AS LOGIC
        LOCAL havingCodeBlock := state:HavingCodeBlock AS SqlExpressionPlan
        LOCAL recordCount := 0 AS DWORD
        LOCAL rowSource := state:AccessPlan:RowSource AS ISqlSelectRowSource
        VAR sourceOwner := rowSource ASTYPE IDisposable
        LOCAL prefixScan := NULL AS SqlSelectScanRows
        IF childCorrelationScope:HasVolatileExpressions .AND. checkJoinOn .AND. tableNames:Count > 2 .AND. ;
           onPredicates:Count == tableNames:Count - 1 .AND. childCorrelationScope:Parent == NULL .AND. ;
           EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. CanFilterJoinSources(selectCtx) .AND. StableJoinSources(selectCtx) .AND. ;
           HasSafeJoinPredicates(selectCtx, childCorrelationScope:AliasScope, TRUE)
            prefixScan := rowSource ASTYPE SqlSelectScanRows
        ENDIF
        collector:PrepareDistinct(outputPlan, aggregateMode)
        USING VAR rowKeys := collector:RowKeys
        USING VAR scalarKeys := collector:ScalarKeys
        LOCAL primaryRdd := IIF(tableNames:Count >= 1, SqlWorkarea.TryGetRdd(tableNames[0]), NULL) AS IRdd
        LOCAL primarySourceArea := IIF(primaryRdd != NULL, primaryRdd:Area, 0) AS DWORD
        VAR existsOnly := subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.Exists
        LOCAL firstValue := NULL AS USUAL
        LOCAL values := IIF(subquery != NULL .AND. subquery:Kind == SqlInMemorySubqueryKind.ValueList, ;
            SqlScalarRows{}, NULL) AS SqlScalarRows

        VAR countCursor := IIF(state:JoinPlan:Cursor?:CountOnly == TRUE, state:JoinPlan:Cursor, NULL)
        VAR continueProcessing := PrepareCandidateScan(state, aggregateReady, countCursor, indexedOrder)
        DO WHILE continueProcessing .AND. rowSource:MoveNext()
            SqlWorkarea.SelectAreaFast(primarySourceArea)
            LOCAL includeRecord := TRUE AS LOGIC

            // Join predicates run before WHERE, matching row-combination semantics.
            IF checkJoinOn
                FOR LOCAL joinIndex := 0 AS INT TO onPredicates:Count - 1
                    VAR predicate := onPredicates[joinIndex]
                    includeRecord := predicate:Matches(childCorrelationScope, subqueryResults)
                    IF !includeRecord
                        IF prefixScan != NULL .AND. joinIndex + 2 < tableNames:Count
                            prefixScan:RejectPrefix(joinIndex + 2)
                        ENDIF
                        EXIT
                    ENDIF
                NEXT
            ENDIF

            IF includeRecord .AND. hasWhereClause
                includeRecord := IIF(needsWhereSubqueryRefresh, ;
                    MatchesCorrelatedWhere(selectCtx:WhereClause, childCorrelationScope, subqueryResults, wherePlan:Qualification, threeValueWhere), ;
                    MatchesPredicate(threeValueWhere))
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
                sourceOwner?:Dispose()
                RETURN
            ENDIF

            IF countCursor != NULL
                aggregationContext:Groups[0]:InputCount += countCursor:MatchCount
                LOOP
            ELSEIF aggregateMode
                AccumulateSelectAggregationRow(aggregationContext, tableNames, outerJoinState)
                LOOP
            ENDIF

            IF !collector:TryProject(state, indexedOrder, writeRdd != NULL .OR. subquery != NULL, ;
                OUT VAR sourceValues, OUT VAR tieRow)
                LOOP
            ENDIF
            IF subquery != NULL
                IF values != NULL
                    values:Add(NormalizeInMemorySubqueryValue(sourceValues[1]))
                ELSEIF recordCount == 0
                    firstValue := NormalizeInMemorySubqueryValue(sourceValues[1])
                ENDIF
            ELSEIF bufferRows
                collector:Buffer(state, indexedOrder, sourceValues, recordCount)
            ELSEIF tieRow == NULL
                outputPlan:Writer:Emit(sourceValues, primarySourceArea, REF writeRdd)
            ENDIF

            recordCount++
            IF !bufferRows .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                continueProcessing := FALSE
            ENDIF
        ENDDO

        sourceOwner?:Dispose()
        IF indexedOrder != NULL .AND. !bufferRows
            indexedOrder:FlushTies()
        ELSEIF subquery != NULL
            CompleteSubqueryRows(subquery, outputPlan, recordCount, firstValue, values)
        ELSEIF aggregateMode
            EmitAggregateRows(state, rowKeys)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CompleteSubqueryRows(subquery AS SqlSubqueryCursorExecution, outputPlan AS SqlSelectOutputPlan, ;
        recordCount AS DWORD, firstValue AS USUAL, values AS SqlScalarRows) AS VOID
        IF subquery:Kind == SqlInMemorySubqueryKind.Exists
            subquery:Result:HasRows := FALSE
        ELSEIF values != NULL
            subquery:Result:Values := values
        ELSE
            // The cursor path finishes SELECT before checking scalar cardinality.
            IF recordCount > 1
                THROW SqlErrors.MultipleScalarRows()
            ENDIF
            subquery:Result:Value := firstValue
            subquery:Result:ResultFieldDefinition := outputPlan:Writer:FieldList[1]
        ENDIF
        RETURN

    PRIVATE STATIC METHOD EmitAggregateRows(state AS SqlSelectExecutionState, distinctRows AS SqlKeySet) AS VOID
        VAR outputPlan := state:OutputPlan
        VAR writeRdd := outputPlan:Writer:WriteRdd
        LOCAL recordCount := 0 AS DWORD
        VAR aggregateRows := ProjectSelectAggregationRows(state)
        IF outputPlan:Collector:BufferRows
            IF outputPlan:Collector:TopRows == NULL
                IF distinctRows != NULL
                    // Compact in projection order so the first row retains its sort keys.
                    distinctRows:Deduplicate(aggregateRows, { row => row:Values })
                ENDIF
                outputPlan:Collector:OrderedRows := aggregateRows
            ENDIF
            RETURN
        ENDIF
        USING VAR projected := aggregateRows
        FOREACH VAR aggregateRow IN projected
            IF distinctRows != NULL .AND. !distinctRows:Add(aggregateRow:Values)
                LOOP
            ENDIF
            IF outputPlan:MaxRecords <= 0 .OR. recordCount < outputPlan:MaxRecords
                outputPlan:Writer:Emit(aggregateRow:Values, 0, REF writeRdd)
            ENDIF
            recordCount++
        NEXT
        RETURN

    PRIVATE STATIC METHOD MatchesCorrelatedWhere(expression AS SqlExpressionContext, scope AS SqlCorrelationScope, ;
        results AS SqlSubqueryResultStore, qualification AS SqlExpressionPlan, predicate AS SqlExpressionPlan) AS LOGIC
        VAR state := IIF(qualification == NULL, SqlTriState.True, qualification:Evaluate())
        IF state == SqlTriState.False
            RETURN FALSE
        ENDIF
        PrepareSubqueryExpression(expression, scope, SqlSubqueryPreparationMode.RefreshCorrelated, results)
        RETURN MatchesPredicate(predicate) .AND. state == SqlTriState.True
END CLASS

END NAMESPACE
