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
    PRIVATE STATIC METHOD ExecuteSelectPlan(state AS SqlSelectExecutionState, aliasScope AS SqlAliasScope, ;
        subquery AS SqlSubqueryCursorExecution) AS VOID
        VAR outcome := SqlOrderedExecution.PrepareSelectOrder(state, aliasScope, subquery)
        IF outcome == SqlOrderedOutcome.TopBuffered
            RETURN
        ENDIF
        VAR indexedOrder := state:AccessPlan:RowSource ASTYPE ISqlOrderedAccess
        MaterializeWithOrder(state, subquery, indexedOrder, outcome == SqlOrderedOutcome.AggregateReady)
        RETURN

    INTERNAL STATIC METHOD MaterializeWithOrder(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution, ;
        indexedOrder AS ISqlOrderedAccess, aggregateReady AS LOGIC) AS VOID
        VAR scan := SqlSelectScan{state:AccessPlan:RowSource}
        LOCAL readFailure := NULL AS Exception
        TRY
            MaterializeSelectRows(state, subquery, indexedOrder, aggregateReady, REF scan)
        CATCH failure AS Exception
            readFailure := failure
            THROW
        FINALLY
            scan:Close(indexedOrder, readFailure)
        END TRY
        RETURN

    PRIVATE STATIC METHOD PrepareCandidateScan(state AS SqlSelectExecutionState, aggregateReady AS LOGIC, ;
        countCursor AS SqlTwoTableJoinCursor, indexedOrder AS ISqlOrderedAccess) AS LOGIC
        VAR aggregationContext := state:AggregationContext
        VAR continueProcessing := !aggregateReady
        IF countCursor != NULL
            aggregationContext:Store:Rows[0]:CountRowsOnly := TRUE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinCountPlans)
        ENDIF
        IF continueProcessing .AND. state:AggregateMode .AND. aggregationContext:Direct:CanReadDirect .AND. ;
           !state:ChildCorrelationScope:HasVolatileExpressions
            IF aggregationContext:Direct:CountOnly .OR. state:AccessPlan:CandidateStrategy != SqlSelectCandidateStrategy.NegatedBitmap
                aggregationContext:DirectAccess:ExactBitmap := state:AccessPlan:ExactBitmap
            ENDIF
            continueProcessing := !TryReadDirectAggregate(state:SelectContext, aggregationContext, ;
                aggregationContext:Store:Rows[0], state:WherePlan:Facts)
        ENDIF
        IF indexedOrder == NULL .AND. (continueProcessing .OR. state:AccessPlan:ExactBitmap != NULL)
            SqlOptimizationDiagnostics.RecordSelectAccessPlan(state:AccessPlan)
        ENDIF
        RETURN continueProcessing

    PRIVATE STATIC METHOD MaterializeSelectRows(state AS SqlSelectExecutionState, subquery AS SqlSubqueryCursorExecution, ;
        indexedOrder AS ISqlOrderedAccess, aggregateReady AS LOGIC, scan REF SqlSelectScan) AS VOID
        LOCAL tableNames := state:TableNames AS IList<STRING>
        LOCAL outputPlan := state:OutputPlan AS SqlSelectOutputPlan
        LOCAL writeRdd := outputPlan:Writer:WriteRdd AS IRdd
        VAR collector := outputPlan:Collector
        VAR bufferRows := outputPlan:Collector:BufferRows
        LOCAL maxRecords := outputPlan:MaxRecords AS LONG
        LOCAL aggregationContext := state:AggregationContext AS SqlAggregateExecution
        LOCAL aggregateMode := state:AggregateMode AS LOGIC
        LOCAL recordCount := 0 AS DWORD
        scan:Bind(state)
        collector:PrepareDistinct(outputPlan, aggregateMode)
        USING VAR rowKeys := collector:RowKeys
        USING VAR scalarKeys := collector:ScalarKeys
        scan:SelectPrimary(tableNames)
        scan:Subquery := SqlSubqueryCollector{subquery}

        VAR countCursor := IIF(state:JoinPlan:Cursor?:CountOnly == TRUE, state:JoinPlan:Cursor, NULL)
        VAR continueProcessing := PrepareCandidateScan(state, aggregateReady, countCursor, indexedOrder)
        DO WHILE continueProcessing .AND. scan:MoveNext()
            IF scan:Subquery:ExistsOnly
                subquery:Result:HasRows := TRUE
                RETURN
            ENDIF

            IF countCursor != NULL
                aggregationContext:Store:Rows[0]:InputCount += countCursor:MatchCount
                LOOP
            ELSEIF aggregateMode
                aggregationContext:AccumulateRow(tableNames, state:OuterJoinState)
                LOOP
            ENDIF

            IF !collector:TryProject(state, indexedOrder, writeRdd != NULL .OR. subquery != NULL, ;
                OUT VAR sourceValues, OUT VAR tieRow)
                LOOP
            ENDIF
            IF subquery != NULL
                scan:Subquery:Add(sourceValues[1], recordCount)
            ELSEIF bufferRows
                collector:Buffer(state, indexedOrder, sourceValues, recordCount)
            ELSEIF tieRow == NULL
                outputPlan:Writer:Emit(sourceValues, scan:PrimaryArea, REF writeRdd)
            ENDIF

            recordCount++
            IF !bufferRows .AND. maxRecords > 0 .AND. recordCount >= maxRecords
                continueProcessing := FALSE
            ENDIF
        ENDDO

        scan:Release()
        IF indexedOrder != NULL .AND. !bufferRows
            collector:FlushTies(state)
        ELSEIF subquery != NULL
            scan:Subquery:Complete(subquery, outputPlan, recordCount)
        ELSEIF aggregateMode
            EmitAggregateRows(state, rowKeys)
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

END CLASS

END NAMESPACE
