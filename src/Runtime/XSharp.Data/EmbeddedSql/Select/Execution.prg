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

INTERNAL SEALED PARTIAL CLASS SqlSelectExecutionState
    PRIVATE METHOD ExecuteSelectPlan(aliasScope AS SqlAliasScope, ;
        subquery AS SqlSubqueryCursorExecution) AS VOID
        VAR outcome := SqlOrderedExecution.PrepareSelectOrder(SELF, aliasScope, subquery)
        IF outcome == SqlOrderedOutcome.TopBuffered
            RETURN
        ENDIF
        VAR indexedOrder := SELF:AccessPlan:RowSource ASTYPE ISqlOrderedAccess
        SELF:MaterializeWithOrder(subquery, indexedOrder, outcome == SqlOrderedOutcome.AggregateReady)
        RETURN

    INTERNAL METHOD MaterializeWithOrder(subquery AS SqlSubqueryCursorExecution, ;
        indexedOrder AS ISqlOrderedAccess, aggregateReady AS LOGIC) AS VOID
        VAR rows := indexedOrder ASTYPE ISqlSelectRowSource
        VAR scan := SqlSelectScan{rows ?? SELF:PreparedJoin:TakeSource() ?? SELF:AccessPlan:RowSource}
        LOCAL readFailure := NULL AS Exception
        TRY
            SELF:MaterializeSelectRows(subquery, indexedOrder, aggregateReady, REF scan)
        CATCH failure AS Exception
            readFailure := failure
            THROW
        FINALLY
            scan:Close(indexedOrder, readFailure)
        END TRY
        RETURN

    PRIVATE METHOD PrepareCandidateScan(aggregateReady AS LOGIC, ;
        countCursor AS SqlTwoTableJoinCursor, indexedOrder AS ISqlOrderedAccess) AS LOGIC
        VAR aggregationContext := SELF:AggregationContext
        VAR continueProcessing := !aggregateReady
        IF countCursor != NULL
            aggregationContext:Store:Rows[0]:CountRowsOnly := TRUE
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.JoinCountPlans)
        ENDIF
        IF continueProcessing .AND. SELF:AggregateMode .AND. aggregationContext:Direct:CanReadDirect .AND. ;
           !SELF:ChildCorrelationScope:HasVolatileExpressions
            IF aggregationContext:Direct:CountOnly .OR. SELF:AccessPlan:CandidateStrategy != SqlSelectCandidateStrategy.NegatedBitmap
                aggregationContext:DirectAccess:ExactBitmap := SELF:AccessPlan:ExactBitmap
            ENDIF
            continueProcessing := !SqlDirectAggregateReader.TryReadDirectAggregate(SELF:SelectContext, aggregationContext, ;
                aggregationContext:Store:Rows[0], SELF:WherePlan:Facts)
        ENDIF
        IF indexedOrder == NULL .AND. (continueProcessing .OR. SELF:AccessPlan:ExactBitmap != NULL)
            SqlOptimizationDiagnostics.RecordSelectAccessPlan(SELF:AccessPlan)
        ENDIF
        RETURN continueProcessing

    PRIVATE METHOD MaterializeSelectRows(subquery AS SqlSubqueryCursorExecution, ;
        indexedOrder AS ISqlOrderedAccess, aggregateReady AS LOGIC, scan REF SqlSelectScan) AS VOID
        LOCAL tableNames := SELF:TableNames AS IList<STRING>
        LOCAL outputPlan := SELF:OutputPlan AS SqlSelectOutputPlan
        LOCAL writeRdd := outputPlan:Writer:WriteRdd AS IRdd
        VAR collector := outputPlan:Collector
        VAR bufferRows := collector:BufferRows
        LOCAL maxRecords := outputPlan:MaxRecords AS LONG
        LOCAL aggregationContext := SELF:AggregationContext AS SqlAggregateExecution
        LOCAL aggregateMode := SELF:AggregateMode AS LOGIC
        LOCAL recordCount := 0 AS DWORD
        scan:Bind(SELF)
        USING VAR distinctKeys := collector:PrepareDistinct(outputPlan, aggregateMode)
        scan:SelectPrimary(tableNames)
        scan:Subquery := SqlSubqueryCollector{subquery}

        VAR countCursor := IIF(SELF:JoinPlan:Cursor?:CountOnly == TRUE, SELF:JoinPlan:Cursor, NULL)
        VAR continueProcessing := SELF:PrepareCandidateScan(aggregateReady, countCursor, indexedOrder)
        DO WHILE continueProcessing .AND. scan:MoveNext()
            IF scan:Subquery:ExistsOnly
                subquery:Result:CompleteExists(TRUE)
                RETURN
            ENDIF

            IF countCursor != NULL
                aggregationContext:Store:Rows[0]:InputCount += countCursor:MatchCount
                LOOP
            ELSEIF aggregateMode
                aggregationContext:AccumulateRow(tableNames, SELF:OuterJoinState)
                LOOP
            ENDIF

            IF !collector:TryProject(outputPlan, indexedOrder, writeRdd != NULL .OR. subquery != NULL, ;
                OUT VAR sourceValues, OUT VAR tieRow)
                LOOP
            ENDIF
            IF subquery != NULL
                scan:Subquery:Add(sourceValues[1], recordCount)
            ELSEIF bufferRows
                collector:Buffer(outputPlan, indexedOrder, sourceValues, recordCount)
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
            collector:FlushTies(outputPlan)
        ELSEIF subquery != NULL
            scan:Subquery:Complete(subquery, outputPlan, recordCount)
        ELSEIF aggregateMode
            collector:EmitGroups(outputPlan, SqlGroupProjection.ProjectSelectAggregationRows(SELF:GroupScope, ;
                SELF:HavingCodeBlock, outputPlan))
        ENDIF
        RETURN

END CLASS

END NAMESPACE
