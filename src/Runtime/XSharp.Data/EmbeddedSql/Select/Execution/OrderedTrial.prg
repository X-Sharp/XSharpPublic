//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL ENUM SqlOrderedOutcome
    MEMBER Scan
    MEMBER TopBuffered
    MEMBER AggregateReady
END ENUM

INTERNAL STATIC CLASS SqlOrderedExecution
    // A temporary TOP prefix restricts the scan. Only an ordered row source
    // can supply projection values and stream the final order directly.
    INTERNAL STATIC METHOD PrepareSelectOrder(state AS SqlSelectExecutionState, aliasScope AS SqlAliasScope, ;
        subquery AS SqlSubqueryCursorExecution) AS SqlOrderedOutcome
        VAR outcome := RunOrderedTrial(state, aliasScope)
        IF outcome == SqlOrderedOutcome.TopBuffered
            RETURN SqlOrderedOutcome.TopBuffered
        ENDIF
        VAR outputPlan := state:OutputPlan
        VAR accessPlan := state:AccessPlan
        LOCAL indexedOrder := NULL AS SqlSelectIndexRows
        IF outputPlan:HasOrderBy .AND. EmbeddedSqlRuntimeOptions.OptimizationsEnabled() .AND. ;
           !outputPlan:HasDynamicProjections .AND. !(state:AggregateMode .AND. outputPlan:IsDistinct)
            indexedOrder := SqlOrderedAccess.PrepareOrderedAccess(state, aliasScope)
            IF indexedOrder != NULL .AND. indexedOrder:VisitLimit > 0
                IF subquery == NULL .AND. outputPlan:Writer:OriginalTarget == NULL .AND. TryAdaptiveTop(state, indexedOrder)
                    RETURN SqlOrderedOutcome.TopBuffered
                ENDIF
                indexedOrder := NULL
            ENDIF
            IF indexedOrder == NULL .AND. SqlTemporaryIndexStore.Enabled .AND. subquery == NULL
                accessPlan:RowSource := SqlTemporaryOrder.Prepare(state, aliasScope) ?? accessPlan:RowSource
            ENDIF
            IF indexedOrder == NULL .AND. outputPlan:MaxRecords > 0
                outputPlan:Collector:TopRows := SqlTopRows{outputPlan, state:SelectContext:OrderByClause}
            ENDIF
        ENDIF
        outputPlan:Collector:BufferRows := outputPlan:TopPercent .OR. ;
            (outputPlan:HasOrderBy .AND. (indexedOrder == NULL .OR. outputPlan:MaxRecords > 0))
        IF indexedOrder != NULL
            accessPlan:RowSource := indexedOrder
            IF indexedOrder:Bounds != NULL
                accessPlan:RequiresWhereEvaluation := FALSE
            ENDIF
            SqlOptimizationDiagnostics.RecordOrderedPlan(indexedOrder, outputPlan:Collector:BufferRows, FALSE)
        ENDIF
        RETURN outcome

    // Fixed TOP buffers rows until finalization. A failed trial can therefore discard them safely.
    PRIVATE STATIC METHOD TryAdaptiveTop(state AS SqlSelectExecutionState, rows AS SqlSelectIndexRows) AS LOGIC
        IF rows == NULL .OR. state:OutputPlan:HasDynamicProjections
            RETURN FALSE
        ENDIF
        VAR scan := state:AccessPlan:RowSource
        state:AccessPlan:RowSource := rows
        state:OutputPlan:Collector:BufferRows := TRUE
        VAR rdd := SqlWorkarea.TryGetRdd(state:TableNames[0])
        VAR success := SqlWorkarea.RunIndexProbe(rdd, { =>
            SqlEngine.MaterializeWithOrder(state, NULL, rows, FALSE)
            RETURN !rows:Abandoned
        })
        IF !success
            state:AccessPlan:RowSource := scan
            state:OutputPlan:Collector:OrderedRows:Clear()
            System.Threading.Interlocked.Increment(REF SqlOptimizationDiagnostics.AdaptiveTopFallbacks)
            RETURN FALSE
        ENDIF
        SqlOptimizationDiagnostics.RecordOrderedPlan(rows, TRUE, TRUE)
        RETURN TRUE

    PRIVATE STATIC METHOD RunOrderedTrial(state AS SqlSelectExecutionState, aliases AS SqlAliasScope) AS SqlOrderedOutcome
        VAR probe := state:WherePlan:OrderedProbe
        IF probe == NULL .OR. !probe:IsTrial
            RETURN SqlOrderedOutcome.Scan
        ENDIF
        VAR aggregation := state:AggregationContext
        IF aggregation != NULL
            IF SqlEngine.TryReadIndexMinMax(aggregation, aggregation:Store:Rows[0], probe)
                RETURN SqlOrderedOutcome.AggregateReady
            ENDIF
        ELSEIF TryAdaptiveTop(state, SqlOrderedAccess.PrepareOrderedAccess(state, aliases, probe))
            RETURN SqlOrderedOutcome.TopBuffered
        ENDIF

        // Ordered trials have one source. Reuse its bounds without repeating the trial.
        state:AccessPlan := SqlSelectAccessPlanner.Prepare(state, aliases, NULL, TRUE)
        RETURN SqlOrderedOutcome.Scan
END CLASS

END NAMESPACE
