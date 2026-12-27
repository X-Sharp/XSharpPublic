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

/// Per-execution buffers. Only a rejected or evicted row can return to the producer.
INTERNAL SEALED CLASS SqlResultCollector
    INTERNAL BufferRows AS LOGIC
    INTERNAL OrderedRows AS SqlResultRows
    INTERNAL TopRows AS SqlTopRows

    INTERNAL RowKeys AS SqlKeySet
    INTERNAL ScalarKeys AS SqlDistinctValues
    PRIVATE _streamingValues AS USUAL[]
    PRIVATE _spare AS SqlSelectResultRow

    INTERNAL METHOD PrepareDistinct(plan AS SqlSelectOutputPlan, aggregateMode AS LOGIC) AS VOID
        SELF:_streamingValues := NULL
        SELF:_spare := NULL
        SELF:RowKeys := NULL
        SELF:ScalarKeys := NULL
        IF plan:IsDistinct
            IF !aggregateMode .AND. plan:Projections:Count == 1 .AND. !plan:HasDynamicProjections .AND. ;
               (!SELF:BufferRows .OR. SELF:TopRows != NULL)
                SELF:ScalarKeys := SqlDistinctValues{plan:DistinctComparer:ElementComparer}
            ELSE
                SELF:RowKeys := SqlKeySet{plan:DistinctComparer}
            ENDIF
        ENDIF
        RETURN

    // Streaming borrows a reusable array. Pending dynamic rows, row keys and buffers take ownership.
    INTERNAL METHOD TryProject(state AS SqlSelectExecutionState, indexedOrder AS ISqlOrderedAccess, canStream AS LOGIC, ;
        sourceValues OUT USUAL[], tieRow OUT SqlSelectResultRow) AS LOGIC
        VAR outputPlan := state:OutputPlan
        tieRow := IIF(!SELF:BufferRows .AND. indexedOrder != NULL, indexedOrder:PrepareTieRow(), NULL)
        IF tieRow != NULL
            sourceValues := tieRow:Values
        ELSEIF outputPlan:IsDistinct .OR. (!SELF:BufferRows .AND. canStream)
            SELF:_streamingValues ??= SELF:_spare?:Values ?? USUAL[]{outputPlan:Projections:Count}
            sourceValues := SELF:_streamingValues
        ELSE
            sourceValues := SELF:_spare?:Values ?? USUAL[]{outputPlan:Projections:Count}
        ENDIF
        outputPlan:Project(state, indexedOrder, sourceValues)

        IF outputPlan:IsDistinct
            VAR added := IIF(SELF:ScalarKeys != NULL, SELF:ScalarKeys:Add(sourceValues[1]), SELF:RowKeys:Add(sourceValues))
            IF !added
                RETURN FALSE
            ENDIF
            IF SELF:BufferRows .OR. SELF:RowKeys != NULL
                SELF:_streamingValues := NULL
            ENDIF
        ENDIF
        RETURN TRUE

    INTERNAL METHOD Buffer(state AS SqlSelectExecutionState, indexedOrder AS ISqlOrderedAccess, ;
        sourceValues AS USUAL[], recordCount AS DWORD) AS VOID
        VAR outputPlan := state:OutputPlan
        VAR sortValues := outputPlan:SortKeys(state, indexedOrder, sourceValues, SELF:_spare)
        IF SELF:_spare == NULL
            SELF:_spare := SqlSelectResultRow{sourceValues, sortValues, IIF(indexedOrder != NULL, indexedOrder:Sequence, (LONG)recordCount)}
        ELSE
            SELF:_spare:Sequence := (LONG)recordCount
        ENDIF
        SELF:_spare := SELF:Collect(SELF:_spare, SELF:RowKeys != NULL)
        RETURN

    // A row retained as a DISTINCT key cannot be recycled after TOP evicts it.
    INTERNAL METHOD Collect(row AS SqlSelectResultRow, retained := FALSE AS LOGIC) AS SqlSelectResultRow
        IF SELF:TopRows != NULL
            VAR spare := SELF:TopRows:Add(row)
            RETURN IIF(retained, NULL, spare)
        ENDIF
        SELF:OrderedRows:Add(row)
        RETURN NULL

    INTERNAL METHOD RowsToWrite(plan AS SqlSelectOutputPlan) AS LONG
        LOCAL totalRows := SELF:OrderedRows:Count AS LONG
        LOCAL rowsToWrite := totalRows AS LONG
        IF plan:TopPercent
            rowsToWrite := plan:PercentLimit(totalRows)
        ELSEIF plan:MaxRecords > 0
            rowsToWrite := Math.Min(totalRows, plan:MaxRecords)
        ENDIF
        // VFP 9 TOP with ORDER BY includes all rows tying with the Nth sort key.
        IF plan:HasOrderBy .AND. (plan:MaxRecords > 0 .OR. plan:TopPercent) .AND. ;
           rowsToWrite > 0 .AND. rowsToWrite < totalRows
            VAR boundaryRow := SELF:OrderedRows[(INT)rowsToWrite - 1]
            DO WHILE rowsToWrite < totalRows .AND. ;
                     SqlSelectResultRowComparer.AreSortKeysEqual(boundaryRow, SELF:OrderedRows[(INT)rowsToWrite])
                rowsToWrite++
            ENDDO
        ENDIF
        RETURN rowsToWrite
END CLASS

/// Bound projection and ordering configuration for one SELECT branch.
INTERNAL CLASS SqlSelectOutputPlan
    INTERNAL INITONLY Writer := SqlResultWriter{} AS SqlResultWriter
    INTERNAL Projections AS List<SqlSelectProjection>
    INTERNAL HasDynamicProjections AS LOGIC
    INTERNAL DistinctComparer AS SqlEqualityKeyComparer
    INTERNAL PROPERTY IsDistinct AS LOGIC GET SELF:DistinctComparer != NULL
    INTERNAL MaxRecords AS LONG
    INTERNAL TopPercent AS LOGIC
    INTERNAL TopPercentValue AS REAL8
    INTERNAL HasOrderBy AS LOGIC
    INTERNAL OrderCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL OrderNeedsSubqueryRefresh AS LOGIC[]
    INTERNAL OrderProjectionIndices AS INT[]
    INTERNAL INITONLY Collector := SqlResultCollector{} AS SqlResultCollector
    INTERNAL ShareSortValues AS LOGIC

    INTERNAL METHOD Project(state AS SqlSelectExecutionState, indexedOrder AS ISqlOrderedAccess, sourceValues AS USUAL[]) AS VOID
        VAR projections := SELF:Projections
        FOR LOCAL i := 1 AS DWORD TO projections:Count
            VAR projection := projections[(INT)i - 1]
            IF !state:AggregateMode .AND. projection:HasCorrelatedSubquery
                SqlEngine.PrepareSubqueryExpression(projection:Expression, ;
                    state:ChildCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, state:SubqueryResults)
            ENDIF
            IF indexedOrder != NULL
                sourceValues[i] := indexedOrder:ProjectionValue((INT)i)
            ELSE
                sourceValues[i] := projection:Value()
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD SortKeys(state AS SqlSelectExecutionState, indexedOrder AS ISqlOrderedAccess, ;
        sourceValues AS USUAL[], spare AS SqlSelectResultRow) AS USUAL[]
        LOCAL sortValues := NULL AS USUAL[]
        IF SELF:ShareSortValues
            sortValues := sourceValues
        ELSEIF SELF:HasOrderBy
            sortValues := spare?:SortValues ?? USUAL[]{SELF:OrderCodeBlocks:Count}
            FOR LOCAL i := 1 AS DWORD TO SELF:OrderCodeBlocks:Count
                VAR projIdx := SELF:OrderProjectionIndices[(INT)i]
                IF projIdx > 0
                    sortValues[i] := sourceValues[projIdx]
                ELSEIF indexedOrder != NULL
                    sortValues[i] := indexedOrder:Key()
                ELSE
                    IF !state:AggregateMode .AND. SELF:OrderNeedsSubqueryRefresh != NULL .AND. SELF:OrderNeedsSubqueryRefresh[(INT)i]
                        SqlEngine.PrepareSubqueryExpression(state:SelectContext:OrderByClause[(INT)i - 1]:Expression, ;
                            state:ChildCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, state:SubqueryResults)
                    ENDIF
                    sortValues[i] := SELF:OrderCodeBlocks[(INT)i - 1]:Value()
                ENDIF
            NEXT
        ENDIF
        RETURN sortValues

    INTERNAL METHOD PercentLimit(total AS LONG) AS LONG
        VAR count := (LONG)Math.Ceiling(total * SELF:TopPercentValue / 100.0)
        RETURN Math.Min(total, Math.Max(0, count))

    INTERNAL METHOD WriteOrderedRows(count AS INT) AS VOID
        FOR VAR i := 0 TO count - 1
            SELF:Writer:AppendRow(SELF:Writer:WriteRdd, SELF:Collector:OrderedRows[i]:Values)
        NEXT
        RETURN
END CLASS

INTERNAL PARTIAL STATIC CLASS SqlEngine
    PRIVATE STATIC METHOD IsSourceTableName(tableNames AS IList<STRING>, candidate AS STRING) AS LOGIC
        FOR LOCAL i := 1 AS DWORD TO tableNames:Count
            IF String.Equals(tableNames[(INT)i - 1], candidate, StringComparison.OrdinalIgnoreCase)
                RETURN TRUE
            ENDIF
        NEXT
        RETURN FALSE

    PRIVATE STATIC METHOD BindSelectTarget(state AS SqlSelectExecutionState) AS VOID
        VAR writer := state:OutputPlan:Writer
        writer:ResultTable := SelectResultAlias(state:SelectContext)
        writer:OriginalCursor := SqlOwnedCursor{SqlWorkarea.TryGetRdd(writer:ResultTable)}
        writer:SelfReplacing := IsSourceTableName(state:TableNames, writer:ResultTable)
        writer:WriteAlias := IIF(writer:SelfReplacing, SqlTemporaryNames.NewAlias("SELF"), writer:ResultTable)
        RETURN

    PRIVATE STATIC METHOD PrepareSelectOutputPlan(state AS SqlSelectExecutionState, ;
        expressionContext AS SqlExpressionEvaluationContext) AS VOID
        VAR selectCtx := state:SelectContext
        VAR plan := state:OutputPlan
        VAR projections := plan:Projections
        IF !state:AggregateMode
            CompileProjectionEvaluators(projections, expressionContext)
        ENDIF
        LOCAL dynamicCount := 0 AS INT
        FOREACH VAR projection IN projections
            IF projection:NeedsDynamicType
                dynamicCount++
            ENDIF
        NEXT
        plan:Writer:UnresolvedDynamicCount := dynamicCount
        plan:HasDynamicProjections := dynamicCount > 0
        IF plan:HasDynamicProjections
            plan:Writer:DynamicProjections := projections
            plan:Writer:PendingDynamicRows := SqlValueRows{}
        ENDIF
        IF selectCtx:IsDistinct
            // Capture collation before evaluating TOP, even when the set is built later.
            plan:DistinctComparer := SqlEqualityKeyComparer{}
        ENDIF

        EvaluateTopSpecification(selectCtx, expressionContext, OUT plan:MaxRecords, OUT plan:TopPercent, OUT plan:TopPercentValue)

        // Compile grouped expressions after aggregate input sharing has finalized the slots.
        // TOP belongs to the source scope and must be checked before ORDER BY.
        IF state:AggregateMode
            state:GroupScope := SqlGroupEvaluationScope{selectCtx, state:AggregationContext}
            expressionContext := SqlExpressionEvaluationContext{state:ChildCorrelationScope:AliasScope, ;
                state:SubqueryResults, state:GroupScope, expressionContext:NullExtendedTables, TRUE}
        ENDIF
        IF selectCtx:HavingClause != NULL
            expressionContext:GroupColumnError := SqlErrorCode.InvalidHavingClause
            state:HavingCodeBlock := SqlExpressionExecutor.CompilePredicate(selectCtx:HavingClause, expressionContext)
            expressionContext:GroupColumnError := SqlErrorCode.InvalidGroupByClause
        ENDIF
        IF state:AggregateMode
            CompileProjectionEvaluators(projections, expressionContext)
        ENDIF
        plan:HasOrderBy := selectCtx:OrderByClause:Count > 0
        plan:OrderCodeBlocks := List<SqlExpressionPlan>{selectCtx:OrderByClause:Count}
        plan:OrderProjectionIndices := INT[]{selectCtx:OrderByClause:Count}
        plan:Collector:OrderedRows := SqlResultRows{plan:IsDistinct .OR. state:AggregateMode}
        IF plan:HasOrderBy
            expressionContext:GroupColumnError := SqlErrorCode.InvalidOrderByClause
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                VAR orderItem := selectCtx:OrderByClause[orderIndex]
                VAR projIdx := ResolveOrderByProjectionIndex(orderItem:Expression, projections, selectCtx:TableAliases)
                plan:OrderProjectionIndices[orderIndex + 1] := projIdx
                IF projIdx > 0
                    plan:OrderCodeBlocks:Add(NULL)
                ELSE
                    ValidateColumns(orderItem:Expression, state:ChildCorrelationScope:AliasScope, selectCtx)
                    plan:OrderCodeBlocks:Add(SqlExpressionExecutor.CompileValue( ;
                        orderItem:Expression, expressionContext))
                ENDIF
            NEXT
            plan:ShareSortValues := CanShareSortValues(plan:OrderProjectionIndices, projections:Count)
            expressionContext:GroupColumnError := SqlErrorCode.InvalidGroupByClause
        ENDIF
        RETURN
END CLASS

END NAMESPACE
