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

/// Bound projection and ordering configuration for one SELECT branch.
INTERNAL PARTIAL CLASS SqlSelectOutputPlan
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
                SqlSubqueryPreparation.PrepareExpression(projection:Expression, ;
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
                        SqlSubqueryPreparation.PrepareExpression(state:SelectContext:OrderByClause[(INT)i - 1]:Expression, ;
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

    INTERNAL METHOD BindTarget(query AS FoxSelectContext, tables AS IList<STRING>) AS VOID
        VAR writer := SELF:Writer
        writer:ResultTable := SqlEngine.SelectResultAlias(query)
        writer:OriginalCursor := SqlOwnedCursor{SqlWorkarea.TryGetRdd(writer:ResultTable)}
        writer:SelfReplacing := SqlSourceBinding.ContainsName(tables, writer:ResultTable)
        writer:WriteAlias := IIF(writer:SelfReplacing, SqlTemporaryNames.NewAlias("SELF"), writer:ResultTable)
        RETURN

    PRIVATE METHOD CompileProjectionEvaluators(context AS SqlExpressionEvaluationContext) AS VOID
        FOREACH VAR projection IN SELF:Projections
            projection:Evaluator := SqlExpressionExecutor.CompileValue(projection:Expression, context)
            projection:Evaluator:ValidateProjection()
        NEXT
        RETURN

    INTERNAL METHOD Prepare(state AS SqlSelectExecutionState, ;
        expressionContext AS SqlExpressionEvaluationContext) AS VOID
        VAR selectCtx := state:SelectContext
        VAR projections := SELF:Projections
        IF !state:AggregateMode
            SELF:CompileProjectionEvaluators(expressionContext)
        ENDIF
        LOCAL dynamicCount := 0 AS INT
        FOREACH VAR projection IN projections
            IF projection:NeedsDynamicType
                dynamicCount++
            ENDIF
        NEXT
        SELF:Writer:UnresolvedDynamicCount := dynamicCount
        SELF:HasDynamicProjections := dynamicCount > 0
        IF SELF:HasDynamicProjections
            SELF:Writer:DynamicProjections := projections
            SELF:Writer:PendingDynamicRows := SqlValueRows{}
        ENDIF
        IF selectCtx:IsDistinct
            // Capture collation before evaluating TOP, even when the set is built later.
            SELF:DistinctComparer := SqlEqualityKeyComparer{}
        ENDIF

        EvaluateTopSpecification(selectCtx, expressionContext, OUT SELF:MaxRecords, OUT SELF:TopPercent, OUT SELF:TopPercentValue)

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
            SELF:CompileProjectionEvaluators(expressionContext)
        ENDIF
        SELF:HasOrderBy := selectCtx:OrderByClause:Count > 0
        SELF:OrderCodeBlocks := List<SqlExpressionPlan>{selectCtx:OrderByClause:Count}
        SELF:OrderProjectionIndices := INT[]{selectCtx:OrderByClause:Count}
        SELF:Collector:Initialize(SELF:IsDistinct .OR. state:AggregateMode)
        IF SELF:HasOrderBy
            expressionContext:GroupColumnError := SqlErrorCode.InvalidOrderByClause
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                VAR orderItem := selectCtx:OrderByClause[orderIndex]
                VAR projIdx := ResolveOrderByProjectionIndex(orderItem:Expression, projections, selectCtx:TableAliases)
                SELF:OrderProjectionIndices[orderIndex + 1] := projIdx
                IF projIdx > 0
                    SELF:OrderCodeBlocks:Add(NULL)
                ELSE
                    SqlColumnValidation.ValidateColumns(orderItem:Expression, state:ChildCorrelationScope:AliasScope, selectCtx)
                    SELF:OrderCodeBlocks:Add(SqlExpressionExecutor.CompileValue( ;
                        orderItem:Expression, expressionContext))
                ENDIF
            NEXT
            SELF:ShareSortValues := CanShareSortValues(SELF:OrderProjectionIndices, projections:Count)
            expressionContext:GroupColumnError := SqlErrorCode.InvalidGroupByClause
        ENDIF
        RETURN
END CLASS

END NAMESPACE
