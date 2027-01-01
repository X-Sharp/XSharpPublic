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
    PRIVATE _refreshScope AS SqlCorrelationScope
    PRIVATE _results AS SqlSubqueryResultStore
    INTERNAL PROPERTY OrderBy AS IList<FoxOrderByItem> AUTO GET PRIVATE SET
    INTERNAL HasOrderBy AS LOGIC
    INTERNAL OrderCodeBlocks AS List<SqlExpressionPlan>
    INTERNAL OrderNeedsSubqueryRefresh AS LOGIC[]
    INTERNAL OrderProjectionIndices AS INT[]
    INTERNAL INITONLY Collector := SqlResultCollector{} AS SqlResultCollector
    INTERNAL ShareSortValues AS LOGIC

    INTERNAL METHOD Project(indexedOrder AS ISqlOrderedAccess, sourceValues AS USUAL[]) AS VOID
        VAR projections := SELF:Projections
        FOR LOCAL i := 1 AS DWORD TO projections:Count
            VAR projection := projections[(INT)i - 1]
            IF SELF:_refreshScope != NULL .AND. projection:HasCorrelatedSubquery
                SqlSubqueryPreparation.PrepareExpression(projection:Expression, ;
                    SELF:_refreshScope, SqlSubqueryPreparationMode.RefreshCorrelated, SELF:_results)
            ENDIF
            IF indexedOrder != NULL
                sourceValues[i] := indexedOrder:ProjectionValue((INT)i)
            ELSE
                sourceValues[i] := projection:Value()
            ENDIF
        NEXT
        RETURN

    INTERNAL METHOD SortKeys(indexedOrder AS ISqlOrderedAccess, ;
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
                    IF SELF:_refreshScope != NULL .AND. SELF:OrderNeedsSubqueryRefresh != NULL .AND. SELF:OrderNeedsSubqueryRefresh[(INT)i]
                        SqlSubqueryPreparation.PrepareExpression(SELF:OrderBy[(INT)i - 1]:Expression, ;
                            SELF:_refreshScope, SqlSubqueryPreparationMode.RefreshCorrelated, SELF:_results)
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
        VAR name := SqlEngine.SelectResultAlias(query)
        SELF:Writer:Destination:Bind(name, SqlOwnedCursor{SqlWorkarea.TryGetRdd(name)}, SqlSourceBinding.ContainsName(tables, name))
        RETURN

    INTERNAL METHOD CompileProjectionEvaluators(context AS SqlExpressionEvaluationContext) AS VOID
        FOREACH VAR projection IN SELF:Projections
            projection:Evaluator := SqlExpressionExecutor.CompileValue(projection:Expression, context)
            projection:Evaluator:ValidateProjection()
        NEXT
        RETURN

    INTERNAL METHOD Prepare(selectCtx AS FoxSelectContext, grouped AS LOGIC, scope AS SqlCorrelationScope, ;
        expressionContext AS SqlExpressionEvaluationContext) AS VOID
        VAR projections := SELF:Projections
        IF !grouped
            SELF:_refreshScope := scope
            SELF:_results := expressionContext:SubqueryResults
            SELF:CompileProjectionEvaluators(expressionContext)
        ENDIF
        SELF:HasDynamicProjections := SELF:Writer:Schema:Prepare(projections)
        IF selectCtx:IsDistinct
            // Capture collation before evaluating TOP, even when the set is built later.
            SELF:DistinctComparer := SqlEqualityKeyComparer{}
        ENDIF

        EvaluateTopSpecification(selectCtx, expressionContext, OUT SELF:MaxRecords, OUT SELF:TopPercent, OUT SELF:TopPercentValue)

        SELF:Collector:Initialize(SELF:IsDistinct .OR. grouped)
        RETURN

    INTERNAL METHOD BindOrder(selectCtx AS FoxSelectContext, aliases AS SqlAliasScope, ;
        expressionContext AS SqlExpressionEvaluationContext) AS VOID
        VAR projections := SELF:Projections
        SELF:OrderBy := selectCtx:OrderByClause
        SELF:HasOrderBy := SELF:OrderBy:Count > 0
        SELF:OrderCodeBlocks := List<SqlExpressionPlan>{selectCtx:OrderByClause:Count}
        SELF:OrderProjectionIndices := INT[]{selectCtx:OrderByClause:Count}
        IF SELF:HasOrderBy
            expressionContext:GroupColumnError := SqlErrorCode.InvalidOrderByClause
            FOR LOCAL orderIndex := 0 AS INT TO selectCtx:OrderByClause:Count - 1
                VAR orderItem := selectCtx:OrderByClause[orderIndex]
                VAR projIdx := ResolveOrderByProjectionIndex(orderItem:Expression, projections, selectCtx:TableAliases)
                SELF:OrderProjectionIndices[orderIndex + 1] := projIdx
                IF projIdx > 0
                    SELF:OrderCodeBlocks:Add(NULL)
                ELSE
                    SqlColumnValidation.ValidateColumns(orderItem:Expression, aliases, selectCtx)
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
