//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Linq
USING XSharp.Data
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

/// Cached compiled plan for evaluating a simple single-table subquery in memory
/// without creating a temporary DBF cursor on each outer row.
INTERNAL CLASS SqlInMemorySubqueryPlan
    INTERNAL ProbeAliases AS SqlAliasScope
    INTERNAL InnerTable AS STRING
    INTERNAL BoundSource AS IRdd
    INTERNAL WherePlan AS SqlExpressionPlan
    INTERNAL ValuePlan AS SqlExpressionPlan
    INTERNAL AggregationContext AS SqlAggregateExecution
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL Binding AS SqlProjectionBinding
    INTERNAL IsDistinct AS LOGIC
    INTERNAL CanStopEarly AS LOGIC
    INTERNAL InnerBitmap AS RecordBitmap
    INTERNAL Lookup AS ISqlCandidateLookup

    INTERNAL METHOD PrepareAccess(query AS FoxSelectContext, aliasScope AS SqlAliasScope, innerRdd AS IRdd, stable AS LOGIC) AS VOID
        VAR aggContext := SELF:AggregationContext
        IF stable .AND. aggContext?:Direct:MinMaxField != NULL .AND. !aggContext:Direct:HasCount
            aggContext:DirectAccess:IndexRange := SqlOrderedAccess.TrySelectRange(query, aliasScope, SELF:WherePlan, innerRdd, ;
                aggContext:Direct:MinMaxField, TRUE, OUT aggContext:OrderedProbe)
            IF aggContext:OrderedProbe?:IsTrial == TRUE
                SELF:ProbeAliases := aliasScope
            ENDIF
        ENDIF
        LOCAL recordCount := (LONG)innerRdd:RecCount AS LONG
        IF stable .AND. recordCount > 0 .AND. RuntimeState.Optimize .AND. ;
           aggContext?:DirectAccess:IndexRange == NULL .AND. SELF:ProbeAliases == NULL
            VAR candidate := SqlExpressionSafety.CandidatePredicate(query:WhereClause, aliasScope, NULL, TRUE)
            SELF:SelectCandidates(query, candidate, aliasScope, innerRdd, FALSE)
        ENDIF
        RETURN

    PRIVATE METHOD SelectCandidates(query AS FoxSelectContext, candidate AS SqlExpressionContext, ;
        aliases AS SqlAliasScope, rdd AS IRdd, retry AS LOGIC) AS LOGIC
        VAR context := SELF:AggregationContext
        VAR selection := SqlSelectBitmap.Prepare(query, candidate, aliases, SELF:InnerTable, rdd, SELF:WherePlan, ;
            IIF(context == NULL, SqlDirectAggregatePlan{}, context:Direct), context?:OrderedProbe)
        IF selection:Kind == SqlSelectBitmapKind.DirectCount
            context:DirectAccess := selection:Aggregate
        ENDIF
        SELF:WherePlan := selection:Residual
        IF selection:IsExact .AND. context != NULL
            context:DirectAccess:ExactBitmap := selection:Bitmap
        ENDIF
        SELF:InnerBitmap := selection:Bitmap
        IF !retry .AND. SELF:InnerBitmap != NULL .AND. SELF:InnerBitmap:IsAllMatch()
            SELF:InnerBitmap := NULL
        ENDIF
        RETURN selection:IsExact

    INTERNAL METHOD TryReadAggregate(innerRdd AS IRdd, aggGroup AS SqlAggregateGroup) AS LOGIC
        VAR context := SELF:AggregationContext
        VAR query := SELF:GroupScope:SelectContext
        VAR aliases := SELF:ProbeAliases
        IF aliases == NULL
            RETURN SqlDirectAggregateReader.TryReadDirectAggregate(query, context, aggGroup)
        ENDIF
        IF SqlDirectAggregateReader.TryReadIndexMinMax(context, aggGroup, context:OrderedProbe, OUT VAR retryField)
            RETURN TRUE
        ENDIF
        IF retryField != NULL
            context:Plan:AggregateEvaluators[1] := SqlExpressionPlan.ForField(innerRdd, (DWORD)retryField:Ordinal)
            SELF:ProbeAliases := NULL
        ENDIF
        RETURN SELF:SelectCandidates(query, query:WhereClause, aliases, innerRdd, TRUE) .AND. ;
            SqlDirectAggregateReader.TryReadDirectAggregate(query, context, aggGroup)
END CLASS

END NAMESPACE
