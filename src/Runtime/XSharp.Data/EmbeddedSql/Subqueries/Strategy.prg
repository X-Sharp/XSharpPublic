//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD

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
END CLASS

INTERNAL STRUCTURE SqlSubqueryStrategy
    INTERNAL ExistsEvaluator AS SqlCorrelatedExistsEvaluator
    INTERNAL InEvaluator AS ISqlMembership
    INTERNAL ScalarEvaluator AS SqlCorrelatedScalarEvaluator
    INTERNAL ScalarMemo AS SqlCorrelatedScalarMemo
    INTERNAL InMemoryPlan AS SqlInMemorySubqueryPlan
    INTERNAL InMemoryPlanUnavailable AS LOGIC
    INTERNAL Quantified AS ISqlQuantifiedLookup

    INTERNAL PROPERTY HasDecorrelatedEvaluator AS LOGIC GET SELF:ExistsEvaluator != NULL .OR. SELF:InEvaluator != NULL .OR. SELF:ScalarEvaluator != NULL

    // UPDATE evaluates this scalar against the original key before applying SET.
    INTERNAL METHOD TakeScalarEvaluator() AS SqlCorrelatedScalarEvaluator
        VAR evaluator := SELF:ScalarEvaluator
        SELF:ScalarEvaluator := NULL
        RETURN evaluator

    // A decorrelated scalar may still need a cardinality check for the current outer key.
    INTERNAL METHOD HandlesRefresh(mode AS SqlSubqueryPreparationMode) AS LOGIC
        IF mode != SqlSubqueryPreparationMode.RefreshCorrelated .OR. !SELF:HasDecorrelatedEvaluator
            RETURN FALSE
        ENDIF
        IF SELF:ScalarEvaluator != NULL .AND. !SELF:ScalarEvaluator:IsCardinalitySafe
            SELF:ScalarEvaluator:CheckCardinality()
        ENDIF
        RETURN TRUE

    INTERNAL METHOD BindMembership(lookup AS ISqlMembership, quantified AS LOGIC) AS VOID
        IF quantified
            SELF:Quantified := lookup ASTYPE ISqlQuantifiedLookup
            IF SELF:Quantified == NULL
                RETURN
            ENDIF
        ENDIF
        SELF:InEvaluator := lookup
        RETURN
END STRUCTURE

END NAMESPACE
