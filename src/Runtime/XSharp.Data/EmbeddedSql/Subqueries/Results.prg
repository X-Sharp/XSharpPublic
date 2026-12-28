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

INTERNAL ENUM SqlInMemorySubqueryKind
    MEMBER Exists := 0
    MEMBER Scalar := 1
    MEMBER ValueList := 2
    MEMBER ScalarBranch := 3
END ENUM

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

INTERNAL STRUCTURE SqlSubqueryExecution
    INTERNAL IsPrepared AS LOGIC
    INTERNAL GroupState AS SqlGroupEvaluationScope
    PRIVATE LastGroup AS SqlAggregateGroup

    // Aliases compile to their original expression. Refresh that node on its first
    // read in a group, or on every input row when evaluating an aggregate argument.
    INTERNAL METHOD RefreshGroup(expression AS SqlSubqueryExpressionContext) AS VOID
        VAR state := SELF:GroupState
        VAR group := state:CurrentGroup
        IF group != NULL
            IF group == SELF:LastGroup
                RETURN
            ENDIF
            IF group:SourceRecordNumbers != NULL
                SqlRowPosition.Restore(state:TableNames, state:AggregationContext:SourceRdds, group:SourceRecordNumbers, state:OuterJoinState)
            ENDIF
        ENDIF
        SqlSubqueryPreparation.PrepareSubquery(expression, state:ChildCorrelationScope, SqlSubqueryPreparationMode.RefreshCorrelated, state:SubqueryResults)
        SELF:LastGroup := group
        RETURN
END STRUCTURE

/// Runtime result values for one expression in this statement.
INTERNAL CLASS SqlSubqueryResult
    INTERNAL HasRows AS LOGIC
    INTERNAL Value AS USUAL
    INTERNAL ResultFieldDefinition AS SqlFieldDefinition
    INTERNAL SampledBinding AS System.Nullable<SqlProjectionBinding>
    INTERNAL SampledNullable AS LOGIC
    INTERNAL MembershipType AS STRING
    PRIVATE _values AS IList<USUAL>
    INTERNAL PROPERTY Values AS IList<USUAL>
        GET
            RETURN SELF:_values
        END GET
        SET
            IF SELF:_values IS SqlScalarRows VAR previous .AND. !Object.ReferenceEquals(previous, value)
                previous:Dispose()
            ENDIF
            SELF:_values := value
        END SET
    END PROPERTY
    INTERNAL StaticValues AS LOGIC
    INTERNAL Strategy AS SqlSubqueryStrategy
    INTERNAL Execution AS SqlSubqueryExecution

    INTERNAL METHOD RestoreScalar(value AS USUAL, prepared := TRUE AS LOGIC) AS VOID
        SELF:Value := value
        SELF:Execution:IsPrepared := prepared
        RETURN

    INTERNAL METHOD RememberBinding(binding AS SqlProjectionBinding, nullable AS LOGIC) AS VOID
        SELF:SampledBinding := binding
        SELF:SampledNullable := nullable
        RETURN
END CLASS

/// Per-execution storage mapping parsed subquery AST nodes to their prepared runtime results,
/// keeping parsed AST nodes free of mutable execution state.
INTERNAL CLASS SqlSubqueryResultStore
    INTERNAL StableSelect AS LOGIC
    PRIVATE _results AS Dictionary<SqlSubqueryExpressionContext, SqlSubqueryResult>

    INTERNAL CONSTRUCTOR()
        SELF:_results := Dictionary<SqlSubqueryExpressionContext, SqlSubqueryResult>{}
        RETURN

    INTERNAL METHOD GetOrCreate(expression AS SqlSubqueryExpressionContext) AS SqlSubqueryResult
        IF !SELF:_results:TryGetValue(expression, OUT VAR result)
            result := SqlSubqueryResult{}
            SELF:_results[expression] := result
        ENDIF
        RETURN result

    INTERNAL METHOD TryGet(expression AS SqlSubqueryExpressionContext, result OUT SqlSubqueryResult) AS LOGIC
        IF expression == NULL
            result := NULL
            RETURN FALSE
        ENDIF
        RETURN SELF:_results:TryGetValue(expression, OUT result)

    INTERNAL METHOD GetRequired(expression AS SqlSubqueryExpressionContext, kind AS STRING) AS SqlSubqueryResult
        IF expression != NULL .AND. SELF:_results:TryGetValue(expression, OUT VAR result) .AND. result:Execution:IsPrepared
            IF result:Execution:GroupState != NULL
                result:Execution:RefreshGroup(expression)
            ENDIF
            RETURN result
        ENDIF
        THROW InvalidOperationException{kind + " subquery has not been prepared for execution"}
END CLASS

END NAMESPACE
