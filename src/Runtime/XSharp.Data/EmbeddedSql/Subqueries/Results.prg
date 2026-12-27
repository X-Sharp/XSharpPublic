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
    INTERNAL InnerTable AS STRING
    INTERNAL BoundSource AS IRdd
    INTERNAL WherePlan AS SqlExpressionPlan
    INTERNAL ValuePlan AS SqlExpressionPlan
    INTERNAL AggregationContext AS SqlSelectAggregationContext
    INTERNAL GroupScope AS SqlGroupEvaluationScope
    INTERNAL Binding AS SqlProjectionBinding
    INTERNAL IsDistinct AS LOGIC
    INTERNAL CanStopEarly AS LOGIC
    INTERNAL InnerBitmap AS RecordBitmap
    INTERNAL Temporary AS SqlTemporaryLookup
END CLASS

/// Runtime result values for one subquery expression node during a single query execution.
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
    INTERNAL IsPrepared AS LOGIC
    INTERNAL ExistsEvaluator AS SqlCorrelatedExistsEvaluator
    INTERNAL InEvaluator AS SqlCorrelatedInEvaluator
    INTERNAL ScalarEvaluator AS SqlCorrelatedScalarEvaluator
    INTERNAL ScalarMemo AS SqlCorrelatedScalarMemo
    INTERNAL InMemoryPlan AS SqlInMemorySubqueryPlan
    INTERNAL InMemoryPlanUnavailable AS LOGIC
    INTERNAL GroupState AS SqlSelectExecutionState
    INTERNAL LastGroup AS SqlAggregateGroup

    INTERNAL PROPERTY HasDecorrelatedEvaluator AS LOGIC GET SELF:ExistsEvaluator != NULL .OR. SELF:InEvaluator != NULL .OR. SELF:ScalarEvaluator != NULL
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
        IF expression != NULL .AND. SELF:_results:TryGetValue(expression, OUT VAR result) .AND. result:IsPrepared
            IF result:GroupState != NULL
                SqlEngine.RefreshGroupSubquery(expression, result)
            ENDIF
            RETURN result
        ENDIF
        THROW InvalidOperationException{kind + " subquery has not been prepared for execution"}
END CLASS

END NAMESPACE
