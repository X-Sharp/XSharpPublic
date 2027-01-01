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

INTERNAL STRUCTURE SqlSubqueryExecution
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
    INTERNAL PROPERTY HasRows AS LOGIC AUTO GET PRIVATE SET
    INTERNAL PROPERTY Value AS USUAL AUTO GET PRIVATE SET
    INTERNAL PROPERTY ResultFieldDefinition AS SqlFieldDefinition AUTO GET PRIVATE SET
    INTERNAL SampledBinding AS System.Nullable<SqlProjectionBinding>
    INTERNAL SampledNullable AS LOGIC
    INTERNAL MembershipType AS STRING
    INTERNAL PROPERTY Values AS IList<USUAL> AUTO GET PRIVATE SET
    INTERNAL PROPERTY StaticValues AS LOGIC AUTO GET PRIVATE SET
    INTERNAL Strategy AS SqlSubqueryStrategy
    INTERNAL Execution AS SqlSubqueryExecution

    INTERNAL PROPERTY IsPrepared AS LOGIC AUTO GET PRIVATE SET

    INTERNAL METHOD BeginExecution(stableList AS LOGIC) AS VOID
        SELF:IsPrepared := FALSE
        SELF:StaticValues := stableList
        RETURN

    INTERNAL METHOD Defer(expression AS SqlSubqueryExpressionContext, outerScope AS SqlCorrelationScope, ;
        kind AS SqlInMemorySubqueryKind) AS LOGIC
        SWITCH kind
        CASE SqlInMemorySubqueryKind.Scalar
            SELF:Value := NULL
            IF SELF:ResultFieldDefinition == NULL
                SELF:ResultFieldDefinition := SqlScalarInference.InferCorrelatedScalarResultFieldDefinition(expression:Subquery, outerScope)
            ENDIF
        CASE SqlInMemorySubqueryKind.Exists
            SELF:HasRows := FALSE
        CASE SqlInMemorySubqueryKind.ValueList
            SELF:ReplaceValues(List<USUAL>{})
        END SWITCH
        SqlCorrelationPlanner.Prepare(expression, outerScope, SELF)
        SELF:IsPrepared := TRUE
        RETURN !SELF:Strategy:HasDecorrelatedEvaluator .OR. ;
            (SELF:Strategy:ScalarEvaluator != NULL .AND. !SELF:Strategy:ScalarEvaluator:IsCardinalitySafe)

    INTERNAL METHOD CompleteExists(found AS LOGIC) AS VOID
        SELF:HasRows := found
        SELF:IsPrepared := TRUE
        RETURN

    INTERNAL METHOD CompleteScalar(value AS USUAL, field AS SqlFieldDefinition) AS VOID
        SELF:ResultFieldDefinition := field
        SELF:RestoreScalar(value)
        RETURN

    PRIVATE METHOD ReplaceValues(rows AS IList<USUAL>) AS VOID
        IF SELF:Values IS SqlScalarRows VAR previous .AND. !Object.ReferenceEquals(previous, rows)
            previous:Dispose()
        ENDIF
        SELF:Values := rows
        RETURN

    INTERNAL METHOD TakeValues(rows REF SqlScalarRows) AS VOID
        SELF:ReplaceValues(rows)
        rows := NULL
        SELF:IsPrepared := TRUE
        RETURN

    INTERNAL METHOD RestoreScalar(value AS USUAL, prepared := TRUE AS LOGIC) AS VOID
        SELF:Value := value
        SELF:IsPrepared := prepared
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

    INTERNAL METHOD TryGetStaticValues(expression AS SqlSubqueryExpressionContext, values OUT IEnumerable<USUAL>) AS LOGIC
        values := NULL
        IF SELF:TryGet(expression, OUT VAR result) .AND. result:StaticValues .AND. result:IsPrepared
            values := result:Values
        ENDIF
        RETURN values != NULL

    INTERNAL METHOD GetRequired(expression AS SqlSubqueryExpressionContext, kind AS STRING) AS SqlSubqueryResult
        IF expression != NULL .AND. SELF:_results:TryGetValue(expression, OUT VAR result) .AND. result:IsPrepared
            IF result:Execution:GroupState != NULL
                result:Execution:RefreshGroup(expression)
            ENDIF
            RETURN result
        ENDIF
        THROW InvalidOperationException{kind + " subquery has not been prepared for execution"}
END CLASS

END NAMESPACE
