//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

// A default binding is syntax-only. Early probes may compile a checked literal,
// but must never evaluate a row expression or read an unprepared subquery.
INTERNAL STRUCTURE SqlIndexBinding
    // Standalone predicates can only supply signed integer literals.
    INTERNAL STATIC INITONLY IntegerLiterals := SqlIndexBinding{TRUE} AS SqlIndexBinding
    INTERNAL INITONLY IntegersOnly AS LOGIC
    PRIVATE INITONLY _node AS SqlExpressionPlan

    PRIVATE CONSTRUCTOR(integersOnly AS LOGIC)
        SELF:_node := NULL
        SELF:IntegersOnly := integersOnly

    INTERNAL CONSTRUCTOR(node AS SqlExpressionPlan)
        SELF:_node := node
        SELF:IntegersOnly := FALSE

    INTERNAL PROPERTY IsBound AS LOGIC GET SELF:_node != NULL

    INTERNAL PROPERTY Unbound AS SqlIndexBinding GET IIF(SELF:IsBound, SqlIndexBinding{}, SELF)

    INTERNAL METHOD Matches(expression AS SqlExpressionContext) AS LOGIC
        RETURN SELF:_node == NULL .OR. Object.ReferenceEquals(SELF:_node:Source, expression)

    INTERNAL METHOD CanBindRange() AS LOGIC
        VAR node := SELF:_node
        RETURN node != NULL .AND. (node:Kind == SqlExpressionPlanKind.BetweenOp .OR. ;
            node:Kind == SqlExpressionPlanKind.AndOp .OR. ;
            (node:Kind == SqlExpressionPlanKind.Compare .AND. QueryOptimizer.IsRangeOperator(node:Op)))

    INTERNAL METHOD TrySplit(pair AS SqlLogicExpressionContext, lhs OUT SqlIndexBinding, rhs OUT SqlIndexBinding) AS LOGIC
        VAR node := SELF:_node
        lhs := SELF:Unbound
        rhs := lhs
        IF node == NULL
            RETURN pair:Op:Type == XTokenType.OR
        ENDIF
        IF !SELF:Matches(pair) .OR. node:Left == NULL .OR. node:Right == NULL .OR. ;
           !(pair:Op:Type == XTokenType.AND .AND. node:Kind == SqlExpressionPlanKind.AndOp .OR. ;
             pair:Op:Type == XTokenType.OR .AND. node:Kind == SqlExpressionPlanKind.OrOp)
            RETURN FALSE
        ENDIF
        lhs := SqlIndexBinding{node:Left}
        rhs := SqlIndexBinding{node:Right}
        RETURN TRUE

    INTERNAL METHOD TryComparison(expression AS SqlCompareExpressionContext, fieldOnRight AS LOGIC, ;
        operand OUT SqlIndexBinding) AS LOGIC
        VAR node := SELF:_node
        operand := SELF:Unbound
        IF node == NULL
            RETURN TRUE
        ENDIF
        IF node:Kind != SqlExpressionPlanKind.Compare .OR. !SELF:Matches(expression)
            RETURN FALSE
        ENDIF
        operand := SqlIndexBinding{IIF(fieldOnRight, node:Left, node:Right)}
        RETURN operand:IsBound

    INTERNAL METHOD MatchesBetween(expression AS SqlBetweenExpressionContext) AS LOGIC
        VAR node := SELF:_node
        RETURN node == NULL .OR. (node:Kind == SqlExpressionPlanKind.BetweenOp .AND. ;
            SELF:Matches(expression) .AND. node:Items?:Count == 2)

    INTERNAL METHOD MatchesList(expression AS SqlInListExpressionContext) AS LOGIC
        VAR node := SELF:_node
        RETURN node == NULL .OR. (node:Kind == SqlExpressionPlanKind.InOp .AND. ;
            SELF:Matches(expression) .AND. node:Items?:Count == expression:Items:Count)

    INTERNAL METHOD Item(index AS INT) AS SqlIndexBinding
        RETURN IIF(SELF:IsBound, SqlIndexBinding{SELF:_node:Items[index]}, SELF)

    INTERNAL METHOD TryStaticValues(expression AS SqlSubqueryExpressionContext, values OUT IEnumerable<USUAL>) AS LOGIC
        values := NULL
        VAR node := SELF:_node
        RETURN node != NULL .AND. node:Kind == SqlExpressionPlanKind.InOp .AND. SELF:Matches(expression) .AND. ;
            node:SubqueryResults != NULL .AND. node:SubqueryResults:TryGetStaticValues(expression, OUT values)

    INTERNAL METHOD LiteralValue(expression AS SqlExpressionContext) AS USUAL
        RETURN IIF(SELF:IsBound, SELF:_node:Value(), EvaluateInvariant(expression, NULL))

    INTERNAL STATIC METHOD EvaluateInvariant(expression AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>) AS USUAL
        RETURN SqlExpressionExecutor.CompileValue(expression, SqlExpressionEvaluationContext{aliases}):Value()
END STRUCTURE

END NAMESPACE
