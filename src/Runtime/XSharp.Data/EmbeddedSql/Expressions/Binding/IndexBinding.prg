//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Sql

// A default binding is syntax-only. Early probes may compile a checked literal,
// but must never evaluate a row expression or read an unprepared subquery.
INTERNAL STRUCTURE SqlIndexBinding
    INTERNAL STATIC INITONLY Standalone := SqlIndexBinding{TRUE} AS SqlIndexBinding
    INTERNAL INITONLY IsStandalone AS LOGIC
    PRIVATE INITONLY _node AS SqlExpressionPlan

    PRIVATE CONSTRUCTOR(standalone AS LOGIC)
        SELF:_node := NULL
        SELF:IsStandalone := standalone

    INTERNAL CONSTRUCTOR(node AS SqlExpressionPlan)
        SELF:_node := node
        SELF:IsStandalone := FALSE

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
            RETURN pair:Op:Type == XTokenType.OR .OR. (SELF:IsStandalone .AND. pair:Op:Type == XTokenType.AND)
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

    INTERNAL METHOD TryGetKey(field AS RddFieldInfo, expression AS SqlExpressionContext, value OUT OBJECT) AS LOGIC
        value := NULL
        IF SELF:IsStandalone
            IF expression IS XBaseBoundValue VAR bound
                RETURN SqlSelectIndexTerms.SelectKeyValue(field, bound:Value, OUT value)
            ENDIF
            RETURN ExpressionAnalysis.TryExtractIntLiteral(expression, OUT VAR number) .AND. ;
                SqlSelectIndexTerms.SelectKeyValue(field, number, OUT value)
        ENDIF
        IF !SqlKeySemantics.IsBoundLiteral(field, expression)
            RETURN FALSE
        ENDIF
        IF field:FieldType == DbFieldType.Integer
            value := SqlIndexInvariant.TryEvaluateIndexInvariant(expression)
            RETURN field:Length == 4 .AND. value IS LONG
        ENDIF
        IF field:FieldType != DbFieldType.Date .AND. field:FieldType != DbFieldType.Number
            RETURN FALSE
        ENDIF
        VAR raw := IIF(SELF:IsBound, SELF:_node:Value(), EvaluateInvariant(expression, NULL))
        RETURN SqlSelectIndexTerms.SelectKeyValue(field, raw, OUT value)

    INTERNAL STATIC METHOD EvaluateInvariant(expression AS SqlExpressionContext, aliases AS IDictionary<STRING,STRING>) AS USUAL
        RETURN SqlExpressionExecutor.CompileValue(expression, SqlExpressionEvaluationContext{aliases}):Value()
END STRUCTURE

END NAMESPACE
