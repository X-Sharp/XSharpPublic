//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Text
USING XSharp.Data.Query
USING XSharp.Parsers
USING XSharp.RDD
USING XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL PARTIAL STATIC CLASS SqlExpressionExecutor
    PRIVATE STATIC METHOD CompileTextOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        VAR plan := CompileOperand(expression, context)
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF operand IS SqlNameExpressionContext .OR. operand IS SqlCastExpressionContext
            plan:NullType := InferNullType(operand, context)
        ENDIF
        RETURN plan

    PRIVATE STATIC METHOD CompileMembership(node AS SqlExpressionPlan, candidate AS SqlExpressionContext, ;
        items AS IList<SqlExpressionContext>, context AS SqlExpressionEvaluationContext, exact AS LOGIC, negated AS LOGIC) AS VOID
        LOCAL first := IIF(exact, 1, 0) AS INT
        node:UseExactMembership := exact
        node:Negated := negated
        node:Kind := SqlExpressionPlanKind.InOp
        node:Left := CompileOperand(candidate, context)
        node:Items := List<SqlExpressionPlan>{items:Count - first}
        node:ReuseArguments := exact .AND. context:ReuseValues
        node:LiteralList := context:ReuseValues
        FOR VAR i := first TO items:Count - 1
            VAR item := CompileOperand(items[i], context)
            node:Items:Add(item)
            node:LiteralList := node:LiteralList .AND. (item:IsLiteral .OR. item:Kind == SqlExpressionPlanKind.NullLiteral)
        NEXT
        RETURN

    PRIVATE STATIC METHOD CompileLogical(pair AS SqlLogicExpressionContext, context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        VAR op := pair:Op:Type
        IF op != XTokenType.AND .AND. op != XTokenType.OR
            THROW SqlErrors.Create(SqlErrorCode.SyntaxError, "Unsupported logical operator in SQL expression")
        ENDIF
        VAR left := CompilePredicateNode(pair:Left, context)
        VAR right := CompilePredicateNode(pair:Right, context)
        VAR node := IIF(op == XTokenType.AND, SqlExpressionPlan.Conjunction(left, right, pair), ;
            SqlExpressionPlan{}{Kind := SqlExpressionPlanKind.OrOp, Source := pair, Left := left, Right := right})
        node:SubqueryResults := context:SubqueryResults
        node:UseSqlComparison := context:UseSqlComparison
        RETURN node

    PRIVATE STATIC METHOD CompileComparison(node AS SqlExpressionPlan, comparison AS SqlCompareExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS VOID
        IF comparison:Op:Type == XTokenType.DOLLAR
            node:Kind := SqlExpressionPlanKind.ContainsOp
            node:Left := CompileTextOperand(comparison:Left, context)
            node:Right := CompileTextOperand(comparison:Right, context)
        ELSE
            node:Kind := SqlExpressionPlanKind.Compare
            node:Op := SqlExpressionAnalysis.CanonicalOperator(comparison:Op:Type)
            node:Left := CompileOperand(comparison:Left, context)
            node:Right := CompileOperand(comparison:Right, context)
        ENDIF
        RETURN

    PRIVATE STATIC METHOD CompileSubquery(node AS SqlExpressionPlan, query AS SqlSubqueryExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS VOID
        node:Subquery := query
        IF query:IsExists()
            node:Kind := SqlExpressionPlanKind.Exists
            RETURN
        ELSEIF query:IsIn()
            node:Kind := SqlExpressionPlanKind.InOp
            node:Negated := query:IsNegated
        ELSEIF query:IsQuantified()
            node:Kind := SqlExpressionPlanKind.Quantified
            node:Op := SqlExpressionAnalysis.CanonicalOperator(query:Op:Type)
        ELSE
            THROW Error{"Unsupported predicate in WHERE containing a scalar subquery"}
        ENDIF
        node:Left := CompileOperand(query:ValueExpression, context)
        RETURN

    PRIVATE STATIC METHOD CompilePredicateNode(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS SqlExpressionPlan
        IF expression IS SqlParenExpressionContext VAR paren
            RETURN CompilePredicateNode(paren:Expr, context)
        ENDIF
        IF context:GroupScope != NULL
            IF TryCompileGroupedOperand(expression, context, OUT VAR groupedNode)
                RETURN groupedNode
            ENDIF
        ENDIF
        IF expression IS SqlSubqueryExpressionContext VAR scalar .AND. scalar:IsScalar()
            RETURN CompileScalar(scalar, context, SqlExpressionPlanKind.Bool)
        ELSEIF expression IS SqlLogicExpressionContext VAR pair
            RETURN CompileLogical(pair, context)
        ENDIF
        VAR node := SqlExpressionPlan{}
        node:SubqueryResults := context:SubqueryResults
        node:UseSqlComparison := context:UseSqlComparison
        IF expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
               SqlExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
            node:Kind := SqlExpressionPlanKind.NotOp
            node:Left := CompilePredicateNode(prefix:Expr, context)
        ELSEIF expression IS SqlCompareExpressionContext VAR comparison
            CompileComparison(node, comparison, context)
        ELSEIF expression IS SqlIsNullExpressionContext VAR isNullExpr
            node:Kind := SqlExpressionPlanKind.IsNull
            node:Negated := isNullExpr:IsNegated
            node:Left := CompileOperand(isNullExpr:Expr, context)
        ELSEIF expression IS SqlLikeExpressionContext VAR likeExpr
            node:Kind := SqlExpressionPlanKind.LikeOp
            node:Negated := likeExpr:IsNegated
            node:Left := CompileTextOperand(likeExpr:ValueExpression, context)
            node:Right := CompileTextOperand(likeExpr:PatternExpression, context)
            IF likeExpr:EscapeExpression != NULL
                node:Items := List<SqlExpressionPlan>{1}
                node:Items:Add(CompileTextOperand(likeExpr:EscapeExpression, context))
            ENDIF
        ELSEIF expression IS SqlBetweenExpressionContext VAR betweenExpr
            node:Kind := SqlExpressionPlanKind.BetweenOp
            node:Negated := betweenExpr:IsNegated
            node:Left := CompileOperand(betweenExpr:ValueExpression, context)
            node:Items := List<SqlExpressionPlan>{2}
            node:Items:Add(CompileOperand(betweenExpr:LowerExpression, context))
            node:Items:Add(CompileOperand(betweenExpr:UpperExpression, context))
        ELSEIF expression IS SqlCastExpressionContext VAR castExpr
            CompileCast(node, castExpr, context)
        ELSEIF expression IS SqlSubqueryExpressionContext VAR query
            CompileSubquery(node, query, context)
        ELSEIF expression IS SqlAggregateExpressionContext VAR rowCall
            CompileRowCall(node, rowCall, context)
        ELSEIF expression IS SqlInListExpressionContext VAR inList
            CompileMembership(node, inList:ValueExpression, inList:Items, context, FALSE, inList:IsNegated)
        ELSEIF expression IS SqlFunctionCallExpressionContext VAR functionCall
            CompileFunction(node, functionCall, context)
        ELSEIF expression IS SqlBinaryExpressionContext VAR arithmeticExpression
            CompileArithmetic(node, arithmeticExpression, context)
        ELSEIF expression IS SqlPrefixExpressionContext VAR valuePrefix
            node:Kind := SqlExpressionPlanKind.Prefix
            node:OperatorToken := valuePrefix:Op
            node:Left := CompileOperand(valuePrefix:Expr, context)
            node:ValueEvaluator := CompileOperationEvaluator(valuePrefix:Op, TRUE)
        ELSEIF expression IS SqlNameExpressionContext .OR. expression IS SqlLiteralExpressionContext .OR. ;
               expression IS SqlSimpleExpressionContext
            node := CompileOperand(expression, context)
            IF node:Kind != SqlExpressionPlanKind.FieldRef .AND. node:Kind != SqlExpressionPlanKind.NullLiteral
                node:Kind := SqlExpressionPlanKind.Bool
            ENDIF
        ELSE
            THROW Error{"Unsupported predicate in WHERE containing a scalar subquery"}
        ENDIF
        node:Source := expression
        RETURN node
END CLASS

END NAMESPACE
