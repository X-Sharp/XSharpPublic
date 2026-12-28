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

/// Compiles expression contexts into reusable value or predicate plans.
/// Query preparation, work-area positioning, and optimization stay with the caller.
INTERNAL PARTIAL STATIC CLASS SqlExpressionExecutor
    INTERNAL STATIC METHOD CompileValue(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, facts := NULL AS SqlExpressionFacts) AS SqlExpressionPlan
        RETURN CompileOperand(expression, context, facts)

    // Optional plans can fall back to ordinary execution on expression compilation errors.
    INTERNAL STATIC METHOD TryCompileValue(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, plan OUT SqlExpressionPlan) AS LOGIC
        TRY
            plan := CompileValue(expression, context)
            RETURN plan != NULL
        CATCH failure AS Exception WHEN !SqlErrors.IsFatalOrStorageException(failure)
            plan := NULL
            RETURN FALSE
        END TRY

    INTERNAL STATIC METHOD CompilePredicate(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, facts := NULL AS SqlExpressionFacts) AS SqlExpressionPlan
        IF !context:UseSqlComparison
            RETURN CompilePredicateNode(expression, context)
        ENDIF
        // Check declared operands even when the source has no records. Dynamic
        // values and conditional branches are checked only when evaluated.
        ValidateLogicalOperand(expression, context, SqlErrorCode.InvalidWhereClause)
        RETURN CompileOperand(expression, context, facts, TRUE)

    INTERNAL STATIC METHOD ValidateLogicalOperand(expression AS SqlExpressionContext, ;
        context AS SqlExpressionEvaluationContext, code AS SqlErrorCode) AS VOID
        VAR operand := SqlExpressionContext.Unwrap(expression)
        IF operand IS SqlLogicExpressionContext VAR logicExpr
            ValidateLogicalOperand(logicExpr:Left, context, SqlErrorCode.InvalidFunctionArgument)
            ValidateLogicalOperand(logicExpr:Right, context, SqlErrorCode.InvalidFunctionArgument)
        ELSEIF operand IS SqlPrefixExpressionContext VAR prefix .AND. ;
               SqlExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
            ValidateLogicalOperand(prefix:Expr, context, SqlErrorCode.DataTypeMismatch)
        ELSEIF operand IS SqlFunctionCallExpressionContext VAR fn .AND. code == SqlErrorCode.InvalidWhereClause .AND. ;
               SqlFunctionMetadata.IsConditional(fn:FunctionToken:Type)
            ValidateLogicalOperand(fn:Exprs[0], context, SqlErrorCode.InvalidFunctionArgument)
        ELSEIF operand IS SqlLiteralExpressionContext VAR literal
            IF literal:Token:Type != XTokenType.TRUE_CONST .AND. literal:Token:Type != XTokenType.FALSE_CONST .AND. ;
               (literal:Token:Type != XTokenType.NULL .OR. code == SqlErrorCode.InvalidWhereClause)
                THROW SqlExpressionPlan.LogicalError(code)
            ENDIF
        ELSEIF operand IS SqlNameExpressionContext .OR. operand IS SqlCastExpressionContext
            VAR typeCode := InferNullType(operand, context)
            IF typeCode != "X" .AND. typeCode != "L"
                THROW SqlExpressionPlan.LogicalError(code)
            ENDIF
        ENDIF
        RETURN
END CLASS

END NAMESPACE
