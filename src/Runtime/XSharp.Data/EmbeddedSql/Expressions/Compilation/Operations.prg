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
    PRIVATE STATIC METHOD CompileCast(node AS SqlExpressionPlan, castExpr AS SqlCastExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS VOID
        node:Kind := SqlExpressionPlanKind.CastOp
        node:CastField := SqlFieldInference.InferCastFieldDefinition(castExpr)
        IF !SqlExpressionAnalysis.IsNullLiteralExpression(castExpr:Expr)
            node:CastInput := SqlFieldInference.InferScalarProjectionFieldDefinition(castExpr:Expr, context:TableAliases, ;
                context:GroupScope?:SelectContext?:DerivedTables, context:SubqueryResults)
        ENDIF
        node:ConstantArithmetic := SqlExpressionContext.Unwrap(castExpr:Expr) IS SqlBinaryExpressionContext .AND. ;
            SqlExpressionAnalysis.IsConstantArithmetic(castExpr:Expr)
        node:Left := CompileOperand(castExpr:Expr, context)
        RETURN

    PRIVATE STATIC METHOD CompileArithmetic(node AS SqlExpressionPlan, arithmeticExpression AS SqlBinaryExpressionContext, ;
        context AS SqlExpressionEvaluationContext) AS VOID
        node:Kind := SqlExpressionPlanKind.Arithmetic
        node:OperatorToken := arithmeticExpression:Op
        node:Left := CompileOperand(arithmeticExpression:Left, context)
        node:Right := CompileOperand(arithmeticExpression:Right, context)
        node:ValueEvaluator := context:Dialect:BindOperation(arithmeticExpression:Op:Type) ?? ;
            CompileOperationEvaluator(arithmeticExpression:Op, FALSE)
        RETURN

    PRIVATE STATIC METHOD CompileOperationEvaluator(operatorToken AS XToken, unary AS LOGIC) AS CODEBLOCK
        IF operatorToken == NULL
            RETURN NULL
        ENDIF
        VAR source := StringBuilder{}
        source:Append("{|__sqlLeft")
        IF !unary
            source:Append(", __sqlRight")
        ENDIF
        source:Append("| ")
        IF unary
            source:Append(operatorToken:Text)
            source:Append("__sqlLeft")
        ELSE
            source:Append("__sqlLeft ")
            source:Append(operatorToken:Text)
            source:Append(" __sqlRight")
        ENDIF
        source:Append("}")
        TRY
            RETURN MCompile(source:ToString())
        CATCH AS Exception
            // Keep the row-time compiler as a fallback if this macro cannot be
            // prepared in the current runtime context.
            RETURN NULL
        END TRY
END CLASS

END NAMESPACE
