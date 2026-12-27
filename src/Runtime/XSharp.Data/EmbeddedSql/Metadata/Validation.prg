//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Internal
USING XSharp.Parsers

BEGIN NAMESPACE XSharp.Data.Sql

INTERNAL STATIC CLASS SqlProjectionValidation
    // Only constrain positions with a known VFP signature. Unknown argument
    // types and callbacks are left to the evaluator.
    INTERNAL STATIC METHOD ArgumentTypes(kind AS XTokenType, index AS INT) AS STRING
        SWITCH kind
        CASE XTokenType.FN_LEFT
        CASE XTokenType.FN_RIGHT
        CASE XTokenType.FN_SUBSTR
        CASE XTokenType.FN_REPLICATE
            RETURN IIF(index == 0, "CVMQW", "INFBY")
        CASE XTokenType.FN_LEN
        CASE XTokenType.FN_ASC
        CASE XTokenType.FN_VAL
        CASE XTokenType.FN_UPPER
        CASE XTokenType.FN_LOWER
        CASE XTokenType.FN_PROPER
        CASE XTokenType.FN_ALLTRIM
        CASE XTokenType.FN_LTRIM
        CASE XTokenType.FN_RTRIM
        CASE XTokenType.FN_TRIM
        CASE XTokenType.FN_CTOD
        CASE XTokenType.FN_STOD
        CASE XTokenType.FN_CTOT
            RETURN IIF(index == 0, "CVMQW", NULL)
        CASE XTokenType.FN_SPACE
        CASE XTokenType.FN_CHR
        CASE XTokenType.FN_STR
        CASE XTokenType.FN_ABS
        CASE XTokenType.FN_INT
        CASE XTokenType.FN_ROUND
        CASE XTokenType.FN_MOD
        CASE XTokenType.FN_FLOOR
        CASE XTokenType.FN_CEILING
        CASE XTokenType.FN_SIGN
        CASE XTokenType.FN_SQRT
        CASE XTokenType.FN_EXP
        CASE XTokenType.FN_LOG
        CASE XTokenType.FN_LOG10
            RETURN "INFBY"
        CASE XTokenType.FN_DTOT
            RETURN "D"
        CASE XTokenType.FN_TTOD
            RETURN "T"
        CASE XTokenType.FN_YEAR
        CASE XTokenType.FN_MONTH
        CASE XTokenType.FN_DAY
        CASE XTokenType.FN_HOUR
        CASE XTokenType.FN_MINUTE
        CASE XTokenType.FN_SEC
        CASE XTokenType.FN_DTOS
        CASE XTokenType.FN_DTOC
        CASE XTokenType.FN_GOMONTH
        CASE XTokenType.FN_DOW
        CASE XTokenType.FN_WEEK
            RETURN IIF(index == 0, "DT", "INFBY")
        END SWITCH
        RETURN NULL

    INTERNAL STATIC METHOD ValidateArgument(accepted AS STRING, code AS STRING) AS VOID
        IF !String.IsNullOrEmpty(code) .AND. code != "X" .AND. !accepted:Contains(code)
            THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
        ENDIF
        RETURN

    INTERNAL STATIC METHOD IsTextField(code AS STRING) AS LOGIC
        RETURN code == "C" .OR. code == "V" .OR. code == "M"

    // Use declared types and safe conditional sampling. Never evaluate a
    // projection just to validate it, especially before a write.
    INTERNAL STATIC METHOD ValidateProjectionType(expression AS SqlExpressionContext, scope AS SqlAliasScope, ;
        query AS FoxSelectContext, needsType := TRUE AS LOGIC) AS VOID
        VAR item := SqlExpressionContext.Unwrap(expression)
        VAR fox := RuntimeState.Dialect == XSharpDialect.FoxPro
        IF SqlExpressionAnalysis.IsNullLiteralExpression(item)
            IF needsType
                THROW UnknownColumnType()
            ENDIF
        ELSEIF item IS SqlCastExpressionContext VAR castExpr
            IF SqlExpressionAnalysis.IsNullLiteralExpression(castExpr:Expr)
                IF castExpr:Nullable:HasValue .AND. !castExpr:Nullable:Value
                    THROW SqlErrors.Create(SqlErrorCode.CastDoesNotAcceptNull, "CAST expression does not accept NULL values")
                ENDIF
            ELSE
                IF fox
                    ValidateProjectionType(castExpr:Expr, scope, query, FALSE)
                ENDIF
                VAR input := SqlFieldInference.InferScalarProjectionFieldDefinition(castExpr:Expr, scope, query:DerivedTables)
                SqlExpressionPlan.ValidateCastTypes(input?:TypeCode, castExpr:TargetType)
            ENDIF
        ELSEIF item IS SqlBinaryExpressionContext VAR binary .AND. !(item IS SqlLogicExpressionContext)
            VAR comparison := item IS SqlCompareExpressionContext
            IF !comparison .OR. fox
                ValidateProjectionType(binary:Left, scope, query, needsType .AND. !comparison)
                ValidateProjectionType(binary:Right, scope, query, needsType .AND. !comparison)
            ENDIF
            IF SqlExpressionAnalysis.IsNullLiteralExpression(binary:Left) .OR. SqlExpressionAnalysis.IsNullLiteralExpression(binary:Right)
                RETURN
            ENDIF
            IF !comparison
                SqlDialectEvaluator.Current:ValidateArithmetic(binary:Op:Type, binary:Left, binary:Right, ;
                    SqlFunctionInference{scope, query:DerivedTables, NULL, NULL})
            ENDIF
            VAR left := SqlFieldInference.InferScalarProjectionFieldDefinition(binary:Left, scope, query:DerivedTables)
            VAR right := SqlFieldInference.InferScalarProjectionFieldDefinition(binary:Right, scope, query:DerivedTables)
            IF fox .AND. left != NULL .AND. right != NULL .AND. ;
               (IsTextField(left:TypeCode) .OR. IsTextField(right:TypeCode))
                SWITCH binary:Op:Type
                CASE XTokenType.MULT
                CASE XTokenType.DIV
                    THROW SqlExpressionPlan.LogicalError(SqlErrorCode.DataTypeMismatch)
                CASE XTokenType.MOD
                CASE XTokenType.EXP
                    THROW SqlExpressionPlan.LogicalError(SqlErrorCode.InvalidFunctionArgument)
                END SWITCH
            ENDIF
            IF left != NULL .AND. right != NULL .AND. ;
               ((SqlKeySemantics.IsNumeric(left:TypeCode) .AND. IsTextField(right:TypeCode)) .OR. ;
                (SqlKeySemantics.IsNumeric(right:TypeCode) .AND. IsTextField(left:TypeCode)))
                THROW SqlErrors.Create(SqlErrorCode.OperatorOperandMismatch, "Operator/operand type mismatch")
            ENDIF
        ELSEIF item IS SqlPrefixExpressionContext VAR prefix
            IF prefix:Op:Type == XTokenType.PLUS .OR. prefix:Op:Type == XTokenType.MINUS
                ValidateProjectionType(prefix:Expr, scope, query, needsType)
            ELSEIF fox .AND. SqlExpressionAnalysis.CanonicalOperator(prefix:Op:Type) == XTokenType.NOT
                ValidateProjectionType(prefix:Expr, scope, query, FALSE)
                SqlExpressionExecutor.ValidateLogicalOperand(prefix:Expr, SqlExpressionEvaluationContext{scope}, SqlErrorCode.DataTypeMismatch)
            ENDIF
        ELSEIF item IS SqlFunctionCallExpressionContext VAR fn .AND. fn:Exprs != NULL .AND. fn:Exprs:Count > 0
            VAR kind := fn:FunctionToken:Type
            IF SqlFunctionMetadata.IsConditional(kind)
                VAR inference := SqlFunctionInference{scope, query:DerivedTables, NULL, NULL}
                VAR selected := inference:Sampler:PreferredArgument(kind, fn:Exprs)
                IF fox
                    // Check only conditions reached by the safe metadata sample.
                    FOR VAR i := 0 TO Math.Min(fn:Exprs:Count - 2, Math.Max(0, selected - 1)) STEP 2
                        ValidateProjectionType(fn:Exprs[i], scope, query, FALSE)
                        SqlExpressionExecutor.ValidateLogicalOperand(fn:Exprs[i], SqlExpressionEvaluationContext{scope}, SqlErrorCode.InvalidFunctionArgument)
                    NEXT
                ENDIF
                IF selected >= 0 .AND. !SqlExpressionAnalysis.IsNullLiteralExpression(fn:Exprs[selected])
                    ValidateProjectionType(fn:Exprs[selected], scope, query, needsType)
                ENDIF
            ELSEIF kind == XTokenType.FN_NVL .OR. kind == XTokenType.FN_EVL .OR. ;
                   (fox .AND. (SqlFunctionMetadata.IsSqlScalar(fn) .OR. SqlFunctionMetadata.IsKnownNullPropagatingFunction(kind)))
                FOR VAR i := 0 TO fn:Exprs:Count - 1
                    VAR arg := fn:Exprs[i]
                    IF fox .AND. needsType .AND. SqlExpressionAnalysis.IsNullLiteralExpression(arg) .AND. ;
                       (kind == XTokenType.FN_MOD .OR. kind == XTokenType.FN_LEFT .OR. kind == XTokenType.FN_RIGHT .OR. ;
                        kind == XTokenType.FN_SPACE .OR. kind == XTokenType.FN_REPLICATE .OR. (kind == XTokenType.FN_STR .AND. i < 2))
                        THROW UnknownColumnType()
                    ENDIF
                    IF !SqlExpressionAnalysis.IsNullLiteralExpression(arg)
                        ValidateProjectionType(arg, scope, query, needsType .AND. ;
                            (kind == XTokenType.FN_NVL .OR. kind == XTokenType.FN_EVL .OR. kind == XTokenType.FN_ABS))
                        IF fox .AND. needsType
                            SqlVfpDialectEvaluator.ValidateDimension(fn, i, SqlFunctionInference{scope, query:DerivedTables, NULL, NULL})
                        ENDIF
                        VAR accepted := ArgumentTypes(kind, i)
                        IF fox .AND. accepted != NULL
                            VAR field := SqlFieldInference.InferScalarProjectionFieldDefinition(arg, scope, query:DerivedTables)
                            IF field != NULL
                                ValidateArgument(accepted, field:TypeCode)
                            ENDIF
                        ENDIF
                    ENDIF
                NEXT
                IF fox .AND. kind == XTokenType.FN_MOD
                    SqlDialectEvaluator.Current:ValidateArithmetic(XTokenType.MOD, fn:Exprs[0], fn:Exprs[1], ;
                        SqlFunctionInference{scope, query:DerivedTables, NULL, NULL})
                ENDIF
            ENDIF
        ENDIF
        RETURN

    INTERNAL STATIC METHOD UnknownColumnType() AS Error
        RETURN SqlErrors.Create(SqlErrorCode.CannotDetermineColumnType, "Cannot determine datatype of SQL column")
END CLASS

END NAMESPACE
