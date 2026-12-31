//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Parsers
USING XSharp.Data
USING XSharp
USING XSharp.RDD
USING XSharp.RDD.Enums
USING XSharp.RDD.Support

BEGIN NAMESPACE XSharp.Data.Query

PUBLIC PARTIAL CLASS QueryOptimizer
    PRIVATE STATIC METHOD IsOptimizable(expression AS SqlExpressionContext, tableAliases AS IDictionary<STRING, STRING>) AS LOGIC
        IF expression == NULL
            RETURN FALSE
        ENDIF
        // Literal, variable, or pure-function invariant expressions are evaluated once as seek keys.
        IF SqlIndexInvariant.IsInvariantExpression(expression, tableAliases)
            RETURN TRUE
        ENDIF
        IF expression IS SqlNameExpressionContext
            RETURN SqlAliasScope.GetEffectiveTableDependencies(expression, tableAliases):Count == 1
        ENDIF

        // For parenthesized expressions, check the inner expression
        IF expression IS SqlParenExpressionContext VAR parenExpr
            RETURN IsOptimizable(parenExpr:Expr, tableAliases)
        ENDIF

        // Pure supported expression targets (e.g. UPPER(col), LOWER(col), DTOS(col), LEFT(col, n), DELETED())
        IF expression IS SqlFunctionCallExpressionContext VAR fnCall
            RETURN TryExtractOptimizableTarget(fnCall, tableAliases, OUT VAR _)
        ENDIF

        // Indexed IS NULL predicate on a single-table column
        IF expression IS SqlIsNullExpressionContext VAR isNullExpr
            IF isNullExpr:IsNegated .OR. isNullExpr:Expr == NULL
                RETURN FALSE
            ENDIF
            RETURN TryExtractSingleTableField(isNullExpr:Expr, tableAliases, OUT VAR _, OUT VAR _)
        ENDIF

        IF expression IS SqlCompareExpressionContext VAR compExpr
            RETURN TryExtractSimpleComparison(compExpr, tableAliases, OUT VAR info) .AND. ;
                CanOptimizeComparison(info, tableAliases)
        ENDIF

        IF expression IS SqlBetweenExpressionContext VAR betweenExpr
            IF betweenExpr:IsNegated .OR. betweenExpr:ValueExpression == NULL .OR. ;
               betweenExpr:LowerExpression == NULL .OR. betweenExpr:UpperExpression == NULL
                RETURN FALSE
            ENDIF
            RETURN TryExtractOptimizableTarget(betweenExpr:ValueExpression, tableAliases, OUT VAR betweenTarget) .AND. ;
                   !betweenTarget:IsDeletedExpression .AND. ;
                   SqlIndexInvariant.IsInvariantExpression(betweenExpr:LowerExpression, tableAliases) .AND. ;
                   SqlIndexInvariant.IsInvariantExpression(betweenExpr:UpperExpression, tableAliases)
        ENDIF

        IF expression IS SqlInListExpressionContext VAR inExpr
            IF inExpr:IsNegated .OR. inExpr:ValueExpression == NULL .OR. ;
               inExpr:Items == NULL .OR. inExpr:Items:Count == 0
                RETURN FALSE
            ENDIF
            IF !TryExtractOptimizableTarget(inExpr:ValueExpression, tableAliases, OUT VAR inTarget) .OR. ;
               inTarget:IsDeletedExpression
                RETURN FALSE
            ENDIF
            FOREACH VAR item IN inExpr:Items
                IF !SqlIndexInvariant.IsInvariantExpression(item, tableAliases)
                    RETURN FALSE
                ENDIF
            NEXT
            RETURN TRUE
        ENDIF

        IF expression IS SqlLikeExpressionContext VAR likeExpr
            IF likeExpr:IsNegated .OR. likeExpr:EscapeExpression != NULL .OR. likeExpr:ValueExpression == NULL .OR. likeExpr:PatternExpression == NULL
                RETURN FALSE
            ENDIF
            RETURN TryExtractOptimizableTarget(likeExpr:ValueExpression, tableAliases, OUT VAR likeTarget) .AND. ;
                   !likeTarget:IsDeletedExpression .AND. ;
                   SqlIndexInvariant.IsInvariantExpression(likeExpr:PatternExpression, tableAliases)
        ENDIF

        IF expression IS SqlLogicExpressionContext VAR logicExpr
            IF logicExpr:Op:Type != XTokenType.AND .AND. logicExpr:Op:Type != XTokenType.OR
                RETURN FALSE
            ENDIF
            VAR leftOpt := IsOptimizable(logicExpr:Left, tableAliases)
            VAR rightOpt := IsOptimizable(logicExpr:Right, tableAliases)

            IF leftOpt .AND. rightOpt
                // A single RecordBitmap indexes one table's record numbers. Combining
                // predicates is safe only when both sides share that same table domain.
                VAR dependencies := SqlAliasScope.GetEffectiveTableDependencies(logicExpr, tableAliases)
                RETURN dependencies:Count == 1
            ENDIF
            RETURN FALSE
        ENDIF

        IF expression IS SqlPrefixExpressionContext VAR prefixExpr
            IF prefixExpr:Op == NULL
                RETURN FALSE
            ENDIF
            IF prefixExpr:Op:Type == XTokenType.NOT .OR. ;
               prefixExpr:Op:Type == XTokenType.EXCLAMATIONMARK .OR. ;
               prefixExpr:Op:Type == XTokenType.LOGIC_NOT
                RETURN TryExtractDeletedTarget(prefixExpr:Expr, tableAliases, OUT VAR _)
            ENDIF
            RETURN IsOptimizable(prefixExpr:Expr, tableAliases)
        ENDIF

        // Default to not optimizable
        RETURN FALSE

    // A recognized name or function already qualifies. A single-table dependency
    // alone does not make an arbitrary expression safe to optimize.
    PRIVATE STATIC METHOD CanOptimizeComparison(info AS SimpleComparisonInfo, tableAliases AS IDictionary<STRING, STRING>) AS LOGIC
        RETURN info:Target != NULL .OR. IsOptimizable(info:FieldExpression, tableAliases)
END CLASS

END NAMESPACE
