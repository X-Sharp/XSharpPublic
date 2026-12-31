//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Sql

BEGIN NAMESPACE XSharp.Parsers

INTERNAL STATIC CLASS XBasePredicateParser
    INTERNAL STATIC METHOD TryParse(source AS STRING) AS SqlExpressionContext
        IF ExpressionParser.TryParse(source, OUT VAR expression) .AND. IsPredicate(expression)
            RETURN expression
        ENDIF
        RETURN NULL

    PRIVATE STATIC METHOD IsPredicate(expression AS SqlExpressionContext) AS LOGIC
        expression := SqlExpressionContext.Unwrap(expression)
        IF expression IS SqlLogicExpressionContext VAR pair
            RETURN IsPredicate(pair:Left) .AND. IsPredicate(pair:Right)
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix
            RETURN prefix:Op:Type == XTokenType.NOT .AND. IsPredicate(prefix:Expr)
        ENDIF
        IF expression IS SqlLiteralExpressionContext VAR literal
            RETURN literal:Token:Type == XTokenType.TRUE_CONST .OR. literal:Token:Type == XTokenType.FALSE_CONST
        ENDIF
        RETURN ComparisonField(expression) != NULL

    INTERNAL STATIC METHOD ComparisonField(expression AS SqlExpressionContext) AS SqlNameExpressionContext
        IF expression IS SqlCompareExpressionContext VAR cmp
            SWITCH cmp:Op:Type
            CASE XTokenType.EQ
            CASE XTokenType.EEQ
            CASE XTokenType.LT
            CASE XTokenType.LTE
            CASE XTokenType.GT
            CASE XTokenType.GTE
                NOP
            OTHERWISE
                RETURN NULL
            END SWITCH
            IF SqlExpressionAnalysis.TryExtractIntLiteral(cmp:Right, OUT VAR _)
                RETURN SqlExpressionContext.Unwrap(cmp:Left) ASTYPE SqlNameExpressionContext
            ENDIF
            IF SqlExpressionAnalysis.TryExtractIntLiteral(cmp:Left, OUT VAR _)
                RETURN SqlExpressionContext.Unwrap(cmp:Right) ASTYPE SqlNameExpressionContext
            ENDIF
        ENDIF
        RETURN NULL
END CLASS

END NAMESPACE
