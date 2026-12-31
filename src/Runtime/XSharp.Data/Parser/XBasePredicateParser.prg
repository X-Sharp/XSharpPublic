//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING XSharp.Data.Sql

BEGIN NAMESPACE XSharp.Parsers

// Parse only the common predicate grammar. Never expand command macros or
// enter SQL subqueries, function binding or opaque host evaluation.
INTERNAL STATIC CLASS XBasePredicateParser
    INTERNAL STATIC METHOD TryParse(source AS STRING) AS SqlExpressionContext
        IF String.IsNullOrWhiteSpace(source)
            RETURN NULL
        ENDIF
        VAR tokens := XBaseLexer{source}:AllTokens()
        VAR previous := XTokenType.EOF
        VAR offset := 0
        FOREACH VAR token IN tokens
            // XBaseLexer also hides comments and continuations. Their meaning
            // depends on the host, so only allow horizontal whitespace in gaps.
            IF !IsWhitespace(source, offset, token:Start)
                RETURN NULL
            ENDIF
            offset := token:Start + token:Length
            SWITCH token:Type
            CASE XTokenType.LOGIC_AND
                token:Type := XTokenType.AND
            CASE XTokenType.LOGIC_OR
                token:Type := XTokenType.OR
            CASE XTokenType.LOGIC_NOT
                token:Type := XTokenType.NOT
            CASE XTokenType.LPAREN
                IF previous == XTokenType.ID
                    RETURN NULL
                ENDIF
            CASE XTokenType.ID
            CASE XTokenType.TRUE_CONST
            CASE XTokenType.FALSE_CONST
            CASE XTokenType.LOGIC_XOR
            CASE XTokenType.ALIAS
            CASE XTokenType.RPAREN
            CASE XTokenType.NUMERIC_CONST
            CASE XTokenType.MINUS
            CASE XTokenType.PLUS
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
            previous := token:Type
        NEXT
        IF !IsWhitespace(source, offset, source:Length)
            RETURN NULL
        ENDIF
        TRY
            VAR expression := SQLParser.ParseCompleteExpression(XTokenList{tokens}, TRUE)
            RETURN IIF(IsPredicate(expression), expression, NULL)
        CATCH AS ArgumentException
            // Declining optimization leaves syntax errors to the host.
            RETURN NULL
        END TRY

    PRIVATE STATIC METHOD IsWhitespace(source AS STRING, first AS INT, limit AS INT) AS LOGIC
        FOR VAR i := first TO limit - 1
            IF source[i] != c' ' .AND. source[i] != c'\t'
                RETURN FALSE
            ENDIF
        NEXT
        RETURN TRUE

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
