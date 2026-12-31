//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Globalization

BEGIN NAMESPACE XSharp.Parsers

// Inspect syntax without resolving names or evaluating expressions.
INTERNAL STATIC CLASS ExpressionAnalysis
    INTERNAL STATIC METHOD IndexLiteral(expression AS SqlExpressionContext, allowSign AS LOGIC) AS SqlLiteralExpressionContext
        expression := SqlExpressionContext.Unwrap(expression)
        IF allowSign .AND. expression IS SqlPrefixExpressionContext VAR prefix .AND. ;
           (prefix:Op:Type == XTokenType.PLUS .OR. prefix:Op:Type == XTokenType.MINUS)
            expression := SqlExpressionContext.Unwrap(prefix:Expr)
        ENDIF
        RETURN expression ASTYPE SqlLiteralExpressionContext

    INTERNAL STATIC METHOD TryExtractIntLiteral(expression AS SqlExpressionContext, value OUT INT) AS LOGIC
        value := 0
        VAR unwrapped := SqlExpressionContext.Unwrap(expression)
        VAR literal := IndexLiteral(unwrapped, TRUE)
        IF literal == NULL .OR. literal:Token == NULL .OR. literal:Token:Type != XTokenType.NUMERIC_CONST
            RETURN FALSE
        ENDIF
        VAR negative := unwrapped IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.MINUS
        VAR text := literal:Token:Text:Trim()
        IF !Int32.TryParse(text, NumberStyles.Integer, CultureInfo.InvariantCulture, OUT value)
            // The unsigned magnitude of Int32.MinValue cannot be parsed as an Int32.
            RETURN negative .AND. Int32.TryParse("-" + text, NumberStyles.AllowLeadingSign, CultureInfo.InvariantCulture, OUT value)
        ENDIF
        IF negative
            value := -value
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD TryDateLiteral(literal AS SqlLiteralExpressionContext, day OUT DateTime) AS LOGIC
        day := DateTime.MinValue
        RETURN literal:Token:Type == XTokenType.DATE_CONST .AND. ;
            DateTime.TryParseExact(literal:Token:Text, "'{^'yyyy-M-d'}'", CultureInfo.InvariantCulture, DateTimeStyles.None, OUT day)

    INTERNAL STATIC METHOD TryDecimalLiteral(expression AS SqlExpressionContext, number OUT REAL8) AS LOGIC
        number := 0
        VAR literal := IndexLiteral(expression, TRUE)
        IF literal == NULL .OR. literal:Token:Type != XTokenType.NUMERIC_CONST .OR. ;
           !literal:Token:Text:Contains(".") .OR. ;
           !Double.TryParse(literal:Token:Text, NumberStyles.AllowDecimalPoint, CultureInfo.InvariantCulture, OUT number)
            RETURN FALSE
        ENDIF
        IF expression IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.MINUS
            number := -number
        ENDIF
        RETURN TRUE

    INTERNAL STATIC METHOD CanonicalOperator(op AS XTokenType) AS XTokenType
        SWITCH op
        CASE XTokenType.POUND
            RETURN XTokenType.NEQ
        CASE XTokenType.EXCLAMATIONMARK
            RETURN XTokenType.NOT
        END SWITCH
        RETURN op
END CLASS

END NAMESPACE
