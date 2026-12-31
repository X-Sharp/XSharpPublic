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
        IF !Int32.TryParse(literal:Token:Text:Trim(), NumberStyles.Integer, CultureInfo.InvariantCulture, OUT value)
            RETURN FALSE
        ENDIF
        IF unwrapped IS SqlPrefixExpressionContext VAR prefix .AND. prefix:Op:Type == XTokenType.MINUS
            value := -value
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
