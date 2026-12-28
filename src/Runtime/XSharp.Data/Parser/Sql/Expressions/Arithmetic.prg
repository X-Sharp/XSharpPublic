//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Globalization
USING System.Linq
USING System.Text
USING XSharp.Data.Query
USING XSharp.Data.Sql
using XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers

PARTIAL CLASS SQLParser
    PRIVATE METHOD ParseArithmeticExpression() AS SqlExpressionContext
        VAR expression := SELF:ParseMultiplicativeExpression()
        LOCAL operators := 0 AS INT
        WHILE SELF:Matches(XTokenType.PLUS) .OR. SELF:Matches(XTokenType.MINUS)
            CheckOperatorDepth(REF operators)
            VAR op := SELF:ConsumeAndGet()
            VAR right := SELF:ParseMultiplicativeExpression()
            expression := SqlBinaryExpressionContext{} { Left := expression, Op := op, Right := right }
        ENDDO
        RETURN expression

    PRIVATE METHOD ParseMultiplicativeExpression() AS SqlExpressionContext
        VAR expression := SELF:ParsePowerExpression()
        LOCAL operators := 0 AS INT
        WHILE SELF:Matches(XTokenType.MULT) .OR. SELF:Matches(XTokenType.DIV) .OR. ;
              SELF:Matches(XTokenType.MOD)
            CheckOperatorDepth(REF operators)
            VAR op := SELF:ConsumeAndGet()
            VAR right := SELF:ParsePowerExpression()
            expression := SqlBinaryExpressionContext{} { Left := expression, Op := op, Right := right }
        ENDDO
        RETURN expression

    // VFP applies unary signs before exponentiation and evaluates repeated
    // exponent operators from left to right.
    PRIVATE METHOD ParsePowerExpression() AS SqlExpressionContext
        VAR expression := SELF:ParseUnaryArithmeticExpression()
        LOCAL operators := 0 AS INT
        WHILE SELF:Matches(XTokenType.EXP)
            CheckOperatorDepth(REF operators)
            VAR op := SELF:ConsumeAndGet()
            VAR right := SELF:ParseUnaryArithmeticExpression()
            IF SELF:_parsingAutoIncrement .AND. RuntimeState.Dialect != XSharpDialect.FoxPro
                // Other dialects still use the host macro compiler for integer powers.
                VAR power := SqlFunctionCallExpressionContext{} { FunctionToken := XSqlLexer{"Pow"}:NextToken() }
                power:Exprs:Add(expression)
                power:Exprs:Add(right)
                expression := power
            ELSE
                expression := SqlBinaryExpressionContext{} { Left := expression, Op := op, Right := right }
            ENDIF
        ENDDO
        RETURN expression

    PRIVATE METHOD ParseUnaryArithmeticExpression() AS SqlExpressionContext
        IF SELF:Matches(XTokenType.PLUS) .OR. SELF:Matches(XTokenType.MINUS)
            VAR op := SELF:ConsumeAndGet()
            RETURN SqlPrefixExpressionContext{} { Op := op, Expr := SELF:ParseUnaryArithmeticExpression() }
        ENDIF
        RETURN SELF:ParsePrimaryExpression()
END CLASS
END NAMESPACE
