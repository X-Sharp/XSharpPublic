//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic

BEGIN NAMESPACE XSharp.Parsers

PARTIAL CLASS ExpressionParser
    INTERNAL METHOD CompareOp() AS LOGIC
        SWITCH SELF:La1
        CASE XTokenType.LT
        CASE XTokenType.GT
        CASE XTokenType.LTE
        CASE XTokenType.GTE
        CASE XTokenType.EQ
        CASE XTokenType.EEQ
        CASE XTokenType.NEQ
        CASE XTokenType.POUND
        CASE XTokenType.DOLLAR
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

    INTERNAL METHOD PrefixOp() AS LOGIC
        SWITCH SELF:La1
        CASE XTokenType.NOT
        CASE XTokenType.EXCLAMATIONMARK
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

    INTERNAL METHOD CombineOp() AS LOGIC
        SWITCH SELF:La1
        CASE XTokenType.OR
        CASE XTokenType.AND
        CASE XTokenType.LOGIC_XOR
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

    // A flat operator chain builds a left-deep tree visited recursively after parsing.
    PRIVATE STATIC METHOD CheckOperatorDepth(operators REF INT) AS VOID
        operators++
        IF operators > 512
            THROW ArgumentException{"SQL expression is too deep", "SQLParser"}
        ENDIF
        RETURN

    INTERNAL VIRTUAL METHOD ReadExpression() AS SqlExpressionContext
        VAR e := SELF:ParseOrOperand()
        LOCAL operators := 0 AS INT
        WHILE SELF:Matches(XTokenType.OR)
            CheckOperatorDepth(REF operators)
            VAR o := SELF:ConsumeAndGet()
            VAR r := SELF:ParseOrOperand()
            e := SqlLogicExpressionContext{} { Left := e, Op := o, Right := r }
        ENDDO
        RETURN e

    // The xBase grammar places XOR between AND and OR.
    PRIVATE METHOD ParseOrOperand() AS SqlExpressionContext
        VAR e := SELF:ParseAndExpression()
        LOCAL operators := 0 AS INT
        WHILE SELF:Matches(XTokenType.LOGIC_XOR) .OR. SELF:TryPromoteXor()
            CheckOperatorDepth(REF operators)
            VAR o := SELF:ConsumeAndGet()
            VAR r := SELF:ParseAndExpression()
            e := SqlLogicExpressionContext{} { Left := e, Op := o, Right := r }
        ENDDO
        RETURN e

    INTERNAL VIRTUAL METHOD TryPromoteXor() AS LOGIC
        RETURN FALSE

    PRIVATE METHOD ParseAndExpression() AS SqlExpressionContext
        VAR e := SELF:ParsePrefixExpression()
        LOCAL operators := 0 AS INT
        WHILE SELF:Matches(XTokenType.AND)
            CheckOperatorDepth(REF operators)
            VAR o := SELF:ConsumeAndGet()
            VAR r := SELF:ParsePrefixExpression()
            e := SqlLogicExpressionContext{} { Left := e, Op := o, Right := r }
        ENDDO
        RETURN e

    PRIVATE METHOD ParsePrefixExpression() AS SqlExpressionContext
        LOCAL e := NULL AS SqlExpressionContext
        IF SELF:Eos() .OR. SELF:La1 == XTokenType.RPAREN
            THROW ArgumentException{"Expected expression","SQLParser"}
        ENDIF
        IF SELF:PrefixOp()
            VAR o := SELF:ConsumeAndGet()
            VAR c := SELF:ParsePrefixExpression()
            e := SqlPrefixExpressionContext{} { Op := o, Expr := c }
        ELSE
            e := SELF:ParseCompareExpression()
        ENDIF
        RETURN e

    INTERNAL VIRTUAL METHOD ParseCompareExpression() AS SqlExpressionContext
        RETURN SELF:FinishComparison(SELF:ParseArithmeticExpression())

    INTERNAL METHOD FinishComparison(lhs AS SqlExpressionContext) AS SqlExpressionContext
        IF !SELF:CompareOp()
            RETURN lhs
        ENDIF
        RETURN SELF:ParseComparison(lhs, SELF:ConsumeAndGet())

    INTERNAL VIRTUAL METHOD ParseComparison(lhs AS SqlExpressionContext, op AS XToken) AS SqlExpressionContext
        RETURN SqlCompareExpressionContext{} { Left := lhs, Op := op, Right := SELF:ParseArithmeticExpression() }

    INTERNAL METHOD ParseArithmeticExpression() AS SqlExpressionContext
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
            expression := SELF:MakePower(expression, op, right)
        ENDDO
        RETURN expression

    INTERNAL METHOD ParseUnaryArithmeticExpression() AS SqlExpressionContext
        IF SELF:Matches(XTokenType.PLUS) .OR. SELF:Matches(XTokenType.MINUS)
            VAR op := SELF:ConsumeAndGet()
            RETURN SqlPrefixExpressionContext{} { Op := op, Expr := SELF:ParseUnaryArithmeticExpression() }
        ENDIF
        RETURN SELF:ParsePrimaryExpression()

    INTERNAL VIRTUAL METHOD MakePower(lhs AS SqlExpressionContext, op AS XToken, rhs AS SqlExpressionContext) AS SqlExpressionContext
        RETURN SqlBinaryExpressionContext{} { Left := lhs, Op := op, Right := rhs }

    INTERNAL VIRTUAL METHOD ParsePrimaryExpression() AS SqlExpressionContext
        IF SELF:Matches(XTokenType.LPAREN)
            VAR expressionOpenParen := SELF:ConsumeAndGet()
            VAR expression := SELF:ReadExpression()
            IF !SELF:Matches(XTokenType.RPAREN)
                THROW ArgumentException{"Expected closing parenthesis in expression", "SQLParser"}
            ENDIF
            VAR closeParen := SELF:ConsumeAndGet()
            RETURN SqlParenExpressionContext{} { Open := expressionOpenParen, Expr := expression, Close := closeParen }
        ENDIF

        IF SELF:Matches(XTokenType.ID)
            IF SELF:La2 == XTokenType.LPAREN
                RETURN SELF:ParseFunctionArguments(SELF:ConsumeAndGet())
            ENDIF
            VAR idTokens := List<XToken>{}
            DO WHILE (SELF:La2 == XTokenType.DOT .OR. SELF:La2 == XTokenType.ALIAS) .AND. SELF:TryPromoteIdentifier(3)
                idTokens:Add(SELF:ConsumeAndGet())
                idTokens:Add(SELF:ConsumeAndGet())
            ENDDO
            idTokens:Add(SELF:ConsumeAndGet())
            RETURN SELF:MakeName(idTokens)
        ENDIF
        IF SELF:IsLiteralToken(SELF:La1)
            RETURN SqlLiteralExpressionContext{} { Token := SELF:ConsumeAndGet() }
        ENDIF
        THROW ArgumentException{"Expected expression"}

    INTERNAL VIRTUAL METHOD TryPromoteIdentifier(offset := 1 AS INT) AS LOGIC
        RETURN SELF:La(offset) == XTokenType.ID

    INTERNAL VIRTUAL METHOD MakeName(idTokens AS List<XToken>) AS SqlExpressionContext
        IF idTokens:Count == 1
            RETURN SqlNameExpressionContext{} { Tokens := idTokens, Table := NULL, Name := idTokens[0]:Text }
        ELSEIF idTokens:Count == 3
            RETURN SqlNameExpressionContext{} { Tokens := idTokens, Table := idTokens[0]:Text, Name := idTokens[2]:Text }
        ENDIF
        THROW ArgumentException{"Expected a field name or qualified name"}

    INTERNAL METHOD IsLiteralToken(tokenType AS XTokenType) AS LOGIC
        SWITCH tokenType
        CASE XTokenType.NUMERIC_CONST
        CASE XTokenType.STRING_CONST
        CASE XTokenType.DATE_CONST
        CASE XTokenType.DATETIME_CONST
        CASE XTokenType.TRUE_CONST
        CASE XTokenType.FALSE_CONST
        CASE XTokenType.NULL
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

    INTERNAL VIRTUAL METHOD ParseFunctionArguments(functionToken AS XToken) AS SqlFunctionCallExpressionContext
        SELF:Consume() // opening parenthesis
        VAR functionCall := SqlFunctionCallExpressionContext{} { ;
            FunctionToken := functionToken }
        IF !SELF:Expect(XTokenType.RPAREN)
            SELF:ParseRemainingFunctionArguments(functionCall)
        ENDIF
        RETURN functionCall

    INTERNAL METHOD ParseRemainingFunctionArguments(functionCall AS SqlFunctionCallExpressionContext) AS VOID
        IF SELF:Matches(XTokenType.RPAREN) .OR. SELF:Eos()
            THROW ArgumentException{"Expected function argument after comma", "SQLParser"}
        ENDIF
        DO WHILE TRUE
            VAR argument := SELF:ReadExpression()
            IF argument == NULL
                THROW ArgumentException{"Expected function argument", "SQLParser"}
            ENDIF
            functionCall:Exprs:Add(argument)
            SELF:AddExpressionNames(argument, functionCall:Names)
            IF SELF:Expect(XTokenType.COMMA)
                IF SELF:Matches(XTokenType.RPAREN) .OR. SELF:Eos()
                    THROW ArgumentException{"Expected function argument after comma", "SQLParser"}
                ENDIF
                LOOP
            ENDIF
            EXIT
        ENDDO
        IF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected closing parenthesis for function " + ;
                functionCall:FunctionToken:Text, "SQLParser"}
        ENDIF
        RETURN

    INTERNAL METHOD AddExpressionNames(expression AS SqlExpressionContext, ;
        names AS IList<SqlNameExpressionContext>) AS VOID
        IF expression == NULL
            RETURN
        ENDIF
        IF expression IS SqlNameExpressionContext VAR nameExpression
            names:Add(nameExpression)
            RETURN
        ENDIF
        expression:ForEachChild({ child => SELF:AddExpressionNames(child, names) })
        RETURN
END CLASS
END NAMESPACE
