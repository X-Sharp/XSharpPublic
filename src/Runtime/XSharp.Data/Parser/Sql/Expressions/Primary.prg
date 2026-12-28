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
    PRIVATE METHOD ParseCurrencyLiteral() AS SqlLiteralExpressionContext
        VAR marker := SELF:ConsumeAndGet()
        VAR negative := SELF:Expect(XTokenType.MINUS)
        IF SELF:La1 != XTokenType.NUMERIC_CONST .OR. (negative .AND. SELF:Lt1:HasTrivia)
            THROW SqlErrors.Create(SqlErrorCode.InvalidPhrase, "Expected a Currency literal")
        ENDIF
        VAR number := SELF:ConsumeAndGet()
        // Keep one guard digit so Decimal.Parse cannot round a long fraction twice.
        VAR digits := number:Text
        VAR point := digits:IndexOf(c'.')
        IF point >= 0 .AND. digits:Length > point + 6 .AND. digits:Skip(point + 6):All({ ch => Char.IsDigit(ch) })
            digits := digits:Substring(0, point + 6)
        ENDIF
        LOCAL amount AS System.Decimal
        TRY
            amount := Decimal.Parse(digits, NumberStyles.AllowDecimalPoint, CultureInfo.InvariantCulture)
        CATCH AS FormatException
            THROW SqlErrors.Create(SqlErrorCode.InvalidPhrase, "Invalid Currency literal")
        CATCH AS OverflowException
            THROW SqlCurrency.OutOfRange()
        END TRY
        amount := SqlCurrency.RoundOperand(amount)
        IF amount > SqlCurrency.Limit
            THROW SqlCurrency.OutOfRange()
        ENDIF
        // Preserve the original spelling, but render the signed, rounded amount
        // in the form accepted by the host macro compiler.
        marker:Length := number:Start + number:Length - marker:Start
        VAR literal := "$" + amount:ToString("F4", CultureInfo.InvariantCulture)
        // Keep subtraction followed by a negative literal from becoming --.
        marker:StrValue := IIF(negative .AND. amount != 0, "(-" + literal + ")", literal)
        RETURN SqlLiteralExpressionContext{} { Token := marker }

    PRIVATE METHOD ParsePrimaryExpression() AS SqlExpressionContext
        IF !SELF:_parsingAutoIncrement .AND. SELF:La1 == XTokenType.DOLLAR
            RETURN SELF:ParseCurrencyLiteral()
        ENDIF
        IF SELF:_parsingAutoIncrement .AND. SELF:La1 == XTokenType.DOLLAR .AND. ;
           SELF:La2 == XTokenType.NUMERIC_CONST .AND. !SELF:Lt2:HasTrivia
            RETURN SqlSimpleExpressionContext{} { Tokens := List<XToken>{} { SELF:ConsumeAndGet(), SELF:ConsumeAndGet() } }
        ENDIF
        // Only a required operand can reinterpret a keyword as a field. Operators
        // and clauses following a complete expression retain their token types.
        IF SELF:La1:IsSqlKeyword() .AND. SELF:La1 != XTokenType.NULL .AND. SELF:La1 != XTokenType.NOT
            SELF:TryPromoteIdentifier()
        ENDIF
        IF SELF:Eos() .OR. SELF:La1 == XTokenType.RPAREN .OR. SELF:La1 == XTokenType.COMMA .OR. ;
           SELF:La1 == XTokenType.ALIAS .OR. SELF:CompareOp() .OR. SELF:CombineOp()
            THROW ArgumentException{"Expected expression", "SQLParser"}
        ENDIF

        IF SELF:Matches(XTokenType.LPAREN)
            IF SELF:La2 == XTokenType.SELECT
                VAR openParen := SELF:ConsumeAndGet()
                RETURN SqlSubqueryExpressionContext{} { ;
                    LeadingToken := openParen, Subquery := SELF:ParseSubquery("scalar") }
            ENDIF
            VAR expressionOpenParen := SELF:ConsumeAndGet()
            VAR expression := SELF:ParseExpressionContext()
            IF !SELF:Matches(XTokenType.RPAREN)
                THROW ArgumentException{"Expected closing parenthesis in expression", "SQLParser"}
            ENDIF
            VAR closeParen := SELF:ConsumeAndGet()
            RETURN SqlParenExpressionContext{} { Open := expressionOpenParen, Expr := expression, Close := closeParen }
        ENDIF

        // XSqlLexer classifies quoted text with double quotes as ID so it can
        // also be used for quoted names in other SQL dialects. In embedded
        // VFP SQL, double quotes delimit character literals.
        IF SELF:Matches(XTokenType.ID) .AND. SELF:IsDoubleQuotedString(SELF:Lt1:Text)
            SELF:Promote(XTokenType.STRING_CONST)
            RETURN SqlLiteralExpressionContext{} { Token := SELF:ConsumeAndGet() }
        ENDIF

        IF SELF:Matches(XTokenType.ID)
            IF SELF:TryParseAggregateCall(OUT VAR aggregate)
                RETURN aggregate
            ENDIF
            IF SELF:La2 == XTokenType.LPAREN
                IF SELF:IdentifierTokenType(1, XTokenType.CAST) == XTokenType.CAST
                    RETURN SELF:ParseCastExpression()
                ENDIF
                IF SELF:TryParseSpecialFunctionCall(OUT VAR specialFunction)
                    IF specialFunction:FunctionToken:Type == XTokenType.BETWEEN
                        RETURN SqlBetweenExpressionContext{} { IsFunctionCall := TRUE, ;
                            FunctionLeadingWhitespace := specialFunction:FunctionToken:Leadingws, ;
                            ValueExpression := specialFunction:Exprs[0], LowerExpression := specialFunction:Exprs[1], ;
                            UpperExpression := specialFunction:Exprs[2] }
                    ENDIF
                    RETURN specialFunction
                ENDIF
                RETURN SELF:ParseGenericFunctionCall()
            ENDIF
            IF SELF:PromoteSelectJoinModifierAhead()
                THROW ArgumentException{"Expected expression before SELECT join modifier", "SQLParser"}
            ENDIF
            VAR idTokens := List<XToken>{}
            DO WHILE (SELF:La2 == XTokenType.DOT .OR. SELF:La2 == XTokenType.ALIAS) .AND. SELF:TryPromoteIdentifier(3)
                idTokens:Add(SELF:ConsumeAndGet())
                idTokens:Add(SELF:ConsumeAndGet())
            ENDDO
            idTokens:Add(SELF:ConsumeAndGet())
            IF SELF:_parsingAutoIncrement
                // The SQL lexer returns a bracketed subscript as one quoted identifier.
                IF SELF:La1 == XTokenType.ID .AND. SELF:Lt1:Text:StartsWith("[")
                    idTokens:Add(SELF:ConsumeAndGet())
                    RETURN SqlSimpleExpressionContext{} { Tokens := idTokens }
                ENDIF
                IF idTokens:Count == 3 .AND. SELF:La1 == XTokenType.LPAREN
                    VAR qualified := SqlNameExpressionContext{} { Table := idTokens[0]:Text, Name := idTokens[2]:Text }
                    IF qualified:IsMemoryVariable(NULL)
                        VAR indexed := SELF:ParseFunctionArguments(idTokens[2])
                        indexed:QualifiedArray := TRUE
                        RETURN indexed
                    ENDIF
                ENDIF
            ENDIF
            IF idTokens:Count == 1
                RETURN SqlNameExpressionContext{} { Tokens := idTokens, Table := NULL, Name := idTokens[0]:Text }
            ELSEIF idTokens:Count == 3
                RETURN SqlNameExpressionContext{} { Tokens := idTokens, Table := idTokens[0]:Text, Name := idTokens[2]:Text }
            ENDIF
            RETURN SqlSimpleExpressionContext{} { Tokens := idTokens }
        ENDIF

        IF SELF:IsLiteralToken(SELF:La1)
            RETURN SqlLiteralExpressionContext{} { Token := SELF:ConsumeAndGet() }
        ENDIF

        RETURN SELF:ParseOpaqueMacroExpression()

    PRIVATE METHOD IsLiteralToken(tokenType AS XTokenType) AS LOGIC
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

    PRIVATE METHOD IsDoubleQuotedString(text AS STRING) AS LOGIC
        RETURN text != NULL .AND. text:Length >= 2 .AND. ;
               text[0] == c'"' .AND. text[text:Length - 1] == c'"'

    PRIVATE METHOD ParseOpaqueMacroExpression() AS SqlSimpleExpressionContext
        VAR tokens := List<XToken>{}
        VAR closingTokens := Stack<XTokenType>{}
        DO WHILE !SELF:Eos()
            VAR tokenType := SELF:La1
            IF closingTokens:Count == 0 .AND. ;
               (tokenType:IsArithmeticOperator() .OR. SELF:CompareOp() .OR. ;
                SELF:CombineOp() .OR. SELF:PrefixOp() .OR. SELF:Eoe() .OR. ;
                tokenType == XTokenType.RPAREN .OR. tokenType == XTokenType.COMMA)
                EXIT
            ENDIF
            LOCAL stopBeforeToken := FALSE AS LOGIC
            SWITCH tokenType
            CASE XTokenType.LPAREN
                closingTokens:Push(XTokenType.RPAREN)
            CASE XTokenType.LBRKT
                closingTokens:Push(XTokenType.RBRKT)
            CASE XTokenType.LCURLY
                closingTokens:Push(XTokenType.RCURLY)
            CASE XTokenType.RPAREN
            CASE XTokenType.RBRKT
            CASE XTokenType.RCURLY
                IF closingTokens:Count == 0 .OR. closingTokens:Pop() != tokenType
                    stopBeforeToken := TRUE
                ENDIF
            END SWITCH
            IF stopBeforeToken
                EXIT
            ENDIF
            tokens:Add(SELF:ConsumeAndGet())
        ENDDO
        IF tokens:Count == 0
            THROW ArgumentException{"Expected expression", "SQLParser"}
        ENDIF
        RETURN SqlSimpleExpressionContext{} { Tokens := tokens }
END CLASS
END NAMESPACE
