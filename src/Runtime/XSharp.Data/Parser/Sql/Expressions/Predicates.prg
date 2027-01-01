//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING XSharp.Data.Query
USING XSharp.Data.Sql

BEGIN NAMESPACE XSharp.Parsers

PARTIAL CLASS SQLParser
    PRIVATE METHOD Eoe() AS LOGIC
        SWITCH SELF:La1
        CASE XTokenType.AS
        CASE XTokenType.IS
        CASE XTokenType.COMMA
        CASE XTokenType.CHECK
        CASE XTokenType.DEFAULT
        CASE XTokenType.AUTOINC
        CASE XTokenType.STEP
        CASE XTokenType.PRIMARY
        CASE XTokenType.UNIQUE
        CASE XTokenType.ERROR
        CASE XTokenType.FROM
        CASE XTokenType.GROUP
        CASE XTokenType.HAVING
        CASE XTokenType.INTO
        CASE XTokenType.ORDER
        CASE XTokenType.UNION
        CASE XTokenType.JOIN
        CASE XTokenType.IN
        CASE XTokenType.WHERE
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

    INTERNAL OVERRIDE METHOD TryPromoteXor() AS LOGIC
        // Leave an implicit projection alias alone.
        IF SELF:La1 == XTokenType.ID .AND. logicalWords:TryGetValue(SELF:Lt1:Text, OUT VAR kind) .AND. ;
           kind == XTokenType.LOGIC_XOR .AND. SELF:La2 != XTokenType.FROM .AND. SELF:La2 != XTokenType.INTO .AND. ;
           SELF:La2 != XTokenType.COMMA .AND. ;
           SELF:La2 != XTokenType.EOF .AND. SELF:La2 != XTokenType.RPAREN
            SELF:Promote(kind)
            RETURN TRUE
        ENDIF
        RETURN FALSE

    METHOD ParseExpressionContext() AS SqlExpressionContext
        RETURN SELF:ReadExpression()

    INTERNAL OVERRIDE METHOD ReadExpression() AS SqlExpressionContext
        VAR expression := SUPER:ReadExpression()
        // A trailing NOT can name a projection or start an AUTOINC column's NOT NULL.
        IF SELF:La1 != XTokenType.NOT .OR. (!SELF:_parsingProjection .AND. ;
           !(SELF:_parsingAutoIncrement .AND. SELF:La2 == XTokenType.NULL))
            IF !SELF:Eos() .AND. (SELF:CompareOp() .OR. SELF:PrefixOp())
                THROW ArgumentException{i"Unexpected operator: {SELF:La1}", "SQLParser"}
            ENDIF
        ENDIF
        IF SELF:_parsingOrderBy
            VAR orderDirection := SELF:IdentifierTokenType(1, XTokenType.ASC, XTokenType.DESC)
            IF orderDirection != XTokenType.UNRECOGNIZED
                SELF:Promote(1, orderDirection)
            ENDIF
        ENDIF
        SELF:PromoteSelectJoinModifierAhead()
        RETURN expression

    // The opening parenthesis has already been consumed by the caller.
    PRIVATE METHOD ParseSubquery(predicateName AS STRING) AS FoxSelectContext
        IF SELF:_parsingAutoIncrement
            THROW ArgumentException{"AUTOINC does not allow subqueries", "SQLParser"}
        ENDIF
        IF !SELF:Matches(XTokenType.SELECT)
            THROW ArgumentException{"Expected SELECT in " + predicateName + " subquery", "SQLParser"}
        ENDIF
        VAR subqueryTokens := List<XToken>{}
        LOCAL depth := 1 AS LONG
        DO WHILE !SELF:Eoi()
            IF SELF:La1 == XTokenType.LPAREN
                depth++
            ELSEIF SELF:La1 == XTokenType.RPAREN
                depth--
                IF depth == 0
                    EXIT
                ENDIF
            ENDIF
            subqueryTokens:Add(SELF:ConsumeAndGet())
        ENDDO
        IF depth != 0 .OR. !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Unclosed " + predicateName + " subquery", "SQLParser"}
        ENDIF
        VAR subParser := SQLParser{XTokenList{subqueryTokens}}
        IF !subParser:ParseSelectStatementCore(OUT VAR subquery, FALSE) .OR. !subParser:Eoi()
            THROW ArgumentException{"Invalid " + predicateName + " subquery: " + subParser:Error, "SQLParser"}
        ENDIF
        RETURN subquery

    INTERNAL OVERRIDE METHOD ParseCompareExpression() AS SqlExpressionContext
        IF SELF:Matches(XTokenType.EXISTS) .AND. SELF:La2 == XTokenType.LPAREN
            VAR existsToken := SELF:ConsumeAndGet()
            SELF:Consume()
            RETURN SqlSubqueryExpressionContext{} { ;
                LeadingToken := existsToken, Subquery := SELF:ParseSubquery("EXISTS") }
        ENDIF

        VAR e := SELF:ParseArithmeticExpression()

        // At the end of a projection a predicate word can be an implicit alias.
        IF SELF:_parsingProjection .AND. SELF:TryPromotePredicateAlias()
            RETURN e
        ENDIF

        IF SELF:Expect(XTokenType.IS)
            LOCAL isNotNull := SELF:Expect(XTokenType.NOT) AS LOGIC
            IF !SELF:Expect(XTokenType.NULL)
                THROW ArgumentException{"Expected NULL after IS [NOT]", "SQLParser"}
            ENDIF
            RETURN SqlIsNullExpressionContext{} { Expr := e, IsNegated := isNotNull }
        ENDIF

        LOCAL isNegated := FALSE AS LOGIC
        IF SELF:Matches(XTokenType.NOT) .AND. ;
           (SELF:La2 == XTokenType.IN .OR. SELF:La2 == XTokenType.LIKE .OR. ;
            SELF:IdentifierTokenType(2, XTokenType.BETWEEN) == XTokenType.BETWEEN)
            SELF:Consume()
            isNegated := TRUE
        ENDIF
        IF SELF:Matches(XTokenType.LIKE)
            SELF:Consume()
            VAR patternExpr := SELF:ParseArithmeticExpression()
            LOCAL escapeExpr := NULL AS SqlExpressionContext
            IF SELF:TryPromote(OUT VAR _, XTokenType.ESCAPE)
                IF SELF:Eoe() .OR. SELF:La1 == XTokenType.EOS .OR. SELF:La1 == XTokenType.EOF .OR. SELF:La1 == XTokenType.RPAREN
                    THROW SqlErrors.Create(SqlErrorCode.InvalidPhrase, "Expected an expression after ESCAPE")
                ENDIF
                escapeExpr := SELF:ParseArithmeticExpression()
            ENDIF
            RETURN SqlLikeExpressionContext{} { ;
                ValueExpression := e, PatternExpression := patternExpr, EscapeExpression := escapeExpr, IsNegated := isNegated }
        ENDIF
        IF SELF:TryPromote(OUT VAR _, XTokenType.BETWEEN)
            VAR lowerExpr := SELF:ParseArithmeticExpression()
            IF !SELF:Expect(XTokenType.AND)
                THROW ArgumentException{"Expected AND in BETWEEN expression", "SQLParser"}
            ENDIF
            VAR upperExpr := SELF:ParseArithmeticExpression()
            RETURN SqlBetweenExpressionContext{} { ;
                ValueExpression := e, LowerExpression := lowerExpr, UpperExpression := upperExpr, IsNegated := isNegated }
        ENDIF
        IF SELF:Matches(XTokenType.IN)
            VAR inToken := SELF:ConsumeAndGet()
            IF !SELF:Expect(XTokenType.LPAREN)
                THROW ArgumentException{"Expected opening parenthesis after IN", "SQLParser"}
            ENDIF
            IF !SELF:Matches(XTokenType.SELECT)
                VAR listExpression := SqlInListExpressionContext{} { ValueExpression := e, IsNegated := isNegated }
                DO WHILE TRUE
                    IF SELF:Matches(XTokenType.RPAREN) .OR. SELF:Eos()
                        THROW ArgumentException{"IN list cannot be empty", "SQLParser"}
                    ENDIF
                    listExpression:Items:Add(SELF:ParseExpressionContext())
                    IF SELF:Expect(XTokenType.COMMA)
                        LOOP
                    ENDIF
                    IF !SELF:Expect(XTokenType.RPAREN)
                        THROW ArgumentException{"Expected closing parenthesis for IN list", "SQLParser"}
                    ENDIF
                    EXIT
                ENDDO
                RETURN listExpression
            ENDIF
            RETURN SqlSubqueryExpressionContext{} { ;
                LeadingToken := inToken, ValueExpression := e, Subquery := SELF:ParseSubquery("IN"), IsNegated := isNegated }
        ELSEIF isNegated
            THROW ArgumentException{"Expected IN, LIKE, or BETWEEN after NOT", "SQLParser"}
        ENDIF

        RETURN SELF:FinishComparison(e)

    INTERNAL OVERRIDE METHOD ParseComparison(e AS SqlExpressionContext, o AS XToken) AS SqlExpressionContext
        IF SELF:TryPromote(OUT VAR quantifier, XTokenType.ANY, XTokenType.ALL, XTokenType.SOME)
            IF !SELF:Expect(XTokenType.LPAREN) .OR. !SELF:Matches(XTokenType.SELECT)
                THROW ArgumentException{i"Expected SELECT subquery after {quantifier} SQLParser"}
            ENDIF
            RETURN SqlSubqueryExpressionContext{} { ;
                LeadingToken := quantifier, ValueExpression := e, Op := o, Subquery := SELF:ParseSubquery(quantifier:Text) }
        ENDIF
        VAR comparison := SUPER:ParseComparison(e, o)
        IF !SELF:CompareOp()
            RETURN comparison
        ENDIF
        // Preserve chained SQL comparisons for host evaluation.
        VAR r := ((SqlCompareExpressionContext)comparison):Right
        VAR terms := List<SqlExpressionContext>{} { e, SqlOperatorExpressionContext{} { Token := o }, r}
        VAR names := List<SqlNameExpressionContext>{}
        SELF:AddExpressionNames(e, names)
        SELF:AddExpressionNames(r, names)
        WHILE SELF:CompareOp()
            terms:Add(SqlOperatorExpressionContext{} { Token := SELF:ConsumeAndGet() })
            VAR a := SELF:ParseArithmeticExpression()
            SELF:AddExpressionNames(a, names)
            terms:Add(a)
        END WHILE
        RETURN SqlCompositeExpressionContext{} { Exprs := terms, Names := names }
END CLASS
END NAMESPACE
