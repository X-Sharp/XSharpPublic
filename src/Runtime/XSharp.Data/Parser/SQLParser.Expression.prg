// SQLParser.prg
// Created by    : nikos
// Creation Date : 11/15/2025 11:02:32 PM
// Created for   :
// WorkStation   : DESKTOP-TJFSDLK


USING System
USING System.Linq
USING System.Collections.Generic
USING System.Text
using XSharp.RDD.Enums

BEGIN NAMESPACE XSharp.Parsers
PARTIAL CLASS SQLParser
    STATIC specialFunctions AS Dictionary<STRING, XTokenType>
    STATIC aggregateFunctions AS Dictionary<STRING, XTokenType>
    STATIC CONSTRUCTOR
        specialFunctions := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        FOR VAR i := XTokenType.FIRST_FUNCTION+1 TO XTokenType.LAST_FUNCTION-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            specialFunctions:Add(name, i)
        NEXT
        specialFunctions:Add("BETWEEN", XTokenType.BETWEEN)
        aggregateFunctions := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        FOR VAR i := XTokenType.FIRST_AGGREGATE+1 TO XTokenType.LAST_AGGREGATE-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            aggregateFunctions:Add(name, i)
        NEXT
        RETURN

    STATIC METHOD LookupSpecialFunction(strValue AS STRING) AS XTokenType
        IF specialFunctions:TryGetValue(strValue, OUT VAR number)
            RETURN number
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    STATIC METHOD LookupAggregateFunction(strValue AS STRING) AS XTokenType
        IF aggregateFunctions:TryGetValue(strValue, OUT VAR number)
            RETURN number
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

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

    PRIVATE METHOD CompareOp() AS LOGIC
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

    PRIVATE METHOD PrefixOp() AS LOGIC
        SWITCH SELF:La1
        CASE XTokenType.NOT
        CASE XTokenType.EXCLAMATIONMARK
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

    PRIVATE METHOD CombineOp() AS LOGIC
        SWITCH SELF:La1
        CASE XTokenType.OR
        CASE XTokenType.AND
            RETURN TRUE
        OTHERWISE
            RETURN FALSE
        END SWITCH

    PRIVATE METHOD IdentifierTokenType(nToken AS LONG, types PARAMS XTokenType[]) AS XTokenType
        VAR token := SELF:Lt(nToken)
        IF token == NULL
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        IF token:Type != XTokenType.ID
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        FOREACH VAR candidate IN types
            IF token:Text:Equals(candidate:ToString(), StringComparison.OrdinalIgnoreCase)
                RETURN candidate
            ENDIF
        NEXT
        RETURN XTokenType.UNRECOGNIZED

    PRIVATE METHOD TryPromote(ot OUT XToken, types PARAMS XTokenType[]) AS LOGIC
        VAR tokenType := SELF:IdentifierTokenType(1, types)
        IF tokenType != XTokenType.UNRECOGNIZED
            SELF:Promote(tokenType)
            ot := SELF:ConsumeAndGet()
            RETURN TRUE
        ENDIF
        ot := NULL
        RETURN FALSE

    PRIVATE METHOD TryConsumeFunction(ot OUT XToken, functions AS Dictionary<STRING, XTokenType>) AS LOGIC
        VAR token := SELF:Lt1
        IF token == NULL
            ot := NULL
            RETURN FALSE
        ENDIF
        IF token:Type != XTokenType.ID .OR. SELF:La2 != XTokenType.LPAREN
            ot := NULL
            RETURN FALSE
        ENDIF
        IF !functions:TryGetValue(token:Text, OUT VAR functionType)
            ot := NULL
            RETURN FALSE
        ENDIF
        SELF:Promote(functionType)
        ot := SELF:ConsumeAndGet()
        RETURN TRUE

    METHOD ParseExpressionContext() AS SqlExpressionContext
        VAR expression := SELF:ParseCombineExpression()
        IF SELF:_parsingOrderBy
            VAR orderDirection := SELF:IdentifierTokenType(1, XTokenType.ASC, XTokenType.DESC)
            IF orderDirection != XTokenType.UNRECOGNIZED
                SELF:Promote(1, orderDirection)
            ENDIF
        ENDIF
        SELF:PromoteSelectJoinModifierAhead()
        RETURN expression

    PRIVATE METHOD ParseCombineExpression() AS SqlExpressionContext
        VAR e := SELF:ParseAndExpression()
        WHILE SELF:Matches(XTokenType.OR)
            VAR o := SELF:ConsumeAndGet()
            VAR r := SELF:ParseAndExpression()
            e := SqlLogicExpressionContext{} { Left := e, Op := o, Right := r }
        ENDDO
        IF ! SELF:Eos() .AND. ( SELF:CompareOp() .OR. SELF:PrefixOp() )
            THROW ArgumentException{i"Unexpected operator: {SELF:La1}","SQLParser"}
        ENDIF
        RETURN e

    PRIVATE METHOD ParseAndExpression() AS SqlExpressionContext
        VAR e := SELF:ParsePrefixExpression()
        WHILE SELF:Matches(XTokenType.AND)
            VAR o := SELF:ConsumeAndGet()
            VAR r := SELF:ParsePrefixExpression()
            e := SqlLogicExpressionContext{} { Left := e, Op := o, Right := r }
        ENDDO
        RETURN e

    PRIVATE METHOD ParsePrefixExpression() AS SqlExpressionContext
        LOCAL e := NULL AS SqlExpressionContext
        IF SELF:Eos() .OR. SELF:La1 == XTokenType.RPAREN .OR. SELF:CombineOp()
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

    // The opening parenthesis has already been consumed by the caller.
    PRIVATE METHOD ParseSubquery(predicateName AS STRING) AS FoxSelectContext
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

    PRIVATE METHOD ParseCompareExpression() AS SqlExpressionContext
        IF SELF:Matches(XTokenType.EXISTS)
            VAR existsToken := SELF:ConsumeAndGet()
            IF !SELF:Expect(XTokenType.LPAREN)
                THROW ArgumentException{"Expected opening parenthesis after EXISTS", "SQLParser"}
            ENDIF
            RETURN SqlSubqueryExpressionContext{} { ;
                LeadingToken := existsToken, Subquery := SELF:ParseSubquery("EXISTS") }
        ENDIF

        VAR e := SELF:ParseArithmeticExpression()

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
            RETURN SqlLikeExpressionContext{} { ;
                ValueExpression := e, PatternExpression := patternExpr, IsNegated := isNegated }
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

        IF SELF:CompareOp()
            VAR o := SELF:ConsumeAndGet()
            LOCAL r AS SqlExpressionContext
            IF SELF:TryPromote(OUT VAR quantifier, XTokenType.ANY, XTokenType.ALL, XTokenType.SOME)
                IF !SELF:Expect(XTokenType.LPAREN) .OR. !SELF:Matches(XTokenType.SELECT)
                    THROW ArgumentException{i"Expected SELECT subquery after {quantifier} SQLParser"}
                ENDIF
                RETURN SqlSubqueryExpressionContext{} { ;
                    LeadingToken := quantifier, ValueExpression := e, Op := o, Subquery := SELF:ParseSubquery(quantifier:Text) }
            ENDIF
            IF SELF:Matches(XTokenType.LPAREN) .AND. SELF:La2 == XTokenType.SELECT
                VAR openParen := SELF:ConsumeAndGet()
                r := SqlSubqueryExpressionContext{} { LeadingToken := openParen, Subquery := SELF:ParseSubquery("scalar") }
            ELSE
                r := SELF:ParseArithmeticExpression()
            ENDIF
            IF SELF:CompareOp()
                // At this point we are lost, keep parsing the whole thing as a composite expression
                VAR terms := List<SqlExpressionContext>{} { e, SqlOperatorExpressionContext{} { Token := o }, r}
                VAR names := List<SqlNameExpressionContext>{}
                SELF:AddExpressionNames(e, names)
                SELF:AddExpressionNames(r, names)
                WHILE SELF:CompareOp()
                    terms:Add(SqlOperatorExpressionContext{} { Token := SELF:ConsumeAndGet() })
                    VAR a := SELF:ParseArithmeticExpression()
                    SELF:AddExpressionNames(a, names)
                    terms:Add(a)
                    e := SqlCompositeExpressionContext{} { Exprs := terms, Names := names }
                END WHILE
            ELSE
                e := SqlCompareExpressionContext{} { Left := e, Op := o, Right := r }
            ENDIF
        ENDIF
        RETURN e

    PRIVATE METHOD AddExpressionNames(expression AS SqlExpressionContext, ;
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

    PRIVATE METHOD TryParseAggregateCall(result OUT SqlExpressionContext) AS LOGIC
        IF !SELF:TryConsumeFunction(OUT VAR functionToken, aggregateFunctions)
            result := NULL
            RETURN FALSE
        ENDIF

        SELF:Consume() // opening parenthesis
        VAR aggregate := SqlAggregateExpressionContext{} { ;
            FunctionToken := functionToken }
        LOCAL hasAllModifier := FALSE AS LOGIC
        IF SELF:Expect(XTokenType.DISTINCT)
            aggregate:IsDistinct := TRUE
        ELSEIF SELF:TryPromote(OUT VAR _, XTokenType.ALL)
            hasAllModifier := TRUE
        ENDIF
        IF SELF:Matches(XTokenType.MULT)
            IF aggregate:IsDistinct
                THROW ArgumentException{"DISTINCT cannot be used with '*' in aggregate " + functionToken:Text, "SQLParser"}
            ENDIF
            aggregate:IsStar := TRUE
            SELF:Consume()
        ELSE
            aggregate:Argument := SELF:ParseExpressionContext()
        ENDIF
        // VFP allows multi-argument scalar MIN(a, b, ...) and MAX(a, b, ...) calls.
        IF !aggregate:IsDistinct .AND. !hasAllModifier .AND. !aggregate:IsStar .AND. ;
           (functionToken:Type == XTokenType.MIN .OR. functionToken:Type == XTokenType.MAX) .AND. ;
           SELF:Expect(XTokenType.COMMA)
            VAR scalarCall := SqlFunctionCallExpressionContext{} { ;
                FunctionToken := functionToken }
            IF aggregate:Argument != NULL
                scalarCall:Exprs:Add(aggregate:Argument)
                SELF:AddExpressionNames(aggregate:Argument, scalarCall:Names)
            ENDIF
            SELF:ParseRemainingFunctionArguments(scalarCall)
            result := scalarCall
            RETURN TRUE
        ENDIF
        IF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected closing parenthesis for aggregate " + functionToken:Text,"SQLParser"}
        ENDIF
        result := aggregate
        RETURN TRUE

    PRIVATE METHOD TryParseSpecialFunctionCall(functionCall OUT SqlFunctionCallExpressionContext) AS LOGIC
        IF !SELF:TryConsumeFunction(OUT VAR functionToken, specialFunctions)
            functionCall := NULL
            RETURN FALSE
        ENDIF
        functionCall := SELF:ParseFunctionArguments(functionToken)
        RETURN TRUE

    PRIVATE METHOD ParseGenericFunctionCall() AS SqlFunctionCallExpressionContext
        VAR functionToken := SELF:ConsumeAndGet()
        RETURN SELF:ParseFunctionArguments(functionToken)

    PRIVATE METHOD ParseFunctionArguments(functionToken AS XToken) AS SqlFunctionCallExpressionContext
        SELF:Consume() // opening parenthesis
        VAR functionCall := SqlFunctionCallExpressionContext{} { ;
            FunctionToken := functionToken }
        IF !SELF:Matches(XTokenType.RPAREN)
            SELF:ParseRemainingFunctionArguments(functionCall)
        ELSEIF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected closing parenthesis for function " + ;
                functionToken:Text, "SQLParser"}
        ENDIF
        IF functionToken:Type == XTokenType.ISNULL .AND. functionCall:Exprs:Count != 1
            THROW ArgumentException{"ISNULL requires exactly one argument", "SQLParser"}
        ELSEIF functionToken:Type == XTokenType.INLIST .AND. functionCall:Exprs:Count < 2
            THROW ArgumentException{"INLIST requires a value and at least one list item", "SQLParser"}
        ENDIF
        RETURN functionCall

    PRIVATE METHOD ParseRemainingFunctionArguments(functionCall AS SqlFunctionCallExpressionContext) AS VOID
        IF SELF:Matches(XTokenType.RPAREN) .OR. SELF:Eos()
            THROW ArgumentException{"Expected function argument after comma", "SQLParser"}
        ENDIF
        DO WHILE TRUE
            VAR argument := SELF:ParseExpressionContext()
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

    PRIVATE METHOD ParseArithmeticExpression() AS SqlExpressionContext
        VAR expression := SELF:ParseMultiplicativeExpression()
        WHILE SELF:Matches(XTokenType.PLUS) .OR. SELF:Matches(XTokenType.MINUS)
            VAR op := SELF:ConsumeAndGet()
            VAR right := SELF:ParseMultiplicativeExpression()
            expression := SqlBinaryExpressionContext{} { Left := expression, Op := op, Right := right }
        ENDDO
        RETURN expression

    PRIVATE METHOD ParseMultiplicativeExpression() AS SqlExpressionContext
        VAR expression := SELF:ParsePowerExpression()
        WHILE SELF:Matches(XTokenType.MULT) .OR. SELF:Matches(XTokenType.DIV) .OR. ;
              SELF:Matches(XTokenType.MOD)
            VAR op := SELF:ConsumeAndGet()
            VAR right := SELF:ParsePowerExpression()
            expression := SqlBinaryExpressionContext{} { Left := expression, Op := op, Right := right }
        ENDDO
        RETURN expression

    // VFP applies unary signs before exponentiation and evaluates repeated
    // exponent operators from left to right.
    PRIVATE METHOD ParsePowerExpression() AS SqlExpressionContext
        VAR expression := SELF:ParseUnaryArithmeticExpression()
        WHILE SELF:Matches(XTokenType.EXP)
            VAR op := SELF:ConsumeAndGet()
            VAR right := SELF:ParseUnaryArithmeticExpression()
            expression := SqlBinaryExpressionContext{} { Left := expression, Op := op, Right := right }
        ENDDO
        RETURN expression

    PRIVATE METHOD ParseUnaryArithmeticExpression() AS SqlExpressionContext
        IF SELF:Matches(XTokenType.PLUS) .OR. SELF:Matches(XTokenType.MINUS)
            VAR op := SELF:ConsumeAndGet()
            RETURN SqlPrefixExpressionContext{} { Op := op, Expr := SELF:ParseUnaryArithmeticExpression() }
        ENDIF
        RETURN SELF:ParsePrimaryExpression()

    PRIVATE METHOD ParsePrimaryExpression() AS SqlExpressionContext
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
                        IF specialFunction:Exprs:Count != 3
                            THROW ArgumentException{"BETWEEN requires exactly three arguments", "SQLParser"}
                        ENDIF
                        RETURN SqlBetweenExpressionContext{} { IsFunctionCall := TRUE, ;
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
            DO WHILE (SELF:La2 == XTokenType.DOT .OR. SELF:La2 == XTokenType.ALIAS) .AND. SELF:La3 == XTokenType.ID
                idTokens:Add(SELF:ConsumeAndGet())
                idTokens:Add(SELF:ConsumeAndGet())
            ENDDO
            idTokens:Add(SELF:ConsumeAndGet())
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

    PRIVATE METHOD ParseCastExpression() AS SqlCastExpressionContext
        SELF:Promote(XTokenType.CAST)
        SELF:Consume() // CAST
        SELF:Consume() // (
        VAR innerExpr := SELF:ParseExpressionContext()
        IF innerExpr == NULL
            THROW ArgumentException{"Expected expression inside CAST(...)", "SQLParser"}
        ENDIF
        IF !SELF:Expect(XTokenType.AS)
            THROW ArgumentException{"Expected AS in CAST expression", "SQLParser"}
        ENDIF
        IF !SELF:Matches(XTokenType.ID)
            THROW ArgumentException{"Expected target type after AS in CAST expression", "SQLParser"}
        ENDIF
        VAR rawTypeName := SELF:ConsumeAndGetText():Trim():ToUpperInvariant()
        VAR normalizedType := NormalizeCastTypeName(rawTypeName)
        IF String.IsNullOrEmpty(normalizedType)
            THROW ArgumentException{"Unsupported CAST target type: " + rawTypeName, "SQLParser"}
        ENDIF

        VAR castExpr := SqlCastExpressionContext{}
        castExpr:Expr := innerExpr
        castExpr:TargetType := normalizedType

        IF SELF:Expect(XTokenType.LPAREN)
            IF !SELF:Matches(XTokenType.NUMERIC_CONST) .OR. !Int32.TryParse(SELF:ConsumeAndGetText(), OUT VAR width)
                THROW ArgumentException{"Expected numeric width in CAST type specification", "SQLParser"}
            ENDIF
            castExpr:Width := width
            castExpr:HasWidth := TRUE
            IF SELF:Expect(XTokenType.COMMA)
                IF !SELF:Matches(XTokenType.NUMERIC_CONST) .OR. !Int32.TryParse(SELF:ConsumeAndGetText(), OUT VAR precision)
                    THROW ArgumentException{"Expected numeric precision in CAST type specification", "SQLParser"}
                ENDIF
                castExpr:Precision := precision
                castExpr:HasPrecision := TRUE
            ENDIF
            IF !SELF:Expect(XTokenType.RPAREN)
                THROW ArgumentException{"Expected ')' after CAST type width", "SQLParser"}
            ENDIF
        ENDIF

        IF SELF:Expect(XTokenType.NULL)
            castExpr:Nullable := TRUE
        ELSEIF SELF:Expect(XTokenType.NOT)
            IF !SELF:Expect(XTokenType.NULL)
                THROW ArgumentException{"Expected NULL after NOT in CAST expression", "SQLParser"}
            ENDIF
            castExpr:Nullable := FALSE
        ENDIF

        IF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected ')' closing CAST expression", "SQLParser"}
        ENDIF
        RETURN castExpr

    PRIVATE STATIC METHOD NormalizeCastTypeName(typeName AS STRING) AS STRING
        SWITCH typeName
        CASE "C"
        CASE "CHAR"
        CASE "CHARACTER"
            RETURN "C"
        CASE "V"
        CASE "VARCHAR"
            RETURN "V"
        CASE "N"
        CASE "NUM"
        CASE "NUMERIC"
            RETURN "N"
        CASE "I"
        CASE "INT"
        CASE "INTEGER"
            RETURN "I"
        CASE "F"
        CASE "FLOAT"
            RETURN "F"
        CASE "B"
        CASE "DOUBLE"
            RETURN "B"
        CASE "Y"
        CASE "CURRENCY"
            RETURN "Y"
        CASE "D"
        CASE "DATE"
            RETURN "D"
        CASE "T"
        CASE "DATETIME"
            RETURN "T"
        CASE "L"
        CASE "LOGICAL"
            RETURN "L"
        CASE "M"
        CASE "MEMO"
            RETURN "M"
        OTHERWISE
            RETURN NULL
        END SWITCH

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
