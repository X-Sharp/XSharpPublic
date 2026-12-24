// SQLParser.prg
// Created by    : nikos
// Creation Date : 11/15/2025 11:02:32 PM
// Created for   :
// WorkStation   : DESKTOP-TJFSDLK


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
    STATIC specialFunctions AS Dictionary<STRING, XTokenType>
    STATIC aggregateFunctions AS Dictionary<STRING, XTokenType>
    STATIC scalarFunctions AS Dictionary<STRING, XTokenType>
    STATIC promotedWords AS Dictionary<STRING, XTokenType>
    STATIC castTypeTokens AS Dictionary<STRING, XTokenType>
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
        scalarFunctions := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        FOR VAR i := XTokenType.FIRST_PURE_FUNCTION+1 TO XTokenType.LAST_PURE_FUNCTION-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            scalarFunctions:Add(name:Substring(3), i)
        NEXT
        FOR VAR i := XTokenType.FIRST_VOLATILE_FUNCTION+1 TO XTokenType.LAST_VOLATILE_FUNCTION-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            scalarFunctions:Add(name:Substring(3), i)
        NEXT
        promotedWords := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        promotedWords:Add("ANY", XTokenType.ANY)
        promotedWords:Add("ESCAPE", XTokenType.ESCAPE)
        promotedWords:Add("ALL", XTokenType.ALL)
        promotedWords:Add("SOME", XTokenType.SOME)
        promotedWords:Add("TRUE", XTokenType.TRUE_CONST)
        promotedWords:Add("FALSE", XTokenType.FALSE_CONST)
        promotedWords:Add("FALS", XTokenType.FALSE_CONST)
        FOR VAR i := XTokenType.FIRST_PROMOTED_WORD+1 TO XTokenType.LAST_PROMOTED_WORD-1
            VAR name := System.Enum.GetName(TYPEOF(XTokenType), i)
            promotedWords:Add(name, i)
        NEXT
        castTypeTokens := Dictionary<STRING, XTokenType>{StringComparer.OrdinalIgnoreCase}
        castTypeTokens:Add("C", XTokenType.TYPE_CHAR)
        castTypeTokens:Add("CHAR", XTokenType.TYPE_CHAR)
        castTypeTokens:Add("CHARACTER", XTokenType.TYPE_CHAR)
        castTypeTokens:Add("V", XTokenType.TYPE_VARCHAR)
        castTypeTokens:Add("VARCHAR", XTokenType.TYPE_VARCHAR)
        castTypeTokens:Add("N", XTokenType.TYPE_NUMERIC)
        castTypeTokens:Add("NUM", XTokenType.TYPE_NUMERIC)
        castTypeTokens:Add("NUMERIC", XTokenType.TYPE_NUMERIC)
        castTypeTokens:Add("I", XTokenType.TYPE_INTEGER)
        castTypeTokens:Add("INT", XTokenType.TYPE_INTEGER)
        castTypeTokens:Add("INTEGER", XTokenType.TYPE_INTEGER)
        castTypeTokens:Add("F", XTokenType.TYPE_FLOAT)
        castTypeTokens:Add("FLOAT", XTokenType.TYPE_FLOAT)
        castTypeTokens:Add("B", XTokenType.TYPE_DOUBLE)
        castTypeTokens:Add("DOUBLE", XTokenType.TYPE_DOUBLE)
        castTypeTokens:Add("Y", XTokenType.TYPE_CURRENCY)
        castTypeTokens:Add("CURRENCY", XTokenType.TYPE_CURRENCY)
        castTypeTokens:Add("D", XTokenType.TYPE_DATE)
        castTypeTokens:Add("DATE", XTokenType.TYPE_DATE)
        castTypeTokens:Add("T", XTokenType.TYPE_DATETIME)
        castTypeTokens:Add("DATETIME", XTokenType.TYPE_DATETIME)
        castTypeTokens:Add("L", XTokenType.TYPE_LOGICAL)
        castTypeTokens:Add("LOGICAL", XTokenType.TYPE_LOGICAL)
        castTypeTokens:Add("M", XTokenType.TYPE_MEMO)
        castTypeTokens:Add("MEMO", XTokenType.TYPE_MEMO)
        RETURN

    // Keep these as identifiers until the source fields and variables are known.
    INTERNAL STATIC METHOD LookupLogicalConstant(name AS STRING) AS XTokenType
        IF name == NULL .OR. (name:Length != 4 .AND. name:Length != 5) .OR. ;
           !promotedWords:TryGetValue(name, OUT VAR kind) .OR. ;
           (kind != XTokenType.TRUE_CONST .AND. kind != XTokenType.FALSE_CONST)
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        // Only dialects with four-letter keyword abbreviations accept FALS.
        IF kind == XTokenType.FALSE_CONST .AND. name:Length == 4 .AND. ;
           RuntimeState.Dialect != XSharpDialect.FoxPro .AND. RuntimeState.Dialect != XSharpDialect.VO .AND. ;
           RuntimeState.Dialect != XSharpDialect.Harbour
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        RETURN kind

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

    STATIC METHOD LookupFunction(strValue AS STRING) AS XTokenType
        IF String.IsNullOrEmpty(strValue)
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        IF scalarFunctions:TryGetValue(strValue, OUT VAR fnType)
            RETURN fnType
        ENDIF
        IF specialFunctions:TryGetValue(strValue, OUT fnType)
            RETURN fnType
        ENDIF
        IF aggregateFunctions:TryGetValue(strValue, OUT fnType)
            RETURN fnType
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    STATIC METHOD PromoteFunctionTokens(tokens AS IList<XToken>) AS VOID
        IF tokens == NULL
            RETURN
        ENDIF
        FOR LOCAL i := 0 AS INT TO tokens:Count - 2
            IF tokens[i + 1]:Type != XTokenType.LPAREN
                LOOP
            ENDIF
            VAR tok := tokens[i]
            IF tok:Type != XTokenType.ID .AND. tok:Type != XTokenType.LIKE .AND. tok:Type != XTokenType.SELECT
                LOOP
            ENDIF
            VAR fnType := LookupFunction(tok:Text)
            IF fnType != XTokenType.UNRECOGNIZED
                tok:Type := fnType
            ENDIF
        NEXT
        RETURN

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

    PRIVATE METHOD IdentifierTokenType(nToken AS LONG, expectedType AS XTokenType) AS XTokenType
        VAR token := SELF:Lt(nToken)
        IF token == NULL .OR. token:Type != XTokenType.ID
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        IF promotedWords:TryGetValue(token:Text, OUT VAR matched) .AND. matched == expectedType
            RETURN matched
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    PRIVATE METHOD IdentifierTokenType(nToken AS LONG, types PARAMS XTokenType[]) AS XTokenType
        VAR token := SELF:Lt(nToken)
        IF token == NULL .OR. token:Type != XTokenType.ID
            RETURN XTokenType.UNRECOGNIZED
        ENDIF
        IF promotedWords:TryGetValue(token:Text, OUT VAR matched)
            FOREACH VAR candidate IN types
                IF matched == candidate
                    RETURN matched
                ENDIF
            NEXT
        ENDIF
        RETURN XTokenType.UNRECOGNIZED

    PRIVATE METHOD TryPromote(ot OUT XToken, expectedType AS XTokenType) AS LOGIC
        IF SELF:IdentifierTokenType(1, expectedType) != XTokenType.UNRECOGNIZED
            SELF:Promote(expectedType)
            ot := SELF:ConsumeAndGet()
            RETURN TRUE
        ENDIF
        ot := NULL
        RETURN FALSE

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

    // A flat operator chain builds a left-deep tree visited recursively after parsing.
    PRIVATE STATIC METHOD CheckOperatorDepth(operators REF INT) AS VOID
        operators++
        IF operators > 512
            THROW ArgumentException{"SQL expression is too deep", "SQLParser"}
        ENDIF
        RETURN

    PRIVATE METHOD ParseCombineExpression() AS SqlExpressionContext
        VAR e := SELF:ParseAndExpression()
        LOCAL operators := 0 AS INT
        WHILE SELF:Matches(XTokenType.OR)
            CheckOperatorDepth(REF operators)
            VAR o := SELF:ConsumeAndGet()
            VAR r := SELF:ParseAndExpression()
            e := SqlLogicExpressionContext{} { Left := e, Op := o, Right := r }
        ENDDO
        // A trailing NOT can name a projection or start an AUTOINC column's NOT NULL.
        IF SELF:La1 == XTokenType.NOT .AND. (SELF:_parsingProjection .OR. ;
           (SELF:_parsingAutoIncrement .AND. SELF:La2 == XTokenType.NULL))
            RETURN e
        ENDIF
        IF ! SELF:Eos() .AND. ( SELF:CompareOp() .OR. SELF:PrefixOp() )
            THROW ArgumentException{i"Unexpected operator: {SELF:La1}","SQLParser"}
        ENDIF
        RETURN e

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

    PRIVATE METHOD ParseCompareExpression() AS SqlExpressionContext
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
        IF SELF:_parsingAutoIncrement
            THROW ArgumentException{"AUTOINC does not allow aggregate functions", "SQLParser"}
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
        IF scalarFunctions:TryGetValue(SELF:Lt1:Text, OUT VAR fnType)
            SELF:Promote(fnType)
        ENDIF
        VAR functionToken := SELF:ConsumeAndGet()
        RETURN SELF:ParseFunctionArguments(functionToken)

    PRIVATE METHOD ParseFunctionArguments(functionToken AS XToken) AS SqlFunctionCallExpressionContext
        SELF:Consume() // opening parenthesis
        VAR functionCall := SqlFunctionCallExpressionContext{} { ;
            FunctionToken := functionToken }
        functionCall:AllowArray := SELF:_parsingAutoIncrement .AND. functionToken:Type == XTokenType.ID
        IF !SELF:Matches(XTokenType.RPAREN)
            SELF:ParseRemainingFunctionArguments(functionCall)
        ELSEIF !SELF:Expect(XTokenType.RPAREN)
            THROW ArgumentException{"Expected closing parenthesis for function " + ;
                functionToken:Text, "SQLParser"}
        ENDIF
        IF SqlFunctionMetadata.TryGetSqlScalarArity(functionToken:Type, OUT VAR minimum, OUT VAR maximum) .AND. ;
           (functionCall:Exprs:Count < minimum .OR. functionCall:Exprs:Count > maximum)
            SWITCH functionToken:Type
            CASE XTokenType.FN_MOD
                IF functionCall:Exprs:Count < minimum
                    THROW SqlErrors.Create(SqlErrorCode.TooFewArguments, "Too few arguments.")
                ENDIF
                THROW SqlErrors.Create(SqlErrorCode.TooManyArguments, "Too many arguments.")
            CASE XTokenType.INLIST
                THROW ArgumentException{"INLIST requires a value and at least one list item", "SQLParser"}
            CASE XTokenType.FN_ICASE
                THROW ArgumentException{"ICASE requires at least two arguments", "SQLParser"}
            CASE XTokenType.FN_VARTYPE
                THROW ArgumentException{"VARTYPE requires one or two arguments", "SQLParser"}
            END SWITCH
            VAR expected := IIF(minimum == 1, "one argument", IIF(minimum == 2, "two arguments", "three arguments"))
            THROW ArgumentException{functionToken:Text + " requires exactly " + expected, "SQLParser"}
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
        VAR rawTypeToken := SELF:Lt1
        IF !castTypeTokens:TryGetValue(rawTypeToken:Text, OUT VAR targetTypeToken)
            THROW ArgumentException{"Unsupported CAST target type: " + rawTypeToken:Text:ToUpperInvariant(), "SQLParser"}
        ENDIF
        SELF:Promote(targetTypeToken)
        SELF:Consume()

        VAR castExpr := SqlCastExpressionContext{}
        castExpr:Expr := innerExpr
        castExpr:TargetTypeToken := targetTypeToken
        castExpr:TargetType := CastTypeCode(targetTypeToken)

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

    PRIVATE STATIC METHOD CastTypeCode(targetTypeToken AS XTokenType) AS STRING
        SWITCH targetTypeToken
        CASE XTokenType.TYPE_CHAR
            RETURN "C"
        CASE XTokenType.TYPE_VARCHAR
            RETURN "V"
        CASE XTokenType.TYPE_NUMERIC
            RETURN "N"
        CASE XTokenType.TYPE_INTEGER
            RETURN "I"
        CASE XTokenType.TYPE_FLOAT
            RETURN "F"
        CASE XTokenType.TYPE_DOUBLE
            RETURN "B"
        CASE XTokenType.TYPE_CURRENCY
            RETURN "Y"
        CASE XTokenType.TYPE_DATE
            RETURN "D"
        CASE XTokenType.TYPE_DATETIME
            RETURN "T"
        CASE XTokenType.TYPE_LOGICAL
            RETURN "L"
        CASE XTokenType.TYPE_MEMO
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
