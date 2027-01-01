//
// Copyright (c) XSharp B.V. All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

USING System
USING System.Collections.Generic
USING System.Reflection
USING XSharp
USING XSharp.Data
USING XSharp.Parsers
USING XSharp.RDD.Enums
USING Xunit
USING Check := Xunit.Assert

FUNCTION XBaseTagUdf(value AS STRING) AS STRING
    RETURN value

BEGIN NAMESPACE XSharp.TestSupport

INTERNAL SEALED CLASS PredicateItem
    PUBLIC id := 5 AS INT
END CLASS

INTERNAL CLASS PredicateMacroCompiler IMPLEMENTS IMacroCompiler
    INTERNAL Calls AS INT

    METHOD Compile(source AS STRING, quotes AS LOGIC, module AS System.Reflection.Module, ;
        isBlock OUT LOGIC, addsMemVars OUT LOGIC) AS ICodeblock
        SELF:Calls++
        THROW InvalidOperationException{"Unexpected macro compilation during index planning: " + source}
END CLASS

PUBLIC CLASS XBasePredicateTests
    PRIVATE STATIC METHOD Parse(source AS STRING) AS SqlExpressionContext
        ExpressionParser.TryParse(source, OUT VAR expression)
        RETURN expression

    [Theory, InlineData("{|| id = 1}", TRUE), InlineData("{ | | items.id=1 .AND. .T. }", TRUE), ;
        InlineData("{|| dayval={^2025-01-01}}", TRUE), InlineData("{|| label='}'}", TRUE), ;
        InlineData("id=1", FALSE), InlineData("{|id| id=1}", FALSE), InlineData("{||}", FALSE), ;
        InlineData("{|| id=1, .T.}", FALSE), InlineData("{|| id=1} extra", FALSE), ;
        InlineData("{|| id=1", FALSE), InlineData("{|| {|| .T.}}", FALSE)];
    PUBLIC METHOD BlockExpression(source AS STRING, valid AS LOGIC) AS VOID
        VAR parseBlock := TYPEOF(ExpressionParser):GetMethod("TryParseBlock", BindingFlags.Static | BindingFlags.NonPublic)
        VAR args := <OBJECT>{source, NULL}
        Check.Equal(valid, (LOGIC)parseBlock:Invoke(NULL, args))
        Check.Equal(valid, args[2] IS SqlExpressionContext)
        IF source:StartsWith("{")
            Check.Null(Parse(source))
        ENDIF
        RETURN

    [Fact];
    PUBLIC METHOD CompactTokens() AS VOID
        VAR source := "1.aNd..5e+2.Or..nOt..F..XoR..Y."
        VAR native := XBaseLexer{source}
        VAR sql := XSqlLexer{source}
        FOREACH VAR kind IN <XTokenType>{XTokenType.NUMERIC_CONST, XTokenType.LOGIC_AND, XTokenType.NUMERIC_CONST, ;
            XTokenType.LOGIC_OR, XTokenType.LOGIC_NOT, XTokenType.FALSE_CONST, XTokenType.LOGIC_XOR, XTokenType.TRUE_CONST}
            VAR token := native:NextToken()
            VAR sqlToken := sql:NextToken()
            Check.Equal(kind, token:Type)
            Check.Equal(token:Text, sqlToken:Text)
            Check.Equal(token:Start, sqlToken:Start)
        NEXT
        Check.Null(native:NextToken())
        Check.Null(sql:NextToken())
        VAR tree := (SqlLogicExpressionContext)SQLParser.FromCommand("id=1.OR.id=2"):ParseExpressionContext()
        Check.Equal(XTokenType.OR, tree:Op:Type)
        Check.Equal("1", ((SqlCompareExpressionContext)tree:Left):Right:ToString())
        Check.True(((SqlCompareExpressionContext)tree:Right):Left IS SqlNameExpressionContext)
        RETURN

    [Theory, InlineData("id"), InlineData("items.id"), InlineData("field->order"), ;
        InlineData("SomeCall()"), InlineData("SomeCall(id, -2^3, 'a''b')"), InlineData("a + 2 * .5e+2"), ;
        InlineData("{}"), InlineData("{^2025-01-01}"), InlineData("{^2025-01-01 10:11:12}"), InlineData(".NULL."), ;
        InlineData("!flag"), InlineData("NOT flag"), InlineData("a <> b"), InlineData("a#b"), InlineData("'A' $ name"), ;
        InlineData("id=1.OR.id=2"), InlineData(".t. XOR .f."), InlineData(".t. .xor. .f.")];
    PUBLIC METHOD CommonExpressions(source AS STRING) AS VOID
        Check.True(ExpressionParser.TryParse(source, OUT VAR expression))
        VAR sql := SQLParser.FromCommand(source):ParseExpressionContext()
        Check.Equal(sql:GetType(), expression:GetType())
        Check.Equal(sql:ToString(), expression:ToString())
        RETURN

    [Fact];
    PUBLIC METHOD CommonPrecedence() AS VOID
        Check.True(ExpressionParser.TryParse("NOT a OR b XOR c AND f(t->and, 1 + 2 * 3)", OUT VAR root))
        VAR disjunction := (SqlLogicExpressionContext)root
        Check.Equal(XTokenType.OR, disjunction:Op:Type)
        Check.Equal(XTokenType.NOT, ((SqlPrefixExpressionContext)disjunction:Left):Op:Type)
        VAR exclusive := (SqlLogicExpressionContext)disjunction:Right
        Check.Equal(XTokenType.LOGIC_XOR, exclusive:Op:Type)
        VAR conjunction := (SqlLogicExpressionContext)exclusive:Right
        Check.Equal(XTokenType.AND, conjunction:Op:Type)
        VAR callExpr := (SqlFunctionCallExpressionContext)conjunction:Right
        Check.Equal("and", ((SqlNameExpressionContext)callExpr:Exprs[0]):Name)
        VAR addition := (SqlBinaryExpressionContext)callExpr:Exprs[1]
        Check.Equal(XTokenType.PLUS, addition:Op:Type)
        Check.Equal(XTokenType.MULT, ((SqlBinaryExpressionContext)addition:Right):Op:Type)
        RETURN

    [Theory, InlineData(""), InlineData(" "), InlineData("a b"), InlineData("x &name"), InlineData("a->"), ;
        InlineData("f(1,)"), InlineData("f(,2)"), InlineData("f(1"), InlineData("()"), InlineData("!"), ;
        InlineData("1..2"), InlineData("1e"), InlineData("a OR"), InlineData("a=1=2"), InlineData("a IN (1,2)"), InlineData("(SELECT a FROM t)"), ;
        InlineData("@@"), InlineData("items->@@"), InlineData("@@ "), InlineData("@@1"), InlineData("@@+x"), ;
        InlineData("items->@@ = 1"), InlineData("f(@@, 2)"), InlineData(".T. AND @@"), ;
        InlineData("'unclosed"), InlineData("{^2025-01-01"), InlineData("id=1 && comment"), InlineData("a; b")];
    PUBLIC METHOD RequireCompleteExpression(source AS STRING) AS VOID
        Check.False(ExpressionParser.TryParse(source, OUT VAR expression))
        Check.Null(expression)
        RETURN

    [Theory, InlineData("@@FALSE", 0), InlineData("@@_field", 0), InlineData("items->@@and", 7)];
    PUBLIC METHOD EscapedIdentifier(source AS STRING, offset AS INT) AS VOID
        VAR name := (SqlNameExpressionContext)Parse(source)
        VAR token := name:Tokens[name:Tokens:Count - 1]
        Check.Equal(XTokenType.ID, token:Type)
        Check.Equal(offset, token:Start)
        Check.Equal(source:Length - offset, token:Length)
        Check.Equal(source:Substring(offset), token:Text)
        Check.Equal(source, name:ToString())
        RETURN

    [Fact];
    PUBLIC METHOD SharedGrammar() AS VOID
        VAR tree := (SqlLogicExpressionContext)Parse("FIELD->select = -1 .OR. 3 < t->order .aNd. (t->id <= (+9))")
        Check.Equal(XTokenType.OR, tree:Op:Type)
        VAR cmp := (SqlCompareExpressionContext)tree:Left
        VAR fieldRef := (SqlNameExpressionContext)cmp:Left
        Check.Equal("select", fieldRef:Name)
        Check.Equal(XTokenType.ALIAS, fieldRef:Tokens[1]:Type)
        Check.Equal(XTokenType.MINUS, ((SqlPrefixExpressionContext)cmp:Right):Op:Type)
        VAR pair := (SqlLogicExpressionContext)tree:Right
        Check.Equal(XTokenType.AND, pair:Op:Type)
        Check.Equal(XTokenType.LT, ((SqlCompareExpressionContext)pair:Left):Op:Type)
        Check.True(pair:Right IS SqlParenExpressionContext)
        Check.NotNull(Parse("  id == 0  "))
        RETURN

    [Theory, InlineData(".t.", TRUE), InlineData(".Y.", TRUE), InlineData(".F.", FALSE), InlineData(".n.", FALSE)];
    PUBLIC METHOD LogicalLiteral(source AS STRING, value AS LOGIC) AS VOID
        VAR literal := (SqlLiteralExpressionContext)Parse(source)
        Check.Equal(IIF(value, XTokenType.TRUE_CONST, XTokenType.FALSE_CONST), literal:Token:Type)
        RETURN

    [Fact];
    PUBLIC METHOD LogicalPrecedence() AS VOID
        VAR tree := (SqlLogicExpressionContext)Parse(".F..oR..T..XoR..nOt.t->and=1.AnD.t->other<5")
        Check.Equal(XTokenType.OR, tree:Op:Type)
        VAR exclusive := (SqlLogicExpressionContext)tree:Right
        Check.Equal(XTokenType.LOGIC_XOR, exclusive:Op:Type)
        VAR conjunction := (SqlLogicExpressionContext)exclusive:Right
        Check.Equal(XTokenType.AND, conjunction:Op:Type)
        VAR negation := (SqlPrefixExpressionContext)conjunction:Left
        Check.Equal(XTokenType.NOT, negation:Op:Type)
        VAR cmp := (SqlCompareExpressionContext)negation:Expr
        Check.Equal("and", ((SqlNameExpressionContext)cmp:Left):Name)
        Check.Equal("1", ((SqlLiteralExpressionContext)cmp:Right):Token:Text)
        Check.NotNull(Parse("id=-1.OR..NOT..NOT.(id=5)"))
        Check.NotNull(Parse("(id=1).XOR.(id=2)"))
        RETURN

    [Theory, InlineData(""), InlineData("id ="), InlineData("id = 1 extra"), ;
        InlineData("id=2; id=1"), InlineData("id=1 && comment"), InlineData("id=1 /*"), ;
        InlineData("id = 1 .OR."), InlineData("(id = 1"), InlineData("id = 1 = 2"), ;
        InlineData(".NOT."), InlineData(".NOT. .OR. .F."), InlineData(".XOR. .T."), InlineData(".T. .XOR."), ;
        InlineData(".T"), InlineData(".Y. .N."), InlineData("id=1.XOR.id=2"), ;
        InlineData("id = &variable"), InlineData("id = (SELECT id FROM t)"), InlineData("id BETWEEN 1 AND 2")];
    PUBLIC METHOD Unsupported(source AS STRING) AS VOID
        Check.Null(Parse(source))
        RETURN

    [Fact];
    PUBLIC METHOD DepthLimits() AS VOID
        Check.False(ExpressionParser.TryParse(String{c'!', 129} + ".T.", OUT VAR _))
        Check.Null(Parse(String{c'(', 129} + "id = 1" + String{c')', 129}))
        Check.Null(Parse("id = " + String{c'+', 130} + "1"))
        Check.Null(Parse(String.Join("", System.Linq.Enumerable.Repeat(".NOT.", 129)) + ".T."))
        Check.Null(Parse(String.Join(".XOR.", System.Linq.Enumerable.Repeat(".F.", 514))))
        RETURN

    PRIVATE STATIC METHOD Candidates(expression AS SqlExpressionContext) AS RecordBitmap
        VAR optimizer := TYPEOF(SQLParser):Assembly:GetType("XSharp.Data.Query.XBasePredicateOptimizer", TRUE)
        VAR probe := optimizer:GetMethod("TryGetCandidates", BindingFlags.Static | BindingFlags.NonPublic)
        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        VAR args := <OBJECT>{rdd, expression, NULL}
        VAR rec := rdd:RecNo
        VAR wasBof := rdd:BoF
        VAR wasEof := rdd:EoF
        VAR wasFound := rdd:Found
        VAR area := (XSharp.RDD.Workarea)rdd
        VAR wasTop := area:Top
        VAR wasBottom := area:Bottom
        VAR deleted := SetDeleted()
        VAR focus := OrdName()
        VAR tally := RuntimeState.Tally
        VAR previous := RuntimeState.MacroCompiler
        VAR counter := PredicateMacroCompiler{}
        LOCAL success AS LOGIC
        TRY
            RuntimeState.MacroCompiler := counter
            success := (LOGIC)probe:Invoke(NULL, args)
        FINALLY
            RuntimeState.MacroCompiler := previous
        END TRY
        Check.Equal(0, counter:Calls)
        Check.Same(rdd, RuntimeState.DataSession:CurrentWorkarea)
        Check.Equal(rec, rdd:RecNo)
        Check.Equal(wasBof, rdd:BoF)
        Check.Equal(wasEof, rdd:EoF)
        Check.Equal(wasFound, rdd:Found)
        Check.Equal(wasTop, area:Top)
        Check.Equal(wasBottom, area:Bottom)
        Check.Equal(deleted, SetDeleted())
        Check.Equal(focus, OrdName())
        Check.Equal(tally, RuntimeState.Tally)
        VAR bitmap := args[3] ASTYPE RecordBitmap
        Check.Equal(success, bitmap != NULL)
        RETURN bitmap

    PRIVATE STATIC METHOD Verify(source AS STRING, block AS CODEBLOCK) AS VOID
        VAR expression := Parse(source)
        Check.NotNull(expression)
        VAR original := expression:ToString()
        VAR rows := Candidates(expression)
        Check.True(rows != NULL, source)
        Check.Equal((INT)RecCount(), rows:Length)
        VAR count := 0
        DbGoTop()
        DO WHILE !Eof()
            VAR included := rows:GetMatchState((INT)RecNo()) == RecordBitmap.RecordMatchState.Match
            Check.True((LOGIC)Eval(block) == included, source + " record " + RecNo():ToString())
            IF included
                count++
            ENDIF
            DbSkip()
        ENDDO
        Check.Equal(count, rows:CountMatches())
        Check.Equal(count, Candidates(expression):CountMatches())
        Check.Equal(original, expression:ToString())
        RETURN

    PRIVATE STATIC METHOD Planned(expression AS SqlExpressionContext, exact AS LOGIC, ;
        values := NULL AS IReadOnlyDictionary<STRING, OBJECT>) AS RecordBitmap
        VAR optimizer := TYPEOF(SQLParser):Assembly:GetType("XSharp.Data.Query.XBasePredicateOptimizer", TRUE)
        VAR plan := optimizer:GetMethod("Plan", BindingFlags.Static | BindingFlags.NonPublic)
        VAR result := plan:Invoke(NULL, <OBJECT>{RuntimeState.DataSession:CurrentWorkarea, expression, values})
        VAR flags := BindingFlags.Instance | BindingFlags.NonPublic
        Check.Equal(exact, (LOGIC)result:GetType():GetField("Exact", flags):GetValue(result))
        RETURN result:GetType():GetField("Bitmap", flags):GetValue(result) ASTYPE RecordBitmap

    PRIVATE STATIC METHOD VerifyBounds() AS VOID
        PRIVATE cutoff := 5
        VAR expression := Parse("id = m.cutoff")
        VAR count := Candidates(Parse("id = 5")):CountMatches()
        Check.Equal(count, Planned(expression, TRUE):CountMatches())
        Verify("m->cutoff = id", {|| 5 = FIELD->id})
        Verify("id >= MEMVAR->cutoff AND id <= _MEMVAR->cutoff", {|| FIELD->id = 5})
        cutoff := 999
        Check.Equal(0, Planned(expression, TRUE):CountMatches())
        cutoff := "5"
        Check.Null(Candidates(expression))
        Check.Null(Candidates(Parse("id = m.absent")))
        Check.Null(Candidates(Parse("id = cutoff")))
        VAR values := Dictionary<STRING, OBJECT>{StringComparer.OrdinalIgnoreCase}
        values["limit"] := 5
        values["other"] := 5
        VAR supplied := Parse("Limit == id")
        Check.Equal(count, Planned(supplied, TRUE, values):CountMatches())
        Check.Null(Planned(Parse("other = id"), FALSE, values))
        values["limit"] := 999
        Check.Equal(0, Planned(supplied, TRUE, values):CountMatches())
        values["limit"] := NULL
        Check.Null(Planned(supplied, FALSE, values))
        RETURN

    PRIVATE STATIC METHOD VerifyFieldNames(path AS STRING, driver AS STRING, kind AS STRING, width AS INT) AS VOID
        PRIVATE id := 999
        Check.Equal(999, (INT)MemVarGet("id"))
        Verify("Id = 5", {|| __VarGet("id") = 5})
        Verify("5 == (ItEmS . Id)", {|| 5 == items->id})
        Verify("(-7) < (@@id) .AND. @@items.@@id <= 9", {|| -7 < FIELD->id .AND. FIELD->id <= 9})
        Verify("id=1.OR.FIELD->id=3.OR.items.id=1", {|| FIELD->id = 1 .OR. FIELD->id = 3})
        Verify(".NOT. (id=5 .XOR. items.other=1)", {|| .NOT. (FIELD->id = 5 .XOR. FIELD->other = 1)})

        VAR rdd := RuntimeState.DataSession:CurrentWorkarea
        VAR alternate := Parse("items.alternate_name = 1")
        Check.Null(Candidates(alternate))
        TRY
            rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, "alternate_name")
            Check.Equal(Candidates(Parse("id = 1")):CountMatches(), Candidates(alternate):CountMatches())
            Verify("alternate_name > -7 AND id <= 9", {|| FIELD->id > -7 .AND. FIELD->id <= 9})
            rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, "and")
            Check.Null(Candidates(alternate))
            Verify("items.@@and = 5", {|| FIELD->id = 5})
            rdd:FieldInfo(2, DbFieldInfo.DBS_ALIAS, "alternate_name")
            Check.Equal(Candidates(Parse("other = 1")):CountMatches(), Candidates(alternate):CountMatches())
        FINALLY
            rdd:FieldInfo(1, DbFieldInfo.DBS_ALIAS, String.Empty)
            rdd:FieldInfo(2, DbFieldInfo.DBS_ALIAS, String.Empty)
        END TRY

        // Rebind the same syntax in another area, even when its alias is a memory qualifier.
        VAR bare := Parse("id = 1")
        VAR dotted := Parse("items.id = 1")
        VAR count := Candidates(bare):CountMatches()
        Check.Equal(count, Candidates(dotted):CountMatches())
        VAR previous := Select()
        VAR second := System.IO.Path.ChangeExtension(path, "second.dbf")
        Check.True(DbCreate(second, {{"id", kind, width, 0}}, driver, TRUE, "MEMV"))
        TRY
            FOR VAR i := 1 TO 1024
                DbAppend()
                FieldPut(1, i)
            NEXT
            Check.True(OrdCreate(second + ".cdx", "byid", "id", {|| FieldGet(1)}, FALSE))
            OrdSetFocus(0)
            Check.Equal(1, Candidates(bare):CountMatches())
            Check.Null(Candidates(dotted))
            Check.Null(Candidates(Parse("items->id = 1")))
            Check.Null(Candidates(Parse("memv->id = 1")))
            Check.Null(Candidates(Parse("@@MEMV.id = 1")))
            VAR child := Select()
            DbSelectArea(previous)
            TRY
                Check.True(DbSetRelation("MEMV", {|| RecNo()}, "RecNo()"))
                Check.True(DbEval({|| EvalActive()}, {|| items->id = 5}))
                Check.Equal(11, RuntimeState.Tally)
            FINALLY
                DbClearRelation()
                DbSelectArea(child)
            END TRY
        FINALLY
            DbCloseArea()
            DbSelectArea(previous)
        END TRY
        Check.Equal(count, Candidates(bare):CountMatches())
        Check.Equal(count, Candidates(dotted):CountMatches())
        RETURN

    // Move away, change a future key and return with the original record cold.
    PRIVATE STATIC METHOD ChangeFutureKey() AS LOGIC
        IF RecNo() == 55
            DbGoTo(60)
            FieldPut(1, 5)
            DbGoTo(55)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD EvalActive() AS LOGIC
        VAR field := TYPEOF(XSharp.RDD.Workarea):GetField("ActiveEval", BindingFlags.Instance | BindingFlags.NonPublic)
        RETURN field:GetValue(RuntimeState.DataSession:CurrentWorkarea) != NULL

    PRIVATE STATIC METHOD AppendMatch() AS LOGIC
        IF RecNo() == 55
            DbAppend()
            FieldPut(1, 5)
            DbGoTo(55)
        ENDIF
        RETURN TRUE

    PRIVATE STATIC METHOD VerifyDbEvalChanges(predicate AS CODEBLOCK) AS VOID
        VAR activeCount := 0
        Check.True(DbEval({|| activeCount += IIF(EvalActive(), 1, 0), FieldPut(1, 222)}, predicate))
        Check.Equal(10, RuntimeState.Tally)
        Check.Equal(10, activeCount)
        Check.False(EvalActive())
        Check.True(DbEval({|| FieldPut(1, 5)}, {|| items->id = 222}))
        Check.Equal(10, RuntimeState.Tally)
        Check.True(DbEval({|| ChangeFutureKey()}, predicate))
        Check.Equal(11, RuntimeState.Tally)
        DbGoTo(60)
        FieldPut(1, 10)
        DbGoTop()
        Check.True(DbEval({|| TRUE}, predicate, {|| ChangeFutureKey()}))
        Check.Equal(11, RuntimeState.Tally)
        DbGoTo(60)
        FieldPut(1, 10)
        DbGoTop()

        // A nested evaluation moves the cursor. The outer skip starts there.
        Check.True(DbEval({|| IIF(RecNo() == 55, DbEval({|| TRUE}, NIL, NIL, NIL, 250), TRUE)}, predicate))
        Check.Equal(9, RuntimeState.Tally)
        Check.True(Eof())
        DbGoTo(55)
        DbDelete()
        DbGoTop()
        SetDeleted(TRUE)
        Check.True(DbEval({|| TRUE}, predicate))
        Check.Equal(9, RuntimeState.Tally)
        SetDeleted(FALSE)
        DbGoTo(55)
        DbRecall()
        DbGoTop()
        RETURN

    PRIVATE STATIC METHOD VerifyDbEvalNames() AS VOID
        VAR id := 5
        VAR items := PredicateItem{}
        VAR bare := MCompile("id = 5")
        RuntimeState.XBaseOptimizeImplicitFields := FALSE
        // Both captured names collide with the active schema. Every row must match.
        FOREACH VAR condition IN <CODEBLOCK>{{|| id = 5}, {|| items.id = 5}}
            Check.True(DbEval({|| TRUE}, condition, NIL, NIL, NIL, FALSE, TRUE))
            VAR expected := RuntimeState.Tally
            Check.Equal(1024, expected)
            Check.True(DbEval({|| !EvalActive()}, condition))
            Check.Equal(expected, RuntimeState.Tally)
        NEXT
        Check.True(DbEval({|| !EvalActive()}, bare))
        Check.Equal(10, RuntimeState.Tally)
        Check.True(DbEval({|| EvalActive()}, {|| FIELD->id = 5 .AND. id = 5}))
        Check.Equal(10, RuntimeState.Tally)
        Check.True(DbEval({|| !EvalActive()}, {|| id = 5 .AND. FIELD->id = 5}))
        Check.Equal(10, RuntimeState.Tally)

        Check.True(DbSetFilter(bare, "id = 5"))
        TRY
            Check.True(DbEval({|| !EvalActive()}, {|| FIELD->id = 5}))
            Check.Equal(10, RuntimeState.Tally)
            RuntimeState.XBaseOptimizeImplicitFields := TRUE
            Check.True(DbEval({|| EvalActive()}))
            Check.Equal(10, RuntimeState.Tally)
        FINALLY
            DbClearFilter()
        END TRY

        VAR optimized := 0
        Check.True(DbEval({|| optimized += IIF(EvalActive(), 1, 0), RuntimeState.XBaseOptimizeImplicitFields := FALSE, TRUE}, bare))
        Check.Equal(1, optimized)
        Check.Equal(10, RuntimeState.Tally)
        Check.True(Eof())
        RuntimeState.XBaseOptimizeImplicitFields := TRUE
        RETURN

    PRIVATE STATIC METHOD VerifyDbEval() AS VOID
        VAR counter := TYPEOF(RecordBitmap):Assembly:GetType("XSharp.Data.Query.QueryOptimizerDiagnostics", TRUE):GetField( ;
            "IndexEqualitySeeks", BindingFlags.Static | BindingFlags.NonPublic)
        LOCAL predicate := {|| items->id = 5} AS CODEBLOCK
        FOREACH VAR condition IN <CODEBLOCK>{predicate, MCompile("id = 5"), MCompile("{|| FIELD->id = 5}")}
            VAR before := (INT)counter:GetValue(NULL)
            VAR total := 0
            Check.True(DbEval({|| total += (INT)RecNo()}, condition))
            Check.Equal(5095, total)
            Check.Equal(10, RuntimeState.Tally)
            Check.True(Eof())
            Check.True((INT)counter:GetValue(NULL) > before, condition:ToString())
        NEXT

        VAR prior := (INT)counter:GetValue(NULL)
        Check.True(DbEval({|| TRUE}, {|| items->id = 5 .AND. FieldGet(1) > 0}))
        Check.Equal(10, RuntimeState.Tally)
        Check.True((INT)counter:GetValue(NULL) > prior)
        prior := (INT)counter:GetValue(NULL)
        Check.True(DbEval({|| TRUE}, {|| FieldGet(1) > 0 .AND. items->id = 5}))
        Check.Equal(10, RuntimeState.Tally)
        Check.True(DbEval({|| TRUE}, {|| items->id = 5 .OR. FieldGet(1) = 6}))
        Check.Equal(20, RuntimeState.Tally)
        Check.Equal(prior, (INT)counter:GetValue(NULL))
        Check.True(DbEval({|| TRUE}, {|| items->id = 5 .AND. ChangeFutureKey() .AND. RecNo() = 60}))
        Check.Equal(1, RuntimeState.Tally)
        DbGoTo(60)
        FieldPut(1, 10)
        DbGoTop()

        VAR area := RuntimeState.DataSession:CurrentWorkarea
        VAR info := XSharp.RDD.Support.DbEvalInfo{}
        info:ScopeInfo:ForExpression := "id = 5"
        VAR compiled := (INT)counter:GetValue(NULL)
        Check.True(area:DbEval(info))
        Check.Equal(10, RuntimeState.Tally)
        Check.True((INT)counter:GetValue(NULL) > compiled)

        VAR seeks := (INT)counter:GetValue(NULL)
        RuntimeState.Optimize := FALSE
        Check.True(DbEval({|| TRUE}, predicate))
        Check.Equal(10, RuntimeState.Tally)
        RuntimeState.Optimize := TRUE
        Check.True(DbEval({|| TRUE}, XSharp._Codeblock{{|| TRUE}, "id = 5", FALSE, FALSE}))
        Check.Equal(1024, RuntimeState.Tally)
        Check.True(DbEval({|| TRUE}, predicate, NIL, NIL, NIL, FALSE, TRUE))
        Check.Equal(10, RuntimeState.Tally)
        Check.True(DbEval({|| TRUE}, {|| FieldGet(1) = 5}))
        Check.Equal(10, RuntimeState.Tally)
        Check.True(DbEval({|| TRUE}, predicate, NIL, NIL, 55))
        Check.Equal(1, RuntimeState.Tally)
        Check.Equal(55, (INT)RecNo())
        Check.Equal(seeks, (INT)counter:GetValue(NULL))

        DbGoTo(51)
        Check.True(DbEval({|| TRUE}, predicate, NIL, 8))
        Check.Equal(1, RuntimeState.Tally)
        Check.Equal(58, (INT)RecNo())
        VAR visited := 0
        Check.True(DbEval({|| TRUE}, predicate, {|| ++visited <= 100}))
        Check.Equal(101, visited)
        Check.Equal(1, RuntimeState.Tally)
        Check.Equal(158, (INT)RecNo())
        Check.False(DbEval({|| FALSE}, predicate, NIL, NIL, NIL, TRUE))
        Check.Equal(1, RuntimeState.Tally)
        Check.Equal(257, (INT)RecNo())

        OrdSetFocus("byid")
        FOREACH VAR reverse IN <LOGIC>{TRUE, FALSE}
            OrdDescend("byid",, reverse)
            VAR sequence := List<INT>{}
            Check.True(DbEval({|| sequence:Add((INT)RecNo()), TRUE}, predicate))
            Check.Equal(10, RuntimeState.Tally)
            Check.True(Eof())
            FOR VAR i := 0 TO 9
                Check.Equal(55 + IIF(reverse, 9 - i, i) * 101, sequence[i])
            NEXT
            DbGoTo(257)
            Check.True(DbEval({|| TRUE}, predicate, NIL, NIL, NIL, TRUE))
            Check.Equal(IIF(reverse, 3, 8), RuntimeState.Tally)
        NEXT
        OrdSetFocus(0)
        Check.True(DbEval({|| FALSE}, {|| FIELD->id = 987}))
        Check.Equal(0, RuntimeState.Tally)
        Check.True(Eof())
        VAR threshold := 5
        VAR probes := (INT)counter:GetValue(NULL)
        Check.True(DbEval({|| threshold := 6}, {|| items->id = threshold}))
        Check.Equal(11, RuntimeState.Tally)
        Check.True((INT)counter:GetValue(NULL) > probes)
        PRIVATE cutoff := 5
        probes := (INT)counter:GetValue(NULL)
        Check.True(DbEval({|| MemVarPut("cutoff", 6)}, MCompile("id = M->cutoff")))
        Check.Equal(11, RuntimeState.Tally)
        Check.True((INT)counter:GetValue(NULL) > probes)
        Check.True(DbSetFilter(predicate, "id = 6"))
        TRY
            Check.True(DbEval({|| EvalActive()}))
            Check.Equal(10, RuntimeState.Tally)
            Check.True(DbEval({|| TRUE}, {|| items->id = 6}))
            Check.Equal(0, RuntimeState.Tally)
            Check.Equal("id = 6", DbFilter())
        FINALLY
            DbClearFilter()
        END TRY
        Check.True(DbSetFilter({|| FieldGet(1) = 5}, "id = 6"))
        TRY
            Check.True(DbEval({|| !EvalActive()}, predicate))
            Check.Equal(10, RuntimeState.Tally)
        FINALLY
            DbClearFilter()
        END TRY
        VerifyDbEvalChanges(predicate)
        RETURN

    PRIVATE STATIC METHOD VerifyCharacterTags() AS VOID
        VAR enabled := RuntimeState.SqlOptimizeExpressionIndexes
        VAR trusted := RuntimeState.SqlTrustExpressionIndexes
        TRY
            RuntimeState.SqlOptimizeExpressionIndexes := TRUE
            RuntimeState.SqlTrustExpressionIndexes := FALSE
            Check.True(DbCreateOrder("composed",, "UPPER(LEFT(label,2)) + DTOS(dayval)"))
            Check.True(DbCreateOrder("suffix",, "RIGHT(PADR(label,3),2) + 'x'"))
            Check.True(DbCreateOrder("udf",, "XBaseTagUdf(label)"))
            OrdSetFocus(0)
            Verify("UPPER(LEFT(label,2)) + DTOS(dayval) == 'AB20240228'", ;
                {|| Upper(Left((STRING)FieldGet(3), 2)) + DToS((DATE)FieldGet(5)) == "AB20240228"})
            Verify("RIGHT(PADR(label,3),2) + 'x' == 'B x'", {|| Right(PadR(FieldGet(3), 3), 2) + "x" == "B x"})
            Check.Null(Candidates(Parse("RIGHT(PADR(label,3),2) + 'X' == 'B X'")))
            VAR udf := Parse("XBaseTagUdf(label) == 'AB        '")
            Check.Null(Candidates(udf))
            Check.True(DbEval({|| !EvalActive()}, {|| XBaseTagUdf(items->label) == "AB        "}))
            Check.Equal(256, RuntimeState.Tally)
            RuntimeState.SqlTrustExpressionIndexes := TRUE
            OrdSetFocus("udf")
            Check.True(DbEval({|| EvalActive()}, {|| items->id = 5}))
            Check.Equal(11, RuntimeState.Tally)
            OrdSetFocus(0)
            Verify("XBaseTagUdf(label) == 'AB        '", {|| XBaseTagUdf((STRING)FieldGet(3)) == "AB        "})
            Check.True(DbEval({|| EvalActive()}, {|| XBaseTagUdf(items->label) == "AB        "}))
            Check.Equal(256, RuntimeState.Tally)
            RuntimeState.SqlOptimizeExpressionIndexes := FALSE
            Check.Null(Candidates(udf))
        FINALLY
            RuntimeState.SqlTrustExpressionIndexes := trusted
            RuntimeState.SqlOptimizeExpressionIndexes := enabled
        END TRY
        RETURN

    PRIVATE STATIC METHOD VerifyImplicitFields() AS VOID
        // Rebind the same syntax without changing the parsed names or the active product tag.
        FOREACH VAR source IN <STRING>{"id = 5", "5 = items.id", "@@items.@@id = 5", "active", "!items.active", ;
                "UPPER(label) == 'AB        '", "UPPER(LEFT(items.label,2)) + DTOS(FIELD->dayval) == 'AB20240228'", ;
                "id * items->other > 100", "100 < FIELD->id * items.other", "items->id = 5 OR other = 1"}
            VAR expression := Parse(source)
            Check.NotNull(expression)
            FOREACH VAR enabled IN <LOGIC>{FALSE, TRUE, FALSE}
                RuntimeState.XBaseOptimizeImplicitFields := enabled
                Check.True(enabled == (Candidates(expression) != NULL), source)
            NEXT
        NEXT
        PRIVATE cutoff := 5
        FOREACH VAR source IN <STRING>{"items->id = 5", "FIELD->id = m.cutoff", "_FIELD->active", ;
                "UPPER(items->label) == 'AB        '", "FIELD->id * items->other > 100"}
            Check.True(Candidates(Parse(source)) != NULL, source)
        NEXT
        Check.Null(Candidates(Parse(".F. AND id = 5")))
        Check.Null(Candidates(Parse("items->id = 5 AND items.other = 1")))
        RETURN

    PRIVATE STATIC METHOD VerifyProductOrder() AS VOID
        LOCAL predicate := {|| items->id * items->other > 100} AS CODEBLOCK
        FOREACH VAR reverse IN <LOGIC>{FALSE, TRUE}
            OrdDescend("product",, reverse)
            FOREACH VAR start IN <INT>{0, 95, 96}
                VAR expected := List<INT>{}
                VAR actual := List<INT>{}
                DbGoTo(start)
                Check.True(DbEval({|| expected:Add((INT)RecNo()), TRUE}, predicate, NIL, NIL, NIL, start != 0, TRUE))
                DbGoTo(start)
                Check.True(DbEval({|| actual:Add((INT)RecNo()), EvalActive()}, predicate, NIL, NIL, NIL, start != 0))
                Check.Equal(expected:Count, RuntimeState.Tally)
                Check.Equal(expected:Count, actual:Count)
                FOR VAR i := 0 TO expected:Count - 1
                    Check.Equal(expected[i], actual[i])
                NEXT
                Check.True(Eof())
            NEXT
        NEXT
        OrdDescend("product",, FALSE)
        Check.True(DbEval({|| EvalActive()}, {|| items->id = 5}))
        Check.Equal(11, RuntimeState.Tally)
        VAR cutoff := 100
        Check.True(DbEval({|| cutoff := 200}, {|| items->id * items->other > cutoff}))
        Check.Equal(1, RuntimeState.Tally)
        VAR before := 0
        Check.True(DbEval({|| before += 1}, predicate))
        Check.True(before > 1)
        VAR active := 0
        Check.True(DbEval({|| active += IIF(EvalActive(), 1, 0), FieldPut(2, 0)}, predicate))
        Check.Equal(before, active)
        OrdSetFocus(0)
        Check.True(DbEval({|| FieldPut(2, 3)}, {|| RecNo() % 4 == 3 .AND. items->id > 33}))
        RETURN

    PRIVATE STATIC METHOD VerifyExpressionTags(path AS STRING) AS VOID
        VAR enabled := RuntimeState.SqlOptimizeExpressionIndexes
        VAR delta := RuntimeState.FloatDelta
        TRY
            RuntimeState.SqlOptimizeExpressionIndexes := TRUE
            Check.True(OrdCreate(path + ".cdx", "product", "id * other", {|| FieldGet(1) * FieldGet(2)}, FALSE))
            VerifyImplicitFields()
            VerifyProductOrder()
            RuntimeState.XBaseOptimizeImplicitFields := TRUE
            Check.True(OrdCreate(path + ".cdx", "total", "qty * id", {|| FieldGet(4) * FieldGet(1)}, FALSE))
            Check.True(OrdCreate(path + ".cdx", "nested", "(id + 1) * other", {|| (FieldGet(1) + 1) * FieldGet(2)}, FALSE))
            OrdSetFocus(0)
            VAR expr := Parse("id * other > 100")
            RuntimeState.SqlOptimizeExpressionIndexes := FALSE
            Check.Null(Candidates(expr))
            RuntimeState.SqlOptimizeExpressionIndexes := TRUE
            Check.NotNull(Planned(expr, FALSE))
            Verify("id * other > 100", {|| items->id * items->other > 100})
            Verify("100 < ((items.id * FIELD->other))", {|| 100 < items->id * items->other})
            Verify("(id + 1) * other = 6", {|| (items->id + 1) * items->other = 6})
            Verify("qty * id >= 11.4", {|| items->qty * items->id >= 11.4})
            Verify("-12.25 > qty * id", {|| -12.25 > items->qty * items->id})
            OrdDescend("product",, TRUE)
            OrdSetFocus(0)
            Verify("id * other >= 90 AND id * other < 100", {|| items->id * items->other >= 90 .AND. items->id * items->other < 100})
            FOREACH VAR source IN <STRING>{"other * id > 100", "id * other = 0", "id * other > -0.00", ;
                    "id * other > 9007199254740992.0", "id * other <> 1", "NOT (id * other >= 1)", ;
                    "id * other = 1 XOR id = 2", "id / other > 1", "otherarea.id * other > 1"}
                Check.Null(Candidates(Parse(source)))
            NEXT
            RuntimeState.FloatDelta := 0.1
            Check.Null(Candidates(expr))
        FINALLY
            RuntimeState.FloatDelta := delta
            RuntimeState.SqlOptimizeExpressionIndexes := enabled
        END TRY
        RETURN

    PUBLIC STATIC METHOD CheckDriver(path AS STRING, driver AS STRING) AS VOID
        VAR previous := RuntimeState.Optimize
        VAR implicitFields := RuntimeState.XBaseOptimizeImplicitFields
        VAR previousDelta := RuntimeState.FloatDelta
        VAR collation := SetCollation()
        VAR deletedSetting := SetDeleted(FALSE)
        TRY
            RuntimeState.Optimize := TRUE
            RuntimeState.XBaseOptimizeImplicitFields := TRUE
            RuntimeState.FloatDelta := 0
            VAR kind := IIF(driver == "DBFVFP", "I", "N")
            VAR width := IIF(driver == "DBFVFP", 4, 9)
            Check.True(DbCreate(path, {{"id", kind, width, 0}, {"other", kind, width, 0}, {"label", "C", 10, 0}, ;
                {"qty", "N", 12, 2}, {"dayval", "D", 8, 0}, {"active", "L", 1, 0}}, driver, TRUE, "items"))
            FOR VAR i := 1 TO 1024
                DbAppend()
                FieldPut(1, (i % 101) - 50)
                FieldPut(2, i % 4)
                FieldPut(3, IIF(i % 4 == 0, "A", IIF(i % 4 == 1, "AB", IIF(i % 4 == 2, "ab", "B"))))
                FieldPut(6, i % 4 == 1)
                FieldPut(4, IIF(i % 2 == 0, 1.14, -1.36))
                FieldPut(5, DATE{2024, 2, 27} + i % 4)
            NEXT
            DbGoTop()
            VAR expression := Parse("items->id = 5")
            Check.Null(Candidates(expression))
            Check.Null(Candidates(Parse("id = 5")))
            Check.Null(Candidates(Parse("items.id = 5")))
            IF driver == "DBF" .OR. driver == "DBFNTX"
                Check.Null(Candidates(Parse(".T.")))
                RETURN
            ENDIF
            // These folds need no tags. Unsafe field bindings must still decline.
            Verify(".F. .AND. id = 5", {|| .F. .AND. FIELD->id = 5})
            Verify(".T..AND..NOT..N.", {|| .T. .AND. .NOT. .N.})
            Verify(".y. .XOR. .T.", {|| .Y. .XOR. .T.})
            Verify("items->id = 5 .AND. .F.", {|| items->id = 5 .AND. .F.})
            Verify(".T. .OR. items->id = 5", {|| .T. .OR. items->id = 5})
            Check.True(OrdCreate(path + ".cdx", "byid", "id", {|| FieldGet(1)}, FALSE))
            Check.NotNull(Candidates(expression))
            OrdScope(0, 7)
            Check.Null(Candidates(expression))
            OrdSetFocus(0)
            Check.Null(Candidates(expression))
            OrdSetFocus("byid")
            OrdScope(0, NIL)
            OrdSetFocus(0)
            VerifyDbEvalNames()
            VerifyDbEval()
            RuntimeState.Optimize := FALSE
            Check.Null(Candidates(expression))
            Check.Null(Candidates(Parse(".T.")))
            RuntimeState.Optimize := TRUE
            IF driver == "DBFCDX"
                RuntimeState.FloatDelta := 0.1
                Check.Null(Candidates(expression))
                RuntimeState.FloatDelta := 0
                Check.Null(Candidates(Parse("items->id = 0")))
                Check.Null(Candidates(Parse("items->id >= (-0)")))
                Check.Null(Candidates(Parse(".NOT. items->id = 0")))
            ENDIF
            VAR physical := Candidates(expression):CountMatches()
            DbGoTo(55)
            DbDelete()
            Check.Null(Candidates(expression))
            DbGoTo(1)
            DbDelete()
            DbGoTop()
            SetDeleted(TRUE)
            DbGoTop()
            DbSkip(-1)
            Check.True(Bof())
            Check.Equal(physical, Candidates(expression):CountMatches())
            DbGoBottom()
            DbSkip()
            Check.True(Eof())
            Check.Equal(physical, Candidates(expression):CountMatches())
            SetDeleted(FALSE)
            DbGoTo(55)
            DbRecall()
            DbGoTo(1)
            DbRecall()
            DbGoTop()
            Check.True(DbSetFilter({|| FALSE}, "items->id = 5"))
            Check.Null(Candidates(expression))
            Check.Equal("items->id = 5", DbFilter())
            DbClearFilter()
            FOREACH VAR source IN <STRING>{"missing = 5", "m->id = 5", "otherarea->id = 5", "items->missing = 5", ;
                    "m.id = 5", "memvar->id = 5", "_memvar.id = 5", "FIELD.id = 5", "_FIELD.id = 5", ;
                    "items.missing = 5", "label = 1", "other = 3", ".T. OR items.missing = 5", ;
                    "id", ".NULL.", "items->id = .T.", "items->id = 2147483648", "items->id=1.5.AND..T.", ;
                    "items->id = 0x", "items->id = 0b", "items->id = 0x0F", "items->id = 0b101", ;
                    "items->id = 0xU", "items->id = 0bU", "items->id = 0x1L", "items->id = 0b1U", ;
                    "items->id = 1.5", "items->id = SomeCall()", "items->id + 1 = 2", "otherarea.id = 5", ;
                    "other != 5", "id != missing", "id <> SomeCall()", "'x' $ items->label", ;
                    ".F. .AND. SomeCall()", ".T. OR missing != 5", "SomeCall() XOR .T.", ;
                    "items->label = 1", "items->other = 3", "items->id = 5 .OR. items->other = 3", ;
                    ".F. .AND. missing = 5", "items->missing = 5 .OR. .T.", ".T. .OR. items->label = 1", ;
                    ".NOT. (items->id = 5 .AND. items->other = 1)", "items->id = 5 .XOR. items->other = 1"}
                VAR unsupported := Parse(source)
                Check.NotNull(unsupported)
                Check.Null(Candidates(unsupported))
            NEXT
            VerifyBounds()
            Verify("items.id != 5", {|| FIELD->id != 5})
            Verify("5 # id", {|| 5 # FIELD->id})
            Verify(".NOT. id <> 5", {|| FIELD->id = 5})
            Verify("id >= -2147483648", {|| FIELD->id >= Int32.MinValue})
            Check.Null(Candidates(Parse("id = -2147483649")))
            VAR expected := Candidates(expression):CountMatches()
            Check.Equal(expected, Planned(Parse("id=5 AND other=1"), FALSE):CountMatches())
            Check.Equal(expected, Planned(Parse("other=1 AND id=5"), FALSE):CountMatches())
            Check.Equal(expected, Planned(Parse("(id=5 AND other=1) OR id=5"), FALSE):CountMatches())
            Check.Null(Candidates(Parse("id=5 AND SomeCall()")))
            Check.Null(Candidates(Parse("id=5 AND missing=1")))
            Check.Null(Candidates(Parse("(id=5 AND other=1) XOR id=1")))
            VAR many := System.Text.StringBuilder{"items->id = 1"}
            FOR VAR n := 2 TO 65
                many:Append(" .OR. items->id = "):Append(n)
            NEXT
            VAR longList := Parse(many:ToString())
            Check.NotNull(longList)
            Check.Null(Candidates(longList))
            Check.Null(Candidates(Parse(".NOT. (" + many:ToString() + ")")))
            Check.Null(Candidates(Parse(many:ToString():Replace(".OR.", ".XOR."))))
            // Exercise the unused bits in the last bitmap word.
            DbAppend()
            FieldPut(1, 5)
            FieldPut(2, 1)
            // Legacy logical fields can hold any of the four true bytes.
            VAR area := RuntimeState.DataSession:CurrentWorkarea
            FOREACH VAR key IN <STRING>{"Y", "t", "y"}
                DbGoTo(2 + "Yty":IndexOf(key, StringComparison.Ordinal))
                VAR record := area:GetRec()
                System.Array.Copy(System.Text.Encoding.ASCII:GetBytes(key), 0, record, area:GetField(6):Offset, 1)
                Check.True(area:PutRec(record))
            NEXT
            Check.True(OrdCreate(path + ".cdx", "byother", "other", {|| FieldGet(2)}, FALSE))
            Check.True(OrdCreate(path + ".cdx", "byqty", "qty", {|| FieldGet(4)}, FALSE))
            Check.True(OrdCreate(path + ".cdx", "byday", "dayval", {|| FieldGet(5)}, FALSE))
            Check.True(OrdCreate(path + ".cdx", "byactive", "active", {|| FieldGet(6)}, FALSE))
            SetCollation("UNICODE")
            Check.True(OrdCreate(path + ".cdx", "bylabel", "label", {|| FieldGet(3)}, FALSE))
            VAR priorExact := SetExact(FALSE)
            TRY
                Check.Null(Candidates(Parse("label = 'A'")))
                Check.Null(Candidates(Parse("label <> 'a'")))
                Verify("label == 'AB        '", {|| FIELD->label == "AB        "})
            FINALLY
                SetExact(priorExact)
            END TRY
            Check.True(OrdDestroy("bylabel"))
            SetCollation("ORDINAL")
            Check.True(OrdCreate(path + ".cdx", "bylabel", "label", {|| FieldGet(3)}, FALSE))
            Check.True(DbSeek("AB        "))
            Check.NotNull(Candidates(Parse("active")))
            Check.NotNull(Candidates(Parse("dayval = {^2024-02-29}")))
            Check.NotNull(Candidates(Parse("items.id >= 5 AND items.id < 8")))
            OrdScope(1, "B")
            Check.Null(Candidates(expression))
            OrdScope(1, NIL)
            OrdSetFocus(0)
            Verify("active", {|| FIELD->active})
            OrdDescend("byactive",, TRUE)
            OrdSetFocus(0)
            Verify("active = .T.", {|| FIELD->active})
            Verify("!items.active", {|| !FIELD->active})
            Verify(".F. = active", {|| .F. = FIELD->active})
            Verify("active != .N. AND id = 5", {|| FIELD->active .AND. FIELD->id = 5})
            Verify("active XOR other=1", {|| FIELD->active .XOR. FIELD->other = 1})
            Check.Null(Candidates(Parse("active = 1")))
            Check.Null(Candidates(Parse("active > .F.")))
            Check.Null(Candidates(Parse("label = 'é'")))
            TRY
                FOREACH VAR setting IN <LOGIC>{FALSE, TRUE}
                    SetExact(setting)
                    Verify("label = 'A'", {|| FIELD->label = "A"})
                    Verify("label = 'a'", {|| FIELD->label = "a"})
                    Verify("'A' = label", {|| "A" = FIELD->label})
                    Verify("label == 'A'", {|| FIELD->label == "A"})
                    Verify("label <> 'A'", {|| FIELD->label <> "A"})
                    Verify("label == 'A         '", {|| FIELD->label == "A         "})
                    Verify("label = 'A ' AND active", {|| FIELD->label = "A " .AND. FIELD->active})
                    Verify("label = 'A' OR label = 'B'", {|| FIELD->label = "A" .OR. FIELD->label = "B"})
                NEXT
            FINALLY
                SetExact(priorExact)
            END TRY
            SetCollation(collation)
            Check.Null(Candidates(Parse("qty = -0.00")))
            Check.Null(Candidates(Parse("qty = 9007199254740992.0")))
            Check.Null(Candidates(Parse("qty = {^2024-02-29}")))
            Check.Null(Candidates(Parse("dayval = {^2023-02-29}")))
            Check.Null(Candidates(Parse("dayval = {^2024-02-29 12:00:00}")))
            Check.Null(Candidates(Parse("dayval = 2024")))
            Verify("qty = 1.14", {|| FIELD->qty = 1.14})
            Verify("qty <> -1.36", {|| FIELD->qty <> -1.36})
            Verify("-1.36 <= qty AND qty < 1.14", {|| -1.36 <= FIELD->qty .AND. FIELD->qty < 1.14})
            Verify("qty = 1.145", {|| FIELD->qty = 1.145})
            Verify("dayval = {^2024-02-29}", {|| FIELD->dayval = DATE{2024, 2, 29}})
            Verify("{^2024-02-28} <= dayval AND dayval < {^2024-03-01}", ;
                {|| DATE{2024, 2, 28} <= FIELD->dayval .AND. FIELD->dayval < DATE{2024, 3, 1}})
            Verify("dayval < {^2024-03-01} AND qty = 1.14", ;
                {|| FIELD->dayval < DATE{2024, 3, 1} .AND. FIELD->qty = 1.14})
            SetCollation("ORDINAL")
            Check.True(OrdCreate(path + ".cdx", "byupper", "UPPER(label)", {|| Upper((STRING)FieldGet(3))}, FALSE))
            Check.True(OrdCreate(path + ".cdx", "bylower", "LOWER(label)", {|| Lower((STRING)FieldGet(3))}, FALSE))
            Check.True(OrdCreate(path + ".cdx", "byleft", "LEFT(label,2)", {|| Left((STRING)FieldGet(3), 2)}, FALSE))
            Check.True(OrdCreate(path + ".cdx", "bypad", "PADR(label,3)", {|| PadR(FieldGet(3), 3)}, FALSE))
            Check.True(OrdCreate(path + ".cdx", "bydtos", "DTOS(dayval)", {|| DToS((DATE)FieldGet(5))}, FALSE))
            OrdSetFocus(0)
            Verify("UPPER(label) == 'AB        '", {|| Upper((STRING)FieldGet(3)) == "AB        "})
            Verify("'ab        ' == LOWER(items.label)", {|| Lower((STRING)FieldGet(3)) == "ab        "})
            Verify("LEFT(FIELD->label,2) = 'AB'", {|| Left((STRING)FieldGet(3), 2) = "AB"})
            Verify("PADR(label,3) == 'AB '", {|| PadR(FieldGet(3), 3) == "AB "})
            Verify("DTOS(dayval) == '20240229'", {|| DToS((DATE)FieldGet(5)) == "20240229"})
            Check.Null(Candidates(Parse("UPPER(label) = 'AB'")))
            Check.Null(Candidates(Parse("LEFT(label,3) = 'AB '")))
            Check.Null(Candidates(Parse("NOT (LEFT(label,2) = 'AB')")))
            Check.Null(Candidates(Parse("UPPER(dayval) == '20240229'")))
            Check.True(DbEval({|| EvalActive()}, {|| Upper(items->label) == "AB        "}))
            Check.Equal(512, RuntimeState.Tally)
            VerifyCharacterTags()
            VerifyExpressionTags(path)
            SetCollation(collation)
            VerifyFieldNames(path, driver, kind, width)
            FOREACH VAR descending IN <LOGIC>{FALSE, TRUE}
                OrdDescend("byid",, descending)
                OrdSetFocus(0)
                DbGoTop()
                DbSkip(-1)
                Check.NotNull(Candidates(expression))
                DbGoTo(42)
                Verify("id = 1", {|| FIELD->id = 1})
                Verify("items.id = 1", {|| items->id = 1})
                Verify("_FIELD->id = 1", {|| _FIELD->id = 1})
                Verify("id >= 5 .AND. items.id < 12", {|| FIELD->id >= 5 .AND. items->id < 12})
                Verify("items->id = (+5)", {|| items->id = 5})
                Verify("(-7) < items->id .AND. items->id <= (+9)", {|| -7 < items->id .AND. items->id <= 9})
                Verify("items->id = -5 .OR. (+7) == items->id", {|| items->id = -5 .OR. 7 == items->id})
                Verify("FIELD->id = -5", {|| FIELD->id = -5})
                Verify("items->id == 987", {|| items->id == 987})
                Verify("items->other = 2", {|| items->other = 2})
                Verify("items->id >= 25", {|| items->id >= 25})
                Verify("7 > items->id", {|| 7 > items->id})
                Verify("items->id = 3 .OR. items->id = 7", {|| items->id = 3 .OR. items->id = 7})
                Verify("(-7 <= items->id) .AND. items->id < 9", {|| (-7 <= items->id) .AND. items->id < 9})
                Verify("items->other = 1 .AND. items->id > 3", {|| items->other = 1 .AND. items->id > 3})
                Verify(".F..OR.items->id=5.AND..Y.", {|| .F. .OR. items->id = 5 .AND. .Y.})
                Verify(".T. .AND. items->id=5 .OR. .F.", {|| .T. .AND. items->id = 5 .OR. .F.})
                Verify("items->id=5 .XOR. .T.", {|| items->id = 5 .XOR. .T.})
                Verify(".F. .XOR. items->id=5", {|| .F. .XOR. items->id = 5})
                Verify(".NOT..NOT.items->id=5", {|| .NOT. .NOT. items->id = 5})
                Verify("!items->id=987", {|| !(items->id = 987)})
                Verify("NOT (items->id=5 OR items->other=1)", {|| .NOT.(items->id=5 .OR. items->other=1)})
                Verify("items->id=5 XOR items->other=1", {|| items->id=5 .XOR. items->other=1})
                Verify(".NOT. items->id=987", {|| .NOT. items->id = 987})
                Verify(".NOT.(items->id>=-50)", {|| .NOT. (items->id >= -50)})
                Verify(".NOT.(items->id=3.OR.items->id=5)", {|| .NOT. (items->id = 3 .OR. items->id = 5)})
                Verify(".NOT.(items->id>3 .AND. items->other=1)", {|| .NOT. (items->id > 3 .AND. items->other = 1)})
                Verify("items->id>3 .AND. .NOT. items->other=1", {|| items->id > 3 .AND. .NOT. items->other = 1})
                Verify("items->id=5.OR.items->other=1", {|| items->id = 5 .OR. items->other = 1})
                Verify("items->id<5 .OR. items->id>=5", {|| items->id < 5 .OR. items->id >= 5})
                Verify("items->id=5 .XOR. items->other=1", {|| items->id = 5 .XOR. items->other = 1})
                Verify("items->id=5 .XOR. items->id=5", {|| items->id = 5 .XOR. items->id = 5})
                Verify("items->id=5 .XOR. items->id=3", {|| items->id = 5 .XOR. items->id = 3})
                Verify(".T. .XOR. items->id=5 .XOR. .N.", {|| .T. .XOR. items->id = 5 .XOR. .N.})
                Verify("items->id=5 .OR. items->other=1 .XOR. .NOT.items->id<5 .AND. items->other=2", ;
                    {|| items->id = 5 .OR. items->other = 1 .XOR. .NOT. items->id < 5 .AND. items->other = 2})
            NEXT
            SetDeleted(FALSE)
            Check.True(DbEval({|| AppendMatch()}, {|| items->id = 5}))
            Check.Equal(12, RuntimeState.Tally)
            Check.Equal(1026, (INT)LastRec())
            DbCloseArea()
            Check.True(DbUseArea(TRUE, driver, path, "items", TRUE, FALSE))
            Check.True(OrdListAdd(path + ".cdx"))
            OrdSetFocus(0)
            Check.True(DbEval({|| !EvalActive()}, {|| items->id = 5}))
            Check.Equal(12, RuntimeState.Tally)
            Check.True(FLock())
            TRY
                Check.True(DbEval({|| EvalActive()}, {|| items->id = 5}))
                Check.Equal(12, RuntimeState.Tally)
            FINALLY
                DbUnlock()
            END TRY
        FINALLY
            SetDeleted(deletedSetting)
            SetCollation(collation)
            RuntimeState.FloatDelta := previousDelta
            RuntimeState.XBaseOptimizeImplicitFields := implicitFields
            RuntimeState.Optimize := previous
        END TRY
        RETURN
END CLASS

END NAMESPACE
