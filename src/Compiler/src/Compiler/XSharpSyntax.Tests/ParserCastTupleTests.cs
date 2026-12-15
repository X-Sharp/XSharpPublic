//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Casts, conversions, tuples and discards: every ambiguous cast shape follows the
    /// ANTLR parser's reading, probed with the oracle on scratch files (XSharp.g4 expression #typeCast with IsTypeCastAllowed: after
    /// '(' type-keyword ')' any operand, after any other type only a token that CanFollowCast does not reject). Parenthesized
    /// lists (primary #parenExpression), tuple types (datatype #tupleDatatype), tuple expressions (primary #tupleExpression),
    /// designations (localdecl #varLocalDesignation / #typeLocalDesignation), deconstruction and discards. Every test runs in the
    /// Core and VO dialects and in both parse modes unless it says otherwise.
    /// </summary>
    public class ParserCastTupleTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        private static readonly XSharpParseOptions[] Dialects = { XSharpParseOptions.Default, TestParser.VO };

        private static string Diagnostics(XsSyntaxTree tree)
            => string.Join("; ", tree.GetParseDiagnostics().Select(d => $"{d.Code}@{d.Location.SourceSpan.Start}+{d.Location.SourceSpan.Length}"));

        /// <summary>Parses the source in every dialect and mode (round trip, no diagnostics) and returns the trees.</summary>
        private static List<XsSyntaxTree> ParseAll(string src)
        {
            var trees = new List<XsSyntaxTree>();
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.True(!tree.GetParseDiagnostics().Any(), options.Dialect + " " + mode + " '" + src + "': " + Diagnostics(tree));
                    Assert.Equal(src, tree.Root.ToFullString());
                    trees.Add(tree);
                }
            }
            return trees;
        }

        /// <summary>The source has a diagnostic in every dialect and mode (as ANTLR reports it) and round-trips.</summary>
        private static void AssertError(string src)
        {
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.True(tree.GetParseDiagnostics().Any(), options.Dialect + " " + mode + " '" + src + "': no diagnostic");
                    Assert.Equal(src, tree.Root.ToFullString());
                }
            }
        }

        /// <summary>The single statement of a function body with <paramref name="line"/>; its shape is equal in every dialect and mode.</summary>
        private static StatementSyntax Statement(string line)
        {
            var statements = ParseAll("FUNCTION F() AS USUAL\r\n" + line + "\r\n")
                .Select(t => Assert.IsType<FunctionDeclarationSyntax>(t.Root.Members.Single()).Body.Statements.Single())
                .ToList();
            string ShapeOf(StatementSyntax s) => TreeDump.Shape(s) + " / " + TreeDump.Shape(ExpressionOf(s));
            Assert.All(statements, s => Assert.Equal(ShapeOf(statements[0]), ShapeOf(s)));
            return statements[0];
        }

        /// <summary>The expression of the statement: a declarator's initializer, the value of RETURN, or the expression itself.</summary>
        private static ExpressionSyntax? ExpressionOf(StatementSyntax statement) => statement switch
        {
            LocalDeclarationStatementSyntax l => l.Declarators.Single().Initializer,
            ReturnStatementSyntax r => r.Expression,
            ExpressionStatementSyntax e => e.Expressions.Single(),
            _ => null,
        };

        private static string Shape(string line) => TreeDump.Shape(ExpressionOf(Statement(line)));

        /// <summary>The shapes of the arguments of the invocation that is the statement's expression.</summary>
        private static string Arguments(string line)
            => string.Join(" | ", Assert.IsType<InvocationExpressionSyntax>(ExpressionOf(Statement(line))).Arguments.Select(a => TreeDump.Shape(a)));

        /// <summary>The type of the single declarator of a LOCAL statement.</summary>
        private static string LocalType(string line)
            => TreeDump.Shape(Assert.IsType<LocalDeclarationStatementSyntax>(Statement(line)).Declarators.Single().Type);

        /// <summary>
        /// Casts whose operand starts with a soft keyword (NINT, VALUE outside an accessor, SELECT, STEP), IIF, '@', '(',
        /// '{', '!', '^', '::' or typeof: ANTLR reads every one of them as a cast (probes a01..a08, b04..b20, p2 a01..a20). U rows: R768
        /// (nInt), Array.prg (u), ArrayBase.prg (element), DbfTests.prg (SELECT()), Usual.prg (IIF), Hyperlink.prg (PTR and '@').
        /// </summary>
        [Fact]
        public void Cast_KeywordLikeOperands()
        {
            Assert.Equal("Binary(*)[Cast[DWORD, Name], Name]", Shape("RETURN (DWORD) nInt * nDword"));
            Assert.Equal("Binary(*)[Cast[REAL8, Name], Name]", Shape("RETURN (REAL8) nInt * nDword"));
            Assert.Equal("Assignment[Name, Cast[Id(T), Name]]", Shape("x := (T) element"));
            Assert.Equal("Assignment[Name, Cast[Id(T), Name]]", Shape("x := (T) nInt"));
            Assert.Equal("Assignment[Name, Cast[ARRAY, Name]]", Shape("x := (ARRAY) u"));
            Assert.Equal("Assignment[Name, Cast[INT, Invocation[Name, Args(0)]]]", Shape("x := (INT) SELECT()"));
            Assert.Equal("Assignment[Name, Binary(+)[Cast[INT, Invocation[Name, Args(1)]], Literal]]", Shape("x := (INT) SELECT(1) + 1"));
            Assert.Equal("Assignment[Name, Cast[BYTE, Invocation[Name, Args(3)]]]", Shape("x := (BYTE) IIF(a, 1, 0)"));
            Assert.Equal("Assignment[Name, Cast[Id(SByte), Invocation[Name, Args(3)]]]", Shape("x := (SByte) IIF(a, 1, 0)"));
            Assert.Equal("Assignment[Name, Cast[Pointer(Id(_winSIZE)), Unary(@)[MemberAccess(:)[Name, Name]]]]", Shape("x := (_winSIZE PTR) @r:Right"));
            Assert.Equal("Cast[STRING, Name]", Arguments("Foo((STRING) value)"));
            Assert.Equal("Assignment[Name, Cast[Qualified(Id(System).Id(Int32)), Name]]", Shape("x := (System.Int32) value"));
            Assert.Equal("Cast[Id(T), Name] | Cast[OBJECT, Unary(@)[Name]]", Arguments("Foo((T) element, (OBJECT) @r)"));
            // after a name: '(' (the operand is a parenthesized expression: (a)(b) is no call), '@', '!', '{', '^' (a prefix operator),
            // '::', IIF, typeof and a literal start the operand of a cast, as ANTLR reads them
            Assert.Equal("Assignment[Name, Cast[Id(a), Paren[Name]]]", Shape("x := (a)(b)"));
            Assert.Equal("Assignment[Name, Binary(-)[Cast[Id(a), Paren[Name]], Name]]", Shape("x := (a) (b) - c"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Unary(@)[Name]]]", Shape("x := (a) @b"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Unary(!)[Name]]]", Shape("x := (a) !b"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Array(1)]]", Shape("x := (a) {1}"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Unary(^)[Literal]]]", Shape("x := (a) ^ 2"));
            Assert.Equal("Assignment[Name, Cast[Id(a), ImplicitMember(::)[Name]]]", Shape("x := (a)::b"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Invocation[Name, Args(3)]]]", Shape("x := (a) IIF(b, 1, 2)"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Invocation[Name, Args(1)]]]", Shape("x := (a) typeof(INT)"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Literal]]", Shape("x := (a) 1"));
            Assert.Equal("Assignment[Name, Cast[Id(Foo), Name]]", Shape("x := (Foo) SELF"));
            // a soft keyword after a name is the operand when what follows it can follow an operand (ANTLR's full-context reading:
            // (a) STEP - 1 is a cast minus 1, (nStart) TO n in a FOR is the parenthesized start value, below)
            Assert.Equal("Assignment[Name, Binary(-)[Cast[Id(a), Name], Literal]]", Shape("x := (a) STEP - 1"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Name]]", Shape("x := (a) STEP"));
            Assert.Equal("Assignment[Name, Cast[Id(a), Invocation[Name, Args(1)]]]", Shape("x := (a) STEP(1)"));
            // after a type keyword ANTLR's quick check casts every operand, also the implicit member :y / .y and a prefix ++
            Assert.Equal("Assignment[Name, Cast[INT, ImplicitMember(:)[Name]]]", Shape("x := (INT):y"));
            Assert.Equal("Assignment[Name, Cast[INT, ImplicitMember(.)[Name]]]", Shape("x := (INT).y"));
            Assert.Equal("Assignment[Name, Cast[INT, Unary(++)[Name]]]", Shape("x := (INT) ++b"));
            // the operand is parsed at the level of #typeCast: a postfix ++ applies to the cast
            Assert.Equal("Assignment[Name, Postfix(++)[Cast[INT, Name]]]", Shape("x := (INT) n++"));
            Assert.Equal("Assignment[Name, MemberAccess(:)[Postfix(++)[Cast[INT, Name]], Name]]", Shape("x := (INT) n++:ToString"));
            Assert.Equal("Assignment[Name, Cast[INT, Unary(-)[Postfix(++)[Name]]]]", Shape("x := (INT) -n++"));
            Assert.Equal("Assignment[Name, Cast[Id(T), MemberAccess(:)[Name, Name]]]", Shape("x := (T) element:Name"));
            // inside a SET accessor VALUE stays the implicit parameter (unchanged)
            foreach (var tree in ParseAll("CLASS C\r\nPROPERTY P AS LONG GET _p SET _p := (LONG) value\r\nEND CLASS\r\n"))
            {
                var property = Assert.IsType<PropertyDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single()).Members.Single());
                Assert.Equal("SET[Assignment[Name, Cast[LONG, Name]]]", TreeDump.Shape(property.LineAccessors[1]));
            }
            var cast = Assert.IsType<CastExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := (T) element"))).Right);
            Assert.Equal(XsSyntaxKind.LPAREN, cast.OpenParenToken.Kind());
            Assert.Equal(XsSyntaxKind.RPAREN, cast.CloseParenToken.Kind());
            Assert.Equal(XsSyntaxKind.CastExpression, cast.Kind());
        }

        /// <summary>
        /// A soft keyword that starts an expression of several tokens is the operand of a cast or of AWAIT, no name: GLOBAL::Name, a
        /// query (FROM x IN ...) and STACKALLOC with its operand. The compiler's tree equals ANTLR's.
        /// </summary>
        [Theory]
        [InlineData("(T) GLOBAL::Foo", typeof(CastExpressionSyntax), typeof(AliasQualifiedNameSyntax))]
        [InlineData("(OBJECT) GLOBAL::Foo{}", typeof(CastExpressionSyntax), typeof(AliasQualifiedNameSyntax))]
        [InlineData("(T) GLOBAL::Foo.Bar() + 1", typeof(CastExpressionSyntax), typeof(AliasQualifiedNameSyntax))]
        [InlineData("AWAIT GLOBAL::Foo.Bar()", typeof(AwaitExpressionSyntax), typeof(AliasQualifiedNameSyntax))]
        [InlineData("FROM x IN l WHERE (LOGIC) GLOBAL::Foo.Ok SELECT x", typeof(CastExpressionSyntax), typeof(AliasQualifiedNameSyntax))]
        [InlineData("(T) STACKALLOC INT[]{2}", typeof(CastExpressionSyntax), typeof(StackAllocExpressionSyntax))]
        [InlineData("(Span<INT>) STACKALLOC INT[]{2} + 1", typeof(CastExpressionSyntax), typeof(StackAllocExpressionSyntax))]
        [InlineData("(OBJECT) STACKALLOC Foo[]{2}", typeof(CastExpressionSyntax), typeof(StackAllocExpressionSyntax))]
        [InlineData("(T) FROM x IN y SELECT x", typeof(CastExpressionSyntax), typeof(QueryExpressionSyntax))]
        [InlineData("(OBJECT) FROM x AS INT IN y WHERE x > 1 ORDERBY x SELECT x", typeof(CastExpressionSyntax), typeof(QueryExpressionSyntax))]
        [InlineData("(T) FROM x IN (z) FROM q IN y SELECT x", typeof(CastExpressionSyntax), typeof(QueryExpressionSyntax))]
        [InlineData("Foo((T) FROM x IN y SELECT x, 1)", typeof(CastExpressionSyntax), typeof(QueryExpressionSyntax))]
        public void Cast_KeywordExpressionOperands(string expression, System.Type outer, System.Type operand)
        {
            var src = "FUNCTION F() AS USUAL\r\nVAR f := " + expression + "\r\nRETURN f\r\n";
            foreach (var tree in ParseAll(src))
            {
                var node = Assert.Single(tree.Root.DescendantNodes(), n => n.GetType() == outer);
                Assert.Single(node.DescendantNodes(), n => n.GetType() == operand);
            }
            AssertBridgedTreeEqualsAntlr(src);
        }

        /// <summary>
        /// The same keywords stay a name behind a cast, and keep their place in the statement around a parenthesized value: the FROM
        /// of the next query clause, the STEP and WHEN in front of ::Name (the member of SELF). ANTLR accepts the last two as well, but
        /// takes STEP::s and WHEN::z as an alias-qualified name behind a cast: the STEP value and the WHEN condition are lost there.
        /// </summary>
        [Theory]
        [InlineData("VAR f := (T) global", 1, true)]
        [InlineData("VAR f := (T) global:x", 1, true)]
        [InlineData("VAR f := (T) from", 1, true)]
        [InlineData("VAR f := (T) from + 1", 1, true)]
        [InlineData("VAR f := (T) from()", 1, true)]
        [InlineData("VAR f := (T) stackalloc", 1, true)]
        [InlineData("VAR f := (T) stackalloc(1)", 1, true)]
        [InlineData("VAR f := FROM x IN (y) FROM q IN z SELECT x", 0, true)]
        [InlineData("VAR f := FROM x IN l WHERE (c) FROM q IN z SELECT q", 0, true)]
        [InlineData("FOR i := 1 TO (n) STEP ::s\r\nNEXT", 0, false)]
        [InlineData("SWITCH x\r\nCASE (y) WHEN ::z\r\nFoo()\r\nEND SWITCH", 0, false)]
        public void Cast_KeywordsThatAreNoExpressionStart(string statement, int casts, bool sameAsAntlr)
        {
            var src = "FUNCTION F() AS USUAL\r\n" + statement + "\r\nRETURN 1\r\n";
            foreach (var tree in ParseAll(src))
            {
                Assert.Equal(casts, tree.Root.DescendantNodes().OfType<CastExpressionSyntax>().Count());
            }
            if (sameAsAntlr)
            {
                AssertBridgedTreeEqualsAntlr(src);
            }
        }

        private static void AssertBridgedTreeEqualsAntlr(string src)
        {
            foreach (var dialect in new[] { "Core", "VO" })
            {
                var fe = FrontEnd.Run(src, "cast.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
                Assert.False(fe.AntlrError);
                var bridged = CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out var reason, out _);
                Assert.True(bridged != null, reason);
                Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
            }
        }

        /// <summary>A cast of a cast, after a type keyword and after a name (the chained-cast V files).</summary>
        [Fact]
        public void Cast_Double()
        {
            Assert.Equal("Assignment[Name, Cast[Id(T), Cast[OBJECT, Name]]]", Shape("x := (T) (OBJECT) x"));
            Assert.Equal("Assignment[Name, Cast[INT, Cast[DWORD, Name]]]", Shape("x := (INT) (DWORD) n"));
            Assert.Equal("Assignment[Name, Cast[Id(SByte), Cast[INT, Name]]]", Shape("x := (SByte) (INT) nExpression"));
            Assert.Equal("Assignment[Name, Cast[Id(IIndexedProperties), Cast[OBJECT, Name]]]", Shape("x := (IIndexedProperties) (OBJECT) u"));
            Assert.Equal("Assignment[Name, Cast[Qualified(Id(System).Id(Decimal)), Cast[FLOAT, Name]]]", Shape("x := (System.Decimal)(FLOAT) y"));
            Assert.Equal("Invocation[MemberAccess(:)[Paren[Cast[INT, Name]], Name], Args(1)]", Shape("RETURN ((INT) _dateValue):CompareTo(1)"));
            Assert.Equal("Assignment[Name, Cast[INT64, Paren[Binary(*)[Cast[DECIMAL, Name], Literal]]]]", Shape("x := (INT64) ( (DECIMAL) n * 10000m )"));
            Assert.Equal("Assignment[Name, Binary(-)[Cast[INT, Paren[Name]], Name]]", Shape("x := (INT) (a) - b"));
        }

        /// <summary>
        /// The shapes ANTLR reads as a parenthesized expression: after a name an operator that CanFollowCast rejects
        /// (+ - : . [ DEFAULT ...) or an operator that cannot start an expression ($ .AND. ??), and a soft keyword followed by an operand.
        /// </summary>
        [Fact]
        public void Paren_NotACast()
        {
            Assert.Equal("Assignment[Name, Binary(-)[Paren[Name], Name]]", Shape("x := (a) - b"));
            Assert.Equal("Assignment[Name, Binary(+)[Paren[Name], Name]]", Shape("x := (a) + b"));
            Assert.Equal("Assignment[Name, Binary(-)[Paren[Name], Literal]]", Shape("x := (a) -1"));
            Assert.Equal("?[Invocation[MemberAccess(:)[Paren[Name], Name], Args(0)]]", TreeDump.Shape(Statement("? (n):ToString()")));
            Assert.Equal("Assignment[Name, MemberAccess(.)[Paren[Name], Name]]", Shape("x := (n).Name"));
            Assert.Equal("Assignment[Name, ElementAccess[Paren[Name], Args(1)]]", Shape("x := (a)[1]"));
            Assert.Equal("Assignment[Name, Binary(DEFAULT)[Paren[Name], Name]]", Shape("x := (a) DEFAULT b"));
            Assert.Equal("Assignment[Name, Binary($)[Paren[Name], Name]]", Shape("x := (a) $ b"));
            Assert.Equal("Assignment[Name, Binary(.AND.)[Paren[Name], Name]]", Shape("x := (a) .AND. b"));
            Assert.Equal("Assignment[Name, Binary(??)[Paren[Name], Name]]", Shape("x := (a) ?? b"));
            Assert.Equal("Assignment[Name, Binary(*)[Paren[Name], Name]]", Shape("x := (a) * b"));
            Assert.Equal("Assignment[Name, Binary(&)[Paren[Name], Name]]", Shape("x := (a) & b"));
            Assert.Equal("Assignment[Name, Binary(->)[Paren[Name], Name]]", Shape("x := (nArea)->Name"));
            // FOR: (nStart) TO n and TO (n) STEP 2 keep the parenthesized values (ANTLR's full context: a cast would leave no TO / STEP value)
            Assert.Equal("FOR Name := Paren[Name] TO Name(0) NEXT", TreeDump.Shape(Statement("FOR i := (nStart) TO n\r\nNEXT")));
            Assert.Equal("FOR Name := Literal TO Paren[Name] STEP Literal(0) NEXT", TreeDump.Shape(Statement("FOR i := 1 TO (n) STEP 2\r\nNEXT")));
            Assert.Equal("FOR Name := Paren[Name] DOWNTO Literal(0) NEXT", TreeDump.Shape(Statement("FOR i := (a) DOWNTO 1\r\nNEXT")));
            // TO and DOWNTO are never a cast operand, also before '(' (probe p3 a01, a05); STEP is optional, so TO (n) STEP (k) is the
            // cast of the call STEP(k) in ANTLR (probe p3 a03), a FOR without STEP
            Assert.Equal("FOR Name := Paren[Name] TO Paren[Name](0) NEXT", TreeDump.Shape(Statement("FOR i := (a) TO (b)\r\nNEXT")));
            Assert.Equal("FOR Name := Paren[Name] DOWNTO Paren[Name](0) NEXT", TreeDump.Shape(Statement("FOR i := (a) DOWNTO (b)\r\nNEXT")));
            Assert.Equal("FOR Name := Literal TO Cast[Id(n), Invocation[Name, Args(1)]](0) NEXT", TreeDump.Shape(Statement("FOR i := 1 TO (n) STEP (k)\r\nNEXT")));
            // A soft-keyword operand directly before TO, DOWNTO or STEP of the FOR header is complete, the
            // cast takes it (ANTLR ok, probes m01..m05)
            Assert.Equal("FOR VAR Name := Cast[INT, Name] TO Literal(0) NEXT", TreeDump.Shape(Statement("FOR VAR i := (INT) record TO 10\r\nNEXT")));
            Assert.Equal("FOR Name := Cast[INT, Name] TO Literal STEP Cast[INT, Name](0) NEXT", TreeDump.Shape(Statement("FOR i := (INT) value TO 10 STEP (INT) record\r\nNEXT")));
            Assert.Equal("FOR VAR Name := Literal TO Cast[INT, Name] STEP Literal(0) NEXT", TreeDump.Shape(Statement("FOR VAR i := 1 TO (INT) record STEP 1\r\nNEXT")));
            Assert.Equal("FOR VAR Name := Cast[INT, Name] DOWNTO Literal(0) NEXT", TreeDump.Shape(Statement("FOR VAR j := (INT) record DOWNTO 1\r\nNEXT")));
            Assert.Equal("Assignment[Name, Binary(DEFAULT)[Paren[Name], Paren[Name]]]", Shape("x := (a) DEFAULT (b)"));
            Assert.Equal("Assignment[Name, Cast[INT, Invocation[Name, Args(1)]]]", Shape("x := (INT) DEFAULT (b)"));
            // a multi-token type is no quick check: (INT PTR) -1 and (INT PTR) <INT>{1} are errors in ANTLR (CanFollowCast rejects '-' and '<')
            Assert.Equal("Assignment[Name, Cast[Pointer(INT), Name]]", Shape("x := (INT PTR) x"));
            Assert.Equal("Assignment[Name, Cast[ArrayType(DWORD)[], Name]]", Shape("x := (DWORD[]) x"));
            AssertError("FUNCTION F() AS USUAL\r\nx := (INT PTR) -1\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nx := (INT PTR) <INT>{1}\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nx := (a) ++b\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nx := (a) nInt y\r\n");
        }

        /// <summary>XSharp.g4 primary #parenExpression: ( expr {, expr} ), the value of the last one.</summary>
        [Fact]
        public void ParenList()
        {
            Assert.Equal("Assignment[Name, Paren[Assignment[Name, Name], Name]]", Shape("x := (a := b, c)"));
            Assert.Equal("Paren[Assignment[Name, Name], Name]", Shape("(a := b, c)"));
            Assert.Equal("Paren[Assignment[Name, Literal], Assignment[Name, Literal]]", Shape("RETURN (a := NIL, b := NIL)"));
            Assert.Equal("Paren[Assignment[Name, Literal], Name]", Arguments("Foo((a := 1, b))"));
            Assert.Equal("Assignment[Name, Paren[Name, Name, Name]]", Shape("x := (a, b, c)"));
            Assert.Equal("Assignment[Name, Paren[Assignment[Array(2), Invocation[Name, Args(0)]], Literal]]", Shape("x := ({a, b} := f(), 1)"));
            var paren = Assert.IsType<ParenthesizedExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := (a := b, c)"))).Right);
            Assert.Equal(2, paren.Expressions.Count);
            Assert.Equal(XsSyntaxKind.COMMA, paren.Expressions.GetSeparator(0).Kind());
            Assert.Equal(XsSyntaxKind.RPAREN, paren.CloseParenToken.Kind());
            AssertError("FUNCTION F() AS USUAL\r\nx := (a, , b)\r\n");
        }

        /// <summary>XSharp.g4 datatype #tupleDatatype (tupleType, tupleTypeElement): with TUPLE ( or { and without the keyword (two elements at least).</summary>
        [Fact]
        public void TupleTypes()
        {
            Assert.Equal("TupleType(INT, STRING)", LocalType("LOCAL t AS Tuple(INT, STRING)"));
            Assert.Equal("(INT, STRING)", LocalType("LOCAL t AS (INT, STRING)"));
            Assert.Equal("(i1 AS INT, i2 AS LOGIC)", LocalType("LOCAL t AS (i1 AS INT, i2 AS LOGIC)"));
            Assert.Equal("TupleType{INT, STRING}", LocalType("LOCAL t AS TUPLE{INT, STRING}"));
            Assert.Equal("(INT, (STRING, LOGIC))", LocalType("LOCAL t AS (INT, (STRING, LOGIC))"));
            Assert.Equal("TupleType(a AS INT, b AS Generic(List)<STRING>)", LocalType("LOCAL t AS TUPLE(a AS INT, b AS List<STRING>)"));
            Assert.Equal("Generic(Tuple)<INT, STRING>", LocalType("LOCAL t AS Tuple<INT,STRING>"));
            Assert.Equal("Assignment[Name, Cast[TupleType(INT, STRING), Name]]", Shape("x := (TUPLE(INT, STRING)) y"));

            var type = Assert.IsType<TupleTypeSyntax>(Assert.IsType<LocalDeclarationStatementSyntax>(Statement("LOCAL t AS (i1 AS INT, i2 AS LOGIC)")).Declarators.Single().Type);
            Assert.Equal(XsSyntaxKind.TupleType, type.Kind());
            Assert.Equal(XsSyntaxKind.None, type.TupleKeyword.Kind());
            Assert.Equal(XsSyntaxKind.LPAREN, type.OpenParenToken.Kind());
            Assert.Equal(XsSyntaxKind.RPAREN, type.CloseParenToken.Kind());
            Assert.Equal(XsSyntaxKind.TupleTypeElement, type.Elements[0].Kind());
            Assert.Equal("i1", type.Elements[0].Identifier.Text);
            Assert.Equal(XsSyntaxKind.AS, type.Elements[0].AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.TUPLE, Assert.IsType<TupleTypeSyntax>(Assert.IsType<LocalDeclarationStatementSyntax>(Statement("LOCAL t AS Tuple(INT, STRING)")).Declarators.Single().Type).TupleKeyword.Kind());

            // signatures and class members (C893)
            foreach (var tree in ParseAll("FUNCTION G(t2 AS Tuple(INT,STRING), t3 REF (INT,LOGIC,INT)) AS (INT,LOGIC,INT)\r\nRETURN NIL\r\n"
                + "CLASS C\r\nPROPERTY P AS (INT, STRING) AUTO\r\nEXPORT f AS TUPLE(a AS INT, b AS INT)\r\nMETHOD M() AS (INT, STRING)\r\nRETURN TUPLE{1, \"a\"}\r\nEND CLASS\r\n"))
            {
                var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
                Assert.Equal(new[] { "TupleType(INT, STRING)", "(INT, LOGIC, INT)" }, function.ParameterList!.Parameters.Select(p => TreeDump.Shape(p.Type)));
                Assert.Equal("(INT, LOGIC, INT)", TreeDump.Shape(function.ReturnType));
                var members = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[1]).Members;
                Assert.Equal("(INT, STRING)", TreeDump.Shape(Assert.IsType<PropertyDeclarationSyntax>(members[0]).Type));
                Assert.Equal("(INT, STRING)", TreeDump.Shape(Assert.IsType<MethodDeclarationSyntax>(members[2]).ReturnType));
            }

            // ANTLR rejects a single unnamed element and a suffix behind a tuple type
            AssertError("FUNCTION F() AS USUAL\r\nLOCAL t AS (INT)\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nLOCAL t AS (INT, STRING)[]\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nLOCAL t AS (INT, STRING)?\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nx := (INT, STRING) y\r\n");
        }

        /// <summary>
        /// XSharp.g4 primary #tupleExpression (tupleExpr): TUPLE{...} and TUPLE(...) with named and positional elements; designations
        /// (localdecl #varLocalDesignation, #typeLocalDesignation) and deconstruction into a literal array or a parenthesized list.
        /// </summary>
        [Fact]
        public void TupleExpressions()
        {
            Assert.Equal("Assignment[Name, Tuple{a := Literal, b := Literal}]", Shape("x := TUPLE{ a := 1, b := \"x\" }"));
            Assert.Equal("Assignment[Name, Tuple{Literal, Literal}]", Shape("x := Tuple{123,\"abc\"}"));
            Assert.Equal("Assignment[Name, Tuple{a := Literal, Literal}]", Shape("x := TUPLE{a := 1, 2}"));
            Assert.Equal("Assignment[Name, Tuple(a := Literal, b := Literal)]", Shape("x := TUPLE(a := 1, b := 2)"));
            Assert.Equal("Assignment[Name, Tuple(Literal)]", Shape("x := Tuple(1)"));
            Assert.Equal("Assignment[Name, MemberAccess(:)[Tuple{Literal, Literal}, Name]]", Shape("x := TUPLE{1, 2}:Item1"));
            Assert.Equal("Tuple{Literal, Literal}", Arguments("Foo(TUPLE{1, 2})"));
            // no element: a constructor call or a call; TUPLE elsewhere stays a name
            Assert.Equal("Assignment[Name, ObjectCreation[Name, Args(0)]]", Shape("x := Tuple{}"));
            Assert.Equal("Assignment[Name, Invocation[Name, Args(0)]]", Shape("x := Tuple()"));
            Assert.Equal("Assignment[Name, Invocation[MemberAccess(.)[Name, Name], Args(2)]]", Shape("x := Tuple.Create(1, 2)"));
            Assert.Equal("Assignment[Name, Literal]", Shape("tuple := 1"));
            var tuple = Assert.IsType<TupleExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := TUPLE{ a := 1, 2 }"))).Right);
            Assert.Equal(XsSyntaxKind.TupleExpression, tuple.Kind());
            Assert.Equal(XsSyntaxKind.TUPLE, tuple.TupleKeyword.Kind());
            Assert.Equal(XsSyntaxKind.LCURLY, tuple.OpenBraceToken.Kind());
            Assert.Equal(XsSyntaxKind.RCURLY, tuple.CloseBraceToken.Kind());
            Assert.Equal("a", tuple.Arguments[0].Name!.Identifier.Text);
            Assert.Null(tuple.Arguments[1].Name);

            // designations: VAR / IMPLIED ( names ) and LOCAL ( name AS type, ... ), the left side of the assignment
            Assert.Equal("Assignment[Declaration(VAR)[a, b], Invocation[Name, Args(0)]]", Shape("VAR (a, b) := f()"));
            Assert.Equal("Assignment[Declaration(IMPLIED)[a, b], Invocation[Name, Args(0)]]", Shape("IMPLIED (a, b) := f()"));
            Assert.Equal("Assignment[Declaration(VAR)[a], Invocation[Name, Args(0)]]", Shape("VAR (a) := f()"));
            Assert.Equal("Assignment[Declaration(VAR)[a, b], Invocation[Name, Args(0)]]", Shape("VAR (a, b) = f()"));
            Assert.Equal("Assignment[Declaration(LOCAL)[a AS INT, b AS STRING], Invocation[Name, Args(0)]]", Shape("LOCAL (a AS INT, b AS STRING) := f()"));
            Assert.Equal("Assignment[Declaration(LOCAL)[a AS INT], Name]", Shape("LOCAL (a AS INT) := t"));
            var statement = Assert.IsType<ExpressionStatementSyntax>(Statement("VAR (a, b) := f()"));
            var declaration = Assert.IsType<DeclarationExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(statement.Expressions.Single()).Left);
            Assert.Equal(XsSyntaxKind.DeclarationExpression, declaration.Kind());
            Assert.Equal(XsSyntaxKind.VAR, declaration.Keywords.Single().Kind());
            Assert.Equal(new[] { "a", "b" }, declaration.Variables.Select(v => v.Identifier.Text));
            // VAR( without the designation shape stays a call, var a name
            Assert.Equal("Invocation[Name, Args(2)]", Shape("VAR(a, b)"));
            Assert.Equal("Assignment[Name, Literal]", Shape("var := 1"));
            // deconstruction: a literal array or a parenthesized list on the left of :=
            Assert.Equal("Assignment[Array(2), Invocation[Name, Args(0)]]", Shape("{a, b} := f()"));
            Assert.Equal("Assignment[Array(3), Invocation[Name, Args(0)]]", Shape("{a, b, c} := f()"));
            Assert.Equal("Assignment[Paren[Name, Name], Name]", Shape("(n, c) := t"));
            // without its #xtranslate (R913) LOCAL {a, b, c} is no declaration (ANTLR: error), nor are LOCAL IMPLIED ( and STATIC VAR (
            AssertError("FUNCTION F() AS USUAL\r\nLOCAL {a, b, c} := f()\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nLOCAL IMPLIED (a, b) := f()\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nSTATIC VAR (a, b) := f()\r\n");
            AssertError("FUNCTION F() AS USUAL\r\nLOCAL (a, b) := f()\r\n");
        }

        /// <summary>Discards in arguments: OUT _ (an expression, the name _), OUT VAR _ and OUT _ AS T (XSharp.g4 namedArgument).</summary>
        [Fact]
        public void Discards()
        {
            Assert.Equal("Out(Name)", Arguments("Foo(OUT _)"));
            Assert.Equal("Out(Var _)", Arguments("Foo(OUT VAR _)"));
            Assert.Equal("Out(_ As INT)", Arguments("Foo(OUT _ AS INT)"));
            Assert.Equal("Assignment[Name, Invocation[Name, Args(0)]]", Shape("_ := Foo()"));
            var argument = Assert.IsType<InvocationExpressionSyntax>(ExpressionOf(Statement("Foo(OUT _)"))).Arguments.Single();
            Assert.Equal("_", Assert.IsType<NameExpressionSyntax>(argument.Expression).Identifier.Text);
            Assert.Equal(XsSyntaxKind.OUT, argument.RefKindKeyword.Kind());
        }
    }
}
