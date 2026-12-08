//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;
using static XSharp.Syntax.Tests.TestParser;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// EXIT, LOOP, BREAK (XSharp.g4 628..630 jumpStmt), THROW (659), NOP (606), YIELD (672, 673) and the ? / ??
    /// output statement (632) in both parse modes. Core and VO options.
    /// </summary>
    public class ParserJumpStatementTests
    {
        private static readonly string[] Dialects = { "Core", "VO" };

        private static XSharpParseOptions Options(string dialect) => XsIdeAdapter.ParseOptionsFor(dialect);

        /// <summary>Parses one line as the body of a function and returns its only statement; the tree has no diagnostics.</summary>
        private static StatementSyntax OnlyStatement(string dialect, string line, XsParseMode mode = XsParseMode.Ide, bool clean = true)
        {
            var tree = Parse("FUNCTION F() AS VOID\r\n" + line + "\r\n", Options(dialect), mode);
            if (clean)
            {
                Assert.Empty(tree.GetParseDiagnostics());
            }
            var statement = Assert.Single(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements);
            Assert.Equal(line + "\r\n", statement.ToFullString());
            return statement;
        }

        public static IEnumerable<object[]> Forms()
        {
            var forms = new (string Text, string Kind)[]
            {
                ("EXIT", "ExitStatement"),
                ("LOOP", "LoopStatement"),
                ("BREAK", "BreakStatement"),
                ("BREAK oErr", "BreakStatement"),
                ("BREAK(oErr)", "BreakStatement"),
                ("THROW", "ThrowStatement"),
                ("THROW Exception{\"x\"}", "ThrowStatement"),
                ("NOP", "NopStatement"),
                ("NOP()", "NopStatement"),
                ("YIELD RETURN n", "YieldReturnStatement"),
                ("YIELD RETURN", "YieldReturnStatement"),
                ("YIELD RETURN VOID", "YieldReturnStatement"),
                ("YIELD BREAK", "YieldBreakStatement"),
                ("YIELD EXIT", "YieldBreakStatement"),
                ("exit", "ExitStatement"),
                ("yield return 1 + n", "YieldReturnStatement"),
            };
            return from dialect in Dialects from form in forms select new object[] { dialect, form.Text, form.Kind };
        }

        [Theory, MemberData(nameof(Forms))]
        public void Jump_Forms(string dialect, string text, string kind)
        {
            var statement = OnlyStatement(dialect, text);
            Assert.Equal(kind, statement.Kind().ToString());
        }

        [Theory, MemberData(nameof(Forms))]
        public void Jump_Forms_CompilerMode(string dialect, string text, string kind)
        {
            var statement = OnlyStatement(dialect, text, XsParseMode.Compiler);
            Assert.Equal(kind, statement.Kind().ToString());
        }

        [Fact]
        public void Jump_Fields()
        {
            var exit = Assert.IsType<JumpStatementSyntax>(OnlyStatement("Core", "EXIT"));
            Assert.Equal(XsSyntaxKind.EXIT, exit.Keyword.Kind());
            Assert.Null(exit.Expression);
            Assert.Equal(XsSyntaxKind.EOS, exit.Eos.Kind());

            var loop = Assert.IsType<JumpStatementSyntax>(OnlyStatement("Core", "LOOP"));
            Assert.Equal(XsSyntaxKind.LOOP, loop.Keyword.Kind());

            var bare = Assert.IsType<JumpStatementSyntax>(OnlyStatement("Core", "BREAK"));
            Assert.Null(bare.Expression);
            var withValue = Assert.IsType<JumpStatementSyntax>(OnlyStatement("Core", "BREAK oErr"));
            Assert.Equal(XsSyntaxKind.BREAK, withValue.Keyword.Kind());
            Assert.Equal("Name", TreeDump.Shape(withValue.Expression));
            var parenthesized = Assert.IsType<JumpStatementSyntax>(OnlyStatement("Core", "BREAK(oErr)"));
            Assert.Equal("Paren[Name]", TreeDump.Shape(parenthesized.Expression));
        }

        [Fact]
        public void Throw_Fields()
        {
            var bare = Assert.IsType<ThrowStatementSyntax>(OnlyStatement("Core", "THROW"));
            Assert.Equal(XsSyntaxKind.THROW, bare.ThrowKeyword.Kind());
            Assert.Null(bare.Expression);

            var created = Assert.IsType<ThrowStatementSyntax>(OnlyStatement("Core", "THROW Exception{\"x\"}"));
            Assert.IsType<ObjectCreationExpressionSyntax>(created.Expression);
        }

        [Fact]
        public void Nop_Fields()
        {
            var bare = Assert.IsType<NopStatementSyntax>(OnlyStatement("Core", "NOP"));
            Assert.Equal(XsSyntaxKind.NOP, bare.NopKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, bare.OpenParenToken.Kind());
            Assert.Equal(XsSyntaxKind.None, bare.CloseParenToken.Kind());

            var parens = Assert.IsType<NopStatementSyntax>(OnlyStatement("Core", "NOP()"));
            Assert.Equal(XsSyntaxKind.LPAREN, parens.OpenParenToken.Kind());
            Assert.Equal(XsSyntaxKind.RPAREN, parens.CloseParenToken.Kind());
        }

        [Fact]
        public void Yield_Fields()
        {
            var value = Assert.IsType<YieldStatementSyntax>(OnlyStatement("Core", "YIELD RETURN n"));
            Assert.Equal(XsSyntaxKind.YIELD, value.YieldKeyword.Kind());
            Assert.Equal(XsSyntaxKind.RETURN, value.ReturnKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, value.VoidKeyword.Kind());
            Assert.Equal("Name", TreeDump.Shape(value.Expression));
            Assert.Equal(XsSyntaxKind.None, value.BreakKeyword.Kind());

            var bare = Assert.IsType<YieldStatementSyntax>(OnlyStatement("Core", "YIELD RETURN"));
            Assert.Null(bare.Expression);
            Assert.Equal(XsSyntaxKind.None, bare.VoidKeyword.Kind());

            var isVoid = Assert.IsType<YieldStatementSyntax>(OnlyStatement("Core", "YIELD RETURN VOID"));
            Assert.Equal(XsSyntaxKind.VOID, isVoid.VoidKeyword.Kind());
            Assert.Null(isVoid.Expression);

            var yieldBreak = Assert.IsType<YieldStatementSyntax>(OnlyStatement("Core", "YIELD BREAK"));
            Assert.Equal(XsSyntaxKind.BREAK, yieldBreak.BreakKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, yieldBreak.ReturnKeyword.Kind());

            var yieldExit = Assert.IsType<YieldStatementSyntax>(OnlyStatement("Core", "YIELD EXIT"));
            Assert.Equal(XsSyntaxKind.EXIT, yieldExit.BreakKeyword.Kind());
        }

        /// <summary>
        /// "YIELD RETURN VOID:Foo" is no VOID statement: VOID takes the keyword slot only when it ends the line (XSharp.g4
        /// 672: VOID | expression, then eos).
        /// </summary>
        [Fact]
        public void Yield_VoidAsExpression()
        {
            var statement = Assert.IsType<YieldStatementSyntax>(OnlyStatement("Core", "YIELD RETURN VOID:Foo()"));
            Assert.Equal(XsSyntaxKind.None, statement.VoidKeyword.Kind());
            Assert.NotNull(statement.Expression);
        }

        /// <summary>The jump statements inside loops and a method: statements around them are not swallowed.</summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void Jump_InsideLoops_NeighboursKeepTheirKinds(string dialect)
        {
            var src = "FUNCTION F() AS INT\r\n" +
                "FOR i := 1 TO 3\r\n" +
                "IF i == 2\r\n" +
                "LOOP\r\n" +
                "ENDIF\r\n" +
                "EXIT\r\n" +
                "NEXT\r\n" +
                "DO WHILE TRUE\r\n" +
                "BREAK\r\n" +
                "ENDDO\r\n" +
                "RETURN 1\r\n";
            var tree = Parse(src, Options(dialect));
            Assert.Empty(tree.GetParseDiagnostics());
            var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements;
            Assert.Equal(new[] { XsSyntaxKind.ForStatement, XsSyntaxKind.DoWhileStatement, XsSyntaxKind.ReturnStatement }, body.Select(s => s.Kind()));
            var kinds = tree.Root.DescendantNodes().OfType<StatementSyntax>().Select(s => s.Kind()).ToList();
            Assert.Contains(XsSyntaxKind.LoopStatement, kinds);
            Assert.Contains(XsSyntaxKind.ExitStatement, kinds);
            Assert.Contains(XsSyntaxKind.BreakStatement, kinds);
            Assert.DoesNotContain(XsSyntaxKind.UdcStatement, kinds);
        }

        /// <summary>Tokens after EXIT / LOOP / NOP are skipped trivia of the end of statement, the statement keeps its kind.</summary>
        [Theory]
        [InlineData("EXIT x", "ExitStatement")]
        [InlineData("LOOP 1", "LoopStatement")]
        [InlineData("NOP x", "NopStatement")]
        public void Jump_ExtraTokens_AreSkippedTrivia(string text, string kind)
        {
            var statement = OnlyStatement("Core", text, clean: false);
            Assert.Equal(kind, statement.Kind().ToString());
            Assert.Contains(statement.DescendantTokens().SelectMany(t => t.LeadingTrivia), t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
        }

        [Theory]
        [InlineData("? 1, \"a\"", 2)]
        [InlineData("?? x", 1)]
        [InlineData("?", 0)]
        [InlineData("? a, b, c", 3)]
        public void Qout_BothModes(string text, int expressions)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                foreach (var dialect in Dialects)
                {
                    var statement = Assert.IsType<QoutStatementSyntax>(OnlyStatement(dialect, text, mode));
                    Assert.Equal(expressions, statement.Expressions.Count);
                    Assert.Equal(text[0] == '?' && text.StartsWith("??") ? XsSyntaxKind.QQMARK : XsSyntaxKind.QMARK, statement.QuestionToken.Kind());
                }
            }
        }

        /// <summary>
        /// In XSharp.g4 YIELD and NOP are soft keywords (keywordsoft) and a name that continues an expression is
        /// an expression statement. EXIT, LOOP, BREAK and THROW are hard keywords for ANTLR (a syntax error there); Ide mode
        /// reads them as names when the next token continues an expression, Compiler mode keeps the ANTLR error.
        /// </summary>
        [Theory]
        [InlineData("exit := 1")]
        [InlineData("loop:Foo()")]
        [InlineData("throw := TRUE")]
        [InlineData("break := 1")]
        [InlineData("nop := 1")]
        [InlineData("nop(1)")]
        [InlineData("nop:Foo()")]
        [InlineData("yield := 2")]
        [InlineData("yield:Foo()")]
        [InlineData("yield")]
        public void SoftKeywords_StayExpressions(string text)
        {
            foreach (var dialect in Dialects)
            {
                var statement = Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(dialect, text));
                Assert.DoesNotContain(statement.DescendantTokens(), t => t.IsMissing);
            }
        }

        /// <summary>
        /// "nop()" is the NOP statement: in XSharp.g4 nopStmt (606) comes before expressionStmt (699) and both match, ANTLR takes
        /// the first alternative (checked against the ANTLR parser). Any other parenthesized form is a call.
        /// </summary>
        [Fact]
        public void Nop_EmptyParens_IsTheStatementForm()
        {
            Assert.IsType<NopStatementSyntax>(OnlyStatement("Core", "nop()"));
            var call = Assert.IsType<ExpressionStatementSyntax>(OnlyStatement("Core", "nop(1)"));
            Assert.Equal("Invocation[Name, Args(1)]", TreeDump.Shape(call.Expressions.Single()));
        }

        /// <summary>The soft keyword names inside a block: the neighbours of the statement are not affected.</summary>
        [Fact]
        public void SoftKeywords_InsideBlock_DoNotSwallowNextLine()
        {
            var tree = Parse("FUNCTION F() AS VOID\r\nexit := 1\r\nEXIT\r\nloop:Foo()\r\nLOOP\r\nyield := 2\r\nYIELD BREAK\r\n", Options("Core"));
            Assert.Empty(tree.GetParseDiagnostics());
            var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements;
            Assert.Equal(new[]
            {
                XsSyntaxKind.ExpressionStatement, XsSyntaxKind.ExitStatement, XsSyntaxKind.ExpressionStatement,
                XsSyntaxKind.LoopStatement, XsSyntaxKind.ExpressionStatement, XsSyntaxKind.YieldBreakStatement,
            }, body.Select(s => s.Kind()));
        }

        [Theory]
        [InlineData("EXIT", "ExitStatement")]
        [InlineData("BREAK oErr", "BreakStatement[Name]")]
        [InlineData("THROW", "ThrowStatement")]
        [InlineData("THROW e", "ThrowStatement[Name]")]
        [InlineData("NOP", "NopStatement")]
        [InlineData("NOP()", "NopStatement()")]
        [InlineData("YIELD RETURN n", "YieldReturnStatement[Name]")]
        [InlineData("YIELD RETURN VOID", "YieldReturnStatement[VOID]")]
        [InlineData("YIELD EXIT", "YieldBreakStatement[EXIT]")]
        [InlineData("? a, 1", "?[Name, Literal]")]
        public void Statement_Shapes(string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement("Core", text)));
        }

        /// <summary>The IDE fixture parses without diagnostics and without opaque statements, every new kind occurs.</summary>
        [Fact]
        public void Fixture_StatementsJump_HasNoOpaqueStatements()
        {
            var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, "statements_jump.prg");
            var tree = Parse(System.IO.File.ReadAllText(path), Options("Core"));
            Assert.Empty(tree.GetParseDiagnostics());
            var kinds = tree.Root.DescendantNodes().OfType<StatementSyntax>().Select(s => s.Kind()).ToHashSet();
            Assert.DoesNotContain(XsSyntaxKind.UdcStatement, kinds);
            foreach (var kind in new[]
            {
                XsSyntaxKind.ExitStatement, XsSyntaxKind.LoopStatement, XsSyntaxKind.BreakStatement, XsSyntaxKind.ThrowStatement,
                XsSyntaxKind.NopStatement, XsSyntaxKind.YieldReturnStatement, XsSyntaxKind.YieldBreakStatement, XsSyntaxKind.QoutStatement,
            })
            {
                Assert.Contains(kind, kinds);
            }
        }

        /// <summary>
        /// Compiler mode keeps the ANTLR verdict for a hard keyword used as a name (a shape pin instead of "not empty"): the
        /// line is an expression statement on a missing name whose tokens are skipped, two diagnostics at the start of the line (the
        /// missing identifier, zero width, and the unexpected tokens, the whole line), and the next statement parses normally.
        /// </summary>
        [Theory]
        [InlineData("exit := 1")]
        [InlineData("loop:Foo()")]
        [InlineData("throw := TRUE")]
        [InlineData("break := 1")]
        [InlineData("exit()")]
        [InlineData("loop()")]
        [InlineData("repeat(3)")]
        [InlineData("private := 2")]
        [InlineData("public:Foo()")]
        public void HardKeywordAsName_CompilerMode_ReportsErrors(string line)
        {
            foreach (var dialect in Dialects)
            {
                var src = "FUNCTION F() AS VOID\r\n" + line + "\r\nRETURN\r\n";
                var tree = Parse(src, Options(dialect), XsParseMode.Compiler);
                Assert.Equal(src, tree.Root.ToFullString());
                int start = src.IndexOf(line, StringComparison.Ordinal);
                var diagnostics = tree.GetParseDiagnostics();
                Assert.Equal(new[] { (1003, start, 0), (1073, start, line.Length) }, diagnostics.Select(d => (d.Code, d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)));
                var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements;
                Assert.Equal(new[] { XsSyntaxKind.ExpressionStatement, XsSyntaxKind.ReturnStatement }, body.Select(s => s.Kind()));
                var expression = Assert.IsType<ExpressionStatementSyntax>(body[0]).Expressions.Single();
                Assert.Equal("Name", TreeDump.Shape(expression));
                Assert.True(Assert.IsType<NameExpressionSyntax>(expression).Identifier.IsMissing);
            }
        }

        /// <summary>
        /// Ide mode reads a hard keyword as the name of a variable when the next token continues an expression (ParseNameStatement:
        /// the keyword is the head of the usual expression, so the postfix operators and the binary tail follow it), including the
        /// call forms 'exit()' and 'loop()' (EXIT / LOOP need the end of the statement for the keyword, '(' continues a name).
        /// </summary>
        [Theory]
        [InlineData("exit()", "Invocation[Name, Args(0)]")]
        [InlineData("loop()", "Invocation[Name, Args(0)]")]
        [InlineData("exit := 1", "Assignment[Name, Literal]")]
        [InlineData("exit := 1 + 2", "Assignment[Name, Binary(+)[Literal, Literal]]")]
        [InlineData("loop:Foo()", "Invocation[MemberAccess(:)[Name, Name], Args(0)]")]
        [InlineData("throw := TRUE", "Assignment[Name, Literal]")]
        [InlineData("break := 1", "Assignment[Name, Literal]")]
        [InlineData("repeat(3)", "Invocation[Name, Args(1)]")]
        [InlineData("private := 2", "Assignment[Name, Literal]")]
        [InlineData("public:Foo()", "Invocation[MemberAccess(:)[Name, Name], Args(0)]")]
        [InlineData("exit:Value := a + b", "Assignment[MemberAccess(:)[Name, Name], Binary(+)[Name, Name]]")]
        public void HardKeywordAsName_IdeMode_ShapesAndCalls(string line, string shape)
        {
            foreach (var dialect in Dialects)
            {
                var statement = Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(dialect, line));
                Assert.Equal(shape, TreeDump.Shape(statement.Expressions.Single()));
                Assert.Equal(line.Split(' ', '(', ':')[0], statement.Expressions.Single().DescendantTokens().First().Text);     // the keyword is the head of the expression
            }
        }
    }
}
