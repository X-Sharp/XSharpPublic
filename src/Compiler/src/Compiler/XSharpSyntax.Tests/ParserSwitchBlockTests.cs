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

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// SWITCH (XSharp.g4 statement #switchStmt, switchBlock), the BEGIN ... END blocks (#blockStmt: LOCK, USING,
    /// FIXED, SCOPE, CHECKED, UNCHECKED, UNSAFE; variableDeclaration), WITH (#withBlock) with the leading ':Name' / '.Name'
    /// member access (expression #accessMember, second alternative), in both parse modes; their recovery when an END is
    /// missing, and the IDE blocks and locals the adapter builds from them. Core and VO options.
    /// </summary>
    public class ParserSwitchBlockTests
    {
        private static readonly string[] Dialects = { "Core", "VO" };

        private static XSharpParseOptions Options(string dialect) => XsIdeAdapter.ParseOptionsFor(dialect);

        private static XSharpParseOptions DialectOptions(XSharpDialect dialect)
            => XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = dialect });

        /// <summary>The statements of the body of the one function of <paramref name="tree"/>.</summary>
        private static List<StatementSyntax> Body(XsSyntaxTree tree)
            => Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.ToList();

        /// <summary>Parses the lines as the body of a function and returns its only statement; the tree has no diagnostics.</summary>
        private static StatementSyntax OnlyStatement(XSharpParseOptions options, string lines, XsParseMode mode = XsParseMode.Ide)
        {
            var tree = Parse("FUNCTION F() AS VOID\r\n" + lines + "\r\n", options, mode);
            Assert.Empty(tree.GetParseDiagnostics());
            var statement = Assert.Single(Body(tree));
            Assert.Equal(lines + "\r\n", statement.ToFullString());
            return statement;
        }

        private static IEnumerable<object[]> WithDialects(IEnumerable<(string Text, string Shape)> forms)
            => from dialect in Dialects from form in forms select new object[] { dialect, form.Text, form.Shape };

        public static IEnumerable<object[]> SwitchForms() => WithDialects(new (string, string)[]
        {
            ("SWITCH n\r\nCASE 1\r\nx()\r\nCASE 2 WHEN lFlag\r\nCASE o AS STRING\r\ny()\r\nCASE s AS INT WHEN s > 0\r\nOTHERWISE\r\nz()\r\nEND SWITCH",
                "SWITCH Name Case Literal(1) Case Literal WHEN Name(0) Case o AS STRING(1) Case s AS INT WHEN Binary(>)[Name, Literal](0) Otherwise(1) END SWITCH"),
            ("BEGIN SWITCH n\r\nCASE 1\r\nEND", "BEGIN SWITCH Name Case Literal(0) END"),
            ("DO SWITCH n\r\nOTHERWISE\r\nx()\r\nEND SWITCH", "DO SWITCH Name Otherwise(1) END SWITCH"),
            ("switch o:Kind\r\ncase Kind.A\r\ncase Kind.B\r\nx()\r\nend switch", "SWITCH MemberAccess(:)[Name, Name] Case MemberAccess(.)[Name, Name](0) Case MemberAccess(.)[Name, Name](1) END SWITCH"),
            ("SWITCH (n)\r\nCASE 1\r\nEND", "SWITCH Paren[Name] Case Literal(0) END"),
            ("SWITCH n\r\nCASE 1\r\nCASE 2\r\nOTHERWISE\r\nCASE 3\r\nEND", "SWITCH Name Case Literal(0) Case Literal(0) Otherwise(0) Case Literal(0) END"),
        });

        [Theory, MemberData(nameof(SwitchForms))]
        public void Switch_Forms(string dialect, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text)));
        }

        [Theory, MemberData(nameof(SwitchForms))]
        public void Switch_Forms_CompilerMode(string dialect, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text, XsParseMode.Compiler)));
        }

        [Fact]
        public void Switch_Fields()
        {
            var statement = Assert.IsType<SwitchStatementSyntax>(OnlyStatement(Options("Core"),
                "BEGIN SWITCH n\r\nCASE 1 WHEN a\r\nx()\r\nCASE s AS STRING WHEN s:Length > 1\r\nOTHERWISE\r\nEND SWITCH"));
            Assert.Equal(XsSyntaxKind.SwitchStatement, statement.Kind());
            Assert.Equal(XsSyntaxKind.BEGIN, statement.BeginKeyword.Kind());
            Assert.Equal(XsSyntaxKind.SWITCH, statement.SwitchKeyword.Kind());
            Assert.Equal("Name", TreeDump.Shape(statement.Expression));
            Assert.Equal(XsSyntaxKind.EOS, statement.Eos.Kind());
            Assert.Equal(3, statement.Sections.Count);

            var value = statement.Sections[0];
            Assert.Equal(XsSyntaxKind.CaseSwitchSection, value.Kind());
            Assert.Equal(XsSyntaxKind.CASE, value.CaseKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, value.OtherwiseKeyword.Kind());
            Assert.Equal("Literal", TreeDump.Shape(value.Value));
            Assert.Equal(XsSyntaxKind.None, value.Identifier.Kind());
            Assert.Equal(XsSyntaxKind.None, value.AsKeyword.Kind());
            Assert.Null(value.Type);
            Assert.Equal(XsSyntaxKind.WHEN, value.WhenKeyword.Kind());
            Assert.Equal("Name", TreeDump.Shape(value.Filter));
            Assert.Equal(XsSyntaxKind.EOS, value.Eos.Kind());
            Assert.Single(value.Block.Statements);

            var typed = statement.Sections[1];
            Assert.Equal(XsSyntaxKind.TypeCaseSwitchSection, typed.Kind());
            Assert.Null(typed.Value);
            Assert.Equal("s", typed.Identifier.Text);
            Assert.Equal(XsSyntaxKind.AS, typed.AsKeyword.Kind());
            Assert.Equal("STRING", TreeDump.Shape(typed.Type));
            Assert.Equal(XsSyntaxKind.WHEN, typed.WhenKeyword.Kind());
            Assert.Equal("Binary(>)[MemberAccess(:)[Name, Name], Literal]", TreeDump.Shape(typed.Filter));

            var otherwise = statement.Sections[2];
            Assert.Equal(XsSyntaxKind.OtherwiseSwitchSection, otherwise.Kind());
            Assert.Equal(XsSyntaxKind.None, otherwise.CaseKeyword.Kind());
            Assert.Equal(XsSyntaxKind.OTHERWISE, otherwise.OtherwiseKeyword.Kind());
            Assert.Null(otherwise.Value);
            Assert.Null(otherwise.Filter);
            Assert.Empty(otherwise.Block.Statements);

            Assert.Equal(XsSyntaxKind.END, statement.End.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.SWITCH, statement.End.TrailingToken.Kind());

            var plain = Assert.IsType<SwitchStatementSyntax>(OnlyStatement(Options("VO"), "SWITCH n\r\nCASE 1\r\nEND"));
            Assert.Equal(XsSyntaxKind.None, plain.BeginKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, plain.End.TrailingToken.Kind());
            Assert.Equal(XsSyntaxKind.DO, Assert.IsType<SwitchStatementSyntax>(OnlyStatement(Options("VO"), "DO SWITCH n\r\nCASE 1\r\nEND")).BeginKeyword.Kind());
        }

        /// <summary>
        /// CASE lines of a DO CASE inside a SWITCH section are the DO CASE's clauses while the DO CASE is open;
        /// after its ENDCASE the next CASE is the SWITCH's again. The same the other way round: a SWITCH inside a DO CASE clause.
        /// </summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void Switch_WithDoCaseInside(string dialect)
        {
            var statement = Assert.IsType<SwitchStatementSyntax>(OnlyStatement(Options(dialect),
                "SWITCH n\r\nCASE 1\r\nDO CASE\r\nCASE a\r\nx()\r\nCASE b\r\nOTHERWISE\r\ny()\r\nENDCASE\r\nCASE 2\r\nz()\r\nOTHERWISE\r\nEND SWITCH"));
            Assert.Equal("SWITCH Name Case Literal(1) Case Literal(1) Otherwise(0) END SWITCH", TreeDump.Shape(statement));
            var doCase = Assert.IsType<DoCaseStatementSyntax>(statement.Sections[0].Block.Statements.Single());
            Assert.Equal(2, doCase.CaseClauses.Count);
            Assert.NotNull(doCase.OtherwiseClause);
            Assert.Equal(XsSyntaxKind.ENDCASE, doCase.End.EndKeyword.Kind());

            var outer = Assert.IsType<DoCaseStatementSyntax>(OnlyStatement(Options(dialect),
                "DO CASE\r\nCASE a\r\nSWITCH n\r\nCASE 1\r\nx()\r\nOTHERWISE\r\nEND SWITCH\r\nCASE b\r\nENDCASE"));
            Assert.Equal(2, outer.CaseClauses.Count);
            var inner = Assert.IsType<SwitchStatementSyntax>(outer.CaseClauses[0].Statements.Statements.Single());
            Assert.Equal("SWITCH Name Case Literal(1) Otherwise(0) END SWITCH", TreeDump.Shape(inner));

            // a lone END inside the DO CASE closes the DO CASE (END CASE?), the SWITCH keeps its END SWITCH
            var lone = Assert.IsType<SwitchStatementSyntax>(OnlyStatement(Options(dialect),
                "SWITCH n\r\nCASE 1\r\nDO CASE\r\nCASE a\r\nEND\r\nCASE 2\r\nEND SWITCH"));
            Assert.Equal("SWITCH Name Case Literal(1) Case Literal(0) END SWITCH", TreeDump.Shape(lone));
        }

        /// <summary>
        /// (Documented in <c>IsSwitchStatementStart</c>.) <c>switch(x)</c> is a call, unless the next
        /// line is a CASE or OTHERWISE line (ANTLR's prediction takes the switchStmt there). As the last statement of a DO CASE clause
        /// followed by <c>CASE b</c> or OTHERWISE it therefore becomes a SWITCH that takes the DO CASE's next clause as its own section
        /// (the clause lines belong to the SWITCH, the DO CASE keeps one clause), and the SWITCH has no END: one diagnostic at the
        /// ENDCASE line, the same in both modes. Followed by ENDCASE (or any other line) it stays a call.
        /// </summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void Switch_AsLastStatementOfDoCaseClause_TakesTheNextClause(string dialect)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                foreach (var next in new[] { "CASE b", "OTHERWISE" })
                {
                    var src = "FUNCTION F() AS VOID\r\nDO CASE\r\nCASE a\r\nswitch(x)\r\n" + next + "\r\ny()\r\nENDCASE\r\nRETURN\r\n";
                    var tree = Parse(src, Options(dialect), mode);
                    Assert.Equal(src, tree.Root.ToFullString());
                    var body = Body(tree);
                    Assert.Equal(new[] { XsSyntaxKind.DoCaseStatement, XsSyntaxKind.ReturnStatement }, body.Select(s => s.Kind()));
                    var doCase = (DoCaseStatementSyntax)body[0];
                    Assert.Equal(XsSyntaxKind.ENDCASE, doCase.End.EndKeyword.Kind());
                    Assert.Single(doCase.CaseClauses);
                    Assert.Null(doCase.OtherwiseClause);
                    var inner = Assert.IsType<SwitchStatementSyntax>(doCase.CaseClauses[0].Statements.Statements.Single());
                    Assert.Equal(next == "CASE b" ? "SWITCH Paren[Name] Case Name(1) END?" : "SWITCH Paren[Name] Otherwise(1) END?", TreeDump.Shape(inner));
                    Assert.True(inner.End.EndKeyword.IsMissing);
                    var diagnostic = Assert.Single(tree.GetParseDiagnostics());
                    Assert.Equal((src.IndexOf("ENDCASE", StringComparison.Ordinal), 0), (diagnostic.Location.SourceSpan.Start, diagnostic.Location.SourceSpan.Length));
                }

                // behind the call comes the end of the DO CASE: switch(x) is an invocation, no diagnostic
                var call = "FUNCTION F() AS VOID\r\nDO CASE\r\nCASE a\r\nswitch(x)\r\nENDCASE\r\nRETURN\r\n";
                var callTree = Parse(call, Options(dialect), mode);
                Assert.Empty(callTree.GetParseDiagnostics());
                var clause = ((DoCaseStatementSyntax)Body(callTree)[0]).CaseClauses.Single();
                Assert.Equal("Invocation[Name, Args(1)]", TreeDump.Shape(Assert.IsType<ExpressionStatementSyntax>(clause.Statements.Statements.Single()).Expressions.Single()));
            }
        }

        public static IEnumerable<object[]> BlockForms() => WithDialects(new (string, string)[]
        {
            ("BEGIN LOCK o\r\nx()\r\nEND LOCK", "LockStatement[Name](1) END LOCK"),
            ("BEGIN LOCK SELF:_lock\r\nEND", "LockStatement[MemberAccess(:)[Name, Name]](0) END"),
            ("BEGIN USING VAR f := Foo{}\r\nx()\r\nEND USING", "UsingStatement[VAR f := ObjectCreation[Name, Args(0)]](1) END USING"),
            ("BEGIN USING LOCAL f := Foo{} AS Foo\r\nx()\r\nEND", "UsingStatement[LOCAL f := ObjectCreation[Name, Args(0)] AS Id(Foo)](1) END"),
            ("BEGIN USING LOCAL IMPLIED f := Foo{}\r\nEND USING", "UsingStatement[LOCAL IMPLIED f := ObjectCreation[Name, Args(0)]](0) END USING"),
            ("BEGIN USING VAR a := Foo{}, b := Bar{1}\r\nEND USING", "UsingStatement[VAR a := ObjectCreation[Name, Args(0)], b := ObjectCreation[Name, Args(1)]](0) END USING"),
            ("BEGIN USING oStream\r\nx()\r\nEND", "UsingStatement[Name](1) END"),
            ("BEGIN USING AWAIT VAR f := Foo{}\r\nEND USING", "UsingStatement AWAIT[VAR f := ObjectCreation[Name, Args(0)]](0) END USING"),
            ("BEGIN FIXED LOCAL p := @a AS INT PTR\r\nx()\r\nEND FIXED", "FixedStatement[LOCAL p := Unary(@)[Name] AS Pointer(INT)](1) END FIXED"),
            ("BEGIN FIXED VAR p := @a\r\nEND", "FixedStatement[VAR p := Unary(@)[Name]](0) END"),
            ("BEGIN SCOPE\r\nLOCAL x := 1 AS INT\r\nEND SCOPE", "ScopeStatement(1) END SCOPE"),
            ("BEGIN CHECKED\r\nx()\r\nEND CHECKED", "CheckedStatement(1) END CHECKED"),
            ("BEGIN UNCHECKED\r\nx()\r\nEND", "UncheckedStatement(1) END"),
            ("BEGIN UNSAFE\r\nx()\r\nEND UNSAFE", "UnsafeStatement(1) END UNSAFE"),
            ("BEGIN SCOPE\r\nx()\r\nEND CHECKED", "ScopeStatement(1) END CHECKED"),       // END (blockTokens)?: any of the four
            ("begin lock o\r\nbegin scope\r\nend\r\nend lock", "LockStatement[Name](1) END LOCK"),
        });

        [Theory, MemberData(nameof(BlockForms))]
        public void Block_Forms(string dialect, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text)));
        }

        [Theory, MemberData(nameof(BlockForms))]
        public void Block_Forms_CompilerMode(string dialect, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text, XsParseMode.Compiler)));
        }

        [Fact]
        public void Block_Fields()
        {
            var lockStatement = Assert.IsType<BlockStatementSyntax>(OnlyStatement(Options("Core"), "BEGIN LOCK o\r\nx()\r\nEND LOCK"));
            Assert.Equal(XsSyntaxKind.LockStatement, lockStatement.Kind());
            Assert.Equal(XsSyntaxKind.BEGIN, lockStatement.BeginKeyword.Kind());
            Assert.Equal(XsSyntaxKind.LOCK, lockStatement.Keyword.Kind());
            Assert.Equal(XsSyntaxKind.None, lockStatement.AwaitKeyword.Kind());
            Assert.Equal("Name", TreeDump.Shape(lockStatement.Expression));
            Assert.Null(lockStatement.Declaration);
            Assert.Equal(XsSyntaxKind.EOS, lockStatement.Eos.Kind());
            Assert.Single(lockStatement.Block.Statements);
            Assert.Equal(XsSyntaxKind.LOCK, lockStatement.End.TrailingToken.Kind());

            var usingStatement = Assert.IsType<BlockStatementSyntax>(OnlyStatement(Options("Core"), "BEGIN USING LOCAL f := Foo{}, g := Foo{} AS Foo\r\nEND"));
            Assert.Equal(XsSyntaxKind.UsingStatement, usingStatement.Kind());
            Assert.Null(usingStatement.Expression);
            var declaration = usingStatement.Declaration!;
            Assert.Equal(XsSyntaxKind.VariableDeclaration, declaration.Kind());
            Assert.Equal(XsSyntaxKind.LOCAL, declaration.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, declaration.VarKeyword.Kind());
            Assert.Equal(new[] { "f", "g" }, declaration.Declarators.Select(d => d.Identifier.Text));
            Assert.All(declaration.Declarators, d => Assert.Null(d.Type));          // the type is the declaration's
            Assert.All(declaration.Declarators, d => Assert.Equal(XsSyntaxKind.ASSIGN_OP, d.AssignToken.Kind()));
            Assert.Equal(XsSyntaxKind.AS, declaration.AsKeyword.Kind());
            Assert.Equal("Id(Foo)", TreeDump.Shape(declaration.Type));

            var implied = Assert.IsType<BlockStatementSyntax>(OnlyStatement(Options("Core"), "BEGIN USING VAR f := Foo{}\r\nEND")).Declaration!;
            Assert.Equal(XsSyntaxKind.None, implied.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.VAR, implied.VarKeyword.Kind());
            Assert.Null(implied.Type);

            foreach (var (keyword, kind) in new[] { ("SCOPE", XsSyntaxKind.ScopeStatement), ("CHECKED", XsSyntaxKind.CheckedStatement),
                ("UNCHECKED", XsSyntaxKind.UncheckedStatement), ("UNSAFE", XsSyntaxKind.UnsafeStatement) })
            {
                var block = Assert.IsType<BlockStatementSyntax>(OnlyStatement(Options("VO"), "BEGIN " + keyword + "\r\nEND " + keyword));
                Assert.Equal(kind, block.Kind());
                Assert.Null(block.Expression);
                Assert.Null(block.Declaration);
                Assert.Equal(keyword, block.End.TrailingToken.Text);
            }
        }

        public static IEnumerable<object[]> WithForms() => WithDialects(new (string, string)[]
        {
            ("WITH o\r\n:Name := 1\r\n? .Length\r\nEND WITH", "With[Name](2) END WITH"),
            ("WITH o AS Foo\r\n:Items:Add(1)\r\nEND", "With[Name] AS Id(Foo)(1) END"),
            ("WITH SELF:oItem\r\nWITH oOther\r\n:x := .y\r\nEND WITH\r\nEND WITH", "With[MemberAccess(:)[Name, Name]](1) END WITH"),
            // a nested WITH on an implicit member (C969): the blank after WITH makes it the statement, not 'with.Length'
            ("WITH c\r\n? .Length\r\nWITH .Length\r\n? .ToString()\r\nEND WITH\r\nWITH :Items\r\nEND\r\nEND WITH", "With[Name](3) END WITH"),
        });

        [Theory, MemberData(nameof(WithForms))]
        public void With_Forms(string dialect, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text)));
        }

        [Theory, MemberData(nameof(WithForms))]
        public void With_Forms_CompilerMode(string dialect, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text, XsParseMode.Compiler)));
        }

        /// <summary>
        /// In Compiler mode WITH followed by ':', '.' or '(' is the WITH statement only when
        /// an END line for it follows, as ANTLR's full-context prediction decides (probes a04..a07): with :x := 1 without END WITH is
        /// the assignment to with:x, also behind a closed WITH; WITH (o) with its END WITH is a WITH on the parenthesized o, WITH (o)
        /// alone the call with(o). Ide mode keeps the blank rule (with :x := 1 is a WITH with a missing END there).
        /// </summary>
        [Fact]
        public void With_Ambiguous_CompilerMode()
        {
            foreach (var dialect in Dialects)
            {
                var options = Options(dialect);
                Assert.Equal("Assignment[MemberAccess(:)[Name, Name], Literal]",
                    TreeDump.Shape(Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(options, "with :x := 1", XsParseMode.Compiler)).Expressions.Single()));
                var after = Parse("FUNCTION F() AS VOID\r\nWITH o\r\n:x := 1\r\nEND WITH\r\nwith :x := 1\r\nRETURN\r\n", options, XsParseMode.Compiler);
                Assert.Empty(after.GetParseDiagnostics());
                Assert.Equal(new[] { XsSyntaxKind.WithStatement, XsSyntaxKind.ExpressionStatement, XsSyntaxKind.ReturnStatement }, Body(after).Select(s => s.Kind()));
                Assert.Equal("With[Paren[Name]](1) END WITH", TreeDump.Shape(OnlyStatement(options, "WITH (o)\r\n:x := 1\r\nEND WITH", XsParseMode.Compiler)));
                Assert.Equal("With[Paren[Name]](1) END WITH", TreeDump.Shape(OnlyStatement(options, "WITH(o)\r\n:x := 1\r\nEND WITH", XsParseMode.Compiler)));
                Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(options, "WITH (o)", XsParseMode.Compiler));
                // inside an open WITH its END WITH is taken by the outer WITH, not by an ambiguous line
                var nested = Parse("FUNCTION F() AS VOID\r\nWITH o\r\nwith:x := 1\r\nEND WITH\r\n", options, XsParseMode.Compiler);
                Assert.Empty(nested.GetParseDiagnostics());
                Assert.Equal("With[Name](1) END WITH", TreeDump.Shape(Assert.Single(Body(nested))));
                // Ide mode: unchanged (the blank decides)
                var ide = Parse("FUNCTION F() AS VOID\r\nwith :x := 1\r\nRETURN\r\n", options);
                Assert.Equal(XsSyntaxKind.WithStatement, Body(ide)[0].Kind());
                Assert.NotEmpty(ide.GetParseDiagnostics());
            }
        }

        /// <summary>
        /// XSharp.g4 #accessMember, second alternative: ':Name' and '.Name' start a primary expression; postfix operators
        /// continue it. ENDWITH closes the WITH where the compiler's lexer makes it a keyword (FoxPro).
        /// </summary>
        [Fact]
        public void With_ImplicitMembers()
        {
            foreach (var dialect in Dialects)
            {
                var with = Assert.IsType<WithStatementSyntax>(OnlyStatement(Options(dialect), "WITH o\r\n:Name := 1\r\n? .Length\r\n:Items:Add(:Count)\r\nEND WITH"));
                Assert.Equal(XsSyntaxKind.WithStatement, with.Kind());
                Assert.Equal(XsSyntaxKind.WITH, with.WithKeyword.Kind());
                Assert.Equal(XsSyntaxKind.None, with.AsKeyword.Kind());
                Assert.Null(with.Type);
                Assert.Equal(XsSyntaxKind.WITH, with.End.TrailingToken.Kind());
                var statements = with.Block.Statements;
                Assert.Equal("Assignment[ImplicitMember(:)[Name], Literal]", TreeDump.Shape(((ExpressionStatementSyntax)statements[0]).Expressions.Single()));
                Assert.Equal("?[ImplicitMember(.)[Name]]", TreeDump.Shape(statements[1]));
                Assert.Equal("Invocation[MemberAccess(:)[ImplicitMember(:)[Name], Name], Args(1)]", TreeDump.Shape(((ExpressionStatementSyntax)statements[2]).Expressions.Single()));
                var member = Assert.IsType<ImplicitMemberAccessExpressionSyntax>(((AssignmentExpressionSyntax)((ExpressionStatementSyntax)statements[0]).Expressions.Single()).Left);
                Assert.Equal(XsSyntaxKind.ImplicitMemberAccessExpression, member.Kind());
                Assert.Equal(XsSyntaxKind.COLON, member.OperatorToken.Kind());
                Assert.Equal("Name", Assert.IsType<NameExpressionSyntax>(member.Name).Identifier.Text);
            }

            var fox = Assert.IsType<WithStatementSyntax>(OnlyStatement(DialectOptions(XSharpDialect.FoxPro), "WITH o\r\n:Name := 1\r\nENDWITH"));
            Assert.Equal(XsSyntaxKind.ENDWITH, fox.End.EndKeyword.Kind());
            Assert.Single(fox.Block.Statements);

            // Core lexes ENDWITH as a name (as the compiler): the WITH has a missing END
            var core = Parse("FUNCTION F() AS VOID\r\nWITH o\r\nENDWITH\r\n", Options("Core"));
            var unclosed = Assert.IsType<WithStatementSyntax>(Body(core).Single());
            Assert.True(unclosed.End.EndKeyword.IsMissing);
        }

        /// <summary>
        /// SWITCH and WITH are soft keywords; a name that continues an expression stays an expression statement
        /// (switch[1] := 2, with:Value, switch(x)). SWITCH (n) is the statement when a CASE or OTHERWISE line follows, as ANTLR's
        /// prediction decides; WITH followed by a blank and ':' / '.' is a nested WITH (With_Forms). A stray CASE / OTHERWISE
        /// outside its owner stays opaque.
        /// </summary>
        [Fact]
        public void SoftKeywords_StayExpressions()
        {
            foreach (var dialect in Dialects)
            {
                foreach (var text in new[] { "switch[1] := 2", "switch := 1", "switch:Foo()", "switch(x)", "with:Value", "with := 1", "with[1] := 2",
                    "with(x)", "with.Value := 1", "with:Foo()" })
                {
                    Assert.True(OnlyStatement(Options(dialect), text) is ExpressionStatementSyntax, dialect + ": " + text);
                }
                // REPEAT is a hard keyword (XSharp.g4 keywordvo, a keyword at the start of a line). As for EXIT, LOOP, BREAK,
                // THROW, in Ide mode a REPEAT that continues an expression is read as a name, the line is an expression statement;
                // Compiler mode keeps ANTLR's error. A REPEAT line followed by EOS is still the REPEAT statement.
                foreach (var text in new[] { "repeat(3)", "repeat := 1", "repeat:Foo()", "repeat[1] := 2" })
                {
                    var statement = Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(Options(dialect), text));
                    var name = Assert.IsType<NameExpressionSyntax>(statement.Expressions.Single().DescendantNodesAndSelf().OfType<NameExpressionSyntax>().First());
                    Assert.Equal(XsSyntaxKind.REPEAT, name.Identifier.Kind());
                    var src = "FUNCTION F() AS VOID\r\n" + text + "\r\nx := 1\r\n";
                    var compiler = Parse(src, Options(dialect), XsParseMode.Compiler);
                    Assert.Equal(src, compiler.Root.ToFullString());
                    Assert.NotEmpty(compiler.GetParseDiagnostics());
                    Assert.DoesNotContain(Body(compiler), s => s.Kind() == XsSyntaxKind.RepeatStatement);
                }
                var repeat = Parse("FUNCTION F() AS VOID\r\nrepeat(3)\r\nx := 1\r\n", Options(dialect));
                Assert.Equal(new[] { XsSyntaxKind.ExpressionStatement, XsSyntaxKind.ExpressionStatement }, Body(repeat).Select(s => s.Kind()));
                Assert.IsType<RepeatStatementSyntax>(OnlyStatement(Options(dialect), "REPEAT\r\nx()\r\nUNTIL TRUE"));
                var tree = Parse("FUNCTION F() AS VOID\r\nswitch(x)\r\nx := 1\r\n", Options(dialect));
                Assert.Empty(tree.GetParseDiagnostics());
                Assert.All(Body(tree), s => Assert.Equal(XsSyntaxKind.ExpressionStatement, s.Kind()));
                Assert.IsType<SwitchStatementSyntax>(OnlyStatement(Options(dialect), "SWITCH (n)\r\nOTHERWISE\r\nEND"));
            }
            var stray = Parse("FUNCTION F() AS VOID\r\nCASE 1\r\nOTHERWISE\r\n", Options("Core"));
            Assert.All(Body(stray), s => Assert.Equal(XsSyntaxKind.UdcStatement, s.Kind()));
        }

        /// <summary>
        /// A block with a missing END stops at the terminator of an enclosing block and at the next member; every
        /// END closes the innermost open block, nothing is swallowed and the text round-trips.
        /// </summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void MissingEnd_DoesNotSwallow(string dialect)
        {
            // SWITCH without END SWITCH in a class method: the next METHOD is a member of the class
            var src = "CLASS C\r\nMETHOD M() AS VOID\r\nSWITCH n\r\nCASE 1\r\nx()\r\nMETHOD N() AS VOID\r\nRETURN\r\nEND CLASS\r\n";
            var tree = Parse(src, Options(dialect));
            Assert.Equal(src, tree.Root.ToFullString());
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "M", "N" }, type.Members.Cast<MethodDeclarationSyntax>().Select(m => m.Identifier.Text));
            Assert.False(type.End!.EndKeyword.IsMissing);
            var unclosed = Assert.IsType<SwitchStatementSyntax>(((MethodDeclarationSyntax)type.Members[0]).Body!.Statements.Single());
            Assert.True(unclosed.End.EndKeyword.IsMissing);
            Assert.Single(unclosed.Sections);
            Assert.Single(tree.GetParseDiagnostics());

            // IF a / BEGIN LOCK o / x() / ENDIF: the IF keeps its ENDIF, the BEGIN LOCK has a missing end
            src = "FUNCTION F() AS VOID\r\nIF a\r\nBEGIN LOCK o\r\nx()\r\nENDIF\r\nRETURN\r\n";
            tree = Parse(src, Options(dialect));
            var body = Body(tree);
            Assert.Equal(new[] { XsSyntaxKind.IfStatement, XsSyntaxKind.ReturnStatement }, body.Select(s => s.Kind()));
            var lockStatement = Assert.IsType<BlockStatementSyntax>(((IfStatementSyntax)body[0]).Statements.Statements.Single());
            Assert.True(lockStatement.End.EndKeyword.IsMissing);
            var diagnostic = Assert.Single(tree.GetParseDiagnostics());
            Assert.Equal(src.IndexOf("ENDIF", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);

            // a section of a SWITCH without END inside a FOR: NEXT closes the FOR, the SWITCH has a missing end
            src = "FUNCTION F() AS VOID\r\nFOR i := 1 TO 3\r\nSWITCH i\r\nCASE 1\r\nx()\r\nNEXT\r\nRETURN\r\n";
            tree = Parse(src, Options(dialect));
            var loop = Assert.IsType<ForStatementSyntax>(Body(tree)[0]);
            Assert.Equal(XsSyntaxKind.NEXT, loop.End.EndKeyword.Kind());
            Assert.Equal("SWITCH Name Case Literal(1) END?", TreeDump.Shape(loop.Statements.Statements.Single()));

            // lone ENDs close the innermost block: SWITCH in BEGIN LOCK in WITH, each with a lone END
            src = "FUNCTION F() AS VOID\r\nWITH o\r\nBEGIN LOCK o\r\nSWITCH n\r\nCASE 1\r\nEND\r\nEND\r\nEND\r\nRETURN\r\n";
            tree = Parse(src, Options(dialect));
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.Equal(new[] { XsSyntaxKind.WithStatement, XsSyntaxKind.ReturnStatement }, Body(tree).Select(s => s.Kind()));
            var with = (WithStatementSyntax)Body(tree)[0];
            Assert.Equal("With[Name](1) END", TreeDump.Shape(with));
            Assert.Equal("LockStatement[Name](1) END", TreeDump.Shape(with.Block.Statements.Single()));

            // END SWITCH inside a BEGIN USING whose END is missing: the SWITCH takes it, the USING ends at the next member
            src = "FUNCTION F() AS VOID\r\nBEGIN USING VAR f := Foo{}\r\nSWITCH n\r\nCASE 1\r\nEND SWITCH\r\nFUNCTION G() AS VOID\r\n";
            tree = Parse(src, Options(dialect));
            Assert.Equal(2, tree.Root.Members.Count);
            var usingStatement = Assert.IsType<BlockStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]).Body.Statements.Single());
            Assert.True(usingStatement.End.EndKeyword.IsMissing);
            Assert.Equal("SWITCH Name Case Literal(0) END SWITCH", TreeDump.Shape(usingStatement.Block.Statements.Single()));

            // a nested SWITCH line (its kind is SWITCH, as is END SWITCH's) does not end a section
            var nested = Assert.IsType<SwitchStatementSyntax>(OnlyStatement(Options(dialect), "SWITCH a\r\nCASE 1\r\nSWITCH b\r\nCASE 2\r\nEND SWITCH\r\nEND SWITCH"));
            Assert.Equal("SWITCH Name Case Literal(1) END SWITCH", TreeDump.Shape(nested));
            // the same for USING lines (USING VAR x := ... declares a local) inside BEGIN USING
            var usingVar = Assert.IsType<BlockStatementSyntax>(OnlyStatement(Options(dialect), "BEGIN USING o\r\nUSING VAR x := Foo{}\r\nEND USING"));
            Assert.Single(usingVar.Block.Statements);
            Assert.Equal(XsSyntaxKind.USING, usingVar.End.TrailingToken.Kind());
        }

        /// <summary>
        /// A SWITCH needs at least one section (XSharp.g4 674..676 (SwitchBlock+=switchBlock)+). Without
        /// one the parser adds a missing CASE section (missing CASE, missing name, missing EOS, empty block) in front of the END line,
        /// in both modes: two diagnostics at the END line ('CASE' and identifier expected, as REPEAT without UNTIL), the
        /// END line still closes the SWITCH and the IDE block gets no child for the missing CASE. ANTLR reports an error too (oracle).
        /// </summary>
        [Theory]
        [InlineData("Core", "SWITCH n\r\nEND SWITCH")]
        [InlineData("VO", "BEGIN SWITCH n\r\nEND")]
        [InlineData("Core", "DO SWITCH n\r\nEND SWITCH")]
        public void Switch_WithoutSections_HasMissingSection(string dialect, string lines)
        {
            var src = "FUNCTION F(n AS INT) AS VOID\r\n" + lines + "\r\nRETURN\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, Options(dialect), mode);
                var body = Body(tree);
                Assert.Equal(new[] { XsSyntaxKind.SwitchStatement, XsSyntaxKind.ReturnStatement }, body.Select(s => s.Kind()));
                var statement = (SwitchStatementSyntax)body[0];
                Assert.False(statement.End.EndKeyword.IsMissing);
                var section = Assert.Single(statement.Sections);
                Assert.Equal(XsSyntaxKind.CaseSwitchSection, section.Kind());
                Assert.True(section.CaseKeyword.IsMissing);
                Assert.True(Assert.IsType<NameExpressionSyntax>(section.Value).Identifier.IsMissing);
                Assert.True(section.Eos.IsMissing);
                Assert.Empty(section.Block.Statements);
                var diagnostics = tree.GetParseDiagnostics();
                Assert.Equal(2, diagnostics.Length);
                Assert.All(diagnostics, d => Assert.Equal(src.IndexOf("END", StringComparison.Ordinal), d.Location.SourceSpan.Start));
                Assert.Contains("CASE", diagnostics[0].GetMessage());
            }
            var block = Adapt(src, dialect).Blocks.Single();
            Assert.True(block.Closed);
            Assert.Contains(block.Children, c => c.Token.Type == "END");
            Assert.DoesNotContain(block.Children, c => c.Token.Type == "CASE");

            var oracle = XsOracle.Check(src, "", dialect);
            Assert.Equal(OracleVerdict.Error, oracle.Antlr);
            Assert.Equal(OracleVerdict.Error, oracle.New);
        }

        /// <summary>Truncated forms never throw, keep the text and give a diagnostic.</summary>
        [Theory]
        [InlineData("SWITCH")]
        [InlineData("SWITCH n\nCASE")]
        [InlineData("SWITCH n\nCASE x AS")]
        [InlineData("BEGIN LOCK")]
        [InlineData("BEGIN USING VAR f :=")]
        [InlineData("BEGIN FIXED")]
        [InlineData("WITH")]
        [InlineData("WITH o\n:")]
        public void Truncated_HaveDiagnostics(string lines)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var src = "FUNCTION F() AS VOID\n" + lines;
                var tree = Parse(src, Options("Core"), mode);
                Assert.Equal(src, tree.Root.ToFullString());
                Assert.NotEmpty(tree.GetParseDiagnostics());
                Assert.DoesNotContain(Body(tree), s => s.Kind() == XsSyntaxKind.UdcStatement);
            }
        }

        // ---- IDE adapter ----

        private static IdeFile Adapt(string src, string dialect = "Core")
            => XsIdeAdapter.Build(src, "f.prg", new IdeOptions { Dialect = dialect, Blocks = true, Locals = true });

        private static string Describe(IdeBlock block)
            => block.Keyword + "@" + block.Token.Line + ":" + string.Join(",", block.Children.Select(c => c.Keyword + "/" + c.Token.Type + "@" + c.Token.Line));

        /// <summary>
        /// One block per statement as XsParser builds it (values from the statements_switch golden): CASE and OTHERWISE are
        /// middle children of the SWITCH, END SWITCH / END LOCK / ... add both tokens, a lone END one; the two-word starts
        /// (BEGIN SWITCH, DO SWITCH, BEGIN LOCK, ...) list their second token as the first child (Q8). SWITCH is no jump target:
        /// EXIT in a SWITCH section is a child of the loop around it.
        /// </summary>
        [Fact]
        public void Adapter_Blocks()
        {
            var file = Adapt("FUNCTION F(n AS INT, o AS OBJECT) AS VOID\nSWITCH n\nCASE 1\nOTHERWISE\nEND SWITCH\nBEGIN SWITCH n\nCASE x AS STRING\nEND\n"
                + "DO SWITCH n\nCASE 2\nEND SWITCH\nBEGIN LOCK o\nEND LOCK\nBEGIN USING VAR f := Foo{}\nEND\nBEGIN FIXED LOCAL p := @n AS INT PTR\nEND FIXED\n"
                + "BEGIN SCOPE\nEND SCOPE\nBEGIN CHECKED\nEND\nBEGIN UNCHECKED\nEND UNCHECKED\nBEGIN UNSAFE\nEND UNSAFE\nWITH o\nEND WITH\n"
                + "FOR i := 1 TO 2\nSWITCH i\nCASE 1\nEXIT\nEND\nNEXT\n", "VO");
            Assert.Equal(new[]
            {
                "Switch@1:Case/CASE@2,Otherwise/OTHERWISE@3,End Switch/END@4,End Switch/SWITCH@4",
                "Begin Switch@5:Begin Switch/SWITCH@5,Case/CASE@6,End/END@7",
                "Do Switch@8:Do Switch/SWITCH@8,Case/CASE@9,End Switch/END@10,End Switch/SWITCH@10",
                "Begin Lock@11:Begin Lock/LOCK@11,End Lock/END@12,End Lock/LOCK@12",
                "Begin Using@13:Begin Using/USING@13,End/END@14",
                "Begin Fixed@15:Begin Fixed/FIXED@15,End Fixed/END@16,End Fixed/FIXED@16",
                "Begin Scope@17:Begin Scope/SCOPE@17,End Scope/END@18,End Scope/SCOPE@18",
                "Begin Checked@19:Begin Checked/CHECKED@19,End/END@20",
                "Begin Unchecked@21:Begin Unchecked/UNCHECKED@21,End Unchecked/END@22,End Unchecked/UNCHECKED@22",
                "Begin Unsafe@23:Begin Unsafe/UNSAFE@23,End Unsafe/END@24,End Unsafe/UNSAFE@24",
                "With@25:End With/END@26,End With/WITH@26",
                "For@27:Exit/EXIT@30,Next/NEXT@32",
                "Switch@28:Case/CASE@29,End/END@31",
            }, file.Blocks.Select(Describe));
            Assert.All(file.Blocks, b => Assert.True(b.Closed));
            Assert.All(file.Blocks.Where(b => b.Keyword != "For"), b => Assert.False(b.CanJump));
        }

        /// <summary>
        /// Q56: XsParser closes a WITH only with END WITH (FormattingRules WITH,END WITH has no '?'), so a lone END adds no child
        /// and the block stays open; the adapter takes it as the WITH's END child as XSharp.g4 allows (END WITH?), and the IF
        /// around it keeps its ENDIF.
        /// </summary>
        [Fact]
        public void Adapter_WithClosedByLoneEnd()
        {
            var file = Adapt("FUNCTION F(o AS OBJECT, a AS LOGIC) AS VOID\nIF a\nWITH o\n:Name := 1\nEND\nENDIF\n");
            Assert.Equal(new[] { "If@1:Endif/ENDIF@5", "With@2:End/END@4" }, file.Blocks.Select(Describe));
        }

        /// <summary>
        /// Locals: CASE x AS T (XsParser.ParseBlockMiddle, ParseForInlineLocals) is a local of type T, its span from the name to
        /// the type. Q55: the declarations of BEGIN USING and BEGIN FIXED declare their names as the compiler does (XsParser
        /// declares none; its ParseForLocalDeclaration handles BEGIN USING but is only called for FOR and FOREACH): VAR / IMPLIED
        /// as for FOR VAR (TypeName and Expression the initializer's text, span from the name), LOCAL as for FOR LOCAL (span from
        /// LOCAL) with the declaration's type. BEGIN USING expr declares nothing.
        /// </summary>
        [Fact]
        public void Adapter_Locals()
        {
            var file = Adapt("FUNCTION F(o AS OBJECT, a AS INT) AS VOID\nSWITCH o\nCASE s AS STRING\nCASE i AS INT WHEN i > 0\nCASE 1\nEND\n"
                + "BEGIN USING VAR f := Foo{}\nEND\nBEGIN USING LOCAL r := Foo{} AS Foo\nEND\nBEGIN FIXED LOCAL p := @a AS INT PTR\nEND\n"
                + "BEGIN USING oStream\nEND\nBEGIN USING LOCAL IMPLIED g := Bar{}, h := Bar{}\nEND\n");
            var locals = file.LocalsByEntity["|Function|F|0"];
            Assert.Equal(new[]
            {
                "s STRING As - 2:5-2:15",
                "i INT As - 3:5-3:12",
                "f Foo{} Var Foo{} 6:16-6:25",
                "r Foo As Foo{} 8:12-8:34",
                "p INT PTR As @a 10:12-10:35",
                "g Bar{} Var Bar{} 14:26-14:35",
                "h Bar{} Var Bar{} 14:38-14:47",
            }, locals.Select(l => $"{l.Name} {l.TypeName} {l.LocalKind} {l.Expression ?? "-"} {l.Span.StartLine}:{l.Span.StartColumn}-{l.Span.EndLine}:{l.Span.EndColumn}"));
        }

        /// <summary>
        /// statements_switch_q55_q56: the Q55/Q56 fixture-allowlist entries accept the differing locals and blocks of that file
        /// (the format has no key for them), so the new side is pinned here: the BEGIN USING / BEGIN FIXED locals (Q55) and the
        /// lone END of the WITH as its END child with the IF keeping its ENDIF (Q56).
        /// </summary>
        [Fact]
        public void QuirkFixture_NewSide()
        {
            var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, "statements_switch_q55_q56.prg");
            var file = XsIdeAdapter.Build(System.IO.File.ReadAllText(path), "f.prg", new IdeOptions { Dialect = "Core", Blocks = true, Locals = true });
            Assert.Equal(new[] { "Res|Method|Run|0: f, r, p, g", "|Function|Fill|0: " },
                file.LocalsByEntity.OrderBy(p => p.Key, StringComparer.Ordinal).Select(p => p.Key + ": " + string.Join(", ", p.Value.Select(l => l.Name))));
            Assert.Equal(new[] { "If:Endif", "With:End" },
                file.Blocks.Where(b => b.Keyword is "If" or "With").Select(b => b.Keyword + ":" + string.Join(",", b.Children.Select(c => c.Keyword))));
        }

        /// <summary>The IDE fixtures parse without diagnostics and without opaque statements, every new kind occurs.</summary>
        [Fact]
        public void Fixtures_HaveNoOpaqueStatements()
        {
            var kinds = new HashSet<XsSyntaxKind>();
            foreach (var name in new[] { "statements_switch", "statements_switch_q55_q56" })
            {
                var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
                var tree = Parse(System.IO.File.ReadAllText(path), Options("Core"));
                Assert.Empty(tree.GetParseDiagnostics());
                kinds.UnionWith(tree.Root.DescendantNodes().Select(n => (XsSyntaxKind)n.RawKind));
            }
            Assert.DoesNotContain(XsSyntaxKind.UdcStatement, kinds);
            foreach (var kind in new[]
            {
                XsSyntaxKind.SwitchStatement, XsSyntaxKind.CaseSwitchSection, XsSyntaxKind.TypeCaseSwitchSection, XsSyntaxKind.OtherwiseSwitchSection,
                XsSyntaxKind.LockStatement, XsSyntaxKind.UsingStatement, XsSyntaxKind.FixedStatement, XsSyntaxKind.ScopeStatement,
                XsSyntaxKind.CheckedStatement, XsSyntaxKind.UncheckedStatement, XsSyntaxKind.UnsafeStatement, XsSyntaxKind.VariableDeclaration,
                XsSyntaxKind.WithStatement, XsSyntaxKind.ImplicitMemberAccessExpression,
            })
            {
                Assert.Contains(kind, kinds);
            }
        }
    }
}
