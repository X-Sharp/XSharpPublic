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
    /// TRY / CATCH / FINALLY (XSharp.g4 661..664 tryStmt, catchBlock), BEGIN SEQUENCE / RECOVER (636..640 seqStmt,
    /// recoverBlock) and REPEAT / UNTIL (644..647 repeatStmt) in both parse modes, their recovery when an END is missing, and
    /// the IDE blocks and locals the adapter builds from them. Core and VO options.
    /// </summary>
    public class ParserTryStatementTests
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

        public static IEnumerable<object[]> Forms()
        {
            var forms = new (string Text, string Shape)[]
            {
                ("TRY\r\nx()\r\nCATCH\r\ny()\r\nEND TRY", "Try(1) Catch(1) END TRY"),
                ("TRY\r\nx()\r\nCATCH e AS Exception\r\nEND TRY", "Try(1) Catch e AS Id(Exception)(0) END TRY"),
                ("TRY\r\nCATCH e AS IOException WHEN e:HResult == 1\r\ny()\r\nEND TRY",
                    "Try(0) Catch e AS Id(IOException) WHEN Binary(==)[MemberAccess(:)[Name, Name], Literal](1) END TRY"),
                ("TRY\r\nx()\r\nCATCH e AS IOException\r\ny()\r\nCATCH\r\nz()\r\nFINALLY\r\nw()\r\nEND TRY",
                    "Try(1) Catch e AS Id(IOException)(1) Catch(1) Finally(1) END TRY"),
                ("TRY\r\nx()\r\nCATCH e\r\nEND", "Try(1) Catch e(0) END"),
                ("TRY\r\nCATCH TO e\r\ny()\r\nEND TRY", "Try(0) Catch TO e(1) END TRY"),
                ("TRY\r\nx()\r\nFINALLY\r\ny()\r\nEND TRY", "Try(1) Finally(1) END TRY"),
                ("TRY\r\nEND TRY", "Try(0) END TRY"),
                ("try\r\ncatch ex as System.Exception\r\nend try", "Try(0) Catch ex AS Qualified(Id(System).Id(Exception))(0) END TRY"),
                ("BEGIN SEQUENCE\r\nx()\r\nRECOVER USING oErr\r\ny()\r\nEND SEQUENCE", "Sequence(1) Recover USING oErr(1) END SEQUENCE"),
                ("BEGIN SEQUENCE\r\nx()\r\nFINALLY\r\ny()\r\nEND", "Sequence(1) Finally(1) END"),
                ("BEGIN SEQUENCE\r\nx()\r\nEND SEQUENCE", "Sequence(1) END SEQUENCE"),
                ("BEGIN SEQUENCE\r\nx()\r\nRECOVER\r\ny()\r\nFINALLY\r\nz()\r\nEND", "Sequence(1) Recover(1) Finally(1) END"),
                ("REPEAT\r\nn++\r\nUNTIL n > 3", "Repeat(1) UNTIL Binary(>)[Name, Literal]"),
                ("REPEAT\r\nUNTIL (n > 3)", "Repeat(0) UNTIL Paren[Binary(>)[Name, Literal]]"),
            };
            return from dialect in Dialects from form in forms select new object[] { dialect, form.Text, form.Shape };
        }

        [Theory, MemberData(nameof(Forms))]
        public void Try_Sequence_Repeat_Forms(string dialect, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text)));
        }

        [Theory, MemberData(nameof(Forms))]
        public void Try_Sequence_Repeat_Forms_CompilerMode(string dialect, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text, XsParseMode.Compiler)));
        }

        [Fact]
        public void Try_Fields()
        {
            var statement = Assert.IsType<TryStatementSyntax>(OnlyStatement(Options("Core"),
                "TRY\r\nx()\r\nCATCH e AS IOException WHEN e:HResult == 1\r\nCATCH TO oErr\r\nFINALLY\r\ny()\r\nEND TRY"));
            Assert.Equal(XsSyntaxKind.TryStatement, statement.Kind());
            Assert.Equal(XsSyntaxKind.TRY, statement.TryKeyword.Kind());
            Assert.Equal(XsSyntaxKind.EOS, statement.Eos.Kind());
            Assert.Single(statement.Block.Statements);
            Assert.Equal(2, statement.Catches.Count);

            var first = statement.Catches[0];
            Assert.Equal(XsSyntaxKind.CatchClause, first.Kind());
            Assert.Equal(XsSyntaxKind.CATCH, first.CatchKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, first.ToKeyword.Kind());
            Assert.Equal("e", first.Identifier.Text);
            Assert.Equal(XsSyntaxKind.AS, first.AsKeyword.Kind());
            Assert.Equal("Id(IOException)", TreeDump.Shape(first.Type));
            Assert.Equal(XsSyntaxKind.WHEN, first.WhenKeyword.Kind());
            Assert.NotNull(first.Filter);
            Assert.Equal(XsSyntaxKind.EOS, first.Eos.Kind());
            Assert.Empty(first.Block.Statements);

            var old = statement.Catches[1];
            Assert.Equal(XsSyntaxKind.TO, old.ToKeyword.Kind());
            Assert.Equal("oErr", old.Identifier.Text);
            Assert.Null(old.Type);
            Assert.Null(old.Filter);

            Assert.NotNull(statement.Finally);
            Assert.Equal(XsSyntaxKind.FinallyClause, statement.Finally!.Kind());
            Assert.Equal(XsSyntaxKind.FINALLY, statement.Finally.FinallyKeyword.Kind());
            Assert.Single(statement.Finally.Block.Statements);
            Assert.Equal(XsSyntaxKind.END, statement.End.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.TRY, statement.End.TrailingToken.Kind());

            var bare = Assert.IsType<TryStatementSyntax>(OnlyStatement(Options("Core"), "TRY\r\nCATCH\r\nEND"));
            Assert.Equal(XsSyntaxKind.None, bare.Catches[0].Identifier.Kind());
            Assert.Null(bare.Finally);
            Assert.Equal(XsSyntaxKind.None, bare.End.TrailingToken.Kind());
        }

        [Fact]
        public void Sequence_Fields()
        {
            var statement = Assert.IsType<SequenceStatementSyntax>(OnlyStatement(Options("VO"),
                "BEGIN SEQUENCE\r\nx()\r\nRECOVER USING oErr\r\ny()\r\nFINALLY\r\nEND SEQUENCE"));
            Assert.Equal(XsSyntaxKind.SequenceStatement, statement.Kind());
            Assert.Equal(XsSyntaxKind.BEGIN, statement.BeginKeyword.Kind());
            Assert.Equal(XsSyntaxKind.SEQUENCE, statement.SequenceKeyword.Kind());
            Assert.Single(statement.Block.Statements);
            Assert.Equal(XsSyntaxKind.RecoverClause, statement.Recover!.Kind());
            Assert.Equal(XsSyntaxKind.RECOVER, statement.Recover.RecoverKeyword.Kind());
            Assert.Equal(XsSyntaxKind.USING, statement.Recover.UsingKeyword.Kind());
            Assert.Equal("oErr", statement.Recover.Identifier.Text);
            Assert.Single(statement.Recover.Block.Statements);
            Assert.Empty(statement.Finally!.Block.Statements);
            Assert.Equal(XsSyntaxKind.SEQUENCE, statement.End.TrailingToken.Kind());

            var bare = Assert.IsType<SequenceStatementSyntax>(OnlyStatement(Options("VO"), "BEGIN SEQUENCE\r\nRECOVER\r\nEND"));
            Assert.Equal(XsSyntaxKind.None, bare.Recover!.UsingKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, bare.Recover.Identifier.Kind());
            Assert.Null(bare.Finally);
        }

        [Fact]
        public void Repeat_Fields()
        {
            var statement = Assert.IsType<RepeatStatementSyntax>(OnlyStatement(Options("Core"), "REPEAT\r\nn++\r\nUNTIL n > 3"));
            Assert.Equal(XsSyntaxKind.RepeatStatement, statement.Kind());
            Assert.Equal(XsSyntaxKind.REPEAT, statement.RepeatKeyword.Kind());
            Assert.Equal(XsSyntaxKind.EOS, statement.Eos.Kind());
            Assert.Single(statement.Block.Statements);
            Assert.Equal(XsSyntaxKind.UNTIL, statement.UntilKeyword.Kind());
            Assert.Equal("Binary(>)[Name, Literal]", TreeDump.Shape(statement.Condition));
            Assert.Equal(XsSyntaxKind.EOS, statement.UntilEos.Kind());
        }

        /// <summary>REPEAT inside a FOR, with EXIT and LOOP in its body: the UNTIL closes the REPEAT, NEXT the FOR.</summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void Repeat_NestedInFor(string dialect)
        {
            var src = "FUNCTION F() AS VOID\r\nFOR i := 1 TO 3\r\nREPEAT\r\nIF i == 2\r\nEXIT\r\nENDIF\r\nLOOP\r\nUNTIL i > 1\r\nNEXT\r\nRETURN\r\n";
            var tree = Parse(src, Options(dialect));
            Assert.Empty(tree.GetParseDiagnostics());
            var body = Body(tree);
            Assert.Equal(new[] { XsSyntaxKind.ForStatement, XsSyntaxKind.ReturnStatement }, body.Select(s => s.Kind()));
            var loop = (ForStatementSyntax)body[0];
            Assert.False(loop.End.EndKeyword.IsMissing);
            var repeat = Assert.IsType<RepeatStatementSyntax>(loop.Statements.Statements.Single());
            Assert.Equal(new[] { XsSyntaxKind.IfStatement, XsSyntaxKind.LoopStatement }, repeat.Block.Statements.Select(s => s.Kind()));
        }

        /// <summary>
        /// ENDTRY (FoxPro) and ENDSEQUENCE (Xbase++) close their statements where the compiler's lexer makes them keywords. In
        /// Core and VO the lexer keeps them identifiers, as for the compiler (XsParser's VS lexer knows them in every
        /// dialect: quirk Q54, not reproduced).
        /// </summary>
        [Fact]
        public void OneWordEnds_WhereTheLexerKnowsThem()
        {
            var endTry = Assert.IsType<TryStatementSyntax>(OnlyStatement(DialectOptions(XSharpDialect.FoxPro), "TRY\r\nx()\r\nCATCH\r\nENDTRY"));
            Assert.Equal(XsSyntaxKind.ENDTRY, endTry.End.EndKeyword.Kind());
            var endSequence = Assert.IsType<SequenceStatementSyntax>(OnlyStatement(DialectOptions(XSharpDialect.XPP), "BEGIN SEQUENCE\r\nx()\r\nENDSEQUENCE"));
            Assert.Equal(XsSyntaxKind.ENDSEQUENCE, endSequence.End.EndKeyword.Kind());

            var core = Parse("FUNCTION F() AS VOID\r\nTRY\r\nx()\r\nENDTRY\r\n", Options("Core"));
            var statement = Assert.IsType<TryStatementSyntax>(Body(core).Single());
            Assert.True(statement.End.EndKeyword.IsMissing);
            Assert.Equal(XsSyntaxKind.ExpressionStatement, statement.Block.Statements.Last().Kind());
        }

        /// <summary>
        /// A block with a missing END stops at the terminator of an enclosing block, at CATCH / FINALLY /
        /// RECOVER / UNTIL of its owner, and at the next member: every END closes the innermost open block, nothing is
        /// swallowed and the text round-trips.
        /// </summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void MissingEnd_DoesNotSwallow(string dialect)
        {
            // IF a / TRY / x() / ENDIF: the IF keeps its ENDIF, the TRY has a missing end and the one diagnostic
            var src = "FUNCTION F() AS VOID\r\nIF a\r\nTRY\r\nx()\r\nENDIF\r\nRETURN\r\n";
            var tree = Parse(src, Options(dialect));
            var body = Body(tree);
            Assert.Equal(new[] { XsSyntaxKind.IfStatement, XsSyntaxKind.ReturnStatement }, body.Select(s => s.Kind()));
            var ifStatement = (IfStatementSyntax)body[0];
            Assert.Equal(XsSyntaxKind.ENDIF, ifStatement.End.EndKeyword.Kind());
            var tryStatement = Assert.IsType<TryStatementSyntax>(ifStatement.Statements.Statements.Single());
            Assert.True(tryStatement.End.EndKeyword.IsMissing);
            Assert.Single(tryStatement.Block.Statements);
            var diagnostic = Assert.Single(tree.GetParseDiagnostics());
            Assert.Equal(src.IndexOf("ENDIF", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);

            // TRY without END in a class method: the next METHOD is a member of the class
            src = "CLASS C\r\nMETHOD M() AS VOID\r\nTRY\r\nx()\r\nCATCH\r\ny()\r\nMETHOD N() AS VOID\r\nRETURN\r\nEND CLASS\r\n";
            tree = Parse(src, Options(dialect));
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "M", "N" }, type.Members.Cast<MethodDeclarationSyntax>().Select(m => m.Identifier.Text));
            Assert.False(type.End!.EndKeyword.IsMissing);
            var unclosed = Assert.IsType<TryStatementSyntax>(((MethodDeclarationSyntax)type.Members[0]).Body!.Statements.Single());
            Assert.True(unclosed.End.EndKeyword.IsMissing);
            Assert.Single(unclosed.Catches);
            Assert.Single(tree.GetParseDiagnostics());

            // BEGIN SEQUENCE closed by a lone END inside a FOR loop
            src = "FUNCTION F() AS VOID\r\nFOR i := 1 TO 3\r\nBEGIN SEQUENCE\r\nx()\r\nEND\r\nNEXT\r\nRETURN\r\n";
            tree = Parse(src, Options(dialect));
            Assert.Empty(tree.GetParseDiagnostics());
            var loop = Assert.IsType<ForStatementSyntax>(Body(tree)[0]);
            Assert.Equal(XsSyntaxKind.NEXT, loop.End.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.END, Assert.IsType<SequenceStatementSyntax>(loop.Statements.Statements.Single()).End.EndKeyword.Kind());

            // CATCH ends an IF without ENDIF inside the TRY body; FINALLY ends an IF inside a CATCH block
            src = "FUNCTION F() AS VOID\r\nTRY\r\nIF a\r\nx()\r\nCATCH\r\nIF b\r\nFINALLY\r\nEND TRY\r\nRETURN\r\n";
            tree = Parse(src, Options(dialect));
            var guarded = Assert.IsType<TryStatementSyntax>(Body(tree)[0]);
            Assert.Equal("Try(1) Catch(1) Finally(0) END TRY", TreeDump.Shape(guarded));
            Assert.True(((IfStatementSyntax)guarded.Block.Statements[0]).End.EndKeyword.IsMissing);
            Assert.True(((IfStatementSyntax)guarded.Catches[0].Block.Statements[0]).End.EndKeyword.IsMissing);
            Assert.Equal(2, tree.GetParseDiagnostics().Length);

            // REPEAT without UNTIL inside a DO WHILE: the ENDDO closes the loop, the REPEAT has a missing UNTIL
            src = "FUNCTION F() AS VOID\r\nDO WHILE a\r\nREPEAT\r\nx()\r\nENDDO\r\nRETURN\r\n";
            tree = Parse(src, Options(dialect));
            var whileLoop = Assert.IsType<DoWhileStatementSyntax>(Body(tree)[0]);
            Assert.Equal(XsSyntaxKind.ENDDO, whileLoop.End.EndKeyword.Kind());
            var repeat = Assert.IsType<RepeatStatementSyntax>(whileLoop.Statements.Statements.Single());
            Assert.True(repeat.UntilKeyword.IsMissing);
            Assert.Equal("Repeat(1) UNTIL? Name", TreeDump.Shape(repeat));
            // Exactly two diagnostics, the missing UNTIL and the missing condition, both at the ENDDO line
            var untilDiagnostics = tree.GetParseDiagnostics();
            Assert.Equal(new[] { src.IndexOf("ENDDO", StringComparison.Ordinal), src.IndexOf("ENDDO", StringComparison.Ordinal) }, untilDiagnostics.Select(d => d.Location.SourceSpan.Start));
            Assert.All(untilDiagnostics, d => Assert.Equal(0, d.Location.SourceSpan.Length));
            Assert.Contains("UNTIL", untilDiagnostics[0].GetMessage());
            Assert.Contains("identifier", untilDiagnostics[1].GetMessage());

            // a lone END inside nested blocks closes the innermost one: TRY in SEQUENCE, each with a lone END
            src = "FUNCTION F() AS VOID\r\nBEGIN SEQUENCE\r\nTRY\r\nx()\r\nEND\r\nRECOVER\r\nEND\r\nRETURN\r\n";
            tree = Parse(src, Options(dialect));
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.Equal("Sequence(1) Recover(0) END", TreeDump.Shape(Body(tree)[0]));
        }

        /// <summary>
        /// A REPEAT without UNTIL has two diagnostics, 'UNTIL' expected and 'identifier' expected (the
        /// condition), both zero-width at the token where the body stopped: the line of the terminator of an enclosing block, the next
        /// member, or the end of the file. Both modes; the end of the file is behind the last line break.
        /// </summary>
        [Theory]
        [InlineData("FUNCTION F() AS VOID\r\nREPEAT\r\nx()\r\n", "")]
        [InlineData("FUNCTION F() AS VOID\r\nREPEAT\r\nx()\r\nFUNCTION G() AS VOID\r\nRETURN\r\n", "FUNCTION G")]
        [InlineData("FUNCTION F() AS VOID\r\nIF a\r\nREPEAT\r\nx()\r\nENDIF\r\nRETURN\r\n", "ENDIF")]
        [InlineData("FUNCTION F() AS VOID\r\nTRY\r\nREPEAT\r\nx()\r\nCATCH\r\nRETURN\r\nEND TRY\r\n", "CATCH")]
        public void Repeat_WithoutUntil_HasTwoDiagnosticsAtTheStop(string src, string stopLine)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, Options("Core"), mode);
                Assert.Equal(src, tree.Root.ToFullString());
                int stop = stopLine.Length == 0 ? src.Length : src.IndexOf(stopLine, StringComparison.Ordinal);
                var untilDiagnostics = tree.GetParseDiagnostics().Where(d => d.GetMessage().Contains("UNTIL") || d.GetMessage().Contains("identifier")).ToList();
                Assert.Equal(2, untilDiagnostics.Count);
                Assert.All(untilDiagnostics, d => Assert.Equal((stop, 0), (d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)));
                var repeat = tree.Root.DescendantNodes().OfType<RepeatStatementSyntax>().Single();
                Assert.True(repeat.UntilKeyword.IsMissing);
            }
        }

        /// <summary>
        /// The lone END of a TRY inside a property GET body closes the TRY, the accessor
        /// keeps its own END and the property its END PROPERTY.
        /// </summary>
        [Theory]
        [InlineData("END GET")]
        [InlineData("END")]
        public void LoneEnd_OfTryInsideGet_KeepsTheAccessorEnd(string getEnd)
        {
            var src = "CLASS C\r\nPROPERTY P AS INT\r\nGET\r\nTRY\r\nRETURN 1\r\nEND\r\nRETURN 0\r\n" + getEnd + "\r\nEND PROPERTY\r\nEND CLASS\r\n";
            var tree = Parse(src, Options("Core"));
            Assert.Empty(tree.GetParseDiagnostics());
            var property = Assert.IsType<PropertyDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single()).Members.Single());
            var get = property.Accessors.Single();
            Assert.Equal(new[] { XsSyntaxKind.TryStatement, XsSyntaxKind.ReturnStatement }, get.Body!.Statements.Select(s => s.Kind()));
            Assert.Equal(XsSyntaxKind.END, ((TryStatementSyntax)get.Body.Statements[0]).End.EndKeyword.Kind());
            Assert.Equal(getEnd + "\r\n", get.End!.ToFullString());
            Assert.Equal(XsSyntaxKind.PROPERTY, property.End!.TrailingToken.Kind());
        }

        /// <summary>
        /// TRY and UNTIL are soft keywords (XSharp.g4 keywordsoft); a name that continues an expression stays an
        /// expression statement, also inside the REPEAT body (UNTIL := 1 does not end it). CATCH, FINALLY, RECOVER and UNTIL
        /// outside their statement stay opaque in Ide mode (Compiler mode: <see cref="StrayMiddleKeyword_CompilerModeReportsIt"/>).
        /// </summary>
        [Fact]
        public void SoftKeywords_StayExpressions()
        {
            foreach (var dialect in Dialects)
            {
                foreach (var text in new[] { "try := 1", "try:Foo()", "try[1] := 2", "until := 1" })
                {
                    Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(Options(dialect), text));
                }
                var repeat = Assert.IsType<RepeatStatementSyntax>(OnlyStatement(Options(dialect), "REPEAT\r\nuntil := 1\r\nuntil:Foo()\r\nUNTIL until > 1"));
                Assert.Equal(new[] { XsSyntaxKind.ExpressionStatement, XsSyntaxKind.ExpressionStatement }, repeat.Block.Statements.Select(s => s.Kind()));
                Assert.Equal("Binary(>)[Name, Literal]", TreeDump.Shape(repeat.Condition));
            }
            var tree = Parse("FUNCTION F() AS VOID\r\nCATCH\r\nFINALLY\r\nRECOVER\r\nUNTIL x\r\n", Options("Core"));
            Assert.All(Body(tree), s => Assert.Equal(XsSyntaxKind.UdcStatement, s.Kind()));
        }

        /// <summary>
        /// A stray CATCH, FINALLY, RECOVER or UNTIL line (outside its statement) is a syntax error for
        /// ANTLR. A Compiler mode parse reports it: the hard keywords CATCH, FINALLY and RECOVER (and an unknown BEGIN) start an
        /// expression statement with a missing expression and the line as skipped tokens; UNTIL (keywordsoft) is the name 'until' of
        /// an expression statement, so 'UNTIL x' has skipped tokens and a bare 'UNTIL' is valid, as for ANTLR. An Ide mode parse keeps
        /// these lines as UDC lines without a diagnostic. The oracle agrees with ANTLR on every form.
        /// </summary>
        [Theory]
        [InlineData("CATCH")]
        [InlineData("CATCH e")]
        [InlineData("CATCH e AS Exception")]
        [InlineData("FINALLY")]
        [InlineData("RECOVER")]
        [InlineData("RECOVER USING e")]
        [InlineData("UNTIL x")]
        [InlineData("BEGIN FOO")]
        public void StrayMiddleKeyword_CompilerModeReportsIt(string line)
        {
            var src = "FUNCTION F(x AS LOGIC) AS VOID\r\n" + line + "\r\nRETURN\r\n";
            foreach (var dialect in Dialects)
            {
                var compiler = Parse(src, Options(dialect), XsParseMode.Compiler);
                Assert.Equal(new[] { XsSyntaxKind.ExpressionStatement, XsSyntaxKind.ReturnStatement }, Body(compiler).Select(s => s.Kind()));
                Assert.NotEmpty(compiler.GetParseDiagnostics());
                Assert.All(compiler.GetParseDiagnostics(), d => Assert.True(d.Location.SourceSpan.Start < src.IndexOf("RETURN", StringComparison.Ordinal)));

                var ide = Parse(src, Options(dialect));
                Assert.Equal(new[] { XsSyntaxKind.UdcStatement, XsSyntaxKind.ReturnStatement }, Body(ide).Select(s => s.Kind()));
                // No rule word accounts for the line, the Ide mode "unknown command" XS9002 on its first token
                var unknown = Assert.Single(ide.GetParseDiagnostics());
                Assert.Equal(9002, unknown.Code);
                Assert.Equal(src.IndexOf(line, StringComparison.Ordinal), unknown.Location.SourceSpan.Start);

                var oracle = XsOracle.Check(src, "", dialect);
                Assert.Equal(OracleVerdict.Error, oracle.Antlr);
                Assert.Equal(OracleVerdict.Error, oracle.New);
            }
        }

        /// <summary>
        /// The other shapes: a second FINALLY and a CATCH inside the FINALLY block are stray lines of that block (an error in
        /// Compiler mode, the TRY keeps its END TRY); a bare UNTIL is the name 'until' (valid for ANTLR and in Compiler mode).
        /// </summary>
        [Theory]
        [InlineData("TRY\r\nFINALLY\r\nFINALLY\r\nEND TRY", true)]
        [InlineData("TRY\r\nFINALLY\r\nCATCH\r\nEND TRY", true)]
        [InlineData("UNTIL", false)]
        public void StrayMiddleKeyword_InFinallyAndBareUntil(string lines, bool error)
        {
            var src = "FUNCTION F() AS VOID\r\n" + lines + "\r\nRETURN\r\n";
            foreach (var dialect in Dialects)
            {
                var compiler = Parse(src, Options(dialect), XsParseMode.Compiler);
                Assert.Equal(error, compiler.GetParseDiagnostics().Length > 0);
                var first = Body(compiler)[0];
                if (first is TryStatementSyntax tryStatement)
                {
                    Assert.Equal("Try(0) Finally(1) END TRY", TreeDump.Shape(tryStatement));
                    Assert.Equal(XsSyntaxKind.ExpressionStatement, tryStatement.Finally!.Block.Statements.Single().Kind());
                }
                else
                {
                    Assert.Equal("Name", TreeDump.Shape(Assert.IsType<ExpressionStatementSyntax>(first).Expressions.Single()));
                }

                // The stray FINALLY / CATCH line is an unknown command in Ide mode too; the bare UNTIL (the name
                // 'until', valid) stays without a diagnostic
                var ide = Parse(src, Options(dialect));
                Assert.Equal(error, ide.GetParseDiagnostics().Length > 0);
                Assert.All(ide.GetParseDiagnostics(), d => Assert.Equal(9002, d.Code));

                var oracle = XsOracle.Check(src, "", dialect);
                var expected = error ? OracleVerdict.Error : OracleVerdict.Ok;
                Assert.Equal(expected, oracle.Antlr);
                Assert.Equal(expected, oracle.New);
            }
        }

        /// <summary>Truncated forms never throw, keep the text and give a diagnostic.</summary>
        [Theory]
        [InlineData("TRY")]
        [InlineData("TRY\nCATCH e AS")]
        [InlineData("TRY\nCATCH e WHEN")]
        [InlineData("BEGIN SEQUENCE\nRECOVER USING")]
        [InlineData("REPEAT\nUNTIL")]
        [InlineData("TRY\nFINALLY")]
        public void Truncated_HaveDiagnostics(string lines)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse("FUNCTION F() AS VOID\n" + lines, Options("Core"), mode);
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
        /// One block per statement as XsParser builds it (values from the statements_try and vo_statements_sequence goldens):
        /// CATCH, FINALLY and RECOVER are middle children, END TRY / END SEQUENCE add both tokens, a lone END one, UNTIL closes
        /// the REPEAT; BEGIN SEQUENCE lists SEQUENCE as its first child (Q8); REPEAT is a jump target.
        /// </summary>
        [Fact]
        public void Adapter_Blocks()
        {
            var file = Adapt("FUNCTION F() AS VOID\nTRY\nx()\nCATCH e AS Exception\nFINALLY\nEND TRY\nBEGIN SEQUENCE\nRECOVER USING o\nEND\n"
                + "REPEAT\nEXIT\nUNTIL TRUE\nTRY\nEND\n", "VO");
            Assert.Equal(new[]
            {
                "Try@1:Catch/CATCH@3,Finally/FINALLY@4,End Try/END@5,End Try/TRY@5",
                "Begin Sequence@6:Begin Sequence/SEQUENCE@6,Recover/RECOVER@7,End/END@8",
                "Repeat@9:Exit/EXIT@10,Until/UNTIL@11",
                "Try@12:End/END@13",
            }, file.Blocks.Select(Describe));
            Assert.True(file.Blocks[2].CanJump);
            Assert.False(file.Blocks[0].CanJump);
            Assert.All(file.Blocks, b => Assert.True(b.Closed));
        }

        /// <summary>
        /// CATCH locals (XsParser.ParseBlockMiddle): CATCH e AS T is a local of type T, a bare CATCH e has System.Exception, the
        /// span runs from the name to the type. Q52: CATCH TO e declares e (XsParser takes TO for the name). RECOVER USING
        /// declares nothing: its name must be a declared local (XSharp.g4 recoverBlock), XsParser adds none either.
        /// </summary>
        [Fact]
        public void Adapter_CatchLocals()
        {
            var file = Adapt("FUNCTION F() AS VOID\nTRY\nCATCH e AS IOException WHEN e:HResult == 1\nCATCH x\nCATCH TO oErr\nCATCH\nEND TRY\n"
                + "BEGIN SEQUENCE\nRECOVER USING u\nEND\n");
            var locals = file.LocalsByEntity["|Function|F|0"];
            Assert.Equal(new[] { "e IOException 2:6-2:21", "x System.Exception 3:6-3:6", "oErr System.Exception 4:9-4:12" },
                locals.Select(l => $"{l.Name} {l.TypeName} {l.Span.StartLine}:{l.Span.StartColumn}-{l.Span.EndLine}:{l.Span.EndColumn}"));
            Assert.All(locals, l => Assert.Equal("As", l.LocalKind));
        }

        /// <summary>
        /// statements_try_q52_q53: the Q52/Q53 fixture-allowlist entries accept every MissingInNew/ExtraInNew local of that file
        /// (the format has no key for them), so the new side's locals are pinned here: CATCH TO oErr declares oErr (Q52), the
        /// TRYs first in an ELSE branch and in a FOREACH declare e and x (Q53).
        /// </summary>
        [Fact]
        public void QuirkFixture_NewSideLocals()
        {
            var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, "statements_try_q52_q53.prg");
            var file = XsIdeAdapter.Build(System.IO.File.ReadAllText(path), "f.prg", new IdeOptions { Dialect = "Core", Locals = true });
            Assert.Equal(new[] { "OldCatch|Method|Bare|0: oErr System.Exception", "|Function|Lost|0: e Exception, c \"ab\", x Exception" },
                file.LocalsByEntity.OrderBy(p => p.Key, StringComparer.Ordinal)
                    .Select(p => p.Key + ": " + string.Join(", ", p.Value.Select(l => l.Name + " " + l.TypeName))));
        }

        /// <summary>The IDE fixtures parse without diagnostics and without opaque statements, every new kind occurs.</summary>
        [Fact]
        public void Fixtures_HaveNoOpaqueStatements()
        {
            var kinds = new HashSet<XsSyntaxKind>();
            foreach (var (name, dialect) in new[] { ("statements_try", "Core"), ("statements_try_q52_q53", "Core"), ("vo_statements_sequence", "VO") })
            {
                var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
                var tree = Parse(System.IO.File.ReadAllText(path), Options(dialect));
                Assert.Empty(tree.GetParseDiagnostics());
                kinds.UnionWith(tree.Root.DescendantNodes().Select(n => (XsSyntaxKind)n.RawKind));
            }
            Assert.DoesNotContain(XsSyntaxKind.UdcStatement, kinds);
            foreach (var kind in new[]
            {
                XsSyntaxKind.TryStatement, XsSyntaxKind.CatchClause, XsSyntaxKind.FinallyClause, XsSyntaxKind.SequenceStatement,
                XsSyntaxKind.RecoverClause, XsSyntaxKind.RepeatStatement,
            })
            {
                Assert.Contains(kind, kinds);
            }
        }
    }
}
