//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using Xunit;
using static XSharp.Syntax.Tests.TestParser;

namespace XSharp.Syntax.Tests
{
    public class ParserStatementTests
    {
        [Fact]
        public void ParseStatement_IfElseIfEndif()
        {
            var src = "IF a\r\n x()\r\nELSEIF b\r\nELSE\r\nENDIF\r\n";
            var stmt = Assert.IsType<IfStatementSyntax>(ParseStmt(src));
            Assert.Equal(src, stmt.ToFullString());
            Assert.Equal("Name", TreeDump.Shape(stmt.Condition));
            Assert.IsType<ExpressionStatementSyntax>(stmt.Statements.Statements.Single());
            Assert.Single(stmt.ElseIfClauses);
            Assert.NotNull(stmt.ElseClause);
            Assert.Empty(stmt.ElseIfClauses[0].Statements.Statements);
            Assert.Equal(XsSyntaxKind.ENDIF, stmt.End.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.EOS, stmt.End.Eos.Kind());
        }

        [Fact]
        public void ParseStatement_If_EndSpellings()
        {
            // THEN is a FoxPro keyword only (out of scope); in Core/VO the IF has no THEN
            var endIf = Assert.IsType<IfStatementSyntax>(ParseStmt("IF a\r\nEND IF\r\n"));
            Assert.Equal(XsSyntaxKind.None, endIf.ThenKeyword.Kind());
            Assert.Equal(XsSyntaxKind.END, endIf.End.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.IF, endIf.End.TrailingToken.Kind());

            var end = Assert.IsType<IfStatementSyntax>(ParseStmt("IF a\r\nEND\r\n"));
            Assert.Equal(XsSyntaxKind.END, end.End.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, end.End.TrailingToken.Kind());
        }

        [Fact]
        public void ParseStatement_If_MissingEndif_IsMissingEndClause()
        {
            var src = "IF a\r\n x := 1\r\n";
            var stmt = Assert.IsType<IfStatementSyntax>(ParseStmt(src));
            Assert.True(stmt.End.EndKeyword.IsMissing);
            Assert.Single(stmt.Statements.Statements);
        }

        [Fact]
        public void ParseStatement_DoCase()
        {
            var src = "DO CASE\r\nCASE a == 1\r\n  x()\r\n  y()\r\nCASE b\r\nOTHERWISE\r\n  z()\r\nENDCASE\r\n";
            var stmt = Assert.IsType<DoCaseStatementSyntax>(ParseStmt(src));
            Assert.Equal(src, stmt.ToFullString());
            Assert.Equal(2, stmt.CaseClauses.Count);
            Assert.Equal("Binary(==)[Name, Literal]", TreeDump.Shape(stmt.CaseClauses[0].Condition));
            Assert.Equal(2, stmt.CaseClauses[0].Statements.Statements.Count);
            Assert.Empty(stmt.CaseClauses[1].Statements.Statements);
            Assert.Single(stmt.OtherwiseClause!.Statements.Statements);
            Assert.Equal(XsSyntaxKind.ENDCASE, stmt.End.EndKeyword.Kind());

            var endCase = Assert.IsType<DoCaseStatementSyntax>(ParseStmt("DO CASE\r\nCASE a\r\nEND CASE\r\n"));
            Assert.Equal(XsSyntaxKind.CASE, endCase.End.TrailingToken.Kind());
        }

        [Fact]
        public void ParseStatement_ForNext_Foreach()
        {
            var src = "FOR i := 1 TO 10 STEP 2\r\n  x(i)\r\nNEXT i\r\n";
            var stmt = Assert.IsType<ForStatementSyntax>(ParseStmt(src));
            Assert.Equal(src, stmt.ToFullString());
            Assert.Equal(XsSyntaxKind.None, stmt.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, stmt.VarKeyword.Kind());
            Assert.Equal("Name", TreeDump.Shape(stmt.Variable));
            Assert.Equal(XsSyntaxKind.TO, stmt.ToKeyword.Kind());
            Assert.Equal("2", stmt.StepValue!.ToString());
            Assert.Single(stmt.Statements.Statements);
            Assert.Equal(XsSyntaxKind.NEXT, stmt.End.EndKeyword.Kind());
            Assert.Equal("i", stmt.End.TrailingToken.Text);

            var down = Assert.IsType<ForStatementSyntax>(ParseStmt("FOR LOCAL j := 10 DOWNTO 1\r\nNEXT\r\n"));
            Assert.Equal(XsSyntaxKind.LOCAL, down.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, down.VarKeyword.Kind());
            Assert.Equal(XsSyntaxKind.DOWNTO, down.ToKeyword.Kind());
            Assert.Null(down.StepValue);

            var eq = Assert.IsType<ForStatementSyntax>(ParseStmt("FOR i = 1 UPTO n\r\nNEXT\r\n"));
            Assert.Equal(XsSyntaxKind.EQ, eq.AssignToken.Kind());

            var fe = Assert.IsType<ForeachStatementSyntax>(ParseStmt("FOREACH VAR o IN list\r\n  o:Foo()\r\nNEXT\r\n"));
            Assert.Equal(XsSyntaxKind.VAR, fe.VarKeyword.Kind());
            Assert.Equal("o", fe.Identifier.Text);
            Assert.Equal("Name", TreeDump.Shape(fe.Container));
            Assert.Single(fe.Statements.Statements);

            var typed = Assert.IsType<ForeachStatementSyntax>(ParseStmt("FOREACH s AS STRING IN aNames\r\nNEXT\r\n"));
            Assert.Equal(XsSyntaxKind.None, typed.VarKeyword.Kind());
            Assert.Equal("STRING", typed.Type!.ToString());
        }

        [Fact]
        public void ParseStatement_QuestionMark_IsQoutInIdeMode()
        {
            // ? and ?? are statements (XSharp.g4 qoutStmt) in both modes, no longer opaque
            var src = "? x\r\n";
            var stmt = Assert.IsType<QoutStatementSyntax>(ParseStmt(src));
            Assert.Equal(src, stmt.ToFullString());
            Assert.Equal(XsSyntaxKind.QMARK, stmt.QuestionToken.Kind());
            Assert.Equal("Name", TreeDump.Shape(stmt.Expressions.Single()));
            Assert.Equal(XsSyntaxKind.EOS, stmt.Eos.Kind());

            var qq = Assert.IsType<QoutStatementSyntax>(ParseStmt("?? a, b\r\n"));
            Assert.Equal(2, qq.Expressions.Count);
        }

        [Fact]
        public void ParseStatement_UnknownCommand_IsOpaque()
        {
            // xBase commands from the standard header (USE, INDEX ON, ...) are not expressions
            var use = Assert.IsType<UdcStatementSyntax>(ParseStmt("USE customer NEW\r\n"));
            Assert.Equal(3, use.Tokens.Count);
            var until = Assert.IsType<UdcStatementSyntax>(ParseStmt("UNTIL x\r\n"));       // UNTIL outside a REPEAT
            Assert.Equal(2, until.Tokens.Count);
            Assert.IsType<JumpStatementSyntax>(ParseStmt("EXIT\r\n"));      // EXIT is a statement of its own
            Assert.IsType<RepeatStatementSyntax>(ParseStmt("REPEAT\r\nUNTIL x\r\n"));      // REPEAT too
        }

        [Fact]
        public void ParseStatement_For_ParenthesizedBounds_AreNotCasts()
        {
            // regression: "(nLen) STEP 2" and "(nStart) TO" must not be read as casts of the clause keyword
            var step = Assert.IsType<ForStatementSyntax>(ParseStmt("FOR i := 1 TO (nLen) STEP 2\r\nNEXT\r\n"));
            Assert.Equal("Paren[Name]", TreeDump.Shape(step.FinalValue));
            Assert.Equal(XsSyntaxKind.STEP, step.StepKeyword.Kind());
            Assert.Equal("Literal", TreeDump.Shape(step.StepValue));
            Assert.DoesNotContain(step.DescendantTokens(), t => t.IsMissing);
            // ANTLR (SLL and LL, probe t4 p1/b21) reads "TO (nLen) STEP -1" as the cast of the name STEP minus 1,
            // a FOR without STEP: the soft keyword STEP is followed by '-', which can follow an operand
            var minus = Assert.IsType<ForStatementSyntax>(ParseStmt("FOR i := 1 TO (nLen) STEP -1\r\nNEXT\r\n"));
            Assert.Equal("Binary(-)[Cast[Id(nLen), Name], Literal]", TreeDump.Shape(minus.FinalValue));
            Assert.Null(minus.StepValue);
            Assert.DoesNotContain(minus.DescendantTokens(), t => t.IsMissing);

            var to = Assert.IsType<ForStatementSyntax>(ParseStmt("FOR i := (nStart) TO n\r\nNEXT\r\n"));
            Assert.Equal("Paren[Name]", TreeDump.Shape(to.InitialValue));
            Assert.Equal(XsSyntaxKind.TO, to.ToKeyword.Kind());
            Assert.Equal("Name", TreeDump.Shape(to.FinalValue));
            Assert.DoesNotContain(to.DescendantTokens(), t => t.IsMissing);
        }

        [Fact]
        public void ParseStatement_ParenthesizedName_BeforeDefault_IsNotCast()
        {
            var stmt = Assert.IsType<ExpressionStatementSyntax>(ParseStmt("x := (a) DEFAULT b\r\n"));
            Assert.Equal("Assignment[Name, Binary(DEFAULT)[Paren[Name], Name]]", TreeDump.Shape(stmt.Expressions.Single()));
            Assert.DoesNotContain(stmt.DescendantTokens(), t => t.IsMissing);
        }

        [Fact]
        public void ParseStatement_ExtraTokens_AreSkippedTrivia_NotUdc()
        {
            var src = "x := 1 2\r\n";
            var stmt = Assert.IsType<ExpressionStatementSyntax>(ParseStmt(src));
            Assert.Equal(src, stmt.ToFullString());
            Assert.Equal("Assignment[Name, Literal]", TreeDump.Shape(stmt.Expressions.Single()));
            var skipped = Assert.Single(stmt.Eos.LeadingTrivia, t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
            Assert.Equal("2", skipped.ToFullString());      // the space is trailing trivia of "1"
        }

        [Fact]
        public void ParseStatement_CommandShape_IsUdcOnlyInIdeMode()
        {
            var src = "SET DELETED ON\r\n";
            var ide = Assert.IsType<UdcStatementSyntax>(ParseStmt(src));
            Assert.Equal(3, ide.Tokens.Count);
            Assert.IsType<QoutStatementSyntax>(ParseStmt("? x\r\n"));

            var compiler = Assert.IsType<ExpressionStatementSyntax>(ParseStmt(src, mode: XsParseMode.Compiler));
            Assert.Equal(src, compiler.ToFullString());
            Assert.Equal("Name", TreeDump.Shape(compiler.Expressions.Single()));
            Assert.Contains(compiler.Eos.LeadingTrivia, t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
        }

        [Fact]
        public void ParseStatement_DoWhile_And_While()
        {
            var src = "DO WHILE i < 10\r\n  i++\r\nENDDO\r\n";
            var stmt = Assert.IsType<DoWhileStatementSyntax>(ParseStmt(src));
            Assert.Equal(src, stmt.ToFullString());
            Assert.Equal(XsSyntaxKind.DO, stmt.DoKeyword.Kind());
            Assert.Equal("Binary(<)[Name, Literal]", TreeDump.Shape(stmt.Condition));
            Assert.Single(stmt.Statements.Statements);
            Assert.Equal(XsSyntaxKind.ENDDO, stmt.End.EndKeyword.Kind());

            var w = Assert.IsType<DoWhileStatementSyntax>(ParseStmt("WHILE x\r\nEND WHILE\r\n"));
            Assert.Equal(XsSyntaxKind.None, w.DoKeyword.Kind());
            Assert.Equal(XsSyntaxKind.WHILE, w.End.TrailingToken.Kind());
        }

        [Fact]
        public void ParseStatement_Return()
        {
            var value = Assert.IsType<ReturnStatementSyntax>(ParseStmt("RETURN a + 1\r\n"));
            Assert.Equal("Binary(+)[Name, Literal]", TreeDump.Shape(value.Expression));
            var empty = Assert.IsType<ReturnStatementSyntax>(ParseStmt("RETURN\r\n"));
            Assert.Null(empty.Expression);
            Assert.Equal(XsSyntaxKind.EOS, empty.Eos.Kind());
        }

        [Fact]
        public void ParseStatement_Local()
        {
            var src = "LOCAL a := 1 AS INT, b, c AS STRING\r\n";
            var stmt = Assert.IsType<LocalDeclarationStatementSyntax>(ParseStmt(src));
            Assert.Equal(XsSyntaxKind.LOCAL, stmt.Keywords.Single().Kind());
            Assert.Equal(3, stmt.Declarators.Count);
            var a = stmt.Declarators[0];
            Assert.Equal("a", a.Identifier.Text);
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, a.AssignToken.Kind());
            Assert.Equal("Literal", TreeDump.Shape(a.Initializer));
            Assert.Equal(XsSyntaxKind.AS, a.AsKeyword.Kind());
            Assert.Equal("INT", a.Type!.ToString());
            Assert.Null(stmt.Declarators[1].Initializer);
            Assert.Null(stmt.Declarators[1].Type);
            Assert.Equal("STRING", stmt.Declarators[2].Type!.ToString());
        }

        [Fact]
        public void ParseStatement_Local_Variants()
        {
            var st = Assert.IsType<LocalDeclarationStatementSyntax>(ParseStmt("STATIC LOCAL x := 0\r\n"));
            Assert.Equal(new[] { XsSyntaxKind.STATIC, XsSyntaxKind.LOCAL }, st.Keywords.Select(k => k.Kind()));

            var v = Assert.IsType<LocalDeclarationStatementSyntax>(ParseStmt("VAR o := Foo{}\r\n"));
            Assert.Equal(XsSyntaxKind.VAR, v.Keywords.Single().Kind());
            Assert.Equal("ObjectCreation[Name, Args(0)]", TreeDump.Shape(v.Declarators[0].Initializer));

            var dim = Assert.IsType<LocalDeclarationStatementSyntax>(ParseStmt("LOCAL DIM aBuf[10, 20] AS BYTE\r\n", VO));
            var d = dim.Declarators.Single();
            Assert.Equal(XsSyntaxKind.DIM, d.Modifiers.Single().Kind());
            Assert.Equal(2, d.Dimensions.Count);
            Assert.Equal(XsSyntaxKind.RBRKT, d.CloseBracketToken.Kind());

            var types = Assert.IsType<LocalDeclarationStatementSyntax>(ParseStmt("LOCAL p AS BYTE PTR, s AS System.String, n AS INT[]\r\n"));
            Assert.Equal("Pointer(BYTE)", TreeDump.Shape(types.Declarators[0].Type));
            Assert.Equal("Qualified(Id(System).Id(String))", TreeDump.Shape(types.Declarators[1].Type));
            Assert.Equal("ArrayType(INT)[]", TreeDump.Shape(types.Declarators[2].Type));
        }

        [Fact]
        public void ParseStatement_Expression()
        {
            var stmt = Assert.IsType<ExpressionStatementSyntax>(ParseStmt("x := o:Foo(1)\r\n"));
            Assert.Equal("Assignment[Name, Invocation[MemberAccess(:)[Name, Name], Args(1)]]", TreeDump.Shape(stmt.Expressions.Single()));
            Assert.Equal(XsSyntaxKind.EOS, stmt.Eos.Kind());
        }

        [Fact]
        public void ParseStatement_TrailingGarbage_IsSkippedTriviaOnEos()
        {
            var src = "RETURN 1 2 3\r\n";
            var stmt = Assert.IsType<ReturnStatementSyntax>(ParseStmt(src));
            Assert.Equal(src, stmt.ToFullString());
            Assert.Contains(stmt.Eos.LeadingTrivia, t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
        }

        [Fact]
        public void ParseStatementBlock_NestedBlocks_RoundTrip()
        {
            var src =
                "LOCAL i AS INT\r\n" +
                "// comment\r\n" +
                "FOR i := 1 TO 3\r\n" +
                "   IF i > 1\r\n" +
                "      DO WHILE x\r\n" +
                "         x := .F.\r\n" +
                "      END\r\n" +
                "   ELSE\r\n" +
                "      ? i\r\n" +
                "   ENDIF\r\n" +
                "NEXT\r\n" +
                "RETURN i\r\n";
            var block = ParseBlock(src);
            Assert.Equal(src, block.ToFullString());
            Assert.Equal(
                new[] { XsSyntaxKind.LocalDeclarationStatement, XsSyntaxKind.ForStatement, XsSyntaxKind.ReturnStatement },
                block.Statements.Select(s => s.Kind()));
            var ifStmt = (IfStatementSyntax)((ForStatementSyntax)block.Statements[1]).Statements.Statements.Single();
            Assert.IsType<DoWhileStatementSyntax>(ifStmt.Statements.Statements.Single());
            Assert.IsType<QoutStatementSyntax>(ifStmt.ElseClause!.Statements.Statements.Single());
            Assert.False(ifStmt.End.EndKeyword.IsMissing);
        }

        [Fact]
        public void ParseStatementBlock_OuterTerminator_EndsInnerBlock()
        {
            // the IF has no ENDIF: the ENDDO of the enclosing DO WHILE ends the IF block, the IF gets a missing end
            var src = "DO WHILE a\r\n  IF b\r\n    x()\r\nENDDO\r\n";
            var stmt = Assert.IsType<DoWhileStatementSyntax>(ParseStmt(src));
            Assert.Equal(src, stmt.ToFullString());
            Assert.False(stmt.End.EndKeyword.IsMissing);
            var ifStmt = Assert.IsType<IfStatementSyntax>(stmt.Statements.Statements.Single());
            Assert.True(ifStmt.End.EndKeyword.IsMissing);
        }

        /// <summary>
        /// Robustness smoke test: every corpus file parsed as one statement block
        /// (entity lines become UdcStatements or expression statements) terminates, does not throw and is lossless.
        /// </summary>
        [Fact]
        public void ParseStatementBlock_Corpus_TerminatesAndIsLossless()
        {
            var failures = new System.Collections.Generic.List<string>();
            foreach (var file in Corpus.Files())
            {
                var src = System.IO.File.ReadAllText(file);
                try
                {
                    var options = Corpus.OptionsFor(file);
                    var tokens = InternalSyntax.XsTokenAdapter.Lex(LanguageService.CodeAnalysis.Text.SourceText.From(src), options);
                    var parser = new InternalSyntax.XsLanguageParser(tokens, options);
                    var block = parser.ParseStatementBlock(_ => false);
                    var text = block.ToFullString() + parser.EatEndOfFile().ToFullString();
                    if (!parser.IsAtEnd || text != src)
                    {
                        failures.Add(Corpus.ToRelative(file) + ": not lossless");
                    }
                }
                catch (System.Exception ex)
                {
                    failures.Add(Corpus.ToRelative(file) + ": " + ex.GetType().Name + " " + ex.Message);
                }
            }
            Assert.True(failures.Count == 0, string.Join("\n", failures.Take(20)));
        }

        /// <summary>The statements of the first FUNCTION of an Ide or Compiler mode parse (VO) of <paramref name="src"/>.</summary>
        private static (XsSyntaxTree Tree, System.Collections.Generic.List<StatementSyntax> Body) ParseFunction(string src, XsParseMode mode = XsParseMode.Ide)
        {
            var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(src), VO, mode);
            Assert.Equal(src, tree.Root.ToFullString());
            var function = tree.Root.Members.OfType<FunctionDeclarationSyntax>().First();
            return (tree, function.Body!.Statements.ToList());
        }

        /// <summary>
        /// A command line whose first word is the first match word of a #command rule (the standard header's
        /// SET, TEXT and the file's GETSTATE) is an opaque UdcStatement without a diagnostic; a TEXT command takes the raw lines up to
        /// ENDTEXT; a command-shaped line no rule word accounts for gets the Ide mode "unknown command" XS9002. Compiler mode is unchanged.
        /// </summary>
        [Fact]
        public void CommandLines_KnownAndUnknown()
        {
            var src = "#command GETSTATE <t> <s> => RETURN RuntimeState.GetValue<<t>>(<s>)\r\n" +
                "FUNCTION Start() AS DWORD\r\n" +
                "SET DELETED ON\r\n" +
                "TEXT TO cVar\r\n" +
                "some text !!! (\r\n" +
                "  ENDIF x y\r\n" +
                "ENDTEXT\r\n" +
                "GETSTATE DWORD Set.Cpu\r\n";
            var (tree, body) = ParseFunction(src);
            Assert.Equal(new[] { XsSyntaxKind.UdcStatement, XsSyntaxKind.UdcStatement, XsSyntaxKind.UdcStatement }, body.Select(s => s.Kind()));
            Assert.Empty(tree.GetParseDiagnostics());
            var text = (UdcStatementSyntax)body[1];
            Assert.Equal("TEXT TO cVar\r\nsome text !!! (\r\n  ENDIF x y\r\nENDTEXT\r\n", text.ToFullString());
            Assert.Equal("ENDTEXT", text.Tokens.Last(t => t.Kind() != XsSyntaxKind.EOS).Text);
            Assert.Equal(XsSyntaxKind.EOS, text.Eos.Kind());

            // no rule word: the XS9002 "unknown command", on the first token
            var (unknown, unknownBody) = ParseFunction("FUNCTION Start() AS VOID\r\nFOOBAR x y\r\nRETURN\r\n");
            var foobar = Assert.IsType<UdcStatementSyntax>(unknownBody[0]);
            var diagnostic = Assert.Single(unknown.GetParseDiagnostics());
            Assert.Equal(9002, diagnostic.Code);
            Assert.Contains("unknown command 'FOOBAR'", diagnostic.GetMessage());
            Assert.Equal(foobar.Tokens[0].Span, diagnostic.Location.SourceSpan);
            // A stray CATCH line is a UDC line with the diagnostic too (no rule defines CATCH)
            var (stray, _) = ParseFunction("FUNCTION Start() AS VOID\r\nCATCH e\r\nRETURN\r\n");
            Assert.Equal(9002, Assert.Single(stray.GetParseDiagnostics()).Code);
            // a grammar statement (XSharp.g4 #doStmt) has none: it is DoStatementSyntax, no longer opaque
            var (doStmt, doBody) = ParseFunction("FUNCTION Start() AS VOID\r\nDO Proc WITH a\r\nRETURN\r\n");
            Assert.IsType<DoStatementSyntax>(doBody[0]);
            Assert.Empty(doStmt.GetParseDiagnostics());

            // Compiler mode: no rule set, the lines are expression statements with their errors (the compiler expands UDCs first)
            var (compiler, compilerBody) = ParseFunction("FUNCTION Start() AS VOID\r\nSET DELETED ON\r\nRETURN\r\n", XsParseMode.Compiler);
            Assert.IsType<ExpressionStatementSyntax>(compilerBody[0]);
            Assert.NotEmpty(compiler.GetParseDiagnostics());
            Assert.Null(compiler.UdcRuleSet);
            Assert.Null(compiler.UdcOracle);
        }

        /// <summary>
        /// An END line whose end keyword is a command word (the standard header's #xcommand END &lt;kw&gt; &lt;*any*&gt;) keeps the
        /// rest of the line as command text without a diagnostic (R737 END CLASS, a TAB and 1); without the standard header it stays
        /// a skipped token.
        /// </summary>
        [Fact]
        public void EndLine_GarbageBehindCommandWord_IsCommandText()
        {
            var src = "CLASS Foo\r\nEXPORT x AS INT\r\nEND CLASS\t1\r\n";
            var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(src), VO, XsParseMode.Ide);
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.Empty(tree.GetParseDiagnostics());
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            var end = Assert.IsType<EndClauseSyntax>(type.End);
            Assert.Equal(XsSyntaxKind.CLASS, end.TrailingToken.Kind());
            Assert.Contains(end.Eos.LeadingTrivia, t => t.Kind() == XsSyntaxKind.CommandTextTrivia && t.ToFullString() == "1");

            var specific = new LanguageService.CodeAnalysis.XSharp.XSharpSpecificCompilationOptions { Dialect = LanguageService.CodeAnalysis.XSharp.XSharpDialect.VO };
            specific.SetNoStdDef(true);
            var noStd = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(src),
                LanguageService.CodeAnalysis.XSharp.XSharpParseOptions.Default.WithXSharpSpecificOptions(specific), XsParseMode.Ide);
            Assert.Equal(1073, Assert.Single(noStd.GetParseDiagnostics()).Code);
        }

        /// <summary>
        /// A statement line holding a translate word of the file (#xtranslate WITH &lt;expr&gt; {...}, C890 / R909) that does
        /// not parse is an opaque UdcStatement without a diagnostic; without that rule it is the local declaration with its error.
        /// </summary>
        [Fact]
        public void FileTranslateLine_IsOpaque()
        {
            const string body = "FUNCTION Start() AS VOID\r\nLOCAL arr := WITH Example() {A, B}\r\narr := WITH Example() {A, B}\r\nRETURN\r\n";
            var (tree, statements) = ParseFunction("#xtranslate WITH <expr> {<v1>[, <vN>]} => {<expr>:<v1> [, <expr>:<vN>]}\r\n" + body);
            Assert.Equal(new[] { XsSyntaxKind.UdcStatement, XsSyntaxKind.UdcStatement, XsSyntaxKind.ReturnStatement }, statements.Select(s => s.Kind()));
            Assert.Empty(tree.GetParseDiagnostics());

            var (plain, plainStatements) = ParseFunction(body);
            Assert.Equal(XsSyntaxKind.LocalDeclarationStatement, plainStatements[0].Kind());
            Assert.NotEmpty(plain.GetParseDiagnostics());
            // a line with a translate word that parses keeps its node
            var (valid, validStatements) = ParseFunction("#xtranslate WITH <expr> {<v1>[, <vN>]} => {<expr>:<v1> [, <expr>:<vN>]}\r\n" +
                "FUNCTION Start() AS VOID\r\nLOCAL with := 1 AS INT\r\nRETURN\r\n");
            Assert.Equal(XsSyntaxKind.LocalDeclarationStatement, validStatements[0].Kind());
            Assert.Empty(valid.GetParseDiagnostics());
        }

        /// <summary>
        /// A one-line statement with a syntax error whose first identifier is or abbreviates a
        /// standard-header #command word (TOTAL, INDEX) keeps its diagnostic when the token behind it continues a name (:=, the other
        /// assignments, ':', '.' before a name, '[', '-&gt;', a binary operator that cannot start an expression or a file name): no
        /// standard-header rule takes those there, and the rules that do (RUN := / FIND :=) rewrite the line to the same expression. A
        /// real command line is still opaque, without a diagnostic (<see cref="CommandWordLine_RealCommand_StaysOpaque"/>).
        /// </summary>
        [Theory]
        [InlineData("total := total +")]
        [InlineData("index := x * (2 +")]
        [InlineData("total += (1")]
        [InlineData("total:Foo(1")]
        [InlineData("total.Foo(1")]
        [InlineData("total[1 := 2")]
        [InlineData("total->(Foo(1")]
        [InlineData("total < (1")]
        [InlineData("total == (1")]
        // Not "find := x +" any more, the standard header's FIND rule claims it (CommandLine_ClaimedByRule_IsUdc)
        public void CommandWordLine_ContinuingAName_KeepsItsDiagnostic(string line)
        {
            var src = "FUNCTION F(total AS INT, index AS INT, x AS INT, find AS INT) AS VOID\r\n" + line + "\r\nRETURN\r\n";
            var (ide, body) = ParseFunction(src);
            Assert.IsNotType<UdcStatementSyntax>(body[0]);
            Assert.NotEmpty(ide.GetParseDiagnostics());
            var (compiler, _) = ParseFunction(src, XsParseMode.Compiler);
            Assert.Equal(compiler.GetParseDiagnostics().Count(), ide.GetParseDiagnostics().Count());

            // at member level too (a line outside an entity)
            var member = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(line + "\r\nFUNCTION F() AS VOID\r\nRETURN\r\n"), VO, XsParseMode.Ide);
            Assert.NotEmpty(member.GetParseDiagnostics());
        }

        /// <summary>
        /// A line whose first identifier a command rule of the rule set claims is a UdcStatement without a diagnostic,
        /// also when it starts like an assignment with an error: the standard header's FIND rule takes <c>find := x +</c> (xsc rewrites
        /// it to <c>( find := x+ )</c>), so the compiler's preprocessor accounts for the line.
        /// </summary>
        [Fact]
        public void CommandLine_ClaimedByRule_IsUdc()
        {
            var (tree, body) = ParseFunction("FUNCTION F(find AS INT, x AS INT) AS VOID\r\nfind := x +\r\nRETURN\r\n");
            Assert.IsType<UdcStatementSyntax>(body[0]);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// The command lines of the standard header stay opaque without a diagnostic, also with a path, a
        /// wildcard or a prefix operator behind the command word (corpus: R704 USE .\Test\Test.dbf, R758 SELECT * FROM ...).
        /// The rule set decides as the compiler does. <c>SELECT * FROM ...</c> is an embedded SQL command in FoxPro (FoxProSql.xh) and
        /// in the other xBase dialects (EmbeddedSql.xh); Core has no rule for it, so it keeps its diagnostic there.
        /// <c>SKIP -1 ALIAS Customer</c> matches none of dbcmd.xh's SKIP rules (xsc in VO: XS9002 at ALIAS), so it keeps its diagnostic
        /// too; <c>SKIP -1</c> is the prefix operator case.
        /// </summary>
        [Fact]
        public void CommandWordLine_RealCommand_StaysOpaque()
        {
            var lines = new[]
            {
                "INDEX ON Name TO Names", "TOTAL ON Name TO Totals", "USE .\\Test\\Test.dbf", "USE ..\\Test\\Test.dbf", "SKIP -1",
            };
            var (tree, body) = ParseFunction("FUNCTION F() AS VOID\r\n" + string.Join("\r\n", lines) + "\r\nRETURN\r\n");
            Assert.Equal(Enumerable.Repeat(XsSyntaxKind.UdcStatement, lines.Length).Append(XsSyntaxKind.ReturnStatement), body.Select(s => s.Kind()));
            Assert.Empty(tree.GetParseDiagnostics());

            const string Select = "FUNCTION F()\r\nSELECT * FROM Customer INTO CURSOR Customer\r\nRETURN\r\n";
            foreach (var dialect in new[] { LanguageService.CodeAnalysis.XSharp.XSharpDialect.FoxPro, LanguageService.CodeAnalysis.XSharp.XSharpDialect.VO, LanguageService.CodeAnalysis.XSharp.XSharpDialect.Core })
            {
                var select = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(Select), LanguageService.CodeAnalysis.XSharp.XSharpParseOptions.Default.WithXSharpSpecificOptions(
                    new LanguageService.CodeAnalysis.XSharp.XSharpSpecificCompilationOptions { Dialect = dialect }), XsParseMode.Ide);
                if (dialect == LanguageService.CodeAnalysis.XSharp.XSharpDialect.Core)
                {
                    Assert.NotEmpty(select.GetParseDiagnostics());
                    continue;
                }
                var selectBody = select.Root.Members.OfType<FunctionDeclarationSyntax>().First().Body!.Statements;
                Assert.Equal(new[] { XsSyntaxKind.UdcStatement, XsSyntaxKind.ReturnStatement }, selectBody.Select(s => s.Kind()));
                Assert.Empty(select.GetParseDiagnostics());
            }
            var (skip, _) = ParseFunction("FUNCTION F() AS VOID\r\nSKIP -1 ALIAS Customer\r\nRETURN\r\n");
            Assert.NotEmpty(skip.GetParseDiagnostics());
        }

        /// <summary>
        /// When the preprocessor fails, the command words are unknown, so the UDC lines are not
        /// checked (the earlier behaviour: no "unknown command" diagnostic on every SET / USE line), also after an incremental reparse.
        /// </summary>
        [Fact]
        public void PreprocessorFailure_CommandLinesUnchecked()
        {
            const string src = "FUNCTION F() AS VOID\r\nSET DELETED ON\r\nUSE customer\r\nFOOBAR x y\r\nRETURN\r\n";
            try
            {
                InternalSyntax.XsTokenAdapter.TestFailureHook = _ => throw new InvalidOperationException("forced");
                var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(src), VO, XsParseMode.Ide);
                Assert.True(tree.PreprocessorFailed);
                Assert.Empty(tree.GetParseDiagnostics());
                int at = src.IndexOf("RETURN", StringComparison.Ordinal);
                var edited = tree.ParseIncremental(tree.Text.WithChanges(new LanguageService.CodeAnalysis.Text.TextChange(
                    new LanguageService.CodeAnalysis.Text.TextSpan(at, 0), "SET EXACT ON\r\n")));
                Assert.True(edited.PreprocessorFailed);
                Assert.Empty(edited.GetParseDiagnostics());
            }
            finally
            {
                InternalSyntax.XsTokenAdapter.TestFailureHook = null;
            }
            // with the preprocessor the words are known: only the unknown command has its diagnostic
            var normal = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(src), VO, XsParseMode.Ide);
            Assert.Equal(9002, Assert.Single(normal.GetParseDiagnostics()).Code);
        }

        [Fact]
        public void ParseStatementBlock_StopsAtTerminator()
        {
            var parserText = "x()\r\nENDIF\r\n";
            var tokens = InternalSyntax.XsTokenAdapter.Lex(LanguageService.CodeAnalysis.Text.SourceText.From(parserText), LanguageService.CodeAnalysis.XSharp.XSharpParseOptions.Default);
            var parser = new InternalSyntax.XsLanguageParser(tokens, LanguageService.CodeAnalysis.XSharp.XSharpParseOptions.Default);
            var block = parser.ParseStatementBlock(k => k == XsSyntaxKind.ENDIF);
            Assert.Equal(1, block.Statements.Count);
            Assert.Equal(XsSyntaxKind.ENDIF, parser.CurrentToken.Kind);
        }
    }
}
