//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The Ide parser decides UDC statements from the document's rule set through the oracle
    /// (XsUdcOracle), in the full and in the incremental parse. "UDC" is a <see cref="UdcStatementSyntax"/> without a parse diagnostic
    /// in its span. The tests that set the fault hook or the clock hook or clear the rule-set tables share the non-parallel
    /// <see cref="UdcFaultHookCollection"/>.
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class ParserUdcDecisionTests : IDisposable
    {
        private readonly string _dir = Path.Combine(Path.GetTempPath(), "xs-udc-decision-" + Guid.NewGuid().ToString("N"));

        public ParserUdcDecisionTests()
        {
            Directory.CreateDirectory(_dir);
        }

        public void Dispose()
        {
            XsUdcRuleSets.BuildFaultForTests = null;
            XsUdcRuleSets.ClockForTests = null;
            try
            {
                Directory.Delete(_dir, recursive: true);
            }
            catch (IOException)
            {
                // a file still open on a slow machine: the temp folder is cleaned up later
            }
        }

        private static XSharpParseOptions Options(XSharpDialect dialect, bool noStdDef = false)
        {
            var specific = new XSharpSpecificCompilationOptions { Dialect = dialect };
            if (noStdDef)
            {
                specific.SetNoStdDef(true);
            }
            return XSharpParseOptions.Default.WithXSharpSpecificOptions(specific);
        }

        private static string Lines(params string[] lines) => string.Concat(lines.Select(l => l + "\r\n"));

        private static XsSyntaxTree Parse(string text, XSharpDialect dialect = XSharpDialect.VO, string path = "", bool noStdDef = false,
            XsParseMode mode = XsParseMode.Ide)
            => XsSyntaxTree.ParseText(SourceText.From(text), Options(dialect, noStdDef), mode, path);

        private string NewPath(string name = "doc") => Path.Combine(_dir, name + Guid.NewGuid().ToString("N") + ".prg");

        private static XsSyntaxTree Edit(XsSyntaxTree tree, int position, int deleteLength, string insert)
            => (XsSyntaxTree)tree.WithChangedText(tree.Text.WithChanges(new TextChange(new TextSpan(position, deleteLength), insert)));

        /// <summary>The statement whose first token starts at the first occurrence of <paramref name="lineText"/>.</summary>
        private static StatementSyntax StatementAt(XsSyntaxTree tree, string lineText, int occurrence = 0)
        {
            int position = -1;
            for (int i = 0; i <= occurrence; i++)
            {
                position = tree.Text.ToString().IndexOf(lineText, position + 1, StringComparison.Ordinal);
                Assert.True(position >= 0, "no '" + lineText + "' in the text");
            }
            return tree.Root.DescendantNodes().OfType<StatementSyntax>().Single(s => s.SpanStart == position);
        }

        /// <summary>The parse diagnostics that start in the span of <paramref name="node"/>.</summary>
        private static List<LanguageService.CodeAnalysis.Diagnostic> DiagnosticsIn(XsSyntaxTree tree, XsSyntaxNode node)
            => tree.GetParseDiagnostics().Where(d => node.Span.Contains(d.Location.SourceSpan.Start)).ToList();

        /// <summary>The statement at <paramref name="lineText"/> is a UDC statement without a diagnostic.</summary>
        private static UdcStatementSyntax AssertUdc(XsSyntaxTree tree, string lineText, int occurrence = 0)
        {
            var udc = Assert.IsType<UdcStatementSyntax>(StatementAt(tree, lineText, occurrence));
            Assert.Empty(DiagnosticsIn(tree, udc));
            return udc;
        }

        private static IEnumerable<UdcStatementSyntax> UdcStatements(XsSyntaxTree tree) => tree.Root.DescendantNodes().OfType<UdcStatementSyntax>();

        private static void AssertEqualsFullParse(XsSyntaxTree tree)
        {
            var full = XsSyntaxTree.ParseText(tree.Text, tree.Options, tree.Mode, tree.FilePath);
            Assert.Equal(tree.Text.ToString(), tree.Root.ToFullString());
            Assert.Equal(TreeDump.Full(full.Root), TreeDump.Full(tree.Root));
        }

        // ---------------------------------------------------------------------------------------------------------
        // The decision (full parse)
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>A statement whose first token a header #command matches is UDC also when it parses as an expression (FoxPro ASSERT).</summary>
        [Fact]
        public void Assert_WithHeaderRule_IsUdc()
        {
            var tree = Parse(Lines("FUNCTION F(x)", "Assert(x > 0)", "RETURN x"), XSharpDialect.FoxPro);

            AssertUdc(tree, "Assert(x > 0)");
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.NotNull(tree.UdcRuleSet);
        }

        [Fact]
        public void Assert_NoStdDef_IsExpressionStatement()
        {
            var tree = Parse(Lines("FUNCTION F(x)", "Assert(x > 0)", "RETURN x"), XSharpDialect.FoxPro, noStdDef: true);

            Assert.IsType<ExpressionStatementSyntax>(StatementAt(tree, "Assert(x > 0)"));
            Assert.Empty(tree.GetParseDiagnostics());
        }

        /// <summary>Lines that start with a keyword are never claimed, so the rules that restate native end lines do not take them.</summary>
        [Fact]
        public void NativeEndLines_StayNative_BlocksClosed()
        {
            var vo = Parse(Lines("FUNCTION F() AS VOID", "LOCAL i AS INT", "FOR i := 1 TO 3", "NEXT i", "RETURN",
                "CLASS Foo", "END CLASS Foo"));
            var forStatement = Assert.IsType<ForStatementSyntax>(StatementAt(vo, "FOR i"));
            Assert.False(forStatement.End.EndKeyword.IsMissing);
            var type = vo.Root.DescendantNodes().OfType<TypeDeclarationSyntax>().Single();
            Assert.False(type.End!.EndKeyword.IsMissing);
            Assert.Contains(type.End.Eos.LeadingTrivia, t => (XsSyntaxKind)t.RawKind == XsSyntaxKind.CommandTextTrivia && t.ToString().Trim() == "Foo");
            Assert.Empty(vo.GetParseDiagnostics());

            var xpp = Parse(Lines("FUNCTION F()", "LOCAL i", "FOR i := 1 TO 3", "ENDFOR", "RETURN NIL"), XSharpDialect.XPP);
            var xppFor = Assert.IsType<ForStatementSyntax>(StatementAt(xpp, "FOR i"));
            Assert.False(xppFor.End.EndKeyword.IsMissing);
            Assert.Empty(xpp.GetParseDiagnostics());
        }

        /// <summary>
        /// A DEFINE line in a body that a command-type rule claims (FoxPro's DEFINE POPUP / BAR of VFPMenuSupport.xh) is no
        /// DEFINE entity: the preprocessor rewrites it before the compiler's parser sees it, so the method goes on. It is parsed as
        /// a statement and, being a keyword-first line with an error on which a rule matches, read as a UDC statement (it is not
        /// claimed up front). Without the rule the line still ends the method as a DEFINE entity.
        /// </summary>
        [Theory]
        [InlineData(true)]
        [InlineData(false)]
        public void DefineLineInBody_ClaimedByCommand_IsUdcNotEntity(bool withRules)
        {
            var rules = withRules
                ? new[] { "#command DEFINE POPUP <name> [<*rest*>] => DefinePopup(<(name)>)", "#command DEFINE BAR <n> OF <p> PROMPT <c> [<*rest*>] => DefineBar(<n>, <(p)>, <c>)" }
                : Array.Empty<string>();
            var text = Lines(rules.Concat(new[] {
                "CLASS Tests",
                "    METHOD Build() AS VOID",
                "        LOCAL x AS INT",
                "        DEFINE POPUP mdt_pop1",
                "        DEFINE BAR 1 OF mdt_pop1 PROMPT \"Open\"",
                "        x := 1",
                "    END METHOD",
                "END CLASS" }).ToArray());
            var tree = Parse(text, XSharpDialect.FoxPro);

            var defines = tree.Root.DescendantNodes().OfType<DefineDeclarationSyntax>().ToList();
            if (withRules)
            {
                AssertUdc(tree, "DEFINE POPUP mdt_pop1");
                AssertUdc(tree, "DEFINE BAR 1 OF");
                Assert.Empty(defines);
                var method = tree.Root.DescendantNodes().OfType<MethodDeclarationSyntax>().Single();
                Assert.Contains("x := 1", method.ToString());
                Assert.Empty(tree.GetParseDiagnostics());
            }
            else
            {
                Assert.NotEmpty(defines);
            }
        }

        /// <summary>A match by a translate rule alone does not change the statement's shape.</summary>
        [Fact]
        public void TranslateOnly_StaysExpression()
        {
            var tree = Parse(Lines("#xtranslate NOW() => DateTime.Now", "FUNCTION F() AS VOID", "LOCAL x", "x := NOW()", "RETURN"));

            Assert.IsType<ExpressionStatementSyntax>(StatementAt(tree, "x := NOW()"));
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void AbbreviatedAndCaseVariant_Claimed()
        {
            var tree = Parse(Lines("#command FROBNICATE <x> => ? <x>", "FUNCTION F() AS VOID", "FROB 1", "frobnicate 1", "FROBX 1", "RETURN"));

            AssertUdc(tree, "FROB 1");
            AssertUdc(tree, "frobnicate 1");
            var frobx = StatementAt(tree, "FROBX 1");
            var error = Assert.Single(DiagnosticsIn(tree, frobx));
            Assert.Equal(9002, error.Code);
            Assert.Equal(tree.Text.ToString().IndexOf("FROBX", StringComparison.Ordinal), error.Location.SourceSpan.Start);
        }

        /// <summary>The rule set a statement sees is the one above its line (the directive ordinal), as the preprocessor applies it.</summary>
        [Fact]
        public void OwnCommand_AboveAndBelow_ByOrdinal()
        {
            var tree = Parse(Lines("FUNCTION F() AS VOID", "FOO 1", "RETURN", "#command FOO <x> => QOut(<x>)", "FUNCTION G() AS VOID", "FOO 1", "RETURN"));

            var above = StatementAt(tree, "FOO 1");
            var error = Assert.Single(DiagnosticsIn(tree, above));
            Assert.Equal(9002, error.Code);
            Assert.Contains("unknown command 'FOO'", error.GetMessage());
            AssertUdc(tree, "FOO 1", occurrence: 1);
        }

        [Fact]
        public void ContinuedStatement_Claimed()
        {
            var text = Lines("#command FOO <x> <y> => QOut(<x>, <y>)", "FUNCTION F() AS VOID", "FOO 1 ;", "   2", "RETURN");
            var tree = Parse(text);

            var udc = AssertUdc(tree, "FOO 1");
            Assert.Equal(new[] { "FOO", "1", "2" }, udc.Tokens.Select(t => t.Text).ToArray());
            Assert.Equal(text.IndexOf("2\r\nRETURN", StringComparison.Ordinal) + 1, udc.Tokens.Last().Span.End);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void MemberLevel_Claimed()
        {
            var tree = Parse(Lines("#command PROPCMD <n> => PROPERTY <n> AS INT AUTO", "CLASS Foo", "PROPCMD Bar", "END CLASS"));

            var member = tree.Root.DescendantNodes().OfType<UdcMemberDeclarationSyntax>().Single();
            Assert.Equal("PROPCMD", member.Statement.Tokens.First().Text);
            Assert.Empty(tree.Root.DescendantNodes().OfType<PropertyDeclarationSyntax>());
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void UnknownCommand_XS9002_OnlyUnclaimed()
        {
            var text = Lines("FUNCTION F() AS VOID", "USE customer", "FROB2 customer", "RETURN");
            var tree = Parse(text);

            AssertUdc(tree, "USE customer");
            var error = Assert.Single(tree.GetParseDiagnostics());
            Assert.Equal(9002, error.Code);
            Assert.Equal(text.IndexOf("FROB2", StringComparison.Ordinal), error.Location.SourceSpan.Start);
        }

        [Fact]
        public void TextBlock_FromRuleSet()
        {
            var tree = Parse(Lines("FUNCTION F() AS VOID", "LOCAL cVar", "TEXT TO cVar", "abc", "ENDTEXT", "RETURN"));

            var udc = AssertUdc(tree, "TEXT TO cVar");
            Assert.Contains(udc.Tokens, t => t.Text == "abc");
            Assert.Contains(udc.Tokens, t => t.Text == "ENDTEXT");
            Assert.Single(UdcStatements(tree));
            Assert.Empty(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// The parser, the blocks and the colors of one document (the same tree): <see cref="IdeFile.Blocks"/>,
        /// <see cref="IdeFile.LocalsByEntity"/> and the token view of <see cref="XsIdeDocument.Parse"/>.
        /// </summary>
        private static (XsSyntaxTree Tree, IdeFile File, IdeTokenView View) ParseDocument(string text, string dialect)
        {
            var result = XsIdeDocument.Parse(text, new IdeParseOptions
            {
                Dialect = dialect,
                VsValues = new[] { "dialect:" + dialect },
                Blocks = true,
                Locals = true,
            }).Current;
            Assert.Null(result.File.Crash);
            return (result.Tokens.Tree, result.File, result.Tokens);
        }

        /// <summary>The lines (0 based) on which the token view types a token TEXT_STRING_CONST (a text block's text line).</summary>
        private static List<int> TextLines(IdeTokenView view)
        {
            var lines = new List<int>();
            for (int line = 0; line < view.LineCount; line++)
            {
                if (view.PiecesOnLine(line, false).Any(p => p.Kind == LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.TEXT_STRING_CONST))
                {
                    lines.Add(line);
                }
            }
            return lines;
        }

        /// <summary>The UdcStatements the parser made a text block of (only ParseTextBlock puts EOS tokens into the token list).</summary>
        private static List<UdcStatementSyntax> TextStatements(XsSyntaxTree tree)
            => UdcStatements(tree).Where(s => s.Tokens.Any(t => t.Kind() == XsSyntaxKind.EOS)).ToList();

        /// <summary>
        /// A line whose first word only begins with "Text" (TextMode, TextBox1, Text2: no #xcommand TEXT abbreviation, a
        /// longer word never matches) is no text block, so the local declared below it survives; the parser, the blocks (BlockBuilder)
        /// and the colors (IdeTokenView) agree. <c>TextBox x</c> is an unknown command (XS9002), still no text block.
        /// </summary>
        [Theory]
        [InlineData("VO", "TextMode")]
        [InlineData("VO", "TextBox1:Show()")]
        [InlineData("VO", "TextColor := 1")]
        [InlineData("VO", "Text2")]
        [InlineData("VO", "TextBox x")]
        [InlineData("FoxPro", "TextMode")]
        [InlineData("FoxPro", "TextBox1:Show()")]
        [InlineData("FoxPro", "TextColor := 1")]
        [InlineData("FoxPro", "Text2")]
        [InlineData("FoxPro", "TextBox x")]
        public void TextPrefixedWord_NoTextBlock_LocalBelowSurvives(string dialect, string line)
        {
            var text = Lines("FUNCTION Start()", "LOCAL TextMode, TextBox1, TextColor, Text2", line, "LOCAL y", "y := 1", "RETURN y");
            var (tree, file, view) = ParseDocument(text, dialect);

            int position = text.IndexOf("\r\n" + line + "\r\n", StringComparison.Ordinal) + 2;
            var statement = tree.Root.DescendantNodes().OfType<StatementSyntax>().Single(s => s.SpanStart == position);
            if (line.StartsWith("TextBox x", StringComparison.Ordinal))
            {
                var udc = Assert.IsType<UdcStatementSyntax>(statement);
                Assert.Equal(9002, Assert.Single(DiagnosticsIn(tree, udc)).Code);
            }
            else
            {
                Assert.IsType<ExpressionStatementSyntax>(statement);
                Assert.Empty(tree.GetParseDiagnostics());
            }
            Assert.Empty(TextStatements(tree));
            Assert.Contains("y", file.LocalsByEntity["|Function|Start|0"].Select(l => l.Name));
            Assert.IsType<LocalDeclarationStatementSyntax>(StatementAt(tree, "LOCAL y"));
            Assert.DoesNotContain(file.Blocks, b => b.Keyword == "PP_text");
            Assert.Empty(TextLines(view));
        }

        /// <summary>
        /// TEXT TO cVar ... ENDTEXT is still a text block (VO and FoxPro); a file #command's word abbreviated to four
        /// characters starts one too, the longer word does not (an unknown command), and the rule starts none above its directive line
        /// (the ordinal). A TEXT TO without body lines in front of the next entity keeps its open block. Parser, blocks and colors agree.
        /// </summary>
        [Theory]
        [InlineData("VO")]
        [InlineData("FoxPro")]
        public void TextBlocks_ExactWord_ParserBlocksAndColorsAgree(string dialect)
        {
            var text = Lines(
                "FUNCTION Start()",             // 0
                "LOCAL cVar, dVar",             // 1
                "MYTE cVar",                    // 2: above the rule's directive line: no rule, no text block
                "LOCAL a",                      // 3
                "RETURN cVar",                  // 4
                "#command MYTEXTBLOCK <v> => #text := <v>",     // 5
                "FUNCTION Other()",             // 6
                "LOCAL cVar, dVar",             // 7
                "TEXT TO cVar",                 // 8
                "some text",                    // 9
                "ENDTEXT",                      // 10
                "MYTE dVar",                    // 11: the four-character abbreviation of the #command
                "more text",                    // 12
                "ENDTEXT",                      // 13
                "MYTEXTBLOCKX dVar",            // 14: a longer word: an unknown command
                "LOCAL b",                      // 15
                "TEXT TO dVar",                 // 16: no body lines before the next entity
                "FUNCTION Last()",              // 17
                "RETURN NIL");                  // 18
            var (tree, file, view) = ParseDocument(text, dialect);

            // the parser: text blocks at TEXT TO cVar and MYTE dVar (the one at line 16 has no body lines, so no EOS in its tokens)
            var lines = tree.Text.Lines;
            Assert.Equal(new[] { 8, 11 }, TextStatements(tree).Select(s => lines.GetLineFromPosition(s.SpanStart).LineNumber));
            Assert.Equal(9002, Assert.Single(DiagnosticsIn(tree, StatementAt(tree, "MYTE cVar"))).Code);
            Assert.Equal(9002, Assert.Single(DiagnosticsIn(tree, StatementAt(tree, "MYTEXTBLOCKX dVar"))).Code);
            Assert.Contains("a", file.LocalsByEntity["|Function|Start|0"].Select(l => l.Name));
            Assert.Contains("b", file.LocalsByEntity["|Function|Other|0"].Select(l => l.Name));
            // the blocks: closed at the two ENDTEXT lines, the TEXT TO in front of FUNCTION Last open; the colors: the text lines only
            Assert.Equal(new[] { (8, true), (11, true), (16, false) },
                file.Blocks.Where(b => b.Keyword == "PP_text").Select(b => (lines.GetLineFromPosition(b.Token.Start).LineNumber, b.Closed)));
            Assert.Equal(new[] { 9, 12 }, TextLines(view));
        }

        /// <summary>
        /// The END-line rule takes the rest of the line only when the end keyword is the word of a #command-type rule
        /// above the line. <c>ENDIF 1</c> under <c>#command ENDINGWORD</c> alone (its key <c>ENDI</c> fits ENDIF, the rule word does not:
        /// as <c>ENDCLASS</c> fits the <c>ENDC</c> key of <c>#command ENDCASE</c>) keeps its diagnostic, and so does an <c>ENDIF 1</c>
        /// above the file's own <c>#command ENDIF</c> (the ordinal); below it the rest of the line is command text. The standard header's
        /// <c>#xcommand ENDCLASS</c> (XBase++) and <c>#command ENDIF</c> (VO) take theirs.
        /// </summary>
        [Fact]
        public void EndLine_ExactCommandWord_KeepsDiagnostic()
        {
            var text = Lines(
                "#command ENDINGWORD <x> => QOut(<x>)",
                "FUNCTION F(x) AS VOID",
                "IF x",
                "ENDIF 1 2",                    // the end line takes one trailing token (NEXT i), the 2 is the rest of the line
                "RETURN",
                "#command ENDIF <*any*> => ENDIF",
                "FUNCTION G(x) AS VOID",
                "IF x",
                "ENDIF 3 4",
                "RETURN");
            var tree = Parse(text, noStdDef: true);
            Assert.True(tree.UdcRuleSet!.MayStartCommand("ENDIF"));     // the key lookup (the old test) passes ENDIF through ENDINGWORD's key
            var errors = tree.GetParseDiagnostics().ToList();
            Assert.True(errors.Count == 1, errors.Count + ": " + string.Join(" | ", errors.Select(e => e.Location.SourceSpan.Start + " " + e)));
            Assert.Equal(text.IndexOf("ENDIF 1 2", StringComparison.Ordinal) + "ENDIF 1 ".Length, errors[0].Location.SourceSpan.Start);

            Assert.Empty(Parse(Lines("FUNCTION F(x) AS VOID", "IF x", "ENDIF 1 2", "RETURN")).GetParseDiagnostics());
            Assert.Empty(Parse(Lines("CLASS Foo", "ENDCLASS 1 2"), XSharpDialect.XPP).GetParseDiagnostics());
        }

        /// <summary>A failed rule-set build leaves the parse lenient: nothing claimed (the FoxPro header's ASSERT), no XS9002.</summary>
        [Fact]
        public void FailedRuleSet_Lenient()
        {
            var path = NewPath();
            var fault = new InvalidOperationException("rule set fault for the test");
            XsUdcRuleSets.BuildFaultForTests = (layer, p) => layer == "file" && string.Equals(p, path, StringComparison.OrdinalIgnoreCase) ? fault : null;
            try
            {
                var tree = Parse(Lines("#command MYCMD <x> => QOut(<x>)", "FUNCTION F(x) AS VOID", "FROB2 customer", "Assert(x)", "RETURN"), XSharpDialect.FoxPro, path: path);

                Assert.Null(tree.UdcRuleSet);
                Assert.Null(tree.UdcOracle);
                Assert.Same(fault, tree.UdcRulesFailure);
                Assert.False(tree.UdcRulesPending);
                Assert.Empty(DiagnosticsIn(tree, StatementAt(tree, "FROB2 customer")));
                Assert.IsType<ExpressionStatementSyntax>(StatementAt(tree, "Assert(x)"));
            }
            finally
            {
                XsUdcRuleSets.BuildFaultForTests = null;
                XsUdcRuleSets.Clear();      // the latch of the file key
            }
        }

        /// <summary>Soft keywords that start header commands are claimed at a statement start; accessor lines stay accessors.</summary>
        [Fact]
        public void SoftKeywordFirst_Claimed_AccessorsStayNative()
        {
            var tree = Parse(Lines(
                "FUNCTION F(x) AS VOID",
                "DEFAULT x TO 1",
                "SET EXACT ON",
                "RETURN",
                "CLASS C",
                "PRIVATE _p AS INT",
                "PROPERTY P AS INT",
                "    GET",
                "        RETURN _p",
                "    END GET",
                "    SET",
                "        _p := value",
                "    END SET",
                "END PROPERTY",
                "EVENT E AS System.EventHandler",
                "    ADD",
                "        NOP",
                "    END ADD",
                "    REMOVE",
                "        NOP",
                "    END REMOVE",
                "END EVENT",
                "END CLASS"));

            AssertUdc(tree, "DEFAULT x TO 1");
            AssertUdc(tree, "SET EXACT ON");
            var property = tree.Root.DescendantNodes().OfType<PropertyDeclarationSyntax>().Single();
            Assert.Equal(new[] { "GET", "SET" }, property.Accessors.Select(a => a.Keyword.Text).ToArray());
            var ev = tree.Root.DescendantNodes().OfType<EventDeclarationSyntax>().Single();
            Assert.Equal(new[] { "ADD", "REMOVE" }, ev.Accessors.Select(a => a.Keyword.Text).ToArray());
            Assert.Equal(2, UdcStatements(tree).Count());
            Assert.Empty(tree.GetParseDiagnostics());
        }

        /// <summary>The prefilter: a statement whose first identifier no command rule key fits is never asked.</summary>
        [Fact]
        public void Prefilter_NoCandidate_NoAsk()
        {
            var lines = new List<string> { "FUNCTION F() AS VOID", "LOCAL nValue AS INT" };
            for (int i = 0; i < 100; i++)
            {
                lines.Add("nValue := nValue + " + i);
                lines.Add("Calculate(nValue)");
            }
            lines.Add("RETURN");
            var tree = Parse(Lines(lines.ToArray()));

            var oracle = Assert.IsType<XsUdcOracle>(tree.UdcOracle);
            Assert.Equal(0, oracle.Asked);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void CompilerMode_NoRuleSet()
        {
            var tree = Parse(Lines("FUNCTION F(x)", "Assert(x)", "RETURN x"), XSharpDialect.FoxPro, mode: XsParseMode.Compiler);

            Assert.Null(tree.UdcRuleSet);
            Assert.Null(tree.UdcOracle);
            Assert.Empty(tree.DirectiveStarts);
            Assert.IsType<ExpressionStatementSyntax>(StatementAt(tree, "Assert(x)"));
        }

        // ---------------------------------------------------------------------------------------------------------
        // Incremental parse
        // ---------------------------------------------------------------------------------------------------------

        [Fact]
        public void Incremental_SliceClaimsAsFullParse()
        {
            var text = Lines("FUNCTION F(x)", "Assert(x > 0)", "Assert(x < 10)", "RETURN x", "", "FUNCTION G()", "RETURN 1");
            var t0 = Parse(text, XSharpDialect.FoxPro);
            Assert.Equal(2, UdcStatements(t0).Count());

            var t1 = Edit(t0, text.IndexOf("RETURN x", StringComparison.Ordinal) + 8, 0, "y");

            Assert.True(t1.LastParseWasIncremental);
            Assert.Same(t0.UdcRuleSet, t1.UdcRuleSet);
            Assert.Equal(2, UdcStatements(t1).Count());
            AssertEqualsFullParse(t1);
        }

        /// <summary>Typing in the second line of a continued UDC statement; the oracle reads the whole statement.</summary>
        [Fact]
        public void Incremental_EditInContinuedUdcStatement_EqualsFullParse()
        {
            var text = Lines("#command FOO <x> <y> => QOut(<x>, <y>)", "FUNCTION F() AS VOID", "FOO 1 ;", "   2", "RETURN", "", "FUNCTION G() AS VOID", "RETURN");
            var t0 = Parse(text);
            AssertUdc(t0, "FOO 1");

            var t1 = Edit(t0, text.IndexOf("   2", StringComparison.Ordinal) + 4, 0, "3");

            Assert.True(t1.LastParseWasIncremental);
            var udc = AssertUdc(t1, "FOO 1");
            Assert.Equal("23", udc.Tokens.Last().Text);
            AssertEqualsFullParse(t1);
        }

        /// <summary>A changed include is noticed at the next edit, which parses in full with the new rule set.</summary>
        [Fact]
        public void Incremental_IncludeChanged_FullParseWithNewSet()
        {
            long now = 1_000_000;
            XsUdcRuleSets.ClockForTests = () => now;
            var include = Path.Combine(_dir, "cmds" + Guid.NewGuid().ToString("N") + ".xh");
            File.WriteAllText(include, "#command INCCMD <x> => QOut(<x>)\r\n");
            var text = Lines("#include \"" + include + "\"", "FUNCTION F() AS VOID", "INCCMD 1", "RETURN", "", "FUNCTION G() AS VOID", "RETURN");
            var t0 = Parse(text, path: NewPath());
            AssertUdc(t0, "INCCMD 1");
            Assert.NotNull(t0.UdcRuleSet);

            File.WriteAllText(include, "#command INCCMD <x> => QOut(<x>)\r\n#command OTHERCMD <x> => QOut(<x>)\r\n");
            File.SetLastWriteTimeUtc(include, DateTime.UtcNow.AddMinutes(1));
            now += XsUdcRuleSets.CheckIntervalMs + 1;
            var t1 = Edit(t0, text.LastIndexOf("RETURN", StringComparison.Ordinal), 0, "OTHERCMD 2\r\n");

            Assert.Equal(XsReparseOutcome.UdcRulesChanged, t1.LastReparseOutcome);
            Assert.NotNull(t1.UdcRuleSet);
            Assert.NotSame(t0.UdcRuleSet, t1.UdcRuleSet);
            AssertUdc(t1, "OTHERCMD 2");
        }

        [Fact]
        public void Incremental_DirectiveEdit_FullParse()
        {
            var text = Lines("#command FOO <x> => QOut(<x>)", "FUNCTION F() AS VOID", "FOO 1", "RETURN");
            var t0 = Parse(text);

            var t1 = Edit(t0, text.IndexOf("QOut", StringComparison.Ordinal), 0, "Q");

            Assert.False(t1.LastParseWasIncremental);
            AssertUdc(t1, "FOO 1");
            AssertEqualsFullParse(t1);
        }

        /// <summary>The file-layer table cleared between two versions; the next parse rebuilds with the same decisions.</summary>
        [Fact]
        public void RuleSets_TableCleared_NextParseSameDecisions()
        {
            var text = Lines("#command FOO <x> => QOut(<x>)", "FUNCTION F() AS VOID", "FOO 1", "USE customer", "RETURN", "", "FUNCTION G() AS VOID", "RETURN");
            var t0 = Parse(text, path: NewPath());
            var before = UdcStatements(t0).Select(s => s.Span).ToArray();
            Assert.Equal(2, before.Length);

            XsUdcRuleSets.Clear();
            var t1 = Edit(t0, text.Length, 0, "// end\r\n");

            Assert.NotNull(t1.UdcRuleSet);
            Assert.NotSame(t0.UdcRuleSet, t1.UdcRuleSet);
            Assert.Equal(before, UdcStatements(t1).Select(s => s.Span).ToArray());
            AssertEqualsFullParse(t1);
        }

        // ---------------------------------------------------------------------------------------------------------
        // Directive starts and statement text on the IDE fixtures
        // ---------------------------------------------------------------------------------------------------------

        private static IEnumerable<(string Path, string Dialect, string Text)> IdeFixtures()
            => Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal)
                .Select(p => (p, IdeGoldenTests.DialectOf(p), File.ReadAllText(p)));

        /// <summary>The directive starts of the token adapter (LexFile) equal XsUdcDirectives.Walk over the tree.</summary>
        [Fact]
        public void DirectiveStarts_FromLex_EqualTreeWalk()
        {
            int directives = 0;
            foreach (var (path, dialect, text) in IdeFixtures())
            {
                if (IdeGoldenTests.IsBrokenDirectivesFixture(path))
                {
                    continue;       // today's preprocessor fails on it on purpose: no directive starts
                }
                var tree = XsSyntaxTree.ParseText(SourceText.From(text), XsIdeAdapter.ParseOptionsFor(dialect), XsParseMode.Ide, path);
                Assert.False(tree.PreprocessorFailed, path);
                Assert.Equal(XsUdcDirectives.Walk(tree), tree.DirectiveStarts);
                directives += tree.DirectiveStarts.Count;
            }
            Assert.True(directives > 10, "the fixtures hold " + directives + " directives");
        }

        /// <summary>Records the questions of the parser and forwards them.</summary>
        private sealed class RecordingOracle : IXsUdcOracle
        {
            private readonly IXsUdcOracle _inner;

            public RecordingOracle(IXsUdcOracle inner) => _inner = inner;

            public List<(int First, int Last, int Blank)> Asked { get; } = new List<(int, int, int)>();

            public bool MayClaim(string firstWord) => _inner.MayClaim(firstWord);

            public XsUdcAnswer Ask(int firstTokenStart, int lastTokenEnd, int blankEnd)
            {
                Asked.Add((firstTokenStart, lastTokenEnd, blankEnd));
                return _inner.Ask(firstTokenStart, lastTokenEnd, blankEnd);
            }

            public bool IsCommandWord(string word, int position) => _inner.IsCommandWord(word, position);

            public bool IsTextWord(string word, int position) => _inner.IsTextWord(word, position);
        }

        /// <summary>
        /// F3: the statement text the oracle builds from the parser's token positions (first token, last token, blank end) equals the
        /// text the IDE token view builds for the same line (IdeTokenView.TryGetUdcStatement), for every statement the parser asks
        /// about that starts its line.
        /// </summary>
        [Fact]
        public void StatementText_FromParserPositions_EqualsTokenViewText_OnFixtures()
        {
            int compared = 0;
            foreach (var (path, dialect, text) in IdeFixtures())
            {
                var result = XsIdeDocument.Parse(text, new IdeParseOptions
                {
                    Dialect = dialect,
                    VsValues = new[] { "dialect:" + dialect },
                    SourcePath = path,
                    Blocks = true,
                }).Current;
                Assert.Null(result.File.Crash);
                var view = result.Tokens;
                var tree = view.Tree;
                var source = tree.Text;
                var tokens = XsTokenAdapter.LexFile(source.ToString(), tree.Options, path, out _, out _, out _, out var starts);
                var state = XsUdcOracle.Resolve(source, tree.Options, path, starts!, XsUdcRulesMode.Build);
                Assert.NotNull(state.Oracle);
                var recorder = new RecordingOracle(state.Oracle!);
                new XsLanguageParser(tokens, tree.Options, XsParseMode.Ide, null, recorder).ParseCompilationUnit();
                foreach (var (first, last, blank) in recorder.Asked)
                {
                    // the text as Ask builds it: the line bounds from the characters, the position-based form
                    int lineStart = XsUdcDirectives.LineStart(source, first);
                    int lastLineEnd = XsUdcDirectives.LineEnd(source, Math.Min(Math.Max(first, last), source.Length));
                    var parserText = XsUdcOracle.StatementTextAt(source, lineStart, lastLineEnd, blank);
                    var lines = source.Lines;
                    int firstLine = lines.GetLineFromPosition(lineStart).LineNumber;
                    int lastLine = lines.GetLineFromPosition(lastLineEnd).LineNumber;
                    if (parserText.Substring(0, first - lineStart).Trim().Length > 0)
                    {
                        continue;       // not the first statement of its line: the view reads lines
                    }
                    Assert.True(view.TryGetUdcStatement(firstLine, out int viewFirst, out int viewLast, out _, out string viewText), path + " line " + firstLine);
                    Assert.Equal((firstLine, lastLine), (viewFirst, viewLast));
                    Assert.Equal(viewText, parserText);
                    compared++;
                }
            }
            Assert.True(compared > 10, "only " + compared + " statements compared");
        }
    }
}
