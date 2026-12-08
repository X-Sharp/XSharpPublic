//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using XSharp.LanguageService.FindReferences;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The whole-file token list of the new path (TreeTokenSource.WholeFile, the "bridge" that Find All
    /// References, signature help and lookup take instead of the old XDocument.Tokens lex) against the old whole-file VSParser
    /// lex (SeamFixtures.LexWhole) as the oracle, and the statement tokens around a position (TokenBridge.StatementTokens).
    /// </summary>
    public class TokenBridgeTests
    {
        private static string Join(params string[] lines) => string.Join("\r\n", lines);

        private static readonly string[] VoValues = { "dialect:VO" };

        private static IList<IToken> Bridge(string text)
            => TreeTokenSource.WholeFile(text, SeamFixtures.DocumentPath, "VO", VoValues);

        // a class, a method, a local, an interpolated string, comments, excluded code, an XML doc and a #define line
        private static readonly string Fixture = Join(
            "#define MYVALUE 42",
            "",
            "/// <summary>The class.</summary>",
            "CLASS Foo",
            "    // a line comment",
            "    METHOD Bar(n AS INT) AS STRING",
            "        LOCAL s AS STRING   /* a block comment */",
            "        s := i\"value {n} and {MYVALUE}\"",
            "#ifdef NOT_DEFINED",
            "        s := \"excluded\"",
            "#endif",
            "",
            "        RETURN s",
            "END CLASS",
            "");

        /// <summary>
        /// The whole-file list of an installed source (the inlay hints' tokens on the new path): a tree source gives its own
        /// list without a parse, the same tokens as the bridge's parse of the text; a source of the old path gives null.
        /// </summary>
        [Fact]
        public void WholeFileTokensOf_TreeSourceAsBridge_OldSourceNull()
        {
            var tree = SeamFixtures.New(Fixture, "VO", VoValues);

            var tokens = TokenBridge.WholeFileTokensOf(tree);

            var bridge = Bridge(Fixture);
            Assert.Equal(bridge.Select(Describe), tokens.Select(Describe));
            Assert.Null(TokenBridge.WholeFileTokensOf(SeamFixtures.Old(Fixture, VoValues)));
            Assert.Null(TokenBridge.WholeFileTokensOf(null));
        }

        private static string Describe(IToken t) => string.Join("|", t.Type, t.Channel, t.StartIndex, t.StopIndex, t.Line, t.Column, t.TokenIndex, t.Text);

        [Fact]
        public void WholeFile_Contract()
        {
            var tokens = Bridge(Fixture);
            Assert.NotEmpty(tokens);
            for (int i = 0; i < tokens.Count; i++)
            {
                var t = tokens[i];
                Assert.Equal(i, t.TokenIndex);
                Assert.Same(t, tokens[t.TokenIndex]);
                Assert.IsType<XSharpToken>(t);
            }
            var token = (CommonToken)tokens[0];
            token.Text = "changed";
            Assert.Equal("changed", token.Text);
            Assert.Equal(XSharpLexer.Eof, tokens[tokens.Count - 1].Type);
        }

        [Fact]
        public void WholeFile_FieldsEqualOld_Fixture()
        {
            var old = SeamFixtures.LexWhole(Fixture, VoValues);
            var bridge = Bridge(Fixture);
            SeamFixtures.AssertSameTokens(old, bridge, "fixture");
        }

        [Fact]
        public void WholeFile_FieldsEqualOld_NoFinalLineBreak()
        {
            var text = Fixture.TrimEnd('\r', '\n');
            SeamFixtures.AssertSameTokens(SeamFixtures.LexWhole(text, VoValues), Bridge(text), "no final line break");
        }

        /// <summary>A text block in a function body (FoxPro TEXT ... ENDTEXT): its text lines are TEXT_STRING_CONST tokens, as
        /// the old lexer gives them (the token view decides them from the parsed UDC statement of the block).</summary>
        [Fact]
        public void WholeFile_FieldsEqualOld_TextBlockInBody()
        {
            var text = Join(
                "FUNCTION Start() AS VOID",
                "LOCAL lcText AS STRING",
                "TEXT TO lcText NOSHOW",
                "    @echo off and more words",
                "ENDTEXT",
                "RETURN",
                "");
            var values = new[] { "dialect:FoxPro" };
            SeamFixtures.AssertSameTokens(SeamFixtures.LexWhole(text, values),
                TreeTokenSource.WholeFile(text, SeamFixtures.DocumentPath, "FoxPro", values), "text block");
        }

        /// <summary>An empty line in a text block: the old list holds its line break as a plain NL (the text lines' tokens around
        /// it are TEXT_STRING_CONST).</summary>
        [Fact]
        public void WholeFile_FieldsEqualOld_EmptyLineInTextBlock()
        {
            var text = Join(
                "FUNCTION Start() AS VOID",
                "LOCAL lcText AS STRING",
                "TEXT TO lcText NOSHOW",
                "    first",
                "",
                "    second",
                "ENDTEXT",
                "RETURN",
                "");
            var values = new[] { "dialect:FoxPro" };
            SeamFixtures.AssertSameTokens(SeamFixtures.LexWhole(text, values),
                TreeTokenSource.WholeFile(text, SeamFixtures.DocumentPath, "FoxPro", values), "empty text line");
        }

        /// <summary>A directive on the last line without a line break: the old list ends it with a zero width EOS on the
        /// preprocessor channel before the EOF.</summary>
        [Theory]
        [InlineData("FUNCTION Start() AS VOID\r\n    RETURN\r\n#ifdef NOT_DEFINED\r\n#endif")]
        [InlineData("FUNCTION Start() AS VOID\r\n    RETURN\r\n#define LASTONE 1")]
        public void WholeFile_FieldsEqualOld_DirectiveAtEndOfFile(string text)
        {
            SeamFixtures.AssertSameTokens(SeamFixtures.LexWhole(text, VoValues), Bridge(text), "directive at the end");
        }

        /// <summary>The one listed exception: after a token over several lines (a block comment) the old lexer's Column of the
        /// tokens on its last line counts from the token's start line (old-column-quirk, LineTokensTests); the bridge's Column is
        /// the real one. Every other member equal.</summary>
        [Fact]
        public void WholeFile_MultiLineComment_OnlyTheOldColumnQuirk()
        {
            var text = Join(
                "FUNCTION Start() AS VOID",
                "    LOCAL s AS STRING   /* a block",
                "           comment */ LOCAL t AS INT",
                "    RETURN",
                "");
            var old = SeamFixtures.LexWhole(text, VoValues);
            var bridge = Bridge(text);
            SeamFixtures.AssertSameTokens(old, bridge, "multi-line comment", compareColumn: false);
            int commentEnd = text.IndexOf("*/") + 2;
            int lastLineStart = text.LastIndexOf("\r\n", commentEnd) + 2;
            for (int i = 0; i < old.Count; i++)
            {
                bool quirk = old[i].Line == 3 && old[i].StartIndex >= commentEnd && old[i].StartIndex < text.IndexOf("    RETURN");
                if (!quirk)
                    Assert.True(old[i].Column == bridge[i].Column, "token " + i + " " + SeamFixtures.Show(old[i]) + " / " + SeamFixtures.Show(bridge[i]));
                else
                    Assert.Equal(bridge[i].StartIndex - lastLineStart, bridge[i].Column);
            }
        }

        [Fact]
        public void WholeFile_UdcKeyword_RuleLocation()
        {
            var text = Join(
                "FUNCTION Start() AS VOID",
                "    LOCAL x",
                "    DEFAULT x TO 1",
                "    RETURN",
                "");
            var old = (XSharpToken)SeamFixtures.LexWhole(text, VoValues).First(t => t.Text == "DEFAULT");
            var bridge = (XSharpToken)Bridge(text).First(t => t.Text == "DEFAULT");
            Assert.Equal(XSharpLexer.UDC_KEYWORD, old.Type);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, bridge.Type);
            Assert.NotNull(old.UDCLocation);
            Assert.NotNull(bridge.UDCLocation);
            Assert.Equal((old.UDCLocation.SourceName, old.UDCLocation.Line, old.UDCLocation.Column, old.UDCLocation.Text),
                (bridge.UDCLocation.SourceName, bridge.UDCLocation.Line, bridge.UDCLocation.Column, bridge.UDCLocation.Text));
            Assert.Equal(old.UDCType, bridge.UDCType);
        }

        /// <summary>Inside CachedUdcRulesOnly (signature help on the UI thread) the bridge never builds an uncached
        /// rule set: the document's own command word stays unmarked (no word list). Outside the scope the parse builds the
        /// rules and the word is a UDC keyword.</summary>
        [Fact]
        public void WholeFile_CachedOnly_UncachedRules_NotBuiltAndUnmarked()
        {
            // a command word no other test uses: the file layer of this document is never cached before
            string word = "BRIDGECMD" + System.Guid.NewGuid().ToString("N").Substring(0, 8).ToUpperInvariant();
            var text = Join(
                "#command " + word + " <x> => QOut(<x>)",
                "FUNCTION Start() AS VOID",
                "    " + word + " 1",
                "    RETURN",
                "");
            IList<IToken> pending;
            using (XSharp.Syntax.Ide.XsIdeDocument.CachedUdcRulesOnly())
            {
                pending = Bridge(text);
            }
            // the word of the statement (line 3), not the one of the #command line
            Assert.Equal(XSharpLexer.ID, pending.First(t => t.Text == word && t.Line == 3).Type);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, Bridge(text).First(t => t.Text == word && t.Line == 3).Type);
        }

        [Fact]
        public void StatementTokens_Continued_NameAndArgumentsAsOld()
        {
            var text = Join(
                "FUNCTION Start() AS VOID",
                "    Foo(1, ;",
                "       \"a\")",
                "    RETURN",
                "");
            int position = text.IndexOf("Foo") + 1;
            var old = SeamFixtures.LexWhole(text, VoValues);
            var statement = TokenBridge.StatementTokens(SeamFixtures.New(text, "VO", VoValues), position);

            var oldName = OverloadFilter.NameAt(old, position);
            var newName = OverloadFilter.NameAt(statement, position);
            Assert.NotNull(oldName);
            Assert.NotNull(newName);
            Assert.Equal((oldName.Text, oldName.StartIndex), (newName.Text, newName.StartIndex));

            var oldArguments = OverloadFilter.ArgumentsAt(old, position);
            var newArguments = OverloadFilter.ArgumentsAt(statement, position);
            Assert.NotNull(oldArguments);
            Assert.Equal(2, oldArguments.Count);
            Assert.Equal(Show(oldArguments), Show(newArguments));
        }

        [Fact]
        public void StatementTokens_CaretOnContinuationLine_WholeStatement()
        {
            var text = Join(
                "FUNCTION Start() AS VOID",
                "    Foo(1, ;",
                "       \"a\")",
                "    RETURN",
                "");
            var source = SeamFixtures.New(text, "VO", VoValues);
            var fromFirst = TokenBridge.StatementTokens(source, text.IndexOf("Foo"));
            var fromSecond = TokenBridge.StatementTokens(source, text.IndexOf("\"a\""));
            Assert.Equal(SeamFixtures.Show(fromFirst), SeamFixtures.Show(fromSecond));
            Assert.Contains(fromSecond, t => t.Text == "Foo");
            Assert.DoesNotContain(fromSecond, t => t.Text == "RETURN");
        }

        /// <summary>TokenBridge.Lex takes the dialect, the option values and the path from the file's project as
        /// SourceWalker.NewDocument maps them (ActiveParseOptions: Dialect.ToString(), VsValues): the list equals WholeFile with
        /// those, and differs from WholeFile without the define (values mapped) and with another dialect (dialect mapped).</summary>
        [Fact]
        public void Lex_MapsDialectAndValuesAsSourceWalker()
        {
            var text = Join(
                "#ifdef BRIDGEDEF",
                "FUNCTION Yes() AS VOID",
                "#else",
                "FUNCTION No() AS VOID",
                "#endif",
                "    LOCAL x := .T. AS LOGIC",
                "    RETURN",
                "ENDFUNC",
                "");
            var values = new[] { "dialect:FoxPro", "d:BRIDGEDEF" };
            const string path = @"C:\Test\BridgeMapping.prg";
            var project = new XProject(null, "", @"C:\Test\BridgeMapping" + System.Guid.NewGuid().ToString("N") + ".xsproj");
            try
            {
                project.ResetParseOptions(XParseOptions.FromVsValues(values));
                var file = new XFile(path, project);
                Assert.Equal("FoxPro", project.ParseOptions.Dialect.ToString());

                var bridge = TokenBridge.Lex(file, text);

                SeamFixtures.AssertSameTokens(TreeTokenSource.WholeFile(text, path, "FoxPro", values), bridge, "mapped");
                Assert.NotEqual(SeamFixtures.Show(TreeTokenSource.WholeFile(text, path, "FoxPro", new[] { "dialect:FoxPro" })),
                    SeamFixtures.Show(bridge));
                Assert.NotEqual(SeamFixtures.Show(TreeTokenSource.WholeFile(text, path, "VO", new[] { "dialect:VO", "d:BRIDGEDEF" })),
                    SeamFixtures.Show(bridge));
            }
            finally
            {
                project.Close();
            }
        }

        /// <summary>The signature-help comma count (XSharpVsSignature.CalculateCommaPosition, the loop over a token list)
        /// on the arguments behind the opening parenthesis, lexed with the bridge and with the old lexer.</summary>
        [Fact]
        public void CommaPosition_BridgeEqualsOld()
        {
            const string sigText = "(a, {1, 2}, b(c, d), ";
            var arguments = sigText.Substring(1);
            int lastPos = arguments.Length;
            var old = SeamFixtures.LexWhole(arguments, VoValues);
            var bridge = Bridge(arguments);
            Assert.Equal(3, XSharp.LanguageService.XSharpVsSignature.CalculateCommaPosition(old, lastPos));
            Assert.Equal(3, XSharp.LanguageService.XSharpVsSignature.CalculateCommaPosition(bridge, lastPos));
        }

        private static string Show(IList<IList<IToken>> arguments)
            => arguments == null ? "null"
                : string.Join(" | ", arguments.Select(a => string.Join(" ", a.Select(t => t.Text + "@" + t.StartIndex))));

        // the colors fixture of LineTokensTests without the TEXT block (a tree decision the lexer-only view does not have)
        private static readonly string[] SeamLines =
        {
            "FUNCTION Start(y) AS VOID",            // 0
            "    LOCAL x AS INT",                   // 1
            "    /* block",                         // 2
            "       comment",                       // 3
            "       end */ x := 1",                 // 4
            "    x := 1 + ;",                       // 5
            "        2",                            // 6
            "#ifdef NOT_DEFINED",                   // 7
            "    x := 3",                           // 8
            "#endif",                               // 9
            "    /// <summary>doc</summary>",       // 10
            "#define X 1 // c",                     // 11
            "",                                     // 12
            "    DEFAULT y TO 1",                   // 13
            "    RETURN",                           // 14
        };

        /// <summary>
        /// No old-lexer fallback: the SeamFixtures checks on a lexer-only source (TreeTokenSource.LexOnly):
        /// IsLexOnly, the IToken lines equal the old lexer's (Column aside, as for the tree source), the pieces, non-code lines,
        /// line flags and one-line lexes equal the tree source's, the continuation joined. The document's rules are cached by the
        /// tree source built first, so the lexer-only source marks the UDC words from them (DEFAULT ... TO).
        /// </summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void LexOnlySource_ImplementsSeam(string dialect)
        {
            var text = string.Join("\r\n", SeamLines);
            var values = new[] { "dialect:" + dialect };
            var old = SeamFixtures.Old(text, values);
            var tree = SeamFixtures.New(text, dialect, values);
            var source = SeamFixtures.LexOnly(text, dialect, values);
            Assert.True(source.IsLexOnly);
            Assert.False(tree.IsLexOnly);
            Assert.True(source.HasUdcRules);
            Assert.False(source.IsUdcPending);
            Assert.Equal(1, source.Version);
            Assert.Equal(old.LineCount, source.LineCount);
            for (int line = 0; line < source.LineCount; line++)
            {
                string at = dialect + " line " + line;
                SeamFixtures.AssertSameTokens(old.LineTokens(line, false), source.LineTokens(line, false), at, compareColumn: false);
                Assert.Equal(tree.TokensOnLine(line, false), source.TokensOnLine(line, false));
                Assert.True(tree.IsNonCodeLine(line) == source.IsNonCodeLine(line), at + ": IsNonCodeLine");
                Assert.True(ColorCore.FlagsOf(tree, line) == ColorCore.FlagsOf(source, line), at + ": flags");
                Assert.Equal(tree.LineStart(line), source.LineStart(line));
                var treeLex = tree.LexLine(line);
                var lexOnly = source.LexLine(line);
                Assert.True((treeLex == null) == (lexOnly == null), at + ": LexLine null");
                if (treeLex != null)
                    SeamFixtures.AssertSameTokens(treeLex, lexOnly, at + " LexLine");
            }
            Assert.Equal(XSharpLexer.UDC_KEYWORD, source.LineTokens(13, false).First(t => t.Text == "DEFAULT").Type);
            SeamFixtures.AssertSameTokens(old.LineTokens(5, true), source.LineTokens(5, true), dialect + " line 5 joined", compareColumn: false);
            for (int position = 0; position < text.Length; position += 5)
                Assert.Equal(tree.TokenAt(position), source.TokenAt(position));
            Assert.Equal(text.Substring(4, 10), source.GetText(4, 10));
        }

        /// <summary>
        /// The lexer-only source never builds the document's UDC rules (cached only): with an uncached rule set its
        /// colors and its one-line lex leave the document's own command word unmarked, no udcbuild, no udcfallback and no pending
        /// source; once the rules are built (here by a tree source of the same text), a new lexer-only source marks the word.
        /// </summary>
        [Fact]
        public void LexOnlySource_UncachedRules_NeverBuilds()
        {
            string word = "LEXONLYCMD" + System.Guid.NewGuid().ToString("N").Substring(0, 8).ToUpperInvariant();
            var text = Join(
                "#command " + word + " <x> => QOut(<x>)",
                "FUNCTION Start() AS VOID",
                "    " + word + " 1",
                "    RETURN",
                "");
            var values = new[] { "dialect:Core" };
            var counters = new TokenSeamCounters();
            var logged = new List<System.Exception>();
            var source = TreeTokenSource.LexOnly(text, SeamFixtures.DocumentPath, "Core", values, 3, counters, logged.Add);
            Assert.True(source.IsLexOnly);
            Assert.Equal(3, source.Version);
            Assert.False(source.HasUdcRules);
            Assert.False(source.IsUdcPending);
            Assert.Equal(XSharpLexer.ID, source.LineTokens(2, false).First(t => t.Text == word).Type);
            var lexed = source.LexText("    " + word + " 2", source.LineStart(2), 2);
            Assert.Equal(XSharpLexer.ID, lexed.First(t => t.Text == word).Type);
            Assert.Equal(0, counters.UdcBuild);
            Assert.Equal(0, counters.UdcFallback);
            Assert.Empty(logged);
            Assert.False(XSharp.Syntax.Ide.UdcDocumentRules.Of(source.View).IsBuilt);

            SeamFixtures.New(text, "Core", values);
            var cached = SeamFixtures.LexOnly(text, "Core", values);
            Assert.True(cached.HasUdcRules);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, cached.LineTokens(2, false).First(t => t.Text == word).Type);
        }
    }

    /// <summary>The tests of the process-wide bridge-lex counter run alone, so that no other test's
    /// TokenBridge.Lex lands between the reads.</summary>
    [CollectionDefinition(nameof(BridgeLexCounterCollection), DisableParallelization = true)]
    public class BridgeLexCounterCollection { }

    [Collection(nameof(BridgeLexCounterCollection))]
    public class BridgeLexCounterTests
    {
        [Fact]
        public void Lex_CountsBridgeLex()
        {
            var file = new XFile(@"C:\Test\Bridge.prg", null);
            const string text = "FUNCTION Start() AS VOID\r\n    RETURN\r\n";
            int before = TokenSeamCounters.BridgeLex;
            var tokens = TokenBridge.Lex(file, text);
            Assert.Equal(XSharpLexer.Eof, tokens[tokens.Count - 1].Type);
            Assert.Equal(1, TokenSeamCounters.BridgeLex - before);
            TokenBridge.Lex(file, text);
            Assert.Equal(2, TokenSeamCounters.BridgeLex - before);
        }

        private static readonly string[] VoValues = { "dialect:VO" };

        // a class, a method, a local, an interpolated string, comments, excluded code, an XML doc and a #define line
        private static readonly string Fixture = string.Join("\r\n",
            "#define MYVALUE 42",
            "",
            "/// <summary>The class.</summary>",
            "CLASS Foo",
            "    // a line comment",
            "    METHOD Bar(n AS INT) AS STRING",
            "        LOCAL s AS STRING   /* a block comment */",
            "        s := i\"value {n} and {MYVALUE}\"",
            "#ifdef NOT_DEFINED",
            "        s := \"excluded\"",
            "#endif",
            "",
            "        RETURN Bar(n - 1)",
            "END CLASS",
            "");

        /// <summary>
        /// Signature help's comma count (XSharpVsSignature.CalculateCommaPosition) with a brake
        /// set (Disable Entity Parsing or Disable Syntax Colorization, the new-parser option on) lexes the arguments with the new
        /// lexer's lexer-only view: no parse (a parse would throw here), no token bridge, no lexonly counted, never
        /// the old lex.
        /// No brake: the token bridge as before; the option off: the old lex, whatever the boxes say.
        /// </summary>
        [Fact]
        public void SignatureHelp_Brake_LexOnlyNoParse()
        {
            const string sigText = "(a, {1, 2}, b(c, d), ";
            bool oldOption = XSharp.Settings.XSettings.UseNewParser;
            bool oldEntity = XSharp.Settings.XSettings.DisableEntityParsing;
            bool oldHighlighting = XSharp.Settings.XEditorSettings.DisableSyntaxHighlighting;
            var file = NewFile(@"C:\Test\SignatureBrake.prg", out var project);
            try
            {
                XSharp.Settings.XSettings.UseNewParser = true;
                foreach (var boxes in new[] { (true, false), (false, true), (true, true) })
                {
                    XSharp.Settings.XSettings.DisableEntityParsing = boxes.Item1;
                    XSharp.Settings.XEditorSettings.DisableSyntaxHighlighting = boxes.Item2;
                    TreeTokenSource.ParseForTests = (text, options) => throw new System.InvalidOperationException("parsed under a brake");
                    int bridge = TokenSeamCounters.BridgeLex;
                    int lexOnly = TokenSeamCounters.LexOnly;
                    int count = XSharp.LanguageService.XSharpVsSignature.CalculateCommaPosition(sigText, sigText.Length - 1, file,
                        arguments => throw new System.InvalidOperationException("the old lex was called"));
                    Assert.Equal(3, count);
                    Assert.Equal(0, TokenSeamCounters.BridgeLex - bridge);
                    // The arguments are no version, lexonly is not counted
                    Assert.Equal(0, TokenSeamCounters.LexOnly - lexOnly);
                    TreeTokenSource.ParseForTests = null;
                }
                // no brake: the token bridge (a parse), as before
                XSharp.Settings.XSettings.DisableEntityParsing = false;
                XSharp.Settings.XEditorSettings.DisableSyntaxHighlighting = false;
                int bridgeBefore = TokenSeamCounters.BridgeLex;
                Assert.Equal(3, XSharp.LanguageService.XSharpVsSignature.CalculateCommaPosition(sigText, sigText.Length - 1, file,
                    arguments => throw new System.InvalidOperationException("the old lex was called")));
                Assert.Equal(1, TokenSeamCounters.BridgeLex - bridgeBefore);
                // the option off: the old lex, with a brake set too
                XSharp.Settings.XSettings.UseNewParser = false;
                XSharp.Settings.XSettings.DisableEntityParsing = true;
                int oldLexCalls = 0;
                bridgeBefore = TokenSeamCounters.BridgeLex;
                int lexOnlyBefore = TokenSeamCounters.LexOnly;
                Assert.Equal(3, XSharp.LanguageService.XSharpVsSignature.CalculateCommaPosition(sigText, sigText.Length - 1, file,
                    arguments => { oldLexCalls++; return SeamFixtures.LexWhole(arguments, VoValues); }));
                Assert.Equal(1, oldLexCalls);
                Assert.Equal(0, TokenSeamCounters.BridgeLex - bridgeBefore);
                Assert.Equal(0, TokenSeamCounters.LexOnly - lexOnlyBefore);
            }
            finally
            {
                TreeTokenSource.ParseForTests = null;
                XSharp.Settings.XSettings.UseNewParser = oldOption;
                XSharp.Settings.XSettings.DisableEntityParsing = oldEntity;
                XSharp.Settings.XEditorSettings.DisableSyntaxHighlighting = oldHighlighting;
                project.Close();
            }
        }

        /// <summary>A unique document path for the forced crash of one test.</summary>
        private static string CrashPath() => System.IO.Path.Combine(System.IO.Path.GetTempPath(), "xs-bridge-crash-" + System.Guid.NewGuid().ToString("N") + ".prg");

        /// <summary>
        /// Runs <paramref name="body"/> with the parse of <paramref name="path"/> crashing (TreeTokenSource.ParseForTests: the result
        /// XsIdeDocument.Parse gives after an exception, IdeFile.Crash set, no tree), every other path parsed as in production;
        /// with XSettings.UseNewParser set to <paramref name="useNewParser"/>. Both restored.
        /// </summary>
        private static void WithParseCrash(string path, bool useNewParser, System.Action body)
        {
            bool old = XSharp.Settings.XSettings.UseNewParser;
            XSharp.Settings.XSettings.UseNewParser = useNewParser;
            TreeTokenSource.ParseForTests = (text, options) => options.SourcePath == path
                ? Crashed(options)
                : XSharp.Syntax.Ide.XsIdeDocument.Parse(text, options).Current;
            try
            {
                body();
            }
            finally
            {
                TreeTokenSource.ParseForTests = null;
                XSharp.Settings.XSettings.UseNewParser = old;
            }
        }

        /// <summary>The result XsIdeDocument.Update returns after an exception (IdeFile.Crash set, no tree). Through reflection: the
        /// internal constructor names XsSyntaxTree (XSharp.CodeAnalysis), which this project does not reference.</summary>
        private static XSharp.Syntax.Ide.IdeParseResult Crashed(XSharp.Syntax.Ide.IdeParseOptions options)
        {
            var file = new XSharp.Syntax.Ide.IdeFile { Path = options.SourcePath, Dialect = options.Dialect, Crash = "forced crash" };
            var ctor = typeof(XSharp.Syntax.Ide.IdeParseResult).GetConstructors(System.Reflection.BindingFlags.Instance | System.Reflection.BindingFlags.NonPublic).Single();
            return (XSharp.Syntax.Ide.IdeParseResult)ctor.Invoke(new object[]
            {
                file, System.Array.Empty<string>(), System.Array.Empty<XSharp.Syntax.Ide.IdeComment>(), new XSharp.Syntax.Ide.IdeUpdateStats(), null, null,
            });
        }

        /// <summary>A file of a new project with the VO values (closed by the caller).</summary>
        private static XFile NewFile(string path, out XProject project)
        {
            project = new XProject(null, "", System.IO.Path.Combine(System.IO.Path.GetTempPath(), "BridgeCrash" + System.Guid.NewGuid().ToString("N") + ".xsproj"));
            project.ResetParseOptions(XParseOptions.FromVsValues(VoValues));
            return new XFile(path, project);
        }

        /// <summary>
        /// When the parse gives no token view (a crash), the bridge's whole-file list comes from the
        /// lexer-only source in place of an exception: the same list shape as the parse's (every line, the end of file token last,
        /// TokenIndex the index), here equal to the parse's list and the old lex; counted as lexonly per call, logged once per
        /// path; the crashed parse is handed out as before. Find All References' lex of the file (ReferenceDocumentSource.Lex)
        /// finds the identifiers.
        /// </summary>
        [Fact]
        public void WholeFile_ParseCrash_UsesLexOnly()
        {
            string path = CrashPath();
            WithParseCrash(path, true, () =>
            {
                var logged = new List<string>();
                int before = TokenSeamCounters.LexOnly;
                var tokens = TreeTokenSource.WholeFile(Fixture, path, "VO", VoValues, true, out var parse, logged.Add);
                Assert.Equal(1, TokenSeamCounters.LexOnly - before);
                var crashed = Assert.IsType<XSharp.Syntax.Ide.IdeParseResult>(parse);
                Assert.Equal("forced crash", crashed.File.Crash);
                Assert.Equal(new[] { "TokenBridge: the new parser failed for " + path + "; lexer-only tokens" }, logged);
                for (int i = 0; i < tokens.Count; i++)
                    Assert.Equal(i, tokens[i].TokenIndex);
                Assert.Equal(XSharpLexer.Eof, tokens[tokens.Count - 1].Type);
                SeamFixtures.AssertSameTokens(TreeTokenSource.WholeFile(Fixture, SeamFixtures.DocumentPath, "VO", VoValues), tokens, "parsed");
                SeamFixtures.AssertSameTokens(SeamFixtures.LexWhole(Fixture, VoValues), tokens, "old");

                // the second call of the path: counted again, not logged again
                TreeTokenSource.WholeFile(Fixture, path, "VO", VoValues, false, out _, logged.Add);
                Assert.Equal(2, TokenSeamCounters.LexOnly - before);
                Assert.Single(logged);

                // Find All References' lex of a crashing file: no exception, the identifiers are there
                var file = NewFile(path, out var project);
                try
                {
                    int bridge = TokenSeamCounters.BridgeLex;
                    var found = ReferenceDocumentSource.Lex(file, Fixture, out var farParse);
                    Assert.Equal(1, TokenSeamCounters.BridgeLex - bridge);
                    Assert.Equal(3, TokenSeamCounters.LexOnly - before);
                    Assert.NotNull(farParse);
                    Assert.Equal(2, found.Count(t => t.Text == "Bar"));
                }
                finally
                {
                    project.Close();
                }
            });
        }

        /// <summary>Signature help on a file whose parse crashes (XSharpVsSignature.CalculateCommaPosition, the
        /// token bridge branch): no exception, the comma count of the lexer-only tokens, counted as lexonly; never the old lex.</summary>
        [Fact]
        public void SignatureHelp_ParseCrash_NoThrow()
        {
            string path = CrashPath();
            WithParseCrash(path, true, () =>
            {
                var file = NewFile(path, out var project);
                try
                {
                    const string sigText = "(a, {1, 2}, b(c, d), ";
                    int before = TokenSeamCounters.LexOnly;
                    int count = XSharp.LanguageService.XSharpVsSignature.CalculateCommaPosition(sigText, sigText.Length - 1, file,
                        arguments => throw new System.InvalidOperationException("the old lex was called"));
                    Assert.Equal(3, count);
                    Assert.Equal(1, TokenSeamCounters.LexOnly - before);
                }
                finally
                {
                    project.Close();
                }
            });
        }

        /// <summary>
        /// Runs <paramref name="body"/> with the parse of <paramref name="path"/> crashing (<see cref="WithParseCrash"/>), the native
        /// lexer switched on and every native whole-file lex of this thread throwing (the lexer-only fallback meets the same
        /// native-lexer failure; there is no fallback to the old lexer).
        /// </summary>
        private static void WithNativeLexerFailure(string path, System.Action body)
        {
            bool old = XSharp.Settings.XSettings.UseNativeLexer;
            XSharp.Settings.XSettings.UseNativeLexer = true;
            try
            {
                WithParseCrash(path, true, () =>
                {
                    using (XSharp.Syntax.Ide.XsIdeDocument.NativeLexerFailureForTests())
                    {
                        body();
                    }
                });
            }
            finally
            {
                XSharp.Settings.XSettings.UseNativeLexer = old;
            }
        }

        /// <summary>No token on the default or preprocessor channel but the end of file token, which is last.</summary>
        private static void AssertNoCodeTokens(IList<IToken> tokens)
        {
            Assert.NotEmpty(tokens);
            Assert.Equal(XSharpLexer.Eof, tokens[tokens.Count - 1].Type);
            for (int i = 0; i < tokens.Count - 1; i++)
                Assert.True(tokens[i].Channel == XSharpLexer.Hidden, "token " + i + " " + tokens[i].Type + " '" + tokens[i].Text + "' on channel " + tokens[i].Channel);
        }

        /// <summary>
        /// The parse crashes and the lexer-only fallback meets a native-lexer failure too: the bridge's
        /// whole-file list (the classifier's XDocument tokens, Find All References) has no code tokens, only the end of file token
        /// (and the text as whitespace and line breaks); no exception, no old lex.
        /// </summary>
        [Fact]
        public void WholeFile_ParseCrash_NativeLexerFailure_NoTokens()
        {
            string path = CrashPath();
            WithNativeLexerFailure(path, () =>
            {
                var tokens = TreeTokenSource.WholeFile(Fixture, path, "VO", VoValues, true, out var parse, null);
                AssertNoCodeTokens(tokens);
                Assert.Equal("forced crash", Assert.IsType<XSharp.Syntax.Ide.IdeParseResult>(parse).File.Crash);

                // Find All References' lex of the file: no exception, nothing found
                var file = NewFile(path, out var project);
                try
                {
                    var found = ReferenceDocumentSource.Lex(file, Fixture, out _);
                    Assert.DoesNotContain(found, t => t.Text == "Bar");
                }
                finally
                {
                    project.Close();
                }
            });
        }

        /// <summary>Signature help with a crashed parse and a native-lexer failure: no exception, no comma.</summary>
        [Fact]
        public void SignatureHelp_ParseCrash_NativeLexerFailure_NoThrow()
        {
            string path = CrashPath();
            WithNativeLexerFailure(path, () =>
            {
                var file = NewFile(path, out var project);
                try
                {
                    const string sigText = "(a, {1, 2}, b(c, d), ";
                    int count = XSharp.LanguageService.XSharpVsSignature.CalculateCommaPosition(sigText, sigText.Length - 1, file,
                        arguments => throw new System.InvalidOperationException("the old lex was called"));
                    Assert.Equal(0, count);
                }
                finally
                {
                    project.Close();
                }
            });
        }

        /// <summary>
        /// The classifier's lexer-only source of a version (NewPathSources.LexOnlyVersion, which
        /// XSharpClassifier.SwitchToLexOnly and InstallLexOnlySource install) on a native-lexer failure: a source without code
        /// tokens, no exception.
        /// </summary>
        [Fact]
        public void LexOnlyVersion_NativeLexerFailure_NoTokens()
        {
            string path = CrashPath();
            WithNativeLexerFailure(path, () =>
            {
                var source = XSharp.LanguageService.NewPathSources.LexOnlyVersion(Fixture, path, "VO", VoValues, 1, null, null);
                AssertNoCodeTokens(((TreeTokenSource)source).WholeFileTokens());
            });
        }
    }
}
