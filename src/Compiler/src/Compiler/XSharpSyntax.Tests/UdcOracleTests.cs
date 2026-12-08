//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;
using System.Threading;
using LanguageService.CodeAnalysis.Text;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The UDC oracle of the IDE parser over the document's rule set (XsUdcOracle): the prefilter
    /// (PPRuleDictionary.HasKeyFor), the answer for a statement, the match cache shared with the colors, the directive shift of the
    /// incremental parse, the failure latch of XsUdcRuleSets and the cached-only resolve. The fault-hook tests share the
    /// non-parallel <see cref="UdcFaultHookCollection"/>.
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class UdcOracleTests : IDisposable
    {
        private readonly string _dir = Path.Combine(Path.GetTempPath(), "xs-udc-oracle-" + Guid.NewGuid().ToString("N"));

        public UdcOracleTests()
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

        private string PathOf(string name) => Path.Combine(_dir, name);

        private static string Lines(params string[] lines) => string.Concat(lines.Select(l => l + "\r\n"));

        private static IdeParseResult Parse(string text, string path, string dialect = "VO", params string[] values)
        {
            var options = new IdeParseOptions
            {
                Dialect = dialect,
                VsValues = new[] { "dialect:" + dialect }.Concat(values).ToArray(),
                SourcePath = path,
                Blocks = true,
            };
            var result = XsIdeDocument.Parse(text, options).Current;
            Assert.Null(result.File.Crash);
            Assert.NotNull(result.DirectiveStarts);
            return result;
        }

        /// <summary>
        /// A tree whose rule set the parse did not build: an Ide parse builds the rule set itself, so the tests of a
        /// first build parse taking cached rule sets only. The path must be one of its own.
        /// </summary>
        private static XsSyntaxTree PendingTree(string text, string path, string dialect = "VO")
        {
            var options = XsIdeDocument.MapOptions(new IdeParseOptions { Dialect = dialect, VsValues = new[] { "dialect:" + dialect }, SourcePath = path });
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), options, XsParseMode.Ide, path, skipBodies: false, XsUdcRulesMode.CachedOnly);
            Assert.True(tree.UdcRulesPending);
            return tree;
        }

        private static XsUdcRulesState Resolve(IdeParseResult result, XsUdcRulesMode mode = XsUdcRulesMode.Build)
        {
            var tree = result.Tokens.Tree;
            return XsUdcOracle.Resolve(tree.Text, tree.Options, tree.FilePath, result.DirectiveStarts, mode);
        }

        /// <summary>The built oracle of <paramref name="text"/> at a new path in the test folder.</summary>
        private XsUdcOracle Oracle(string text, string dialect = "VO", params string[] values)
            => OracleAt(text, PathOf("doc" + Guid.NewGuid().ToString("N") + ".prg"), dialect, values);

        /// <summary>The built oracle of <paramref name="text"/> at <paramref name="path"/>.</summary>
        private static XsUdcOracle OracleAt(string text, string path, string dialect = "VO", params string[] values)
        {
            var state = Resolve(Parse(text, path, dialect, values));
            Assert.Null(state.Failure);
            Assert.NotNull(state.Oracle);
            return state.Oracle!;
        }

        /// <summary>The answer for the statement that is the 0 based <paramref name="line"/>, from its first non-blank character to its end.</summary>
        private static XsUdcAnswer AskLine(XsUdcOracle oracle, string text, int line)
        {
            var span = SourceText.From(text).Lines[line];
            int first = span.Start;
            while (first < span.End && (text[first] == ' ' || text[first] == '\t'))
            {
                first++;
            }
            return oracle.Ask(first, span.End, span.Start);
        }

        [Fact]
        public void HasKeyFor_PreprocessorKeyLookup()
        {
            var text = Lines("#command FROBNICATE <x> => ? <x>", "#xcommand LONGWORD <x> => ? <x>", "FROBX 1");
            var oracle = Oracle(text);
            var commands = oracle.RuleSet.Commands;

            Assert.True(commands.HasKeyFor("FROB"));
            Assert.True(commands.HasKeyFor("frobnicate"));
            Assert.True(commands.HasKeyFor("FROBX"));
            Assert.False(commands.HasKeyFor("FRO"));
            Assert.True(commands.HasKeyFor("LONGWORD"));
            Assert.False(commands.HasKeyFor("LONG"));
            Assert.False(commands.HasKeyFor(""));
            Assert.True(oracle.MayClaim("FROBX"));
            Assert.True(oracle.IsCommandWord("frob"));
            Assert.False(oracle.RuleSet.MayStartTranslate("FROB"));
            // FROBX passes the key lookup only: the rule does not match it
            var answer = AskLine(oracle, text, 2);
            Assert.False(answer.Claimed);
            Assert.False(answer.AnyMatch);
            Assert.Equal(-1, answer.FirstMarkStart);
        }

        /// <summary>
        /// The standard header's ASSERT command (FoxProCmd.xh, FoxPro dialect: the VO header has no ASSERT rule) claims a statement
        /// that also parses as an expression statement; without the standard header nothing matches.
        /// </summary>
        [Fact]
        public void Ask_HeaderAssert_Claimed()
        {
            var text = Lines("FUNCTION F(x)", "Assert(x > 0)", "RETURN x");

            var with = AskLine(Oracle(text, "FoxPro"), text, 1);
            var without = AskLine(Oracle(text, "FoxPro", "nostddefs+"), text, 1);

            Assert.True(with.Claimed);
            Assert.True(with.AnyMatch);
            Assert.False(with.StartsText);
            Assert.Equal(text.IndexOf("Assert", StringComparison.Ordinal), with.FirstMarkStart);
            Assert.False(without.Claimed);
            Assert.False(without.AnyMatch);
        }

        [Fact]
        public void Ask_TranslateOnly_AnyMatchNotClaimed()
        {
            var text = Lines("#xtranslate NOW() => DateTime.Now", "x := NOW()");

            var answer = AskLine(Oracle(text), text, 1);

            Assert.False(answer.Claimed);
            Assert.True(answer.AnyMatch);
            Assert.Equal(text.IndexOf("NOW()", text.IndexOf("x :=", StringComparison.Ordinal), StringComparison.Ordinal), answer.FirstMarkStart);
        }

        [Fact]
        public void Ask_ByOrdinal_AboveAndBelow()
        {
            var text = Lines("FOO 1", "#command FOO <x> => ? <x>", "FOO 1");
            var oracle = Oracle(text);

            Assert.False(AskLine(oracle, text, 0).Claimed);
            var below = AskLine(oracle, text, 2);
            Assert.True(below.Claimed);
            Assert.Equal(SourceText.From(text).Lines[2].Start, below.FirstMarkStart);
        }

        [Fact]
        public void Ask_TextRule_StartsText()
        {
            var text = Lines("FUNCTION F()", "LOCAL cVar", "TEXT TO cVar", "some text", "ENDTEXT", "RETURN cVar");
            var oracle = Oracle(text);

            var answer = AskLine(oracle, text, 2);

            Assert.True(answer.Claimed);
            Assert.True(answer.StartsText);
            Assert.True(oracle.IsTextWord("TEXT"));
            Assert.True(oracle.IsTextWord("text"));
            Assert.False(oracle.IsTextWord("USE"));
            Assert.True(oracle.IsCommandWord("USE"));
        }

        [Fact]
        public void Ask_SharesCacheWithColors()
        {
            var text = Lines("#command FOO <x> => ? <x>", "FOO 1", "FOO 2");
            // A parse that does not build (and so does not ask), so only the colors fill the match cache first
            var path = PathOf("shared.prg");
            var tree = PendingTree(text, path);
            var rules = UdcDocumentRules.Of(new IdeTokenView(tree));
            rules.EnsureBuilt();
            var source = SourceText.From(text);
            var line = source.Lines[1];
            Assert.NotEmpty(rules.Match(source.ToString(line.Span), line.Start, 1));
            var oracle = XsUdcOracle.Resolve(tree.Text, tree.Options, path, tree.DirectiveStarts, XsUdcRulesMode.Build).Oracle!;
            Assert.Same(rules.RuleSet, oracle.RuleSet);

            Assert.True(AskLine(oracle, text, 1).Claimed);
            Assert.Equal(1, oracle.Asked);
            Assert.Equal(0, oracle.MatcherRuns);
            // a statement the colors did not match runs the matcher once, then hits the cache
            Assert.True(AskLine(oracle, text, 2).Claimed);
            Assert.True(AskLine(oracle, text, 2).Claimed);
            Assert.Equal(3, oracle.Asked);
            Assert.Equal(1, oracle.MatcherRuns);
        }

        /// <summary>
        /// The keys of the rule set an Ide parse takes: the standard header (dbcmd.xh, set.xh), an
        /// include and the file's own directive lines, a rule in an excluded #ifdef branch not; #command abbreviations of four
        /// characters, #xcommand only in full; NoStdDef leaves the header out; a Compiler mode tree has no rule set.
        /// </summary>
        [Fact]
        public void HeaderIncludeAndFileKeys_AsThePreprocessor()
        {
            File.WriteAllText(PathOf("words.xh"), "// an include\r\n#command INCLUDEDWORD <x> => QOut(<x>)\r\n#xcommand XWORDLONG <x> => QOut(<x>) ;\r\n   // continued\r\n");
            var text = Lines(
                "#include \"words.xh\"",
                "#command GETSTATE <t> <s> => RETURN RuntimeState.GetValue<<t>>(<s>)",
                "#xtranslate WITH <expr> {<v1>[, <vN>]} => {<expr>:<v1> [, <expr>:<vN>]}",
                "#ifdef NOT_DEFINED",
                "#command EXCLUDEDWORD <x> => QOut(<x>)",
                "#endif",
                "FUNCTION Start() AS VOID",
                "RETURN");
            var path = PathOf("main.prg");
            File.WriteAllText(path, text);
            var oracle = OracleAt(text, path);

            // the standard header
            Assert.True(oracle.IsCommandWord("SET"));
            Assert.True(oracle.IsCommandWord("set"));
            Assert.True(oracle.IsCommandWord("COPY"));
            Assert.True(oracle.IsCommandWord("COUNT"));
            Assert.True(oracle.IsTextWord("TEXT"));
            Assert.False(oracle.IsTextWord("SET"));
            Assert.True(oracle.IsCommandWord("END"));        // #xcommand END <kw:...> <*any*> => END <kw>
            // #command DELETE (dbcmd.xh): an abbreviation of at least four characters
            Assert.True(oracle.IsCommandWord("DELE"));
            Assert.True(oracle.IsCommandWord("delet"));
            Assert.True(oracle.IsCommandWord("DELETE"));
            Assert.False(oracle.IsCommandWord("DEL"));
            // the rule's word (XsUdcRuleSet.IsCommandWord): never a longer word, never fewer than four characters
            Assert.True(oracle.RuleSet.IsCommandWord("DELE"));
            Assert.True(oracle.RuleSet.IsCommandWord("delet"));
            Assert.False(oracle.RuleSet.IsCommandWord("DELETED"));
            Assert.False(oracle.RuleSet.IsCommandWord("DEL"));
            // the file's own rules: a #command and an #xtranslate; a rule in an excluded #ifdef branch does not count
            Assert.True(oracle.IsCommandWord("GETSTATE"));
            Assert.True(oracle.IsCommandWord("GETS"));
            // by the ordinal: the #command GETSTATE is the second directive line, the #include the first
            Assert.False(oracle.RuleSet.IsCommandWord("GETSTATE", 1));
            Assert.True(oracle.RuleSet.IsCommandWord("GETSTATE", 2));
            Assert.True(oracle.RuleSet.IsCommandWord("INCLUDEDWORD", 1));
            Assert.False(oracle.RuleSet.IsCommandWord("INCLUDEDWORD", 0));
            Assert.True(oracle.RuleSet.IsCommandWord("SET", 0));
            Assert.True(oracle.RuleSet.IsTextWord("TEXT", 0));
            // TEXT is an #xcommand word, a longer word is none
            Assert.False(oracle.IsTextWord("TextMode"));
            Assert.False(oracle.IsTextWord("TEXT2"));
            Assert.True(oracle.RuleSet.MayStartCommand("TextMode"));
            Assert.True(oracle.RuleSet.MayStartTranslate("WITH"));
            Assert.False(oracle.IsCommandWord("WITH"));
            Assert.False(oracle.IsCommandWord("EXCLUDEDWORD"));
            // the include: #command abbreviations, #xcommand only in full (a continued directive line)
            Assert.True(oracle.IsCommandWord("INCLUDEDWORD"));
            Assert.True(oracle.IsCommandWord("INCL"));
            Assert.True(oracle.IsCommandWord("XWORDLONG"));
            Assert.False(oracle.IsCommandWord("XWOR"));
            Assert.False(oracle.IsCommandWord("FOOBAR"));

            // NoStdDef: nothing from the standard header, the file's and its include's keys stay
            var noStd = OracleAt(text, path, "VO", "nostddefs+");
            Assert.False(noStd.IsCommandWord("SET"));
            Assert.False(noStd.IsTextWord("TEXT"));
            Assert.False(noStd.IsCommandWord("END"));
            Assert.True(noStd.IsCommandWord("GETSTATE"));
            Assert.True(noStd.IsCommandWord("INCLUDEDWORD"));

            // Compiler mode has no rule set (its input is preprocessed)
            var compiler = XsSyntaxTree.ParseText(SourceText.From(text), TestParser.VO, XsParseMode.Compiler, path);
            Assert.Null(compiler.UdcRuleSet);
            Assert.Null(compiler.UdcOracle);
        }

        /// <summary>
        /// The keys of the directive forms: #ycommand case-sensitive (its word; the key lookup ignores
        /// case), #command and #translate abbreviated, a restricted first marker gives each of its words, and a
        /// #text result on the continuation line makes TEXT a text key.
        /// </summary>
        [Fact]
        public void DirectiveForms_Keys()
        {
            var text = Lines(
                "#command  SETWORD DATE [TO] <x:AMERICAN,MDY> => SetDateCountry(1)",
                "#ycommand CaseWord <x> => QOut(<x>)",
                "#translate TRANSWORD(<x>) => (<x>)",
                "#command <x:ALPHA,BETAWORD> <y> => QOut(<y>)",
                "#command [<opt>] OPTWORD => QOut()",
                "#xcommand  MYTEXT INTO <v> ;",
                "      =>  #text := <v>",
                "#define NOTARULE 1",
                "// #command COMMENTED <x> => QOut(<x>)",
                "FUNCTION Start() AS VOID",
                "RETURN");
            var oracle = OracleAt(text, PathOf("forms.prg"), "VO", "nostddefs+");

            Assert.True(oracle.IsCommandWord("SETWORD"));
            Assert.True(oracle.IsCommandWord("CaseWord"));
            // #ycommand: the key lookup (the prefilter) ignores case, the rule's word is case-sensitive
            Assert.True(oracle.RuleSet.MayStartCommand("CASEWORD"));
            Assert.False(oracle.IsCommandWord("CASEWORD"));
            Assert.True(oracle.RuleSet.IsCommandWord("CaseWord"));
            Assert.False(oracle.RuleSet.IsCommandWord("CASEWORD"));
            // #command abbreviations: at least four characters, never a longer word (the key lookup passes the longer one)
            Assert.True(oracle.RuleSet.IsCommandWord("SETW"));
            Assert.True(oracle.RuleSet.IsCommandWord("setwor"));
            Assert.False(oracle.RuleSet.IsCommandWord("SET"));
            Assert.True(oracle.RuleSet.MayStartCommand("SETWORDX"));
            Assert.False(oracle.IsCommandWord("SETWORDX"));
            Assert.False(oracle.RuleSet.IsCommandWord("SETWORDX"));
            Assert.True(oracle.RuleSet.IsTranslateWord("TRANSW"));
            Assert.False(oracle.RuleSet.IsTranslateWord("TRANSWORDX"));
            Assert.True(oracle.RuleSet.MayStartTranslate("TRANSWORD"));
            Assert.True(oracle.RuleSet.MayStartTranslate("TRANSW"));
            Assert.False(oracle.IsCommandWord("TRANSWORD"));
            Assert.True(oracle.IsCommandWord("ALPHA"));
            Assert.True(oracle.IsCommandWord("BETAWORD"));
            Assert.False(oracle.RuleSet.IsCommandWord("OPTWORD"));  // an optional first clause gives no word
            Assert.True(oracle.IsTextWord("MYTEXT"));
            Assert.False(oracle.IsTextWord("SETWORD"));
            // A text word is the rule's word too (#xcommand: no abbreviation, never a longer word)
            Assert.False(oracle.IsTextWord("MYTE"));
            Assert.False(oracle.IsTextWord("MYTEXTX"));
            // a restricted first marker: each word, a #command abbreviation of it, never a longer word
            Assert.True(oracle.IsCommandWord("ALPH"));
            Assert.True(oracle.IsCommandWord("betaw"));
            Assert.False(oracle.IsCommandWord("BETAWORDX"));
            Assert.False(oracle.IsCommandWord("ALPHAX"));
            Assert.False(oracle.IsCommandWord("NOTARULE"));
            Assert.False(oracle.IsCommandWord("COMMENTED"));
        }

        /// <summary>
        /// In VO (Harbour, FoxPro) the compiler's lexer takes a directive name abbreviated to four letters or more
        /// (<c>#comm</c> for <c>#command</c>, XSharpLexer's four-letter table), and the preprocessor types the rule a #command; the rule
        /// set must take it too (like the compiler), so the statement is claimed.
        /// </summary>
        [Fact]
        public void AbbreviatedDirectiveName_Vo_RuleTaken()
        {
            var text = Lines("#comm ABBREVIATED <x> => QOut(<x>)", "FUNCTION F()", "ABBREVIATED 1", "RETURN NIL");
            // the lexer's preprocessor keywords are per dialect (they were one table per process, the first lexer's dialect)
            int TypeOfComm(string dialect)
            {
                var options = XsIdeDocument.MapOptions(new IdeParseOptions { Dialect = dialect, VsValues = new[] { "dialect:" + dialect } });
                var tokens = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.Create("#comm X\r\n", "", options).GetTokenStream();
                tokens.Fill();
                return tokens.Get(0).Type;
            }
            Assert.NotEqual(LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.PP_COMMAND, TypeOfComm("Core"));
            Assert.Equal(LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.PP_COMMAND, TypeOfComm("VO"));
            Assert.NotEqual(LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.PP_COMMAND, TypeOfComm("Core"));
            var oracle = OracleAt(text, PathOf("comm.prg"), "VO", "nostddefs+");

            Assert.True(oracle.IsCommandWord("ABBREVIATED"));
            Assert.True(oracle.RuleSet.IsCommandWord("ABBR"));
            var answer = AskLine(oracle, text, 2);
            Assert.True(answer.Claimed);
            Assert.Equal(text.IndexOf("ABBREVIATED 1", StringComparison.Ordinal), answer.FirstMarkStart);
        }

        /// <summary>
        /// On the rule's word (XsUdcRuleSet.IsCommandWord): a #command
        /// word answers case-insensitively by an abbreviation of at least four characters, never by a longer word; a word of exactly
        /// four characters only by itself; a first letter outside ASCII is folded as the preprocessor folds it.
        /// </summary>
        [Theory]
        [InlineData("REPL", true)]
        [InlineData("repl", true)]
        [InlineData("Replace", true)]
        [InlineData("REPLACEX", false)]
        [InlineData("REP", false)]
        [InlineData("SKIP", true)]
        [InlineData("Skip", true)]
        [InlineData("SKIPX", false)]
        [InlineData("äNDE", true)]
        [InlineData("ÄNDERUNGEN", false)]
        public void Abbreviated_RuleWord_AsThePreprocessor(string word, bool expected)
        {
            var text = Lines("#command REPLACE <x> => QOut(<x>)", "#command SKIP <x> => QOut(<x>)", "#command ÄNDERUNG <x> => QOut(<x>)",
                "FUNCTION F()", "RETURN NIL");
            var set = OracleAt(text, PathOf("abbr" + Guid.NewGuid().ToString("N") + ".prg"), "VO", "nostddefs+").RuleSet;

            Assert.Equal(expected, set.IsCommandWord(word));
            Assert.False(set.IsTranslateWord(word));
        }

        /// <summary>
        /// A failed header build makes the runner's standard-header word checks lenient (false), it never
        /// throws into the consumer (CauseAttributor Q73 / Q80 / Q100).
        /// </summary>
        [Fact]
        public void StandardHeaderWords_HeaderBuildFails_FalseNotThrown()
        {
            XsIdeAdapter.ClearStandardHeaderRulesForTests();
            XsUdcRuleSets.Clear();
            XsUdcRuleSets.BuildFaultForTests = (layer, p) => layer == "header" ? new InvalidOperationException("header fault") : null;
            try
            {
                Assert.False(XsIdeAdapter.IsStandardHeaderCommandWord("SET", "VO"));
                Assert.False(XsIdeAdapter.IsStandardHeaderTranslateWord("__DBF", "VO"));
            }
            finally
            {
                XsUdcRuleSets.BuildFaultForTests = null;
                XsUdcRuleSets.Clear();
                XsIdeAdapter.ClearStandardHeaderRulesForTests();
            }
            // the failure is not cached: once the header builds, the words are back
            Assert.True(XsIdeAdapter.IsStandardHeaderCommandWord("SET", "VO"));
            Assert.True(XsIdeAdapter.IsStandardHeaderTranslateWord("__DBF", "VO"));
        }

        /// <summary>
        /// The standard header's #translate keys as the runner's Q80 rule asks for them
        /// (XsIdeAdapter.IsStandardHeaderTranslateWord, the header layer's XsUdcRuleSet.IsTranslateWord): __DBF of #translate
        /// __DBFIELDS__ (dbcmd.xh); a longer word with the same first four characters (__DBFX) is none.
        /// </summary>
        [Theory]
        [InlineData("__DBF", true)]
        [InlineData("__dbf", true)]
        [InlineData("__DB", true)]
        [InlineData("__DBFIELDS__", true)]
        [InlineData("__DBFX", false)]
        [InlineData("__ABC", false)]
        [InlineData("_DBF", false)]
        [InlineData("SET", false)]
        [InlineData("", false)]
        public void StandardHeader_TranslateWords(string word, bool expected)
        {
            Assert.Equal(expected, XsIdeAdapter.IsStandardHeaderTranslateWord(word, "VO"));
            Assert.Equal(expected, XsIdeAdapter.IsStandardHeaderTranslateWord(word, "Core"));
        }

        /// <summary>
        /// Every command line of the CommandHeavy micro-benchmark is a UDC statement the
        /// standard header claims (an Ide mode parse), so the benchmark measures the oracle.
        /// </summary>
        [Fact]
        public void CommandHeavyText_EveryLineIsAUdcStatement()
        {
            var src = XSharp.Syntax.Bench.MicroBenchmarks.CommandHeavyText(2000);
            var tree = XsSyntaxTree.ParseText(SourceText.From(src), XSharp.Syntax.Bench.BenchCorpus.VoOptions, XsParseMode.Ide);
            var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements;
            Assert.Equal(2000, body.Count(s => s.Kind() == XsSyntaxKind.UdcStatement));
            Assert.Equal(2001, body.Count);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void StatementText_BlanksBeforeBlankEnd_KeepsLineBreaks()
        {
            var text = SourceText.From("x */ FOO 1 ;\r\n  2\r\nnext");

            Assert.Equal("x */ FOO 1 ;\r\n  2", XsUdcOracle.StatementText(text, 0, 1, 0));
            Assert.Equal("     FOO 1 ;\r\n  2", XsUdcOracle.StatementText(text, 0, 1, 4));
            // a blank end behind the last line's end blanks through it, line breaks kept
            Assert.Equal("            \r\n   ", XsUdcOracle.StatementText(text, 0, 1, 100));
        }

        [Fact]
        public void Shift_StartsAroundChange()
        {
            int[] starts = { 10, 50, 90 };

            Assert.Null(XsUdcDirectives.Shift(starts, new TextChangeRange(TextSpan.FromBounds(40, 60), 5)));
            Assert.Equal(new[] { 10, 50, 93 }, XsUdcDirectives.Shift(starts, new TextChangeRange(new TextSpan(60, 0), 3)));
            Assert.Same(starts, XsUdcDirectives.Shift(starts, new TextChangeRange(new TextSpan(95, 2), 0)));
            // a change that ends at a start (a joined line) or begins at one: a full parse
            Assert.Null(XsUdcDirectives.Shift(starts, new TextChangeRange(TextSpan.FromBounds(48, 50), 0)));
            Assert.Null(XsUdcDirectives.Shift(starts, new TextChangeRange(new TextSpan(90, 0), 1)));
        }

        [Fact]
        public void GetOrBuild_FailedKey_LatchedNoSecondBuild()
        {
            var path = PathOf("latched.prg");
            var text = Lines("#command FOO <x> => ? <x>", "FOO 1");
            var tree = PendingTree(text, path);     // The parse does not build the file layer first
            var directives = XsUdcDirectives.Of(tree.Text, tree.DirectiveStarts);
            var boom = new InvalidOperationException("file layer fault");
            int calls = 0;
            XsUdcRuleSets.BuildFaultForTests = (layer, p) =>
            {
                if (layer != "file" || !string.Equals(p, path, StringComparison.OrdinalIgnoreCase))
                {
                    return null;
                }
                return Interlocked.Increment(ref calls) == 1 ? boom : null;
            };

            var first = Assert.Throws<InvalidOperationException>(() => XsUdcRuleSets.GetOrBuild(tree.Options, path, directives, out _, out _));
            var second = Assert.Throws<InvalidOperationException>(() => XsUdcRuleSets.GetOrBuild(tree.Options, path, directives, out _, out _));
            var state = XsUdcOracle.Resolve(tree.Text, tree.Options, path, tree.DirectiveStarts, XsUdcRulesMode.Build);

            Assert.Same(boom, first);
            Assert.Same(boom, second);
            Assert.Same(boom, state.Failure);
            Assert.Null(state.Set);
            Assert.Null(state.Oracle);
            Assert.False(state.Pending);
            Assert.Equal(1, Volatile.Read(ref calls));

            XsUdcRuleSets.Clear();
            var set = XsUdcRuleSets.GetOrBuild(tree.Options, path, directives, out bool built, out _);

            Assert.NotNull(set);
            Assert.True(built);
            Assert.Equal(2, Volatile.Read(ref calls));
        }

        /// <summary>
        /// A latched failure holds for <see cref="XsUdcRuleSets.CheckIntervalMs"/>, then the next request builds again (a fixed
        /// include is picked up without <see cref="XsUdcRuleSets.Clear"/>); while the build keeps failing it is latched again.
        /// </summary>
        [Fact]
        public void GetOrBuild_LatchedFailure_ExpiresAfterCheckInterval()
        {
            var path = PathOf("expires.prg");
            var text = Lines("#command BAR <x> => ? <x>", "BAR 1");
            var tree = PendingTree(text, path);
            var directives = XsUdcDirectives.Of(tree.Text, tree.DirectiveStarts);
            long now = 1_000_000;
            XsUdcRuleSets.ClockForTests = () => now;
            int calls = 0;
            bool fail = true;
            XsUdcRuleSets.BuildFaultForTests = (layer, p) =>
            {
                if (layer != "file" || !string.Equals(p, path, StringComparison.OrdinalIgnoreCase))
                {
                    return null;
                }
                Interlocked.Increment(ref calls);
                return fail ? new InvalidOperationException("include broken") : null;
            };

            Assert.Throws<InvalidOperationException>(() => XsUdcRuleSets.GetOrBuild(tree.Options, path, directives, out _, out _));
            now += XsUdcRuleSets.CheckIntervalMs - 1;
            Assert.Throws<InvalidOperationException>(() => XsUdcRuleSets.GetOrBuild(tree.Options, path, directives, out _, out _));
            Assert.Equal(1, Volatile.Read(ref calls));

            now += 1;   // the interval is over: built again, still failing, latched again
            Assert.Throws<InvalidOperationException>(() => XsUdcRuleSets.GetOrBuild(tree.Options, path, directives, out _, out _));
            Assert.Equal(2, Volatile.Read(ref calls));

            fail = false;   // the include is fixed
            now += XsUdcRuleSets.CheckIntervalMs;
            var set = XsUdcRuleSets.GetOrBuild(tree.Options, path, directives, out bool built, out _);

            Assert.NotNull(set);
            Assert.True(built);
            Assert.Equal(3, Volatile.Read(ref calls));
        }

        [Fact]
        public void Resolve_CachedOnly_Miss_Pending()
        {
            var path = PathOf("pending.prg");
            var text = Lines("#define PENDING_" + Guid.NewGuid().ToString("N") + " 1", "FOO 1");
            var tree = PendingTree(text, path);     // The parse does not build the file layer first

            var miss = XsUdcOracle.Resolve(tree.Text, tree.Options, path, tree.DirectiveStarts, XsUdcRulesMode.CachedOnly);

            Assert.True(miss.Pending);
            Assert.Null(miss.Set);
            Assert.Null(miss.Oracle);
            Assert.Null(miss.Failure);

            var set = XsUdcRuleSets.GetOrBuild(tree.Options, path, XsUdcDirectives.Of(tree.Text, tree.DirectiveStarts), out _, out _);
            var hit = XsUdcOracle.Resolve(tree.Text, tree.Options, path, tree.DirectiveStarts, XsUdcRulesMode.CachedOnly);

            Assert.False(hit.Pending);
            Assert.Same(set, hit.Set);
            Assert.Same(set, hit.Oracle!.RuleSet);
        }
    }
}
