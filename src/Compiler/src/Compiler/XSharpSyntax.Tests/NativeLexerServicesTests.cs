//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;
using XSharpPreprocessor = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The preprocessor runs of the new path get the native lexer services
    /// (<see cref="XsNativeLexerServices"/>): include files are lexed natively, token for token as <c>XSharpLexer</c> lexes them (a
    /// broken directive line of an include neutralized), the rules a <c>#command</c> of an include gives are those of today's path, and
    /// a native walk constructs no <c>XSharpLexer</c> at all (<see cref="XsAntlrLexCounters.Total"/>). In
    /// <see cref="HeaderCacheCollection"/>: the counters and the include caches are process-wide.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public class NativeLexerServicesTests : IDisposable
    {
        private static readonly string[] s_dialects = { "Core", "VO", "Vulcan", "Harbour", "XPP", "FoxPro" };

        private readonly string _dir = Path.Combine(Path.GetTempPath(), "xs-native-services-" + Guid.NewGuid().ToString("N"));

        public NativeLexerServicesTests()
        {
            Directory.CreateDirectory(_dir);
        }

        public void Dispose()
        {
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

        private static XSharpParseOptions Options(string dialect, bool noStdDef = false) => LexParity.OptionsFor(dialect, null, noStdDef);

        private static XSharpParseOptions MapValues(params string[] values) => XsIdeDocument.MapOptions(new IdeParseOptions { VsValues = values });

        /// <summary>The include texts of the comparison: every fixture include and the standard headers of every dialect.</summary>
        public static IEnumerable<object[]> IncludeTexts()
        {
            foreach (var file in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.vh").OrderBy(f => f, StringComparer.Ordinal))
            {
                yield return new object[] { Path.GetFileName(file) };
            }
            yield return new object[] { "header" };
        }

        private static IEnumerable<(string Name, string Text)> TextsOf(string name)
        {
            if (name != "header")
            {
                var path = Path.Combine(IdeGoldenTests.FixtureDir, name);
                yield return (path, File.ReadAllText(path));
                yield break;
            }
            var seen = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            foreach (var dialect in s_dialects)
            {
                var header = XsUdcRuleSets.BuildHeader(Options(dialect), Path.Combine(Path.GetTempPath(), "x.prg"), XsLexerKind.Antlr);
                foreach (var include in header.Includes)
                {
                    if (!seen.Add(include.Path))
                    {
                        continue;
                    }
                    var text = Path.IsPathRooted(include.Path) ? File.ReadAllText(include.Path)
                        : XSharpPreprocessor.GetEmbeddedHeader(Path.GetFileNameWithoutExtension(include.Path).ToLowerInvariant());
                    if (text != null)
                    {
                        yield return (include.Path, text);
                    }
                }
            }
        }

        /// <summary>Today's include lex (the preprocessor's own <c>LexInclude</c>): the lexer with the token factory over a named input.</summary>
        private static (IList<IToken> Tokens, bool MustBeProcessed, IList<ParseErrorData> Errors) LexerInclude(string text, string name, XSharpParseOptions options)
        {
            var stream = new AntlrInputStream(text) { name = name };
            var lexer = new XSharpLexer(stream) { TokenFactory = XSharpTokenFactory.Instance, Options = options };
            var tokens = new CommonTokenStream(lexer);
            tokens.Fill();
            return (tokens.GetTokens(), lexer.MustBeProcessed, lexer.LexErrors);
        }

        private static XsNativeLexerServices Services(XSharpParseOptions options, string fileName = "a.prg")
            => new XsNativeLexerServices(XsAntlrTokens.Produce("", fileName, options), options, null);

        private static string Describe(ParseErrorData e)
            => e.Code + "@" + ((e.Node as XTerminalNodeImpl)?.Symbol is IToken t ? t.StartIndex + ":" + t.Text : "?");

        /// <summary>
        /// <c>LexInclude</c> of the native services equals today's include lex over every fixture include and standard header, in every
        /// dialect: every token field (<see cref="TokenParity"/>), <c>MustBeProcessed</c> and the lexer errors. The one deliberate
        /// difference: a broken directive line keeps its tokens, but its directive token is retyped as <c>#error</c>.
        /// </summary>
        [Theory]
        [MemberData(nameof(IncludeTexts))]
        public void Services_IncludeTokens_SameAsLexer(string name)
        {
            int compared = 0;
            foreach (var (fileName, text) in TextsOf(name))
            {
                foreach (var dialect in s_dialects)
                {
                    var options = Options(dialect);
                    var expected = LexerInclude(text, fileName, options);
                    var actual = Services(options).LexInclude(text, fileName, options);
                    var neutralized = new List<int>();
                    for (int i = 0; i < Math.Min(expected.Tokens.Count, actual.Tokens.Count); i++)
                    {
                        if (actual.Tokens[i].Type == XSharpLexer.PP_ERROR && expected.Tokens[i].Type != XSharpLexer.PP_ERROR)
                        {
                            neutralized.Add(i);
                            ((IWritableToken)actual.Tokens[i]).Type = expected.Tokens[i].Type;
                        }
                    }
                    Assert.True(TokenParity.Compare(expected.Tokens, actual.Tokens) == null, fileName + " " + dialect + ": " + TokenParity.Compare(expected.Tokens, actual.Tokens));
                    Assert.Equal(expected.MustBeProcessed, actual.MustBeProcessed);
                    Assert.Equal(expected.Errors.Select(Describe), actual.Errors.Select(Describe));
                    Assert.All(actual.Tokens, t => Assert.Equal(fileName, t.TokenSource.SourceName));
                    // only the broken lines: the bare #line of oi238_broken_include.vh, the bare #line and #line n "file" in the false
                    // block of oi145_pp_messages.vh
                    int brokenLines = Path.GetFileName(fileName) switch
                    {
                        "oi238_broken_include.vh" => 1,
                        "oi145_pp_messages.vh" => 2,
                        _ => 0,
                    };
                    Assert.Equal(brokenLines, neutralized.Count);
                    Assert.All(neutralized, i => Assert.Equal(XSharpLexer.PP_LINE, actual.Tokens[i].Type));
                    compared++;
                }
            }
            Assert.True(compared > 0);
        }

        /// <summary>An open block comment at the end of an include: the lexer error <c>ERR_OpenEndedComment</c> as today.</summary>
        [Fact]
        public void Services_OpenComment_SameErrorAsLexer()
        {
            const string text = "#define A 1\r\n/* open\r\n";
            var options = Options("VO");
            var expected = LexerInclude(text, "c.vh", options);
            var actual = Services(options).LexInclude(text, "c.vh", options);
            Assert.Single(expected.Errors);
            Assert.Equal(expected.Errors.Select(Describe), actual.Errors.Select(Describe));
        }

        /// <summary>
        /// The services' include cache partition: never empty, one per set of the options the native lexer reads (dialect, modern syntax,
        /// memvars, macro script, source kind), the same for options that lex alike; the native include tokens are never shared with
        /// the lexer's own path (null partition there).
        /// </summary>
        [Fact]
        public void Services_IncludeCachePartition_PerLexingOptions()
        {
            var vo = Services(Options("VO")).IncludeCachePartition;
            Assert.False(string.IsNullOrEmpty(vo));
            Assert.StartsWith("native", vo);
            Assert.Equal(vo, Services(Options("VO")).IncludeCachePartition);
            Assert.Equal(vo, Services(MapValues("dialect:VO", "d:FOO")).IncludeCachePartition);
            Assert.NotEqual(vo, Services(Options("Core")).IncludeCachePartition);
            Assert.NotEqual(vo, Services(Options("FoxPro")).IncludeCachePartition);
            Assert.NotEqual(vo, Services(MapValues("dialect:VO", "memvar+")).IncludeCachePartition);
            var macro = Options("VO").WithMacroScript(true);
            Assert.NotEqual(vo, Services(macro).IncludeCachePartition);
        }

        /// <summary>
        /// A <c>#command</c> / <c>#translate</c> / <c>#define</c> that comes from an include file of the document gives the
        /// same rule set on the native include tokens as on today's (rules, defines, match marks of every statement), in every dialect,
        /// for a document that is lexed natively (no UDC of its own) and for a UDC document.
        /// </summary>
        [Fact]
        public void RuleSet_CommandFromInclude_SameAsAntlr()
        {
            File.WriteAllText(PathOf("cmd.vh"),
                "#command SAY <x> [AT <y>] => QOut(<x>, <y>)\r\n#xtranslate TWICE(<x>) => (<x> * 2)\r\n#define LIMIT 10\r\n#include \"cmd2.vh\"\r\n");
            File.WriteAllText(PathOf("cmd2.vh"), "#xcommand SHOUT <x> => QOut(Upper(<x>))\r\n");
            var texts = new[]
            {
                "#include \"cmd.vh\"\r\nFUNCTION Start() AS VOID\r\n    SAY 1 AT 2\r\n    x := TWICE(LIMIT)\r\n    SHOUT \"a\"\r\n    RETURN\r\n",
                "#command OWN <x> => QOut(<x>)\r\n#include \"cmd.vh\"\r\nFUNCTION Start() AS VOID\r\n    OWN 1\r\n    SAY 1\r\n    SHOUT 2\r\n    RETURN\r\n",
            };
            foreach (var dialect in s_dialects)
            {
                var options = Options(dialect);
                for (int k = 0; k < texts.Length; k++)
                {
                    var path = PathOf("doc" + k + ".prg");
                    var result = UdcParity.CheckFile(texts[k], options, path, new ConcurrentDictionary<string, UdcParity.HeaderPair>(), allStatements: true);
                    Assert.True(result.Difference == null, dialect + " " + k + ": " + result.Difference);
                    // the native set has the include's rules
                    var source = SourceText.From(texts[k]);
                    var tree = XsSyntaxTree.LexOnly(source, options, path, XsLexerKind.Native);
                    var directives = XsUdcDirectives.Of(source, tree.DirectiveStarts!);
                    var header = XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Native);
                    var antlr = XsUdcRuleSets.BuildFile(options, path, directives, header, XsLexerKind.Antlr);
                    XSharpPreprocessor.ClearIncludeCache();
                    var native = XsUdcRuleSets.BuildFile(options, path, directives, header, XsLexerKind.Native);
                    Assert.Null(UdcParity.CompareSets(antlr, native));
                    Assert.True(native.IsCommandWord("SAY"));
                    Assert.True(native.IsCommandWord("SHOUT"));
                }
            }
        }

        /// <summary>
        /// A document that includes a header with a bare active <c>#line</c> (the document itself takes the native
        /// conditionals route, which drops the line): the rule-set build of the document (<c>PPMode.RulesOnly</c>) used to throw in
        /// <c>doLineDirective</c>, latched for the session. With the native services the include line is neutralized: the build succeeds
        /// and has the include's rules, directly and through <c>GetOrBuild</c>.
        /// </summary>
        [Theory]
        [InlineData("#line")]
        [InlineData("#line // c")]
        [InlineData("#pragma warnings ( pop")]
        [InlineData("#line 7 \"x.prg\"")]
        public void BuildFile_IncludeWithBrokenLine_NativeDoesNotThrow(string broken)
        {
            var name = "f1" + Guid.NewGuid().ToString("N") + ".vh";
            File.WriteAllText(PathOf(name), "// header\r\n" + broken + "\r\n#command FROMINC <x> => QOut(<x>)\r\n#define A\r\n");
            var text = "#include \"" + name + "\"\r\nFUNCTION Start() AS VOID\r\n    FROMINC 1\r\n    RETURN\r\n";
            var options = Options("VO");
            var path = PathOf("f1.prg");
            var source = SourceText.From(text);
            var tree = XsSyntaxTree.LexOnly(source, options, path, XsLexerKind.Native);
            Assert.Equal(XsLexRoute.NativeConditionals, tree.LexRoute);
            var directives = XsUdcDirectives.Of(source, tree.DirectiveStarts!);
            Assert.Single(directives);
            var header = XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Native);
            var set = XsUdcRuleSets.BuildFile(options, path, directives, header, XsLexerKind.Native);
            Assert.True(set.IsCommandWord("FROMINC"));
            XsUdcRuleSets.Clear();
            var cached = XsUdcRuleSets.GetOrBuild(options, path, directives, out _, out _, XsLexerKind.Native);
            Assert.True(cached.IsCommandWord("FROMINC"));
            Assert.Same(cached, XsUdcRuleSets.GetOrBuild(options, path, directives, out bool built, out _, XsLexerKind.Native));
            Assert.False(built);
        }

        /// <summary>
        /// The UDC header layer (<see cref="XsUdcRuleSets.BuildHeader"/>) with a broken line in the standard header: today's preprocessor
        /// throws (the header layer fails); with the native services the line is neutralized and the header's rules after it are built.
        /// </summary>
        [Theory]
        [InlineData("#line")]
        [InlineData("#pragma warnings ( pop")]
        public void BuildHeader_BrokenLineInStandardHeader_NativeKeepsRules(string broken)
        {
            var header = PathOf("hdr" + Guid.NewGuid().ToString("N") + ".xh");
            File.WriteAllText(header, "#define BEFORE\r\n" + broken + "\r\n#command HDRCMD <x> => QOut(<x>)\r\n#define AFTER\r\n");
            var options = MapValues("dialect:VO", "stddefs:" + header);
            var path = PathOf("h.prg");
            Assert.ThrowsAny<Exception>(() => XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Antlr));
            var set = XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Native);
            Assert.True(set.IsCommandWord("HDRCMD"));
            Assert.True(set.EndState.Defines.ContainsKey("AFTER"));
        }

        /// <summary>
        /// With the switch on, a native walk constructs no <c>XSharpLexer</c>: the native lex of every fixture (in its own
        /// dialect and with NoStdDef), the UDC rule build and the rule match of every line, and the <c>SourceLexer</c> lex of every trivia
        /// leave <see cref="XsAntlrLexCounters.Total"/> unchanged; the includes the preprocessor needed went through the native services.
        /// </summary>
        [Fact]
        public void NativeWalk_AntlrlexZero()
        {
            XSharpPreprocessor.ClearIncludeCache();
            XsHeaderCache.Clear();
            XsUdcRuleSets.Clear();
            int total = XsAntlrLexCounters.Total;
            var sites = Enum.GetValues(typeof(XsAntlrLexSite)).Cast<XsAntlrLexSite>().ToArray();
            var sites0 = sites.Select(s => XsAntlrLexCounters.Get(s)).ToArray();
            int includeLexes = XsNativeLexerServices.IncludeLexes;
            int files = 0;
            foreach (var path in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal))
            {
                var text = File.ReadAllText(path);
                foreach (var noStdDef in new[] { false, true })
                {
                    var values = noStdDef ? new[] { "dialect:" + FixtureDialect(path), "nostddefs+" } : new[] { "dialect:" + FixtureDialect(path) };
                    var options = new IdeParseOptions { Dialect = FixtureDialect(path), VsValues = values, SourcePath = path, Blocks = true, NativeLexer = true };
                    var document = XsIdeDocument.Parse(text, options);
                    var rules = UdcDocumentRules.Of(document.Current);
                    if (rules != null)
                    {
                        try
                        {
                            rules.EnsureBuilt();
                        }
                        catch (Exception)
                        {
                            // a fixture whose rules do not build: the walk goes on, the counter is what matters here
                        }
                        if (rules.IsBuilt)
                        {
                            var source = SourceText.From(text);
                            for (int line = 0; line < source.Lines.Count; line++)
                            {
                                var span = source.Lines[line];
                                rules.Match(source.ToString(span.Span), span.Start, line);
                            }
                        }
                    }
                    var tree = document.Current.Tokens?.Tree;
                    if (tree != null)
                    {
                        foreach (var trivia in tree.Root.DescendantTrivia())
                        {
                            SourceLexer.Lex(tree, trivia.FullSpan.Start, trivia.FullSpan.End);
                        }
                    }
                    files++;
                }
            }
            Assert.True(files > 90);
            Assert.True(total == XsAntlrLexCounters.Total, "antlrlex " + total + " -> " + XsAntlrLexCounters.Total + " by site: "
                + string.Join(", ", sites.Select((s, i) => s + " " + sites0[i] + " -> " + XsAntlrLexCounters.Get(s))));
            // the walk's includes went through the native services: in this walk, or, when an earlier test of the run lexed them
            // natively less than a minute ago, then (ClearIncludeCache leaves the token cache of the include files; the
            // test must not empty that cache: its entries keep the file name of the first #include that found them, and parity
            // tests that run later compare those names)
            Assert.True(XsNativeLexerServices.IncludeLexes > includeLexes || includeLexes > 0, "no include went through the native services");
        }

        private static string FixtureDialect(string path)
        {
            const string prefix = "// dialect: ";
            var first = File.ReadLines(path).FirstOrDefault() ?? "";
            return first.StartsWith(prefix, StringComparison.Ordinal) ? first.Substring(prefix.Length).Trim() : "Core";
        }
    }
}
