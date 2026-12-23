//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;
using Xunit.Abstractions;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// <c>XSharpLexer</c> in native mode. With options whose <c>LexerMode</c> is "native" the
    /// lexer serves the tokens of the native engine (<c>XsAntlrTokens.Produce</c> with its own <c>IsScript</c>, <c>IsMacroLexer</c>,
    /// <c>OffSet</c>, token source and input), and they, its flags and its <c>LexErrors</c> equal the old engine's.
    /// <para>
    /// Inventory (Step 1): the members of <c>XSharpLexer</c> and of the ANTLR <c>Lexer</c> base that code in XSharpCodeAnalysis and
    /// XSharpEvaluator uses on an <c>XSharpLexer</c> besides <c>NextToken</c>, <c>GetTokenStream</c>, <c>Options</c>, <c>IsScript</c>,
    /// <c>IsMacroLexer</c>, <c>OffSet</c>, <c>TokenFactory</c>, the <c>HasPP...</c> / <c>MustBeProcessed</c> / <c>HasDocComments</c>
    /// flags and <c>LexErrors</c>. Sites: <c>XSharpLanguageParser.ParseCompilationUnitCore</c> (the file lexer, handed to the
    /// preprocessor and to <c>XSharpListTokenSource</c>), <c>XSharpTreeTransformationCore.ExitAttributeBlock</c> and
    /// <c>ParseSubExpression</c> (snippet lexers, the latter with <c>OffSet</c> and its own preprocessor),
    /// <c>XSharpPreprocessor.XSharpLexerServices</c> (the include lexer and the services of the file lexer), the evaluator's
    /// <c>XSyntaxHelpers</c>; <c>VsParser</c> is compiled only into XSharp.VSParser (no native engine); the IDE and comparison sites
    /// through <c>XsAntlrLexCounters.Create</c> are tested in LexerEngineIsolationTests.
    /// <list type="bullet">
    /// <item>Used, reads lexer state, native-mode equivalent (each has a test below):
    /// <c>ReclassifyTokens</c> (the preprocessor's rule results; the keyword table of <c>Options</c> / <c>IsMacroLexer</c>, sets
    /// <c>HasPPMacros</c> / <c>HasPreprocessorTokens</c>), <c>KwIds</c> / <c>SymPPIds</c> (the tables behind it),
    /// <c>SourceName</c> and <c>InputStream</c> / <c>ITokenSource.InputStream</c> (read through <c>token.TokenSource</c> by the
    /// preprocessor, <c>XSharpPPTokenExtensions</c>, <c>XSharpParserCode</c>, the error strategy and <c>BufferedTokenStream.SourceName</c>;
    /// the native tokens reference this lexer and its input), <c>SourcePair</c>, <c>Dialect</c>; <c>GetAllTokens</c> (not used, works
    /// through <c>NextToken</c>).</item>
    /// <item>Used, drives lexing, no native equivalent: <c>AllowDebuggerIdentifiers</c> (the evaluator; '$' in identifiers, the native
    /// engine has no such mode) → <see cref="NotSupportedException"/> at the first <c>NextToken</c> in native mode. A
    /// <c>TokenFactory</c> other than <c>XSharpTokenFactory.Instance</c> (every site sets that one; the native tokens are made by it)
    /// → <see cref="NotSupportedException"/> too.</item>
    /// <item>Not used, lexer state or lexing drivers → <see cref="NotSupportedException"/> in native mode (fail loudly):
    /// <c>Line</c>, <c>Column</c>, <c>CharIndex</c>, <c>Text</c>, <c>Token</c>, <c>Type</c>, <c>Channel</c>, <c>Reset</c>,
    /// <c>SetInputStream</c>, <c>Mode</c>, <c>PushMode</c>, <c>PopMode</c>, <c>Skip</c>, <c>More</c>, <c>Emit()</c>,
    /// <c>EmitEOF</c>.</item>
    /// <item>Not intercepted: <c>Emit(IToken)</c> (the old engine calls it for every token; in native mode nothing does and
    /// <c>Token</c> throws), <c>Interpreter</c> and the error listeners (<c>XSharpLexer.NextToken</c> never runs the ATN simulator
    /// in either mode; lexer errors go to <c>LexErrors</c>).</item>
    /// </list>
    /// </para>
    /// Native options are made from the usual test options by <c>WithLexerMode</c>, a copy with <c>LexerMode</c> set.
    /// </summary>
    public class XSharpLexerNativeModeTests
    {
        private const string FileName = "native.prg";
        private readonly ITestOutputHelper _output;

        public XSharpLexerNativeModeTests(ITestOutputHelper output) => _output = output;

        private static XSharpParseOptions Options(string dialect) => LexParity.OptionsFor(dialect, null, noStdDef: false);

        private static XSharpParseOptions Native(string dialect) => Options(dialect).WithLexerMode("native");

        private static IList<IToken> Tokens(XSharpLexer lexer) => lexer.GetTokenStream().GetTokens();

        private static string Describe(ParseErrorData error)
            => error.Code + " " + UdcParity.Describe(((XTerminalNodeImpl)error.Node).Symbol);

        /// <summary>Null when the tokens (field by field), the flags and the errors of the two lexers are equal, else the first difference.</summary>
        private static string? Difference(XSharpLexer old, IList<IToken> oldTokens, XSharpLexer native, IList<IToken> nativeTokens)
        {
            var difference = TokenParity.Compare(oldTokens, nativeTokens);
            if (difference != null)
            {
                return difference;
            }
            var flags = new (string Name, bool Old, bool Native)[]
            {
                ("HasPreprocessorTokens", old.HasPreprocessorTokens, native.HasPreprocessorTokens),
                ("HasPPDefines", old.HasPPDefines, native.HasPPDefines),
                ("HasPPIfdefs", old.HasPPIfdefs, native.HasPPIfdefs),
                ("HasPPIncludes", old.HasPPIncludes, native.HasPPIncludes),
                ("HasPPRegions", old.HasPPRegions, native.HasPPRegions),
                ("HasPPMessages", old.HasPPMessages, native.HasPPMessages),
                ("HasPPUDCs", old.HasPPUDCs, native.HasPPUDCs),
                ("HasPPMacros", old.HasPPMacros, native.HasPPMacros),
                ("HasDocComments", old.HasDocComments, native.HasDocComments),
                ("MustBeProcessed", old.MustBeProcessed, native.MustBeProcessed),
            };
            foreach (var flag in flags)
            {
                if (flag.Old != flag.Native)
                {
                    return flag.Name + ": old " + flag.Old + " native " + flag.Native;
                }
            }
            var oldErrors = string.Join("\n", old.LexErrors.Select(Describe));
            var nativeErrors = string.Join("\n", native.LexErrors.Select(Describe));
            return oldErrors == nativeErrors ? null : "LexErrors: old [" + oldErrors + "] native [" + nativeErrors + "]";
        }

        /// <summary>Lexes <paramref name="text"/> with the old engine (<paramref name="options"/>) and in native mode; asserts equality and the engines.</summary>
        private static void AssertSameAsOldEngine(string text, XSharpParseOptions options, int offSet = 0)
        {
            var old = XSharpLexer.Create(text, FileName, options);
            old.OffSet = offSet;
            var oldTokens = Tokens(old);
            var native = XSharpLexer.Create(text, FileName, options.WithLexerMode("native"));
            native.OffSet = offSet;
            var nativeTokens = Tokens(native);
            Assert.Equal(CompilerLexerMode.Antlr, old.Engine);
            Assert.Equal(CompilerLexerMode.Native, native.Engine);
            var difference = Difference(old, oldTokens, native, nativeTokens);
            Assert.True(difference == null, difference);
        }

        // ---- the corpus ----

        private static string FoxFixtureFolder => Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "FoxFixtures");

        /// <summary>The fixtures and the repo corpus in <paramref name="dialect"/>, with the options <c>LexParityTests</c> uses.</summary>
        private static List<(string Path, XSharpParseOptions Options)> Files(string dialect)
        {
            var result = new List<(string Path, XSharpParseOptions Options)>();
            foreach (var path in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal))
            {
                result.Add((path, LexParity.OptionsFor(dialect == LexParity.Own ? IdeGoldenTests.DialectOf(path) : dialect, null, noStdDef: false)));
            }
            foreach (var file in ExternalCorpus.Files(FoxFixtureFolder))
            {
                result.Add((file.Path, dialect == LexParity.Own
                    ? LexParity.OptionsFor(file.Dialect, file.Options, noStdDef: false)
                    : LexParity.OptionsFor(dialect, null, noStdDef: false)));
            }
            foreach (var path in Corpus.Files())
            {
                result.Add((path, dialect == LexParity.Own ? Corpus.OptionsFor(path) : LexParity.OptionsFor(dialect, null, noStdDef: false)));
            }
            return result;
        }

        public static IEnumerable<object[]> DialectNames() => LexParity.Dialects.Select(d => new object[] { d });

        [Theory]
        [MemberData(nameof(DialectNames))]
        public void Corpus_SameTokensAsOldEngine(string dialect)
        {
            var watch = System.Diagnostics.Stopwatch.StartNew();
            var files = Files(dialect);
            var problems = new List<string>();
            int tokens = 0;
            foreach (var (path, options) in files)
            {
                var text = File.ReadAllText(path);
                try
                {
                    var old = XSharpLexer.Create(text, path, options);
                    var oldTokens = Tokens(old);
                    var native = XSharpLexer.Create(text, path, options.WithLexerMode("native"));
                    var nativeTokens = Tokens(native);
                    tokens += nativeTokens.Count;
                    if (native.Engine != CompilerLexerMode.Native || old.Engine != CompilerLexerMode.Antlr)
                    {
                        problems.Add(path + ": engines " + old.Engine + " / " + native.Engine);
                        continue;
                    }
                    var difference = Difference(old, oldTokens, native, nativeTokens);
                    if (difference != null)
                    {
                        problems.Add(path + ": " + difference);
                    }
                }
                catch (Exception e)
                {
                    problems.Add(path + ": " + e.GetType().Name + " " + e.Message);
                }
            }
            _output.WriteLine(dialect + ": " + files.Count + " files, " + tokens + " tokens, " + watch.ElapsedMilliseconds + " ms");
            Assert.True(files.Count > 500, "files: " + files.Count);
            Assert.True(problems.Count == 0, problems.Count + " differences\n" + string.Join("\n", problems.Take(20)));
        }

        // ---- edge texts and settings ----

        [Theory]
        [InlineData("bom")]
        [InlineData("")]
        [InlineData("   \r\n")]
        public void ByteOrderMark_And_EmptyText(string text)
        {
            if (text == "bom")
            {
                text = (char)0xFEFF + "FUNCTION F()";
            }
            foreach (var dialect in LexParity.Dialects.Where(d => d != LexParity.Own))
            {
                AssertSameAsOldEngine(text, Options(dialect));
            }
            var native = XSharpLexer.Create(text, FileName, Native("VO"));
            var tokens = Tokens(native);
            Assert.Equal(XSharpLexer.EOF, tokens[tokens.Count - 1].Type);
        }

        [Theory]
        [InlineData("x := a#b + c[1]#d /* multi\r\nline */ + \"s\" ; // c\r\n&n.10\r\n", 37)]
        [InlineData("x := 1 + 2", 0)]
        [InlineData("x := 1 /* open", 5)]
        [InlineData("a#b + (a)#b + a #b ~\"x\" + 'q'\r\n", 37)]
        [InlineData("STORE [\"] TO x\r\nSTORE[1] := 2 // c", 37)]
        public void OffSet_LikeOldEngine(string text, int offSet)
        {
            foreach (var dialect in LexParity.Dialects.Where(d => d != LexParity.Own))
            {
                AssertSameAsOldEngine(text, Options(dialect), offSet);
            }
        }

        [Fact]
        public void MacroOptions_ThroughCreate_LikeOldEngine()
        {
            const string text = "#define X 1\r\nx := [abc] + &(y) + __VO2__\r\n";
            foreach (var dialect in LexParity.Dialects.Where(d => d != LexParity.Own))
            {
                AssertSameAsOldEngine(text, (XSharpParseOptions)Options(dialect).WithMacroScript(true));
            }
        }

        private static XSharpLexer IncludeLexer(string text, XSharpParseOptions options)
        {
            var stream = new AntlrInputStream(text) { name = FileName };
            return new XSharpLexer(stream) { TokenFactory = XSharpTokenFactory.Instance, Options = options };
        }

        [Fact]
        public void IncludeLexer_OptionsAfterConstruction()
        {
            // the options' MacroScript decides bracketed strings, the lexer's IsMacroLexer (not set: false) the tables
            const string text = "#define X 1\r\n#command FOO => BAR\r\nx := [abc] + __VO2__ /* open";
            foreach (var dialect in LexParity.Dialects.Where(d => d != LexParity.Own))
            {
                var macro = (XSharpParseOptions)Options(dialect).WithMacroScript(true);
                var old = IncludeLexer(text, macro);
                var oldTokens = Tokens(old);
                var native = IncludeLexer(text, macro.WithLexerMode("native"));
                var nativeTokens = Tokens(native);
                Assert.False(native.IsMacroLexer);
                Assert.False(native.IsScript);
                Assert.Equal(CompilerLexerMode.Native, native.Engine);
                var difference = Difference(old, oldTokens, native, nativeTokens);
                Assert.True(difference == null, dialect + ": " + difference);
                Assert.True(native.MustBeProcessed);
                Assert.Single(native.LexErrors);
            }
        }

        // ---- the engine ----

        [Fact]
        public void ForceOldEngine_Wins()
        {
            var lexer = XSharpLexer.Create("x := 1\r\ny := 2", FileName, Native("VO"));
            lexer.ForceOldEngine = true;
            Tokens(lexer);
            Assert.Equal(CompilerLexerMode.Antlr, lexer.Engine);
            Assert.Equal(2, lexer.Line);        // the old engine ran: it has a position
        }

        [Fact]
        public void NoOptions_OldEngine()
        {
            var lexer = XSharpLexer.Create("x := 1", FileName);
            Tokens(lexer);
            Assert.Equal(CompilerLexerMode.Antlr, lexer.Engine);
        }

        [Fact]
        public void NullOptions_OldEngine()
        {
            var lexer = new XSharpLexer(new AntlrInputStream("x := 1") { name = FileName }) { TokenFactory = XSharpTokenFactory.Instance };
            // the old engine needs options (its dialect): the exception is today's
            Assert.Throws<NullReferenceException>(() => lexer.NextToken());
            Assert.Equal(CompilerLexerMode.Antlr, lexer.Engine);
        }

        [Fact]
        public void EngineBeforeFirstToken_Antlr()
        {
            var lexer = XSharpLexer.Create("x := 1", FileName, Native("VO"));
            Assert.Equal(CompilerLexerMode.Antlr, lexer.Engine);
            lexer.NextToken();
            Assert.Equal(CompilerLexerMode.Native, lexer.Engine);
        }

        /// <summary>"native-verify" serves the old engine's tokens (the comparison with the native engine: <c>LexerVerifyTests</c>).</summary>
        [Fact]
        public void NativeVerify_ServesOldEngine()
        {
            const string text = "x := 1\r\ny := [a] /* open";
            var old = XSharpLexer.Create(text, FileName, Options("VO"));
            var oldTokens = Tokens(old);
            var verify = XSharpLexer.Create(text, FileName, Options("VO").WithLexerMode("native-verify"));
            var verifyTokens = Tokens(verify);
            Assert.Equal(CompilerLexerMode.NativeVerify, verify.Engine);
            Assert.Null(Difference(old, oldTokens, verify, verifyTokens));
            Assert.Equal(old.Line, verify.Line);      // the old engine's state: in native mode Line throws
            Assert.Equal(2, verify.Line);
        }

        /// <summary>The tokens of <c>NextToken</c> up to and including the first EOF token, described field by field.</summary>
        private static List<string> NextTokensToEof(XSharpLexer lexer, out IToken eof)
        {
            var result = new List<string>();
            IToken t;
            do
            {
                t = lexer.NextToken();
                result.Add(UdcParity.Describe(t));
            } while (t.Type != XSharpLexer.EOF);
            eof = t;
            return result;
        }

        /// <summary>
        /// <c>NextToken</c> without a token stream equals the old engine up to the EOF token (no token index yet); after it native mode
        /// returns the EOF token again (the old engine makes new EOS and EOF tokens in turn there; token streams stop at the first EOF).
        /// </summary>
        [Theory]
        [InlineData("x")]
        [InlineData("x := 1 // c\r\n  ")]
        public void NextToken_ToEofLikeOldEngine_ThenEofAgain(string text)
        {
            var old = NextTokensToEof(XSharpLexer.Create(text, FileName, Options("VO")), out _);
            var lexer = XSharpLexer.Create(text, FileName, Native("VO"));
            var native = NextTokensToEof(lexer, out var eof);
            Assert.Equal(old, native);
            Assert.Same(eof, lexer.NextToken());
            Assert.Same(eof, lexer.NextToken());
        }

        // ---- the members of the inventory ----

        [Fact]
        public void SourceName_And_InputStream()
        {
            var lexer = XSharpLexer.Create("x := 1\r\n", FileName, Native("VO"));
            var tokens = Tokens(lexer);
            Assert.Equal(FileName, lexer.SourceName);
            Assert.Equal(FileName, lexer.GetTokenStream().SourceName);
            foreach (var token in tokens)
            {
                Assert.Same(lexer, token.TokenSource);
                Assert.Same(lexer.InputStream, token.InputStream);
                Assert.Same(lexer.InputStream, ((ITokenSource)lexer).InputStream);
                Assert.Equal(FileName, token.TokenSource.SourceName);
            }
            Assert.Same(lexer, lexer.SourcePair.Item1);
            Assert.Same(lexer.InputStream, lexer.SourcePair.Item2);
        }

        [Fact]
        public void ReclassifyTokens_And_Tables_LikeOldEngine()
        {
            const string text = "x := 1\r\n";
            var old = XSharpLexer.Create(text, FileName, Options("VO"));
            Tokens(old);
            var native = XSharpLexer.Create(text, FileName, Native("VO"));
            Tokens(native);
            Assert.Equal(CompilerLexerMode.Native, native.Engine);
            Assert.Same(old.KwIds, native.KwIds);
            Assert.Same(old.SymPPIds, native.SymPPIds);
            Assert.Equal(old.Dialect, native.Dialect);
            Assert.False(native.HasPPMacros);

            // the preprocessor reclassifies rule results: IDs that are keywords or macros become those
            var reclassifyText = "WHILE __VO2__ x";
            var oldRule = Tokens(XSharpLexer.Create(reclassifyText, FileName, Options("VO"))).OfType<XSharpToken>().ToList();
            var nativeRule = Tokens(XSharpLexer.Create(reclassifyText, FileName, Native("VO"))).OfType<XSharpToken>().ToList();
            foreach (var t in oldRule.Concat(nativeRule))
            {
                if (t.Type != XSharpLexer.EOF && t.Channel == 0)
                {
                    t.Type = XSharpLexer.ID;
                }
            }
            var oldResult = old.ReclassifyTokens(oldRule);
            var nativeResult = native.ReclassifyTokens(nativeRule);
            Assert.Equal(oldResult.Select(t => t.Type), nativeResult.Select(t => t.Type));
            Assert.Contains(nativeResult, t => t.Type == XSharpLexer.MACRO);
            Assert.Equal(old.HasPPMacros, native.HasPPMacros);
            Assert.True(native.HasPPMacros);
            Assert.Equal(old.HasPreprocessorTokens, native.HasPreprocessorTokens);
        }

        [Fact]
        public void GetAllTokens_LikeOldEngine()
        {
            const string text = "FUNCTION F()\r\n  RETURN 1 // c\r\n";
            var old = XSharpLexer.Create(text, FileName, Options("VO")).GetAllTokens();
            var nativeLexer = XSharpLexer.Create(text, FileName, Native("VO"));
            var native = nativeLexer.GetAllTokens();
            Assert.Equal(CompilerLexerMode.Native, nativeLexer.Engine);
            Assert.Equal(old.Count, native.Count);
            Assert.Equal(old.Select(t => UdcParity.Describe(t)).ToList(), native.Select(t => UdcParity.Describe(t)).ToList());
        }

        [Fact]
        public void AllowDebuggerIdentifiers_NotSupported()
        {
            var lexer = XSharpLexer.Create("$x := 1", FileName, Native("VO"));
            lexer.AllowDebuggerIdentifiers = true;
            Assert.Throws<NotSupportedException>(() => lexer.NextToken());
        }

        [Fact]
        public void OtherTokenFactory_NotSupported()
        {
            var lexer = XSharpLexer.Create("x := 1", FileName, Native("VO"));
            lexer.TokenFactory = CommonTokenFactory.Default;
            Assert.Throws<NotSupportedException>(() => lexer.NextToken());
        }

        public static IEnumerable<object[]> LexerStateMembers() => new[]
        {
            "Line", "LineSet", "Column", "ColumnSet", "CharIndex", "Text", "TextSet", "Token", "TokenSet", "Type", "TypeSet", "Channel",
            "ChannelSet", "Reset", "SetInputStream", "Mode", "PushMode", "PopMode", "Skip", "More", "Emit", "EmitEOF",
        }.Select(m => new object[] { m });

        [Theory]
        [MemberData(nameof(LexerStateMembers))]
        public void LexerStateMembers_NotSupportedInNativeMode(string member)
        {
            Action<XSharpLexer> use = member switch
            {
                "Line" => l => _ = l.Line,
                "LineSet" => l => l.Line = 1,
                "Column" => l => _ = l.Column,
                "ColumnSet" => l => l.Column = 0,
                "CharIndex" => l => _ = l.CharIndex,
                "Text" => l => _ = l.Text,
                "TextSet" => l => l.Text = "x",
                "Token" => l => _ = l.Token,
                "TokenSet" => l => l.Token = null,
                "Type" => l => _ = l.Type,
                "TypeSet" => l => l.Type = 1,
                "Channel" => l => _ = l.Channel,
                "ChannelSet" => l => l.Channel = 0,
                "Reset" => l => l.Reset(),
                "SetInputStream" => l => l.SetInputStream(new AntlrInputStream("y")),
                "Mode" => l => l.Mode(0),
                "PushMode" => l => l.PushMode(0),
                "PopMode" => l => l.PopMode(),
                "Skip" => l => l.Skip(),
                "More" => l => l.More(),
                "Emit" => l => l.Emit(),
                "EmitEOF" => l => l.EmitEOF(),
                _ => throw new ArgumentException(member),
            };
            // the old engine: no exception from the readers after a lex (the drivers are not called on it)
            var old = XSharpLexer.Create("x := 1\r\n", FileName, Options("VO"));
            Tokens(old);
            if (!member.EndsWith("Set") && member is "Line" or "Column" or "CharIndex" or "Token" or "Type" or "Channel")
            {
                use(old);
            }
            var native = XSharpLexer.Create("x := 1\r\n", FileName, Native("VO"));
            Tokens(native);
            Assert.Equal(CompilerLexerMode.Native, native.Engine);
            Assert.Throws<NotSupportedException>(() => use(native));
        }
    }
}
