//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using LanguageService.CodeAnalysis;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The pieces of the native engine the compiler's <c>XSharpLexer</c> adapter needs, each against an old-engine
    /// <c>XSharpLexer</c> with the same settings: the script / macro flags from the caller, the <c>OffSet</c> of the tree
    /// transformation's snippets, the lexer's preprocessor and doc comment flags, its <c>LexErrors</c> and the token source and
    /// char stream the tokens reference. Tokens are compared field by field with <see cref="TokenParity.Compare"/>.
    /// </summary>
    public class NativeLexerAdapterPiecesTests
    {
        private const string FileName = "adapter.prg";

        public static IEnumerable<object[]> FixturesInEveryDialect()
            => from f in IdeGoldenTests.Fixtures() from d in LexParity.Dialects select new object[] { f[0], d };

        private static XSharpParseOptions Options(string dialect) => LexParity.OptionsFor(dialect, null, noStdDef: false);

        /// <summary>The old engine's tokens (all channels, the EOF token last) of <paramref name="lexer"/>.</summary>
        private static IList<IToken> OldTokens(XSharpLexer lexer) => lexer.GetTokenStream().GetTokens();

        private static void AssertSameTokens(IList<IToken> expected, IList<IToken> actual)
        {
            var difference = TokenParity.Compare(expected, actual);
            Assert.True(difference == null, difference);
        }

        /// <summary>An error as code, token fields and source name (the error is built on its token).</summary>
        private static string Describe(ParseErrorData error)
            => error.Code + " " + UdcParity.Describe(((XTerminalNodeImpl)error.Node).Symbol);

        [Theory]
        [MemberData(nameof(FixturesInEveryDialect))]
        public void Flags_EqualOldEngine(string name, string dialect)
        {
            var path = Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
            var options = Options(dialect == LexParity.Own ? IdeGoldenTests.DialectOf(path) : dialect);
            var text = File.ReadAllText(path);
            var lexer = XSharpLexer.Create(text, FileName, options);
            var expected = OldTokens(lexer);
            var input = XsAntlrTokens.Produce(text, FileName, options,
                new XsAntlrSettings(options.Kind == SourceCodeKind.Script, options.MacroScript));
            AssertSameTokens(expected, input.Tokens);
            Assert.Equal(lexer.HasPPDefines, input.HasPPDefines);
            Assert.Equal(lexer.HasPPIncludes, input.HasPPIncludes);
            Assert.Equal(lexer.HasPPRegions, input.HasPPRegions);
            Assert.Equal(lexer.HasPPMessages, input.HasPPMessages);
            Assert.Equal(lexer.HasPPUDCs, input.HasPPUDCs);
            Assert.Equal(lexer.HasPPMacros, input.HasPPMacros);
            Assert.Equal(lexer.HasDocComments, input.HasDocComments);
            Assert.Equal(lexer.HasPPIfdefs, input.HasPPIfdefs);
            Assert.Equal(lexer.HasPreprocessorTokens, input.HasPreprocessorTokens);
            Assert.Equal(lexer.MustBeProcessed, input.MustBeProcessed);
            Assert.Equal(lexer.LexErrors.Select(Describe).ToList(), input.LexErrors.Select(Describe).ToList());
        }

        /// <summary>Each flag is set by at least one text (the theory over the fixtures is not vacuous for it).</summary>
        [Theory]
        [InlineData("#define X 1\r\n", "HasPPDefines")]
        [InlineData("#undef X\r\n", "HasPPDefines")]
        [InlineData("#pragma warnings(165, off)\r\n", "HasPPDefines")]
        [InlineData("#include \"none.xh\"\r\n", "HasPPIncludes")]
        [InlineData("#region R\r\n#endregion\r\n", "HasPPRegions")]
        [InlineData("#error E\r\n", "HasPPMessages")]
        [InlineData("#warning W\r\n", "HasPPMessages")]
        [InlineData("#command FOO => BAR\r\n", "HasPPUDCs")]
        [InlineData("#translate FOO => BAR\r\n", "HasPPUDCs")]
        [InlineData("x := __VO2__\r\n", "HasPPMacros")]
        [InlineData("/// <summary>doc</summary>\r\nFUNCTION F()\r\n", "HasDocComments")]
        public void Flags_SetByTheirDirective(string text, string flag)
        {
            var options = Options("VO");
            var lexer = XSharpLexer.Create(text, FileName, options);
            OldTokens(lexer);
            var input = XsAntlrTokens.Produce(text, FileName, options, new XsAntlrSettings(false, false));
            var flags = new Dictionary<string, (bool Old, bool Native)>
            {
                ["HasPPDefines"] = (lexer.HasPPDefines, input.HasPPDefines),
                ["HasPPIncludes"] = (lexer.HasPPIncludes, input.HasPPIncludes),
                ["HasPPRegions"] = (lexer.HasPPRegions, input.HasPPRegions),
                ["HasPPMessages"] = (lexer.HasPPMessages, input.HasPPMessages),
                ["HasPPUDCs"] = (lexer.HasPPUDCs, input.HasPPUDCs),
                ["HasPPMacros"] = (lexer.HasPPMacros, input.HasPPMacros),
                ["HasDocComments"] = (lexer.HasDocComments, input.HasDocComments),
            };
            Assert.True(flags[flag].Old, flag + " old engine");
            foreach (var entry in flags)
            {
                Assert.True(entry.Value.Old == entry.Value.Native, entry.Key + ": old " + entry.Value.Old + " native " + entry.Value.Native);
            }
        }

        [Fact]
        public void OpenEndedComment_AtEof()
        {
            const string text = "FUNCTION F()\r\n/* open";
            var options = Options("VO");
            var lexer = XSharpLexer.Create(text, FileName, options);
            OldTokens(lexer);
            var input = XsAntlrTokens.Produce(text, FileName, options, new XsAntlrSettings(false, false));
            var error = Assert.Single(input.LexErrors);
            Assert.Equal(ErrorCode.ERR_OpenEndedComment, error.Code);
            var token = ((XTerminalNodeImpl)error.Node).Symbol;
            Assert.Equal(XSharpLexer.ML_COMMENT, token.Type);
            Assert.Same(input.Tokens[token.TokenIndex], token);
            var old = Assert.Single(lexer.LexErrors);
            Assert.Equal(old.Code, error.Code);
            Assert.Equal(((XTerminalNodeImpl)old.Node).Symbol.StartIndex, token.StartIndex);
            Assert.Equal(Describe(old), Describe(error));
        }

        /// <summary>
        /// The old engine reports an open comment only on a token of its main loop: a comment queued behind a semicolon
        /// (<c>parseSemiColon</c>) is not checked; closed comments give no error. An open comment that ends with line breaks leaves
        /// its length in the column of the EOF token (parseMlComment handles its line breaks itself).
        /// </summary>
        [Theory]
        [InlineData("x := 1 ; /* open")]
        [InlineData("x := 1 /* open")]
        [InlineData("/* closed */ x := 1 /* open\r\n\r\n")]
        [InlineData("/* closed */\r\nx := 1 ; /* closed */ \r\n")]
        public void OpenEndedComment_LikeOldEngine(string text)
        {
            foreach (var dialect in LexParity.Dialects.Where(d => d != LexParity.Own))
            {
                var options = Options(dialect);
                var lexer = XSharpLexer.Create(text, FileName, options);
                var input = XsAntlrTokens.Produce(text, FileName, options, new XsAntlrSettings(false, false));
                AssertSameTokens(OldTokens(lexer), input.Tokens);
                Assert.Equal(lexer.LexErrors.Select(Describe).ToList(), input.LexErrors.Select(Describe).ToList());
            }
        }

        [Theory]
        [InlineData("x := 1 + 2", 37)]
        [InlineData("x := 1 + 2", 0)]
        [InlineData("a#b := c[1]#d\r\n/* x\r\ny */ s := \"str\" ; // c\r\n  &n.10 := 'q'\r\n", 37)]
        [InlineData("FUNCTION F()\r\n/* open", 5)]
        public void OffSet_ShiftsLikeOldEngine(string text, int offSet)
        {
            foreach (var dialect in LexParity.Dialects.Where(d => d != LexParity.Own))
            {
                var options = Options(dialect);
                var lexer = XSharpLexer.Create(text, FileName, options);
                lexer.OffSet = offSet;
                var expected = OldTokens(lexer);
                var input = XsAntlrTokens.Produce(text, FileName, options, new XsAntlrSettings(false, options.MacroScript, offSet));
                AssertSameTokens(expected, input.Tokens);
                Assert.Equal(lexer.LexErrors.Select(Describe).ToList(), input.LexErrors.Select(Describe).ToList());
            }
        }

        /// <summary>
        /// The script and macro flags come from the settings, not from the options (the compiler's include lexer leaves
        /// <c>IsScript</c> / <c>IsMacroLexer</c> false). The options' <c>MacroScript</c> still decides what the old engine reads from
        /// the options (a bracketed string).
        /// </summary>
        [Theory]
        [InlineData(true, false)]
        [InlineData(false, true)]
        public void ScriptAndMacro_FromSettings(bool optionsMacro, bool settingsMacro)
        {
            const string text = "#define X 1\r\n#r \"lib.dll\"\r\nx := [abc]\r\n? X\r\n";
            foreach (var isScript in new[] { false, true })
            {
                var options = Options("VO").WithMacroScript(optionsMacro);
                var lexer = XSharpLexer.Create(text, FileName, options);
                lexer.IsMacroLexer = settingsMacro;
                lexer.IsScript = isScript;
                var expected = OldTokens(lexer);
                var input = XsAntlrTokens.Produce(text, FileName, options, new XsAntlrSettings(isScript, settingsMacro));
                AssertSameTokens(expected, input.Tokens);
                Assert.Equal(lexer.HasPPDefines, input.HasPPDefines);
                Assert.Equal(lexer.HasPreprocessorTokens, input.HasPreprocessorTokens);
                // not vacuous: the options alone give other tokens
                var fromOptions = XsAntlrTokens.Produce(text, FileName, options, new XsAntlrSettings(isScript, optionsMacro));
                Assert.NotNull(TokenParity.Compare(expected, fromOptions.Tokens));
            }
        }

        /// <summary>The tokens reference the given token source and char stream (the adapter's lexer and its input).</summary>
        [Fact]
        public void TokenSourceAndCharStream_FromSettings()
        {
            const string text = "FUNCTION F()\r\nRETURN 1 // c\r\n";
            var options = Options("VO");
            var lexer = XSharpLexer.Create(text, FileName, options);
            var expected = OldTokens(lexer);
            var input = XsAntlrTokens.Produce(text, FileName, options,
                new XsAntlrSettings(false, false, 0, lexer, (ICharStream)lexer.InputStream));
            AssertSameTokens(expected, input.Tokens);
            foreach (var token in input.Tokens)
            {
                Assert.Same(lexer, token.TokenSource);
                Assert.Same(lexer.InputStream, token.InputStream);
            }
            // without them, today's: the producer's own token source and stream
            var plain = XsAntlrTokens.Produce(text, FileName, options, new XsAntlrSettings(false, false));
            Assert.All(plain.Tokens, t => Assert.Same(plain.Source, t.TokenSource));
            Assert.All(plain.Tokens, t => Assert.IsType<XsStringCharStream>(t.InputStream));
        }

        /// <summary>The settings of the options give the tokens of the existing overload, field by field and in the same type of sources.</summary>
        [Theory]
        [MemberData(nameof(FixturesInEveryDialect))]
        public void SettingsOfOptions_SameAsExistingOverload(string name, string dialect)
        {
            var path = Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
            var options = Options(dialect == LexParity.Own ? IdeGoldenTests.DialectOf(path) : dialect);
            var text = File.ReadAllText(path);
            var today = XsAntlrTokens.Produce(text, FileName, options);
            var input = XsAntlrTokens.Produce(text, FileName, options, new XsAntlrSettings(options.Kind == SourceCodeKind.Script, options.MacroScript));
            AssertSameTokens(today.Tokens, input.Tokens);
            Assert.Equal(today.Flags, input.Flags);
            Assert.Equal(today.HasPPIfdefs, input.HasPPIfdefs);
            Assert.Equal(today.MustBeProcessed, input.MustBeProcessed);
        }
    }
}
