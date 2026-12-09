//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The comparison tools (<c>TokenParity</c>, <c>XsOracle</c>, <c>XsAntlrLexCounters</c>, the
    /// bridge front end) stay on the old engine whatever the lexer mode of their options is, and the preprocessor's include cache
    /// keeps the engines apart (<c>XSharpLexerServices.IncludeCachePartition</c>).
    /// </summary>
    public class LexerEngineIsolationTests : IDisposable
    {
        private const string Text = "x := 1\r\n";
        private readonly string _root = Path.Combine(Path.GetTempPath(), "xs-engine-isolation-" + Guid.NewGuid().ToString("N"));

        public LexerEngineIsolationTests()
        {
            Directory.CreateDirectory(_root);
        }

        public void Dispose()
        {
            try
            {
                Directory.Delete(_root, recursive: true);
            }
            catch (IOException)
            {
            }
            catch (UnauthorizedAccessException)
            {
            }
        }

        private static XSharpParseOptions Options(string lexerMode) => LexParity.OptionsFor("VO", null, noStdDef: false).WithLexerMode(lexerMode);

        /// <summary>The engine a lexer resolved: it resolves at the first token.</summary>
        private static CompilerLexerMode EngineOf(XSharpLexer lexer)
        {
            lexer.GetTokenStream().Fill();
            return lexer.Engine;
        }

        [Fact]
        public void Control_PlainLexerUnderNativeOptions_IsNative()
        {
            Assert.Equal(CompilerLexerMode.Native, EngineOf(XSharpLexer.Create(Text, "a.prg", Options("native"))));
        }

        [Theory]
        [InlineData("native")]
        [InlineData("native-verify")]
        public void ComparisonTools_OldEngineUnderNativeOptions(string mode)
        {
            var options = Options(mode);
            Assert.Equal(CompilerLexerMode.Antlr, EngineOf(TokenParity.OldLexer(Text, options, "a.prg")));
            Assert.Equal(CompilerLexerMode.Antlr, EngineOf(XsAntlrLexCounters.Create(XsAntlrLexSite.PlainLex, Text, "a.prg", options)));
            Assert.Equal(CompilerLexerMode.Antlr, EngineOf(XsOracle.OldLexer(Text, "a.prg", options)));
        }

        /// <summary>Preprocesses <paramref name="main"/> (the text of a file next to its include) and returns the texts of the default channel.</summary>
        private static List<string> Preprocess(string main, string mainPath, XSharpParseOptions options, bool forceOldEngine = false)
        {
            var lexer = XSharpLexer.Create(main, mainPath, options);
            lexer.ForceOldEngine = forceOldEngine;
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var errors = new List<ParseErrorData>();
            var pp = new XSharpPreprocessor(lexer, stream, options, mainPath, Encoding.Unicode, SourceHashAlgorithm.None, errors, noPpoFile: true);
            IList<IToken> result;
            try
            {
                result = pp.PreProcess();
            }
            finally
            {
                pp.Close();
            }
            Assert.Empty(errors);
            return result.Where(t => t.Channel == XSharpLexer.DefaultTokenChannel).Select(t => t.Text).ToList();
        }

        /// <summary>The engine of the lexer that made the cached include tokens of <paramref name="partition"/>.</summary>
        private static CompilerLexerMode IncludeEngine(string header, string? partition)
        {
            var entry = XSharpPreprocessor.PPIncludeFile.Get(header, partition);
            Assert.NotNull(entry);
            var lexer = Assert.IsType<XSharpLexer>(entry!.Tokens[0].TokenSource);
            return lexer.Engine;
        }

        [Fact]
        public void IncludeCache_ForcedOldEngineUnderNativeOptions_IncludeStaysOld()
        {
            var header = Path.Combine(_root, "forced.vh");
            var mainPath = Path.Combine(_root, "forced.prg");
            const string main = "#include \"forced.vh\"\r\nx := VALUE\r\n";
            File.WriteAllText(header, "#define VALUE 9\r\n");
            File.WriteAllText(mainPath, main);

            var forced = Preprocess(main, mainPath, Options("native"), forceOldEngine: true);
            Assert.Contains("9", forced);
            // lexed by the old engine and cached under the plain key; nothing under the native partition
            Assert.NotNull(XSharpPreprocessor.PPIncludeFile.Get(header));
            Assert.Null(XSharpPreprocessor.PPIncludeFile.Get(header, "native-lexer"));
            Assert.Equal(CompilerLexerMode.Antlr, IncludeEngine(header, null));
        }

        [Fact]
        public void IncludeCache_PartitionPerEngine()
        {
            var header = Path.Combine(_root, "isolation.vh");
            var mainPath = Path.Combine(_root, "main.prg");
            const string main = "#include \"isolation.vh\"\r\nx := VALUE\r\n";
            File.WriteAllText(header, "#define VALUE 7\r\n");
            File.WriteAllText(mainPath, main);

            var old = Preprocess(main, mainPath, Options(""));
            Assert.NotNull(XSharpPreprocessor.PPIncludeFile.Get(header));
            Assert.Null(XSharpPreprocessor.PPIncludeFile.Get(header, "native-lexer"));

            var native = Preprocess(main, mainPath, Options("native"));
            Assert.NotNull(XSharpPreprocessor.PPIncludeFile.Get(header));
            Assert.NotNull(XSharpPreprocessor.PPIncludeFile.Get(header, "native-lexer"));
            // the include was lexed by the engine of its partition: its tokens refer to the lexer that made them
            Assert.Equal(CompilerLexerMode.Antlr, IncludeEngine(header, null));
            Assert.Equal(CompilerLexerMode.Native, IncludeEngine(header, "native-lexer"));
            Assert.Equal(old, native);
            Assert.Contains("7", native);

            var verify = Preprocess(main, mainPath, Options("native-verify"));
            Assert.NotNull(XSharpPreprocessor.PPIncludeFile.Get(header, "verify-lexer"));
            Assert.Equal(old, verify);
        }

        /// <summary>Writes <c>name.vh</c> and <c>name.prg</c> (which includes it) and returns the paths and the main text.</summary>
        private (string Header, string MainPath, string Main) IncludeFiles(string name, string value)
        {
            var header = Path.Combine(_root, name + ".vh");
            var mainPath = Path.Combine(_root, name + ".prg");
            var main = "#include \"" + name + ".vh\"\r\nx := VALUE\r\n";
            File.WriteAllText(header, "#define VALUE " + value + "\r\n");
            File.WriteAllText(mainPath, main);
            return (header, mainPath, main);
        }

        [Fact]
        public void IncludeCache_PreprocessorBuiltBeforeLexerFilled_IncludeEngineIsThePartitions()
        {
            var (header, mainPath, main) = IncludeFiles("unfilled", "5");
            var options = Options("native");
            var lexer = XSharpLexer.Create(main, mainPath, options);
            var stream = new BufferedTokenStream(lexer);   // not filled (GetTokenStream fills)
            var errors = new List<ParseErrorData>();
            // the engine is not resolved yet: the preprocessor's include engine is the old one, whatever the lexer resolves later
            var pp = new XSharpPreprocessor(lexer, stream, options, mainPath, Encoding.Unicode, SourceHashAlgorithm.None, errors, noPpoFile: true);
            IList<IToken> result;
            try
            {
                stream.Fill();
                result = pp.PreProcess();
            }
            finally
            {
                pp.Close();
            }
            Assert.Empty(errors);
            Assert.Equal(CompilerLexerMode.Native, lexer.Engine);
            Assert.Contains("5", result.Where(t => t.Channel == XSharpLexer.DefaultTokenChannel).Select(t => t.Text));
            // old include tokens under the plain key, never native ones
            Assert.Null(XSharpPreprocessor.PPIncludeFile.Get(header, "native-lexer"));
            Assert.Equal(CompilerLexerMode.Antlr, IncludeEngine(header, null));
        }

        [Theory]
        [InlineData("native", "", "native-lexer", nameof(CompilerLexerMode.Native))]
        [InlineData("native-verify", "", "verify-lexer", nameof(CompilerLexerMode.NativeVerify))]
        [InlineData("", "native", null, nameof(CompilerLexerMode.Antlr))]
        [InlineData("", "native-verify", null, nameof(CompilerLexerMode.Antlr))]
        public void IncludeCache_OptionsDifferFromLexerEngine_IncludeEngineIsThePartitions(string lexerMode, string preprocessorMode, string? partition, string expectedEngine)
        {
            var expected = (CompilerLexerMode)Enum.Parse(typeof(CompilerLexerMode), expectedEngine);
            var (header, mainPath, main) = IncludeFiles("differ-" + (lexerMode.Length == 0 ? "old" : lexerMode) + "-" + (preprocessorMode.Length == 0 ? "old" : preprocessorMode), "6");
            var lexer = XSharpLexer.Create(main, mainPath, Options(lexerMode));
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var errors = new List<ParseErrorData>();
            // the preprocessor's options name another lexer mode than the one the lexer resolved
            var pp = new XSharpPreprocessor(lexer, stream, Options(preprocessorMode), mainPath, Encoding.Unicode, SourceHashAlgorithm.None, errors, noPpoFile: true);
            try
            {
                Assert.Contains("6", pp.PreProcess().Where(t => t.Channel == XSharpLexer.DefaultTokenChannel).Select(t => t.Text));
            }
            finally
            {
                pp.Close();
            }
            Assert.Empty(errors);
            Assert.Equal(expected, IncludeEngine(header, partition));
            foreach (var other in new string?[] { null, "native-lexer", "verify-lexer" })
            {
                if (other != partition)
                {
                    Assert.Null(XSharpPreprocessor.PPIncludeFile.Get(header, other));
                }
            }
        }
    }
}
