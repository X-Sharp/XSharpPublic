//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Runs CompilerLexerModeTests alone: they set the process-wide environment variables <c>XSHARP_LEXER</c> and
    /// <c>XSHARP_PARSER</c>, which a command line parsed by another test running in parallel would read.
    /// </summary>
    [CollectionDefinition(nameof(CompilerLexerEnvironmentCollection), DisableParallelization = true)]
    public class CompilerLexerEnvironmentCollection
    {
    }

    /// <summary>The lexer mode of the compiler (the native lexer as the compiler's engine): resolution, command line, options.</summary>
    [Collection(nameof(CompilerLexerEnvironmentCollection))]
    public class CompilerLexerModeTests
    {
        [Fact]
        public void Resolve_ExplicitWins()
        {
            Assert.Equal("native", CompilerLexer.Resolve("native", "", _ => "antlr"));
            Assert.Equal("antlr", CompilerLexer.Resolve("antlr", "xs", _ => null));
            Assert.Equal("native-verify", CompilerLexer.Resolve("native-verify", "", _ => null));
        }

        [Fact]
        public void Resolve_EnvironmentNext()
        {
            Assert.Equal("native", CompilerLexer.Resolve("", "", n => n == "XSHARP_LEXER" ? "native" : null));
        }

        [Fact]
        public void Resolve_FollowsParser()
        {
            Assert.Equal("native", CompilerLexer.Resolve("", "xs", _ => null));
            Assert.Equal("native", CompilerLexer.Resolve("", "xs-verify", _ => null));
            Assert.Equal("native", CompilerLexer.Resolve("", "", n => n == "XSHARP_PARSER" ? "xs" : null));
            Assert.Equal("antlr", CompilerLexer.Resolve("", "antlr", _ => null));
            Assert.Equal("antlr", CompilerLexer.Resolve("", "", n => n == "XSHARP_PARSER" ? "antlr" : null));
        }

        [Fact]
        public void Resolve_DefaultIsNative()
        {
            Assert.Equal("native", CompilerLexer.Resolve("", "", _ => null));
        }

        [Fact]
        public void Resolve_UnknownCountsAsNotGiven()
        {
            Assert.Equal("native", CompilerLexer.Resolve("fast", "", _ => null));
            Assert.Equal("antlr", CompilerLexer.Resolve("fast", "antlr", _ => null));
            Assert.Equal("native-verify", CompilerLexer.Resolve("fast", "", n => n == "XSHARP_LEXER" ? "native-verify" : null));
        }

        private static string Parse(params string[] args) => ParseBoth(args).Lexer;

        private static (string Parser, string Lexer) ParseBoth(params string[] args)
        {
            var saved = Environment.GetEnvironmentVariable("XSHARP_LEXER");
            var savedParser = Environment.GetEnvironmentVariable("XSHARP_PARSER");
            try
            {
                Environment.SetEnvironmentVariable("XSHARP_LEXER", null);
                Environment.SetEnvironmentVariable("XSHARP_PARSER", null);
                var parsed = XSharpCommandLineParser.Default.Parse(args, AppContext.BaseDirectory, null);
                return (parsed.ParseOptions.ParserMode, parsed.ParseOptions.LexerMode);
            }
            finally
            {
                Environment.SetEnvironmentVariable("XSHARP_LEXER", saved);
                Environment.SetEnvironmentVariable("XSHARP_PARSER", savedParser);
            }
        }

        [Fact]
        public void CommandLine_LexerOption_Stored()
        {
            Assert.Equal("native", Parse("/dialect:VO", "/lexer:native"));
            Assert.Equal("native", Parse("/dialect:VO", "/parser:xs"));
            Assert.Equal("antlr", Parse("/dialect:VO", "/parser:antlr"));
            Assert.Equal("native", Parse("/dialect:VO"));
        }

        [Fact]
        public void CommandLine_ParserDefaultIsXs()
        {
            Assert.Equal(("xs", "native"), ParseBoth("/dialect:VO"));
            Assert.Equal(("antlr", "antlr"), ParseBoth("/dialect:VO", "/parser:antlr"));
            Assert.Equal(("xs-verify", "native"), ParseBoth("/dialect:VO", "/parser:xs-verify"));
            Assert.Equal(("xs-facts", "native"), ParseBoth("/dialect:VO", "/parser:xs-facts"));
            Assert.Equal(("antlr", "native"), ParseBoth("/dialect:VO", "/parser:antlr", "/lexer:native"));
        }

        [Fact]
        public void ModeFor_IgnoresEnvironment()
        {
            var saved = Environment.GetEnvironmentVariable("XSHARP_LEXER");
            var savedParser = Environment.GetEnvironmentVariable("XSHARP_PARSER");
            try
            {
                Environment.SetEnvironmentVariable("XSHARP_LEXER", "native");
                Environment.SetEnvironmentVariable("XSHARP_PARSER", "xs");
                Assert.Equal(CompilerLexerMode.Antlr, CompilerLexer.ModeFor(XsIdeAdapter.ParseOptionsFor("VO")));
                Assert.Equal(CompilerParserMode.Antlr, CompilerBridge.ModeFor(XsIdeAdapter.ParseOptionsFor("VO")));
            }
            finally
            {
                Environment.SetEnvironmentVariable("XSHARP_LEXER", saved);
                Environment.SetEnvironmentVariable("XSHARP_PARSER", savedParser);
            }
        }
    }
}
