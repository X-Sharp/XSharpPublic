//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;
using Xunit.Abstractions;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The green builder over the native token arrays (<see cref="XsLex.Plain"/>) gives the tokens of
    /// <c>XsTokenAdapter.Lex</c> (no preprocessor), compared by <see cref="LexParity"/>.
    /// </summary>
    public class GreenBuilderTests
    {
        private readonly ITestOutputHelper _output;

        public GreenBuilderTests(ITestOutputHelper output) => _output = output;

        private static string FoxFixtureFolder => Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "FoxFixtures");

        /// <summary>The IDE fixtures (dialect from their first line) and the FoxPro fixtures (their project's options).</summary>
        private static IEnumerable<(string Path, XSharpParseOptions Options)> Fixtures()
        {
            foreach (var path in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal))
            {
                yield return (path, XsIdeAdapter.ParseOptionsFor(IdeGoldenTests.DialectOf(path)));
            }
            foreach (var file in ExternalCorpus.Files(FoxFixtureFolder))
            {
                yield return (file.Path, XsIdeAdapter.ParseOptionsFor(file.Dialect, file.Options));
            }
        }

        private static void AssertSameAsAdapter(string text, XSharpParseOptions options, string name)
        {
            var difference = LexParity.CompareTokens(XsTokenAdapter.Lex(text, options), XsLex.Plain(text, options));
            Assert.True(difference == null, name + ": " + difference);
        }

        [Fact]
        public void Plain_EqualsAdapterLex_Fixtures()
        {
            int files = 0;
            foreach (var (path, options) in Fixtures())
            {
                AssertSameAsAdapter(File.ReadAllText(path), options, path);
                files++;
            }
            Assert.True(files > 40, "fixtures: " + files);
        }

        [Fact]
        public void Plain_EqualsAdapterLex_RepoCorpus()
        {
            var watch = Stopwatch.StartNew();
            var failures = new List<string>();
            var files = Corpus.Files();
            foreach (var path in files)
            {
                var text = File.ReadAllText(path);
                var options = Corpus.OptionsFor(path);
                var difference = LexParity.CompareTokens(XsTokenAdapter.Lex(text, options), XsLex.Plain(text, options));
                if (difference != null)
                {
                    failures.Add(path + ": " + difference);
                }
            }
            _output.WriteLine(files.Count + " files in " + watch.ElapsedMilliseconds + " ms");
            Assert.True(failures.Count == 0, failures.Count + " files differ:\n" + string.Join("\n", failures.Take(20)));
        }

        /// <summary>
        /// The builder's disabled-text and preprocessor-line handling (no native preprocessor yet): the ANTLR tokens after today's
        /// marking, copied into native arrays, build the tokens of <c>XsTokenAdapter.LexFile</c>.
        /// </summary>
        [Fact]
        public void Build_FromMarkedAntlrTokens_EqualsLexFile_Fixtures()
        {
            int disabled = 0;
            foreach (var (path, options) in Fixtures())
            {
                if (IdeGoldenTests.IsBrokenDirectivesFixture(path))
                {
                    continue;       // today's preprocessor fails on it on purpose
                }
                var text = File.ReadAllText(path);
                var marked = XsTokenAdapter.LexFileTokens(text, options, path, conditionalsOnly: true, out _, out var failed);
                Assert.False(failed, path);
                var native = new XsNativeTokens();
                foreach (var t in marked.Where(t => t.Type != XSharpLexer.Eof))
                {
                    native.Add(t.Type, t.Channel, t.StartIndex, t.StopIndex);
                }
                var sourceIndex = new List<int>();
                var actual = new XsGreenBuilder().Build(text, native, sourceIndex: sourceIndex);
                var difference = LexParity.CompareTokens(XsTokenAdapter.LexFile(text, options, path, out _), actual);
                Assert.True(difference == null, path + ": " + difference);
                Assert.Equal(actual.Length, sourceIndex.Count);
                disabled += actual.Count(t => TriviaKinds(t).Contains(XsSyntaxKind.DisabledTextTrivia));
            }
            Assert.True(disabled > 0, "no fixture has disabled text");
        }

        private static IEnumerable<XsSyntaxKind> TriviaKinds(XsGreenToken token)
        {
            var leading = token.LeadingTrivia;
            if (leading == null)
            {
                yield break;
            }
            int count = leading.IsList ? leading.SlotCount : 1;
            for (int k = 0; k < count; k++)
            {
                yield return (XsSyntaxKind)(leading.IsList ? leading.GetSlot(k)! : leading).RawKind;
            }
        }

        [Fact]
        public void Build_SourceIndex_NativeTokenPerGreenToken()
        {
            const string text = "x := 1\r\n\u001Arest";
            var options = XsIdeAdapter.ParseOptionsFor("Core");
            var native = XsNativeLexer.LexThread(text, options);
            var sourceIndex = new List<int>();
            var tokens = XsGreenBuilder.ForThread().Build(text, native, sourceIndex: sourceIndex);
            Assert.Equal(tokens.Length, sourceIndex.Count);
            for (int i = 0; i < tokens.Length - 1; i++)
            {
                int n = sourceIndex[i];
                Assert.Equal((int)tokens[i].Kind, native.Type[n]);
                Assert.Equal(tokens[i].Text, text.Substring(native.Start[n], native.Stop[n] - native.Start[n] + 1));
            }
            Assert.Equal(XsSyntaxKind.EndOfFileToken, tokens[tokens.Length - 1].Kind);
            Assert.Equal(-1, sourceIndex[sourceIndex.Count - 1]);
        }

        [Fact]
        public void Plain_FullStringIsSource()
        {
            foreach (var (path, options) in Fixtures())
            {
                var text = File.ReadAllText(path);
                var full = string.Concat(XsLex.Plain(text, options).Select(t => t.ToFullString()));
                Assert.True(text == full, path);
            }
        }

        [Fact]
        public void Plain_CtrlZTail_SkippedTrivia()
        {
            const string text = "x := 1\r\n\u001Arest";
            var options = XsIdeAdapter.ParseOptionsFor("Core");
            var tokens = XsLex.Plain(text, options);
            var last = tokens[tokens.Length - 1];
            Assert.Equal(XsSyntaxKind.EndOfFileToken, last.Kind);
            var leading = last.LeadingTrivia!;
            var trivia = (XsGreenTrivia)(leading.IsList ? leading.GetSlot(leading.SlotCount - 1)! : leading);
            Assert.Equal(XsSyntaxKind.SkippedTokensTrivia, trivia.Kind);
            Assert.Equal("\u001Arest", trivia.Text);
            AssertSameAsAdapter(text, options, "ctrl-z");
        }

        [Fact]
        public void Plain_SharedTrivia_SameInstance()
        {
            const string text = "    a\r\n    b\r\n";
            var tokens = XsLex.Plain(text, XsIdeAdapter.ParseOptionsFor("Core"));
            var identifiers = tokens.Where(t => t.Text == "a" || t.Text == "b").ToArray();
            Assert.Equal(2, identifiers.Length);
            var first = (XsGreenTrivia)identifiers[0].LeadingTrivia!;
            var second = (XsGreenTrivia)identifiers[1].LeadingTrivia!;
            Assert.Equal(XsSyntaxKind.WhitespaceTrivia, first.Kind);
            Assert.Equal("    ", first.Text);
            Assert.Same(first, second);
        }

        [Fact]
        public void CompareTokens_FindsTriviaDifference()
        {
            static ImmutableArray<XsGreenToken> Tokens(string blank) => ImmutableArray.Create(
                new XsGreenToken(XsSyntaxKind.ID, "a", new XsGreenTrivia(XsSyntaxKind.WhitespaceTrivia, blank), null),
                new XsGreenToken(XsSyntaxKind.EOS, "\r\n", null, null));
            Assert.Null(LexParity.CompareTokens(Tokens("  "), Tokens("  ")));
            var difference = LexParity.CompareTokens(Tokens("  "), Tokens("\t "));
            Assert.NotNull(difference);
            Assert.Equal(0, difference!.TokenIndex);
            Assert.Equal("leading[0].text", difference.Field);
            Assert.Equal("\"  \"", difference.Expected);
            Assert.Equal("\"\\t \"", difference.Actual);
        }
    }
}
