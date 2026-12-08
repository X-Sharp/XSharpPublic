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
    /// <see cref="SourceLexer"/> (trivia, skipped and excluded code, the line lex) gives the same tokens on the native
    /// lexer as on XSharpLexer and builds no XSharpLexer with the switch on; a native failure of the incremental slice lex gives the
    /// full-reparse signal instead of today's lexer. In <see cref="HeaderCacheCollection"/>: it reads the process-wide counters.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public class SourceLexerNativeTests
    {
        private static readonly string[] Dialects = { "Core", "VO", "FoxPro", "XPP", "Harbour" };

        private static IEnumerable<string> FixturePaths()
            => Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal);

        private static XsSyntaxTree Parse(string text, string path, string dialect, XsLexerKind lexer)
            => XsSyntaxTree.ParseText(SourceText.From(text), XsIdeAdapter.ParseOptionsFor(dialect), XsParseMode.Ide, path, false, XsUdcRulesMode.Build, lexer);

        private static void AssertSame(List<LexedToken> expected, List<LexedToken> actual, string label)
        {
            Assert.True(expected.Count == actual.Count, label + ": " + expected.Count + " tokens, native " + actual.Count);
            for (int i = 0; i < expected.Count; i++)
            {
                var e = expected[i];
                var a = actual[i];
                Assert.True(e.Type == a.Type && e.Channel == a.Channel && e.Start == a.Start && e.Stop == a.Stop && e.Text == a.Text,
                    label + ": token " + i + " [" + e.Type + "/" + e.Channel + " " + e.Start + ".." + e.Stop + " '" + e.Text + "'] native ["
                    + a.Type + "/" + a.Channel + " " + a.Start + ".." + a.Stop + " '" + a.Text + "']");
            }
        }

        /// <summary>Every trivia and skipped range of every fixture tree, in every dialect: the native lex is the old lex.</summary>
        [Fact]
        public void LexText_AllTriviaOfFixtures_SameAsAntlr()
        {
            int lexed = 0;
            foreach (var path in FixturePaths())
            {
                var text = File.ReadAllText(path);
                foreach (var dialect in Dialects)
                {
                    var antlr = Parse(text, path, dialect, XsLexerKind.Antlr);
                    var native = Parse(text, path, dialect, XsLexerKind.Native);
                    Assert.Equal(XsLexerKind.Native, native.Lexer);
                    foreach (var trivia in antlr.Root.DescendantTrivia())
                    {
                        if (trivia.FullWidth == 0)
                        {
                            continue;
                        }
                        AssertSame(SourceLexer.Lex(antlr, trivia), SourceLexer.Lex(native, trivia.FullSpan.Start, trivia.FullSpan.End),
                            Path.GetFileName(path) + " " + dialect + " " + trivia.Kind() + " at " + trivia.FullSpan.Start);
                        lexed++;
                    }
                }
            }
            Assert.True(lexed > 0);
        }

        /// <summary>The line-context lex of IdeTokenView (<see cref="SourceLexer.LexInLine"/>): the trivia of every fixture and some ranges inside lines.</summary>
        [Fact]
        public void LexInLine_SameAsAntlr()
        {
            int lexed = 0;
            foreach (var path in FixturePaths())
            {
                var text = File.ReadAllText(path);
                foreach (var dialect in new[] { "Core", "VO", "FoxPro" })
                {
                    var antlr = Parse(text, path, dialect, XsLexerKind.Antlr);
                    var native = Parse(text, path, dialect, XsLexerKind.Native);
                    foreach (var trivia in antlr.Root.DescendantTrivia())
                    {
                        if (trivia.FullWidth == 0)
                        {
                            continue;
                        }
                        int start = trivia.FullSpan.Start;
                        int end = trivia.FullSpan.End;
                        var label = Path.GetFileName(path) + " " + dialect + " " + trivia.Kind() + " at " + start;
                        AssertSame(SourceLexer.LexInLine(antlr, start, end), SourceLexer.LexInLine(native, start, end), label);
                        if (end - start > 3)
                        {
                            // a range inside the trivia: the lexer sees the rest of the line around it
                            AssertSame(SourceLexer.LexInLine(antlr, start + 1, end - 1), SourceLexer.LexInLine(native, start + 1, end - 1), label + " inner");
                        }
                        lexed++;
                    }
                }
            }
            Assert.True(lexed > 0);
        }

        /// <summary>Texts with number separators, strings, continuations and directives, as <see cref="LexText_AllTriviaOfFixtures_SameAsAntlr"/> may not cover.</summary>
        [Fact]
        public void LexText_Samples_SameAsAntlr()
        {
            string[] samples =
            {
                "x := 1_000 + 0x_FF + 1.5e3\r\n", "#define A 1\r\n", "   ; comment\r\n  a := 1 ;\r\n b := 2", "x := \"abc\" + 'd' + e\"x\\n\"\r\n",
                "/* open", "#ifdef FOO\r\n a\r\n#endif", "?? 'x' && note\r\n", "a := {^2020-01-02} + .T.\r\n"
            };
            foreach (var dialect in Dialects)
            {
                var options = XsIdeAdapter.ParseOptionsFor(dialect);
                foreach (var sample in samples)
                {
                    AssertSame(SourceLexer.LexText(sample, 7, options, XsLexerKind.Antlr), SourceLexer.LexText(sample, 7, options, XsLexerKind.Native),
                        dialect + ": " + sample);
                }
            }
        }

        /// <summary>With the switch on the lex builds no XSharpLexer; with it off the site is counted as before.</summary>
        [Fact]
        public void SourceLexer_NativeKind_NotCounted()
        {
            var options = XsIdeAdapter.ParseOptionsFor("VO");
            const string text = "LOCAL a := 1 AS INT\r\n";
            int site0 = XsAntlrLexCounters.Get(XsAntlrLexSite.SourceLexer);
            int total0 = XsAntlrLexCounters.Total;
            Assert.NotEmpty(SourceLexer.LexText(text, 0, options, XsLexerKind.Native));
            Assert.Equal(site0, XsAntlrLexCounters.Get(XsAntlrLexSite.SourceLexer));
            Assert.Equal(total0, XsAntlrLexCounters.Total);
            Assert.NotEmpty(SourceLexer.LexText(text, 0, options, XsLexerKind.Antlr));
            Assert.Equal(site0 + 1, XsAntlrLexCounters.Get(XsAntlrLexSite.SourceLexer));
            Assert.Equal(total0 + 1, XsAntlrLexCounters.Total);
            // the old overload is today's lexer
            Assert.NotEmpty(SourceLexer.LexText(text, 0, options));
            Assert.Equal(site0 + 2, XsAntlrLexCounters.Get(XsAntlrLexSite.SourceLexer));
        }

        /// <summary>A tree's trivia lex follows the tree's lexer: no XSharpLexer on a native tree.</summary>
        [Fact]
        public void Lex_OnNativeTree_NotCounted()
        {
            const string text = "#ifdef FOO\r\nFUNCTION F()\r\n#endif\r\nFUNCTION G()\r\n   RETURN 1 // c\r\n";
            var tree = Parse(text, "", "VO", XsLexerKind.Native);
            int total0 = XsAntlrLexCounters.Total;
            foreach (var trivia in tree.Root.DescendantTrivia().Where(t => t.FullWidth > 0))
            {
                SourceLexer.Lex(tree, trivia);
                SourceLexer.LexInLine(tree, trivia.FullSpan.Start, trivia.FullSpan.End);
            }
            Assert.Equal(total0, XsAntlrLexCounters.Total);
        }

        /// <summary>A native failure of the source lex: counted as antlr:failure, rethrown, no XSharpLexer built.</summary>
        [Fact]
        public void LexText_NativeFailure_CountedAndRethrown()
        {
            var options = XsIdeAdapter.ParseOptionsFor("VO");
            int failures0 = XsLexCounters.Get(XsLexRoute.AntlrInternalFailure);
            int total0 = XsAntlrLexCounters.Total;
            SourceLexer.NativeFailureHook = () => throw new InvalidOperationException("forced");
            try
            {
                var e = Assert.Throws<InvalidOperationException>(() => SourceLexer.LexText("a := 1\r\n", 0, options, XsLexerKind.Native));
                Assert.Equal("forced", e.Message);
                // the switch-off kind is not hooked: today's lexer lexes as before
                Assert.NotEmpty(SourceLexer.LexText("a := 1\r\n", 0, options, XsLexerKind.Antlr));
            }
            finally
            {
                SourceLexer.NativeFailureHook = null;
            }
            Assert.Equal(failures0 + 1, XsLexCounters.Get(XsLexRoute.AntlrInternalFailure));
            Assert.Equal(total0 + 1, XsAntlrLexCounters.Total);   // only the Antlr-kind call above built a lexer
        }

        /// <summary>A native failure of the slice lex: counted and traced, a default array, and today's slice lexer is not built.</summary>
        [Fact]
        public void Slice_NativeFailure_NoAntlr()
        {
            var options = XsIdeAdapter.ParseOptionsFor("VO");
            const string text = "FUNCTION F() AS INT\r\n   RETURN 1\r\n";
            int slice0 = XsAntlrLexCounters.Get(XsAntlrLexSite.SliceLex);
            int total0 = XsAntlrLexCounters.Total;
            int fallbacks0 = XsLexCounters.SliceFallbacks;
            int failures0 = XsLex.SliceFailuresOnThread;
            XsLex.NativeSliceFailureHook = () => throw new InvalidOperationException("test");
            System.Collections.Immutable.ImmutableArray<XsGreenToken> actual;
            try
            {
                actual = XsLex.Slice(text, options, Array.Empty<TextSpan>(), XsLexerKind.Native);
            }
            finally
            {
                XsLex.NativeSliceFailureHook = null;
            }
            Assert.True(actual.IsDefault);
            Assert.Equal(slice0, XsAntlrLexCounters.Get(XsAntlrLexSite.SliceLex));
            Assert.Equal(total0, XsAntlrLexCounters.Total);
            Assert.Equal(fallbacks0 + 1, XsLexCounters.SliceFallbacks);
            Assert.Equal(failures0 + 1, XsLex.SliceFailuresOnThread);
        }

        /// <summary>
        /// An update whose native slice lex fails reparses in full (the lexer of the tree, natively): no crash, no XSharpLexer,
        /// the same tree as the full parse of the new text.
        /// </summary>
        [Fact]
        public void Slice_NativeFailure_UpdateReparsesInFull()
        {
            const string text = "FUNCTION F() AS INT\r\n   LOCAL a := 1 AS INT\r\n   RETURN a // one\r\n";
            var doc = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "VO", Blocks = true });
            Assert.Equal("native", doc.Current.LexRoute);
            int total0 = XsAntlrLexCounters.Total;
            int fallbacks0 = XsLexCounters.SliceFallbacks;
            int calls = 0;
            XsLex.NativeSliceFailureHook = () =>
            {
                calls++;
                throw new InvalidOperationException("test");
            };
            IdeParseResult result;
            try
            {
                result = doc.Update(new[] { new IdeTextChange(text.IndexOf("RETURN", StringComparison.Ordinal), 0, "a := 2\r\n   ") });
            }
            finally
            {
                XsLex.NativeSliceFailureHook = null;
            }
            Assert.True(result.File.Crash == null, result.File.Crash);
            Assert.True(calls > 0, "no native slice lex ran");
            Assert.False(result.Stats.Incremental);
            Assert.Equal("native", result.LexRoute);
            Assert.Equal(XsLexerKind.Native, doc.Tree.Lexer);
            Assert.True(XsLexCounters.SliceFallbacks >= fallbacks0 + calls);
            Assert.Equal(total0, XsAntlrLexCounters.Total);
            var full = XsSyntaxTree.ParseText(doc.Tree.Text, doc.Tree.Options, doc.Tree.Mode, "");
            Assert.Equal(TreeDump.Full(full.Root), TreeDump.Full(doc.Tree.Root));
        }
    }
}
