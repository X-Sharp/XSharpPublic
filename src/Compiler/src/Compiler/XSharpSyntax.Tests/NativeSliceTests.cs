//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;
using Xunit.Abstractions;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The incremental parser's slice lex with re-applied disabled spans (<see cref="XsLex.Slice"/>) gives the same
    /// tokens on the native lexer as on ANTLR (<c>XsTokenAdapter.LexSlice</c>), and a default array in the same cases.
    /// </summary>
    public class NativeSliceTests
    {
        private readonly ITestOutputHelper _output;

        public NativeSliceTests(ITestOutputHelper output) => _output = output;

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

        /// <summary>The start of every line of <paramref name="text"/>.</summary>
        private static List<int> LineStarts(string text)
        {
            var starts = new List<int> { 0 };
            for (int i = 0; i < text.Length; i++)
            {
                if (text[i] == '\n' && i + 1 < text.Length)
                {
                    starts.Add(i + 1);
                }
            }
            return starts;
        }

        /// <summary>For the line starts <paramref name="every"/> lines apart: the slice to the end and the 40-line window.</summary>
        private static IEnumerable<(int Start, int End)> Windows(string text, int every)
        {
            var starts = LineStarts(text);
            for (int k = 0; k < starts.Count; k += every)
            {
                yield return (starts[k], text.Length);
                int end = k + 40 < starts.Count ? starts[k + 40] : text.Length;
                if (end != text.Length)
                {
                    yield return (starts[k], end);
                }
            }
        }

        /// <summary>Both lexers give a default array, or the same tokens; true when the tokens are not default.</summary>
        private static bool AssertSameSlice(string slice, XSharpParseOptions options, IReadOnlyList<TextSpan> spans, string name)
        {
            var antlr = XsLex.Slice(slice, options, spans, XsLexerKind.Antlr);
            var native = XsLex.Slice(slice, options, spans, XsLexerKind.Native);
            Assert.True(antlr.IsDefault == native.IsDefault, name + ": default antlr " + antlr.IsDefault + ", native " + native.IsDefault);
            if (antlr.IsDefault)
            {
                return false;
            }
            var difference = LexParity.CompareTokens(antlr, native);
            Assert.True(difference == null, name + ": " + difference);
            return true;
        }

        [Fact]
        public void Slice_NoSpans_EqualsAntlr()
        {
            int slices = 0;
            foreach (var (path, options) in Fixtures())
            {
                var text = File.ReadAllText(path);
                foreach (var (start, end) in Windows(text, 25))
                {
                    Assert.True(AssertSameSlice(text.Substring(start, end - start), options, Array.Empty<TextSpan>(), path + " [" + start + ".." + end + ")"));
                    slices++;
                }
            }
            _output.WriteLine(slices + " slices");
            Assert.True(slices > 80, "slices: " + slices);
        }

        /// <summary>The full spans of the DisabledTextTrivia of an Ide mode parse.</summary>
        private static List<TextSpan> DisabledSpans(string text, XSharpParseOptions options)
        {
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), options, XsParseMode.Ide, "");
            return tree.Root.DescendantTokens().SelectMany(t => t.LeadingTrivia.Concat(t.TrailingTrivia))
                .Where(t => t.Kind() == XsSyntaxKind.DisabledTextTrivia).Select(t => t.FullSpan).ToList();
        }

        [Fact]
        public void Slice_WithDisabledSpans_EqualsAntlr()
        {
            var directives = Path.Combine(IdeGoldenTests.FixtureDir, "directives.prg");
            var sources = new[]
            {
                (Name: "directives.prg", Text: File.ReadAllText(directives), Options: XsIdeAdapter.ParseOptionsFor(IdeGoldenTests.DialectOf(directives))),
                (Name: "ifdef", Text: "#ifdef NOTDEF\r\nx := 1\r\ny := 2\r\n#endif\r\nz := 3\r\n", Options: TestParser.VO),
            };
            int withSpans = 0;
            int spansTotal = 0;
            foreach (var (name, text, options) in sources)
            {
                var spans = DisabledSpans(text, options);
                spansTotal += spans.Count;
                foreach (var (start, end) in Windows(text, 1))
                {
                    var inside = spans.Where(s => s.Start >= start && s.End <= end).Select(s => new TextSpan(s.Start - start, s.Length)).ToList();
                    bool built = AssertSameSlice(text.Substring(start, end - start), options, inside, name + " [" + start + ".." + end + ") spans " + inside.Count);
                    if (built && inside.Count > 0)
                    {
                        withSpans++;
                    }
                }
            }
            _output.WriteLine(spansTotal + " disabled spans, " + withSpans + " slices built with spans");
            Assert.True(withSpans > 0, "no slice was built with a disabled span");
        }

        /// <summary>
        /// The native counterpart of <c>IncrementalTests.LexSlice_WithDisabledSpansOfFullLex_EqualsLexFile</c>: every repo corpus file
        /// whose ANTLR full lex (<c>XsTokenAdapter.LexFile</c>) has disabled text, sliced whole with those spans re-applied.
        /// </summary>
        [Fact]
        public void Slice_CorpusDisabledSpans_EqualsAntlr()
        {
            var watch = Stopwatch.StartNew();
            int files = 0;
            int spansTotal = 0;
            foreach (var path in Corpus.Files())
            {
                var source = File.ReadAllText(path);
                var options = Corpus.OptionsFor(path);
                var spans = IncrementalTests.DisabledSpans(XsTokenAdapter.LexFile(source, options, "", out _));
                if (spans.Count == 0)
                {
                    continue;
                }
                files++;
                spansTotal += spans.Count;
                Assert.True(AssertSameSlice(source, options, spans, path), path + ": default slice");
            }
            _output.WriteLine(files + " files, " + spansTotal + " spans, " + files + " slices in " + watch.ElapsedMilliseconds + " ms");
            Assert.True(files > 0, "no corpus file has disabled text");
        }

        /// <summary>Every span of the source of <c>IncrementalTests.LexSlice_SpanCrossesToken_ReturnsDefault</c>.</summary>
        [Fact]
        public void Slice_SpanCrossesTokenBoundary_DefaultLikeAntlr()
        {
            const string src = "LOCAL abc := 1\r\n";
            int built = 0;
            int defaults = 0;
            for (int start = 0; start < src.Length; start++)
            {
                for (int length = 1; length <= src.Length - start; length++)
                {
                    if (AssertSameSlice(src, TestParser.VO, new[] { new TextSpan(start, length) }, "(" + start + ", " + length + ")"))
                    {
                        built++;
                    }
                    else
                    {
                        defaults++;
                    }
                }
            }
            _output.WriteLine(built + " built, " + defaults + " default");
            Assert.True(built > 0 && defaults > 0, built + " built, " + defaults + " default");
        }
    }
}
