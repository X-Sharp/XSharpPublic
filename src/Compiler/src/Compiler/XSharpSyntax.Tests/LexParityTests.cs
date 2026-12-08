//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;
using Xunit.Abstractions;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The parity gate in CI. Every file is lexed both ways by <see cref="LexParity.CheckFile"/>: today's
    /// token adapter against the native lexer without the preprocessor, the whole-file lex with its outputs, and slices at line
    /// starts with the disabled spans of today's lex. The fixtures in every dialect with and without the standard header, the repo
    /// corpus in every dialect and without the standard header in its own dialects: 0 differences.
    /// </summary>
    public class LexParityTests
    {
        private readonly ITestOutputHelper _output;

        public LexParityTests(ITestOutputHelper output) => _output = output;

        private static string FoxFixtureFolder => Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "FoxFixtures");

        /// <summary>The IDE fixtures (dialect from their first line) and the FoxPro fixtures (their project's options), in <paramref name="dialect"/>.</summary>
        private static List<(string Path, XSharpParseOptions Options)> Fixtures(string dialect, bool noStdDef)
        {
            var result = new List<(string Path, XSharpParseOptions Options)>();
            foreach (var path in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal))
            {
                result.Add((path, LexParity.OptionsFor(dialect == LexParity.Own ? IdeGoldenTests.DialectOf(path) : dialect, null, noStdDef)));
            }
            foreach (var file in ExternalCorpus.Files(FoxFixtureFolder))
            {
                result.Add((file.Path, dialect == LexParity.Own
                    ? LexParity.OptionsFor(file.Dialect, file.Options, noStdDef)
                    : LexParity.OptionsFor(dialect, null, noStdDef)));
            }
            return result;
        }

        /// <summary>The repo corpus in <paramref name="dialect"/>; its own dialects are those of <see cref="Corpus.OptionsFor"/>.</summary>
        private static List<(string Path, XSharpParseOptions Options)> RepoCorpus(string dialect, bool noStdDef)
        {
            return Corpus.Files().Select(path => (path, dialect != LexParity.Own
                    ? LexParity.OptionsFor(dialect, null, noStdDef)
                    : noStdDef
                        ? LexParity.OptionsFor(CorpusFiles.DialectFor(path), CorpusFiles.OptionValuesFor(path), noStdDef: true)
                        : Corpus.OptionsFor(path)))
                .ToList();
        }

        /// <summary>Checks the files and asserts no difference and no crash; the first differences go into the message.</summary>
        /// <param name="minNativeFiles">The files the native whole-file route must take at least (the file check is not vacuous).</param>
        private void AssertNoDifference(string name, List<(string Path, XSharpParseOptions Options)> files, int sliceEveryLines, int minNativeFiles)
        {
            var watch = System.Diagnostics.Stopwatch.StartNew();
            var results = LexParity.CheckFiles(files, sliceEveryLines);
            var problems = new List<string>();
            int slices = 0, skipped = 0, native = 0, bothDefault = 0, broken = 0;
            for (int i = 0; i < results.Length; i++)
            {
                var r = results[i];
                slices += r.Slices;
                skipped += r.SlicesSkipped;
                bothDefault += r.SlicesBothDefault;
                if (r.Route is XsLexRoute route && XsLexRoutes.IsNative(route))
                {
                    native++;
                }
                if (r.Crash != null)
                {
                    problems.Add(files[i].Path + ": crash " + r.Crash);
                }
                if (r.NativeFailures > 0)
                {
                    problems.Add(files[i].Path + ": " + r.NativeFailures + " native lexes fell back to today's lexer");
                }
                if (r.SlicesBothDefault > 0)
                {
                    problems.Add(files[i].Path + ": " + r.SlicesBothDefault + " slices both default (not compared)");
                }
                if (r.Core != null)
                {
                    problems.Add(files[i].Path + ": core " + r.Core);
                }
                if (r.BrokenDirective != LexParity.BrokenDirectiveCause.None)
                {
                    broken++;       // the expected cause brokendirective (r.File is null then)
                }
                if (r.File != null)
                {
                    problems.Add(files[i].Path + ": file " + r.File);
                }
                if (r.SliceDifferences > 0)
                {
                    problems.Add(files[i].Path + ": " + r.SliceDifferences + " slices, first " + r.FirstSlice);
                }
            }
            _output.WriteLine(name + ": " + files.Count + " files (" + native + " native), " + slices + " slices, " + skipped + " skipped, " +
                bothDefault + " both default, " + broken + " brokendirective, " + watch.ElapsedMilliseconds + " ms");
            Assert.True(problems.Count == 0, name + ": " + problems.Count + " differences\n" + string.Join("\n", problems.Take(20)));
            Assert.True(slices > files.Count, name + ": slices " + slices);
            Assert.True(native >= minNativeFiles, name + ": native " + native + " of " + files.Count + ", expected at least " + minNativeFiles);
        }

        [Fact]
        public void LexParity_Fixtures_AllDialectsBothHeaders()
        {
            foreach (var dialect in LexParity.Dialects)
            {
                foreach (var noStdDef in new[] { false, true })
                {
                    var files = Fixtures(dialect, noStdDef);
                    Assert.True(files.Count > 90, "fixtures: " + files.Count);
                    AssertNoDifference("fixtures " + dialect + (noStdDef ? " nostddefs" : ""), files, sliceEveryLines: 10, minNativeFiles: files.Count / 2 + 1);
                }
            }
        }

        public static IEnumerable<object[]> DialectNames() => LexParity.Dialects.Select(d => new object[] { d });

        [Theory]
        [MemberData(nameof(DialectNames))]
        public void LexParity_RepoCorpus(string dialect)
        {
            var files = RepoCorpus(dialect, noStdDef: false);
            AssertNoDifference("corpus " + dialect, files, LexParity.DefaultSliceEveryLines, minNativeFiles: files.Count / 2 + 1);
        }

        [Fact]
        public void LexParity_RepoCorpus_NoStdDef()
        {
            var files = RepoCorpus(LexParity.Own, noStdDef: true);
            AssertNoDifference("corpus own nostddefs", files, LexParity.DefaultSliceEveryLines, minNativeFiles: files.Count / 2 + 1);
        }

        public static IEnumerable<object[]> FixedDialects() => LexParity.Dialects.Where(d => d != LexParity.Own).Select(d => new object[] { d });

        /// <summary>The options carry the dialect asked for, with and without option values (the MapOptions path).</summary>
        [Theory]
        [MemberData(nameof(FixedDialects))]
        public void OptionsFor_KeepsDialect(string dialect)
        {
            var expected = (XSharpDialect)Enum.Parse(typeof(XSharpDialect), dialect);
            Assert.Equal(expected, LexParity.OptionsFor(dialect, null, noStdDef: false).Dialect);
            Assert.Equal(expected, LexParity.OptionsFor(dialect, new[] { "dialect:Core", "d:FOO" }, noStdDef: false).Dialect);
            var noStdDef = LexParity.OptionsFor(dialect, null, noStdDef: true);
            Assert.Equal(expected, noStdDef.Dialect);
            Assert.True(noStdDef.NoStdDef);
            Assert.False(LexParity.OptionsFor(dialect, null, noStdDef: false).NoStdDef);
        }

        /// <summary>
        /// A text that FoxPro lexes differently (<c>&amp;&amp;</c> starts a comment there): the dialect setting reaches the lexers, and both
        /// lexers agree in every dialect.
        /// </summary>
        [Fact]
        public void LexParity_DialectSensitiveText_EqualInEveryDialect()
        {
            const string text = "FUNCTION F()\r\nx := a && b\r\nRETURN x\r\n";
            var core = XsTokenAdapter.Lex(text, LexParity.OptionsFor("Core", null, noStdDef: false));
            var fox = XsTokenAdapter.Lex(text, LexParity.OptionsFor("FoxPro", null, noStdDef: false));
            Assert.NotNull(LexParity.CompareTokens(core, fox));
            foreach (var dialect in LexParity.Dialects.Where(d => d != LexParity.Own))
            {
                foreach (var noStdDef in new[] { false, true })
                {
                    var r = LexParity.CheckFile(text, LexParity.OptionsFor(dialect, null, noStdDef), "", sliceEveryLines: 1);
                    Assert.True(r.Core == null && r.File == null && r.SliceDifferences == 0 && r.NativeFailures == 0 && r.SlicesBothDefault == 0,
                        dialect + " " + noStdDef + ": core " + r.Core + ", file " + r.File + ", slice " + r.FirstSlice);
                    Assert.Equal(3, r.Slices);
                }
            }
        }

        /// <summary>
        /// A whole-file native lex that throws (rethrown, no fallback to today's lexer) is caught and counted by the gate, not a
        /// crash of the check: route <c>antlr:failure</c>, no file difference, one native failure.
        /// </summary>
        [Fact]
        public void LexParity_NativeFileFailure_IsCounted()
        {
            const string text = "FUNCTION F()\r\nRETURN 1\r\n";
            XsLex.NativeFailureHook = _ => throw new InvalidOperationException("test");
            LexParity.FileResult r;
            try
            {
                r = LexParity.CheckFile(text, LexParity.OptionsFor("VO", null, noStdDef: false), "", sliceEveryLines: 1);
            }
            finally
            {
                XsLex.NativeFailureHook = null;
            }
            Assert.Equal(XsLexRoute.AntlrInternalFailure, r.Route);
            Assert.Equal(XsLexRoute.AntlrInternalFailure, r.Reason);
            Assert.Null(r.Crash);
            Assert.Null(r.File);
            Assert.Equal(1, r.NativeFailures);
        }

        /// <summary>A UDC file passes the gate on route <c>native:pp</c> with the reason <c>antlr:udc</c>.</summary>
        [Fact]
        public void LexParity_UdcFile_NativePreprocessorWithReason()
        {
            const string text = "#command SHOW <x> => QOut(<x>)\r\nFUNCTION F()\r\nSHOW 1\r\nRETURN 1\r\n";
            foreach (var noStdDef in new[] { false, true })
            {
                var r = LexParity.CheckFile(text, LexParity.OptionsFor("VO", null, noStdDef), "", sliceEveryLines: 1);
                Assert.True(r.Core == null && r.File == null && r.SliceDifferences == 0 && r.NativeFailures == 0,
                    noStdDef + ": core " + r.Core + ", file " + r.File + ", slice " + r.FirstSlice);
                Assert.Equal(XsLexRoute.NativePreprocessor, r.Route);
                Assert.Equal(XsLexRoute.AntlrUdc, r.Reason);
            }
        }

        /// <summary>A native slice lex that fails (a default array, no fallback) fails the gate, once per slice.</summary>
        [Fact]
        public void LexParity_NativeSliceFallback_IsReported()
        {
            const string text = "FUNCTION F()\r\nRETURN 1\r\n";
            XsLex.NativeSliceFailureHook = () => throw new InvalidOperationException("test");
            LexParity.FileResult r;
            try
            {
                r = LexParity.CheckFile(text, LexParity.OptionsFor("VO", null, noStdDef: false), "", sliceEveryLines: 1);
            }
            finally
            {
                XsLex.NativeSliceFailureHook = null;
            }
            Assert.Equal(2, r.Slices);
            Assert.Equal(2, r.SliceDifferences);    // native default, ANTLR not
            Assert.Equal(2, r.NativeFailures);
            Assert.Equal(XsLexRoute.Native, r.Route);
        }

        /// <summary>The bench's --lex-parity JSON: the counts of every run, the routes, no path.</summary>
        [Fact]
        public void LexParityCheck_Json_CountsWithoutPaths()
        {
            var files = XSharp.Syntax.Bench.LexParityCheck.FixtureList();
            var json = XSharp.Syntax.Bench.LexParityCheck.Run(files, new[] { LexParity.Own, "Vulcan" }, noStdDefs: false, sliceEvery: 10);
            Assert.Equal(files.Count, (int)json["files"]!);
            Assert.Equal(0L, (long)json["coreDifferent"]!);
            Assert.Equal(0L, (long)json["fileDifferent"]!);
            Assert.Equal(0L, (long)json["sliceDifferent"]!);
            Assert.Equal(0L, (long)json["crashes"]!);
            Assert.Equal(0L, (long)json["nativeFailures"]!);
            Assert.Equal(0L, (long)json["slicesBothDefault"]!);
            Assert.Equal(2, json["runs"]!.AsArray().Count);
            // the routes count every file once; native:pp is listed once more per reason, those add up to it
            var routes = json["routes"]!.AsObject();
            Assert.Equal(2 * files.Count, routes.Where(p => !p.Key.Contains("(")).Sum(p => (int)p.Value!));
            Assert.True(routes.ContainsKey("native:pp"), "no native:pp file in the fixtures");
            Assert.Equal((int)routes["native:pp"]!, routes.Where(p => p.Key.StartsWith("native:pp(", StringComparison.Ordinal)).Sum(p => (int)p.Value!));
            Assert.DoesNotContain(routes, p => p.Key.StartsWith("antlr:", StringComparison.Ordinal));
            // the broken-directives fixture differs under its own cause, once per run, and nothing else differs; its broken
            // include makes today's lex fail as a whole, so its cause is brokendirective-include
            Assert.Equal(0L, (long)json["brokenDirective"]!);
            Assert.Equal(2L, (long)json["brokenDirectiveInclude"]!);
            Assert.All(json["differences"]!.AsArray(), d => Assert.Equal("brokendirective-include", (string)d!["check"]!));
            Assert.Equal(2, json["differences"]!.AsArray().Count);
            var text = json.ToJsonString();
            Assert.DoesNotContain(":\\\\", text);
            Assert.DoesNotContain(".prg", text);
        }

        /// <summary>
        /// The file check compares the disabled spans too (<c>"disabled"</c>): today's lex of a file with an inactive
        /// block against the plain lex (no preprocessor, no disabled text) differs there; the native lex of the file does not.
        /// </summary>
        [Fact]
        public void LexParity_DisabledSpans_Compared()
        {
            const string text = "#ifdef FOO\r\nx := 1\r\n#endif\r\ny := 2\r\n";
            var options = LexParity.OptionsFor("VO", null, noStdDef: true);
            var antlr = XsLex.File(text, options, "", XsLexerKind.Antlr, collectDirectives: false, out _);
            var difference = LexParity.CompareDisabled(antlr, XsLex.Plain(text, options));
            Assert.NotNull(difference);
            Assert.Equal("disabled", difference!.Field);
            Assert.Equal(0, difference.TokenIndex);
            Assert.Null(LexParity.CompareDisabled(antlr, antlr));
            Assert.Null(LexParity.CompareFile(text, options, "", out var route));
            Assert.Equal(XsLexRoute.NativeConditionals, route);
        }

        /// <summary>The gate itself finds a difference: one token without its trailing trivia.</summary>
        [Fact]
        public void LexParity_DetectsInjectedDifference()
        {
            var options = LexParity.OptionsFor("VO", null, noStdDef: false);
            var tokens = XsTokenAdapter.Lex("FUNCTION F() // c\r\nRETURN 1\r\n", options);
            Assert.Null(LexParity.CompareTokens(tokens, XsLex.Plain("FUNCTION F() // c\r\nRETURN 1\r\n", options)));
            int index = -1;
            for (int i = 0; i < tokens.Length; i++)
            {
                if (tokens[i].TrailingTrivia != null)
                {
                    index = i;
                    break;
                }
            }
            Assert.True(index >= 0, "no token with trailing trivia");
            var t = tokens[index];
            var injected = tokens.SetItem(index, new XsGreenToken(t.Kind, t.Text, t.LeadingTrivia, null));
            var difference = LexParity.CompareTokens(tokens, injected);
            Assert.NotNull(difference);
            Assert.Equal(index, difference!.TokenIndex);
            Assert.StartsWith("trailing", difference.Field);
        }
    }
}
