//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;
using XSharp.Syntax.Bench;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>The command line of XSharp.Syntax.Bench: the keystroke switches and their validation (before any measurement starts).</summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class BenchProgramTests
    {
        [Fact]
        public void SettingsFrom_KeystrokeSwitches()
        {
            var dll = Path.Combine(Path.GetTempPath(), "xs-bench-codeanalysis-" + Guid.NewGuid().ToString("N") + ".dll");
            File.WriteAllText(dll, string.Empty);
            try
            {
                var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--edits", "5000", "--seed", "4711", "--code-analysis", dll }, out var error);

                Assert.Null(error);
                Assert.NotNull(settings);
                Assert.Equal(5000, settings!.IncrementalEdits);
                Assert.Equal(4711, settings.Seed);
                Assert.Equal(dll, settings.CodeAnalysisNetStandard);
                Assert.EndsWith(Path.Combine("parser-spike", "results-keystroke.json"), settings.OutputFile);
            }
            finally
            {
                File.Delete(dll);
            }
        }

        /// <summary>--native-lexer on|off (default on); another value or none is an error; the net48 children get lexer=native or lexer=antlr.</summary>
        [Theory]
        [InlineData("on", true, "lexer=native")]
        [InlineData("off", false, "lexer=antlr")]
        public void BenchArgs_NativeLexer_Parsed(string value, bool native, string childArgument)
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--native-lexer", value }, out var error);

            Assert.Null(error);
            Assert.Equal(native, settings!.NativeLexer);
            Assert.Equal(childArgument, settings.LexerArgument);
        }

        [Fact]
        public void BenchArgs_NativeLexer_MissingMeansOn()
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only" }, out var error);

            Assert.Null(error);
            Assert.True(settings!.NativeLexer);
            Assert.Equal("lexer=native", settings.LexerArgument);
        }

        [Theory]
        [InlineData("maybe")]
        [InlineData("ON")]
        public void BenchArgs_NativeLexer_UsageError(string value)
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--native-lexer", value }, out var error);

            Assert.Null(settings);
            Assert.Contains("--native-lexer needs on or off", error);
            // no value at all
            Assert.Null(Program.SettingsFrom(new[] { "--keystroke-only", "--native-lexer" }, out error));
            Assert.Contains("--native-lexer needs on or off", error);
        }

        [Fact]
        public void SkimCheck_NativeLexerMaybe_ExitCode2()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-skim-check-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                var json = Path.Combine(dir, "check.json");
                Assert.Equal(2, Program.Main(new[] { "--skim-check", dir, "--out", json, "--native-lexer", "maybe" }));
                Assert.False(File.Exists(json));
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// --lex-measure over a temp folder (one file with an #include) writes the medians of both sides, the routes of the
        /// native lexer and no path.
        /// </summary>
        [Fact]
        public void LexMeasure_SmallFolder_JsonShape()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-lex-measure-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(Path.Combine(dir, "sub"));
                File.WriteAllText(Path.Combine(dir, "a.prg"),
                    "FUNCTION Start() AS VOID\r\n    LOCAL x := 1 AS INT\r\n    ? x\r\n    RETURN\r\n");
                File.WriteAllText(Path.Combine(dir, "sub", "b.prg"),
                    "CLASS Foo\r\n    METHOD Bar() AS INT\r\n        RETURN 1\r\nEND CLASS\r\n");
                File.WriteAllText(Path.Combine(dir, "sub", "c.prg"),
                    "#include \"missing.vh\"\r\nFUNCTION Other() AS VOID\r\n    RETURN\r\n");
                var json = Path.Combine(dir, "out", "lex.json");

                Assert.Equal(0, Program.Main(new[] { "--lex-measure", dir, "--dialect", "VO", "--runs", "2", "--out", json }));

                var text = File.ReadAllText(json);
                var result = System.Text.Json.Nodes.JsonNode.Parse(text)!.AsObject();
                Assert.Equal(3, result["files"]!.GetValue<int>());
                Assert.Equal(0, result["failed"]!.GetValue<int>());
                Assert.True(result["chars"]!.GetValue<long>() > 0);
                foreach (var field in new[] { "lexMs", "parseMs", "allocMB" })
                {
                    Assert.True(result[field]!["native"]!.GetValue<double>() >= 0, field + ".native");
                    Assert.True(result[field]!["antlr"]!.GetValue<double>() >= 0, field + ".antlr");
                }
                Assert.True(result["parseMs"]!["native"]!.GetValue<double>() > 0);
                Assert.True(result["parseMs"]!["antlr"]!.GetValue<double>() > 0);
                Assert.True(result["routes"]!["native"]!.GetValue<int>() >= 1);
                // the file with the #include runs the native conditionals pass
                Assert.Equal(1, result["routes"]!["native:cond"]!.GetValue<int>());
                Assert.True(result["affinityRepins"]!.GetValue<int>() >= 0);
                Assert.DoesNotContain(dir, text, StringComparison.OrdinalIgnoreCase);
                Assert.DoesNotContain("a.prg", text, StringComparison.Ordinal);
                Assert.DoesNotContain("missing", text, StringComparison.Ordinal);
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// --antlrlex-sites and --udc-match-time over a temp folder with one UDC file: with the native lexer on no site constructs
        /// an <c>XSharpLexer</c>, the timer sees the rule match of the statement, no path is written.
        /// </summary>
        [Fact]
        public void AntlrLexSites_And_UdcMatchTime_JsonShape()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-udc-match-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                File.WriteAllText(Path.Combine(dir, "u.prg"),
                    "#command SAY <x> => QOut(<x>)\r\nFUNCTION Start() AS VOID\r\n    SAY 1\r\n    RETURN\r\n");
                var sites = Path.Combine(dir, "out", "sites.json");
                Assert.Equal(0, Program.Main(new[] { "--antlrlex-sites", dir, "--dialect", "own", "--out", sites }));
                var siteJson = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(sites))!.AsObject();
                foreach (var way in new[] { "walker", "full", "lexonly" })
                {
                    Assert.Equal(1, siteJson[way]!["files"]!.GetValue<int>());
                    Assert.Equal(0, siteJson[way]!["lexantlr"]!.GetValue<int>());
                    // no site is left with the native lexer on
                    Assert.Empty(siteJson[way]!["sites"]!.AsObject());
                    Assert.Equal(0, siteJson[way]!["antlrlex"]!.GetValue<int>());
                }
                var match = Path.Combine(dir, "out", "match.json");
                Assert.Equal(0, Program.Main(new[] { "--udc-match-time", dir, "--dialect", "own", "--runs", "1", "--out", match }));
                var matchJson = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(match))!.AsObject();
                Assert.Equal(1, matchJson["udcFiles"]!.GetValue<int>());
                Assert.True(matchJson["full-native"]!["matchRuns"]!.GetValue<int>() >= 1);
                Assert.True(matchJson["full-native"]!["matchMs"]!.GetValue<double>() > 0);
                Assert.True(matchJson["full-antlr"]!["matchMs"]!.GetValue<double>() > 0);
                Assert.DoesNotContain(dir, File.ReadAllText(match), StringComparison.OrdinalIgnoreCase);
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// --compiler-lex-time on the fixtures writes the file count, the two times and their ratio (XSharpLexer.Create(...).GetTokenStream()
        /// with LexerMode antlr and native), no path; --runs 0 or a missing --out is a usage error.
        /// </summary>
        [Fact]
        public void CompilerLexTime_Fixtures_JsonShape()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-compiler-lex-time-" + Guid.NewGuid().ToString("N"));
            try
            {
                var json = Path.Combine(dir, "out", "lex.json");
                Assert.Equal(0, Program.Main(new[] { "--compiler-lex-time", "fixtures", "--runs", "1", "--out", json }));

                var text = File.ReadAllText(json);
                var result = System.Text.Json.Nodes.JsonNode.Parse(text)!.AsObject();
                Assert.True(result["files"]!.GetValue<int>() > 0);
                Assert.Equal(0, result["failed"]!.GetValue<int>());
                Assert.True(result["oldMs"]!.GetValue<double>() > 0);
                Assert.True(result["nativeMs"]!.GetValue<double>() > 0);
                Assert.True(result["ratio"]!.GetValue<double>() > 0);
                Assert.Equal(1, result["runs"]!.GetValue<int>());
                // runs 1 is rounded up to one pair of passes (one pass per order of the engines)
                Assert.Equal(2, result["passes"]!.GetValue<int>());
                Assert.Equal(1, result["pairRatios"]!.AsArray().Count);
                Assert.DoesNotContain(".prg", text, StringComparison.OrdinalIgnoreCase);

                Assert.Equal(2, Program.Main(new[] { "--compiler-lex-time", "fixtures", "--runs", "0", "--out", json }));
                Assert.Equal(2, Program.Main(new[] { "--compiler-lex-time", "fixtures" }));
            }
            finally
            {
                if (Directory.Exists(dir))
                {
                    Directory.Delete(dir, recursive: true);
                }
            }
        }

        [Fact]
        public void LexMeasure_BadArguments_ExitCode2()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-lex-measure-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                var json = Path.Combine(dir, "lex.json");
                Assert.Equal(2, Program.Main(new[] { "--lex-measure", dir }));                                                  // no --out
                Assert.Equal(2, Program.Main(new[] { "--lex-measure", dir, "--out", json, "--runs", "0" }));                    // runs < 1
                Assert.Equal(2, Program.Main(new[] { "--lex-measure", dir, "--out", json, "--dialect", "Vulcan" }));            // unknown dialect
                Assert.Equal(2, Program.Main(new[] { "--lex-measure", Path.Combine(dir, "missing"), "--out", json }));          // no such folder
                Assert.False(File.Exists(json));
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>The documents and edit list of the keystroke runs, as input for the VS replay.</summary>
        [Fact]
        public void WriteKeystrokeDocs_WritesThreeFiles()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-keystroke-docs-" + Guid.NewGuid().ToString("N"));
            try
            {
                Assert.Equal(0, Program.Main(new[] { "--write-keystroke-docs", dir, "--edits", "20" }));
                var list = Path.Combine(dir, "keystroke-edits.tsv");
                Assert.True(File.Exists(Path.Combine(dir, "concat-core.prg")));
                Assert.True(File.Exists(Path.Combine(dir, "concat-vo.prg")));
                Assert.True(File.Exists(list));
                var docLines = File.ReadAllLines(list).Where(l => l.StartsWith("doc\t", StringComparison.Ordinal)).Select(l => l.Split('\t')).ToList();
                Assert.Equal(2, docLines.Count);
                foreach (var parts in docLines)
                {
                    Assert.Equal(int.Parse(parts[4]), File.ReadAllText(parts[2]).Length);
                }
                Assert.Equal(40, File.ReadAllLines(list).Count(l => l.StartsWith("E\t", StringComparison.Ordinal)));
            }
            finally
            {
                if (Directory.Exists(dir))
                {
                    Directory.Delete(dir, recursive: true);
                }
            }
        }

        /// <summary>facadewalk over the IDE fixtures, one row per file, the sums of parse and adapter, no path in the CSV.</summary>
        [BaselineExeFact]
        public void FacadeWalk_WritesSums()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-facade-walk-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                var json = Path.Combine(dir, "walk.json");
                var fixtures = Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg", SearchOption.AllDirectories);

                Assert.Equal(0, Program.Main(new[] { "--facade-walk", IdeGoldenTests.FixtureDir, "--dialect", "Core", "--out", json }));

                var result = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(json))!.AsObject();
                Assert.Equal(fixtures.Length, result["files"]!.GetValue<int>());
                Assert.True(result["parse"]!["sum"]!.GetValue<double>() > 0);
                Assert.True(result["adapter"]!["sum"]!.GetValue<double>() >= 0);
                var csv = File.ReadAllLines(Path.Combine(dir, "walk.csv"));
                Assert.Equal("index;dialect;lines;parseMs;adapterMs", csv[0]);
                Assert.Equal(fixtures.Length + 1, csv.Length);
                for (int i = 0; i < fixtures.Length; i++)
                {
                    Assert.StartsWith(i + ";Core;", csv[i + 1], StringComparison.Ordinal);
                }
                // the list of the files holds absolute paths: it must not stay next to the output
                Assert.Empty(Directory.GetFiles(dir, "*.tsv"));
            }
            finally
            {
                if (Directory.Exists(dir))
                {
                    Directory.Delete(dir, recursive: true);
                }
            }
        }

        /// <summary>--dialect XPP and Harbour (any case) run as XPP and Harbour, not as Core.</summary>
        [Theory]
        [InlineData("xpp", "XPP")]
        [InlineData("XPP", "XPP")]
        [InlineData("harbour", "Harbour")]
        [InlineData("foxpro", "FoxPro")]
        [InlineData("FOXPRO", "FoxPro")]
        [InlineData("vo", "VO")]
        [InlineData("core", "Core")]
        public void SkimCheck_Dialect_CanonicalName(string given, string expected)
        {
            Assert.Equal(expected, SkimCheck.CanonicalDialect(given));
            var dir = Path.Combine(Path.GetTempPath(), "xs-skim-check-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                File.WriteAllText(Path.Combine(dir, "a.prg"), "FUNCTION Start() AS VOID\r\n    ? 1\r\n    RETURN\r\n");
                var json = Path.Combine(dir, "out", "check.json");
                Assert.Equal(0, Program.Main(new[] { "--skim-check", dir, "--out", json, "--dialect", given }));
                var result = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(json))!.AsObject();
                Assert.Equal(expected, result["dialect"]!.GetValue<string>());
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>The methods of a FoxPro class count as bodies (FoxMethodSyntax), so a DEFINE CLASS file is equal.</summary>
        [Fact]
        public void SkimCheck_FoxProClassMethods_Equal()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-skim-check-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                File.WriteAllText(Path.Combine(dir, "a.prg"), "DEFINE CLASS A AS Custom\r\n    FUNCTION F()\r\n        RETURN 1\r\n    ENDFUNC\r\nENDDEFINE\r\n");
                var json = Path.Combine(dir, "out", "check.json");
                Assert.Equal(0, Program.Main(new[] { "--skim-check", dir, "--out", json, "--dialect", "foxpro" }));
                // the file is equal and the method body was skipped (exit 0 alone would hold for a file without bodies)
                var result = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(json))!.AsObject();
                Assert.Equal(1, result["equal"]!.GetValue<int>());
                Assert.Equal(0, result["different"]!.GetValue<int>());
                Assert.True(result["skippedBodies"]!.GetValue<int>() > 0);
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>--skim-check needs --out and a known dialect; a bad command line is exit code 2 and writes nothing.</summary>
        [Fact]
        public void SkimCheck_BadArguments_ExitCode2()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-skim-check-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                var json = Path.Combine(dir, "check.json");
                Assert.Equal(2, Program.Main(new[] { "--skim-check", dir }));                                                       // no --out
                Assert.Equal(2, Program.Main(new[] { "--skim-check", dir, "--out", json, "--dialect", "Vulcan" }));                  // unknown dialect
                Assert.Equal(2, Program.Main(new[] { "--skim-check", Path.Combine(dir, "missing"), "--out", json }));               // no such folder
                Assert.Equal(2, Program.Main(new[] { "--skim-check", dir, "--out" }));                                              // --out without a value
                Assert.False(File.Exists(json));
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// A folder run compares the skimmed and the full parse of every file with the exact extension .prg
        /// (not .prgx, which the Windows wildcard *.prg also matches), reports counts only (no path, no text) and exits 0.
        /// </summary>
        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void SkimCheck_TempFolder_NoDifferences(bool noStdDefs)
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-skim-check-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(Path.Combine(dir, "sub"));
                File.WriteAllText(Path.Combine(dir, "a.prg"),
                    "FUNCTION Start() AS VOID\r\n    LOCAL x := 1 AS INT\r\n    ? x\r\n    RETURN\r\n\r\nPROCEDURE P()\r\n    ? \"p\"\r\n");
                File.WriteAllText(Path.Combine(dir, "sub", "b.prg"),
                    "CLASS Foo\r\n    METHOD Bar() AS INT\r\n        RETURN 1\r\n    CONSTRUCTOR()\r\n        RETURN\r\nEND CLASS\r\n"
                    + "FUNCTION Outer() AS VOID\r\n    LOCAL FUNCTION Inner() AS VOID\r\n    RETURN\r\n    END FUNCTION\r\n    Inner()\r\n    RETURN\r\n");
                File.WriteAllText(Path.Combine(dir, "c.prgx"), "FUNCTION NotCounted() AS VOID\r\n    RETURN\r\n");
                var json = Path.Combine(dir, "out", "check.json");
                var args = new System.Collections.Generic.List<string> { "--skim-check", dir, "--out", json, "--dialect", "VO" };
                if (noStdDefs)
                {
                    args.Add("--nostddefs");
                }

                Assert.Equal(0, Program.Main(args.ToArray()));

                var text = File.ReadAllText(json);
                var result = System.Text.Json.Nodes.JsonNode.Parse(text)!.AsObject();
                Assert.Equal(2, result["files"]!.GetValue<int>());
                Assert.Equal(2, result["equal"]!.GetValue<int>());
                Assert.Equal(0, result["different"]!.GetValue<int>());
                Assert.Equal(0, result["crashes"]!.GetValue<int>());
                Assert.Equal(4, result["skippedBodies"]!.GetValue<int>());      // Start, P, Bar, the constructor (Outer holds a local function)
                Assert.Equal(1, result["fullBodies"]!.GetValue<int>());         // Outer
                Assert.DoesNotContain(dir, text, StringComparison.OrdinalIgnoreCase);
                Assert.DoesNotContain("Start", text, StringComparison.Ordinal);
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// The skim check reports the use of the rule-set tables over the run (totals):
        /// <c>udcTableClears</c>, <c>udcFileLayersBuilt</c> (one file with a #command of its own: one layer) and <c>udcBuildMs</c>, and the
        /// oracle's use in the full parses (per file, exact).
        /// </summary>
        [Fact]
        public void SkimCheck_ReportsUdcTableFields()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-skim-udc-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                XSharp.Syntax.InternalSyntax.XsUdcRuleSets.Clear();
                var word = "ZZQ" + Guid.NewGuid().ToString("N").Substring(0, 12).ToUpperInvariant();
                File.WriteAllText(Path.Combine(dir, "a.prg"),
                    "#command " + word + " <x> => ? <x>\r\n\r\nFUNCTION Start() AS VOID\r\n    " + word + " 1\r\n    RETURN\r\n");
                File.WriteAllText(Path.Combine(dir, "b.prg"), "FUNCTION Plain() AS VOID\r\n    RETURN\r\n");
                var json = Path.Combine(dir, "out", "check.json");

                Assert.Equal(0, Program.Main(new[] { "--skim-check", dir, "--out", json, "--dialect", "VO" }));

                var result = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(json))!.AsObject();
                Assert.Equal(2, result["files"]!.GetValue<int>());
                // the table counters are process wide: the class runs in the non-parallel collection of the rule-set table tests
                Assert.Equal(0, result["udcTableClears"]!.GetValue<int>());
                Assert.Equal(1, result["udcFileLayersBuilt"]!.GetValue<int>());
                Assert.True(result["udcBuildMs"]!.GetValue<double>() > 0);
                Assert.Equal(3, result["udcStatements"]!.GetValue<int>());      // the UDC statement and RETURN of a.prg, RETURN of b.prg
                Assert.Equal(1, result["udcAsked"]!.GetValue<int>());           // only the line that starts with the command word passes the prefilter
                Assert.Equal(1, result["udcMatcherRuns"]!.GetValue<int>());
                Assert.Equal(1, result["udcClaimedStatements"]!.GetValue<int>());
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// A difference between the skimmed and the full parse is exit code 1, with the file's index and the
        /// kind of the difference in the JSON (probes p2 and p1, synthetic code). p2: the skimmed last body line
        /// directly before END CLASS keeps the tokens the full parse folds into skipped trivia, so the member's end differs (a
        /// known case, reason json). p1 (a comment in the command text of a command-word line, #command NEXT defined in the file)
        /// was a difference (reason comments) until the full parse read the command text too: see
        /// <see cref="SkimCheck_CommentInCommandText_NoDifference"/>.
        /// </summary>
        [Theory]
        [InlineData("CLASS Foo\r\n    METHOD M() AS VOID\r\n        ? 1 2 3\r\nEND CLASS\r\n", "json")]
        public void SkimCheck_DifferentFile_ExitCode1WithReason(string source, string reason)
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-skim-check-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                File.WriteAllText(Path.Combine(dir, "same.prg"), "FUNCTION Same() AS VOID\r\n    RETURN\r\n");
                File.WriteAllText(Path.Combine(dir, "z-different.prg"), source);
                var json = Path.Combine(dir, "out", "check.json");

                Assert.Equal(1, Program.Main(new[] { "--skim-check", dir, "--out", json, "--dialect", "VO", "--nostddefs" }));

                var result = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(json))!.AsObject();
                Assert.Equal(2, result["files"]!.GetValue<int>());
                Assert.Equal(1, result["equal"]!.GetValue<int>());
                Assert.Equal(1, result["different"]!.GetValue<int>());
                Assert.Equal(0, result["crashes"]!.GetValue<int>());
                var difference = Assert.Single(result["differences"]!.AsArray())!.AsObject();
                Assert.Equal(1, difference["index"]!.GetValue<int>());      // z-different.prg sorts after same.prg
                Assert.Equal(reason, difference["reason"]!.GetValue<string>());
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// Probe p1, a comment in the command text of a command-word line, is
        /// reported by the full parse as by the skim, so the two parses are equal.
        /// </summary>
        [Fact]
        public void SkimCheck_CommentInCommandText_NoDifference()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-skim-check-" + Guid.NewGuid().ToString("N"));
            try
            {
                Directory.CreateDirectory(dir);
                File.WriteAllText(Path.Combine(dir, "p1.prg"),
                    "#command NEXT <*any*> => NEXT\r\nFUNCTION F() AS VOID\r\n    LOCAL i AS INT\r\n    FOR i := 1 TO 3\r\n        ? i\r\n    NEXT i j /* TODO hidden */ k\r\n    RETURN\r\n");
                var json = Path.Combine(dir, "out", "check.json");

                Assert.Equal(0, Program.Main(new[] { "--skim-check", dir, "--out", json, "--dialect", "VO", "--nostddefs" }));

                var result = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(json))!.AsObject();
                Assert.Equal(1, result["equal"]!.GetValue<int>());
                Assert.Equal(0, result["different"]!.GetValue<int>());
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>The first differing JSON line is 1-based; 0 when the texts are equal.</summary>
        [Theory]
        [InlineData("a\nb\nc", "a\nb\nc", 0)]
        [InlineData("a\nb\nc", "a\nx\nc", 2)]
        [InlineData("a\nb\nc", "a\nb", 3)]
        [InlineData("a\nb", "a\nb\nc", 3)]
        [InlineData("", "a", 1)]
        public void SkimCheck_FirstDifferentLine(string expected, string actual, int line)
            => Assert.Equal(line, SkimCheck.FirstDifferentLine(expected, actual));

        [Fact]
        public void SettingsFrom_KeystrokeOnlyWithNet48_IsAccepted()
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--net48", "--out", "x.json" }, out var error);

            Assert.Null(error);
            Assert.Equal("x.json", settings!.OutputFile);
        }

        [Theory]
        [InlineData("--keystroke-only", "--all")]
        [InlineData("--keystroke-only", "--incremental-only")]
        public void SettingsFrom_KeystrokeOnlyWithOtherMode_IsAnError(string first, string second)
        {
            Program.SettingsFrom(new[] { first, second }, out var error);

            Assert.False(string.IsNullOrEmpty(error));
        }

        [Theory]
        [InlineData("F", 0xFL)]
        [InlineData("0x3", 3L)]
        [InlineData("0X3", 3L)]
        [InlineData("f", 0xFL)]
        [InlineData("1", 1L)]
        public void SettingsFrom_Affinity_ParsesHexMask(string value, long expected)
        {
            // a mask is only accepted for processors the machine has (a build server may have 4 or fewer)
            if ((expected & ~ProcessQos.SystemAffinityMask()) != 0)
            {
                return;
            }
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity", value }, out var error);

            Assert.Null(error);
            Assert.Equal(expected, settings!.AffinityMask);
        }

        [Fact]
        public void SettingsFrom_WithoutAffinity_MaskIsNull()
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only" }, out var error);

            Assert.Null(error);
            Assert.Null(settings!.AffinityMask);
        }

        [Fact]
        public void SettingsFrom_Affinity_AllProcessorsIsAccepted()
        {
            long all = ProcessQos.SystemAffinityMask();

            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity", all.ToString("X") }, out var error);

            Assert.Null(error);
            Assert.Equal(all, settings!.AffinityMask);
        }

        [Fact]
        public void SystemAffinityMask_ContainsTheProcessAffinity()
        {
            // the system mask is the upper bound of --affinity: whatever the process runs on now is inside it
            long system = ProcessQos.SystemAffinityMask();
            long process = System.Diagnostics.Process.GetCurrentProcess().ProcessorAffinity.ToInt64() & long.MaxValue;

            Assert.True(system > 0);
            Assert.Equal(0L, process & ~system);
        }

        /// <summary>The lowest single bit above the highest processor of the system mask; null when a positive long has none (62 or more CPUs).</summary>
        private static long? BitAboveSystemMask()
        {
            long system = ProcessQos.SystemAffinityMask();
            int highest = 63 - System.Numerics.BitOperations.LeadingZeroCount((ulong)system);
            return highest >= 62 ? (long?)null : 1L << (highest + 1);
        }

        [Theory]
        [InlineData("0")]
        [InlineData("0x0")]
        [InlineData("XYZ")]
        [InlineData("-1")]
        [InlineData("")]
        public void SettingsFrom_Affinity_InvalidValue_IsAnError(string value)
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity", value }, out var error);

            Assert.Null(settings);
            Assert.Contains("--affinity", error);
        }

        [Fact]
        public void SettingsFrom_Affinity_WithoutValue_IsAnError()
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity" }, out var error);

            Assert.Null(settings);
            Assert.Contains("--affinity", error);
        }

        [Fact]
        public void SettingsFrom_Affinity_FollowedByAnotherSwitch_IsAnError()
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity", "--seed", "4711" }, out var error);

            Assert.Null(settings);
            Assert.Contains("--affinity", error);
        }

        [Fact]
        public void SettingsFrom_Affinity_BitAboveSystemMask_IsAnError()
        {
            if (BitAboveSystemMask() is not long above)
            {
                return; // no bit above the system mask that a positive long can hold
            }

            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity", (above | 1L).ToString("X") }, out var error);

            Assert.Null(settings);
            Assert.Contains("--affinity", error);
            Assert.Contains("system mask", error);
        }

        [Fact]
        public void SettingsFrom_Affinity_Bit63_IsAnError()
        {
            // a positive long has no bit 63: the hex text parses to a negative number and is rejected like any invalid mask
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity", "8000000000000000" }, out var error);

            Assert.Null(settings);
            Assert.Contains("--affinity", error);
        }

        // The Main tests below pass a second, guaranteed-invalid switch (a --code-analysis file that does not exist; SettingsFrom
        // checks it last, after every switch that is under test) in front of the switch under test. If the validation of the
        // switch under test ever regressed, SettingsFrom would still fail on that one and Main would still return 2: such a
        // regression can never start a real (ten-minute) measurement from a test. What exactly is rejected, and why, is asserted
        // on SettingsFrom (above), which has no side effects; Main is only checked for the exit code.
        private static readonly string[] NeverRuns = { "--code-analysis", "C:\\does\\not\\exist.dll" };

        private static string[] WithNeverRuns(params string[] args) => NeverRuns.Concat(args).ToArray();

        [Theory]
        [InlineData("--keystroke-only", "--affinity", "0")]
        [InlineData("--keystroke-only", "--affinity", "XYZ")]
        [InlineData("--keystroke-only", "--affinity")]
        public void Main_InvalidAffinity_ExitTwo(params string[] args)
        {
            Assert.Equal(2, Program.Main(WithNeverRuns(args)));
        }

        [Fact]
        public void Main_AffinityBitAboveSystemMask_ExitTwo()
        {
            if (BitAboveSystemMask() is not long above)
            {
                return;
            }

            Assert.Equal(2, Program.Main(WithNeverRuns("--keystroke-only", "--affinity", above.ToString("X"))));
        }

        [Theory]
        [InlineData("--keystroke-only", "--edits", "0")]
        [InlineData("--keystroke-only", "--edits", "abc")]
        [InlineData("--keystroke-only")]
        public void Main_InvalidSwitches_ExitTwo(params string[] args)
        {
            // the last case has no invalid switch of its own: only the guard switch makes it fail, so it proves the guard works
            Assert.Equal(2, Program.Main(WithNeverRuns(args)));
        }

        [Fact]
        public void Main_InvalidCodeAnalysis_ExitTwo()
        {
            Assert.Equal(2, Program.Main(new[] { "--keystroke-only", "--code-analysis", "C:\\does\\not\\exist.dll" }));
        }

        [Fact]
        public void ApplyAffinity_WithoutMask_DoesNotPin()
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only" }, out _)!;
            bool called = false;

            var error = Program.ApplyAffinity(settings, _ => { called = true; return false; });

            Assert.Null(error);
            Assert.False(called);
        }

        [Fact]
        public void ApplyAffinity_PinSucceeds_NoError()
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity", "1" }, out _)!;
            long pinned = 0;

            var error = Program.ApplyAffinity(settings, mask => { pinned = mask; return true; });

            Assert.Null(error);
            Assert.Equal(1L, pinned);
        }

        /// <summary>A mask that could not be applied must stop the run (Main returns 2), not continue on the wrong CPUs.</summary>
        [Fact]
        public void ApplyAffinity_PinFails_ReturnsMessage()
        {
            var settings = Program.SettingsFrom(new[] { "--keystroke-only", "--affinity", "1" }, out _)!;

            var error = Program.ApplyAffinity(settings, _ => false);

            Assert.NotNull(error);
            Assert.Contains("--affinity", error);
            Assert.Contains("0x1", error);
        }
    }
}
