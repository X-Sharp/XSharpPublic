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
using XSharp.Syntax.Diff;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The runner (XSharp.Syntax.Diff) over IDE fixtures, with a fake old side: the "dump" copies the XsParser goldens
    /// (IdeFixtures\golden), optionally changed, into the dump folder.
    /// </summary>
    public sealed class DiffRunTests : IDisposable
    {
        private readonly string _work = Path.Combine(Path.GetTempPath(), "xs-diffrun-" + Guid.NewGuid().ToString("N"));

        public DiffRunTests()
        {
            Directory.CreateDirectory(_work);
        }

        public void Dispose()
        {
            Directory.Delete(_work, true);
        }

        private static string Fixture(string name) => Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");

        private static IdeFile Golden(string name)
            => IdeJsonReader.Read(new StringReader(File.ReadAllText(Path.Combine(IdeGoldenTests.FixtureDir, "golden", name + ".old.json"), Encoding.UTF8)));

        /// <summary>Options over <paramref name="fixtures"/> with an explicit, empty baseline file (a missing one is a setup error).</summary>
        private DiffRunOptions Options(params string[] fixtures) => OptionsFor(fixtures.Select(Fixture).ToList());

        /// <summary>As <see cref="Options"/>, over the given source files (absolute paths).</summary>
        private DiffRunOptions OptionsFor(IReadOnlyList<string> sourceFiles)
        {
            var empty = Path.Combine(_work, "empty-baseline.tsv");
            new Baseline().Save(empty);
            return new DiffRunOptions
            {
                SourceFiles = sourceFiles,
                AllowlistPath = IdeAdapterTests.AllowlistPath,
                BaselinePath = empty,
                // absent: an empty oracle allowlist, independent of the committed oracle-allowlist.json
                OracleAllowlistPath = Path.Combine(_work, "no-oracle-allowlist.json"),
                OutDir = Path.Combine(_work, "out"),
            };
        }

        /// <summary>
        /// A fake XsParserBaseline dump: writes the golden of each fixture (changed by <paramref name="change"/>, or left out
        /// when it returns null) as {index:D5}.json, or the text <paramref name="raw"/> returns for it, plus dump-info.json
        /// (<paramref name="dumpInfo"/> replaces it; "" writes none).
        /// </summary>
        private static Func<IReadOnlyList<(string Dialect, string Path)>, string, string> FakeDump(string[] fixtures, Func<int, IdeFile, IdeFile?>? change = null,
            Func<int, string, string?>? raw = null, string? dumpInfo = null)
        {
            return (list, outDir) =>
            {
                Assert.Equal(fixtures.Length, list.Count);
                Directory.CreateDirectory(outDir);
                for (int i = 0; i < list.Count; i++)
                {
                    Assert.Equal(Corpus.ToRelative(Fixture(fixtures[i])), list[i].Path);
                    Assert.Equal("Core", list[i].Dialect);
                    var json = Path.Combine(outDir, i.ToString("D5") + ".json");
                    var text = raw?.Invoke(i, list[i].Path);
                    if (text != null)
                    {
                        File.WriteAllText(json, text, new UTF8Encoding(false));
                        continue;
                    }
                    IdeFile? file = Golden(fixtures[i]);
                    if (change != null)
                    {
                        file = change(i, file);
                    }
                    if (file == null)
                    {
                        continue;
                    }
                    var w = new StringWriter();
                    IdeJson.Write(file, w);
                    File.WriteAllText(json, w.ToString(), new UTF8Encoding(false));
                }
                if (dumpInfo != "")
                {
                    File.WriteAllText(Path.Combine(outDir, "dump-info.json"), dumpInfo ?? DumpInfoJson("C:\\\\fake", list.Count));
                }
                return outDir;
            };
        }

        private static string DumpInfoJson(string folder, int files)
            => "{\n  \"vsParserDll\": \"" + folder + "\\\\XSharp.VSParser.dll\",\n  \"vsParserTime\": \"2026-10-11 18:27:39\",\n" +
               "  \"codeModelDll\": \"" + folder + "\\\\XSharp.CodeModel.dll\",\n  \"codeModelTime\": \"2026-10-11 18:28:01\",\n  \"files\": " + files + "\n}\n";

        [Fact]
        public void Run_OldDumpOfAnotherFile_IsOldSideCrash()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var result = DiffRun.Run(Options(fixtures), FakeDump(fixtures, (i, f) => i == 0 ? Golden("crlf_umlaut") : f));

            var crash = Assert.Single(result.Diffs, d => d.Category == DiffCategory.Crash);
            Assert.Equal(Corpus.ToRelative(Fixture("blocks")), crash.File);
            Assert.Contains("dump index 0 is " + Corpus.ToRelative(Fixture("crlf_umlaut")), crash.Old);
            Assert.Contains("expected " + Corpus.ToRelative(Fixture("blocks")), crash.Old);
            Assert.Equal(1, result.OldCrashes);
            Assert.Equal(0, result.Mismatches);
        }

        [Fact]
        public void Run_DumpInfoFileCountDiffers_WarnsInReport()
        {
            var fixtures = new[] { "blocks" };
            var result = DiffRun.Run(Options(fixtures), FakeDump(fixtures, dumpInfo: DumpInfoJson("C:\\\\fake", 5)));
            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            Assert.Contains("Warning: the old-side dump reports 5 files, the run compared 1", File.ReadAllText(md));
        }

        [Fact]
        public void Run_MissingDumpInfo_Throws()
        {
            var fixtures = new[] { "blocks" };
            Assert.Throws<InvalidOperationException>(() => DiffRun.Run(Options(fixtures), FakeDump(fixtures, dumpInfo: "")));
        }

        [Fact]
        public void Run_DumpInfoWithoutVsParserDll_Throws()
        {
            var fixtures = new[] { "blocks" };
            var noVsParser = "{\n  \"codeModelDll\": \"C:\\\\fake\\\\XSharp.CodeModel.dll\",\n  \"codeModelTime\": \"2026-10-11 18:28:01\",\n  \"files\": 1\n}\n";
            var ex = Assert.Throws<InvalidOperationException>(() => DiffRun.Run(Options(fixtures), FakeDump(fixtures, dumpInfo: noVsParser)));
            Assert.Contains("vsParserDll", ex.Message);
        }

        [Fact]
        public void Run_DumpInfoWithoutCodeModelDll_Throws()
        {
            var fixtures = new[] { "blocks" };
            var noCodeModel = "{\n  \"vsParserDll\": \"C:\\\\fake\\\\XSharp.VSParser.dll\",\n  \"vsParserTime\": \"2026-10-11 18:27:39\",\n  \"files\": 1\n}\n";
            Assert.Throws<InvalidOperationException>(() => DiffRun.Run(Options(fixtures), FakeDump(fixtures, dumpInfo: noCodeModel)));
        }

        [Fact]
        public void Run_MalformedBaselineFile_IsSetupError()
        {
            var fixtures = new[] { "blocks" };
            var baseline = Path.Combine(_work, "bad-baseline.tsv");
            File.WriteAllText(baseline, "{ not a baseline");
            var options = Options(fixtures);
            options.BaselinePath = baseline;
            var ex = Record.Exception(() => DiffRun.Run(options, FakeDump(fixtures)));
            Assert.NotNull(ex);
            Assert.True(DiffRun.IsSetupError(ex), ex.GetType().Name);
        }

        [Fact]
        public void Run_MissingBaselineWithoutUpdate_IsSetupError()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            options.BaselinePath = Path.Combine(_work, "typo-baseline.tsv");
            var ex = Record.Exception(() => DiffRun.Run(options, FakeDump(fixtures)));
            Assert.NotNull(ex);
            Assert.True(DiffRun.IsSetupError(ex), ex.GetType().Name);
            Assert.Contains(options.BaselinePath, ex.Message);
            Assert.Contains("--update-baseline", ex.Message);
        }

        [Fact]
        public void Run_MissingBaselineWithSelfCheck_IsNotAnError()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            options.BaselinePath = Path.Combine(_work, "typo-baseline.tsv");
            options.SelfCheck = true;
            Assert.Equal(0, DiffRun.Run(options, FakeDump(fixtures)).ExitCode);
        }

        [Theory]
        [InlineData(typeof(System.Text.Json.JsonException))]
        [InlineData(typeof(InvalidDataException))]
        [InlineData(typeof(FormatException))]
        [InlineData(typeof(InvalidOperationException))]
        public void IsSetupError_MalformedInputExceptions(Type type)
            => Assert.True(DiffRun.IsSetupError((Exception)Activator.CreateInstance(type)!));

        [Fact]
        public void IsSetupError_OtherExceptions_AreNot()
            => Assert.False(DiffRun.IsSetupError(new NullReferenceException()));

        [Fact]
        public void Run_DumpInfoFromGac_Throws()
        {
            var fixtures = new[] { "blocks" };
            var gac = "C:\\\\Windows\\\\Microsoft.NET\\\\assembly\\\\GAC_MSIL\\\\XSharp.VSParser\\\\v4.0_3.0.2.0";
            var ex = Assert.Throws<InvalidOperationException>(() => DiffRun.Run(Options(fixtures), FakeDump(fixtures, dumpInfo: DumpInfoJson(gac, 1))));
            Assert.Contains("GAC", ex.Message);
        }

        [Fact]
        public void Run_ComparerException_IsCrashForThatFileOnly()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            // a null entity makes IdeComparer throw (NullReferenceException in the entity keys)
            var result = DiffRun.Run(Options(fixtures), FakeDump(fixtures, (i, f) => i == 1 ? ChangeTypeName(f) : f,
                raw: (i, path) => i == 0 ? "{\"path\": \"" + path + "\", \"entities\": [null]}" : null));

            var crash = Assert.Single(result.Diffs, d => d.Category == DiffCategory.Crash);
            Assert.Equal(Corpus.ToRelative(Fixture("blocks")), crash.File);
            Assert.Contains("comparer", crash.Old);
            var mismatch = Assert.Single(result.Diffs, d => d.Category == DiffCategory.Mismatch);
            Assert.Equal(Corpus.ToRelative(Fixture("crlf_umlaut")), mismatch.File);
            Assert.Equal(1, result.Crashes);
        }

        private static IdeFile ChangeTypeName(IdeFile file)
        {
            var function = file.Entities.First(e => e.Kind == "Function");
            function.TypeName = function.TypeName + "_CHANGED";
            return file;
        }

        [Fact]
        public void Run_FakeOldDump_ReportsMismatch()
        {
            var fixtures = new[] { "blocks" };
            var result = DiffRun.Run(Options(fixtures), FakeDump(fixtures, (i, f) => ChangeTypeName(f)));

            Assert.Equal(1, result.Files);
            Assert.Equal(0, result.Crashes);
            Assert.Equal(1, result.Mismatches);
            var mismatch = Assert.Single(result.Diffs, d => d.Category == DiffCategory.Mismatch);
            Assert.Equal("typeName", mismatch.Field);
            Assert.Equal("INT_CHANGED", mismatch.Old);
            Assert.Equal("INT", mismatch.New);
            Assert.Equal("unattributed", mismatch.Cause);
            Assert.All(result.Diffs.Where(d => d.Category != DiffCategory.Mismatch), d => Assert.Null(d.Cause));
            // empty baseline: the file is not in it, so its diffs are stale and do not fail the run
            Assert.Equal("stale", mismatch.Baseline);
            Assert.Equal(0, result.ExitCode);
            Assert.Equal("C:\\fake\\XSharp.VSParser.dll", result.DumpInfo.VsParserDll);
            Assert.Equal(new DateTime(2026, 10, 11, 18, 28, 1), result.DumpInfo.CodeModelTime);
            Assert.True(File.Exists(Path.Combine(_work, "out", "new", "00000.json")), "the new-side JSON is written");
        }

        [Fact]
        public void Run_MissingOldDump_ReportsCrashAndContinues()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var result = DiffRun.Run(Options(fixtures), FakeDump(fixtures, (i, f) => i == 0 ? null : ChangeTypeName(f)));

            Assert.Equal(2, result.Files);
            Assert.Equal(1, result.Crashes);
            var crash = Assert.Single(result.Diffs, d => d.Category == DiffCategory.Crash);
            Assert.Equal(Corpus.ToRelative(Fixture("blocks")), crash.File);
            Assert.NotNull(crash.Old);
            Assert.Null(crash.New);
            var mismatch = Assert.Single(result.Diffs, d => d.Category == DiffCategory.Mismatch);
            Assert.Equal(Corpus.ToRelative(Fixture("crlf_umlaut")), mismatch.File);
            Assert.Equal(1, result.ExitCode);
        }

        [Fact]
        public void Run_SelfCheck_ZeroDiffs()
        {
            var fixtures = new[] { "blocks", "locals", "vo_entities" };
            var options = Options(fixtures);
            options.SelfCheck = true;
            options.AllowlistPath = Path.Combine(_work, "no-allowlist.json");
            var result = DiffRun.Run(options, FakeDump(fixtures));

            Assert.Equal(3, result.Files);
            Assert.Empty(result.Diffs);
            Assert.Equal(0, result.ExitCode);
        }

        private static IdeFile ChangeParameterType(IdeFile file)
        {
            var parameter = file.Entities.First(e => e.Kind == "Function").Parameters[0];
            parameter.TypeName = parameter.TypeName + "_CHANGED";
            return file;
        }

        private static string[] BaselineLines(string path, string type)
            => File.ReadAllText(path).Split('\n').Where(l => l.StartsWith(type + "\t", StringComparison.Ordinal)).ToArray();

        /// <summary>Writes a baseline (UpdateBaseline) from a run over <paramref name="fixtures"/> with the dump changed by <paramref name="change"/>.</summary>
        private DiffRunOptions WriteBaseline(string[] fixtures, Func<int, IdeFile, IdeFile?> change)
        {
            var options = Options(fixtures);
            options.BaselinePath = Path.Combine(_work, "baseline.tsv");
            options.UpdateBaseline = true;
            var result = DiffRun.Run(options, FakeDump(fixtures, change));
            Assert.Equal(0, result.ExitCode);
            options.UpdateBaseline = false;
            return options;
        }

        [Fact]
        public void Run_NoBaseline_UpdateWritesBaselineAndExitsZero()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var options = Options(fixtures);
            options.BaselinePath = Path.Combine(_work, "baseline.tsv");
            options.UpdateBaseline = true;
            var result = DiffRun.Run(options, FakeDump(fixtures, (i, f) => ChangeTypeName(f)));

            Assert.Equal(0, result.ExitCode);
            Assert.False(result.BaselineFound);
            Assert.True(result.BaselineUpdated);
            Assert.Equal("# xsharp-syntax-diff baseline v1", File.ReadAllText(options.BaselinePath).Split('\n')[0]);
            var fileLines = BaselineLines(options.BaselinePath, "F");
            Assert.Equal(2, fileLines.Length);
            foreach (var fixture in fixtures)
            {
                Assert.Contains(fileLines, l => l.StartsWith("F\t" + Corpus.ToRelative(Fixture(fixture)) + "\t", StringComparison.Ordinal));
            }
            var mismatchLines = BaselineLines(options.BaselinePath, "M");
            Assert.Equal(2, result.Mismatches);
            Assert.Equal(result.Mismatches, mismatchLines.Length);
            Assert.All(mismatchLines, l => Assert.Contains("\ttypeName\t", l));
            Assert.All(mismatchLines, l => Assert.Contains("_CHANGED\t", l));
            // the exit code comes from the baseline read back from disk: every diff is known, nothing stale
            Assert.All(result.Diffs.Where(d => d.Category == DiffCategory.Mismatch), d => Assert.Equal("known", d.Baseline));
            Assert.Empty(result.BaselineResult.StaleFiles);
            Assert.False(result.BaselineResult.Fails);
        }

        [Fact]
        public void Run_FixPlusNew_ExitsOne()
        {
            var fixtures = new[] { "blocks" };
            var options = WriteBaseline(fixtures, (i, f) => ChangeTypeName(f));

            // run B: the typeName mismatch is gone (fixed), a parameter type mismatch is new; the count stays 1
            var result = DiffRun.Run(options, FakeDump(fixtures, (i, f) => ChangeParameterType(f)));

            Assert.Equal(1, result.Mismatches);
            Assert.Equal(1, result.ExitCode);
            var fixedEntry = Assert.Single(result.BaselineResult.Fixed);
            Assert.Equal("typeName", fixedEntry.Field);
            var added = Assert.Single(result.BaselineResult.New);
            Assert.Equal("INT_CHANGED", added.Old);
            Assert.NotEqual("typeName", added.Field);
            Assert.Equal("new", added.Baseline);

            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            var text = File.ReadAllText(md);
            int baseline = text.IndexOf("## Baseline", StringComparison.Ordinal);
            Assert.True(baseline > text.IndexOf("## Totals", StringComparison.Ordinal), "the Baseline section follows the totals");
            int newSection = text.IndexOf("### New\r\n", baseline, StringComparison.Ordinal);
            Assert.True(newSection > 0, "### New exists");
            int next = text.IndexOf("### ", newSection + 4, StringComparison.Ordinal);
            var listing = text.Substring(newSection, next - newSection);
            Assert.Contains(added.Field, listing);
            Assert.Contains("FUNCTION Blocks(n AS INT) AS INT", listing);

            // the new diffs by cause, inside the Baseline section, before the New listing
            int byCause = text.IndexOf("### New since baseline by cause", baseline, StringComparison.Ordinal);
            Assert.True(byCause > baseline && byCause < newSection, "### New since baseline by cause precedes ### New");
            Assert.Contains("| " + added.Cause + " | 1 |", text.Substring(byCause, newSection - byCause));
        }

        [Fact]
        public void Run_FilesGlob_ReportsNoFixedForOtherFiles()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var options = WriteBaseline(fixtures, (i, f) => ChangeTypeName(f));
            Assert.Equal(2, BaselineLines(options.BaselinePath, "M").Length);

            // only blocks runs; the crlf_umlaut entries are neither fixed nor stale, and an update keeps them
            options.FilesGlob = "**/blocks.prg";
            options.UpdateBaseline = true;
            var result = DiffRun.Run(options, FakeDump(new[] { "blocks" }, (i, f) => ChangeTypeName(f)));

            Assert.Equal(1, result.Files);
            Assert.Equal(0, result.ExitCode);
            Assert.Empty(result.BaselineResult.Fixed);
            Assert.Empty(result.BaselineResult.StaleFiles);
            Assert.Equal(2, BaselineLines(options.BaselinePath, "M").Length);
            Assert.Equal(2, BaselineLines(options.BaselinePath, "F").Length);
        }

        [Fact]
        public void Run_CrashedFile_KeepsBaselineEntries()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var options = WriteBaseline(fixtures, (i, f) => ChangeTypeName(f));
            var blocks = Corpus.ToRelative(Fixture("blocks"));
            string[] BlocksLines() => File.ReadAllText(options.BaselinePath).Split('\n').Where(l => l.Contains("\t" + blocks + "\t")).ToArray();
            var before = BlocksLines();
            Assert.Equal(2, before.Length); // its F and M line

            // blocks: no old dump (old-side crash); an update must keep its entries verbatim
            options.UpdateBaseline = true;
            var result = DiffRun.Run(options, FakeDump(fixtures, (i, f) => i == 0 ? null : ChangeTypeName(f)));

            Assert.Equal(1, result.ExitCode);
            Assert.Empty(result.BaselineResult.Fixed);
            Assert.Empty(result.BaselineResult.StaleFiles);
            Assert.Empty(result.BaselineResult.New);
            Assert.Equal(new[] { blocks }, result.NotComparedFiles);
            Assert.All(result.Diffs.Where(d => d.File == blocks), d => Assert.Null(d.Baseline));
            Assert.Equal(before, BlocksLines());

            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            Assert.Contains("| Not compared (crash) | 1 |", File.ReadAllText(md));
        }

        [Fact]
        public void IsRemovedCandidate_OnlyForCoveredCorpusFiles()
        {
            const string path = "src/Runtime/XSharp.Core/Functions/Array.prg";
            Assert.False(DiffRun.IsRemovedCandidate(new DiffRunOptions { SourceFiles = new[] { path } }, path));
            Assert.True(DiffRun.IsRemovedCandidate(new DiffRunOptions(), path));
            Assert.True(DiffRun.IsRemovedCandidate(new DiffRunOptions { FilesGlob = "src/Runtime/XSharp.Core/**" }, path));
            Assert.False(DiffRun.IsRemovedCandidate(new DiffRunOptions { FilesGlob = "src/Runtime/VOSDK/**" }, path));
        }

        [Fact]
        public void Run_UpdateBaseline_WithoutAccept_KeepsFailing()
        {
            var fixtures = new[] { "blocks" };
            var options = WriteBaseline(fixtures, (i, f) => ChangeTypeName(f));
            Func<int, IdeFile, IdeFile?> both = (i, f) => ChangeParameterType(ChangeTypeName(f));

            options.UpdateBaseline = true;
            var result = DiffRun.Run(options, FakeDump(fixtures, both));
            Assert.Equal(1, result.ExitCode);
            Assert.Single(result.BaselineResult.New);
            Assert.Single(BaselineLines(options.BaselinePath, "M"));

            options.AcceptGlob = "**/blocks.prg";
            result = DiffRun.Run(options, FakeDump(fixtures, both));
            Assert.Equal(0, result.ExitCode);
            Assert.Empty(result.BaselineResult.New);
            Assert.Equal(2, BaselineLines(options.BaselinePath, "M").Length);
        }

        [Fact]
        public void Report_ContainsSections()
        {
            var fixtures = new[] { "blocks" };
            var result = DiffRun.Run(Options(fixtures), FakeDump(fixtures, (i, f) => ChangeTypeName(f)));
            var md = Path.Combine(_work, "report.md");
            var json = Path.Combine(_work, "report.json");
            ReportWriter.WriteMarkdown(result, md);
            ReportWriter.WriteJson(result, json);

            var text = File.ReadAllText(md);
            Assert.Contains("## Totals", text);
            Assert.Contains("## Baseline", text);
            Assert.Contains("## Unsupported constructs", text);
            Assert.Contains("## Mismatches by field", text);
            Assert.Contains("## Unused allowlist entries", text);
            int causes = text.IndexOf("## Mismatches by cause", StringComparison.Ordinal);
            Assert.True(causes > text.IndexOf("## Baseline", StringComparison.Ordinal), "the cause table follows the Baseline section");
            Assert.True(causes < text.IndexOf("## Crashes", StringComparison.Ordinal), "the cause table precedes the crashes");
            Assert.Contains("| unattributed | 1 | 100.0 % | Entities Value typeName Function (1) |", text);
            Assert.Contains("Excluded fields: Dialect, GenericArgs, DeclaringType, InitExit", text);
            Assert.Contains("C:\\fake\\XSharp.VSParser.dll", text);
            Assert.Contains("2026-10-11 18:28:01", text);
            // the mismatch with a source excerpt of the function header
            Assert.Contains("INT_CHANGED", text);
            Assert.Contains("FUNCTION Blocks(n AS INT) AS INT", text);

            using var doc = System.Text.Json.JsonDocument.Parse(File.ReadAllText(json));
            Assert.Equal(1, doc.RootElement.GetProperty("totals").GetProperty("Mismatch").GetInt32());
            var jsonMismatch = Assert.Single(doc.RootElement.GetProperty("diffs").EnumerateArray(), d => d.GetProperty("category").GetString() == "Mismatch");
            Assert.Equal("unattributed", jsonMismatch.GetProperty("cause").GetString());
            var baseline = doc.RootElement.GetProperty("baseline");
            Assert.Equal(0, baseline.GetProperty("fixed").GetArrayLength());
            Assert.Equal(0, baseline.GetProperty("unsupportedUp").GetArrayLength());
            Assert.Equal(0, baseline.GetProperty("unsupportedDown").GetArrayLength());
            Assert.Equal(Corpus.ToRelative(Fixture("blocks")), Assert.Single(baseline.GetProperty("staleFiles").EnumerateArray()).GetString());
        }

        private static IdeFile ChangeFirstFunction(IdeFile file)
        {
            var function = file.Entities.FirstOrDefault(e => e.Kind == "Function");
            if (function != null)
            {
                function.TypeName = function.TypeName + "_CHANGED";
            }
            return file;
        }

        private static List<string> DiffLines(DiffRunResult result)
        {
            return result.Diffs.Select(d => string.Join("\t", d.File, d.Area, d.Category, d.Rule, d.Key, d.Field, d.Old, d.New,
                d.AllowlistIndex?.ToString() ?? "", d.Baseline ?? "", d.Cause ?? "")).ToList();
        }

        [Fact]
        public void Run_ThreadsOneAndEight_IdenticalDiffs()
        {
            var fixtures = Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").Select(p => Path.GetFileNameWithoutExtension(p)!)
                .Where(n => File.Exists(Path.Combine(IdeGoldenTests.FixtureDir, "golden", n + ".old.json"))).OrderBy(n => n, StringComparer.Ordinal).ToArray();
            Assert.True(fixtures.Length > 4);

            DiffRunResult Run(int threads, string folder)
            {
                var options = Options(fixtures);
                options.OutDir = Path.Combine(_work, folder);
                options.Threads = threads;
                return DiffRun.Run(options, FakeDump(fixtures, (i, f) => ChangeFirstFunction(f)));
            }

            var one = Run(1, "t1");
            var eight = Run(8, "t8");

            Assert.Equal(1, one.Threads);
            Assert.Equal(8, eight.Threads);
            Assert.NotEmpty(one.Diffs);
            Assert.Equal(DiffLines(one), DiffLines(eight));
            Assert.Equal(one.Mismatches, eight.Mismatches);
            Assert.Equal(one.NewCrashes, eight.NewCrashes);
            for (int i = 0; i < fixtures.Length; i++)
            {
                var name = i.ToString("D5") + ".json";
                Assert.Equal(File.ReadAllBytes(Path.Combine(_work, "t1", "new", name)), File.ReadAllBytes(Path.Combine(_work, "t8", "new", name)));
            }
        }

        [Fact]
        public void Run_WhenEntry_AllowlistsOnlyAnchoredDiffs()
        {
            var fixtures = new[] { "end_lines" };
            var options = Options(fixtures);
            options.AllowlistPath = Path.Combine(_work, "when-allowlist.json");
            File.WriteAllText(options.AllowlistPath,
                "[ { \"files\": \"**\", \"area\": \"Entities\", \"field\": \"span.stop\", \"when\": [\"oldIsLastEntity\"], \"reason\": \"test\" } ]");

            // every old entity ends one character later than the new parser says
            var result = DiffRun.Run(options, FakeDump(fixtures, (i, f) =>
            {
                foreach (var e in f.Entities)
                {
                    e.Span!.Stop += 1;
                }
                return f;
            }));

            var stop = result.Diffs.Where(d => d.Area == IdeArea.Entities && d.Field == "span.stop").ToList();
            Assert.True(stop.Count > 1, "several entities differ");
            var allowlisted = Assert.Single(stop, d => d.Category == DiffCategory.Allowlisted);
            Assert.Contains("|Last|", allowlisted.Key);
            Assert.Equal(0, allowlisted.AllowlistIndex);
            Assert.All(stop.Where(d => d != allowlisted), d => Assert.Equal(DiffCategory.Mismatch, d.Category));
            Assert.Empty(result.UnusedAllowlistEntries);
        }

        [Fact]
        public void Run_WhenAllowlistedValueChange_ExitsOne()
        {
            var fixtures = new[] { "end_lines" };
            var options = Options(fixtures);
            options.AllowlistPath = Path.Combine(_work, "when-allowlist.json");
            File.WriteAllText(options.AllowlistPath,
                "[ { \"files\": \"**\", \"area\": \"Entities\", \"field\": \"span.stop\", \"when\": [\"oldIsLastEntity\"], \"reason\": \"test\" } ]");
            options.BaselinePath = Path.Combine(_work, "baseline.tsv");
            // every old entity ends `shift` characters later than the new parser says; Last() by `lastShift`
            Func<int, IdeFile, IdeFile?> Shift(int lastShift) => (i, f) =>
            {
                foreach (var e in f.Entities)
                {
                    e.Span!.Stop += e.Name == "Last" ? lastShift : 1;
                }
                return f;
            };

            // baseline: the when-allowlisted diff is frozen as an A line, the others are M lines
            options.UpdateBaseline = true;
            var first = DiffRun.Run(options, FakeDump(fixtures, Shift(1)));
            Assert.Equal(0, first.ExitCode);
            var aLine = Assert.Single(BaselineLines(options.BaselinePath, "A"));
            Assert.Contains("|Last|", aLine);
            Assert.Equal(first.Mismatches, BaselineLines(options.BaselinePath, "M").Length);
            var frozen = Assert.Single(first.Diffs, d => d.Category == DiffCategory.Allowlisted);
            Assert.True(frozen.Frozen);
            Assert.Equal("known", frozen.Baseline);

            // the old/new pair of Last()'s end changes (here through the fake old side): still allowlisted, but no longer the frozen value
            options.UpdateBaseline = false;
            var result = DiffRun.Run(options, FakeDump(fixtures, Shift(2)));
            Assert.Equal(1, result.ExitCode);
            var changed = Assert.Single(result.BaselineResult.ChangedAllowlisted);
            Assert.Equal(DiffCategory.Allowlisted, changed.Category);
            Assert.Equal("changed", changed.Baseline);
            Assert.Empty(result.BaselineResult.Changed);
            Assert.Empty(result.BaselineResult.New);
            Assert.Empty(result.BaselineResult.NewAllowlisted);

            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            var text = File.ReadAllText(md);
            Assert.Contains("| Changed (allowlisted, frozen) | 1 |", text);
            int section = text.IndexOf("### Changed (allowlisted, frozen)", StringComparison.Ordinal);
            Assert.True(section > 0, "### Changed (allowlisted, frozen) exists");
            Assert.Contains("PROCEDURE Last()", text.Substring(section));
        }

        [Fact]
        public void Run_AttributionError_KeepsDiffsAndExitCode()
        {
            // the old dump's locals list of the function is JSON null: the comparer reads it as "no locals" (the new locals
            // are ExtraInNew mismatches), but the attribution's local lookup (IdeLookup.Local, LINQ over the list) throws on it
            var fixtures = new[] { "blocks" };
            var golden = Golden("blocks");
            var owner = Assert.Single(golden.LocalsByEntity, p => p.Value.Count > 0).Key;
            string Raw(int i, string path)
            {
                var w = new StringWriter();
                IdeJson.Write(golden, w);
                var node = System.Text.Json.Nodes.JsonNode.Parse(w.ToString())!;
                node["localsByEntity"]![owner] = null;
                return node.ToJsonString();
            }

            var result = DiffRun.Run(Options(fixtures), FakeDump(fixtures, raw: Raw));

            Assert.Equal(0, result.Crashes);
            Assert.Equal(0, result.ComparerCrashes);
            Assert.Equal(0, result.ExitCode);
            var mismatches = result.Diffs.Where(d => d.Category == DiffCategory.Mismatch).ToList();
            Assert.NotEmpty(mismatches);
            Assert.All(mismatches, d => Assert.Equal("attribution-error", d.Cause));
            var error = Assert.Single(result.AttributionErrors);
            Assert.Equal(Corpus.ToRelative(Fixture("blocks")), error.Path);
            Assert.StartsWith("System.ArgumentNullException:", error.Message);

            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            var text = File.ReadAllText(md);
            int causes = text.IndexOf("## Mismatches by cause", StringComparison.Ordinal);
            var section = text.Substring(causes, text.IndexOf("## Crashes", StringComparison.Ordinal) - causes);
            Assert.Contains("| attribution-error | " + mismatches.Count + " |", section);
            Assert.Contains("Attribution errors:", section);
            Assert.Contains("`" + error.Path + "`: System.ArgumentNullException", section);
        }

        // ---- oracle C1 (spec 2.2): the V lines ----

        /// <summary>IdeFixtures\oracle_gap.prg: ANTLR accepts its prefix range a[..2], the new parser reports an error (OracleTests.NewParserGap_Disagrees).</summary>
        private const string OracleGap = "oracle_gap";

        /// <summary>
        /// A baseline over <paramref name="fixtures"/> written without the oracle (--no-oracle --update-baseline): the files have
        /// F lines and are no longer stale, but there is no V line.
        /// </summary>
        private DiffRunOptions WriteBaselineWithoutOracle(string[] fixtures)
        {
            var options = Options(fixtures);
            options.BaselinePath = Path.Combine(_work, "baseline.tsv");
            options.UpdateBaseline = true;
            options.NoOracle = true;
            Assert.Equal(0, DiffRun.Run(options, FakeDump(fixtures)).ExitCode);
            Assert.Empty(BaselineLines(options.BaselinePath, "V"));
            options.UpdateBaseline = false;
            options.NoOracle = false;
            return options;
        }

        [Fact]
        public void Oracle_NewDisagreement_ExitsOne()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var options = WriteBaselineWithoutOracle(fixtures);
            var gap = Corpus.ToRelative(Fixture(OracleGap));

            var result = DiffRun.Run(options, FakeDump(fixtures));

            Assert.Equal(0, result.Crashes);
            Assert.False(result.BaselineResult.Fails, "the M/A/U lines are unchanged");
            Assert.Equal(1, result.ExitCode);
            Assert.Equal(new[] { (gap, "ok", "error") }, result.OracleClassification.New);
            Assert.Empty(result.OracleClassification.Changed);
            Assert.Empty(result.OracleClassification.Fixed);
            // one oracle result per file, in corpus order
            Assert.Equal(fixtures.Select(f => Corpus.ToRelative(Fixture(f))), result.Oracle.Select(o => o.Path));
            var entry = result.Oracle[1];
            Assert.Equal(OracleVerdict.Ok, entry.Result.Antlr);
            Assert.Equal(OracleVerdict.Error, entry.Result.New);
            Assert.Null(entry.AllowlistIndex);

            var md = Path.Combine(_work, "report.md");
            var json = Path.Combine(_work, "report.json");
            ReportWriter.WriteMarkdown(result, md);
            ReportWriter.WriteJson(result, json);
            var text = File.ReadAllText(md);
            int oracle = text.IndexOf("## Oracle", StringComparison.Ordinal);
            Assert.True(oracle > text.IndexOf("## Baseline", StringComparison.Ordinal), "the Oracle section follows the Baseline section");
            var section = text.Substring(oracle, text.IndexOf("## Mismatches by cause", StringComparison.Ordinal) - oracle);
            Assert.Contains("| ok | error | 1 |", section);
            Assert.Contains("| ok | ok | 1 |", section);
            int newList = section.IndexOf("### New\r\n", StringComparison.Ordinal);
            Assert.True(newList > 0, "### New exists in the Oracle section");
            // the file with its verdicts and its first source line
            Assert.Contains("`" + gap + "`: antlr ok, new error", section.Substring(newList));
            Assert.Contains("// dialect: Core", section.Substring(newList));
            Assert.Contains("| One side only | 1 |", section);

            using var doc = System.Text.Json.JsonDocument.Parse(File.ReadAllText(json));
            var verdicts = doc.RootElement.GetProperty("oracle").EnumerateArray().ToList();
            Assert.Equal(2, verdicts.Count);
            Assert.Equal(gap, verdicts[1].GetProperty("file").GetString());
            Assert.Equal("ok", verdicts[1].GetProperty("antlr").GetString());
            Assert.Equal("error", verdicts[1].GetProperty("new").GetString());
            Assert.Equal(System.Text.Json.JsonValueKind.Null, verdicts[1].GetProperty("antlrFirstError").ValueKind);
            Assert.Equal(System.Text.Json.JsonValueKind.Number, verdicts[1].GetProperty("newFirstError").ValueKind);
            Assert.Equal(System.Text.Json.JsonValueKind.Null, verdicts[1].GetProperty("allowlistIndex").ValueKind);
            var baselineOracle = doc.RootElement.GetProperty("baseline").GetProperty("oracle");
            Assert.Equal(gap, Assert.Single(baselineOracle.GetProperty("new").EnumerateArray()).GetProperty("file").GetString());
            Assert.Equal(0, baselineOracle.GetProperty("changed").GetArrayLength());
            Assert.Equal(0, baselineOracle.GetProperty("fixed").GetArrayLength());
        }

        [Fact]
        public void Oracle_KnownDisagreement_ExitsZero()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var options = WriteBaselineWithoutOracle(fixtures);
            var gap = Corpus.ToRelative(Fixture(OracleGap));

            // without --accept the new V line is not taken over: the run keeps failing
            options.UpdateBaseline = true;
            Assert.Equal(1, DiffRun.Run(options, FakeDump(fixtures)).ExitCode);
            Assert.Empty(BaselineLines(options.BaselinePath, "V"));

            options.AcceptGlob = "**";
            var accepted = DiffRun.Run(options, FakeDump(fixtures));
            Assert.Equal(0, accepted.ExitCode);
            Assert.Equal(new[] { "V\t" + gap + "\tok\terror" }, BaselineLines(options.BaselinePath, "V"));

            options.UpdateBaseline = false;
            options.AcceptGlob = null;
            var result = DiffRun.Run(options, FakeDump(fixtures));
            Assert.Equal(0, result.ExitCode);
            Assert.False(result.OracleClassification.Fails);
            Assert.Empty(result.OracleClassification.Fixed);
        }

        [Fact]
        public void Oracle_Allowlisted_NotInBaseline()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var options = Options(fixtures);
            options.BaselinePath = Path.Combine(_work, "baseline.tsv");
            options.OracleAllowlistPath = Path.Combine(_work, "oracle-allowlist.json");
            File.WriteAllText(options.OracleAllowlistPath,
                "[ { \"files\": \"**/never.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"unused\" },\n" +
                "  { \"files\": \"**/oracle_gap.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"test: the prefix range is a gap\" } ]");
            options.UpdateBaseline = true;
            options.AcceptGlob = "**";

            var result = DiffRun.Run(options, FakeDump(fixtures));

            Assert.Equal(0, result.ExitCode);
            Assert.Empty(BaselineLines(options.BaselinePath, "V"));
            Assert.Equal(1, result.Oracle[1].AllowlistIndex);
            Assert.Equal(new[] { 0 }, result.UnusedOracleAllowlistEntries);

            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            var text = File.ReadAllText(md);
            var section = text.Substring(text.IndexOf("## Oracle", StringComparison.Ordinal));
            Assert.Contains("| Allowlisted | 1 |", section);
            Assert.Contains("**/never.prg", section);
        }

        [Fact]
        public void NoOracle_LeavesVLines()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var options = WriteBaselineWithoutOracle(fixtures);
            var blocks = Corpus.ToRelative(Fixture("blocks"));
            var gap = Corpus.ToRelative(Fixture(OracleGap));
            // a V line for blocks, whose verdicts agree: a run with the oracle would report it fixed and an update would drop it
            var baseline = Baseline.Load(options.BaselinePath);
            baseline.Verdicts[blocks] = ("error", "ok");
            baseline.Verdicts[gap] = ("ok", "error");
            baseline.Save(options.BaselinePath);
            var before = BaselineLines(options.BaselinePath, "V");
            Assert.Equal(2, before.Length);

            options.NoOracle = true;
            options.UpdateBaseline = true;
            var result = DiffRun.Run(options, FakeDump(fixtures));

            Assert.Equal(0, result.ExitCode);
            Assert.Null(result.OracleClassification);
            Assert.Empty(result.Oracle);
            Assert.Equal(before, BaselineLines(options.BaselinePath, "V"));

            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            Assert.Contains("Not run (--no-oracle)", File.ReadAllText(md));
        }

        [Fact]
        public void Oracle_Exception_IsCrash()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var options = Options(fixtures);
            var blocks = Corpus.ToRelative(Fixture("blocks"));
            Func<string, string, string, OracleResult> oracle = (text, path, dialect) =>
            {
                if (path.EndsWith("blocks.prg", StringComparison.OrdinalIgnoreCase))
                {
                    throw new InvalidOperationException("boom");
                }
                return XsOracle.Check(text, path, dialect);
            };

            var result = DiffRun.Run(options, FakeDump(fixtures), oracle);

            var crash = Assert.Single(result.Diffs, d => d.Category == DiffCategory.Crash);
            Assert.Equal(blocks, crash.File);
            Assert.Equal("crash", crash.Field);
            Assert.Equal("oracle (XsOracle.Check): System.InvalidOperationException: boom", crash.Old);
            Assert.Equal(1, result.OracleCrashes);
            Assert.Equal(1, result.ExitCode);
            Assert.Equal(new[] { blocks }, result.NotComparedFiles);
            // the crashed file has no oracle result; the other file is checked
            Assert.Equal(new[] { Corpus.ToRelative(Fixture(OracleGap)) }, result.Oracle.Select(o => o.Path));

            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            Assert.Contains("- `" + blocks + "`: oracle (XsOracle.Check): System.InvalidOperationException: boom", File.ReadAllText(md));
        }

        /// <summary>
        /// A crashed file (here an old-side crash) is not compared: it is neither in the oracle verdicts (report.md
        /// table, report.json) nor does its disagreement mark an oracle allowlist entry as used.
        /// </summary>
        [Fact]
        public void CrashedFile_NotInOracleCounts()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var options = Options(fixtures);
            options.OracleAllowlistPath = Path.Combine(_work, "oracle-allowlist.json");
            File.WriteAllText(options.OracleAllowlistPath,
                "[ { \"files\": \"**/oracle_gap.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"test: the prefix range is a gap\" } ]");

            // the old dump at index 1 belongs to another file: an old-side crash for the gap fixture, whose oracle verdicts disagree
            var result = DiffRun.Run(options, FakeDump(fixtures, (i, f) => i == 1 ? Golden("blocks") : f));

            Assert.Equal(1, result.OldCrashes);
            Assert.Equal(new[] { Corpus.ToRelative(Fixture(OracleGap)) }, result.NotComparedFiles);
            Assert.Equal(new[] { Corpus.ToRelative(Fixture("blocks")) }, result.Oracle.Select(o => o.Path));
            Assert.Equal(new[] { 0 }, result.UnusedOracleAllowlistEntries);
            Assert.Empty(result.OracleClassification.New);

            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            var text = File.ReadAllText(md);
            var section = text.Substring(text.IndexOf("## Oracle", StringComparison.Ordinal));
            Assert.DoesNotContain("| Allowlisted | 1 |", section);
        }

        [Fact]
        public void Oracle_ThreadsDeterministic()
        {
            var fixtures = Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").Select(p => Path.GetFileNameWithoutExtension(p)!)
                .Where(n => File.Exists(Path.Combine(IdeGoldenTests.FixtureDir, "golden", n + ".old.json"))).OrderBy(n => n, StringComparer.Ordinal).ToArray();
            Assert.Contains(OracleGap, fixtures);

            string OracleJson(int threads, string folder)
            {
                var options = Options(fixtures);
                options.OutDir = Path.Combine(_work, folder);
                options.Threads = threads;
                var result = DiffRun.Run(options, FakeDump(fixtures));
                var json = Path.Combine(_work, folder + ".json");
                ReportWriter.WriteJson(result, json);
                using var doc = System.Text.Json.JsonDocument.Parse(File.ReadAllText(json));
                return doc.RootElement.GetProperty("oracle").GetRawText();
            }

            var one = OracleJson(1, "t1");
            var eight = OracleJson(8, "t8");
            Assert.Contains("\"error\"", one);
            Assert.Equal(one, eight);
        }

        [Fact]
        public void Run_ThreadsBelowOne_IsSetupError()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            options.Threads = 0;
            var ex = Record.Exception(() => DiffRun.Run(options, FakeDump(fixtures)));
            Assert.NotNull(ex);
            Assert.True(DiffRun.IsSetupError(ex!));
            Assert.Contains("Threads", ex!.Message);
        }

        /// <summary>
        /// A --no-oracle update drops a removed file's F line but keeps its V line. An oracle-on update drops a V line
        /// whose path has no F line, is not in the run and is covered by it (corpus run, --files glob matches); a --files run
        /// whose glob does not cover the path keeps it. The --files globs match no corpus file, so the runs compare nothing.
        /// </summary>
        [Fact]
        public void Oracle_OrphanVLineAfterNoOracleUpdate_IsDropped()
        {
            const string orphan = "src/NoSuchFolder/gone.prg";
            var baselinePath = Path.Combine(_work, "baseline.tsv");
            DiffRunOptions CorpusOptions(string glob, string folder) => new DiffRunOptions
            {
                FilesGlob = glob,
                AllowlistPath = IdeAdapterTests.AllowlistPath,
                BaselinePath = baselinePath,
                OracleAllowlistPath = Path.Combine(_work, "no-oracle-allowlist.json"),
                OutDir = Path.Combine(_work, folder),
                UpdateBaseline = true,
            };
            var baseline = new Baseline();
            baseline.Verdicts[orphan] = ("ok", "error");
            baseline.Save(baselinePath);

            // not covered: kept
            var other = DiffRun.Run(CorpusOptions("src/NoSuchOtherFolder/**", "other"), FakeDump(Array.Empty<string>()));
            Assert.Equal(0, other.Files);
            Assert.Equal(0, other.ExitCode);
            Assert.Equal(new[] { "V\t" + orphan + "\tok\terror" }, BaselineLines(baselinePath, "V"));

            // without the oracle: kept, even when covered
            var noOracle = CorpusOptions("src/NoSuchFolder/**", "no-oracle");
            noOracle.NoOracle = true;
            Assert.Equal(0, DiffRun.Run(noOracle, FakeDump(Array.Empty<string>())).ExitCode);
            Assert.Single(BaselineLines(baselinePath, "V"));

            // covered, with the oracle: dropped
            var covered = DiffRun.Run(CorpusOptions("src/NoSuchFolder/**", "covered"), FakeDump(Array.Empty<string>()));
            Assert.Equal(0, covered.ExitCode);
            Assert.Empty(BaselineLines(baselinePath, "V"));
        }

        // ---- scope classes and the gate view ----

        /// <summary>A function with a statement line the Ide mode cannot take: the new side reports an unsupported construct inside it.</summary>
        private const string UnsupportedSource =
            "// dialect: Core\r\nFUNCTION Gate1() AS INT\r\n    LOCAL n := 1 AS INT\r\n    ?? @@ nonsense ???\r\n    RETURN n\r\n";

        private string WriteSource(string name, string text)
        {
            var path = Path.Combine(_work, name);
            File.WriteAllText(path, text, new UTF8Encoding(false));
            return path;
        }

        /// <summary>
        /// A fake old dump for temporary sources: the adapter's own model of each file (so only <paramref name="mutate"/> differs
        /// from the new side), plus dump-info.json.
        /// </summary>
        private static Func<IReadOnlyList<(string Dialect, string Path)>, string, string> NewSideDump(string[] sources, Action<int, IdeFile> mutate)
        {
            return (list, outDir) =>
            {
                Assert.Equal(sources.Length, list.Count);
                Directory.CreateDirectory(outDir);
                for (int i = 0; i < list.Count; i++)
                {
                    var file = XsIdeAdapter.Build(File.ReadAllText(sources[i]), list[i].Path,
                        new IdeOptions { Dialect = list[i].Dialect, Blocks = true, Locals = true, SourcePath = sources[i] });
                    mutate(i, file);
                    var w = new StringWriter();
                    IdeJson.Write(file, w);
                    File.WriteAllText(Path.Combine(outDir, i.ToString("D5") + ".json"), w.ToString(), new UTF8Encoding(false));
                }
                File.WriteAllText(Path.Combine(outDir, "dump-info.json"), DumpInfoJson("C:\\\\fake", list.Count));
                return outDir;
            };
        }

        private static void ChangeFunctionTypeName(int index, IdeFile file)
        {
            var function = file.Entities.First(e => e.Kind == "Function");
            function.TypeName = function.TypeName + "_CHANGED";
        }

        private string WriteScope(string name, params string[] entries)
        {
            var path = Path.Combine(_work, name);
            File.WriteAllText(path, "[ " + string.Join(", ", entries) + " ]");
            return path;
        }

        private static string ScopeEntry(string files, string cls, string reason = "test") =>
            "{ \"files\": \"" + files + "\", \"class\": \"" + cls + "\", \"reason\": \"" + reason + "\" }";

        [Fact]
        public void Gate_InScopeUnsupported_Fails()
        {
            var source = WriteSource("gate_u.prg", UnsupportedSource);
            var options = OptionsFor(new[] { source });
            var result = DiffRun.Run(options, NewSideDump(new[] { source }, ChangeFunctionTypeName));

            var unsupported = result.Diffs.Where(d => d.Category == DiffCategory.Unsupported).ToList();
            Assert.NotEmpty(unsupported);
            Assert.All(unsupported, d => Assert.Equal(ScopeClass.InScope, d.Scope));
            Assert.Equal(unsupported.Count, result.Gate.InScopeUnsupported);
            Assert.False(result.Gate.Pass);
            // the plain run is unchanged (an empty baseline makes the file stale); --gate fails
            Assert.Equal(0, result.ExitCode);

            options.Gate = true;
            var gated = DiffRun.Run(options, NewSideDump(new[] { source }, ChangeFunctionTypeName));
            Assert.False(gated.Gate.Pass);
            Assert.Equal(1, gated.ExitCode);
        }

        [Fact]
        public void Gate_InScopeCascade_Fails()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            options.Gate = true;
            // the old side lacks the function: it is an Extra entity of the new side and its locals are a cascade
            var result = DiffRun.Run(options, FakeDump(fixtures, (i, f) =>
            {
                f.Entities.RemoveAll(e => e.Kind == "Function");
                f.LocalsByEntity.Clear();
                return f;
            }));

            Assert.Equal(0, result.Gate.InScopeUnsupported);
            Assert.Contains("cascade", result.Gate.InScopeMismatchByCause.Keys);
            Assert.DoesNotContain(result.Gate.InScopeMismatchByCause.Keys, c => c.StartsWith("xsparser:", StringComparison.Ordinal));
            Assert.False(result.Gate.Pass);
            Assert.Equal(1, result.ExitCode);
        }

        [Fact]
        public void Gate_UnattributedMismatch_FailsAndCleanFilePasses()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            options.Gate = true;
            var result = DiffRun.Run(options, FakeDump(fixtures, (i, f) => ChangeTypeName(f)));

            // an unattributed mismatch is not an xsparser:* cause
            Assert.Equal(new[] { "unattributed" }, result.Gate.InScopeMismatchByCause.Keys);
            Assert.False(result.Gate.Pass);

            // a file without any difference passes the gate
            var clean = DiffRun.Run(options, FakeDump(fixtures));
            Assert.Empty(clean.Gate.InScopeMismatchByCause);
            Assert.True(clean.Gate.Pass);
            Assert.Equal(0, clean.ExitCode);
        }

        /// <summary>
        /// The gate needs Gate C1, so a run without the oracle never passes it (the criteria alone would
        /// count in-scope V as 0), and a gate run with --no-oracle or --self-check is a usage error.
        /// </summary>
        [Fact]
        public void Gate_WithoutOracle_DoesNotPass()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            var withOracle = DiffRun.Run(options, FakeDump(fixtures));
            Assert.True(withOracle.Gate.OracleRan);
            Assert.True(withOracle.Gate.Pass);
            Assert.Equal("PASS", withOracle.Gate.Verdict);

            options.NoOracle = true;
            var result = DiffRun.Run(options, FakeDump(fixtures));
            Assert.False(result.Gate.OracleRan);
            Assert.Equal(0, result.Gate.InScopeV);
            Assert.False(result.Gate.Pass);
            Assert.Contains("oracle", result.Gate.Verdict);
            Assert.Equal(0, result.ExitCode);     // not a gate run: the exit code does not depend on it

            options.Gate = true;
            var ex = Assert.Throws<ArgumentException>(() => DiffRun.Run(options, FakeDump(fixtures)));
            Assert.True(DiffRun.IsSetupError(ex));
            options.NoOracle = false;
            options.SelfCheck = true;
            Assert.Throws<ArgumentException>(() => DiffRun.Run(options, FakeDump(fixtures)));
        }

        /// <summary>A gate run over a part of the corpus (--files) gives a partial verdict, never PASS.</summary>
        [Fact]
        public void Gate_FilesGlob_IsPartial()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var options = Options(fixtures);
            options.FilesGlob = "**/blocks.prg";
            options.Gate = true;

            var result = DiffRun.Run(options, FakeDump(new[] { "blocks" }));

            Assert.True(result.Gate.Partial);
            Assert.Equal(0, result.Gate.InScopeUnsupported + result.Gate.NonQuirkMismatches + result.Gate.InScopeV);
            Assert.False(result.Gate.Pass);
            Assert.StartsWith("PARTIAL", result.Gate.Verdict, StringComparison.Ordinal);
            Assert.Equal(1, result.ExitCode);
            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            Assert.Contains("| Gate | | PARTIAL", File.ReadAllText(md));
        }

        /// <summary>An explicitly given scope file that does not exist is a setup error, as the baseline.</summary>
        [Fact]
        public void ScopeFile_ExplicitButMissing_IsSetupError()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            options.ScopePath = Path.Combine(_work, "no-such-scope.json");

            var ex = Assert.Throws<InvalidOperationException>(() => DiffRun.Run(options, FakeDump(fixtures)));
            Assert.True(DiffRun.IsSetupError(ex));
            Assert.Contains("no-such-scope.json", ex.Message);
        }

        [Fact]
        public void Gate_ForeignUnsupported_Passes()
        {
            var foreign = WriteSource("gate_foreign.prg", UnsupportedSource);
            var clean = WriteSource("gate_clean.prg", "// dialect: Core\r\nFUNCTION Gate2() AS INT\r\n    RETURN 1\r\n");
            var options = OptionsFor(new[] { foreign, clean });
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/gate_foreign.prg", "foreign-dialect", "FoxPro script"));
            options.Gate = true;

            var result = DiffRun.Run(options, NewSideDump(new[] { foreign, clean }, (i, f) => { if (i == 0) ChangeFunctionTypeName(i, f); }));

            var unsupported = result.Diffs.Where(d => d.Category == DiffCategory.Unsupported).ToList();
            Assert.NotEmpty(unsupported);
            Assert.All(unsupported, d => Assert.Equal(ScopeClass.ForeignDialect, d.Scope));
            Assert.Equal(0, result.Gate.InScopeUnsupported);
            Assert.Equal(unsupported.Count, result.Gate.Foreign.U);
            Assert.Equal(0, result.Gate.Invalid.U);
            Assert.True(result.Gate.Pass);
            Assert.Equal(0, result.ExitCode);
            Assert.Equal("FoxPro script", result.FileScopes[Corpus.ToRelative(foreign)].Reason);
            Assert.Equal(ScopeClass.InScope, result.FileScopes[Corpus.ToRelative(clean)].Class);
        }

        [Fact]
        public void ForeignUnsupportedPlus_StillFails()
        {
            var foreign = WriteSource("gate_foreign.prg", UnsupportedSource);
            var options = OptionsFor(new[] { foreign });
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/gate_foreign.prg", "foreign-dialect"));
            options.BaselinePath = Path.Combine(_work, "baseline.tsv");
            options.UpdateBaseline = true;
            Assert.Equal(0, DiffRun.Run(options, NewSideDump(new[] { foreign }, ChangeFunctionTypeName)).ExitCode);

            // the frozen U line of the foreign file is one lower than what the run finds: unsupported+ fails the run, gate or not
            var baseline = Baseline.Load(options.BaselinePath);
            var key = Assert.Single(baseline.Unsupported.Keys);
            baseline.Unsupported.Remove(key);
            baseline.Save(options.BaselinePath);
            options.UpdateBaseline = false;
            options.Gate = true;
            var result = DiffRun.Run(options, NewSideDump(new[] { foreign }, ChangeFunctionTypeName));

            Assert.True(result.Gate.Pass, "a foreign-dialect file is outside the gate");
            Assert.NotEmpty(result.BaselineResult.UnsupportedUp);
            Assert.Equal(1, result.ExitCode);
        }

        [Fact]
        public void InvalidCode_OracleOkOk_Fails()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var blocks = Corpus.ToRelative(Fixture("blocks"));
            var options = Options(fixtures);
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/blocks.prg", "invalid-code", "a crash test"));
            Func<OracleVerdict, Func<string, string, string, OracleResult>> oracle = verdict => (text, path, dialect) =>
                new OracleResult { Antlr = verdict, New = verdict };

            // both parsers still reject the file: it stays invalid code
            var error = DiffRun.Run(options, FakeDump(fixtures), oracle(OracleVerdict.Error));
            Assert.Empty(error.Gate.StaleInvalidCode);
            Assert.Equal(0, error.ExitCode);
            Assert.Equal(ScopeClass.InvalidCode, error.FileScopes[blocks].Class);
            Assert.Equal("a crash test", error.FileScopes[blocks].Reason);

            // both parsers accept it now: the entry is stale and the run fails
            var ok = DiffRun.Run(options, FakeDump(fixtures), oracle(OracleVerdict.Ok));
            Assert.Equal(new[] { blocks }, ok.Gate.StaleInvalidCode);
            Assert.Equal(1, ok.ExitCode);
            Assert.True(ok.Gate.Pass, "the stale entry is its own failure, not a gate criterion");

            // the parsers disagree: also not error/error
            var disagree = DiffRun.Run(options, FakeDump(fixtures), (text, path, dialect) =>
                new OracleResult { Antlr = OracleVerdict.Error, New = OracleVerdict.Ok });
            Assert.Equal(new[] { blocks }, disagree.Gate.StaleInvalidCode);
            Assert.Equal(1, disagree.ExitCode);

            // without the oracle there is no verdict to check
            options.NoOracle = true;
            var none = DiffRun.Run(options, FakeDump(fixtures));
            Assert.Empty(none.Gate.StaleInvalidCode);
            Assert.Equal(0, none.ExitCode);
        }

        [Fact]
        public void InvalidCode_OracleDisagreement_CountsInTheInvalidClass()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var gap = Corpus.ToRelative(Fixture(OracleGap));
            var options = Options(fixtures);
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/oracle_gap.prg", "invalid-code"));
            options.Gate = true;

            var result = DiffRun.Run(options, FakeDump(fixtures));

            // the gap file disagrees (ANTLR ok, new error): a V line of the invalid class, not of the in-scope one
            Assert.Equal(1, result.Gate.Invalid.V);
            Assert.Equal(0, result.Gate.InScopeV);
            Assert.Equal(new[] { gap }, result.Gate.StaleInvalidCode);
        }

        [Fact]
        public void Gate_InScopeV_Fails()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var options = Options(fixtures);
            options.Gate = true;
            var result = DiffRun.Run(options, FakeDump(fixtures));

            Assert.Equal(1, result.Gate.InScopeV);
            Assert.False(result.Gate.Pass);
            Assert.Equal(1, result.ExitCode);

            // an oracle-allowlisted disagreement is not a V line
            options.OracleAllowlistPath = Path.Combine(_work, "oracle-allowlist.json");
            File.WriteAllText(options.OracleAllowlistPath,
                "[ { \"files\": \"**/oracle_gap.prg\", \"antlr\": \"ok\", \"new\": \"error\", \"reason\": \"test\" } ]");
            var allowed = DiffRun.Run(options, FakeDump(fixtures));
            Assert.Equal(0, allowed.Gate.InScopeV);
            Assert.True(allowed.Gate.Pass);
            Assert.Equal(0, allowed.ExitCode);

            // foreign files may keep their V line
            options.OracleAllowlistPath = Path.Combine(_work, "no-oracle-allowlist.json");
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/oracle_gap.prg", "foreign-dialect"));
            var foreign = DiffRun.Run(options, FakeDump(fixtures));
            Assert.Equal(0, foreign.Gate.InScopeV);
            Assert.Equal(1, foreign.Gate.Foreign.V);
            Assert.True(foreign.Gate.Pass);
        }

        [Fact]
        public void ScopeEntry_MatchingNothing_Fails()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/blocks.prg", "foreign-dialect"), ScopeEntry("**/no_such_file.prg", "invalid-code"));

            var result = DiffRun.Run(options, FakeDump(fixtures));

            Assert.Equal(new[] { 1 }, result.Gate.UnusedScopeEntries);
            Assert.Equal(1, result.ExitCode);
            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            Assert.Contains("**/no_such_file.prg", File.ReadAllText(md));
        }

        [Fact]
        public void ScopeEntry_UnusedInAPartialRun_IsOnlyReported()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var options = Options(fixtures);
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/crlf_umlaut.prg", "foreign-dialect", "other file"));
            // only blocks runs: the entry matches a file of the corpus, which this run did not see
            options.FilesGlob = "**/blocks.prg";

            var result = DiffRun.Run(options, FakeDump(new[] { "blocks" }));

            Assert.Empty(result.Gate.UnusedScopeEntries);
            Assert.Equal(new[] { 0 }, result.ScopeEntriesUnusedInRun);
            Assert.Equal(0, result.ExitCode);
            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            Assert.Contains("other file", File.ReadAllText(md));
        }

        [Fact]
        public void ScopeEntry_CommittedScopeInAFixtureRun_IsOnlyReported()
        {
            var fixtures = new[] { "blocks" };
            var options = Options(fixtures);
            Assert.Null(options.ScopePath);   // the committed scope.json

            var result = DiffRun.Run(options, FakeDump(fixtures));

            var committed = CorpusScope.Load(DiffRunOptions.DefaultScopePath);
            Assert.True(committed.Count > 0);
            Assert.Empty(result.Gate.UnusedScopeEntries);
            Assert.Equal(Enumerable.Range(0, committed.Count), result.ScopeEntriesUnusedInRun);
            Assert.Equal(0, result.ExitCode);
            var md = Path.Combine(_work, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            Assert.Contains("FoxProClassMembers", File.ReadAllText(md));
        }

        [Fact]
        public void InvalidCode_PartialRun_DoesNotFailOnFilesItDidNotSee()
        {
            var fixtures = new[] { "blocks", "crlf_umlaut" };
            var options = Options(fixtures);
            // crlf_umlaut is listed as invalid code, but the run only compares blocks: no verdict, no stale entry
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/crlf_umlaut.prg", "invalid-code"));
            options.FilesGlob = "**/blocks.prg";

            var result = DiffRun.Run(options, FakeDump(new[] { "blocks" }));

            Assert.Empty(result.Gate.StaleInvalidCode);
            Assert.Empty(result.Gate.UnusedScopeEntries);
            Assert.Equal(0, result.ExitCode);
        }

        [Fact]
        public void Report_GateView_SectionAndJson()
        {
            var source = WriteSource("gate_u.prg", UnsupportedSource);
            var fixtures = new[] { "blocks", OracleGap };
            var paths = new[] { source }.Concat(fixtures.Select(Fixture)).ToArray();
            var options = OptionsFor(paths);
            options.ScopePath = WriteScope("scope.json", ScopeEntry("**/gate_u.prg", "foreign-dialect", "FoxPro script"));
            options.Gate = true;
            var result = DiffRun.Run(options, NewSideDump(paths, (i, f) => { if (i == 0) ChangeFunctionTypeName(i, f); }));
            var md = Path.Combine(_work, "report.md");
            var json = Path.Combine(_work, "report.json");
            ReportWriter.WriteMarkdown(result, md);
            ReportWriter.WriteJson(result, json);

            var text = File.ReadAllText(md);
            int oracle = text.IndexOf("## Oracle", StringComparison.Ordinal);
            int gate = text.IndexOf("## Gate view", StringComparison.Ordinal);
            Assert.True(gate > oracle, "the Gate view follows the Oracle section");
            Assert.True(gate < text.IndexOf("## Mismatches by cause", StringComparison.Ordinal), "the Gate view precedes the cause table");
            var section = text.Substring(gate, text.IndexOf("## Mismatches by cause", StringComparison.Ordinal) - gate);
            Assert.Contains("| foreign-dialect |", section);
            Assert.Contains("| in-scope |", section);
            Assert.Contains("| invalid-code |", section);
            Assert.Contains("FAIL", section);   // the oracle gap file is an in-scope V line

            using var doc = System.Text.Json.JsonDocument.Parse(File.ReadAllText(json));
            var g = doc.RootElement.GetProperty("gate");
            Assert.Equal(0, g.GetProperty("inScopeUnsupported").GetInt32());
            Assert.Equal(1, g.GetProperty("inScopeV").GetInt32());
            Assert.True(g.GetProperty("foreign").GetProperty("U").GetInt32() > 0);
            Assert.Equal(0, g.GetProperty("invalid").GetProperty("M").GetInt32());
            Assert.Equal(0, g.GetProperty("staleInvalidCode").GetArrayLength());
            Assert.Equal(0, g.GetProperty("unusedScopeEntries").GetArrayLength());
            Assert.Equal(0, g.GetProperty("inScopeMismatchByCause").EnumerateObject().Count());
            Assert.False(g.GetProperty("pass").GetBoolean());
            // every diff row and every oracle row carries its scope class
            var diffs = doc.RootElement.GetProperty("diffs").EnumerateArray().ToList();
            Assert.All(diffs, d => Assert.True(d.TryGetProperty("scope", out _)));
            Assert.All(diffs.Where(d => d.GetProperty("file").GetString()!.EndsWith("gate_u.prg", StringComparison.Ordinal)),
                d => Assert.Equal("foreign-dialect", d.GetProperty("scope").GetString()));
            var rows = doc.RootElement.GetProperty("oracle").EnumerateArray().ToList();
            Assert.All(rows, r => Assert.True(r.TryGetProperty("scope", out _)));
            Assert.Equal("foreign-dialect", rows.Single(r => r.GetProperty("file").GetString()!.EndsWith("gate_u.prg", StringComparison.Ordinal)).GetProperty("scope").GetString());
            Assert.Equal("in-scope", rows.Single(r => r.GetProperty("file").GetString()!.EndsWith("blocks.prg", StringComparison.Ordinal)).GetProperty("scope").GetString());
        }

        /// <summary>A file whose oracle check crashed is not compared; an update keeps its V line verbatim.</summary>
        [Fact]
        public void Oracle_CrashedFile_KeepsVLineOnUpdate()
        {
            var fixtures = new[] { "blocks", OracleGap };
            var options = WriteBaselineWithoutOracle(fixtures);
            var blocks = Corpus.ToRelative(Fixture("blocks"));
            // blocks agrees (ok/ok): without the crash an update would drop this V line as fixed
            var baseline = Baseline.Load(options.BaselinePath);
            baseline.Verdicts[blocks] = ("error", "ok");
            baseline.Save(options.BaselinePath);
            var before = BaselineLines(options.BaselinePath, "V");
            Func<string, string, string, OracleResult> oracle = (text, path, dialect) =>
                path.EndsWith("blocks.prg", StringComparison.OrdinalIgnoreCase) ? throw new InvalidOperationException("boom") : XsOracle.Check(text, path, dialect);

            options.UpdateBaseline = true;
            options.AcceptGlob = "**";
            var result = DiffRun.Run(options, FakeDump(fixtures), oracle);

            Assert.Equal(1, result.ExitCode);
            Assert.Equal(new[] { blocks }, result.NotComparedFiles);
            Assert.Empty(result.OracleClassification.Fixed);
            var after = BaselineLines(options.BaselinePath, "V");
            Assert.Contains("V\t" + blocks + "\terror\tok", after);
            Assert.Equal(before.Single(l => l.Contains(blocks)), after.Single(l => l.Contains(blocks)));
        }
    }
}
