//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text.Json;
using XSharp.Syntax.Bench;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Runs MeasurementsTests alone: the memory figure is a whole-heap GC.GetTotalMemory delta, which tests running in parallel
    /// in the same process would disturb (they can free memory in between, a negative value was seen).
    /// </summary>
    [CollectionDefinition(nameof(MeasurementsCollection), DisableParallelization = true)]
    public class MeasurementsCollection
    {
    }

    /// <summary>Smoke test of the measurement driver (XSharpSyntax.Bench) on a small corpus.</summary>
    [Collection(nameof(MeasurementsCollection))]
    public class MeasurementsTests
    {
        /// <summary>The JSON fields of results.json that are required, as paths.</summary>
        private static readonly string[] RequiredFields =
        {
            "corpus.files",
            "corpus.lines",
            "fullParseMs.newParser",
            "fullParseMs.lexPlusXsParser",
            "fullParseMs.antlrPlusTransform",
            "incrementalMs10k.p50",
            "incrementalMs10k.p95",
            "incrementalMs10k.max",
            "fullReparseMs10k",
            "udcEditShare",
            "codeAnalysisLoadMs",
            "memoryPerKLineKB.newParser",
            "memoryPerKLineKB.xsParser",
            // like-for-like criterion 1 and real-code criterion 2
            "fullParseMs.newParserNet48",
            "fullParseMs.newParserNet9Stopwatch",
            "incrementalMsRealCorpus10k.p50",
            "incrementalMsRealCorpus10k.p95",
            "incrementalMsRealCorpus10k.max",
            "incrementalMsRealCorpus10k.edits",
        };

        [BaselineExeFact]
        public void Measurements_ProduceAllFields()
        {
            var smallCorpus = SmallCorpus();
            var outputFile = Path.Combine(Path.GetTempPath(), "xs-parser-spike-smoke-" + Guid.NewGuid().ToString("N") + ".json");
            try
            {
                var json = Measurements.Run(smallCorpus, MeasurementSettings.Smoke(outputFile));

                Assert.True(File.Exists(outputFile));
                Assert.Equal(json, File.ReadAllText(outputFile));
                using var doc = JsonDocument.Parse(json);
                foreach (var field in RequiredFields)
                {
                    var element = doc.RootElement;
                    foreach (var name in field.Split('.'))
                    {
                        Assert.True(element.TryGetProperty(name, out element), "missing field " + field);
                    }
                    Assert.Equal(JsonValueKind.Number, element.ValueKind);
                    Assert.True(element.GetDouble() > 0, field + " is " + element.GetDouble());
                }

                // the bench and every baseline child are opted out of EcoQoS and run on the bench's affinity mask.
                // The test host is not started with `start /affinity`, so this also covers the full-mask case.
                var machine = doc.RootElement.GetProperty("machine");
                var process = machine.GetProperty("process");
                Assert.True(process.GetProperty("ecoQosOptedOut").GetBoolean());
                var benchMask = process.GetProperty("affinityMask").GetString();
                var processes = doc.RootElement.GetProperty("processes");
                Assert.Equal(JsonValueKind.Array, processes.ValueKind);
                Assert.True(processes.GetArrayLength() > 0);
                foreach (var entry in processes.EnumerateArray())
                {
                    Assert.False(string.IsNullOrEmpty(entry.GetProperty("command").GetString()));
                    Assert.True(entry.GetProperty("exitedBeforePin").GetBoolean() || entry.GetProperty("affinityMask").GetString() == benchMask,
                        "child " + entry.GetProperty("command").GetString() + " is not on the bench's mask " + benchMask);
                    if (!entry.GetProperty("exitedBeforePin").GetBoolean())
                    {
                        Assert.True(entry.GetProperty("ecoQosOptedOut").GetBoolean());
                        Assert.Equal(benchMask, entry.GetProperty("reportedByChild").GetProperty("affinityMask").GetString());
                        Assert.True(entry.GetProperty("reportedByChild").GetProperty("ecoQosOptedOut").GetBoolean());
                    }
                }
                Assert.Equal("ok", doc.RootElement.GetProperty("processCheck").GetString());
                // the retained memory is measured in a fresh bench process, recorded like the other children
                Assert.Contains(processes.EnumerateArray(), e => e.GetProperty("command").GetString() == "retained-memory");

                // --all keeps newParser as it was and adds the editor pattern
                var keystroke = doc.RootElement.GetProperty("keystrokeNet48");
                Assert.True(keystroke.GetProperty("newParser").TryGetProperty("withChangedText", out _));
                Assert.Equal("fixed", keystroke.GetProperty("newParser").GetProperty("pattern").GetString());
                Assert.True(keystroke.GetProperty("newParserChained").GetProperty("edits").GetInt32() > 0);
            }
            finally
            {
                File.Delete(outputFile);
                var workDir = Path.ChangeExtension(outputFile, ".work");
                if (Directory.Exists(workDir))
                {
                    Directory.Delete(workDir, recursive: true);
                }
            }
        }

        /// <summary>--retained-memory measures the trees of a corpus list in a fresh bench process and reports its process state.</summary>
        [Fact]
        public void RetainedMemoryChild_ReportsBytesAndProcess()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-parser-retained-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var list = Path.Combine(dir, "corpus.txt");
                File.WriteAllLines(list, SmallCorpus().Take(2));

                var result = Measurements.RunRetainedMemoryChild(MeasurementSettings.Smoke(Path.Combine(dir, "out.json")), list);

                Assert.True(result["retainedBytes"]!.GetValue<long>() > 0);
                Assert.Equal(2, result["files"]!.GetValue<int>());
                Assert.True(result["lines"]!.GetValue<int>() > 0);
                Assert.False(string.IsNullOrEmpty(result["process"]!["affinityMask"]!.GetValue<string>()));
                Assert.Contains(result["process"]!["ecoQosOptedOut"]!.GetValueKind(), new[] { JsonValueKind.True, JsonValueKind.False });
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>A child that cannot measure stops the run with an error naming the child.</summary>
        [Fact]
        public void RetainedMemoryChild_MissingFile_Throws()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-parser-retained-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var list = Path.Combine(dir, "corpus.txt");
                File.WriteAllLines(list, new[] { Path.Combine(dir, "missing.prg") });

                var error = Assert.Throws<InvalidOperationException>(() => Measurements.RunRetainedMemoryChild(MeasurementSettings.Smoke(Path.Combine(dir, "out.json")), list));

                Assert.Contains("retained-memory", error.Message);
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// A chained edit whose position lies beyond the current text is clamped to its end instead of failing, and its
        /// undo removes the character there again. The clamping is a guard: the bench's lists come from the original
        /// text, which the undo restores after every edit, so they never reach it; this test constructs the case.
        /// </summary>
        [BaselineExeFact]
        public void KeystrokeChained_PositionBeyondText_IsClamped()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-parser-chained-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var core = string.Concat(Enumerable.Range(1, 10).Select(i => "FUNCTION F" + i + "() AS INT\r\n"));
                var vo = "FUNCTION G() AS INT\r\nRETURN 1\r\n";
                File.WriteAllText(Path.Combine(dir, "a.prg"), core);
                File.WriteAllText(Path.Combine(dir, "b.prg"), vo);
                var list = Path.Combine(dir, "edits.tsv");
                File.WriteAllText(list,
                    "doc\ta\t" + Path.Combine(dir, "a.prg") + "\tCore\t" + core.Length + "\r\n" +
                    "doc\tb\t" + Path.Combine(dir, "b.prg") + "\tVO\t" + vo.Length + "\r\n" +
                    "W\t0\t5\tx\r\n" +
                    "E\t0\t20\ty\r\n" +
                    "E\t0\t" + (core.Length + 100) + "\tz\r\n" +
                    "E\t1\t3\tq\r\n");
                var csv = Path.Combine(dir, "keystroke-new-chained.csv");

                var result = Measurements.RunNewKeystrokeChild(MeasurementSettings.Smoke(Path.Combine(dir, "out.json")), list, csv, chained: true);

                Assert.Equal("chained", result["pattern"]!.GetValue<string>());
                Assert.Equal(3, result["edits"]!.GetValue<int>());
                Assert.True(result["chainRestored"]!.GetValue<bool>());
                var lines = File.ReadAllLines(csv);
                Assert.Equal(4, lines.Length);
                // the clamped edit is recorded at the end of the text, which the undos keep at the original length
                Assert.Equal(core.Length.ToString(System.Globalization.CultureInfo.InvariantCulture), lines[2].Split(';')[2]);
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// A chained position between CR and LF goes in front of the CR, so the chained pattern has no edit an
        /// editor caret cannot make. Since the undo the earlier inserts no longer shift the text and the bench's lists
        /// (UniformEdits keeps them off that gap) never reach the rule; this list places the edit there itself.
        /// </summary>
        [BaselineExeFact]
        public void KeystrokeChained_PositionBetweenCrAndLf_MovesBeforeCr()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-parser-chained-crlf-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var core = string.Concat(Enumerable.Range(1, 10).Select(i => "FUNCTION F" + i + "() AS INT\r\n"));
                int lineStart = core.IndexOf('\n') + 1;
                File.WriteAllText(Path.Combine(dir, "a.prg"), core);
                var list = Path.Combine(dir, "edits.tsv");
                // lineStart - 1 is the LF of line 1: the position between its CR and LF
                File.WriteAllText(list,
                    "doc\ta\t" + Path.Combine(dir, "a.prg") + "\tCore\t" + core.Length + "\r\n" +
                    "E\t0\t0\ty\r\n" +
                    "E\t0\t" + (lineStart - 1) + "\tz\r\n");
                var csv = Path.Combine(dir, "keystroke-new-chained.csv");

                var result = Measurements.RunNewKeystrokeChild(MeasurementSettings.Smoke(Path.Combine(dir, "out.json")), list, csv, chained: true);

                var lines = File.ReadAllLines(csv);
                Assert.Equal(3, lines.Length);
                Assert.Equal((lineStart - 2).ToString(System.Globalization.CultureInfo.InvariantCulture), lines[2].Split(';')[2]);
                Assert.True(result["chainRestored"]!.GetValue<bool>());
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// The net48 children take lexer=native / lexer=antlr (the 7-parameter ParseText by reflection) in both patterns and
        /// complete their edits.
        /// </summary>
        [BaselineExeFact]
        public void KeystrokeChild_LexerArgument_Runs()
        {
            foreach (var nativeLexer in new[] { true, false })
            {
                foreach (var chained in new[] { true, false })
                {
                    RunKeystrokeChild(nativeLexer, chained);
                }
            }
        }

        private static void RunKeystrokeChild(bool nativeLexer, bool chained)
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-parser-lexer-arg-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var core = string.Concat(Enumerable.Range(1, 10).Select(i => "FUNCTION F" + i + "() AS INT\r\n"));
                File.WriteAllText(Path.Combine(dir, "a.prg"), core);
                var list = Path.Combine(dir, "edits.tsv");
                File.WriteAllText(list,
                    "doc\ta\t" + Path.Combine(dir, "a.prg") + "\tCore\t" + core.Length + "\r\n" +
                    "W\t0\t5\tx\r\n" +
                    "E\t0\t20\ty\r\n");
                var settings = MeasurementSettings.Smoke(Path.Combine(dir, "out.json"));
                settings.NativeLexer = nativeLexer;

                var result = Measurements.RunNewKeystrokeChild(settings, list, Path.Combine(dir, "keystroke.csv"), chained);

                Assert.Equal(1, result["edits"]!.GetValue<int>());
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// Every chained insert is undone untimed, so the next one starts from the original text again: the timed
        /// inserts of the chained pattern have exactly the positions of the fixed pattern, and the texts end as they began.
        /// </summary>
        [BaselineExeFact]
        public void KeystrokeChained_PositionsEqualFixed()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-parser-chained-equal-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var core = string.Concat(Enumerable.Range(1, 10).Select(i => "FUNCTION F" + i + "() AS INT\r\n"));
                var vo = "FUNCTION G() AS INT\r\n    LOCAL n AS INT\r\n    n := 1\r\nRETURN n\r\n";
                File.WriteAllText(Path.Combine(dir, "a.prg"), core);
                File.WriteAllText(Path.Combine(dir, "b.prg"), vo);
                var list = Path.Combine(dir, "edits.tsv");
                File.WriteAllText(list,
                    "doc\ta\t" + Path.Combine(dir, "a.prg") + "\tCore\t" + core.Length + "\r\n" +
                    "doc\tb\t" + Path.Combine(dir, "b.prg") + "\tVO\t" + vo.Length + "\r\n" +
                    "W\t0\t3\tw\r\n" +
                    "E\t0\t0\ta\r\n" +
                    "E\t0\t" + (core.Length / 2) + "\tb\r\n" +
                    "E\t0\t" + (core.Length - 2) + "\tc\r\n" +
                    "E\t0\t" + core.Length + "\td\r\n" +
                    "W\t1\t9\tx\r\n" +
                    "E\t1\t5\te\r\n" +
                    "E\t1\t" + vo.Length + "\tf\r\n");
                var settings = MeasurementSettings.Smoke(Path.Combine(dir, "out.json"));
                var fixedCsv = Path.Combine(dir, "keystroke-new.csv");
                var chainedCsv = Path.Combine(dir, "keystroke-new-chained.csv");

                Measurements.RunNewKeystrokeChild(settings, list, fixedCsv, chained: false);
                var chained = Measurements.RunNewKeystrokeChild(settings, list, chainedCsv, chained: true);

                var positions = new Func<string, string[]>(csv => File.ReadAllLines(csv).Skip(1).Select(l => l.Split(';')[2]).ToArray());
                Assert.Equal(6, positions(fixedCsv).Length);
                Assert.Equal(positions(fixedCsv), positions(chainedCsv));
                Assert.True(chained["chainRestored"]!.GetValue<bool>());
                Assert.Equal("insert-undo", chained["chainEdit"]!.GetValue<string>());
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// Breakdown over constructed rows (XsParserBaseline breakdown): an edit with collections in both calls counts
        /// once in gcEdits and once in each per-call count; one with a collection only in the diagnostics stays in
        /// withoutGcInReparse.
        /// </summary>
        [BaselineExeFact]
        public void KeystrokeBreakdown_CountsEachCallOnce()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-parser-breakdown-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var csv = Path.Combine(dir, "keystroke-new.csv");
                File.WriteAllText(csv,
                    "index;doc;position;ms;partMs;gen0;gen1;gen2;outcome;gen0d;gen1d;gen2d\r\n" +
                    "0;a;1;1.0;0.5;1;0;0;IncrementalMember;0;0;0\r\n" +
                    "1;a;2;1.0;0.5;2;1;0;IncrementalMember;1;0;0\r\n" +
                    "2;a;3;1.0;0.5;1;0;0;Incremental;1;0;0\r\n" +
                    "3;a;4;1.0;0.5;0;0;0;IncrementalMember;0;0;0\r\n");

                var result = Measurements.RunBreakdownChild(MeasurementSettings.Smoke(Path.Combine(dir, "out.json")), csv);

                void Counts(string field, int any, int gen0, int gen1, int gen2)
                {
                    Assert.Equal(any, result[field]!["any"]!.GetValue<int>());
                    Assert.Equal(gen0, result[field]!["gen0"]!.GetValue<int>());
                    Assert.Equal(gen1, result[field]!["gen1"]!.GetValue<int>());
                    Assert.Equal(gen2, result[field]!["gen2"]!.GetValue<int>());
                }
                Counts("gcEdits", 3, 3, 1, 0);
                Counts("gcEditsInReparse", 2, 2, 1, 0);
                Counts("gcEditsInDiagnostics", 2, 2, 0, 0);
                Assert.Equal(1, result["withoutGc"]!["edits"]!.GetValue<int>());
                Assert.Equal(2, result["withoutGcInReparse"]!["edits"]!.GetValue<int>());
                Assert.Equal(3, result["byOutcome"]!["IncrementalMember"]!["edits"]!.GetValue<int>());
                Assert.Equal(1, result["byOutcome"]!["Incremental"]!["edits"]!.GetValue<int>());
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>A CSV without the per-call columns (the old path's) is refused, not counted as zeros.</summary>
        [BaselineExeFact]
        public void KeystrokeBreakdown_OldCsv_Fails()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-parser-breakdown-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var csv = Path.Combine(dir, "keystroke.csv");
                File.WriteAllText(csv, "index;doc;position;ms;partMs;gen0;gen1;gen2;outcome\r\n0;a;1;1.0;0.5;1;0;0;\r\n");

                var error = Assert.Throws<InvalidOperationException>(() => Measurements.RunBreakdownChild(MeasurementSettings.Smoke(Path.Combine(dir, "out.json")), csv));

                Assert.Contains("gen0d", error.Message);
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// --keystroke-only writes the per-keystroke breakdown (by outcome, without a GC, GC counts) per
        /// document. With 50 edits per document a document may have no edit without a GC; then the distributions are zero.
        /// </summary>
        [BaselineExeFact]
        public void KeystrokeOnly_WritesBreakdown()
        {
            var outputFile = Path.Combine(Path.GetTempPath(), "xs-parser-keystroke-" + Guid.NewGuid().ToString("N") + ".json");
            try
            {
                var json = Measurements.RunKeystrokeOnly(SmallCorpus(), MeasurementSettings.Smoke(outputFile));

                Assert.Equal(json, File.ReadAllText(outputFile));
                using var doc = JsonDocument.Parse(json);
                Assert.Equal("ok", doc.RootElement.GetProperty("processCheck").GetString());
                Assert.True(doc.RootElement.GetProperty("processes").GetArrayLength() > 0);
                var settings = doc.RootElement.GetProperty("settings");
                Assert.Equal(50, settings.GetProperty("edits").GetInt32());
                Assert.Equal(10, settings.GetProperty("warmupEdits").GetInt32());
                Assert.True(File.Exists(settings.GetProperty("codeAnalysis").GetString()));
                // only the new parser runs; the affinity guard's counts are recorded
                Assert.False(doc.RootElement.GetProperty("keystrokeNet48").TryGetProperty("oldEditorPath", out _));
                Assert.True(doc.RootElement.GetProperty("affinityRepins").GetInt32() >= 0);
                Assert.True(doc.RootElement.GetProperty("machine").GetProperty("process").GetProperty("repins").GetInt32() >= 0);
                Assert.True(doc.RootElement.GetProperty("machine").GetProperty("process").GetProperty("reOptOuts").GetInt32() >= 0);
                foreach (var entry in doc.RootElement.GetProperty("processes").EnumerateArray())
                {
                    Assert.True(entry.GetProperty("repins").GetInt32() >= 0);
                    Assert.True(entry.GetProperty("reOptOuts").GetInt32() >= 0);
                }
                // the fixed-tree pattern (every edit on the original tree) and the editor pattern (chained)
                foreach (var (field, pattern, file) in new[] { ("newParser", "fixed", "keystroke-new.csv"), ("newParserChained", "chained", "keystroke-new-chained.csv") })
                {
                    var newParser = doc.RootElement.GetProperty("keystrokeNet48").GetProperty(field);
                    Assert.Equal(pattern, newParser.GetProperty("pattern").GetString());
                    Assert.Equal(100, newParser.GetProperty("edits").GetInt32());
                    AssertBreakdown(newParser, 100);
                    foreach (var name in new[] { "concat-core", "concat-vo" })
                    {
                        AssertBreakdown(newParser.GetProperty("perDoc").GetProperty(name), 50);
                    }

                    var csv = Path.Combine(Path.ChangeExtension(outputFile, ".work"), file);
                    var lines = File.ReadAllLines(csv);
                    Assert.Equal(101, lines.Length);
                    // the new columns are appended after outcome, so older readers of the CSV still work
                    Assert.EndsWith(";outcome;gen0d;gen1d;gen2d", lines[0]);
                }
                // the chained texts carry their change information to the incremental parser: not every edit is a full parse
                var chained = doc.RootElement.GetProperty("keystrokeNet48").GetProperty("newParserChained");
                Assert.Contains(chained.GetProperty("byOutcome").EnumerateObject(), o => o.Name != "FullParse" && o.Value.GetProperty("edits").GetInt32() > 0);
                // every insert is undone, so the chained texts end as they began; only the chained field says so
                Assert.Equal("insert-undo", chained.GetProperty("chainEdit").GetString());
                Assert.True(chained.GetProperty("chainRestored").GetBoolean());
                Assert.False(doc.RootElement.GetProperty("keystrokeNet48").GetProperty("newParser").TryGetProperty("chainEdit", out _));
                // the two keystroke children are told apart in processes
                var commands = doc.RootElement.GetProperty("processes").EnumerateArray().Select(e => e.GetProperty("command").GetString()).ToList();
                Assert.Contains("newkeystroke", commands);
                Assert.Contains("newkeystroke chain", commands);
                // the facade (XsIdeDocument.Update) on the insert-undo chain, reparse and adapter apart
                Assert.Contains("facadekeystroke", commands);
                var facade = doc.RootElement.GetProperty("keystrokeNet48").GetProperty("facadeChained");
                Assert.Equal(100, facade.GetProperty("edits").GetInt32());
                Assert.True(facade.GetProperty("chainRestored").GetBoolean());
                foreach (var name in new[] { "concat-core", "concat-vo" })
                {
                    var perDoc = facade.GetProperty("perDoc").GetProperty(name);
                    Assert.Equal(50, perDoc.GetProperty("edits").GetInt32());
                    Assert.True(perDoc.GetProperty("total").GetProperty("p95").GetDouble() >= perDoc.GetProperty("reparse").GetProperty("p95").GetDouble());
                    Assert.True(perDoc.GetProperty("adapter").GetProperty("p95").GetDouble() > 0);
                    Assert.True(perDoc.GetProperty("gcEdits").GetInt32() >= 0);
                    // the collections inside the adapter and the fragment-path parts
                    Assert.True(perDoc.GetProperty("adapterGcEdits").GetInt32() >= 0);
                    Assert.True(perDoc.GetProperty("parts").GetProperty("walk").GetProperty("p95").GetDouble() > 0);
                }
                var facadeCsv = File.ReadAllLines(Path.Combine(Path.ChangeExtension(outputFile, ".work"), "keystroke-facade.csv"));
                Assert.Equal(101, facadeCsv.Length);
                Assert.Equal("doc;reparseMs;adapterMs;totalMs;incremental;gen0;gen1;gen2;adapterGen0;adapterGen1;adapterGen2;built;linesMs;walkMs;buildMs;"
                    + "shiftMs;eofMs;pseudoJoinMs;entityJoinMs;followingRuleMs;blockJoinMs;unsupportedMs;commentSortMs", facadeCsv[0]);
            }
            finally
            {
                File.Delete(outputFile);
                var workDir = Path.ChangeExtension(outputFile, ".work");
                if (Directory.Exists(workDir))
                {
                    Directory.Delete(workDir, recursive: true);
                }
            }
        }

        private static void AssertBreakdown(JsonElement element, int expectedEdits)
        {
            int byOutcome = 0;
            foreach (var outcome in element.GetProperty("byOutcome").EnumerateObject())
            {
                byOutcome += outcome.Value.GetProperty("edits").GetInt32();
                Assert.True(outcome.Value.GetProperty("withChangedText").GetProperty("p95").GetDouble() > 0, outcome.Name);
                Assert.True(outcome.Value.GetProperty("withDiagnostics").GetProperty("p95").GetDouble() >= outcome.Value.GetProperty("withChangedText").GetProperty("p95").GetDouble());
            }
            Assert.Equal(expectedEdits, byOutcome);
            var withoutGc = element.GetProperty("withoutGc");
            var gcEdits = element.GetProperty("gcEdits");
            Assert.Equal(expectedEdits, withoutGc.GetProperty("edits").GetInt32() + gcEdits.GetProperty("any").GetInt32());
            foreach (var generation in new[] { "gen0", "gen1", "gen2" })
            {
                Assert.True(gcEdits.GetProperty("any").GetInt32() >= gcEdits.GetProperty(generation).GetInt32(), generation);
            }
            if (withoutGc.GetProperty("edits").GetInt32() == 0)
            {
                Assert.Equal(0, withoutGc.GetProperty("withChangedText").GetProperty("p95").GetDouble());
                Assert.Equal(0, withoutGc.GetProperty("withDiagnostics").GetProperty("p95").GetDouble());
            }

            // each collection is attributed to WithChangedText or GetParseDiagnostics; an edit with collections in
            // both calls counts in both, so the sum may exceed gcEdits.any but neither part may
            var inReparse = element.GetProperty("gcEditsInReparse");
            var inDiagnostics = element.GetProperty("gcEditsInDiagnostics");
            int anyGc = gcEdits.GetProperty("any").GetInt32();
            Assert.True(inReparse.GetProperty("any").GetInt32() <= anyGc);
            Assert.True(inDiagnostics.GetProperty("any").GetInt32() <= anyGc);
            Assert.True(inReparse.GetProperty("any").GetInt32() + inDiagnostics.GetProperty("any").GetInt32() >= anyGc);
            foreach (var generation in new[] { "gen0", "gen1", "gen2" })
            {
                Assert.True(inReparse.GetProperty("any").GetInt32() >= inReparse.GetProperty(generation).GetInt32(), generation);
                Assert.True(inDiagnostics.GetProperty("any").GetInt32() >= inDiagnostics.GetProperty(generation).GetInt32(), generation);
            }
            var withoutGcInReparse = element.GetProperty("withoutGcInReparse");
            Assert.Equal(expectedEdits, withoutGcInReparse.GetProperty("edits").GetInt32() + inReparse.GetProperty("any").GetInt32());
            Assert.True(withoutGcInReparse.GetProperty("edits").GetInt32() >= withoutGc.GetProperty("edits").GetInt32());
        }

        /// <summary>incremental.perDocument[] has file, p95Ms and p95MsWithDiagnostics for every document of the real-code edit set.</summary>
        [BaselineExeFact]
        public void PerDocumentP95_Present()
        {
            var outputFile = Path.Combine(Path.GetTempPath(), "xs-parser-perdoc-" + Guid.NewGuid().ToString("N") + ".json");
            try
            {
                var json = Measurements.Run(SmallCorpus(), MeasurementSettings.Smoke(outputFile));

                using var doc = JsonDocument.Parse(json);
                var perDocument = doc.RootElement.GetProperty("incremental").GetProperty("perDocument");
                Assert.Equal(JsonValueKind.Array, perDocument.ValueKind);
                Assert.True(perDocument.GetArrayLength() >= 2);
                foreach (var entry in perDocument.EnumerateArray())
                {
                    Assert.False(string.IsNullOrEmpty(entry.GetProperty("file").GetString()));
                    Assert.True(entry.GetProperty("edits").GetInt32() > 0);
                    Assert.True(entry.GetProperty("p95Ms").GetDouble() >= 0);
                    Assert.True(entry.GetProperty("p95MsWithDiagnostics").GetDouble() >= entry.GetProperty("p95Ms").GetDouble());
                }
            }
            finally
            {
                File.Delete(outputFile);
                var workDir = Path.ChangeExtension(outputFile, ".work");
                if (Directory.Exists(workDir))
                {
                    Directory.Delete(workDir, recursive: true);
                }
            }
        }

        [Fact]
        public void Generate10kFile_Has10000LinesAndParsesWithoutErrors()
        {
            foreach (var file in new[] { Generate10kFile.Plan(), Generate10kFile.SingleClass() })
            {
                Assert.Equal(10000, file.Lines);
                Assert.Equal(file.Text, file.Name == "single-class" ? Generate10kFile.SingleClass().Text : Generate10kFile.Plan().Text);
                Assert.NotEmpty(file.BodyLines);
                var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(file.Text), LanguageService.CodeAnalysis.XSharp.XSharpParseOptions.Default);
                Assert.Empty(tree.GetParseDiagnostics());
                Assert.Equal(file.Name == "single-class" ? 1 : 200, tree.Root.Members.Count);
            }
        }

        // ------------------------------------------------------------ CheckProcesses (processCheck of results.json)

        private static System.Text.Json.Nodes.JsonObject ProcessEntry(string command, string mask = "0xFFFF", bool optedOut = true, bool exitedBeforePin = false,
            string? reportedMask = "0xFFFF", bool reportedOptedOut = true)
        {
            return new System.Text.Json.Nodes.JsonObject
            {
                ["command"] = command,
                ["affinityMask"] = mask,
                ["ecoQosOptedOut"] = optedOut,
                ["exitedBeforePin"] = exitedBeforePin,
                ["reportedByChild"] = new System.Text.Json.Nodes.JsonObject
                {
                    ["affinityMask"] = reportedMask,
                    ["ecoQosOptedOut"] = reportedOptedOut,
                },
            };
        }

        [Fact]
        public void CheckProcesses_AllGood_IsOk()
        {
            var entries = new[] { ProcessEntry("full"), ProcessEntry("udc") };

            Assert.Equal("ok", Measurements.CheckProcesses(entries, "0xFFFF"));
        }

        [Fact]
        public void CheckProcesses_NoEntries_IsOk()
        {
            Assert.Equal("ok", Measurements.CheckProcesses(Array.Empty<System.Text.Json.Nodes.JsonObject>(), "0xFFFF"));
        }

        [Fact]
        public void CheckProcesses_MaskDiffers_NamesTheCommand()
        {
            var entries = new[] { ProcessEntry("full"), ProcessEntry("load", mask: "0xFFFFF") };

            var result = Measurements.CheckProcesses(entries, "0xFFFF");

            Assert.StartsWith("mismatch: ", result);
            Assert.Contains("load affinity 0xFFFFF (bench 0xFFFF)", result);
            Assert.DoesNotContain("full", result);
        }

        [Fact]
        public void CheckProcesses_NotOptedOut_IsMismatch()
        {
            var result = Measurements.CheckProcesses(new[] { ProcessEntry("full", optedOut: false) }, "0xFFFF");

            Assert.StartsWith("mismatch: ", result);
            Assert.Contains("full not opted out of EcoQoS", result);
        }

        [Fact]
        public void CheckProcesses_ChildReportsOtherMaskOrNoOptOut_IsMismatch()
        {
            var entries = new[]
            {
                ProcessEntry("full", reportedMask: "0xFFFFF"),
                ProcessEntry("udc", reportedOptedOut: false),
                ProcessEntry("load", reportedMask: null),
            };

            var result = Measurements.CheckProcesses(entries, "0xFFFF");

            Assert.Contains("full reports affinity 0xFFFFF (bench 0xFFFF)", result);
            Assert.Contains("udc reports it is not opted out of EcoQoS", result);
            Assert.Contains("load reports affinity none (bench 0xFFFF)", result);
        }

        [Fact]
        public void CheckProcesses_ExitedBeforePin_IsSkipped()
        {
            // a child that was gone before the pin has no mask and no opt-out to compare: it must not make the run a mismatch
            var gone = ProcessEntry("udc", mask: "0x0", optedOut: false, exitedBeforePin: true, reportedMask: null, reportedOptedOut: false);

            Assert.Equal("ok", Measurements.CheckProcesses(new[] { ProcessEntry("full"), gone }, "0xFFFF"));
        }

        [Fact]
        public void CheckProcesses_SeveralProblems_AreJoined()
        {
            var entries = new[] { ProcessEntry("full", mask: "0x1"), ProcessEntry("udc", optedOut: false) };

            var result = Measurements.CheckProcesses(entries, "0xFFFF");

            Assert.Contains("full affinity 0x1 (bench 0xFFFF)", result);
            Assert.Contains("udc not opted out of EcoQoS", result);
            Assert.Contains("; ", result);
        }

        /// <summary>A mask that cannot be applied must not start a run with a guard for it.</summary>
        [Fact]
        public void Run_UnappliableAffinityMask_ThrowsBeforeMeasuring()
        {
            // a bit above the system mask cannot be applied; Run must fail at StartGuard, before it reads any file or writes the output
            long system = ProcessQos.SystemAffinityMask();
            int highest = 63 - System.Numerics.BitOperations.LeadingZeroCount((ulong)system);
            if (highest >= 62)
            {
                return;
            }
            var outputFile = Path.Combine(Path.GetTempPath(), "xs-parser-spike-nopin-" + Guid.NewGuid().ToString("N") + ".json");
            var settings = MeasurementSettings.Smoke(outputFile);
            settings.AffinityMask = 1L << (highest + 1);

            Assert.Throws<InvalidOperationException>(() => Measurements.Run(new List<string>(), settings));
            Assert.False(File.Exists(outputFile));
        }

        /// <summary>
        /// A few Core and VO corpus files; the CompilerTests files are ones with preprocessor directives, so the UDC
        /// edit share of the small corpus is not 0.
        /// </summary>
        private static IReadOnlyList<string> SmallCorpus()
        {
            var files = Corpus.Files();
            var compilerTests = files
                .Where(f => Corpus.ToRelative(f).StartsWith("src/CompilerTests/", StringComparison.OrdinalIgnoreCase))
                .Where(f => File.ReadAllText(f).Contains("#define", StringComparison.OrdinalIgnoreCase))
                .Take(6);
            var runtime = files
                .Where(f => Corpus.ToRelative(f).StartsWith("src/Runtime/XSharp.Core/", StringComparison.OrdinalIgnoreCase))
                .Take(3);
            var voSdk = files
                .Where(f => Corpus.ToRelative(f).StartsWith("src/Runtime/VOSDK/", StringComparison.OrdinalIgnoreCase))
                .Take(2);
            return compilerTests.Concat(runtime).Concat(voSdk).ToList();
        }

        /// <summary>
        /// The color cost fields. New log: a "XSharpClassifier.Colors cost v=N colors=.. colorsui=.. lazylex=.." line per
        /// version (written when the version is superseded); old log: "colors=.." on the old-parser line. Only the versions of timed
        /// inserts count (the undo versions carry 999 ms in both logs).
        /// </summary>
        [Fact]
        public void AnalyzeVsLog_ColorsFields()
        {
            const string prefix = "2026-11-01 12:00:00.000 +01:00 [INF] ";
            var inv = System.Globalization.CultureInfo.InvariantCulture;
            var on = new List<string>();
            var off = new List<string>();
            for (int i = 0; i < 3; i++)
            {
                int ins = 2 + 2 * i;
                int undo = ins + 1;
                on.Add(prefix + "XSharpClassifier.Replay edit=" + (2 * i) + " kind=insert v=" + ins);
                on.Add(prefix + "XSharpClassifier.ParseAsync new parser v=" + ins + " reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=5.000 incremental=True gc=0/0/0");
                on.Add(prefix + "XSharpClassifier.Replay edit=" + (2 * i + 1) + " kind=undo v=" + undo);
                on.Add(prefix + "XSharpClassifier.ParseAsync new parser v=" + undo + " reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=5.000 incremental=True gc=0/0/0");
                // cost lines come later than the parse line of their version, and in a different order than the parses
                on.Add(prefix + string.Format(inv, "XSharpClassifier.Colors cost v={0} colors={1:F3} colorsui={2:F3} lazylex={3} lazylexms={4:F3}", ins, i + 1, (i + 1) / 2.0, i == 1 ? 1 : 0, i == 1 ? 1.5 : 0));
                on.Add(prefix + "XSharpClassifier.Colors cost v=" + undo + " colors=999.000 colorsui=999.000 lazylex=7 lazylexms=999.000");
                off.Add(prefix + "XSharpClassifier.Replay edit=" + (2 * i) + " kind=insert v=" + ins);
                off.Add(prefix + string.Format(inv, "XSharpClassifier.ParseAsync old parser v={0} step=5.000 apply=1.000 settypes=0.100 save=0.100 notify=0.100 colors={1:F3} tid=1", ins, 10 * (i + 1)));
                off.Add(prefix + "XSharpClassifier.Replay edit=" + (2 * i + 1) + " kind=undo v=" + undo);
                off.Add(prefix + "XSharpClassifier.ParseAsync old parser v=" + undo + " step=5.000 apply=1.000 settypes=0.100 save=0.100 notify=0.100 colors=999.000 tid=1");
            }

            var result = VsLogAnalysis.Analyze(on, off);

            Assert.NotNull(result.Colors);
            Assert.Equal(3, result.Colors!.Count);
            Assert.Equal(2.0, result.Colors.P50);
            Assert.Equal(3.0, result.Colors.P95);
            Assert.NotNull(result.ColorsUi);
            Assert.Equal(1.0, result.ColorsUi!.P50);
            Assert.Equal(1.5, result.ColorsUi.P95);
            Assert.Equal(1, result.LazyLex);
            Assert.Equal(1.5, result.LazyLexMs);
            // the sample counts make a gap visible: timed inserts, versions with a cost line, old samples
            Assert.Equal(3, result.Inserts);
            Assert.Equal(3, result.ColorsSamples);
            Assert.Equal(3, result.OldInserts);
            Assert.Equal(3, result.OldColorsSamples);
            // a log whose cost line lacks lazylexms (older format) still parses; the sum is then null
            var noMs = VsLogAnalysis.Analyze(on.Select(l => System.Text.RegularExpressions.Regex.Replace(l, " lazylexms=[\\d.]+", "")).ToList(), off);
            Assert.Equal(3, noMs.ColorsSamples);
            Assert.Null(noMs.LazyLexMs);
            // one insert without a cost line: the gap shows in the counts
            var gap = VsLogAnalysis.Analyze(on.Where(l => !l.Contains("Colors cost v=4 ")).ToList(), off);
            Assert.Equal(3, gap.Inserts);
            Assert.Equal(2, gap.ColorsSamples);
            Assert.NotNull(result.OldColors);
            Assert.Equal(20.0, result.OldColors!.P50);
            Assert.Equal(30.0, result.OldColors.P95);
            Assert.True(result.ColorsFaster);

            // a new side that is not below the old side at p95 fails the verdict
            var slower = on.Select(l => l.Replace("colors=3.000", "colors=30.000")).ToList();
            Assert.False(VsLogAnalysis.Analyze(slower, off).ColorsFaster);

            // without the old log (or without the fields) there is no verdict and no distribution
            Assert.Null(VsLogAnalysis.Analyze(on, null).ColorsFaster);
            Assert.NotNull(VsLogAnalysis.Analyze(on, null).Colors);
            var plain = VsLogAnalysis.Analyze(on.Where(l => !l.Contains("Colors cost")).ToList(), off.Select(l => l.Replace(" colors=", " x=")).ToList());
            Assert.Null(plain.Colors);
            Assert.Null(plain.LazyLex);
            Assert.Null(plain.OldColors);
            Assert.Null(plain.ColorsFaster);
        }

        /// <summary>
        /// The token seam counters on the new-parser line, cumulative per classifier
        /// (buffer=N): oldLex and lineLex are the sums over the buffers of each buffer's last value; null without the fields.
        /// </summary>
        [Fact]
        public void AnalyzeVsLog_TokenSeamFields()
        {
            const string prefix = "2026-11-05 12:00:00.000 +01:00 [INF] ";
            const string parse = "XSharpClassifier.ParseAsync new parser v={0} reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=5.000 incremental=True gc=0/0/0 reused=0 built=1 reusefallbacks=0 settypes=0.100 save=0.100 notify=0.100 agc=0/0/0 lazylex=0 oldlex={1} linelex={2} buffer={3} tid=1 qpc=1";
            var inv = System.Globalization.CultureInfo.InvariantCulture;
            var log = new List<string>
            {
                prefix + "XSharpClassifier.Replay edit=0 kind=insert v=2",
                prefix + string.Format(inv, parse, 2, 0, 1, 1),
                prefix + string.Format(inv, parse, 2, 0, 0, 2),
                prefix + "XSharpClassifier.Replay edit=1 kind=insert v=3",
                prefix + string.Format(inv, parse, 3, 0, 2, 2),
                prefix + string.Format(inv, parse, 3, 0, 3, 1),
            };

            var result = VsLogAnalysis.Analyze(log, null);

            Assert.Equal(0, result.OldLex);
            Assert.Equal(5, result.LineLex);
            Assert.Equal(2, result.Inserts);
            // an old-path or older log without the fields: null
            var plain = VsLogAnalysis.Analyze(log.Select(l => System.Text.RegularExpressions.Regex.Replace(l, " oldlex=\\d+ linelex=\\d+ buffer=\\d+", "")).ToList(), null);
            Assert.Null(plain.OldLex);
            Assert.Null(plain.LineLex);
            // oldlex counts too
            var withOld = VsLogAnalysis.Analyze(log.Select(l => l.Replace("oldlex=0 linelex=3", "oldlex=4 linelex=3")).ToList(), null);
            Assert.Equal(4, withOld.OldLex);
            Assert.Null(withOld.UdcLex);
        }

        /// <summary>
        /// The old one-line lex of the UDC marking on the new path (udclex=, between linelex= and buffer=) is
        /// reported as udcLex, summed over the buffers like oldLex and lineLex; null on a line without the field.
        /// </summary>
        [Fact]
        public void AnalyzeVsLog_UdcLexField()
        {
            const string prefix = "2026-11-06 12:00:00.000 +01:00 [INF] ";
            const string parse = "XSharpClassifier.ParseAsync new parser v={0} reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=5.000 incremental=True gc=0/0/0 reused=0 built=1 reusefallbacks=0 settypes=0.100 save=0.100 notify=0.100 agc=0/0/0 lazylex=0 oldlex={1} linelex={2} udclex={3} buffer={4} tid=1 qpc=1";
            var inv = System.Globalization.CultureInfo.InvariantCulture;
            var log = new List<string>
            {
                prefix + "XSharpClassifier.Replay edit=0 kind=insert v=2",
                prefix + string.Format(inv, parse, 2, 0, 1, 1, 1),
                prefix + string.Format(inv, parse, 2, 0, 0, 0, 2),
                prefix + "XSharpClassifier.Replay edit=1 kind=insert v=3",
                prefix + string.Format(inv, parse, 3, 0, 2, 2, 2),
                prefix + string.Format(inv, parse, 3, 0, 3, 3, 1),
            };

            var result = VsLogAnalysis.Analyze(log, null);

            Assert.Equal(0, result.OldLex);
            Assert.Equal(5, result.LineLex);
            Assert.Equal(5, result.UdcLex);
        }

        /// <summary>
        /// The matcher counters (udcbuild=, udcbuildms=, udcfallback=, udcpending=, between linelex= and buffer=) are the
        /// sums over the buffers of each buffer's last value; the Udc build lines count the builds that ran on the UI thread
        /// (ui=1) and the header ones among them; null on a log without the fields (UdcLex too).
        /// </summary>
        [Fact]
        public void AnalyzeVsLog_UdcMatcherFields()
        {
            const string prefix = "2026-11-07 12:00:00.000 +01:00 [INF] ";
            const string parse = "XSharpClassifier.ParseAsync new parser v={0} reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=5.000 incremental=True gc=0/0/0 reused=0 built=1 reusefallbacks=0 settypes=0.100 save=0.100 notify=0.100 agc=0/0/0 lazylex=0 oldlex=0 linelex=2 udcbuild={1} udcbuildms={2} udcfallback={3} udcpending={4} buffer={5} tid=1 qpc=1";
            var inv = System.Globalization.CultureInfo.InvariantCulture;
            var log = new List<string>
            {
                prefix + "XSharpClassifier.Replay edit=0 kind=insert v=2",
                prefix + string.Format(inv, parse, 2, 0, "0.000", 1, 1, 1),
                prefix + "XSharpClassifier.Udc build v=2 header=1 ms=12.500 ui=1",
                prefix + string.Format(inv, parse, 2, 0, "0.000", 0, 0, 2),
                prefix + "XSharpClassifier.Replay edit=1 kind=insert v=3",
                prefix + string.Format(inv, parse, 3, 1, "12.500", 3, 3, 1),
                prefix + "XSharpClassifier.Udc build v=3 header=0 ms=0.200 ui=0",
                prefix + string.Format(inv, parse, 3, 0, "0.000", 0, 0, 2),
            };

            var result = VsLogAnalysis.Analyze(log, null);

            Assert.Equal(1, result.UdcBuild);
            Assert.Equal(12.5, result.UdcBuildMs);
            Assert.Equal(3, result.UdcFallback);
            Assert.Equal(3, result.UdcPending);
            Assert.Equal(1, result.UdcUiBuilds);
            Assert.Equal(1, result.UdcUiHeaderBuilds);
            Assert.Null(result.UdcLex);
            Assert.Equal(0, result.OldLex);

            // logs without the fields: all null
            var plain = VsLogAnalysis.Analyze(log.Where(l => !l.Contains("Udc build")).Select(l => System.Text.RegularExpressions.Regex.Replace(l, " udcbuild=\\S+ udcbuildms=\\S+ udcfallback=\\S+ udcpending=\\S+", "")).ToList(), null);
            Assert.Null(plain.UdcBuild);
            Assert.Null(plain.UdcBuildMs);
            Assert.Null(plain.UdcFallback);
            Assert.Null(plain.UdcPending);
            Assert.Null(plain.UdcUiBuilds);
            Assert.Null(plain.UdcUiHeaderBuilds);
        }

        /// <summary>
        /// The bridge-lex counter on the new-parser lines (bridgelex=, between udcpending= and buffer=; process
        /// wide and cumulative, so the maximum over the log) and the Find All References lines
        /// ("XSharp.FindReferences lex=bridge|old files=.. bridgelex=.. ms=.."): calls, calls per lexer, and their milliseconds;
        /// the buffer key still read behind bridgelex=; null on a log without the fields.
        /// </summary>
        [Fact]
        public void AnalyzeVsLog_BridgeLexAndFarFields()
        {
            const string prefix = "2026-11-10 12:00:00.000 +01:00 [INF] ";
            const string parse = "XSharpClassifier.ParseAsync new parser v={0} reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=5.000 incremental=True gc=0/0/0 reused=0 built=1 reusefallbacks=0 settypes=0.100 save=0.100 notify=0.100 agc=0/0/0 lazylex=0 oldlex={1} linelex=2 udcbuild=0 udcbuildms=0.000 udcfallback=0 udcpending=0 bridgelex={2} buffer={3} tid=1 qpc=1";
            var inv = System.Globalization.CultureInfo.InvariantCulture;
            var log = new List<string>
            {
                prefix + "XSharpClassifier.Replay edit=0 kind=insert v=2",
                prefix + string.Format(inv, parse, 2, 1, 0, 1),
                prefix + "XSharp.FindReferences lex=bridge files=3 bridgelex=4 ms=120.000",
                prefix + string.Format(inv, parse, 3, 2, 4, 2),
                prefix + "XSharp.FindReferences lex=old files=3 bridgelex=0 ms=100.000",
            };

            var result = VsLogAnalysis.Analyze(log, null);

            Assert.Equal(4, result.BridgeLex);
            Assert.Equal(3, result.OldLex);  // buffers 1 and 2: the buffer key is still read behind bridgelex=
            Assert.Equal(2, result.FarCalls);
            Assert.Equal(1, result.FarBridge);
            Assert.Equal(1, result.FarOld);
            Assert.Equal(2, result.FarMs!.Count);
            Assert.Equal(120.0, result.FarMs.Max);

            var plain = VsLogAnalysis.Analyze(log.Where(l => !l.Contains("FindReferences")).Select(l => l.Replace(" bridgelex=0 buffer", " buffer").Replace(" bridgelex=4 buffer", " buffer")).ToList(), null);
            Assert.Null(plain.BridgeLex);
            Assert.Null(plain.FarCalls);
            Assert.Null(plain.FarBridge);
            Assert.Null(plain.FarOld);
            Assert.Null(plain.FarMs);
        }

        /// <summary>The classifier's lexonly= field (cumulative, process wide) sits between bridgelex= and buffer=; the
        /// analyzer reads it and still reads the buffer key; a line without it parses as before.</summary>
        [Fact]
        public void AnalyzeVsLog_LexOnlyField()
        {
            const string prefix = "2026-11-12 12:00:00.000 +01:00 [INF] ";
            const string parse = "XSharpClassifier.ParseAsync new parser v={0} reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=5.000 incremental=True gc=0/0/0 reused=0 built=1 reusefallbacks=0 settypes=0.100 save=0.100 notify=0.100 agc=0/0/0 lazylex=0 oldlex=0 linelex=2 udcbuild=0 udcbuildms=0.000 udcfallback=0 udcpending=0 bridgelex=1{1} buffer={2} tid=1 qpc=1";
            var inv = System.Globalization.CultureInfo.InvariantCulture;
            var log = new List<string>
            {
                prefix + "XSharpClassifier.Replay edit=0 kind=insert v=2",
                prefix + string.Format(inv, parse, 2, " lexonly=1", 1),
                prefix + string.Format(inv, parse, 3, " lexonly=3", 2),
            };

            var result = VsLogAnalysis.Analyze(log, null);

            Assert.Equal(3, result.LexOnly);
            Assert.Equal(4, result.LineLex);  // two buffers: the buffer key is still read behind lexonly=

            var dir = Path.Combine(Path.GetTempPath(), "lexonly-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            var oldOut = Console.Out;
            try
            {
                var logFile = Path.Combine(dir, "vs.log");
                var jsonFile = Path.Combine(dir, "out.json");
                File.WriteAllLines(logFile, log);
                var writer = new StringWriter();
                Console.SetOut(writer);
                VsLogAnalysis.Run(logFile, null, jsonFile);
                Console.SetOut(oldOut);
                using var doc = JsonDocument.Parse(File.ReadAllText(jsonFile));
                Assert.Equal(3, doc.RootElement.GetProperty("lexOnly").GetInt32());
                Assert.Contains("lexOnly 3", writer.ToString());
            }
            finally
            {
                Console.SetOut(oldOut);
                Directory.Delete(dir, true);
            }

            var without = VsLogAnalysis.Analyze(log.Select(l => l.Replace(" lexonly=1", "").Replace(" lexonly=3", "")).ToList(), null);
            Assert.Null(without.LexOnly);
            Assert.Equal(4, without.LineLex);
        }

        [Fact]
        public void AnalyzeVsLog_BrakeField()
        {
            const string prefix = "2026-11-12 12:00:00.000 +01:00 [INF] ";
            var log = new List<string>
            {
                prefix + "XSharpClassifier.Replay edit=0 kind=insert v=2",
                prefix + "XSharpClassifier.Colors source=lexonly v=2 reason=brake lexonly=1 buffer=1 tid=1",
                prefix + "XSharpClassifier.Colors source=lexonly v=3 reason=brake lexonly=2 buffer=1 tid=1",
            };

            var result = VsLogAnalysis.Analyze(log, null);
            Assert.Equal(2, result.Brake);
            Assert.Equal(2, result.LexOnly);  // the brake lines carry the counter

            // a parse first, then brake versions: lexOnly follows the newest counter, so lexOnly - brake stays >= 0
            const string parse = "XSharpClassifier.ParseAsync new parser v=1 reparse=1.000 adapter=1.000 convert=1.000 apply=1.000 total=5.000 incremental=True gc=0/0/0 reused=0 built=1 reusefallbacks=0 settypes=0.100 save=0.100 notify=0.100 agc=0/0/0 lazylex=0 oldlex=0 linelex=2 udcbuild=0 udcbuildms=0.000 udcfallback=0 udcpending=0 bridgelex=1 lexonly=1 buffer=1 tid=1 qpc=1";
            var mixed = new List<string>
            {
                prefix + "XSharpClassifier.Replay edit=0 kind=insert v=2",
                prefix + parse,
                prefix + "XSharpClassifier.Colors source=lexonly v=2 reason=brake lexonly=2 buffer=1 tid=1",
                prefix + "XSharpClassifier.Colors source=lexonly v=3 reason=brake lexonly=3 buffer=1 tid=1",
            };
            var afterParse = VsLogAnalysis.Analyze(mixed, null);
            Assert.Equal(3, afterParse.LexOnly);
            Assert.Equal(2, afterParse.Brake);
            Assert.True(afterParse.LexOnly - afterParse.Brake >= 0);

            // a failed lexer-only version (F1) after them counts too, without being a brake install
            mixed.Add(prefix + "XSharpClassifier.ParseAsync lexonly v=4 model kept lexonly=4");
            var withFailed = VsLogAnalysis.Analyze(mixed, null);
            Assert.Equal(4, withFailed.LexOnly);
            Assert.Equal(2, withFailed.Brake);

            var dir = Path.Combine(Path.GetTempPath(), "brake-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            var oldOut = Console.Out;
            try
            {
                var logFile = Path.Combine(dir, "vs.log");
                var jsonFile = Path.Combine(dir, "out.json");
                File.WriteAllLines(logFile, log);
                var writer = new StringWriter();
                Console.SetOut(writer);
                VsLogAnalysis.Run(logFile, null, jsonFile);
                Console.SetOut(oldOut);
                using var doc = JsonDocument.Parse(File.ReadAllText(jsonFile));
                Assert.Equal(2, doc.RootElement.GetProperty("brake").GetInt32());
                Assert.Contains("brake 2", writer.ToString());
            }
            finally
            {
                Console.SetOut(oldOut);
                Directory.Delete(dir, true);
            }

            var without = VsLogAnalysis.Analyze(log.Where(l => !l.Contains("reason=brake")).ToList(), null);
            Assert.Null(without.Brake);
            Assert.Null(without.LexOnly);
        }
    }
}
