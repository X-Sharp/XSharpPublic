//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;
using System.Text;
using System.Text.Json;
using System.Text.Json.Nodes;
using System.Text.RegularExpressions;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bench
{
    /// <summary>Settings of one measurement run. <see cref="Full"/> has the plan's values; <see cref="Smoke"/> small ones.</summary>
    public sealed class MeasurementSettings
    {
        /// <summary>Seed of all random positions.</summary>
        public const int DefaultSeed = 20261009;

        public string OutputFile { get; set; } = Path.Combine(BenchCorpus.RepoRoot, "Artifacts", "parser-spike", "results.json");

        /// <summary>true: newParser and antlrPlusTransform come from BenchmarkDotNet; false: from the stopwatch medians only.</summary>
        public bool UseBenchmarkDotNet { get; set; } = true;

        /// <summary>Warm-up passes and measured passes over the corpus (all full-parse measurements, both processes).</summary>
        public int Warmups { get; set; } = 3;

        public int Runs { get; set; } = 10;

        /// <summary>Copies of the class template in the generated files (default: 200 for the plan's file, 208 for the single class).</summary>
        public int PlanCopies { get; set; } = Generate10kFile.PlanCopies;

        public int SingleClassCopies { get; set; } = Generate10kFile.SingleClassCopies;

        public int IncrementalEdits { get; set; } = 1000;

        /// <summary>Untimed edits before the timed ones (JIT warm-up of the incremental path).</summary>
        public int IncrementalWarmupEdits { get; set; } = 100;

        /// <summary>Minimum line count of the real-code concatenations (Core and VO) for the incremental run on real code.</summary>
        public int RealConcatLines { get; set; } = Generate10kFile.TargetLines;

        /// <summary>Number of largest corpus files for the incremental run on real code.</summary>
        public int RealLargestFiles { get; set; } = 20;

        /// <summary>
        /// Diagnostics only (--diagnose-fallbacks): after every fallback edit, an untimed time split (TryReparse, full parse,
        /// flat-text parse, 3 times each). It adds heap and GC pressure between the timed calls and so perturbs the run;
        /// off for the measurement.
        /// </summary>
        public bool DiagnoseFallbacks { get; set; }

        /// <summary>--micro &lt;glob&gt;: the micro-benchmarks to run (<see cref="MicroBenchmarks"/>); null for the other modes.</summary>
        public string? MicroFilter { get; set; }

        public int UdcPositions { get; set; } = 1000;

        public int LoadProcessStarts { get; set; } = 5;

        public int Seed { get; set; } = DefaultSeed;

        /// <summary>
        /// --affinity &lt;hex mask&gt;: the affinity mask the bench pins itself to and the guard keeps itself and the children on;
        /// null = the mask the bench was started with (today's behaviour).
        /// </summary>
        public long? AffinityMask { get; set; }

        /// <summary>--incremental-only --net48: also run the per-keystroke measurement on .NET Framework 4.8 (always on for --all).</summary>
        public bool KeystrokeNet48 { get; set; }

        /// <summary>
        /// --native-lexer on|off (default on): the lexer of the new parser in the net48 children (XsParserBaseline newparse,
        /// newkeystroke, facadekeystroke, facadewalk), which get <see cref="LexerArgument"/> as their last argument.
        /// </summary>
        public bool NativeLexer { get; set; } = true;

        /// <summary>The argument the bench appends to the command line of an XsParserBaseline child: <c>lexer=native</c> or <c>lexer=antlr</c>.</summary>
        public string LexerArgument => NativeLexer ? "lexer=native" : "lexer=antlr";

        /// <summary>XsParserBaseline.exe; default Artifacts\bin\XsParserBaseline\&lt;configuration&gt;\XsParserBaseline.exe.</summary>
        public string BaselineExe { get; set; } = DefaultArtifact(Path.Combine("XsParserBaseline", "{0}", "XsParserBaseline.exe"));

        /// <summary>The netstandard2.0 XSharp.CodeAnalysis.dll loaded by the load-time measurement.</summary>
        public string CodeAnalysisNetStandard { get; set; } = DefaultArtifact(Path.Combine("XSharpCodeAnalysis", "{0}", "netstandard2.0", "XSharp.CodeAnalysis.dll"));

        public static MeasurementSettings Full => new MeasurementSettings();

        public static MeasurementSettings Smoke(string outputFile) => new MeasurementSettings
        {
            OutputFile = outputFile,
            UseBenchmarkDotNet = false,
            Warmups = 1,
            Runs = 2,
            PlanCopies = 10,
            SingleClassCopies = 10,
            IncrementalEdits = 50,
            IncrementalWarmupEdits = 10,
            RealConcatLines = 1000,
            RealLargestFiles = 3,
            UdcPositions = 200,
            LoadProcessStarts = 1,
        };

        /// <summary>The artifact of this build configuration, or of the other one when it does not exist.</summary>
        private static string DefaultArtifact(string relativeFormat)
        {
#if DEBUG
            var configurations = new[] { "Debug", "Release" };
#else
            var configurations = new[] { "Release", "Debug" };
#endif
            var bin = Path.Combine(BenchCorpus.RepoRoot, "Artifacts", "bin");
            foreach (var configuration in configurations)
            {
                var path = Path.Combine(bin, string.Format(CultureInfo.InvariantCulture, relativeFormat, configuration));
                if (File.Exists(path))
                {
                    return path;
                }
            }
            return Path.Combine(bin, string.Format(CultureInfo.InvariantCulture, relativeFormat, configurations[0]));
        }
    }

    /// <summary>
    /// Runs all parser measurements and writes results.json. The basic fields are always present; the
    /// other fields add detail. Methodology: see the "methodology" object of the JSON.
    /// </summary>
    public static class Measurements
    {
        /// <summary>Poll interval of the affinity guard that every run keeps over the bench and its baseline children.</summary>
        private static readonly TimeSpan GuardInterval = TimeSpan.FromMilliseconds(500);

        /// <summary>The guard of the current run; null outside a run (RunBaseline then registers nothing).</summary>
        private static AffinityGuard? s_guard;

        /// <summary>The mask of --affinity for the current run (<see cref="MeasurementSettings.AffinityMask"/>); null when none was given.</summary>
        private static long? s_requestedMask;

        /// <summary>
        /// The guard holds the bench and its children on the explicit mask of --affinity when there is one (the bench is pinned
        /// to it first, so a launcher that pins it a moment later cannot make the guard take the full mask); otherwise on the
        /// mask the bench has now.
        /// </summary>
        private static AffinityGuard StartGuard(MeasurementSettings settings)
        {
            long mask;
            if (settings.AffinityMask is long requested)
            {
                if (!ProcessQos.PinCurrent(requested))
                {
                    // no guard for a mask that is not applied: it would hold the bench and its children on CPUs the bench is not on
                    throw new InvalidOperationException("--affinity: could not pin the bench to " + ProcessQos.FormatMask(requested));
                }
                mask = requested;
            }
            else
            {
                using var current = Process.GetCurrentProcess();
                mask = current.ProcessorAffinity.ToInt64();
            }
            s_requestedMask = settings.AffinityMask;
            var guard = new AffinityGuard(mask, GuardInterval);
            s_guard = guard;
            return guard;
        }

        private static void StopGuard(AffinityGuard guard)
        {
            s_guard = null;
            s_requestedMask = null;
            guard.Dispose();
        }

        public static string Run(IReadOnlyList<string> corpusFiles, MeasurementSettings? settings = null)
        {
            settings ??= MeasurementSettings.Full;
            var guard = StartGuard(settings);
            try
            {
                return RunAll(corpusFiles, settings);
            }
            finally
            {
                StopGuard(guard);
            }
        }

        private static string RunAll(IReadOnlyList<string> corpusFiles, MeasurementSettings settings)
        {
            var total = Stopwatch.StartNew();
            BaselineProcesses.Clear();
            var outputDir = Path.GetDirectoryName(Path.GetFullPath(settings.OutputFile))!;
            Directory.CreateDirectory(outputDir);
            var workDir = Path.Combine(outputDir, Path.GetFileNameWithoutExtension(settings.OutputFile) + ".work");
            Directory.CreateDirectory(workDir);

            var corpus = corpusFiles.Select(f => new CorpusText(f, File.ReadAllText(f), BenchCorpus.OptionsFor(f))).ToList();
            long lines = corpus.Sum(c => CountLines(c.Text));
            Log("corpus: " + corpus.Count + " files, " + lines + " lines");

            var json = new JsonObject
            {
                ["corpus"] = new JsonObject { ["files"] = corpus.Count, ["lines"] = lines },
            };

            // full parse, stopwatch medians (same procedure as the baseline process)
            Log("new parser, stopwatch passes");
            var newStopwatch = MedianOfPasses(settings, () => ParseBenchmarks.ParseAllNew(corpus));
            var newLexOnly = MedianOfPasses(settings, () => ParseBenchmarks.LexAllNew(corpus));
            // A corpus pass of the ANTLR path takes over a minute: with BenchmarkDotNet only one untimed pass (failure
            // count) runs here, so that the BenchmarkDotNet passes are not repeated (total runtime below 30 minutes).
            Log("ANTLR + transformation, stopwatch passes");
            int antlrFailures = 0;
            var antlrStopwatch = settings.UseBenchmarkDotNet
                ? new PassTimes(new List<double>())
                : MedianOfPasses(settings, () => ParseBenchmarks.ParseAllAntlr(corpus, out antlrFailures));
            if (settings.UseBenchmarkDotNet)
            {
                ParseBenchmarks.ParseAllAntlr(corpus, out antlrFailures);
            }

            double newBdn = 0, antlrBdn = 0;
            if (settings.UseBenchmarkDotNet)
            {
                Log("BenchmarkDotNet");
                var bdn = ParseBenchmarks.RunWithBenchmarkDotNet(corpus, settings.Warmups, settings.Runs, Path.Combine(workDir, "BenchmarkDotNet.Artifacts"));
                bdn.TryGetValue(nameof(ParseBenchmarks.NewParser), out newBdn);
                bdn.TryGetValue(nameof(ParseBenchmarks.AntlrPlusTransform), out antlrBdn);
            }

            // XsParser baseline (separate net472 process)
            Log("XsParser baseline process");
            var listFile = Path.Combine(workDir, "corpus-list.txt");
            File.WriteAllLines(listFile, corpus.Select(c => c.Path + "\t" + BenchCorpus.DialectFor(c.Path)));
            var baseline = RunBaseline(settings, "parse", Quote(listFile), settings.Warmups.ToString(CultureInfo.InvariantCulture), settings.Runs.ToString(CultureInfo.InvariantCulture));

            json["fullParseMs"] = new JsonObject
            {
                ["newParser"] = Round(settings.UseBenchmarkDotNet ? newBdn : newStopwatch.Median),
                ["lexPlusXsParser"] = Round(Num(baseline, "lexPlusXsParserMs")),
                ["antlrPlusTransform"] = Round(settings.UseBenchmarkDotNet ? antlrBdn : antlrStopwatch.Median),
            };

            var (plan, single) = MeasureAllIncremental(json, corpus, settings, workDir);
            MeasureKeystrokeNet48(json, settings, workDir);

            // like-for-like criterion 1: the new parser on .NET Framework 4.8 (netstandard2.0 XCA), same method as the baseline
            Log("new parser on .NET Framework (netstandard2.0 build)");
            var net48 = RunBaseline(settings, "newparse", Quote(settings.CodeAnalysisNetStandard), Quote(PrepareProbeDir(settings.CodeAnalysisNetStandard, Path.Combine(workDir, "load-probe"))),
                Quote(listFile), settings.Warmups.ToString(CultureInfo.InvariantCulture), settings.Runs.ToString(CultureInfo.InvariantCulture), settings.LexerArgument);
            ((JsonObject)json["fullParseMs"]!)["newParserNet48"] = Round(Num(net48, "newParserMs"));
            ((JsonObject)json["fullParseMs"]!)["newParserNet9Stopwatch"] = Round(newStopwatch.Median);

            // UDC edit share on the CompilerTests corpus
            Log("UDC edit share");
            var udc = MeasureUdcShare(corpus, settings, workDir);
            json["udcEditShare"] = Math.Round(udc.Share, 4);

            // load time of XSharp.CodeAnalysis in a fresh net472 process
            Log("XSharp.CodeAnalysis load time");
            var load = MeasureLoad(settings, workDir);
            json["codeAnalysisLoadMs"] = Round(Median(load.Select(l => l.LoadAndFirstParseMs)));

            // retained memory of the parse results, in a fresh bench process (this process's history moves the figure)
            Log("retained memory");
            var retainedList = Path.Combine(workDir, "retained-memory.txt");
            File.WriteAllLines(retainedList, corpus.Select(c => c.Path));
            long newBytes = RunRetainedMemoryChild(settings, retainedList)["retainedBytes"]!.GetValue<long>();
            double kLines = lines / 1000.0;
            json["memoryPerKLineKB"] = new JsonObject
            {
                ["newParser"] = Round(newBytes / 1024.0 / kLines),
                ["xsParser"] = Round(Num(baseline, "retainedBytesEntitiesBlocks") / 1024.0 / kLines),
            };

            // detail fields
            json["fullParseMsDetail"] = new JsonObject
            {
                ["newParserBenchmarkDotNetMedian"] = settings.UseBenchmarkDotNet ? JsonValue.Create(Round(newBdn)) : null,
                ["newParserStopwatchMedian"] = Round(newStopwatch.Median),
                ["newParserStopwatchRuns"] = JsonArrayOf(newStopwatch.Runs),
                ["newParserLexOnlyStopwatchMedian"] = Round(newLexOnly.Median),
                ["antlrPlusTransformBenchmarkDotNetMedian"] = settings.UseBenchmarkDotNet ? JsonValue.Create(Round(antlrBdn)) : null,
                ["antlrPlusTransformStopwatchMedian"] = settings.UseBenchmarkDotNet ? null : JsonValue.Create(Round(antlrStopwatch.Median)),
                ["antlrPlusTransformStopwatchRuns"] = settings.UseBenchmarkDotNet ? null : JsonArrayOf(antlrStopwatch.Runs),
                ["antlrPlusTransformFailures"] = antlrFailures,
                ["lexPlusXsParserStopwatchMedian"] = Round(Num(baseline, "lexPlusXsParserMs")),
                ["lexPlusXsParserStopwatchRuns"] = baseline["lexPlusXsParserRunsMs"]?.DeepClone(),
                ["xsParserBaselineLexOnlyMedian"] = Round(Num(baseline, "lexOnlyMs")),
                ["xsParserBaselineNoBlocksNoLocalsMedian"] = Round(Num(baseline, "lexPlusXsParserNoBlocksNoLocalsMs")),
                ["xsParserBaselineFailures"] = baseline["failures"]?.DeepClone(),
                ["xsParserBaselineFailedFiles"] = baseline["failedFiles"]?.DeepClone(),
                ["xsParserBaselineFiles"] = baseline["files"]?.DeepClone(),
                ["xsParserBaselineLines"] = baseline["lines"]?.DeepClone(),
                ["xsParserBaselineEntities"] = baseline["entities"]?.DeepClone(),
                ["xsParserBaselineBlocks"] = baseline["blocks"]?.DeepClone(),
                ["xsParserBaselineRuntime"] = baseline["runtime"]?.DeepClone(),
                ["xsParserBaselineCodeModel"] = baseline["vsParser"]?.DeepClone(),
                ["xsParserBaselineVsParser"] = baseline["vsParserLexer"]?.DeepClone(),
                ["newParserNet48StopwatchMedian"] = Round(Num(net48, "newParserMs")),
                ["newParserNet48StopwatchRuns"] = net48["newParserRunsMs"]?.DeepClone(),
                ["newParserNet48Failures"] = net48["failures"]?.DeepClone(),
                ["newParserNet48Files"] = net48["files"]?.DeepClone(),
                ["newParserNet48Runtime"] = net48["runtime"]?.DeepClone(),
                ["newParserNet48CodeAnalysis"] = net48["codeAnalysis"]?.DeepClone(),
                ["newParserNet48VsParserOrCodeModelLoaded"] = net48["vsParserOrCodeModelLoaded"]?.DeepClone(),
            };
            json["incrementalMs10kSingleClass"] = new JsonObject { ["p50"] = Round(single.P50), ["p95"] = Round(single.P95), ["max"] = Round(single.Max) };
            json["fullReparseMs10kSingleClass"] = Round(single.FullReparseMs);
            json["incrementalFallbackTriggers"] = new JsonObject
            {
                // XsIncrementalParser falls back (LexerStateChange) when a changed line contains /*, */ or the word TEXT/ENDTEXT
                ["corpusCharShareOnLexerStateTriggerLines"] = Math.Round(LexerStateTriggerShare(corpus), 4),
            };
            json["incrementalOutcomes10k"] = Outcomes(plan.Outcomes);
            json["incrementalOutcomes10kSingleClass"] = Outcomes(single.Outcomes);
            json["incrementalDetail"] = new JsonObject
            {
                ["edits"] = settings.IncrementalEdits,
                ["warmupEdits"] = settings.IncrementalWarmupEdits,
                ["seed"] = settings.Seed,
                ["planFile"] = FileInfo(plan),
                ["singleClassFile"] = FileInfo(single),
                ["planMean"] = Round(plan.Mean),
                ["singleClassMean"] = Round(single.Mean),
                ["planIncrementalOnlyP95"] = Round(plan.IncrementalOnlyP95),
                ["singleClassIncrementalOnlyP95"] = Round(single.IncrementalOnlyP95),
            };
            json["udcEditDetail"] = new JsonObject
            {
                ["positions"] = udc.Raw["positions"]?.DeepClone(),
                ["files"] = udc.Raw["files"]?.DeepClone(),
                ["compilerTestsFilesInCorpus"] = udc.CandidateFiles,
                ["udcKeywordLine"] = udc.Raw["udcKeywordLine"]?.DeepClone(),
                ["directiveLine"] = udc.Raw["directiveLine"]?.DeepClone(),
                ["udcOrDirectiveLine"] = udc.Raw["udcOrDirectiveLine"]?.DeepClone(),
                ["disabledTextLine"] = udc.Raw["disabledTextLine"]?.DeepClone(),
                ["udcKeywordTokensInSampledFiles"] = udc.Raw["udcKeywordTokensInFiles"]?.DeepClone(),
                ["sampledFilesWithUdcKeywordTokens"] = udc.Raw["filesWithUdcKeywordTokens"]?.DeepClone(),
                ["seed"] = settings.Seed,
            };
            json["codeAnalysisLoadDetail"] = new JsonObject
            {
                ["processStarts"] = load.Count,
                ["loadAndFirstParseMsRuns"] = JsonArrayOf(load.Select(l => l.LoadAndFirstParseMs).ToList()),
                ["loadFromMsMedian"] = Round(Median(load.Select(l => l.LoadFromMs))),
                ["processWallMsMedian"] = Round(Median(load.Select(l => l.ProcessWallMs))),
                ["vsParserOrCodeModelLoaded"] = load.Any(l => l.VsParserLoaded),
                ["codeAnalysis"] = settings.CodeAnalysisNetStandard,
                ["runtime"] = load.FirstOrDefault()?.Runtime,
            };
            json["memoryDetail"] = new JsonObject
            {
                ["newParserRetainedBytes"] = newBytes,
                ["xsParserRetainedBytesEntitiesBlocks"] = baseline["retainedBytesEntitiesBlocks"]?.DeepClone(),
                ["xsParserRetainedBytesEntitiesBlocksTokens"] = baseline["retainedBytesEntitiesBlocksTokens"]?.DeepClone(),
                ["xsParserPlusTokensPerKLineKB"] = Round(Num(baseline, "retainedBytesEntitiesBlocksTokens") / 1024.0 / kLines),
            };
            json["methodology"] = Methodology(settings);
            json["machine"] = Machine();
            AddProcessRecords(json);
            json["runtimeSeconds"] = Math.Round(total.Elapsed.TotalSeconds, 1);

            var text = json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }) + Environment.NewLine;
            File.WriteAllText(settings.OutputFile, text);
            PrintTable(json);
            return text;
        }

        /// <summary>
        /// Diagnostics only: the incremental runs (synthetic and real code) without the full-parse, baseline, UDC, load
        /// and memory measurements. Writes <see cref="MeasurementSettings.OutputFile"/>; not a substitute for results.json.
        /// </summary>
        public static string RunIncrementalOnly(IReadOnlyList<string> corpusFiles, MeasurementSettings settings)
        {
            var guard = StartGuard(settings);
            try
            {
                return RunIncrementalOnlyCore(corpusFiles, settings);
            }
            finally
            {
                StopGuard(guard);
            }
        }

        private static string RunIncrementalOnlyCore(IReadOnlyList<string> corpusFiles, MeasurementSettings settings)
        {
            var total = Stopwatch.StartNew();
            BaselineProcesses.Clear();
            var outputDir = Path.GetDirectoryName(Path.GetFullPath(settings.OutputFile))!;
            var workDir = Path.Combine(outputDir, Path.GetFileNameWithoutExtension(settings.OutputFile) + ".work");
            Directory.CreateDirectory(workDir);
            var corpus = corpusFiles.Select(f => new CorpusText(f, File.ReadAllText(f), BenchCorpus.OptionsFor(f))).ToList();
            var json = new JsonObject { ["corpus"] = new JsonObject { ["files"] = corpus.Count, ["lines"] = corpus.Sum(c => (long)CountLines(c.Text)) } };
            MeasureAllIncremental(json, corpus, settings, workDir);
            if (settings.KeystrokeNet48)
            {
                MeasureKeystrokeNet48(json, settings, workDir);
            }
            json["machine"] = Machine();
            AddProcessRecords(json);
            json["runtimeSeconds"] = Math.Round(total.Elapsed.TotalSeconds, 1);
            var text = json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }) + Environment.NewLine;
            File.WriteAllText(settings.OutputFile, text);
            return text;
        }

        /// <summary>
        /// Only the per-keystroke runs on .NET Framework 4.8: the same two concatenations and edits as the
        /// incremental runs (<see cref="WriteKeystrokeDocuments"/>), then <see cref="MeasureKeystrokeNet48"/>. The JSON has corpus,
        /// keystrokeNet48 (newParser and newParserChained with the breakdown by reparse outcome and GC), machine, processes,
        /// processCheck, settings and runtimeSeconds; keystroke-new.csv and keystroke-new-chained.csv stay in the work folder.
        /// </summary>
        public static string RunKeystrokeOnly(IReadOnlyList<string> corpusFiles, MeasurementSettings settings)
        {
            var guard = StartGuard(settings);
            try
            {
                return RunKeystrokeOnlyCore(corpusFiles, settings);
            }
            finally
            {
                StopGuard(guard);
            }
        }

        private static string RunKeystrokeOnlyCore(IReadOnlyList<string> corpusFiles, MeasurementSettings settings)
        {
            var total = Stopwatch.StartNew();
            BaselineProcesses.Clear();
            var outputDir = Path.GetDirectoryName(Path.GetFullPath(settings.OutputFile))!;
            Directory.CreateDirectory(outputDir);
            var workDir = Path.Combine(outputDir, Path.GetFileNameWithoutExtension(settings.OutputFile) + ".work");
            Directory.CreateDirectory(workDir);
            var corpus = corpusFiles.Select(f => new CorpusText(f, File.ReadAllText(f), BenchCorpus.OptionsFor(f))).ToList();
            var json = new JsonObject { ["corpus"] = new JsonObject { ["files"] = corpus.Count, ["lines"] = corpus.Sum(c => (long)CountLines(c.Text)) } };
            var coreConcat = Concatenate(corpus, XSharpDialect.Core, settings.RealConcatLines);
            var voConcat = Concatenate(corpus, XSharpDialect.VO, settings.RealConcatLines);
            WriteKeystrokeDocuments(workDir, settings, coreConcat.Text, voConcat.Text);
            MeasureKeystrokeNet48(json, settings, workDir, includeOldEditorPath: false);
            json["machine"] = Machine();
            AddProcessRecords(json);
            json["settings"] = new JsonObject
            {
                ["seed"] = settings.Seed,
                ["edits"] = settings.IncrementalEdits,
                ["warmupEdits"] = settings.IncrementalWarmupEdits,
                ["codeAnalysis"] = Path.GetFullPath(settings.CodeAnalysisNetStandard),
            };
            if (settings.AffinityMask is long affinityMask)
            {
                json["settings"]!["affinityMask"] = ProcessQos.FormatMask(affinityMask);
            }
            json["runtimeSeconds"] = Math.Round(total.Elapsed.TotalSeconds, 1);
            var text = json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }) + Environment.NewLine;
            File.WriteAllText(settings.OutputFile, text);
            return text;
        }

        /// <summary>
        /// Re-measures fullParseMs.antlrPlusTransform alone (same BenchmarkDotNet job as in <see cref="Run"/>) and replaces it
        /// in an existing results.json. The replaced value and the provenance are kept in fullParseMsDetail.antlrPlusTransformProvenance,
        /// so a reader of the JSON alone knows which value is clean.
        /// </summary>
        public static string RemeasureAntlr(IReadOnlyList<string> corpusFiles, MeasurementSettings settings, string reason)
        {
            var path = settings.OutputFile;
            var json = JsonNode.Parse(File.ReadAllText(path))!.AsObject();
            var workDir = Path.Combine(Path.GetDirectoryName(Path.GetFullPath(path))!, Path.GetFileNameWithoutExtension(path) + ".work");
            var corpus = corpusFiles.Select(f => new CorpusText(f, File.ReadAllText(f), BenchCorpus.OptionsFor(f))).ToList();
            Log("ANTLR + transformation only (BenchmarkDotNet)");
            var bdn = ParseBenchmarks.RunWithBenchmarkDotNet(corpus, settings.Warmups, settings.Runs, Path.Combine(workDir, "BenchmarkDotNet.Artifacts"), nameof(ParseBenchmarks.AntlrPlusTransform));
            bdn.TryGetValue(nameof(ParseBenchmarks.AntlrPlusTransform), out double antlr);
            var fullParse = json["fullParseMs"]!.AsObject();
            var previous = fullParse["antlrPlusTransform"]?.GetValue<double>() ?? 0;
            fullParse["antlrPlusTransform"] = Round(antlr);
            var detail = json["fullParseMsDetail"]?.AsObject() ?? new JsonObject();
            detail["antlrPlusTransformBenchmarkDotNetMedian"] = Round(antlr);
            detail["antlrPlusTransformProvenance"] = new JsonObject
            {
                ["value"] = Round(antlr),
                ["remeasured"] = true,
                ["remeasuredUtc"] = DateTime.UtcNow.ToString("u", CultureInfo.InvariantCulture),
                ["method"] = "XSharp.Syntax.Bench --antlr-only: the BenchmarkDotNet job of the full run (" + settings.Warmups + " warm-up + " + settings.Runs + " measured corpus passes, median), only AntlrPlusTransform",
                ["replacedValue"] = Round(previous),
                ["replacedValueDisturbed"] = true,
                ["reason"] = reason,
            };
            json["fullParseMsDetail"] = detail;
            var text = json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }) + Environment.NewLine;
            File.WriteAllText(path, text);
            return text;
        }

        /// <summary>The method and the caveat of fallbackDiagnosis (results.json), for a reader of the JSON alone.</summary>
        private const string FallbackDiagnosisNote =
            "Fallback edits that are slow without a GC. Same deterministic edits as incrementalEditStats. " +
            "probeRun: --incremental-only without the split (not perturbed): per timed call thread cycles (QueryThreadCycleTime; executed share = cycles / reference cycles per ms / wall ms), GC pause, background-GC end, and the base rate expectedBackgroundGcEndShareUpperBound (gen2 collections in the run x mean slow-edit wall time / run wall time, an upper bound because blocking gen2 GCs are counted too). " +
            "splitRun: --incremental-only --diagnose-fallbacks: additionally, after every fallback edit, an untimed split (TryReparse, full parse, flat-text parse, 3x each); the split itself adds heap and GC pressure between the timed calls, so that run is PERTURBED (more slow edits and more GCs than without it). " +
            "Conclusion: confirmed that the slowness is not fallback detection (tryReparse <= 0.5 ms) and not parser CPU (the thread executes only a few ms of the call's wall time). The waiting is probably a background GC (large allocations of the full reparse waiting for a running gen2 GC), but that is inconclusive: the run that showed it is perturbed, background-GC ends were not seen for every slow edit, and OS scheduling cannot be excluded.";

        /// <summary>
        /// Copies the fallbackSplit objects of a diagnostic --incremental-only run into results.json → fallbackDiagnosis, under
        /// probeRun (no split) or splitRun (--diagnose-fallbacks), keeping the other one; with source file, time and a note.
        /// A fallbackDiagnosis in the older flat layout (a split run) is kept as splitRun.
        /// </summary>
        public static void AttachFallbackDiagnosis(string incrementalFile, string resultsFile, string? extraNote = null)
        {
            var source = JsonNode.Parse(File.ReadAllText(incrementalFile))!.AsObject();
            var target = JsonNode.Parse(File.ReadAllText(resultsFile))!.AsObject();
            var stats = source["incrementalEditStats"]!.AsObject();
            var run = new JsonObject
            {
                ["source"] = BenchCorpus.ToRelative(incrementalFile),
                ["sourceTimestampUtc"] = source["machine"]?["timestampUtc"]?.DeepClone(),
            };
            bool split = false;
            foreach (var pair in stats)
            {
                var fallbackSplit = pair.Value?["fallbackSplit"];
                if (fallbackSplit != null && (fallbackSplit["fallbackEdits"]?.GetValue<int>() ?? 0) > 0)
                {
                    var entry = fallbackSplit.DeepClone().AsObject();
                    entry["editsOver10Ms"] = pair.Value!["editsOver10Ms"]?.DeepClone();
                    entry["editsOver10MsFallbackWithoutGc"] = pair.Value!["editsOver10MsFallbackWithoutGc"]?.DeepClone();
                    run[pair.Key] = entry;
                    split |= fallbackSplit["splitEnabled"]?.GetValue<bool>() ?? false;
                }
            }
            run["perturbedBySplit"] = split;

            var previous = target["fallbackDiagnosis"] as JsonObject;
            var diagnosis = new JsonObject();
            diagnosis["note"] = FallbackDiagnosisNote + (string.IsNullOrEmpty(extraNote) ? "" : " " + extraNote);
            // keep the other kind of run from an earlier attach
            var otherKey = split ? "probeRun" : "splitRun";
            if (previous?[otherKey] != null)
            {
                diagnosis[otherKey] = previous[otherKey]!.DeepClone();
            }
            else if (!split && previous?["realLargestFiles"] != null)
            {
                // the older layout: the runs at top level, produced with the split
                var old = previous.DeepClone().AsObject();
                old.Remove("note");
                old["perturbedBySplit"] = true;
                diagnosis["splitRun"] = old;
            }
            diagnosis[split ? "splitRun" : "probeRun"] = run;
            target["fallbackDiagnosis"] = diagnosis;
            File.WriteAllText(resultsFile, target.ToJsonString(new JsonSerializerOptions { WriteIndented = true }) + Environment.NewLine);
        }

        /// <summary>Synthetic and real-code incremental runs (fields incrementalMs10k, fullReparseMs10k, incrementalMsRealCorpus10k, incrementalEditStats), per-edit CSVs in the work folder.</summary>
        private static (IncrementalResult Plan, IncrementalResult Single) MeasureAllIncremental(JsonObject json, IReadOnlyList<CorpusText> corpus, MeasurementSettings settings, string workDir)
        {
            // incremental reparse on the generated 10,000-line files
            Log("incremental reparse, plan file");
            var plan = MeasureIncremental(Generate10kFile.Plan(settings.PlanCopies), settings);
            Log("incremental reparse, single class");
            var single = MeasureIncremental(Generate10kFile.SingleClass(settings.SingleClassCopies), settings);
            json["incrementalMs10k"] = new JsonObject { ["p50"] = Round(plan.P50), ["p95"] = Round(plan.P95), ["max"] = Round(plan.Max) };
            json["fullReparseMs10k"] = Round(plan.FullReparseMs);

            // incremental reparse on real code (the gate is judged on real code)
            Log("incremental reparse, real code");
            var coreConcat = Concatenate(corpus, XSharpDialect.Core, settings.RealConcatLines);
            var voConcat = Concatenate(corpus, XSharpDialect.VO, settings.RealConcatLines);
            var realCore10k = MeasureRealIncremental("realConcatCore", "largest Core files (no *Defines.prg) appended until >= " + settings.RealConcatLines + " lines: " + string.Join(", ", coreConcat.Files),
                new[] { ("concat-core", coreConcat.Text, XSharpParseOptions.Default) }, settings, fullReparsePerFile: true);
            var realVo10k = MeasureRealIncremental("realConcatVo", "largest VO files appended until >= " + settings.RealConcatLines + " lines: " + string.Join(", ", voConcat.Files),
                new[] { ("concat-vo", voConcat.Text, BenchCorpus.VoOptions) }, settings, fullReparsePerFile: true);
            var largest = corpus.OrderByDescending(c => CountLines(c.Text)).ThenBy(c => c.Path, StringComparer.OrdinalIgnoreCase).Take(settings.RealLargestFiles).ToList();
            var realLargest = MeasureRealIncremental("realLargestFiles", "the " + largest.Count + " largest corpus files, positions uniform over their characters",
                largest.Select(c => (BenchCorpus.ToRelative(c.Path), c.Text, c.Options)).ToList(), settings, fullReparsePerFile: true);
            var realUniform = MeasureRealIncremental("realCorpusUniform", "all corpus files, positions uniform over all corpus characters",
                corpus.Select(c => (BenchCorpus.ToRelative(c.Path), c.Text, c.Options)).ToList(), settings, fullReparsePerFile: false);
            var real10k = EditStats.Pool(realCore10k.Stats, realVo10k.Stats);
            WriteEditCsv(plan.Stats, Path.Combine(workDir, "edits-plan.csv"));
            WriteEditCsv(single.Stats, Path.Combine(workDir, "edits-singleClass.csv"));
            WriteEditCsv(realCore10k.Stats, Path.Combine(workDir, "edits-realConcatCore.csv"));
            WriteEditCsv(realVo10k.Stats, Path.Combine(workDir, "edits-realConcatVo.csv"));
            WriteEditCsv(realLargest.Stats, Path.Combine(workDir, "edits-realLargestFiles.csv"));
            WriteEditCsv(realUniform.Stats, Path.Combine(workDir, "edits-realCorpusUniform.csv"));
            WriteKeystrokeDocuments(workDir, settings, coreConcat.Text, voConcat.Text);
            // typing edits on real code in files of >= 10,000 lines (Core and VO concatenations pooled)
            json["incrementalMsRealCorpus10k"] = new JsonObject
            {
                ["p50"] = Round(real10k.P50),
                ["p95"] = Round(real10k.P95),
                ["max"] = Round(real10k.Max),
                ["edits"] = real10k.Records.Count,
                ["editsOver10Ms"] = real10k.Records.Count(r => r.Ms > SlowEditMs),
                ["fallbackShare"] = real10k.Records.Count == 0 ? 0 : Math.Round((double)real10k.Records.Count(r => !r.Incremental) / real10k.Records.Count, 4),
                ["fullReparseMsCore"] = Round(realCore10k.Files[0].FullReparseMs),
                ["fullReparseMsVo"] = Round(realVo10k.Files[0].FullReparseMs),
                ["withDiagnostics"] = DiagnosticsJson(real10k),
            };
            // the same edits as incrementalMsRealCorpus10k, split per document (the two concatenations)
            json["incremental"] = new JsonObject { ["perDocument"] = PerDocumentJson(real10k) };
            json["incrementalEditStats"] = new JsonObject
            {
                ["plan"] = StatsJson(plan.Stats),
                ["singleClass"] = StatsJson(single.Stats),
                ["realConcatCore"] = RealRunJson(realCore10k),
                ["realConcatVo"] = RealRunJson(realVo10k),
                ["realLargestFiles"] = RealRunJson(realLargest),
                ["realCorpusUniform"] = RealRunJson(realUniform),
            };
            return (plan, single);
        }

        // ---------------------------------------------------------------- full parse

        private sealed class PassTimes
        {
            public PassTimes(List<double> runs) => Runs = runs;

            public List<double> Runs { get; }

            public double Median => Measurements.Median(Runs);
        }

        private static PassTimes MedianOfPasses(MeasurementSettings settings, Func<long> pass)
        {
            var runs = new List<double>();
            for (int i = 0; i < settings.Warmups + settings.Runs; i++)
            {
                var sw = Stopwatch.StartNew();
                pass();
                sw.Stop();
                if (i >= settings.Warmups)
                {
                    runs.Add(sw.Elapsed.TotalMilliseconds);
                }
            }
            return new PassTimes(runs);
        }

        // ---------------------------------------------------------------- incremental

        /// <summary>One document of an incremental run: its full-parse tree (every edit is applied to this tree).</summary>
        private sealed class EditDoc
        {
            public EditDoc(string name, XsSyntaxTree tree, int lines)
            {
                Name = name;
                Tree = tree;
                Lines = lines;
            }

            public string Name { get; }

            public XsSyntaxTree Tree { get; }

            public int Lines { get; }
        }

        /// <summary>One timed edit: time around WithChangedText, outcome, and the GC collections during the call.</summary>
        private sealed class EditRecord
        {
            public int Index, Doc, Position, Gen0, Gen1, Gen2, EntityChars;
            public long AllocatedBytes;
            // fallback edits only (untimed split after the timed call, median of 3): the incremental attempt until it gives up,
            // a full parse of the same (composite) new SourceText, a full parse of a flat string copy of it; -1 otherwise
            public double TryReparseMs = -1, FullParseMs = -1, FullParseStringMs = -1;
            public bool SplitGc;
            // per timed call: GC pause time (GC.GetTotalPauseDuration delta), a background GC finished during the call, thread CPU cycles
            public double PauseMs;
            public bool BackgroundGcEnded;
            public long Cycles;
            public double Ms;
            // GetParseDiagnostics on the new tree, timed right after WithChangedText (the IDE runs both per keystroke)
            public double DiagMs;
            public int DiagGc;
            public double MsWithDiagnostics => Ms + DiagMs;
            public XsReparseOutcome Outcome;
            // the class-member attempt when the edit lay in a class (why the whole class was re-parsed), null otherwise
            public XsReparseOutcome? MemberOutcome;

            public bool Incremental => Outcome.IsIncremental();

            public bool Gc => Gen0 + Gen1 + Gen2 > 0;
        }

        private sealed class EditStats
        {
            public EditStats(IReadOnlyList<EditDoc> docs, List<EditRecord> records)
            {
                Docs = docs;
                Records = records;
            }

            public IReadOnlyList<EditDoc> Docs { get; }

            public List<EditRecord> Records { get; }

            /// <summary>True when <see cref="SplitFallback"/> ran after every fallback edit (perturbs the run, diagnostics only).</summary>
            public bool SplitEnabled { get; set; }

            /// <summary>
            /// Gen2 collections (blocking and background) during the timed loop, and its wall time: an upper bound of the rate of
            /// background GC ends (GCMemoryInfo.Index is a global GC number, so it cannot count background GCs).
            /// </summary>
            public long Gen2Collections { get; set; }

            public double LoopWallMs { get; set; }

            public List<double> Times => Records.Select(r => r.Ms).ToList();

            public double P50 => Percentile(Times, 0.50);

            public double P95 => Percentile(Times, 0.95);

            public double Max => Records.Count == 0 ? 0 : Records.Max(r => r.Ms);

            public double Mean => Records.Count == 0 ? 0 : Records.Average(r => r.Ms);

            public double IncrementalOnlyP95 => Percentile(Records.Where(r => r.Incremental).Select(r => r.Ms).ToList(), 0.95);

            public Dictionary<XsReparseOutcome, int> Outcomes => Records.GroupBy(r => r.Outcome).ToDictionary(g => g.Key, g => g.Count());

            public static EditStats Pool(params EditStats[] parts)
            {
                var docs = new List<EditDoc>();
                var records = new List<EditRecord>();
                foreach (var part in parts)
                {
                    int offset = docs.Count;
                    docs.AddRange(part.Docs);
                    records.AddRange(part.Records.Select(r => new EditRecord
                    {
                        Index = records.Count + r.Index, Doc = r.Doc + offset, Position = r.Position, Ms = r.Ms, DiagMs = r.DiagMs, DiagGc = r.DiagGc, Outcome = r.Outcome, MemberOutcome = r.MemberOutcome,
                        Gen0 = r.Gen0, Gen1 = r.Gen1, Gen2 = r.Gen2, EntityChars = r.EntityChars, AllocatedBytes = r.AllocatedBytes, TryReparseMs = r.TryReparseMs, FullParseMs = r.FullParseMs, FullParseStringMs = r.FullParseStringMs, SplitGc = r.SplitGc, PauseMs = r.PauseMs, BackgroundGcEnded = r.BackgroundGcEnded, Cycles = r.Cycles,
                    }));
                }
                return new EditStats(docs, records);
            }
        }

        /// <summary>
        /// Applies each edit to the full-parse tree of its document and times WithChangedText (the new SourceText is built
        /// before the stopwatch starts). GC.CollectionCount of all generations is read before and after each call, so
        /// slow edits can be attributed to collections. The warm-up edits are not timed.
        /// </summary>
        private static EditStats RunEdits(IReadOnlyList<EditDoc> docs, List<(int Doc, int Position, string Text)> edits, List<(int Doc, int Position, string Text)> warmups, bool splitFallbacks)
        {
            foreach (var (doc, pos, ch) in warmups)
            {
                var tree = docs[doc].Tree;
                tree.WithChangedText(tree.Text.WithChanges(new TextChange(new TextSpan(pos, 0), ch)));
            }
            var records = new List<EditRecord>(edits.Count);
            int loopGen2 = GC.CollectionCount(2);
            var loop = Stopwatch.StartNew();
            for (int i = 0; i < edits.Count; i++)
            {
                var (doc, pos, ch) = edits[i];
                var tree = docs[doc].Tree;
                var newText = tree.Text.WithChanges(new TextChange(new TextSpan(pos, 0), ch));
                int g0 = GC.CollectionCount(0), g1 = GC.CollectionCount(1), g2 = GC.CollectionCount(2);
                long allocated = GC.GetAllocatedBytesForCurrentThread();
                var pause = GC.GetTotalPauseDuration();
                long bgc = GC.GetGCMemoryInfo(GCKind.Background).Index;
                long cycles = ThreadCycles();
                var sw = Stopwatch.StartNew();
                var newTree = (XsSyntaxTree)tree.WithChangedText(newText);
                sw.Stop();
                cycles = ThreadCycles() - cycles;
                var pauseMs = (GC.GetTotalPauseDuration() - pause).TotalMilliseconds;
                bool bgcEnded = GC.GetGCMemoryInfo(GCKind.Background).Index != bgc;
                allocated = GC.GetAllocatedBytesForCurrentThread() - allocated;
                records.Add(new EditRecord
                {
                    Index = i, Doc = doc, Position = pos, Ms = sw.Elapsed.TotalMilliseconds, Outcome = newTree.LastReparseOutcome, MemberOutcome = newTree.LastMemberOutcome,
                    Gen0 = GC.CollectionCount(0) - g0, Gen1 = GC.CollectionCount(1) - g1, Gen2 = GC.CollectionCount(2) - g2, AllocatedBytes = allocated, PauseMs = pauseMs, BackgroundGcEnded = bgcEnded, Cycles = cycles,
                });
                int diagGc = GC.CollectionCount(0);
                var diagSw = Stopwatch.StartNew();
                newTree.GetParseDiagnostics();
                diagSw.Stop();
                records[records.Count - 1].DiagMs = diagSw.Elapsed.TotalMilliseconds;
                records[records.Count - 1].DiagGc = GC.CollectionCount(0) - diagGc;
                records[records.Count - 1].EntityChars = EntityChars(newTree, pos);
                if (splitFallbacks && !records[records.Count - 1].Incremental)
                {
                    SplitFallback(records[records.Count - 1], tree, newText);
                }
            }
            loop.Stop();
            return new EditStats(docs, records)
            {
                SplitEnabled = splitFallbacks,
                Gen2Collections = GC.CollectionCount(2) - loopGen2,
                LoopWallMs = loop.Elapsed.TotalMilliseconds,
            };
        }

        [System.Runtime.InteropServices.DllImport("kernel32.dll")]
        private static extern bool QueryThreadCycleTime(IntPtr threadHandle, out ulong cycleTime);

        [System.Runtime.InteropServices.DllImport("kernel32.dll")]
        private static extern IntPtr GetCurrentThread();

        /// <summary>CPU cycles the current thread has executed (Windows QueryThreadCycleTime; 0 elsewhere).</summary>
        private static long ThreadCycles()
        {
            try
            {
                return QueryThreadCycleTime(GetCurrentThread(), out ulong cycles) ? (long)cycles : 0;
            }
            catch (Exception)
            {
                return 0;
            }
        }

        /// <summary>
        /// Thread cycles per wall-clock millisecond of the edits without a GC in which at least 1 ms was measured:
        /// the reference for a thread that runs undisturbed (cycles/ms = the effective clock).
        /// </summary>
        private static double ReferenceCyclesPerMs(EditStats s)
        {
            var values = s.Records.Where(r => !r.Gc && r.Ms >= 1 && r.Cycles > 0).Select(r => r.Cycles / r.Ms).ToList();
            return Median(values);
        }

        private const int SplitRepetitions = 3;

        /// <summary>
        /// Time split of a fallback edit, measured after (and outside) the timed WithChangedText call, median of
        /// <see cref="SplitRepetitions"/>: (a) XsIncrementalParser.TryReparse until it gives up, (b) XsSyntaxTree.ParseText of
        /// the same new SourceText (the composite text that SourceText.WithChanges returns, as WithChangedText parses it),
        /// (c) ParseText of a flat string copy. WithChangedText = (a) + (b) + creating the tree, so a first call far above
        /// (a) + (b) points at a one-off cost (GC, JIT, OS) rather than at the parser.
        /// </summary>
        private static void SplitFallback(EditRecord record, XsSyntaxTree tree, SourceText newText)
        {
            var green = (XSharp.Syntax.InternalSyntax.CompilationUnitSyntax)tree.Root.Green;
            var flat = SourceText.From(newText.ToString());
            int gc = GC.CollectionCount(0);
            record.TryReparseMs = MedianTime(() => XsIncrementalParser.TryReparse(green, tree.Text, newText, tree.Options, tree.Mode, out _));
            record.FullParseMs = MedianTime(() => XsSyntaxTree.ParseText(newText, tree.Options, tree.Mode));
            record.FullParseStringMs = MedianTime(() => XsSyntaxTree.ParseText(flat, tree.Options, tree.Mode));
            record.SplitGc = GC.CollectionCount(0) != gc;
        }

        private static double MedianTime(Action action)
        {
            var times = new List<double>(SplitRepetitions);
            for (int i = 0; i < SplitRepetitions; i++)
            {
                var sw = Stopwatch.StartNew();
                action();
                sw.Stop();
                times.Add(sw.Elapsed.TotalMilliseconds);
            }
            return Median(times);
        }

        /// <summary>
        /// The non-GC slowness of fallback edits. Always: the cheap probes of the timed call (thread cycles, GC pause, background
        /// GC end) and the base rate of background GC ends. Only with --diagnose-fallbacks: the time split (perturbs the run).
        /// </summary>
        private static JsonObject FallbackSplitJson(EditStats s)
        {
            var fallbacks = s.Records.Where(r => !r.Incremental).ToList();
            var slowNoGc = fallbacks.Where(r => !r.Gc && r.Ms > SlowEditMs).ToList();
            bool split = s.SplitEnabled;
            // upper bound of the chance that a window of the mean slow-edit length sees a background GC end, at the gen2 rate of the whole loop
            double expectedBgcShare = s.LoopWallMs <= 0 || slowNoGc.Count == 0 ? 0 : Math.Min(1.0, s.Gen2Collections * slowNoGc.Average(r => r.Ms) / s.LoopWallMs);
            var noGc = fallbacks.Where(r => !r.Gc).ToList();
            JsonObject Dist(IEnumerable<double> values)
            {
                var list = values.ToList();
                return new JsonObject { ["p50"] = Round(Percentile(list, 0.50)), ["p95"] = Round(Percentile(list, 0.95)), ["max"] = Round(list.DefaultIfEmpty(0).Max()) };
            }
            return new JsonObject
            {
                ["splitEnabled"] = split,
                ["fallbackEdits"] = fallbacks.Count,
                ["fallbackEditsWithoutGc"] = noGc.Count,
                ["firstCallMsWithoutGc"] = Dist(noGc.Select(r => r.Ms)),
                ["tryReparseMs"] = split ? Dist(fallbacks.Select(r => r.TryReparseMs)) : null,
                ["fullParseMs"] = split ? Dist(fallbacks.Select(r => r.FullParseMs)) : null,
                ["fullParseStringMs"] = split ? Dist(fallbacks.Select(r => r.FullParseStringMs)) : null,
                // first timed call minus the repeated (a) + (b): the part of a fallback that a repetition does not reproduce
                ["firstCallExcessMsWithoutGc"] = split ? Dist(noGc.Select(r => r.Ms - r.TryReparseMs - r.FullParseMs)) : null,
                ["editsWhereSplitHadGc"] = split ? JsonValue.Create(fallbacks.Count(r => r.SplitGc)) : null,
                ["referenceCyclesPerMs"] = Math.Round(ReferenceCyclesPerMs(s)),
                // slow (> 10 ms) fallback edits without a GC: share of the wall time the thread executed (cycles / reference rate), GC pause, background GC
                ["slowWithoutGcExecutedShare"] = Dist(noGc.Where(r => r.Ms > SlowEditMs && r.Cycles > 0).Select(r => r.Cycles / ReferenceCyclesPerMs(s) / r.Ms)),
                ["slowWithoutGcPauseMs"] = Dist(noGc.Where(r => r.Ms > SlowEditMs).Select(r => r.PauseMs)),
                ["slowWithoutGcCount"] = slowNoGc.Count,
                ["slowWithoutGcBackgroundGcEnded"] = noGc.Count(r => r.Ms > SlowEditMs && r.BackgroundGcEnded),
                ["gen2CollectionsInRun"] = s.Gen2Collections,
                ["runWallMs"] = Round(s.LoopWallMs),
                ["expectedBackgroundGcEndShareUpperBound"] = Math.Round(expectedBgcShare, 3),
                ["slowestWithoutGc"] = new JsonArray(noGc.OrderByDescending(r => r.Ms).Take(8).Select(r => (JsonNode)new JsonObject
                {
                    ["index"] = r.Index,
                    ["file"] = s.Docs[r.Doc].Name,
                    ["outcome"] = r.Outcome.ToString(),
                    ["firstCallMs"] = Round(r.Ms),
                    ["tryReparseMs"] = split ? JsonValue.Create(Round(r.TryReparseMs)) : null,
                    ["fullParseMs"] = split ? JsonValue.Create(Round(r.FullParseMs)) : null,
                    ["fullParseStringMs"] = split ? JsonValue.Create(Round(r.FullParseStringMs)) : null,
                    ["executedMs"] = r.Cycles > 0 ? Round(r.Cycles / ReferenceCyclesPerMs(s)) : 0,
                    ["gcPauseMs"] = Round(r.PauseMs),
                    ["backgroundGcEnded"] = r.BackgroundGcEnded,
                    ["allocatedKB"] = Math.Round(r.AllocatedBytes / 1024.0, 1),
                }).ToArray()),
            };
        }

        private const double SlowEditMs = 10.0;

        /// <summary>p50/p95/max, the edits above 10 ms with their GC share, the outcomes and the slowest edits with GC deltas.</summary>
        private static JsonObject StatsJson(EditStats s)
        {
            var slow = s.Records.Where(r => r.Ms > SlowEditMs).ToList();
            int fallbacks = s.Records.Count(r => !r.Incremental);
            return new JsonObject
            {
                ["edits"] = s.Records.Count,
                ["p50"] = Round(s.P50),
                ["p95"] = Round(s.P95),
                ["max"] = Round(s.Max),
                ["mean"] = Round(s.Mean),
                ["incrementalOnlyP95"] = Round(s.IncrementalOnlyP95),
                ["withDiagnostics"] = DiagnosticsJson(s),
                ["fallbackShare"] = s.Records.Count == 0 ? 0 : Math.Round((double)fallbacks / s.Records.Count, 4),
                ["editsOver10Ms"] = slow.Count,
                ["editsOver10MsWithGc"] = slow.Count(r => r.Gc),
                ["editsOver10MsFallback"] = slow.Count(r => !r.Incremental),
                ["editsOver10MsFallbackWithoutGc"] = slow.Count(r => !r.Incremental && !r.Gc),
                ["editsOver10MsIncrementalWithoutGc"] = slow.Count(r => r.Incremental && !r.Gc),
                ["editsWithGc"] = s.Records.Count(r => r.Gc),
                ["editsWithGen2"] = s.Records.Count(r => r.Gen2 > 0),
                ["incrementalWithoutGcMax"] = Round(s.Records.Where(r => r.Incremental && !r.Gc).Select(r => r.Ms).DefaultIfEmpty(0).Max()),
                ["incrementalWithoutGcP95"] = Round(Percentile(s.Records.Where(r => r.Incremental && !r.Gc).Select(r => r.Ms).ToList(), 0.95)),
                ["firstTimedEditMs"] = s.Records.Count == 0 ? 0 : Round(s.Records[0].Ms),
                ["outcomes"] = Outcomes(s.Outcomes),
                ["classMemberOutcomes"] = ClassMemberOutcomes(s),
                ["byOutcome"] = ByOutcome(s),
                ["fallbackSplit"] = FallbackSplitJson(s),
                ["slowestEdits"] = new JsonArray(s.Records.OrderByDescending(r => r.Ms).Take(5).Select(r => (JsonNode)new JsonObject
                {
                    ["index"] = r.Index,
                    ["ms"] = Round(r.Ms),
                    ["outcome"] = r.Outcome.ToString(),
                    ["gen0"] = r.Gen0,
                    ["gen1"] = r.Gen1,
                    ["gen2"] = r.Gen2,
                    ["file"] = s.Docs[r.Doc].Name,
                    ["position"] = r.Position,
                    ["entityChars"] = r.EntityChars,
                    ["allocatedKB"] = Math.Round(r.AllocatedBytes / 1024.0, 1),
                }).ToArray()),
            };
        }

        /// <summary>
        /// Per keystroke WithChangedText + GetParseDiagnostics: p50/p95/max and edits over
        /// 10 ms of the sum, and the distribution of GetParseDiagnostics alone.
        /// </summary>
        private static JsonObject DiagnosticsJson(EditStats s)
        {
            var sum = s.Records.Select(r => r.MsWithDiagnostics).ToList();
            var diag = s.Records.Select(r => r.DiagMs).ToList();
            return new JsonObject
            {
                ["p50"] = Round(Percentile(sum, 0.50)),
                ["p95"] = Round(Percentile(sum, 0.95)),
                ["max"] = Round(sum.DefaultIfEmpty(0).Max()),
                ["editsOver10Ms"] = sum.Count(v => v > SlowEditMs),
                ["diagnosticsOnlyP50"] = Round(Percentile(diag, 0.50)),
                ["diagnosticsOnlyP95"] = Round(Percentile(diag, 0.95)),
                ["diagnosticsOnlyMax"] = Round(diag.DefaultIfEmpty(0).Max()),
                ["diagnosticsWithGc"] = s.Records.Count(r => r.DiagGc > 0),
            };
        }

        /// <summary>
        /// Per document of a (pooled) run: <c>file</c>, the edits applied to it, and the p95 of WithChangedText alone (<c>p95Ms</c>)
        /// and of WithChangedText + GetParseDiagnostics (<c>p95MsWithDiagnostics</c>), over the same edits as the aggregate.
        /// </summary>
        private static JsonArray PerDocumentJson(EditStats s)
        {
            var array = new JsonArray();
            for (int d = 0; d < s.Docs.Count; d++)
            {
                var records = s.Records.Where(r => r.Doc == d).ToList();
                array.Add(new JsonObject
                {
                    ["file"] = s.Docs[d].Name,
                    ["edits"] = records.Count,
                    ["p95Ms"] = Round(Percentile(records.Select(r => r.Ms).ToList(), 0.95)),
                    ["p95MsWithDiagnostics"] = Round(Percentile(records.Select(r => r.MsWithDiagnostics).ToList(), 0.95)),
                });
            }
            return array;
        }

        /// <summary>
        /// Edits that lay in a container (namespace, type, enum), grouped by the outcome of the whole edit and of the member
        /// attempt in the innermost container ("Incremental/EntityStartChanged": the container was re-parsed whole because the
        /// member-level attempt gave up with EntityStartChanged), with count and median time. The key keeps its earlier
        /// name for comparisons with older bench JSON.
        /// </summary>
        private static JsonObject ClassMemberOutcomes(EditStats s)
        {
            var result = new JsonObject();
            foreach (var group in s.Records.Where(r => r.MemberOutcome != null).GroupBy(r => r.Outcome + "/" + r.MemberOutcome)
                .OrderByDescending(g => g.Count()).ThenBy(g => g.Key, StringComparer.Ordinal))
            {
                result[group.Key] = new JsonObject
                {
                    ["count"] = group.Count(),
                    ["p50"] = Round(Percentile(group.Select(r => r.Ms).ToList(), 0.50)),
                };
            }
            return result;
        }

        /// <summary>Per outcome: count, p50/p95/max of all its edits and of its edits without a GC, and how many had a GC.</summary>
        private static JsonObject ByOutcome(EditStats s)
        {
            var result = new JsonObject();
            foreach (var group in s.Records.GroupBy(r => r.Outcome).OrderByDescending(g => g.Count()).ThenBy(g => g.Key.ToString(), StringComparer.Ordinal))
            {
                var all = group.Select(r => r.Ms).ToList();
                var noGc = group.Where(r => !r.Gc).Select(r => r.Ms).ToList();
                result[group.Key.ToString()] = new JsonObject
                {
                    ["count"] = all.Count,
                    ["p50"] = Round(Percentile(all, 0.50)),
                    ["p95"] = Round(Percentile(all, 0.95)),
                    ["max"] = Round(all.Max()),
                    ["withGc"] = all.Count - noGc.Count,
                    ["withoutGcP50"] = Round(Percentile(noGc, 0.50)),
                    ["withoutGcP95"] = Round(Percentile(noGc, 0.95)),
                    ["withoutGcMax"] = Round(noGc.DefaultIfEmpty(0).Max()),
                    ["entityCharsMedian"] = Median(group.Select(r => (double)r.EntityChars)),
                    ["allocatedKBMedian"] = Math.Round(Median(group.Select(r => r.AllocatedBytes / 1024.0)), 1),
                };
            }
            return result;
        }

        /// <summary>One CSV line per timed edit (index, file, position, ms, outcome, GC deltas) for later analysis.</summary>
        private static void WriteEditCsv(EditStats s, string path)
        {
            var sb = new StringBuilder("index;file;position;ms;outcome;gen0;gen1;gen2;entityChars;allocatedBytes;pauseMs;backgroundGcEnded;cycles;tryReparseMs;fullParseMs;fullParseStringMs;memberOutcome\r\n");
            foreach (var r in s.Records)
            {
                sb.Append(r.Index).Append(';').Append(s.Docs[r.Doc].Name).Append(';').Append(r.Position).Append(';')
                  .Append(r.Ms.ToString("0.###", CultureInfo.InvariantCulture)).Append(';').Append(r.Outcome).Append(';')
                  .Append(r.Gen0).Append(';').Append(r.Gen1).Append(';').Append(r.Gen2).Append(';').Append(r.EntityChars).Append(';').Append(r.AllocatedBytes).Append(';').Append(r.PauseMs.ToString("0.###", CultureInfo.InvariantCulture)).Append(';').Append(r.BackgroundGcEnded ? 1 : 0).Append(';').Append(r.Cycles).Append(';').Append(r.TryReparseMs.ToString("0.###", CultureInfo.InvariantCulture)).Append(';').Append(r.FullParseMs.ToString("0.###", CultureInfo.InvariantCulture)).Append(';').Append(r.FullParseStringMs.ToString("0.###", CultureInfo.InvariantCulture)).Append(';').Append(r.MemberOutcome?.ToString() ?? "").Append("\r\n");
            }
            File.WriteAllText(path, sb.ToString());
        }

        /// <summary>Length of the top-level entity of <paramref name="tree"/> that contains <paramref name="position"/> (measured after the timed call).</summary>
        private static int EntityChars(XsSyntaxTree tree, int position)
        {
            foreach (var member in tree.Root.Members)
            {
                if (position >= member.FullSpan.Start && position < member.FullSpan.End)
                {
                    return member.FullSpan.Length;
                }
            }
            return 0;
        }

        private static double FullReparseMedian(SourceText text, XSharpParseOptions options, MeasurementSettings settings)
        {
            var full = new List<double>();
            for (int i = 0; i < settings.Warmups + settings.Runs; i++)
            {
                var sw = Stopwatch.StartNew();
                XsSyntaxTree.ParseText(text, options);
                sw.Stop();
                if (i >= settings.Warmups)
                {
                    full.Add(sw.Elapsed.TotalMilliseconds);
                }
            }
            return Median(full);
        }

        private sealed class IncrementalResult
        {
            public GeneratedFile File = null!;
            public EditStats Stats = null!;
            public double FullReparseMs;
            public int Diagnostics;

            public double P50 => Stats.P50;

            public double P95 => Stats.P95;

            public double Max => Stats.Max;

            public double Mean => Stats.Mean;

            public double IncrementalOnlyP95 => Stats.IncrementalOnlyP95;

            public Dictionary<XsReparseOutcome, int> Outcomes => Stats.Outcomes;
        }

        /// <summary>Single-letter inserts at random positions of the body lines of a generated file (see <see cref="RunEdits"/>).</summary>
        private static IncrementalResult MeasureIncremental(GeneratedFile file, MeasurementSettings settings)
        {
            var options = XSharpParseOptions.Default;
            var tree = XsSyntaxTree.ParseText(SourceText.From(file.Text), options);
            var result = new IncrementalResult { File = file, Diagnostics = tree.GetParseDiagnostics().Length };
            result.FullReparseMs = FullReparseMedian(SourceText.From(file.Text), options, settings);
            var docs = new[] { new EditDoc(file.Name, tree, file.Lines) };
            result.Stats = RunEdits(docs,
                RandomBodyEdits(file, settings.IncrementalEdits, settings.Seed),
                RandomBodyEdits(file, settings.IncrementalWarmupEdits, settings.Seed + 1), settings.DiagnoseFallbacks);
            return result;
        }

        private const string TypedLetters = "abcdefghijklmnopqrstuvwxyz";

        /// <summary>Deterministic edits: a random body line, a random column from its first non-blank character to its end, a random letter.</summary>
        private static List<(int Doc, int Position, string Text)> RandomBodyEdits(GeneratedFile file, int count, int seed)
        {
            var random = new Random(seed);
            var edits = new List<(int Doc, int Position, string Text)>(count);
            for (int i = 0; i < count; i++)
            {
                var (start, length) = file.BodyLines[random.Next(file.BodyLines.Count)];
                int pos = start + random.Next(length + 1);
                edits.Add((0, pos, TypedLetters[random.Next(TypedLetters.Length)].ToString()));
            }
            return edits;
        }

        // ---------------------------------------------------------------- incremental on real corpus files

        private sealed class RealRun
        {
            public string Name = "";
            public string Selection = "";
            public EditStats Stats = null!;
            public List<(string Name, int Lines, double FullReparseMs, int Diagnostics)> Files = new List<(string, int, double, int)>();
        }

        /// <summary>
        /// Deterministic typing edits on real code: single-letter inserts at positions chosen uniformly over all characters
        /// of the documents (seed <see cref="MeasurementSettings.Seed"/>; warm-up edits seed + 1). A position between CR
        /// and LF is moved before the CR (nobody types inside a line break).
        /// </summary>
        private static RealRun MeasureRealIncremental(string name, string selection, IReadOnlyList<(string Name, string Text, XSharpParseOptions Options)> documents,
            MeasurementSettings settings, bool fullReparsePerFile)
        {
            var run = new RealRun { Name = name, Selection = selection };
            var docs = new List<EditDoc>();
            foreach (var (docName, text, options) in documents)
            {
                var tree = XsSyntaxTree.ParseText(SourceText.From(text), options);
                int lines = CountLines(text);
                docs.Add(new EditDoc(docName, tree, lines));
                run.Files.Add((docName, lines, fullReparsePerFile ? FullReparseMedian(SourceText.From(text), options, settings) : 0, fullReparsePerFile ? tree.GetParseDiagnostics().Length : 0));
            }
            run.Stats = RunEdits(docs, UniformEdits(documents, settings.IncrementalEdits, settings.Seed), UniformEdits(documents, settings.IncrementalWarmupEdits, settings.Seed + 1), settings.DiagnoseFallbacks);
            return run;
        }

        /// <summary>
        /// Writes the two documents of the per-keystroke runs (the Core and the VO concatenation, concat-core.prg and concat-vo.prg)
        /// and their edit list into the work folder; shared by the incremental runs and <see cref="RunKeystrokeOnly"/>.
        /// </summary>
        private static void WriteKeystrokeDocuments(string workDir, MeasurementSettings settings, string coreText, string voText)
        {
            File.WriteAllText(Path.Combine(workDir, "concat-core.prg"), coreText);
            File.WriteAllText(Path.Combine(workDir, "concat-vo.prg"), voText);
            WriteKeystrokeEdits(workDir, settings, ("concat-core", coreText, "Core"), ("concat-vo", voText, "VO"));
        }

        /// <summary>File of the gate edits for the per-keystroke runs on .NET Framework 4.8 (written by every incremental run).</summary>
        private const string KeystrokeEditsFile = "keystroke-edits.tsv";

        /// <summary>
        /// Writes the edits of the incrementalMsRealCorpus10k runs (same documents, seeds and order as MeasureRealIncremental)
        /// for XsParserBaseline keystroke / newkeystroke: "doc name path dialect length" lines, then per document its warm-up
        /// ("W doc position text") and timed ("E doc position text") edits.
        /// </summary>
        private static void WriteKeystrokeEdits(string workDir, MeasurementSettings settings, params (string Name, string Text, string Dialect)[] docs)
        {
            var sb = new StringBuilder();
            for (int d = 0; d < docs.Length; d++)
            {
                sb.Append("doc\t").Append(docs[d].Name).Append('\t').Append(Path.Combine(workDir, docs[d].Name + ".prg")).Append('\t')
                  .Append(docs[d].Dialect).Append('\t').Append(docs[d].Text.Length).Append("\r\n");
            }
            for (int d = 0; d < docs.Length; d++)
            {
                var single = new[] { (docs[d].Name, docs[d].Text, XSharpParseOptions.Default) };
                foreach (var (kind, edits) in new[] { ("W", UniformEdits(single, settings.IncrementalWarmupEdits, settings.Seed + 1)), ("E", UniformEdits(single, settings.IncrementalEdits, settings.Seed)) })
                {
                    foreach (var (_, pos, text) in edits)
                    {
                        sb.Append(kind).Append('\t').Append(d).Append('\t').Append(pos).Append('\t').Append(text).Append("\r\n");
                    }
                }
            }
            File.WriteAllText(Path.Combine(workDir, KeystrokeEditsFile), sb.ToString());
        }

        /// <summary>
        /// Per-keystroke timing of the gate edits on .NET Framework 4.8 in the XsParserBaseline process: the
        /// old editor path (whole-file SourceWalker.Lex + XsParser.Parse(tokens, TRUE, FALSE), as XSharpClassifier does per
        /// buffer change) and the new parser (WithChangedText, and GetParseDiagnostics), field keystrokeNet48. The new parser
        /// runs twice, in separate processes: newParser applies every edit to the original tree (fixed pattern, the Gate 0
        /// field), newParserChained applies it to the previous edit's text and tree, as an editor does.
        /// </summary>
        private static void MeasureKeystrokeNet48(JsonObject json, MeasurementSettings settings, string workDir, bool includeOldEditorPath = true)
        {
            var list = Path.Combine(workDir, KeystrokeEditsFile);
            JsonObject? oldPath = null;
            if (includeOldEditorPath)
            {
                Log("per keystroke on .NET Framework: old editor path");
                oldPath = RunBaseline(settings, "keystroke", Quote(list), Quote(Path.Combine(workDir, "keystroke-old.csv")));
            }
            Log("per keystroke on .NET Framework: new parser");
            var newPath = RunNewKeystrokeChild(settings, list, Path.Combine(workDir, "keystroke-new.csv"), chained: false);
            Log("per keystroke on .NET Framework: new parser, editor pattern");
            var chainedPath = RunNewKeystrokeChild(settings, list, Path.Combine(workDir, "keystroke-new-chained.csv"), chained: true);
            var keystroke = new JsonObject();
            if (oldPath != null)
            {
                keystroke["oldEditorPath"] = oldPath;
            }
            keystroke["newParser"] = newPath;
            keystroke["newParserChained"] = chainedPath;
            Log("per keystroke on .NET Framework: the VS facade, editor pattern");
            keystroke["facadeChained"] = RunFacadeKeystrokeChild(settings, list, Path.Combine(workDir, "keystroke-facade.csv"));
            keystroke["nativeLexer"] = settings.NativeLexer;
            json["keystrokeNet48"] = keystroke;
        }

        /// <summary>
        /// XsParserBaseline facadekeystroke: the insert-undo chain of newkeystroke chain through
        /// XsIdeDocument.Update, the facade of the VS code model, with reparse and adapter apart; the CSV of the timed inserts to
        /// <paramref name="csv"/>. Returns the child's JSON.
        /// </summary>
        public static JsonObject RunFacadeKeystrokeChild(MeasurementSettings settings, string editList, string csv)
        {
            var probeDir = PrepareProbeDir(settings.CodeAnalysisNetStandard, Path.Combine(Path.GetDirectoryName(Path.GetFullPath(csv))!, "load-probe"));
            return RunBaselineAs(settings, "facadekeystroke", "facadekeystroke", Quote(probeDir), Quote(editList), Quote(csv), settings.LexerArgument);
        }

        /// <summary>
        /// XsParserBaseline facadewalk: one full XsIdeDocument.Parse per file of <paramref name="folder"/> (every
        /// *.prg below it) with the options of the code model walker, parse and adapter apart. The dialect is
        /// <paramref name="dialect"/> (Core or VO) when given, else <see cref="BenchCorpus.DialectFor"/>. The probe folder
        /// (load-probe) goes next to <paramref name="csv"/>, which receives one row per file (index, no path). The list file holds
        /// the absolute paths of the files, so it goes to a temporary folder that is deleted after the child (final review, T4):
        /// the output folder may be committed as evidence. Returns the child's JSON.
        /// </summary>
        public static JsonObject RunFacadeWalkChild(MeasurementSettings settings, string folder, string? dialect, string csv)
        {
            var dir = Path.GetDirectoryName(Path.GetFullPath(csv))!;
            Directory.CreateDirectory(dir);
            var files = Directory.EnumerateFiles(Path.GetFullPath(folder), "*.prg", SearchOption.AllDirectories).OrderBy(f => f, StringComparer.Ordinal);
            var listDir = Path.Combine(Path.GetTempPath(), "xs-facadewalk-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(listDir);
            try
            {
                var list = Path.Combine(listDir, "files.tsv");
                File.WriteAllLines(list, files.Select(f => (dialect ?? (BenchCorpus.DialectFor(f) == XSharpDialect.VO ? "VO" : "Core")) + "\t" + f));
                var probeDir = PrepareProbeDir(settings.CodeAnalysisNetStandard, Path.Combine(dir, "load-probe"));
                return RunBaselineAs(settings, "facadewalk", "facadewalk", Quote(probeDir), Quote(list), Quote(csv), settings.LexerArgument);
            }
            finally
            {
                Directory.Delete(listDir, recursive: true);
            }
        }

        /// <summary>
        /// The dependencies of the netstandard2.0 XSharp.CodeAnalysis.dll (from its deps.json and the NuGet cache) in
        /// <paramref name="dir"/>, for XsParserBaseline commands that use XSharp.Syntax.Ide in its net472 process (roundtrip, seam).
        /// </summary>
        public static string PrepareProbe(MeasurementSettings settings, string dir) => PrepareProbeDir(settings.CodeAnalysisNetStandard, Path.GetFullPath(dir));

        /// <summary>
        /// The two documents and the edit list of the keystroke runs (concat-core.prg, concat-vo.prg, keystroke-edits.tsv) in
        /// <paramref name="dir"/>, as the keystroke runs write them; the input of the VS keystroke replay.
        /// </summary>
        public static void WriteKeystrokeDocs(IReadOnlyList<string> corpusFiles, MeasurementSettings settings, string dir)
        {
            Directory.CreateDirectory(dir);
            var corpus = corpusFiles.Select(f => new CorpusText(f, File.ReadAllText(f), BenchCorpus.OptionsFor(f))).ToList();
            var coreConcat = Concatenate(corpus, XSharpDialect.Core, settings.RealConcatLines);
            var voConcat = Concatenate(corpus, XSharpDialect.VO, settings.RealConcatLines);
            WriteKeystrokeDocuments(Path.GetFullPath(dir), settings, coreConcat.Text, voConcat.Text);
        }

        /// <summary>
        /// XsParserBaseline newkeystroke over an edit list (<see cref="WriteKeystrokeEdits"/> format), the CSV of the timed
        /// edits to <paramref name="csv"/>; <paramref name="chained"/> passes "chain" (the editor pattern). The probe folder
        /// is load-probe next to the CSV. Returns the child's JSON.
        /// </summary>
        public static JsonObject RunNewKeystrokeChild(MeasurementSettings settings, string editList, string csv, bool chained)
        {
            var probeDir = PrepareProbeDir(settings.CodeAnalysisNetStandard, Path.Combine(Path.GetDirectoryName(Path.GetFullPath(csv))!, "load-probe"));
            var args = new List<string> { "newkeystroke", Quote(settings.CodeAnalysisNetStandard), Quote(probeDir), Quote(editList), Quote(csv) };
            if (chained)
            {
                args.Add("chain");
            }
            args.Add(settings.LexerArgument);
            // the chained child is told apart from the fixed one in "processes"
            return RunBaselineAs(settings, chained ? "newkeystroke chain" : "newkeystroke", args.ToArray());
        }

        private static List<(int Doc, int Position, string Text)> UniformEdits(IReadOnlyList<(string Name, string Text, XSharpParseOptions Options)> documents, int count, int seed)
        {
            var starts = new long[documents.Count];
            long total = 0;
            for (int i = 0; i < documents.Count; i++)
            {
                starts[i] = total;
                total += documents[i].Text.Length;
            }
            var random = new Random(seed);
            var edits = new List<(int Doc, int Position, string Text)>(count);
            if (total == 0)
            {
                return edits;
            }
            for (int i = 0; i < count; i++)
            {
                long global = random.NextInt64(total);
                int doc = System.Array.BinarySearch(starts, global);
                if (doc < 0)
                {
                    doc = ~doc - 1;
                }
                while (documents[doc].Text.Length == 0)
                {
                    doc++;
                }
                int pos = (int)(global - starts[doc]);
                var text = documents[doc].Text;
                if (pos > 0 && pos < text.Length && text[pos - 1] == '\r' && text[pos] == '\n')
                {
                    pos--;
                }
                edits.Add((doc, pos, TypedLetters[random.Next(TypedLetters.Length)].ToString()));
            }
            return edits;
        }

        /// <summary>
        /// Whole real files of one dialect, largest first (ties by path), appended until at least <paramref name="targetLines"/>
        /// lines: a real-code file of the size of Gate 0's criterion 2 (no single corpus file reaches 10,000 lines; the
        /// largest has 6,449). Files named *Defines.prg (DEFINE lists only) are skipped.
        /// </summary>
        internal static (string Text, List<string> Files) Concatenate(IReadOnlyList<CorpusText> corpus, XSharpDialect dialect, int targetLines)
        {
            var candidates = corpus
                .Where(c => BenchCorpus.DialectFor(c.Path) == dialect && !c.Path.EndsWith("Defines.prg", StringComparison.OrdinalIgnoreCase))
                .OrderByDescending(c => CountLines(c.Text)).ThenBy(c => c.Path, StringComparer.OrdinalIgnoreCase);
            var sb = new StringBuilder();
            var files = new List<string>();
            int lines = 0;
            foreach (var file in candidates)
            {
                if (lines >= targetLines)
                {
                    break;
                }
                var text = file.Text;
                if (sb.Length > 0 && !(sb[sb.Length - 1] == '\n'))
                {
                    sb.Append("\r\n");
                }
                sb.Append(text);
                if (!text.EndsWith("\n", StringComparison.Ordinal))
                {
                    sb.Append("\r\n");
                }
                files.Add(BenchCorpus.ToRelative(file.Path) + " (" + CountLines(text) + " lines)");
                lines = CountLines(sb.ToString()) - 1;
            }
            return (sb.ToString(), files);
        }

        private static JsonObject RealRunJson(RealRun run)
        {
            var json = StatsJson(run.Stats);
            json["selection"] = run.Selection;
            json["files"] = new JsonArray(run.Files.Take(25).Select(f => (JsonNode)new JsonObject
            {
                ["name"] = f.Name,
                ["lines"] = f.Lines,
                ["fullReparseMs"] = f.FullReparseMs > 0 ? JsonValue.Create(Round(f.FullReparseMs)) : null,
                ["parseDiagnostics"] = f.FullReparseMs > 0 ? JsonValue.Create(f.Diagnostics) : null,
            }).ToArray());
            json["fileCount"] = run.Files.Count;
            json["totalLines"] = run.Files.Sum(f => f.Lines);
            return json;
        }



        private static readonly Regex s_lexerStateTrigger = new Regex(@"/\*|\*/|\b(TEXT|ENDTEXT)\b", RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);

        /// <summary>
        /// Share of the corpus characters that lie on a line with /*, */ or the whole word TEXT or ENDTEXT: the chance
        /// that a random single-line edit hits XsIncrementalParser's LexerStateChange fallback.
        /// </summary>
        private static double LexerStateTriggerShare(IReadOnlyList<CorpusText> corpus)
        {
            long chars = 0, hits = 0;
            foreach (var file in corpus)
            {
                foreach (var line in file.Text.Split('\n'))
                {
                    chars += line.Length + 1;
                    if (s_lexerStateTrigger.IsMatch(line))
                    {
                        hits += line.Length + 1;
                    }
                }
            }
            return chars == 0 ? 0 : (double)hits / chars;
        }

        private static JsonObject FileInfo(IncrementalResult r) => new JsonObject
        {
            ["name"] = r.File.Name,
            ["lines"] = r.File.Lines,
            ["chars"] = r.File.Text.Length,
            ["bodyLines"] = r.File.BodyLines.Count,
            ["parseDiagnostics"] = r.Diagnostics,
        };

        private static JsonObject Outcomes(Dictionary<XsReparseOutcome, int> outcomes)
        {
            var result = new JsonObject();
            foreach (var pair in outcomes.OrderByDescending(p => p.Value).ThenBy(p => p.Key.ToString(), StringComparer.Ordinal))
            {
                result[pair.Key.ToString()] = pair.Value;
            }
            return result;
        }

        // ---------------------------------------------------------------- UDC share

        private sealed class UdcResult
        {
            public double Share;
            public int CandidateFiles;
            public JsonObject Raw = new JsonObject();
        }

        /// <summary>
        /// Random positions, uniform over all characters of the CompilerTests files of the corpus. The baseline process
        /// lexes each file with the VSParser lexer and preprocessor, which marks the source tokens matched by a
        /// user-defined command as UDC_KEYWORD, and counts the positions whose line holds such a token or a
        /// preprocessor-channel token (directive).
        /// </summary>
        private static UdcResult MeasureUdcShare(IReadOnlyList<CorpusText> corpus, MeasurementSettings settings, string workDir)
        {
            var files = corpus.Where(c => BenchCorpus.IsCompilerTestsFile(c.Path) && c.Text.Length > 0).ToList();
            var result = new UdcResult { CandidateFiles = files.Count };
            if (files.Count == 0)
            {
                return result;
            }
            var starts = new long[files.Count];
            long total = 0;
            for (int i = 0; i < files.Count; i++)
            {
                starts[i] = total;
                total += files[i].Text.Length;
            }
            var random = new Random(settings.Seed);
            var rows = new List<(int File, int Position)>(settings.UdcPositions);
            for (int i = 0; i < settings.UdcPositions; i++)
            {
                long global = random.NextInt64(total);
                int index = System.Array.BinarySearch(starts, global);
                if (index < 0)
                {
                    index = ~index - 1;
                }
                rows.Add((index, (int)(global - starts[index])));
            }
            var positionFile = Path.Combine(workDir, "udc-positions.txt");
            File.WriteAllLines(positionFile, rows.OrderBy(r => r.File).Select(r =>
                files[r.File].Path + "\t" + BenchCorpus.DialectFor(files[r.File].Path) + "\t" + r.Position.ToString(CultureInfo.InvariantCulture)));
            result.Raw = RunBaseline(settings, "udc", Quote(positionFile));
            double positions = Num(result.Raw, "positions");
            result.Share = positions > 0 ? Num(result.Raw, "udcOrDirectiveLine") / positions : 0;
            return result;
        }

        // ---------------------------------------------------------------- load time

        private sealed class LoadRun
        {
            public double LoadAndFirstParseMs, LoadFromMs, ProcessWallMs;
            public bool VsParserLoaded;
            public string? Runtime;
        }

        /// <summary>
        /// Starts the baseline process <see cref="MeasurementSettings.LoadProcessStarts"/> times with the load command.
        /// The dependencies of the netstandard2.0 XSharp.CodeAnalysis.dll (System.Collections.Immutable, ...) are copied
        /// from the NuGet package folder, as listed in its deps.json, into a probe folder; the process resolves them
        /// from there (AssemblyResolve), like VS resolves them from its own folders.
        /// </summary>
        private static List<LoadRun> MeasureLoad(MeasurementSettings settings, string workDir)
        {
            var probeDir = PrepareProbeDir(settings.CodeAnalysisNetStandard, Path.Combine(workDir, "load-probe"));
            var runs = new List<LoadRun>();
            for (int i = 0; i < settings.LoadProcessStarts; i++)
            {
                var sw = Stopwatch.StartNew();
                var raw = RunBaseline(settings, "load", Quote(settings.CodeAnalysisNetStandard), Quote(probeDir));
                sw.Stop();
                runs.Add(new LoadRun
                {
                    LoadAndFirstParseMs = Num(raw, "loadAndFirstParseMs"),
                    LoadFromMs = Num(raw, "loadFromMs"),
                    ProcessWallMs = sw.Elapsed.TotalMilliseconds,
                    VsParserLoaded = raw["vsParserOrCodeModelLoaded"]?.GetValue<bool>() ?? false,
                    Runtime = raw["runtime"]?.GetValue<string>(),
                });
            }
            return runs;
        }

        private static string PrepareProbeDir(string codeAnalysisDll, string probeDir)
        {
            Directory.CreateDirectory(probeDir);
            var depsFile = Path.ChangeExtension(codeAnalysisDll, ".deps.json");
            if (!File.Exists(depsFile))
            {
                return probeDir;
            }
            var packages = Environment.GetEnvironmentVariable("NUGET_PACKAGES");
            if (string.IsNullOrEmpty(packages))
            {
                packages = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.UserProfile), ".nuget", "packages");
            }
            using var deps = JsonDocument.Parse(File.ReadAllText(depsFile));
            foreach (var target in deps.RootElement.GetProperty("targets").EnumerateObject())
            {
                foreach (var library in target.Value.EnumerateObject())
                {
                    if (!library.Value.TryGetProperty("runtime", out var runtime))
                    {
                        continue;
                    }
                    var slash = library.Name.IndexOf('/');
                    var id = library.Name.Substring(0, slash).ToLowerInvariant();
                    var version = library.Name.Substring(slash + 1);
                    foreach (var asset in runtime.EnumerateObject())
                    {
                        var source = Path.Combine(packages, id, version, asset.Name.Replace('/', Path.DirectorySeparatorChar));
                        if (File.Exists(source))
                        {
                            File.Copy(source, Path.Combine(probeDir, Path.GetFileName(source)), overwrite: true);
                        }
                    }
                }
            }
            return probeDir;
        }

        // ---------------------------------------------------------------- memory

        /// <summary>
        /// Retained memory of the trees of all corpus files: GC.GetTotalMemory(true) before and after parsing them while
        /// all trees are held. The source strings are held before and after, so they are not counted (the SourceText
        /// wrappers are). Only the green tree and the red root exist after ParseText.
        /// The figure is the trees only, the preprocessor's caches excluded: every parse runs the preprocessor, whose
        /// constructor evicts the cached include files not used in the last 60 s (PPIncludeFile.ClearOldIncludes). A warm-up
        /// pass parses every file once and drops the trees before <c>before</c> is taken, so the standard header and the
        /// includes are cached on both sides of the difference (without it the first parse could evict a cache filled earlier
        /// and make the difference negative).
        /// </summary>
        private static long RetainedBytesNewParser(IReadOnlyList<CorpusText> corpus)
        {
            foreach (var file in corpus)
            {
                XsSyntaxTree.ParseText(SourceText.From(file.Text), file.Options);
            }
            var before = GC.GetTotalMemory(forceFullCollection: true);
            var trees = new List<XsSyntaxTree>(corpus.Count);
            foreach (var file in corpus)
            {
                trees.Add(XsSyntaxTree.ParseText(SourceText.From(file.Text), file.Options));
            }
            var after = GC.GetTotalMemory(forceFullCollection: true);
            GC.KeepAlive(trees);
            GC.KeepAlive(corpus);
            return after - before;
        }

        // ---------------------------------------------------------------- baseline process

        /// <summary>XsParserBaseline breakdown over a keystroke-new.csv; returns the Breakdown members as one object.</summary>
        public static JsonObject RunBreakdownChild(MeasurementSettings settings, string csv) => RunBaseline(settings, "breakdown", Quote(csv));

        private static JsonObject RunBaseline(MeasurementSettings settings, params string[] args) => RunBaselineAs(settings, args[0], args);

        /// <summary>XsParserBaseline with <paramref name="args"/>, recorded in "processes" under <paramref name="label"/>.</summary>
        private static JsonObject RunBaselineAs(MeasurementSettings settings, string label, params string[] args)
        {
            if (!File.Exists(settings.BaselineExe))
            {
                throw new FileNotFoundException("XsParserBaseline.exe not found; build XSharpSyntax.Bench (it builds XsParserBaseline.xsproj)", settings.BaselineExe);
            }
            // XsParserBaseline.exe.config sets developmentMode, which needs DEVPATH (the process crashes without it). Its own
            // folder holds the XSharp.VSParser/XSharp.CodeModel it was built against, so these load instead of the GAC copy.
            var environment = new Dictionary<string, string> { ["DEVPATH"] = Path.GetDirectoryName(Path.GetFullPath(settings.BaselineExe)) + Path.DirectorySeparatorChar };
            return RunChild(settings, settings.BaselineExe, label, environment, args);
        }

        /// <summary>
        /// The bench's own child process (<c>--retained-memory</c>): its apphost next to this assembly, else <c>dotnet</c> with
        /// the assembly as the first argument (the same code runs from the bench and from the test host).
        /// </summary>
        private static (string FileName, string[] Prefix) BenchChild()
        {
            var dll = typeof(Measurements).Assembly.Location;
            var exe = Path.ChangeExtension(dll, ".exe");
            return File.Exists(exe) ? (exe, Array.Empty<string>()) : ("dotnet", new[] { Quote(dll) });
        }

        /// <summary><c>--retained-memory</c> over a corpus list (one path per line) in a fresh bench process; returns its JSON.</summary>
        public static JsonObject RunRetainedMemoryChild(MeasurementSettings settings, string corpusList)
        {
            var (fileName, prefix) = BenchChild();
            return RunChild(settings, fileName, "retained-memory", null, prefix.Concat(new[] { "--retained-memory", Quote(corpusList) }).ToArray());
        }

        /// <summary>
        /// The child side of <see cref="RunRetainedMemoryChild"/>: <see cref="RetainedBytesNewParser"/> over the listed files (no
        /// list: the whole corpus), one JSON line {"retainedBytes", "files", "lines", "process"}; 1 when a file cannot be read.
        /// </summary>
        public static int RetainedMemoryMain(string? corpusList)
        {
            List<CorpusText> corpus;
            try
            {
                var files = corpusList == null ? BenchCorpus.Files() : File.ReadAllLines(corpusList).Where(l => l.Length > 0).ToList();
                corpus = files.Select(f => new CorpusText(f, File.ReadAllText(f), BenchCorpus.OptionsFor(f))).ToList();
            }
            catch (IOException e)
            {
                Console.Error.WriteLine("--retained-memory: " + e.Message);
                return 1;
            }
            var json = new JsonObject
            {
                ["retainedBytes"] = RetainedBytesNewParser(corpus),
                ["files"] = corpus.Count,
                ["lines"] = corpus.Sum(c => CountLines(c.Text)),
                ["process"] = ProcessQos.Describe(Process.GetCurrentProcess()),
            };
            Console.WriteLine(json.ToJsonString());
            return 0;
        }

        /// <summary>
        /// Starts a child process, pins it like the bench and keeps it there (affinity guard), and returns the last JSON
        /// line of its output; the run's <c>processes</c> record it under <paramref name="label"/>.
        /// </summary>
        private static JsonObject RunChild(MeasurementSettings settings, string fileName, string label, IReadOnlyDictionary<string, string>? environment, params string[] args)
        {
            var psi = new ProcessStartInfo(fileName, string.Join(" ", args))
            {
                UseShellExecute = false,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                CreateNoWindow = true,
            };
            foreach (var pair in environment ?? new Dictionary<string, string>())
            {
                psi.Environment[pair.Key] = pair.Value;
            }
            var name = fileName == "dotnet" ? Path.GetFileNameWithoutExtension(args[0].Trim('"')) : Path.GetFileNameWithoutExtension(fileName);
            using var process = Process.Start(psi)!;
            // the child gets the bench's affinity mask and the EcoQoS opt-out; a child that is already gone is recorded, not an error
            var pin = ProcessQos.PinLikeCurrent(process);
            // the guard keeps the child on the bench's mask for the whole run (something resets busy processes after minutes)
            var guard = s_guard;
            guard?.Register(process, label);
            string stdout;
            string stderr;
            try
            {
                var stderrTask = process.StandardError.ReadToEndAsync();
                stdout = process.StandardOutput.ReadToEnd();
                process.WaitForExit();
                stderr = stderrTask.Result;
            }
            finally
            {
                guard?.Unregister(process);
            }
            if (process.ExitCode != 0)
            {
                throw new InvalidOperationException(name + " " + label + " failed (" + process.ExitCode + "): " + stderr + stdout);
            }
            var line = stdout.Split('\n').Select(l => l.Trim()).LastOrDefault(l => l.StartsWith("{", StringComparison.Ordinal));
            if (line == null)
            {
                throw new InvalidOperationException(name + " " + label + " wrote no JSON: " + stdout + stderr);
            }
            var result = JsonNode.Parse(line)!.AsObject();
            BaselineProcesses.Add(new JsonObject
            {
                ["command"] = label,
                ["affinityMask"] = ProcessQos.FormatMask(pin.AffinityMask),
                ["ecoQosOptedOut"] = pin.OptedOut,
                ["exitedBeforePin"] = pin.ExitedBeforePin,
                ["reportedByChild"] = ReportedByChild(result),
                ["repins"] = guard?.RepinsOf(process) ?? 0,
                ["reOptOuts"] = guard?.OptOutsOf(process) ?? 0,
            });
            return result;
        }

        /// <summary>One entry per RunChild call of the current Run / RunIncrementalOnly (the bench runs single-threaded).</summary>
        private static readonly List<JsonObject> BaselineProcesses = new List<JsonObject>();

        private static JsonObject ReportedByChild(JsonObject result)
        {
            var process = result["process"] as JsonObject;
            return new JsonObject
            {
                ["affinityMask"] = process?["affinityMask"]?.DeepClone(),
                ["ecoQosOptedOut"] = process?["ecoQosOptedOut"]?.DeepClone(),
            };
        }

        /// <summary>Writes "processes" and "processCheck" next to "machine"; a mismatch is logged to stderr and the run continues.</summary>
        private static void AddProcessRecords(JsonObject json)
        {
            var benchMask = json["machine"]?["process"]?["affinityMask"]?.GetValue<string>() ?? "";
            var processes = new JsonArray();
            foreach (var entry in BaselineProcesses)
            {
                processes.Add(entry.DeepClone());
            }
            json["processes"] = processes;
            // corrections of the affinity guard (the bench itself and every child); processCheck keeps its meaning
            int benchRepins = s_guard?.RepinsOfCurrent ?? 0;
            if (json["machine"]?["process"] is JsonObject benchProcess)
            {
                benchProcess["repins"] = benchRepins;
                benchProcess["reOptOuts"] = s_guard?.OptOutsOfCurrent ?? 0;
                if (s_requestedMask is long requested)
                {
                    benchProcess["requestedMask"] = ProcessQos.FormatMask(requested);
                }
            }
            json["affinityRepins"] = benchRepins + BaselineProcesses.Sum(e => e["repins"]?.GetValue<int>() ?? 0);
            var check = CheckProcesses(BaselineProcesses, benchMask);
            json["processCheck"] = check;
            if (check != "ok")
            {
                Console.Error.WriteLine(check);
            }
        }

        /// <summary>
        /// "ok", or "mismatch: ..." naming each child (not exited before the pin) whose mask differs from the bench's own mask
        /// or which is not opted out, by the bench's or by the child's own report.
        /// </summary>
        public static string CheckProcesses(IEnumerable<JsonObject> entries, string benchMask)
        {
            var problems = new List<string>();
            foreach (var entry in entries)
            {
                if (entry["exitedBeforePin"]?.GetValue<bool>() == true)
                {
                    continue;
                }
                var command = entry["command"]?.GetValue<string>() ?? "?";
                var mask = entry["affinityMask"]?.GetValue<string>();
                var optedOut = entry["ecoQosOptedOut"]?.GetValue<bool>() == true;
                var reported = entry["reportedByChild"] as JsonObject;
                var reportedMask = reported?["affinityMask"]?.GetValue<string>();
                var reportedOptedOut = reported?["ecoQosOptedOut"]?.GetValue<bool>() == true;
                if (mask != benchMask)
                {
                    problems.Add(command + " affinity " + mask + " (bench " + benchMask + ")");
                }
                if (!optedOut)
                {
                    problems.Add(command + " not opted out of EcoQoS");
                }
                if (reportedMask != benchMask)
                {
                    problems.Add(command + " reports affinity " + (reportedMask ?? "none") + " (bench " + benchMask + ")");
                }
                if (!reportedOptedOut)
                {
                    problems.Add(command + " reports it is not opted out of EcoQoS");
                }
            }
            return problems.Count == 0 ? "ok" : "mismatch: " + string.Join("; ", problems);
        }

        private static string Quote(string path) => "\"" + path + "\"";

        // ---------------------------------------------------------------- helpers

        private static int CountLines(string text)
        {
            int count = 1;
            foreach (var ch in text)
            {
                if (ch == '\n')
                {
                    count++;
                }
            }
            return count;
        }

        private static double Num(JsonObject obj, string name)
        {
            var node = obj[name];
            return node == null ? 0 : node.GetValue<double>();
        }

        private static double Round(double value) => Math.Round(value, 3);

        private static JsonArray JsonArrayOf(IEnumerable<double> values) => new JsonArray(values.Select(v => (JsonNode)JsonValue.Create(Round(v))).ToArray());

        internal static double Median(IEnumerable<double> values)
        {
            var sorted = values.OrderBy(v => v).ToList();
            if (sorted.Count == 0)
            {
                return 0;
            }
            int mid = sorted.Count / 2;
            return sorted.Count % 2 == 1 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2;
        }

        /// <summary>Nearest-rank percentile.</summary>
        private static double Percentile(List<double> values, double p)
        {
            if (values.Count == 0)
            {
                return 0;
            }
            var sorted = values.OrderBy(v => v).ToList();
            int rank = (int)Math.Ceiling(p * sorted.Count);
            return sorted[Math.Max(0, Math.Min(sorted.Count - 1, rank - 1))];
        }

        private static JsonObject Methodology(MeasurementSettings s) => new JsonObject
        {
            ["corpus"] = "src/CompilerTests/Applications/**/*.prg and src/Runtime/**/*.prg (VOSDK and VO CompilerTests apps: VO dialect, others Core); files are read before timing; lines = count of LF + 1 per file",
            ["fullParseMs.newParser"] = (s.UseBenchmarkDotNet ? "BenchmarkDotNet 0.15.8 in-process, monitoring strategy, " : "stopwatch, ") + s.Warmups + " warm-up + " + s.Runs + " measured passes over the corpus, median; XsSyntaxTree.ParseText(text, options, Ide, path) with the absolute .prg path (XsTokenAdapter.LexFile: lexer + preprocessor marking inactive #if code, includes resolved against the file), single thread",
            ["fullParseMs.antlrPlusTransform"] = (s.UseBenchmarkDotNet ? "BenchmarkDotNet as newParser" : "stopwatch as newParser") + "; XSharpSyntaxTree.ParseText(text, options, path) with the .prg path: XSharpLexer + preprocessor (XSharpDefs.xh) + ANTLR parser + tree transformation, ParseLevel Complete (default of XSharpParseOptions)",
            ["fullParseMs.lexPlusXsParser"] = "XsParserBaseline.exe (net472, separate process): per file SourceWalker.Lex (VSParser lexer + preprocessor) + XsParser.Parse(tokens, TRUE, TRUE); " + s.Warmups + " warm-up + " + s.Runs + " measured passes, median; stopwatch; stub IXSharpProject/XProject/XFile, no database",
            ["incrementalMs10k"] = s.IncrementalEdits + " single-letter inserts at random body-line positions (seed " + s.Seed + ") of the generated plan file (200 copies of a 50-line class), each applied to the full-parse tree and timed around WithChangedText; " + s.IncrementalWarmupEdits + " untimed warm-up edits (seed + 1); nearest-rank percentiles",
            ["fullReparseMs10k"] = "XsSyntaxTree.ParseText of the generated plan file, " + s.Warmups + " warm-up + " + s.Runs + " runs, median",
            ["udcEditShare"] = s.UdcPositions + " random positions uniform over the characters of the CompilerTests files (seed " + s.Seed + "); share whose line holds a UDC_KEYWORD token (set by the VSParser preprocessor on source tokens matched by a #command/#translate, incl. XSharpDefs.xh) or a preprocessor-channel token",
            ["codeAnalysisLoadMs"] = "XsParserBaseline.exe load: Assembly.LoadFrom(netstandard2.0 XSharp.CodeAnalysis.dll) + first XsSyntaxTree.ParseText of a 10-line file via reflection, in a fresh net472 process; dependencies from a probe folder; median of " + s.LoadProcessStarts + " process starts",
            ["memoryPerKLineKB"] = "GC.GetTotalMemory(true) after minus before parsing all corpus files while holding the results, source strings held before and after; newParser: measured in a fresh bench process (--retained-memory), the XsSyntaxTree objects (green tree + red root + SourceText wrapper); xsParser: XsParser EntityList + BlockList + Locals of Parse(tokens, TRUE, TRUE), without the token list (xsParserPlusTokensPerKLineKB includes it); KB per 1,000 corpus lines",
            ["fullParseMs.newParserNet48"] = "XsParserBaseline.exe newparse (net472, .NET Framework 4.8, no VSParser/CodeModel loaded): Assembly.LoadFrom(netstandard2.0 XSharp.CodeAnalysis.dll), files pre-read, per file XsSyntaxTree.ParseText(SourceText.From(text), options, Ide, path) with the absolute .prg path by reflection (one MethodInfo.Invoke per file); " + s.Warmups + " warm-up + " + s.Runs + " measured passes, stopwatch median, as lexPlusXsParser: the like-for-like criterion-1 number",
            ["fullParseMs.newParserNet9Stopwatch"] = "the net9 new-parser passes with the stopwatch method of the baseline (" + s.Warmups + " + " + s.Runs + ", median), run before BenchmarkDotNet",
            ["incrementalMsRealCorpus10k"] = "real code, Gate 0 criterion 2: the largest Core files (no *Defines.prg) and the largest VO files, each set appended into one file of >= " + s.RealConcatLines + " lines; per file " + s.IncrementalEdits + " single-letter inserts at positions uniform over all characters (seed " + s.Seed + ", " + s.IncrementalWarmupEdits + " untimed warm-up edits seed + 1, a position between CR and LF moves before the CR), each applied to the full-parse tree and timed around WithChangedText; both runs pooled; details per run in incrementalEditStats",
            ["incrementalEditStats"] = "per run: percentiles, outcomes (XsReparseOutcome), edits over 10 ms split by GC (GC.CollectionCount gen0/1/2 delta around the call) and fallback, the 5 slowest edits; realLargestFiles: the " + s.RealLargestFiles + " largest corpus files; realCorpusUniform: positions uniform over the whole corpus",
        };

        private static JsonObject Machine()
        {
            string cpu = Environment.GetEnvironmentVariable("PROCESSOR_IDENTIFIER") ?? "";
            try
            {
                using var key = Microsoft.Win32.Registry.LocalMachine.OpenSubKey(@"HARDWARE\DESCRIPTION\System\CentralProcessor\0");
                cpu = (key?.GetValue("ProcessorNameString") as string)?.Trim() ?? cpu;
            }
            catch (Exception)
            {
                // keep PROCESSOR_IDENTIFIER
            }
            using var current = Process.GetCurrentProcess();
            return new JsonObject
            {
                ["cpu"] = cpu,
                ["logicalProcessors"] = Environment.ProcessorCount,
                ["process"] = ProcessQos.Describe(current),
                ["os"] = RuntimeInformation.OSDescription,
                ["runtime"] = RuntimeInformation.FrameworkDescription,
                ["serverGC"] = System.Runtime.GCSettings.IsServerGC,
#if DEBUG
                ["benchConfiguration"] = "Debug",
#else
                ["benchConfiguration"] = "Release",
#endif
                ["timestampUtc"] = DateTime.UtcNow.ToString("u", CultureInfo.InvariantCulture),
            };
        }

        private static void PrintTable(JsonObject json)
        {
            Console.WriteLine();
            Console.WriteLine("Parser spike measurements");
            Console.WriteLine(new string('-', 72));
            foreach (var line in Flatten(json, ""))
            {
                Console.WriteLine(line);
            }
        }

        private static IEnumerable<string> Flatten(JsonNode? node, string prefix)
        {
            if (node is JsonObject obj)
            {
                if (prefix == "methodology")
                {
                    yield break;
                }
                foreach (var pair in obj)
                {
                    foreach (var line in Flatten(pair.Value, prefix.Length == 0 ? pair.Key : prefix + "." + pair.Key))
                    {
                        yield return line;
                    }
                }
            }
            else
            {
                yield return prefix.PadRight(52) + " " + (node?.ToJsonString() ?? "null");
            }
        }

        private static void Log(string message) => Console.WriteLine("[" + DateTime.Now.ToString("HH:mm:ss", CultureInfo.InvariantCulture) + "] " + message);
    }
}
