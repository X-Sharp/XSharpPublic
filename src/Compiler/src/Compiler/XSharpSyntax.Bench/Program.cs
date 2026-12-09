//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --all: runs every measurement on the whole corpus and writes Artifacts\parser-spike\results.json.
    /// --incremental-only [--diagnose-fallbacks] [--attach-to &lt;results.json&gt; [--note &lt;text&gt;]]: only the incremental runs
    /// (diagnostics), written to Artifacts\parser-spike\results-incremental.json; --diagnose-fallbacks adds the fallback time split
    /// (perturbs the run; off by default, also for --all); --attach-to copies the fallback diagnosis into results.json.
    /// --antlr-only --reason &lt;text&gt;: re-measures fullParseMs.antlrPlusTransform and replaces it in results.json (with provenance).
    /// --keystroke-only [--edits &lt;n&gt;] [--code-analysis &lt;dll&gt;]: only the per-keystroke runs on .NET Framework 4.8 with the breakdown by
    /// reparse outcome and GC, written to Artifacts\parser-spike\results-keystroke.json.
    /// --facade-walk &lt;folder&gt; [--dialect Core|VO] --out &lt;json&gt;: one full XsIdeDocument.Parse per *.prg below the folder with the options of
    /// the code model walker (XsParserBaseline facadewalk), parse and adapter apart; the CSV of the files goes next to --out (extension .csv).
    /// --micro &lt;glob&gt;: only the micro-benchmarks whose name matches (MicroBenchmarks, BenchmarkDotNet in process, no child process),
    /// artifacts in Artifacts\parser-spike\micro\.
    /// --skim-check &lt;folder|corpus&gt; --out &lt;json&gt; [--dialect Core|VO] [--nostddefs]: the equality gate of the skimming walker parse
    /// (SkimCheck): per file the walker's parse with and without SkipBodies must give the same model; counts only in the JSON.
    /// --pp-dump &lt;list&gt; --out &lt;dir&gt;: the compiler-mode preprocessor over every file of a list (PreprocessorDump): per file the .ppo,
    /// the output tokens (.pp) and the lexer and preprocessor errors (.err) in the folder, for a byte comparison of two runs; counts
    /// only on stdout.
    /// --udc-rules --out &lt;json&gt;: the build times of the UDC rule set (UdcRuleSetTiming): header layer per dialect, file layer of
    /// the 20 corpus files with the most directive lines, XsUdcDirectives.Of on concat-vo.
    /// --lex-measure &lt;folder|corpus&gt; [--dialect D] [--nostddefs] [--runs &lt;n&gt;] --out &lt;json&gt; (LexMeasure): per file the lex, the
    /// whole parse and the allocation of today's lexer and of the native one, single thread, medians; counts and times only.
    /// --lex-parity &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--dialect own|Core|VO|Vulcan|Harbour|XPP|FoxPro|all] [--nostddefs]
    /// [--slice-every &lt;n&gt;] (LexParityCheck): the parity gate, today's lexer against the native one token by token, whole files
    /// and slices; counts only in the JSON, exit code 0 when nothing differs.
    /// --udc-parity &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--dialect ...] [--nostddefs] [--all-statements] (UdcParityCheck): the UDC
    /// results (directive walk, rule sets, statement matches) on XSharpLexer's tokens and on the native producer's are equal; exit code 0 when
    /// nothing differs. --token-parity &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--dialect ...] [--nostddefs] (TokenParityCheck): the
    /// native producer's XSharpTokens equal XSharpLexer's field by field, with the three flags; exit code 0 when nothing differs.
    /// --antlrlex-sites &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--nostddefs] (RuleMatchMeasure): with the native lexer on, the
    /// XSharpLexer constructions of the new path per site after a walker-option, a full-option and a lexer-only pass; counts only.
    /// --udc-match-time &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--nostddefs] [--runs &lt;n&gt;] [--affinity &lt;mask&gt;] (RuleMatchMeasure): the
    /// time in XsUdcMatcher.Match and the whole parse of the UDC files (route native:pp(udc)), switch on and off, medians; the rule sets
    /// are emptied before every pass; --only native|antlr runs one lexer alone (for a profiler).
    /// --udc-build-time &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--nostddefs] [--runs &lt;n&gt;] [--only native|antlr] [--affinity &lt;mask&gt;]
    /// (UdcBuildMeasure): the UDC rule-set builds in a warm process, uncached, with both lexers: the header layers with a warm
    /// and with an emptied include cache, and the file layer of every file with directives; medians.
    /// --compiler-lex-time &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--runs &lt;n&gt;] [--dialect ...] [--nostddefs] [--affinity &lt;mask&gt;]
    /// (CompilerLexMeasure): the time of XSharpLexer.Create(...).GetTokenStream() with LexerMode antlr and native, the engines
    /// alternating, medians of the passes; JSON files, oldMs, nativeMs, ratio (oldMs / nativeMs).
    /// --native-lexer on|off (default on): the lexer of the new parser in --facade-walk, --skim-check, --all and --keystroke-only
    /// (the net48 children get lexer=native or lexer=antlr).
    /// Optional: --out &lt;file&gt;, --seed &lt;n&gt;, --affinity &lt;hex mask&gt; (pins the bench to the mask at once and holds it and its
    /// children there; without it the guard takes the mask the bench was started with).
    /// Internal: --retained-memory [&lt;corpus-list&gt;] is the child process of memoryPerKLineKB.newParser (one JSON line).
    /// </summary>
    public static class Program
    {
        private const string Usage = "usage: XSharp.Syntax.Bench --all | --incremental-only [--diagnose-fallbacks] [--attach-to <results.json> [--note <text>]] | --antlr-only --reason <text> | --keystroke-only [--edits <n>] [--code-analysis <dll>] [--net48] | --micro <glob> | --write-keystroke-docs <dir> [--edits <n>] [--seed <n>] | --prepare-probe <dir> [--code-analysis <dll>] | --analyze-vs-log <log> [--log-old <log>] --out <json> | --facade-walk <folder> [--dialect Core|VO] --out <json> | --skim-check <folder|corpus> --out <json> [--dialect Core|VO] [--nostddefs] | --pp-dump <list> --out <dir> | --udc-rules --out <json> | --lex-measure <folder|corpus> [--dialect D] [--nostddefs] [--runs <n>] --out <json> | --lex-parity <folder|corpus|fixtures> --out <json> [--dialect own|Core|VO|Vulcan|Harbour|XPP|FoxPro|all] [--nostddefs] [--slice-every <n>] | --udc-parity <folder|corpus|fixtures> --out <json> [--dialect D|all] [--nostddefs] [--all-statements] | --token-parity <folder|corpus|fixtures> --out <json> [--dialect D|all] [--nostddefs] | --antlrlex-sites <folder|corpus|fixtures> --out <json> [--nostddefs] | --udc-match-time <folder|corpus|fixtures> --out <json> [--nostddefs] [--runs <n>] | --compiler-lex-time <folder|corpus|fixtures> --out <json> [--dialect D|all] [--nostddefs] [--runs <n>]; all: [--out <file>] [--seed <n>] [--affinity <hex mask>]; --facade-walk, --skim-check, --all, --keystroke-only: [--native-lexer on|off]";

        public static int Main(string[] args)
        {
            bool all = Has(args, "--all");
            bool incrementalOnly = Has(args, "--incremental-only");
            bool antlrOnly = Has(args, "--antlr-only");
            bool keystrokeOnly = Has(args, "--keystroke-only");
            if (Value(args, "--stress") is string stressEdits)
            {
                return Stress.Run(BenchCorpus.Files(), int.Parse(stressEdits, System.Globalization.CultureInfo.InvariantCulture),
                    int.Parse(Value(args, "--seed") ?? "7", System.Globalization.CultureInfo.InvariantCulture));
            }
            if (Has(args, "--retained-memory"))
            {
                // internal: Measurements.Run measures the retained memory of the trees in this fresh process
                return Measurements.RetainedMemoryMain(Value(args, "--retained-memory"));
            }
            if (Value(args, "--write-keystroke-docs") is string docsDir)
            {
                // the keystroke documents and edits only, as input for the VS replay; nothing is measured
                var docSettings = SettingsFrom(args, out var docError);
                if (docSettings == null)
                {
                    Console.Error.WriteLine(docError);
                    return 2;
                }
                Measurements.WriteKeystrokeDocs(BenchCorpus.Files(), docSettings, docsDir);
                Console.WriteLine("written: " + Path.GetFullPath(docsDir));
                return 0;
            }
            if (Value(args, "--analyze-vs-log") is string vsLog)
            {
                // the gate criterion from the intellisense log of a keystroke replay in VS
                var analysisOut = Value(args, "--out");
                if (analysisOut == null)
                {
                    Console.Error.WriteLine("--analyze-vs-log needs --out <json>");
                    return 2;
                }
                return VsLogAnalysis.Main(vsLog, Value(args, "--log-old"), analysisOut);
            }
            if (Value(args, "--prepare-probe") is string probeDir)
            {
                // the probe folder of XsParserBaseline roundtrip / seam; nothing is measured
                var probeSettings = SettingsFrom(args, out var probeError);
                if (probeSettings == null)
                {
                    Console.Error.WriteLine(probeError);
                    return 2;
                }
                Console.WriteLine("written: " + Measurements.PrepareProbe(probeSettings, probeDir));
                return 0;
            }
            if (Value(args, "--facade-walk") is string walkFolder)
            {
                // full XsIdeDocument parses with the walker's options over the *.prg below a folder; the JSON goes to
                // --out, the CSV of the files next to it (same name, extension .csv)
                var walkOut = Value(args, "--out");
                var walkDialect = Value(args, "--dialect");
                if (walkOut == null || !Directory.Exists(walkFolder) ||
                    (Has(args, "--dialect") && walkDialect != "Core" && walkDialect != "VO"))
                {
                    Console.Error.WriteLine("--facade-walk needs an existing folder, --out <json> and, when given, --dialect Core|VO");
                    return 2;
                }
                var walkSettings = SettingsFrom(args, out var walkError);
                if (walkSettings == null)
                {
                    Console.Error.WriteLine(walkError);
                    return 2;
                }
                var walkPinError = ApplyAffinity(walkSettings, ProcessQos.PinCurrent);
                if (walkPinError != null)
                {
                    Console.Error.WriteLine(walkPinError);
                    return 2;
                }
                var walkJson = Measurements.RunFacadeWalkChild(walkSettings, walkFolder, walkDialect, Path.ChangeExtension(Path.GetFullPath(walkOut), ".csv"));
                File.WriteAllText(walkOut, walkJson.ToJsonString(new System.Text.Json.JsonSerializerOptions { WriteIndented = true }));
                Console.WriteLine("written: " + walkOut);
                return 0;
            }
            if (Has(args, "--lex-measure"))
            {
                // the lex and parse times and the allocation of both lexers per file; counts and times only
                return LexMeasure.Execute(args);
            }
            if (Has(args, "--compiler-lex-time"))
            {
                // the compiler's lex step (XSharpLexer.Create(...).GetTokenStream()), LexerMode antlr against native
                return CompilerLexMeasure.Execute(args);
            }
            if (Has(args, "--lex-parity"))
            {
                // the parity gate of the native lexer, token by token; counts only in the JSON
                return LexParityCheck.Execute(args);
            }
            if (Has(args, "--udc-parity"))
            {
                // the UDC results on the native producer's tokens against XSharpLexer's; counts only in the JSON
                return UdcParityCheck.Execute(args);
            }
            if (Has(args, "--token-parity"))
            {
                // the native producer's XSharpTokens against XSharpLexer's, field by field; counts only in the JSON
                return TokenParityCheck.Execute(args);
            }
            if (Has(args, "--antlrlex-sites"))
            {
                // the XSharpLexer constructions of the new path per site, switch on; counts only in the JSON
                return RuleMatchMeasure.Sites(args);
            }
            if (Has(args, "--udc-match-time"))
            {
                // the time in XsUdcMatcher.Match and the whole parse of the UDC files, switch on and off
                return RuleMatchMeasure.MatchTime(args);
            }
            if (Has(args, "--udc-build-time"))
            {
                // the UDC rule-set builds (header and file layers) in a warm process, both lexers
                return UdcBuildMeasure.Execute(args);
            }
            if (Has(args, "--skim-check"))
            {
                // the skimmed walker parse equals the full one, file by file; counts only in the JSON
                return SkimCheck.Execute(args);
            }
            if (Has(args, "--pp-dump"))
            {
                // the compiler-mode preprocessor output per file, for the compiler-unchanged comparison
                return PreprocessorDump.Execute(args);
            }
            if (Has(args, "--bridge-trees"))
            {
                // compiler bridge: the bridged tree of the new parser against ANTLR's, unit by unit
                return Bridge.BridgeTrees.Execute(args);
            }
            if (Has(args, "--bridge-dump"))
            {
                return Bridge.BridgeTrees.Dump(args);
            }
            if (Has(args, "--bridge-selftest"))
            {
                return Bridge.SelfTest.Execute(args);
            }
            if (Has(args, "--bridge-cost"))
            {
                return Bridge.CostSplit.Execute(args);
            }
            if (Has(args, "--udc-rules"))
            {
                // the build times of the UDC rule set
                return UdcRuleSetTiming.Execute(args);
            }
            bool micro = Has(args, "--micro");
            if (!all && !incrementalOnly && !antlrOnly && !keystrokeOnly && !micro)
            {
                Console.Error.WriteLine(Usage);
                return 2;
            }
            var settings = SettingsFrom(args, out var error);
            if (settings == null)
            {
                Console.Error.WriteLine(error);
                Console.Error.WriteLine(Usage);
                return 2;
            }
            var pinError = ApplyAffinity(settings, ProcessQos.PinCurrent);
            if (pinError != null)
            {
                Console.Error.WriteLine(pinError);
                return 2;
            }
            if (micro)
            {
                MicroBenchmarks.Run(settings.MicroFilter!, Path.Combine(BenchCorpus.RepoRoot, "Artifacts", "parser-spike", "micro"));
                return 0;
            }
            if (all)
            {
                Measurements.Run(BenchCorpus.Files(), settings);
            }
            else if (keystrokeOnly)
            {
                Measurements.RunKeystrokeOnly(BenchCorpus.Files(), settings);
            }
            else if (incrementalOnly)
            {
                Measurements.RunIncrementalOnly(BenchCorpus.Files(), settings);
                var attachTo = Value(args, "--attach-to");
                if (attachTo != null)
                {
                    Measurements.AttachFallbackDiagnosis(settings.OutputFile, attachTo, Value(args, "--note"));
                    Console.WriteLine("attached fallbackDiagnosis to: " + attachTo);
                }
            }
            else
            {
                Measurements.RemeasureAntlr(BenchCorpus.Files(), settings, Value(args, "--reason") ?? "re-measured");
            }
            Console.WriteLine("written: " + settings.OutputFile);
            return 0;
        }

        /// <summary>
        /// An explicit --affinity mask is applied before anything runs (a launcher that pins the bench after Process.Start
        /// may be late). Returns null when there is no mask or <paramref name="pin"/> applied it; otherwise a message: a run on a
        /// mask other than the requested one would be measured on the wrong CPUs, so the caller must not start it.
        /// </summary>
        public static string? ApplyAffinity(MeasurementSettings settings, Func<long, bool> pin)
        {
            if (settings.AffinityMask is long mask && !pin(mask))
            {
                return "--affinity: could not pin the bench to " + ProcessQos.FormatMask(mask) + "; nothing was measured";
            }
            return null;
        }

        /// <summary>
        /// The measurement settings of a command line (--out, --seed, --net48, --diagnose-fallbacks, --edits, --code-analysis),
        /// or null with a message in <paramref name="error"/> for an invalid one. Nothing is measured here, so a bad switch fails at once.
        /// </summary>
        public static MeasurementSettings? SettingsFrom(string[] args, out string? error)
        {
            error = null;
            string? microFilter = null;
            bool keystrokeOnly = Has(args, "--keystroke-only");
            if (keystrokeOnly && (Has(args, "--all") || Has(args, "--incremental-only") || Has(args, "--antlr-only")))
            {
                error = "--keystroke-only cannot be combined with --all, --incremental-only or --antlr-only";
                return null;
            }
            if (Has(args, "--micro"))
            {
                if (keystrokeOnly || Has(args, "--all") || Has(args, "--incremental-only") || Has(args, "--antlr-only"))
                {
                    error = "--micro cannot be combined with --all, --incremental-only, --antlr-only or --keystroke-only";
                    return null;
                }
                var glob = Value(args, "--micro");
                if (string.IsNullOrEmpty(glob) || glob.StartsWith("--", StringComparison.Ordinal))
                {
                    error = "--micro needs a benchmark name or glob (" + string.Join(", ", MicroBenchmarks.Names()) + "), got '" + glob + "'";
                    return null;
                }
                if (!MicroBenchmarks.Names().Any(n => MicroBenchmarks.Matches(glob, n)))
                {
                    error = "--micro '" + glob + "' matches no benchmark (" + string.Join(", ", MicroBenchmarks.Names()) + ")";
                    return null;
                }
                microFilter = glob;
            }
            var settings = MeasurementSettings.Full;
            settings.MicroFilter = microFilter;
            settings.DiagnoseFallbacks = Has(args, "--diagnose-fallbacks");
            settings.KeystrokeNet48 = Has(args, "--net48");
            if (!TryNativeLexer(args, out var nativeLexer, out error))
            {
                return null;
            }
            settings.NativeLexer = nativeLexer;
            if (Has(args, "--incremental-only"))
            {
                settings.OutputFile = Path.Combine(BenchCorpus.RepoRoot, "Artifacts", "parser-spike", "results-incremental.json");
            }
            if (keystrokeOnly)
            {
                settings.OutputFile = Path.Combine(BenchCorpus.RepoRoot, "Artifacts", "parser-spike", "results-keystroke.json");
            }
            settings.OutputFile = Value(args, "--out") ?? settings.OutputFile;
            // development runs on a non-gate edit set (the gate seed runs once, in the final --all run)
            if (Value(args, "--seed") is string seed)
            {
                if (!int.TryParse(seed, System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out var seedValue))
                {
                    error = "--seed needs an integer, got '" + seed + "'";
                    return null;
                }
                settings.Seed = seedValue;
            }
            if (Has(args, "--edits"))
            {
                var edits = Value(args, "--edits");
                if (!int.TryParse(edits, System.Globalization.NumberStyles.Integer, System.Globalization.CultureInfo.InvariantCulture, out var editsValue) || editsValue < 1)
                {
                    error = "--edits needs an integer >= 1, got '" + edits + "'";
                    return null;
                }
                settings.IncrementalEdits = editsValue;
            }
            if (Has(args, "--affinity"))
            {
                var text = Value(args, "--affinity");
                if (!TryParseMask(text, out var mask))
                {
                    error = "--affinity needs a non-zero hex mask, e.g. FFFF or 0xFFFF, got '" + text + "'";
                    return null;
                }
                // the bound is the system's mask, not Environment.ProcessorCount: that counts the processors of the affinity
                // the bench was started with (start /affinity 3 gives 2), which would reject a mask the bench may legitimately widen to
                long system = ProcessQos.SystemAffinityMask();
                if ((mask & ~system) != 0)
                {
                    error = "--affinity " + ProcessQos.FormatMask(mask) + " names processors this machine does not have (system mask " + ProcessQos.FormatMask(system) + ")";
                    return null;
                }
                settings.AffinityMask = mask;
            }
            if (Has(args, "--code-analysis"))
            {
                var dll = Value(args, "--code-analysis");
                if (string.IsNullOrEmpty(dll) || !File.Exists(dll))
                {
                    error = "--code-analysis needs an existing file, got '" + dll + "'";
                    return null;
                }
                settings.CodeAnalysisNetStandard = Path.GetFullPath(dll);
            }
            return settings;
        }

        /// <summary>
        /// <c>--native-lexer on|off</c>: <paramref name="native"/> is true without the switch (the default) and for <c>on</c>;
        /// false with a message in <paramref name="error"/> for any other value or no value.
        /// </summary>
        internal static bool TryNativeLexer(string[] args, out bool native, out string? error)
        {
            native = true;
            error = null;
            if (!Has(args, "--native-lexer"))
            {
                return true;
            }
            var text = Value(args, "--native-lexer");
            if (text == "on" || text == "off")
            {
                native = text == "on";
                return true;
            }
            error = "--native-lexer needs on or off, got '" + text + "'";
            return false;
        }

        /// <summary>A positive hex number, with or without 0x; false for null, empty, a sign, another switch, zero or a number above long.MaxValue.</summary>
        private static bool TryParseMask(string? text, out long mask)
        {
            mask = 0;
            if (string.IsNullOrEmpty(text))
            {
                return false;
            }
            if (text.StartsWith("0x", StringComparison.OrdinalIgnoreCase))
            {
                text = text.Substring(2);
            }
            return long.TryParse(text, System.Globalization.NumberStyles.AllowHexSpecifier, System.Globalization.CultureInfo.InvariantCulture, out mask) && mask > 0;
        }

        internal static bool Has(string[] args, string name) => args.Contains(name, StringComparer.OrdinalIgnoreCase);

        internal static string? Value(string[] args, string name)
        {
            int index = Array.FindIndex(args, a => string.Equals(a, name, StringComparison.OrdinalIgnoreCase));
            return index >= 0 && index + 1 < args.Length ? args[index + 1] : null;
        }
    }
}
