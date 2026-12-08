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
using System.Text.Json;
using System.Text.Json.Nodes;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --lex-parity &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--dialect own|Core|VO|Vulcan|Harbour|XPP|FoxPro|all]
    /// [--nostddefs] [--slice-every &lt;n&gt;] [--affinity &lt;hex mask&gt;]: the parity gate of the native lexer. Every file
    /// is checked by <see cref="LexParity.CheckFile"/> (today's lexer against the native one without the preprocessor, the whole-file
    /// lex with its outputs, the slices from every n-th line start, default <see cref="LexParity.DefaultSliceEveryLines"/>), in parallel.
    /// <c>own</c> (the default) is each file's own dialect and options: for <c>corpus</c> those of the repo corpus
    /// (<see cref="CorpusFiles.DialectFor"/>, <see cref="CorpusFiles.OptionValuesFor"/>), for <c>fixtures</c> the dialect on the first line
    /// of an IDE fixture and the project options of a FoxPro fixture, for a folder the options of the *.xsproj that compiles the file
    /// (<see cref="ExternalCorpus"/>; a folder without projects: its .prg files in Core). Another dialect is used for every file
    /// without the project options; <c>all</c> runs <c>own</c> and every dialect in turn. <c>--nostddefs</c> adds the option values of a
    /// project that compiles without the standard header (nostddefs+, d:DEBUG;TRACE).
    /// The JSON holds counts and, per difference, only the dialect, the index of the file in the file list, the check (core, file,
    /// slice, crash, nativeFailure), the token index and the field: no path and no text, so the result of a code base outside the
    /// repository can be recorded. The difference counts and slice counts at the top are the sums over the runs (<c>runs</c>: one per
    /// dialect); <c>nativeFailures</c> counts the native whole-file lexes that threw (caught here, nothing compared) and the
    /// native slice lexes that fell back to today's lexer (compared with itself), and <c>slicesBothDefault</c> the slices both lexers
    /// refused (not compared, not in <c>slices</c>). <c>routes</c> counts the files per route of the native whole-file lex, and the
    /// files of <c>native:pp</c> once more per reason (<c>native:pp(udc)</c>, ..., <see cref="XsLexRoutes.Display"/>).
    /// <c>brokenDirective</c> counts the files that differ only by the expected cause (the native lex dropped broken
    /// directive lines of the file and equals today's lex of the text with those lines blanked, <see cref="LexParity.BrokenDirectiveCause.Verified"/>;
    /// check <c>brokendirective</c> in the list), <c>brokenDirectiveInclude</c> those whose dropped line lies in an include while today's
    /// lex failed as a whole (<see cref="LexParity.BrokenDirectiveCause.InInclude"/>, check <c>brokendirective-include</c>): neither is in
    /// <c>fileDifferent</c> nor a failure. Any other difference of such a file is a file difference.
    /// Exit code 0 when <c>coreDifferent</c>, <c>fileDifferent</c>, <c>sliceDifferent</c>, <c>crashes</c> and <c>nativeFailures</c>
    /// are 0, 1 otherwise, 2 for a bad command line.
    /// </summary>
    public static class LexParityCheck
    {
        /// <summary>The differences listed in the JSON at most (the counts are complete).</summary>
        private const int MaxListedDifferences = 1000;

        public static int Execute(string[] args)
        {
            var target = Program.Value(args, "--lex-parity");
            var outFile = Program.Value(args, "--out");
            var dialect = Program.Value(args, "--dialect") ?? LexParity.Own;
            var names = string.Equals(dialect, "all", StringComparison.OrdinalIgnoreCase)
                ? LexParity.Dialects.ToList()
                : LexParity.Dialects.Where(d => string.Equals(d, dialect, StringComparison.OrdinalIgnoreCase)).ToList();
            if (string.IsNullOrEmpty(target) || target.StartsWith("--", StringComparison.Ordinal) || string.IsNullOrEmpty(outFile) ||
                outFile.StartsWith("--", StringComparison.Ordinal) || names.Count == 0)
            {
                Console.Error.WriteLine("--lex-parity needs <folder|corpus|fixtures>, --out <json> and, when given, --dialect own|Core|VO|Vulcan|Harbour|XPP|FoxPro|all");
                return 2;
            }
            int sliceEvery = LexParity.DefaultSliceEveryLines;
            if (Program.Has(args, "--slice-every") &&
                (!int.TryParse(Program.Value(args, "--slice-every"), NumberStyles.Integer, CultureInfo.InvariantCulture, out sliceEvery) || sliceEvery < 1))
            {
                Console.Error.WriteLine("--lex-parity: --slice-every needs an integer >= 1");
                return 2;
            }
            bool corpus = string.Equals(target, "corpus", StringComparison.Ordinal);
            bool fixtures = string.Equals(target, "fixtures", StringComparison.Ordinal);
            if (!corpus && !fixtures && !Directory.Exists(target))
            {
                Console.Error.WriteLine("--lex-parity: the folder does not exist (and is not 'corpus' or 'fixtures')");
                return 2;
            }
            var settings = Program.SettingsFrom(args, out var error);
            if (settings == null)
            {
                Console.Error.WriteLine(error);
                return 2;
            }
            var pinError = Program.ApplyAffinity(settings, ProcessQos.PinCurrent);
            if (pinError != null)
            {
                Console.Error.WriteLine(pinError);
                return 2;
            }
            using var guard = settings.AffinityMask is long mask ? new AffinityGuard(mask, TimeSpan.FromMilliseconds(500)) : null;
            var files = corpus ? CorpusList() : fixtures ? FixtureList() : FolderList(target);
            bool noStdDefs = Program.Has(args, "--nostddefs");
            var watch = Stopwatch.StartNew();
            var json = Run(files, names, noStdDefs, sliceEvery);
            watch.Stop();
            json["target"] = corpus ? "corpus" : fixtures ? "fixtures" : "folder";
            json["dialect"] = names.Count == 1 ? names[0] : "all";
            json["seconds"] = Math.Round(watch.Elapsed.TotalSeconds, 1);
            var directory = Path.GetDirectoryName(Path.GetFullPath(outFile));
            if (!string.IsNullOrEmpty(directory))
            {
                Directory.CreateDirectory(directory);
            }
            File.WriteAllText(outFile, json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }));
            Console.WriteLine("files " + json["files"] + ", runs " + names.Count + ", coreDifferent " + json["coreDifferent"] + ", fileDifferent " + json["fileDifferent"] +
                ", brokenDirective " + json["brokenDirective"] + ", brokenDirectiveInclude " + json["brokenDirectiveInclude"] +
                ", slices " + json["slices"] + " (skipped " + json["slicesSkipped"] + "), sliceDifferent " + json["sliceDifferent"] + ", crashes " + json["crashes"] +
                ", nativeFailures " + json["nativeFailures"] + ", slicesBothDefault " + json["slicesBothDefault"] +
                ", " + watch.Elapsed.TotalSeconds.ToString("F1", CultureInfo.InvariantCulture) + " s");
            Console.WriteLine("written: " + outFile);
            return Different(json) ? 1 : 0;
        }

        private static bool Different(JsonObject json)
            => (long)json["coreDifferent"]! != 0 || (long)json["fileDifferent"]! != 0 || (long)json["sliceDifferent"]! != 0 || (long)json["crashes"]! != 0 ||
               (long)json["nativeFailures"]! != 0;

        /// <summary>A file of the check with its own dialect and option values.</summary>
        public readonly struct Input
        {
            public Input(string path, string dialect, IReadOnlyList<string> values)
            {
                Path = path;
                Dialect = dialect;
                Values = values;
            }

            public string Path { get; }

            public string Dialect { get; }

            public IReadOnlyList<string> Values { get; }
        }

        /// <summary>The repo corpus with the dialects and option values of <see cref="CorpusFiles"/>.</summary>
        public static IReadOnlyList<Input> CorpusList()
            => CorpusFiles.Files().Select(f => new Input(f, CorpusFiles.DialectFor(f), CorpusFiles.OptionValuesFor(f))).ToList();

        /// <summary>The IDE fixtures (dialect from their first line, "// dialect: X") and the FoxPro fixtures (their project's options).</summary>
        public static IReadOnlyList<Input> FixtureList()
        {
            const string prefix = "// dialect: ";
            var tests = Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests");
            var result = new List<Input>();
            foreach (var path in Directory.GetFiles(Path.Combine(tests, "IdeFixtures"), "*.prg").OrderBy(p => p, StringComparer.Ordinal))
            {
                var first = File.ReadLines(path).FirstOrDefault() ?? "";
                var name = first.StartsWith(prefix, StringComparison.Ordinal) ? first.Substring(prefix.Length).Trim() : "Core";
                result.Add(new Input(path, name, Array.Empty<string>()));
            }
            result.AddRange(ExternalCorpus.Files(Path.Combine(tests, "FoxFixtures")).Select(f => new Input(f.Path, f.Dialect, f.Options)));
            return result;
        }

        /// <summary>The files the projects below <paramref name="folder"/> compile, with their options; without projects its .prg files in Core.</summary>
        public static IReadOnlyList<Input> FolderList(string folder)
        {
            var projectFiles = ExternalCorpus.Files(folder);
            if (projectFiles.Count > 0)
            {
                return projectFiles.Select(f => new Input(f.Path, f.Dialect, f.Options)).ToList();
            }
            return SkimCheck.FolderFiles(folder).Select(f => new Input(f, "Core", Array.Empty<string>())).ToList();
        }

        /// <summary>Checks <paramref name="files"/> once per dialect of <paramref name="dialects"/> (<see cref="LexParity.Dialects"/> names).</summary>
        public static JsonObject Run(IReadOnlyList<Input> files, IReadOnlyList<string> dialects, bool noStdDefs, int sliceEvery)
        {
            var runs = new JsonArray();
            var differences = new JsonArray();
            var routes = new int[XsLexRoutes.Count];
            var reasons = new int[XsLexRoutes.Count];
            long coreDifferent = 0, fileDifferent = 0, sliceDifferent = 0, crashes = 0, slices = 0, slicesWithSpans = 0, slicesSkipped = 0;
            long nativeFailures = 0, slicesBothDefault = 0, brokenDirective = 0, brokenDirectiveInclude = 0;
            var options = new Dictionary<string, XSharpParseOptions>(StringComparer.Ordinal);
            foreach (var dialect in dialects)
            {
                bool own = dialect == LexParity.Own;
                var inputs = files.Select(f => (f.Path, OptionsFor(options, own ? f.Dialect : dialect, own ? f.Values : Array.Empty<string>(), noStdDefs))).ToList();
                var results = LexParity.CheckFiles(inputs, sliceEvery);
                var runRoutes = new int[XsLexRoutes.Count];
                var runReasons = new int[XsLexRoutes.Count];
                long runCore = 0, runFile = 0, runSlice = 0, runCrashes = 0, runSlices = 0, runWithSpans = 0, runSkipped = 0;
                long runNativeFailures = 0, runBothDefault = 0, runBroken = 0, runBrokenInclude = 0;
                for (int i = 0; i < results.Length; i++)
                {
                    var r = results[i];
                    if (r.Crash != null || r.Route == null)
                    {
                        runCrashes++;
                        AddDifference(differences, dialect, i, "crash", null);
                        continue;
                    }
                    runSlices += r.Slices;
                    runWithSpans += r.SlicesWithSpans;
                    runSkipped += r.SlicesSkipped;
                    runBothDefault += r.SlicesBothDefault;
                    runRoutes[(int)r.Route.Value]++;
                    if (r.Route == XsLexRoute.NativePreprocessor && r.Reason != null)
                    {
                        runReasons[(int)r.Reason.Value]++;
                    }
                    if (r.NativeFailures > 0)
                    {
                        runNativeFailures += r.NativeFailures;
                        AddDifference(differences, dialect, i, "nativeFailure", null);
                    }
                    if (r.Core != null)
                    {
                        runCore++;
                        AddDifference(differences, dialect, i, "core", r.Core);
                    }
                    // the native path dropped broken directive lines and differs only by them (verified
                    // against today's lex of the blanked text), or by a line in an include while today's lex failed: the expected difference
                    // of its own cause, not a parity failure; every other difference is a file difference
                    if (r.BrokenDirective == LexParity.BrokenDirectiveCause.Verified)
                    {
                        runBroken++;
                        AddDifference(differences, dialect, i, "brokendirective", null);
                    }
                    else if (r.BrokenDirective == LexParity.BrokenDirectiveCause.InInclude)
                    {
                        runBrokenInclude++;
                        AddDifference(differences, dialect, i, "brokendirective-include", null);
                    }
                    if (r.File != null)
                    {
                        runFile++;
                        AddDifference(differences, dialect, i, "file", r.File);
                    }
                    if (r.SliceDifferences > 0)
                    {
                        runSlice += r.SliceDifferences;
                        AddDifference(differences, dialect, i, "slice", r.FirstSlice);
                    }
                }
                runs.Add(new JsonObject
                {
                    ["dialect"] = dialect,
                    ["files"] = results.Length,
                    ["coreDifferent"] = runCore,
                    ["fileDifferent"] = runFile,
                    ["brokenDirective"] = runBroken,
                    ["brokenDirectiveInclude"] = runBrokenInclude,
                    ["sliceDifferent"] = runSlice,
                    ["crashes"] = runCrashes,
                    ["nativeFailures"] = runNativeFailures,
                    ["slices"] = runSlices,
                    ["slicesWithSpans"] = runWithSpans,
                    ["slicesSkipped"] = runSkipped,
                    ["slicesBothDefault"] = runBothDefault,
                    ["routes"] = RouteJson(runRoutes, runReasons),
                });
                Console.WriteLine(dialect + ": files " + results.Length + ", coreDifferent " + runCore + ", fileDifferent " + runFile + ", brokenDirective " + runBroken + ", brokenDirectiveInclude " + runBrokenInclude + ", sliceDifferent " + runSlice +
                    ", crashes " + runCrashes + ", nativeFailures " + runNativeFailures + ", slices " + runSlices + " (with spans " + runWithSpans + ", skipped " +
                    runSkipped + ", both default " + runBothDefault + ")");
                nativeFailures += runNativeFailures;
                slicesBothDefault += runBothDefault;
                for (int r = 0; r < routes.Length; r++)
                {
                    routes[r] += runRoutes[r];
                    reasons[r] += runReasons[r];
                }
                coreDifferent += runCore;
                fileDifferent += runFile;
                brokenDirective += runBroken;
                brokenDirectiveInclude += runBrokenInclude;
                sliceDifferent += runSlice;
                crashes += runCrashes;
                slices += runSlices;
                slicesWithSpans += runWithSpans;
                slicesSkipped += runSkipped;
            }
            return new JsonObject
            {
                ["noStdDefs"] = noStdDefs,
                ["sliceEvery"] = sliceEvery,
                ["sliceLines"] = LexParity.SliceLines,
                ["files"] = files.Count,
                ["coreDifferent"] = coreDifferent,
                ["fileDifferent"] = fileDifferent,
                ["brokenDirective"] = brokenDirective,
                ["brokenDirectiveInclude"] = brokenDirectiveInclude,
                ["sliceDifferent"] = sliceDifferent,
                ["crashes"] = crashes,
                ["nativeFailures"] = nativeFailures,
                ["slices"] = slices,
                ["slicesWithSpans"] = slicesWithSpans,
                ["slicesSkipped"] = slicesSkipped,
                ["slicesBothDefault"] = slicesBothDefault,
                ["routes"] = RouteJson(routes, reasons),
                ["runs"] = runs,
                ["differences"] = differences,
            };
        }

        /// <summary>The options of a dialect and option values, built once per run of the check.</summary>
        private static XSharpParseOptions OptionsFor(Dictionary<string, XSharpParseOptions> cache, string dialect, IReadOnlyList<string> values, bool noStdDefs)
        {
            var key = dialect + "\t" + noStdDefs + "\t" + string.Join("\t", values);
            if (!cache.TryGetValue(key, out var options))
            {
                options = LexParity.OptionsFor(dialect, values, noStdDefs);
                cache[key] = options;
            }
            return options;
        }

        private static void AddDifference(JsonArray differences, string dialect, int index, string check, LexParity.Difference? difference)
        {
            if (differences.Count >= MaxListedDifferences)
            {
                return;
            }
            differences.Add(new JsonObject
            {
                ["dialect"] = dialect,
                ["index"] = index,
                ["check"] = check,
                ["tokenIndex"] = difference?.TokenIndex ?? 0,
                ["field"] = difference?.Field ?? "",
            });
        }

        /// <summary>
        /// The route table of a run: the files per route (<see cref="XsLexRoutes.Name"/>), then the files of <c>native:pp</c> per reason
        /// (<paramref name="ppReasons"/>, indexed by the reason; <see cref="XsLexRoutes.Display"/>: <c>native:pp(udc)</c>, ...). Only
        /// counts above 0. LexMeasure uses it too.
        /// </summary>
        internal static JsonObject RouteJson(int[] routes, int[] ppReasons)
        {
            var json = new JsonObject();
            for (int r = 0; r < routes.Length; r++)
            {
                if (routes[r] > 0)
                {
                    json[XsLexRoutes.Name((XsLexRoute)r)] = routes[r];
                }
            }
            for (int r = 0; r < ppReasons.Length; r++)
            {
                if (ppReasons[r] > 0)
                {
                    json[XsLexRoutes.Display(XsLexRoute.NativePreprocessor, (XsLexRoute)r)] = ppReasons[r];
                }
            }
            return json;
        }
    }
}
