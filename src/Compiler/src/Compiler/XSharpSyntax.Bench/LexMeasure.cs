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
using LanguageService.CodeAnalysis.Text;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --lex-measure &lt;folder|corpus&gt; [--dialect Core|VO|XPP|Harbour|FoxPro] [--nostddefs] [--runs &lt;n&gt;] --out &lt;json&gt;
    /// [--affinity &lt;hex mask&gt;]: one warm-up pass and <c>runs</c> (default 5) measured passes over the files, on one
    /// thread. In a pass every file is processed with today's lexer (<see cref="XsLexerKind.Antlr"/>) and with the native one
    /// (<see cref="XsLexerKind.Native"/>), the side that goes first alternating from file to file and from pass to pass. Per side and
    /// file it times <see cref="XsLex.File"/> (<c>lexMs</c>), <see cref="XsSyntaxTree.ParseText(SourceText, LanguageService.CodeAnalysis.XSharp.XSharpParseOptions, XsParseMode, string, bool, XsUdcRulesMode, XsLexerKind)"/>
    /// (<c>parseMs</c>, which includes the lex and the UDC rule match) and the memory the parse allocates (<c>allocMB</c>,
    /// <see cref="GC.GetAllocatedBytesForCurrentThread"/>). The JSON holds, per side, the median of the passes' sums over all files, the
    /// number of files and characters, the files per route of the native lexer (<c>routes</c>: <c>native</c>, <c>native:cond</c>,
    /// <c>native:pp</c> and <c>native:pp</c> once more per reason: <c>native:pp(udc)</c>, ...; a file whose native lex
    /// throws counts in <c>failed</c>) and the corrections of the affinity guard. It holds no path and no file name: the files may belong to a code base outside the
    /// repository. <c>corpus</c> is <see cref="BenchCorpus.Files"/>; a folder is its files with the extension .prg exactly, below it.
    /// </summary>
    public static class LexMeasure
    {
        private const int DefaultRuns = 5;

        public static int Execute(string[] args)
        {
            var target = Program.Value(args, "--lex-measure");
            var outFile = Program.Value(args, "--out");
            var dialect = Program.Value(args, "--dialect");
            if (string.IsNullOrEmpty(target) || target.StartsWith("--", StringComparison.Ordinal) || string.IsNullOrEmpty(outFile) ||
                outFile.StartsWith("--", StringComparison.Ordinal) || (Program.Has(args, "--dialect") && (dialect == null || !XsIdeDocument.Supports(dialect))))
            {
                Console.Error.WriteLine("--lex-measure needs <folder|corpus>, --out <json> and, when given, --dialect Core|VO|XPP|Harbour|FoxPro");
                return 2;
            }
            int runs = DefaultRuns;
            if (Program.Has(args, "--runs") &&
                (!int.TryParse(Program.Value(args, "--runs"), NumberStyles.Integer, CultureInfo.InvariantCulture, out runs) || runs < 1))
            {
                Console.Error.WriteLine("--lex-measure: --runs needs an integer >= 1");
                return 2;
            }
            bool corpus = string.Equals(target, "corpus", StringComparison.Ordinal);
            if (!corpus && !Directory.Exists(target))
            {
                Console.Error.WriteLine("--lex-measure: the folder does not exist (and is not 'corpus')");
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
            dialect = dialect == null ? null : SkimCheck.CanonicalDialect(dialect);
            var files = corpus ? BenchCorpus.Files() : SkimCheck.FolderFiles(target);
            // the guard keeps the bench on the mask of --affinity (a background thread polls; the corrections are counted)
            using var guard = settings.AffinityMask is long mask ? new AffinityGuard(mask, TimeSpan.FromMilliseconds(500)) : null;
            var watch = Stopwatch.StartNew();
            var json = Run(files, dialect, Program.Has(args, "--nostddefs"), runs);
            watch.Stop();
            json["affinityRepins"] = guard?.RepinsOfCurrent ?? 0;
            json["process"] = ProcessQos.Describe(Process.GetCurrentProcess());
            var directory = Path.GetDirectoryName(Path.GetFullPath(outFile));
            if (!string.IsNullOrEmpty(directory))
            {
                Directory.CreateDirectory(directory);
            }
            File.WriteAllText(outFile, json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }));
            Console.WriteLine("files " + json["files"] + ", failed " + json["failed"] + ", lexMs " + json["lexMs"]!.ToJsonString() + ", parseMs " +
                json["parseMs"]!.ToJsonString() + ", " + watch.Elapsed.TotalSeconds.ToString("F1", CultureInfo.InvariantCulture) + " s");
            Console.WriteLine("written: " + outFile);
            return 0;
        }

        /// <summary>The measurements of one file in one pass: lex time, parse time and parse allocation of the two sides.</summary>
        private struct Sample
        {
            public double LexAntlr, LexNative, ParseAntlr, ParseNative;
            public long AllocAntlr, AllocNative;
            /// <summary>The native lex took the route <c>native:pp</c>.</summary>
            public bool Preprocessor;
        }

        /// <summary>
        /// Measures <paramref name="files"/> (a file that cannot be read or crashes on either side is left out and counted in
        /// <c>failed</c>). <paramref name="dialect"/> is Core, VO, XPP, Harbour or FoxPro for all files, or null for
        /// <see cref="BenchCorpus.DialectFor"/> of each. The JSON has no path.
        /// </summary>
        public static JsonObject Run(IReadOnlyList<string> files, string? dialect, bool noStdDefs, int runs)
        {
            var texts = new List<string>(files.Count);
            var paths = new List<string>(files.Count);
            var options = new List<LanguageService.CodeAnalysis.XSharp.XSharpParseOptions>(files.Count);
            var optionsByDialect = new Dictionary<string, LanguageService.CodeAnalysis.XSharp.XSharpParseOptions>(StringComparer.Ordinal);
            long chars = 0;
            int failed = 0;
            foreach (var file in files)
            {
                try
                {
                    var text = File.ReadAllText(file);
                    var name = dialect ?? (BenchCorpus.DialectFor(file) == LanguageService.CodeAnalysis.XSharp.XSharpDialect.VO ? "VO" : "Core");
                    if (!optionsByDialect.TryGetValue(name, out var parseOptions))
                    {
                        var values = new List<string> { "dialect:" + name };
                        if (noStdDefs)
                        {
                            values.Add("nostddefs+");
                            values.Add("d:DEBUG;TRACE");
                        }
                        parseOptions = XsIdeAdapter.ParseOptionsFor(name, values);
                        optionsByDialect[name] = parseOptions;
                    }
                    texts.Add(text);
                    paths.Add(file);
                    options.Add(parseOptions);
                    chars += text.Length;
                }
                catch (IOException)
                {
                    failed++;
                }
            }

            var routes = new int[XsLexRoutes.Count];
            var reasons = new int[XsLexRoutes.Count];
            var lexAntlr = new List<double>();
            var lexNative = new List<double>();
            var parseAntlr = new List<double>();
            var parseNative = new List<double>();
            var allocAntlr = new List<double>();
            var allocNative = new List<double>();
            var skipped = new bool[texts.Count];
            // the same sums over the files of the route native:pp alone (the UDC files and the other preprocessor routes)
            var ppLexAntlr = new List<double>();
            var ppLexNative = new List<double>();
            var ppParseAntlr = new List<double>();
            var ppParseNative = new List<double>();
            int ppCount = 0;
            for (int pass = 0; pass <= runs; pass++)
            {
                bool warmup = pass == 0;
                double sumLexA = 0, sumLexN = 0, sumParseA = 0, sumParseN = 0;
                long sumAllocA = 0, sumAllocN = 0;
                double ppLexA = 0, ppLexN = 0, ppParseA = 0, ppParseN = 0;
                int ppFiles = 0;
                GC.Collect();
                GC.WaitForPendingFinalizers();
                GC.Collect();
                for (int i = 0; i < texts.Count; i++)
                {
                    if (skipped[i])
                    {
                        continue;
                    }
                    Sample sample;
                    try
                    {
                        sample = MeasureFile(texts[i], options[i], paths[i], antlrFirst: ((i + pass) & 1) == 0, warmup ? routes : null, reasons);
                    }
                    catch (Exception)
                    {
                        // the file crashes a lexer or the parser: out of every pass (a crash in the warm-up pass leaves the sums of the others unchanged)
                        skipped[i] = true;
                        failed++;
                        continue;
                    }
                    sumLexA += sample.LexAntlr;
                    sumLexN += sample.LexNative;
                    sumParseA += sample.ParseAntlr;
                    sumParseN += sample.ParseNative;
                    sumAllocA += sample.AllocAntlr;
                    sumAllocN += sample.AllocNative;
                    if (sample.Preprocessor)
                    {
                        ppFiles++;
                        ppLexA += sample.LexAntlr;
                        ppLexN += sample.LexNative;
                        ppParseA += sample.ParseAntlr;
                        ppParseN += sample.ParseNative;
                    }
                }
                if (warmup)
                {
                    continue;
                }
                ppCount = ppFiles;
                ppLexAntlr.Add(ppLexA);
                ppLexNative.Add(ppLexN);
                ppParseAntlr.Add(ppParseA);
                ppParseNative.Add(ppParseN);
                lexAntlr.Add(sumLexA);
                lexNative.Add(sumLexN);
                parseAntlr.Add(sumParseA);
                parseNative.Add(sumParseN);
                allocAntlr.Add(sumAllocA / 1048576.0);
                allocNative.Add(sumAllocN / 1048576.0);
            }

            var routeJson = LexParityCheck.RouteJson(routes, reasons);
            return new JsonObject
            {
                ["dialect"] = dialect ?? "perFile",
                ["noStdDefs"] = noStdDefs,
                ["runs"] = runs,
                ["files"] = texts.Count - skipped.Count(s => s),
                ["failed"] = failed,
                ["chars"] = chars,
                ["lexMs"] = Pair(lexAntlr, lexNative),
                ["parseMs"] = Pair(parseAntlr, parseNative),
                ["allocMB"] = Pair(allocAntlr, allocNative),
                ["preprocessorRoute"] = new JsonObject
                {
                    ["files"] = ppCount,
                    ["lexMs"] = Pair(ppLexAntlr, ppLexNative),
                    ["parseMs"] = Pair(ppParseAntlr, ppParseNative),
                },
                ["routes"] = routeJson,
            };
        }

        /// <summary>
        /// One file: lex and parse with the two lexers, the side that goes first as given; the routes of the native lex are counted when
        /// <paramref name="routes"/> is not null, a <c>native:pp</c> lex in <paramref name="ppReasons"/> per reason as well.
        /// </summary>
        private static Sample MeasureFile(string text, LanguageService.CodeAnalysis.XSharp.XSharpParseOptions options, string path, bool antlrFirst, int[]? routes,
            int[] ppReasons)
        {
            var sample = new Sample();
            for (int k = 0; k < 2; k++)
            {
                var kind = (k == 0) == antlrFirst ? XsLexerKind.Antlr : XsLexerKind.Native;
                var start = Stopwatch.GetTimestamp();
                XsLex.File(text, options, path, kind, collectDirectives: true, out var lex);
                var ms = Elapsed(start);
                if (kind == XsLexerKind.Antlr)
                {
                    sample.LexAntlr = ms;
                }
                else
                {
                    sample.LexNative = ms;
                    sample.Preprocessor = lex.Route == XsLexRoute.NativePreprocessor;
                    if (routes != null)
                    {
                        routes[(int)lex.Route]++;
                        if (lex.Route == XsLexRoute.NativePreprocessor)
                        {
                            ppReasons[(int)lex.Reason]++;
                        }
                    }
                }
            }
            for (int k = 0; k < 2; k++)
            {
                var kind = (k == 0) == antlrFirst ? XsLexerKind.Antlr : XsLexerKind.Native;
                var source = SourceText.From(text);
                long allocated = GC.GetAllocatedBytesForCurrentThread();
                var start = Stopwatch.GetTimestamp();
                XsSyntaxTree.ParseText(source, options, XsParseMode.Ide, path, false, XsUdcRulesMode.Build, kind);
                var ms = Elapsed(start);
                allocated = GC.GetAllocatedBytesForCurrentThread() - allocated;
                if (kind == XsLexerKind.Antlr)
                {
                    sample.ParseAntlr = ms;
                    sample.AllocAntlr = allocated;
                }
                else
                {
                    sample.ParseNative = ms;
                    sample.AllocNative = allocated;
                }
            }
            return sample;
        }

        private static double Elapsed(long start) => (Stopwatch.GetTimestamp() - start) * 1000.0 / Stopwatch.Frequency;

        private static JsonObject Pair(List<double> antlr, List<double> native)
            => new JsonObject { ["antlr"] = Round(Median(antlr)), ["native"] = Round(Median(native)) };

        private static double Round(double value) => Math.Round(value, 3);

        private static double Median(List<double> values)
        {
            if (values.Count == 0)
            {
                return 0;
            }
            var sorted = values.OrderBy(v => v).ToList();
            int mid = sorted.Count / 2;
            return sorted.Count % 2 == 1 ? sorted[mid] : (sorted[mid - 1] + sorted[mid]) / 2;
        }
    }
}
