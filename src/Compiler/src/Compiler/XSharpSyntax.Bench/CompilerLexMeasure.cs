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
using System.Text.Json.Nodes;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --compiler-lex-time &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--runs &lt;n&gt;] [--dialect ...] [--nostddefs]
    /// [--affinity &lt;hex mask&gt;]: the lex step of the compiler. Per file it times
    /// <c>XSharpLexer.Create(text, file, options).GetTokenStream()</c> with the options' LexerMode <c>antlr</c> (old engine) and
    /// <c>native</c>; one warm-up pass and <c>runs</c> (default 5) measured passes, the engine that goes first alternating from file to
    /// file and from pass to pass. The JSON holds <c>files</c>, <c>oldMs</c> and <c>nativeMs</c> (medians of the pairs' values; the pair mean is the unit), <c>ratio</c>
    /// (oldMs / nativeMs, above 1 = native faster), the per-pass sums, the per-pair ratios and the affinity repins; no path and no file
    /// name. The passes come in pairs, one per order of the engines (the first one lexes the text cold, the second one warm): a pair's
    /// value is the mean of its two passes, <c>runs</c> is rounded up to an even number of passes.
    /// A file that cannot be read or whose lex throws on either engine is left out and counted in <c>failed</c>.
    /// </summary>
    internal static class CompilerLexMeasure
    {
        private const int DefaultRuns = 5;

        internal static int Execute(string[] args)
        {
            var a = ParityArguments.Parse(args, "--compiler-lex-time");
            if (a == null)
            {
                return 2;
            }
            int runs = DefaultRuns;
            if (Program.Has(args, "--runs") &&
                (!int.TryParse(Program.Value(args, "--runs"), NumberStyles.Integer, CultureInfo.InvariantCulture, out runs) || runs < 1))
            {
                Console.Error.WriteLine("--compiler-lex-time: --runs needs an integer >= 1");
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
            var dialect = a.Dialects.First();
            var json = Run(a.Inputs(dialect), runs);
            json["target"] = a.Target;
            json["dialect"] = dialect;
            json["noStdDefs"] = a.NoStdDefs;
            json["affinityRepins"] = guard?.RepinsOfCurrent ?? 0;
            json["process"] = ProcessQos.Describe(Process.GetCurrentProcess());
            ParityArguments.Write(a.Out, json);
            Console.WriteLine("files " + json["files"] + ", failed " + json["failed"] + ", oldMs " + json["oldMs"] + ", nativeMs " + json["nativeMs"] +
                ", ratio " + json["ratio"]);
            return 0;
        }

        /// <summary>Measures <paramref name="inputs"/> (path, options); the JSON has no path.</summary>
        internal static JsonObject Run(IReadOnlyList<(string Path, XSharpParseOptions Options)> inputs, int runs)
        {
            var texts = new List<string>(inputs.Count);
            var names = new List<string>(inputs.Count);
            var antlr = new List<XSharpParseOptions>(inputs.Count);
            var native = new List<XSharpParseOptions>(inputs.Count);
            int failed = 0;
            long chars = 0;
            foreach (var (path, options) in inputs)
            {
                try
                {
                    var text = File.ReadAllText(path);
                    var old = options.WithLexerMode("antlr");
                    var nat = options.WithLexerMode("native");
                    // both engines must lex the file; a crash leaves it out of every pass
                    Lex(text, path, old);
                    Lex(text, path, nat);
                    texts.Add(text);
                    names.Add(path);
                    antlr.Add(old);
                    native.Add(nat);
                    chars += text.Length;
                }
                catch (Exception)
                {
                    failed++;
                }
            }
            var sumsOld = new List<double>();
            var sumsNative = new List<double>();
            var ratios = new List<double>();
            // the engine that goes first on a file lexes the text cold, the second one warm: one pass per order, so the passes are measured
            // in pairs (an odd count of runs gets one more pass) and a pair's value is the mean of its two passes
            int passes = (runs + 1) / 2 * 2;
            for (int pass = 0; pass <= passes; pass++)
            {
                double oldSum = 0, nativeSum = 0;
                GC.Collect();
                GC.WaitForPendingFinalizers();
                GC.Collect();
                for (int i = 0; i < texts.Count; i++)
                {
                    if (((i + pass) & 1) == 0)
                    {
                        oldSum += Time(texts[i], names[i], antlr[i]);
                        nativeSum += Time(texts[i], names[i], native[i]);
                    }
                    else
                    {
                        nativeSum += Time(texts[i], names[i], native[i]);
                        oldSum += Time(texts[i], names[i], antlr[i]);
                    }
                }
                if (pass == 0)
                {
                    continue;
                }
                sumsOld.Add(oldSum);
                sumsNative.Add(nativeSum);
            }
            var pairsOld = new List<double>();
            var pairsNative = new List<double>();
            for (int p = 0; p + 1 < sumsOld.Count; p += 2)
            {
                pairsOld.Add((sumsOld[p] + sumsOld[p + 1]) / 2);
                pairsNative.Add((sumsNative[p] + sumsNative[p + 1]) / 2);
                ratios.Add(pairsNative[^1] > 0 ? pairsOld[^1] / pairsNative[^1] : 0);
            }
            double oldMs = Median(pairsOld);
            double nativeMs = Median(pairsNative);
            return new JsonObject
            {
                ["files"] = texts.Count,
                ["failed"] = failed,
                ["chars"] = chars,
                ["runs"] = runs,
                ["passes"] = passes,
                ["oldMs"] = Round(oldMs),
                ["nativeMs"] = Round(nativeMs),
                ["ratio"] = Round(nativeMs > 0 ? oldMs / nativeMs : 0),
                ["ratioDefinition"] = "oldMs / nativeMs (above 1: native faster)",
                ["passOldMs"] = new JsonArray(sumsOld.Select(v => (JsonNode)Round(v)).ToArray()),
                ["passNativeMs"] = new JsonArray(sumsNative.Select(v => (JsonNode)Round(v)).ToArray()),
                ["pairRatios"] = new JsonArray(ratios.Select(v => (JsonNode)Round(v)).ToArray()),
            };
        }

        private static int Lex(string text, string path, XSharpParseOptions options)
            => XSharpLexer.Create(text, path, options).GetTokenStream().Size;

        private static double Time(string text, string path, XSharpParseOptions options)
        {
            var start = Stopwatch.GetTimestamp();
            Lex(text, path, options);
            return (Stopwatch.GetTimestamp() - start) * 1000.0 / Stopwatch.Frequency;
        }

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
