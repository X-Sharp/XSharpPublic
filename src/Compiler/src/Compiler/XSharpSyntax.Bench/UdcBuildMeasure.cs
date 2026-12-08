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
using System.Reflection;
using System.Text.Json.Nodes;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --udc-build-time corpus --out &lt;json&gt; [--runs n] [--only native|antlr] [--affinity &lt;mask&gt;]: the UDC rule-set builds
    /// of the repo corpus in a warm process, uncached (<c>XsUdcRuleSets.BuildHeader</c> / <c>BuildFile</c>), with both lexers, the
    /// order alternating, median of the passes (one warm-up pass first):
    /// <list type="bullet">
    /// <item><c>headerWarmMs</c>: the header layers (one per dialect of the corpus) with the include files in the include cache;</item>
    /// <item><c>headerColdCacheMs</c>: the same after the include cache was emptied (the include files are lexed again);</item>
    /// <item><c>fileLayersMs</c>: the file layer of every corpus file with directive lines, on its header layer.</item>
    /// </list>
    /// The JSON holds counts and times only. The cold-process figure is <c>udcBuildMs</c> of <c>--skim-check</c>.
    /// </summary>
    public static class UdcBuildMeasure
    {
        private const int DefaultRuns = 5;

        public static int Execute(string[] args)
        {
            var a = ParityArguments.Parse(args, "--udc-build-time");
            if (a == null)
            {
                return 2;
            }
            int runs = DefaultRuns;
            if (Program.Has(args, "--runs") &&
                (!int.TryParse(Program.Value(args, "--runs"), NumberStyles.Integer, CultureInfo.InvariantCulture, out runs) || runs < 1))
            {
                Console.Error.WriteLine("--udc-build-time: --runs needs an integer >= 1");
                return 2;
            }
            // --only native|antlr: one lexer alone (for a profiler)
            var only = Program.Value(args, "--only");
            if (Program.Has(args, "--only") && only != "native" && only != "antlr")
            {
                Console.Error.WriteLine("--udc-build-time: --only needs native or antlr");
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

            // the files with directive lines, and one header input per options object
            var files = new List<(string Path, XSharpParseOptions Options, IReadOnlyList<XsUdcDirective> Directives)>();
            var headers = new Dictionary<XSharpParseOptions, string>(ReferenceComparer.Instance);
            var byKey = new Dictionary<string, XSharpParseOptions>(StringComparer.Ordinal);
            int directiveCount = 0;
            foreach (var f in a.Files)
            {
                string text;
                try
                {
                    text = File.ReadAllText(f.Path);
                }
                catch (IOException)
                {
                    continue;
                }
                var optionsKey = f.Dialect + "\t" + string.Join("\t", f.Values);
                if (!byKey.TryGetValue(optionsKey, out var options))
                {
                    options = LexParity.OptionsFor(f.Dialect, f.Values, a.NoStdDefs);
                    byKey[optionsKey] = options;
                    headers[options] = f.Path;
                }
                var source = SourceText.From(text);
                IReadOnlyList<XsUdcDirective> directives;
                try
                {
                    var tree = XsSyntaxTree.ParseText(source, options, XsParseMode.Ide, f.Path, false, XsUdcRulesMode.Build, XsLexerKind.Native);
                    directives = XsUdcDirectives.Of(source, XsUdcDirectives.Walk(tree));
                }
                catch (Exception)
                {
                    continue;
                }
                if (directives.Count > 0)
                {
                    files.Add((f.Path, options, directives));
                    directiveCount += directives.Count;
                }
            }

            var samples = new Dictionary<string, List<double>>(StringComparer.Ordinal);
            void add(string key, double ms, bool keep)
            {
                if (!keep)
                {
                    return;
                }
                if (!samples.TryGetValue(key, out var list))
                {
                    list = new List<double>();
                    samples[key] = list;
                }
                list.Add(ms);
            }
            int failed = 0;
            for (int pass = 0; pass <= runs; pass++)
            {
                bool keep = pass > 0;
                foreach (bool native in (pass & 1) == 0 ? new[] { true, false } : new[] { false, true })
                {
                    if (only != null && native != (only == "native"))
                    {
                        continue;
                    }
                    var kind = native ? XsLexerKind.Native : XsLexerKind.Antlr;
                    var name = native ? "native" : "antlr";
                    var layers = new Dictionary<XSharpParseOptions, XsUdcRuleSet>(ReferenceComparer.Instance);
                    foreach (var pair in headers)
                    {
                        layers[pair.Key] = XsUdcRuleSets.BuildHeader(pair.Key, pair.Value, kind);
                    }
                    Collect();
                    long start = Stopwatch.GetTimestamp();
                    foreach (var pair in headers)
                    {
                        XsUdcRuleSets.BuildHeader(pair.Key, pair.Value, kind);
                    }
                    add("headerWarmMs-" + name, Elapsed(start), keep);
                    ClearIncludeCache();
                    Collect();
                    start = Stopwatch.GetTimestamp();
                    foreach (var pair in headers)
                    {
                        XsUdcRuleSets.BuildHeader(pair.Key, pair.Value, kind);
                    }
                    add("headerColdCacheMs-" + name, Elapsed(start), keep);
                    Collect();
                    failed = 0;
                    start = Stopwatch.GetTimestamp();
                    foreach (var (path, options, directives) in files)
                    {
                        try
                        {
                            XsUdcRuleSets.BuildFile(options, path, directives, layers[options], kind);
                        }
                        catch (Exception)
                        {
                            failed++;
                        }
                    }
                    add("fileLayersMs-" + name, Elapsed(start), keep);
                }
            }
            var json = new JsonObject
            {
                ["noStdDefs"] = a.NoStdDefs,
                ["runs"] = runs,
                ["headerLayers"] = headers.Count,
                ["fileLayers"] = files.Count,
                ["fileLayersFailed"] = failed,
                ["directives"] = directiveCount,
            };
            foreach (var pair in samples.OrderBy(p => p.Key, StringComparer.Ordinal))
            {
                var sorted = pair.Value.OrderBy(v => v).ToList();
                json[pair.Key] = Math.Round(sorted[sorted.Count / 2], 3);
            }
            json["affinityRepins"] = guard?.RepinsOfCurrent ?? 0;
            Console.WriteLine(json.ToJsonString());
            ParityArguments.Write(a.Out, json);
            return 0;
        }

        /// <summary>The options objects by reference (one per dialect and option values; their <c>Equals</c> does not compare the dialect).</summary>
        private sealed class ReferenceComparer : IEqualityComparer<XSharpParseOptions>
        {
            internal static readonly ReferenceComparer Instance = new ReferenceComparer();

            public bool Equals(XSharpParseOptions? x, XSharpParseOptions? y) => ReferenceEquals(x, y);

            public int GetHashCode(XSharpParseOptions obj) => System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(obj);
        }

        private static double Elapsed(long start) => (Stopwatch.GetTimestamp() - start) * 1000.0 / Stopwatch.Frequency;

        private static void Collect()
        {
            GC.Collect();
            GC.WaitForPendingFinalizers();
            GC.Collect();
        }

        /// <summary>Empties the preprocessor's include caches: the conditionals-only one and the token cache (private, by reflection).</summary>
        private static void ClearIncludeCache()
        {
            XSharpPreprocessor.ClearIncludeCache();
            var cache = typeof(XSharpPreprocessor.PPIncludeFile).GetField("cache", BindingFlags.NonPublic | BindingFlags.Static)?.GetValue(null);
            if (cache == null)
            {
                throw new InvalidOperationException("PPIncludeFile.cache not found");
            }
            cache.GetType().GetMethod("Clear")!.Invoke(cache, null);
        }
    }
}
