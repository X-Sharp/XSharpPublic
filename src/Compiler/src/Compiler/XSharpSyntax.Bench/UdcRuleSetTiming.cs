//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Text.Json;
using System.Text.Json.Nodes;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// XSharp.Syntax.Bench --udc-rules --out &lt;json&gt; [--affinity &lt;mask&gt;]: the first
    /// measurement of the UDC rule set builds, uncached (XsUdcRuleSets.BuildHeader / BuildFile), in this process (net9):
    /// <list type="bullet">
    /// <item>the header layer per dialect (Core, VO, FoxPro, XPP, Harbour): the first build of the process (the include files lexed)
    /// and <see cref="Repeats"/> more;</item>
    /// <item>the file layer of the 20 corpus files with the most directive lines (XsUdcDirectives.Walk), each built
    /// <see cref="Repeats"/> times on its cached header layer after one warm-up build;</item>
    /// <item><c>XsUdcDirectives.Of</c> over the directive starts of concat-vo (the VO keystroke document), once per document version,
    /// <see cref="OfRepeats"/> times.</item>
    /// </list>
    /// Times in milliseconds: p50, p95 and max of the samples, and the provisional targets of the plan (header &lt;= 150 ms, file
    /// layer p95 &lt;= 10 ms, Of p95 &lt;= 0.3 ms).
    /// </summary>
    public static class UdcRuleSetTiming
    {
        private const int Repeats = 20;
        private const int OfRepeats = 500;

        public static int Execute(string[] args)
        {
            var outFile = Program.Value(args, "--out");
            if (string.IsNullOrEmpty(outFile) || outFile.StartsWith("--", StringComparison.Ordinal))
            {
                Console.Error.WriteLine("--udc-rules needs --out <json>");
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
            var json = new JsonObject
            {
                ["process"] = ProcessQos.Describe(Process.GetCurrentProcess()),
                ["header"] = Headers(),
                ["fileLayer"] = FileLayers(),
                ["of"] = Of(),
                ["match"] = Match(),
                ["clearOldIncludes"] = ClearOldIncludes(),
                ["targets"] = new JsonObject { ["headerMs"] = 150, ["fileLayerP95Ms"] = 10, ["ofP95Ms"] = 0.3 },
            };
            File.WriteAllText(outFile, json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }));
            Console.WriteLine("written: " + outFile);
            return 0;
        }

        private static JsonObject Headers()
        {
            var result = new JsonObject();
            var path = Path.Combine(BenchCorpus.RepoRoot, "src", "udc-bench.prg");
            foreach (var dialect in new[] { "Core", "VO", "FoxPro", "XPP", "Harbour" })
            {
                var options = XsIdeAdapter.ParseOptionsFor(dialect);
                var watch = Stopwatch.StartNew();
                var first = XsUdcRuleSets.BuildHeader(options, path);
                double firstMs = watch.Elapsed.TotalMilliseconds;
                var samples = new List<double>();
                for (int i = 0; i < Repeats; i++)
                {
                    watch.Restart();
                    XsUdcRuleSets.BuildHeader(options, path);
                    samples.Add(watch.Elapsed.TotalMilliseconds);
                }
                var entry = Stats(samples);
                entry["firstMs"] = Round(firstMs);
                entry["commands"] = first.Commands.Count;
                entry["translates"] = first.Translates.Count;
                entry["includes"] = first.Includes.Count;
                result[dialect] = entry;
            }
            return result;
        }

        private static JsonObject FileLayers()
        {
            // the 20 files with the most lines that start with '#' (a cheap pre-selection), counted exactly by the tree walk
            var candidates = BenchCorpus.Files()
                .Select(f => (Path: f, Text: File.ReadAllText(f)))
                .Select(f => (f.Path, f.Text, Hashes: f.Text.Split('\n').Count(l => l.TrimStart().StartsWith("#", StringComparison.Ordinal))))
                .OrderByDescending(f => f.Hashes).ThenBy(f => f.Path, StringComparer.OrdinalIgnoreCase)
                .Take(40)
                .Select(f =>
                {
                    var options = BenchCorpus.OptionsFor(f.Path);
                    var source = SourceText.From(f.Text);
                    var tree = XsSyntaxTree.ParseText(source, options, XsParseMode.Ide, f.Path);
                    return (f.Path, Options: options, Directives: XsUdcDirectives.Of(source, XsUdcDirectives.Walk(tree)));
                })
                .OrderByDescending(f => f.Directives.Count).ThenBy(f => f.Path, StringComparer.OrdinalIgnoreCase)
                .Take(20)
                .ToList();
            var all = new List<double>();
            var medians = new List<double>();
            var files = new JsonArray();
            foreach (var (path, options, directives) in candidates)
            {
                var header = XsUdcRuleSets.GetOrBuild(options, path, Array.Empty<XsUdcDirective>(), out _, out _);
                var watch = Stopwatch.StartNew();
                var warm = XsUdcRuleSets.BuildFile(options, path, directives, header);
                double firstMs = watch.Elapsed.TotalMilliseconds;
                var samples = new List<double>();
                for (int i = 0; i < Repeats; i++)
                {
                    watch.Restart();
                    XsUdcRuleSets.BuildFile(options, path, directives, header);
                    samples.Add(watch.Elapsed.TotalMilliseconds);
                }
                all.AddRange(samples);
                var stats = Stats(samples);
                medians.Add(stats["p50"]!.GetValue<double>());
                stats["file"] = BenchCorpus.ToRelative(path);
                stats["directives"] = directives.Count;
                stats["ownRules"] = warm.Commands.Count + warm.Translates.Count - header.Commands.Count - header.Translates.Count;
                stats["firstMs"] = Round(firstMs);
                files.Add(stats);
            }
            var result = Stats(all);
            result["p95OfFileMedians"] = Round(Percentile(medians, 0.95));
            result["files"] = files;
            return result;
        }

        private static string ConcatVo()
        {
            var voFiles = BenchCorpus.Files()
                .Where(f => BenchCorpus.DialectFor(f) == XSharpDialect.VO)
                .Select(f => new CorpusText(f, File.ReadAllText(f), BenchCorpus.OptionsFor(f)))
                .ToList();
            return Measurements.Concatenate(voFiles, XSharpDialect.VO, MeasurementSettings.Full.RealConcatLines).Text;
        }

        /// <summary>
        /// UdcDocumentRules.Match of every non-empty line, each line alone, of concat-vo (the corpus uses no UDC, so this is
        /// the cost of a statement without a match) and of the IDE fixtures concatenated (VO, with UDC statements): one warm-up round,
        /// then one timed round; p50 / p95 / max per statement, and the same for the lines with at least one match.
        /// </summary>
        private static JsonObject Match()
        {
            var fixtures = Path.Combine(BenchCorpus.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "IdeFixtures");
            var fixtureText = string.Concat(Directory.GetFiles(fixtures, "*.prg").OrderBy(f => f, StringComparer.OrdinalIgnoreCase)
                .Select(f => File.ReadAllText(f) + "\r\n"));
            return new JsonObject
            {
                ["concatVo"] = Match(ConcatVo(), Path.Combine(BenchCorpus.RepoRoot, "src", "udc-bench.prg")),
                ["ideFixtures"] = Match(fixtureText, Path.Combine(fixtures, "concat.prg")),
            };
        }

        private static JsonObject Match(string text, string path)
        {
            var document = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "VO", Blocks = true, Locals = false, SourcePath = path });
            var rules = UdcDocumentRules.Of(document.Current);
            rules.EnsureBuilt();
            var source = SourceText.From(text);
            var lines = Enumerable.Range(0, source.Lines.Count).Where(l => source.Lines[l].Span.Length > 0).ToList();
            var samples = new List<double>();
            var marked = new List<double>();
            int matches = 0;
            var watch = new Stopwatch();
            for (int round = 0; round < 2; round++)
            {
                foreach (var line in lines)
                {
                    var span = source.Lines[line];
                    var lineText = source.ToString(span.Span);
                    watch.Restart();
                    var result = rules.Match(lineText, span.Start, line);
                    double ms = watch.Elapsed.TotalMilliseconds;
                    if (round == 1)
                    {
                        samples.Add(ms);
                        if (result.Count > 0)
                        {
                            marked.Add(ms);
                            matches += result.Count;
                        }
                    }
                }
            }
            var json = Stats(samples);
            json["linesWithMatches"] = Stats(marked);
            json["matches"] = matches;
            json["directives"] = rules.DirectiveCount;
            return json;
        }

        /// <summary>PPIncludeFile.ClearOldIncludes, which every preprocessor constructor (also the match mode's) calls: per call.</summary>
        private static JsonObject ClearOldIncludes()
        {
            var samples = new List<double>();
            var watch = new Stopwatch();
            for (int i = 0; i < OfRepeats; i++)
            {
                watch.Restart();
                LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.PPIncludeFile.ClearOldIncludes();
                samples.Add(watch.Elapsed.TotalMilliseconds);
            }
            return Stats(samples);
        }

        private static JsonObject Of()
        {
            var text = ConcatVo();
            var document = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "VO", Blocks = true, Locals = false });
            var starts = document.Current.DirectiveStarts;
            var source = SourceText.From(text);
            XsUdcDirectives.Of(source, starts);
            var samples = new List<double>();
            var watch = new Stopwatch();
            for (int i = 0; i < OfRepeats; i++)
            {
                watch.Restart();
                XsUdcDirectives.Of(source, starts);
                samples.Add(watch.Elapsed.TotalMilliseconds);
            }
            var result = Stats(samples);
            result["lines"] = source.Lines.Count;
            result["directives"] = starts.Count;
            return result;
        }

        private static JsonObject Stats(List<double> samples) => new JsonObject
        {
            ["n"] = samples.Count,
            ["p50"] = Round(Percentile(samples, 0.50)),
            ["p95"] = Round(Percentile(samples, 0.95)),
            ["max"] = Round(samples.Count == 0 ? 0 : samples.Max()),
        };

        private static double Percentile(List<double> samples, double p)
        {
            if (samples.Count == 0)
            {
                return 0;
            }
            var sorted = samples.OrderBy(s => s).ToList();
            int index = (int)Math.Ceiling(p * sorted.Count) - 1;
            return sorted[Math.Max(0, Math.Min(sorted.Count - 1, index))];
        }

        private static double Round(double value) => Math.Round(value, 4, MidpointRounding.AwayFromZero);
    }
}
