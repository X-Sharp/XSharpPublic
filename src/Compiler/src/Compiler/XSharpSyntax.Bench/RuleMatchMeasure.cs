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
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// Bench modes of the native lexer's rule matching. <c>--antlrlex-sites &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--nostddefs]</c>: with the native
    /// lexer on, every file is parsed three ways (walker options, full options, lexer-only) and the <c>XSharpLexer</c> constructions
    /// of the new path are counted per <see cref="XsAntlrLexSite"/> per way (counts only in the JSON).
    /// <c>--udc-match-time &lt;folder|corpus|fixtures&gt; --out &lt;json&gt; [--nostddefs] [--runs &lt;n&gt;] [--affinity &lt;mask&gt;]</c>: the files that
    /// the native lex routes to <c>native:pp(udc)</c> are parsed with the switch on and off (rule sets and match caches cold in every
    /// pass, order alternating); the time spent in <c>XsUdcMatcher.Match</c> (statement lexing included, see
    /// <c>XsUdcMatcher.TimingEnabled</c>) and the whole parse are reported as medians.
    /// </summary>
    internal static class RuleMatchMeasure
    {
        private const int DefaultRuns = 5;

        internal static int Sites(string[] args)
        {
            var a = ParityArguments.Parse(args, "--antlrlex-sites");
            if (a == null)
            {
                return 2;
            }
            var json = new JsonObject { ["noStdDefs"] = a.NoStdDefs };
            foreach (var way in new[] { "walker", "full", "lexonly" })
            {
                XsAntlrLexCounters.Reset();
                int native0 = XsLexCounters.Native, antlr0 = XsLexCounters.Antlr;
                int files = 0, failed = 0;
                foreach (var f in a.Files)
                {
                    string text;
                    try
                    {
                        text = File.ReadAllText(f.Path);
                    }
                    catch (IOException)
                    {
                        failed++;
                        continue;
                    }
                    var options = IdeOptions(f, a.NoStdDefs);
                    try
                    {
                        if (way == "walker")
                        {
                            options.SkipBodies = true;
                            options.Unsupported = false;
                            XsIdeDocument.Parse(text, options);
                        }
                        else if (way == "full")
                        {
                            options.Blocks = true;
                            options.Locals = true;
                            options.Unsupported = true;
                            options.Comments = true;
                            XsIdeDocument.Parse(text, options);
                        }
                        else
                        {
                            XsIdeDocument.LexOnly(text, options);
                        }
                        files++;
                    }
                    catch (Exception)
                    {
                        failed++;
                    }
                }
                var sites = new JsonObject();
                foreach (XsAntlrLexSite site in Enum.GetValues(typeof(XsAntlrLexSite)))
                {
                    int n = XsAntlrLexCounters.Get(site);
                    if (n > 0)
                    {
                        sites[site.ToString()] = n;
                    }
                }
                json[way] = new JsonObject
                {
                    ["files"] = files,
                    ["failed"] = failed,
                    ["lexnative"] = XsLexCounters.Native - native0,
                    ["lexantlr"] = XsLexCounters.Antlr - antlr0,
                    ["antlrlex"] = XsAntlrLexCounters.Total,
                    ["sites"] = sites,
                };
                Console.WriteLine(way + ": files " + files + ", failed " + failed + ", antlrlex " + XsAntlrLexCounters.Total + ", sites " + sites.ToJsonString());
            }
            ParityArguments.Write(a.Out, json);
            return 0;
        }

        internal static int MatchTime(string[] args)
        {
            var a = ParityArguments.Parse(args, "--udc-match-time");
            if (a == null)
            {
                return 2;
            }
            int runs = DefaultRuns;
            if (Program.Has(args, "--runs") &&
                (!int.TryParse(Program.Value(args, "--runs"), NumberStyles.Integer, CultureInfo.InvariantCulture, out runs) || runs < 1))
            {
                Console.Error.WriteLine("--udc-match-time: --runs needs an integer >= 1");
                return 2;
            }
            // --only native|antlr: one lexer alone (for a profiler)
            var only = Program.Value(args, "--only");
            if (Program.Has(args, "--only") && only != "native" && only != "antlr")
            {
                Console.Error.WriteLine("--udc-match-time: --only needs native or antlr");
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
            var udc = new List<(string Path, string Text, LexParityCheck.Input Input)>();
            foreach (var (path, parseOptions, input) in Inputs(a))
            {
                string text;
                try
                {
                    text = File.ReadAllText(path);
                }
                catch (IOException)
                {
                    continue;
                }
                XsLex.File(text, parseOptions, path, XsLexerKind.Native, collectDirectives: true, out var lex);
                if (lex.Route == XsLexRoute.NativePreprocessor && lex.Reason == XsLexRoute.AntlrUdc)
                {
                    udc.Add((path, text, input));
                }
            }
            var json = new JsonObject { ["noStdDefs"] = a.NoStdDefs, ["runs"] = runs, ["udcFiles"] = udc.Count };
            var results = new Dictionary<string, List<(double MatchMs, double ParseMs, int Runs)>>();
            for (int pass = 0; pass <= runs; pass++)
            {
                foreach (var way in new[] { "walker", "full" })
                {
                    foreach (bool native in (pass & 1) == 0 ? new[] { true, false } : new[] { false, true })
                    {
                        if (only != null && native != (only == "native"))
                        {
                            continue;
                        }
                        XsUdcRuleSets.Clear();
                        GC.Collect();
                        GC.WaitForPendingFinalizers();
                        GC.Collect();
                        XsUdcMatcher.ResetTiming();
                        XsUdcMatcher.TimingEnabled = true;
                        var watch = Stopwatch.StartNew();
                        try
                        {
                            foreach (var (path, text, input) in udc)
                            {
                                var options = IdeOptions(input, a.NoStdDefs);
                                options.NativeLexer = native;
                                if (way == "walker")
                                {
                                    options.SkipBodies = true;
                                    options.Unsupported = false;
                                }
                                else
                                {
                                    options.Blocks = true;
                                    options.Locals = true;
                                    options.Unsupported = true;
                                    options.Comments = true;
                                }
                                XsIdeDocument.Parse(text, options);
                            }
                        }
                        finally
                        {
                            XsUdcMatcher.TimingEnabled = false;
                        }
                        watch.Stop();
                        if (pass == 0)
                        {
                            continue;
                        }
                        var key = way + (native ? "-native" : "-antlr");
                        if (!results.TryGetValue(key, out var list))
                        {
                            list = new List<(double, double, int)>();
                            results[key] = list;
                        }
                        list.Add((XsUdcMatcher.MatchTicks * 1000.0 / Stopwatch.Frequency, watch.Elapsed.TotalMilliseconds, XsUdcMatcher.MatchRuns));
                    }
                }
            }
            foreach (var pair in results.OrderBy(p => p.Key, StringComparer.Ordinal))
            {
                json[pair.Key] = new JsonObject
                {
                    ["matchMs"] = Median(pair.Value.Select(r => r.MatchMs)),
                    ["parseMs"] = Median(pair.Value.Select(r => r.ParseMs)),
                    ["matchRuns"] = pair.Value[0].Runs,
                };
            }
            json["affinityRepins"] = guard?.RepinsOfCurrent ?? 0;
            Console.WriteLine(json.ToJsonString());
            ParityArguments.Write(a.Out, json);
            return 0;
        }

        /// <summary>The files of the run with the lexer options of <see cref="LexParity.OptionsFor"/> (<c>own</c>: each file's dialect and values).</summary>
        private static IEnumerable<(string Path, LanguageService.CodeAnalysis.XSharp.XSharpParseOptions Options, LexParityCheck.Input Input)> Inputs(ParityArguments a)
        {
            foreach (var f in a.Files)
            {
                yield return (f.Path, LexParity.OptionsFor(f.Dialect, f.Values, a.NoStdDefs), f);
            }
        }

        /// <summary>The IDE options of a file: its path, dialect and option values (the lexer options' no-standard-defs values added).</summary>
        private static IdeParseOptions IdeOptions(LexParityCheck.Input input, bool noStdDefs)
        {
            var values = input.Values.ToList();
            if (noStdDefs)
            {
                values.Add("nostddefs+");
                values.Add("d:DEBUG;TRACE");
            }
            return new IdeParseOptions { Dialect = input.Dialect, VsValues = values, SourcePath = input.Path, NativeLexer = true };
        }

        private static double Median(IEnumerable<double> values)
        {
            var sorted = values.OrderBy(v => v).ToList();
            return Math.Round(sorted[sorted.Count / 2], 3);
        }
    }
}
