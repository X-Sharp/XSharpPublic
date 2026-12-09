//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text.Json;
using System.Text.Json.Nodes;
using System.Text.RegularExpressions;

namespace XSharp.Syntax.Bench
{
    /// <summary>
    /// Gate 1 criterion 2 from a VS intellisense log after a keystroke replay: every timed insert
    /// (a "XSharpClassifier.Replay ... kind=insert v=N" line) and the parse of its version (the "XSharpClassifier.ParseAsync new
    /// parser v=N ..." line, or "old parser v=N step=..." in the log of a replay with the option off). Undo edits do not count.
    /// Percentiles are nearest-rank, as in the bench.
    /// </summary>
    public static class VsLogAnalysis
    {
        /// <summary>A distribution of milliseconds.</summary>
        public sealed class Distribution
        {
            public int Count { get; set; }
            public double P50 { get; set; }
            public double P95 { get; set; }
            public double Max { get; set; }

            public static Distribution Of(IReadOnlyList<double> values)
            {
                var sorted = values.OrderBy(v => v).ToList();
                return new Distribution
                {
                    Count = sorted.Count,
                    P50 = Percentile(sorted, 0.50),
                    P95 = Percentile(sorted, 0.95),
                    Max = sorted.Count == 0 ? 0 : sorted[sorted.Count - 1],
                };
            }

            private static double Percentile(List<double> sorted, double p)
                => sorted.Count == 0 ? 0 : sorted[Math.Max(0, (int)Math.Ceiling(p * sorted.Count) - 1)];

            public JsonObject ToJson() => new JsonObject { ["count"] = Count, ["p50"] = P50, ["p95"] = P95, ["max"] = Max };
        }

        /// <summary>
        /// The parts of apply (XsParser.ApplyParseResult) per timed insert: SetTypes, SaveToDatabase and NotifyClients.
        /// </summary>
        public sealed class ApplyPartDistributions
        {
            public Distribution SetTypes { get; set; } = null!;
            public Distribution Save { get; set; } = null!;
            public Distribution Notify { get; set; } = null!;

            public static ApplyPartDistributions? Of(IReadOnlyList<Match> parts)
                => parts.Count == 0 ? null : new ApplyPartDistributions
                {
                    SetTypes = Distribution.Of(parts.Select(m => D(m.Groups[1].Value)).ToList()),
                    Save = Distribution.Of(parts.Select(m => D(m.Groups[2].Value)).ToList()),
                    Notify = Distribution.Of(parts.Select(m => D(m.Groups[3].Value)).ToList()),
                };

            public JsonObject ToJson() => new JsonObject { ["setTypes"] = SetTypes.ToJson(), ["save"] = Save.ToJson(), ["notify"] = Notify.ToJson() };
        }

        public sealed class Result
        {
            public int Inserts { get; set; }
            /// <summary>The edit numbers of timed inserts without a parse line of their version.</summary>
            public List<int> Missing { get; } = new List<int>();
            public Distribution Reparse { get; set; } = new Distribution();
            public Distribution Adapter { get; set; } = new Distribution();
            public Distribution Convert { get; set; } = new Distribution();
            public Distribution Apply { get; set; } = new Distribution();
            public Distribution Total { get; set; } = new Distribution();
            /// <summary>Timed inserts with a collection inside the reparse, and their reparse times.</summary>
            public int GcEdits { get; set; }
            public Distribution GcReparse { get; set; } = new Distribution();
            public int IncrementalEdits { get; set; }
            /// <summary>The old parser's ParseAsync step of the timed inserts (the --log-old replay), or null.</summary>
            public Distribution? OldStep { get; set; }
            /// <summary>(a) reparse p95 under 10 ms, GC inside the reparse included.</summary>
            public bool? VerdictA { get; set; }
            /// <summary>(c) the new step's p95 not above the old step's p95; null without the old log.</summary>
            public bool? VerdictC { get; set; }
            /// <summary>The fragments reused and built per timed insert; null when the log has no such field (older logs).</summary>
            public Distribution? FragmentsReused { get; set; }
            public Distribution? FragmentsBuilt { get; set; }
            /// <summary>The reuse fallbacks of the timed inserts, summed; null when the log has no such field.</summary>
            public int? ReuseFallbacks { get; set; }
            /// <summary>The parts of the new side's apply; null when the log has no such fields (older logs).</summary>
            public ApplyPartDistributions? ApplyParts { get; set; }
            /// <summary>The old side's apply and its parts; null when the old log has no such fields.</summary>
            public Distribution? OldApply { get; set; }
            public ApplyPartDistributions? OldApplyParts { get; set; }
            /// <summary>The new path's color cost per timed insert (source install, region walk, lazy line-state and
            /// identifier builds, GetClassificationSpans calls), its UI-thread share and the lazy whole-file lexes of those versions, summed;
            /// null when the log has no "Colors cost" lines.</summary>
            public Distribution? Colors { get; set; }
            public Distribution? ColorsUi { get; set; }
            public int? LazyLex { get; set; }
            /// <summary>The time of those lazy lexes, summed (it is part of colors too); null without the lazylexms field.</summary>
            public double? LazyLexMs { get; set; }
            /// <summary>The sample counts: timed-insert versions with a cost line, the old log's timed inserts and the
            /// ones of them with a colors field; a gap against Inserts shows missing lines.</summary>
            public int ColorsSamples { get; set; }
            public int OldInserts { get; set; }
            public int OldColorsSamples { get; set; }
            /// <summary>The old path's color cost (ClassifyBuffer) per timed insert; null when the old log has no such field.</summary>
            public Distribution? OldColors { get; set; }
            /// <summary>The new colors p95 below the old colors p95; null without both distributions.</summary>
            public bool? ColorsFaster { get; set; }
            /// <summary>The old-lexer calls for document tokens on the new path (must be 0) and the
            /// one-line lexes of the token seam: the sums over the buffers of each buffer's last (cumulative) value on the
            /// new-parser lines; null when the log has no such fields.</summary>
            public int? OldLex { get; set; }
            public int? LineLex { get; set; }
            /// <summary>The old one-line lexes (VSParser) of the UDC marking inside the new path's one-line lexes,
            /// summed as <see cref="OldLex"/>; null when the log has no udclex field.</summary>
            public int? UdcLex { get; set; }
            /// <summary>The UDC matcher counters of the new-parser lines (udcbuild=, udcbuildms=, udcfallback=, udcpending=):
            /// the synchronous rule-set builds of a one-line lex, their milliseconds, the lexes marked by the word list instead and
            /// the part of those whose rules were still being built; sums over the buffers of each buffer's last (cumulative)
            /// value; null when the log has no such fields.</summary>
            public int? UdcBuild { get; set; }
            public double? UdcBuildMs { get; set; }
            public int? UdcFallback { get; set; }
            public int? UdcPending { get; set; }
            /// <summary>The "XSharpClassifier.Udc build" lines that ran on the UI thread (ui=1), and the ones of them that
            /// built the header rules (header=1); null when the log has no such line and no matcher counters.</summary>
            public int? UdcUiBuilds { get; set; }
            public int? UdcUiHeaderBuilds { get; set; }
            /// <summary>The whole-file lexes of the token bridge (bridgelex= on the new-parser lines; a process-wide
            /// cumulative counter, so the maximum over the log); null when the log has no such field.</summary>
            public int? BridgeLex { get; set; }
            /// <summary>The lexer-only sources of the new path: the maximum of the process-wide cumulative lexonly= counter
            /// over the new-parser lines (behind bridgelex=), the F1 lexonly lines and the brake lines; null when the log has no such field.</summary>
            public int? LexOnly { get; set; }
            /// <summary>The brake installs ("XSharpClassifier.Colors source=lexonly v=.. reason=brake lexonly=.. buffer=.."): the
            /// versions the classifier served from the lexer-only view because the parser brake is ticked; null when the log has none.
            /// lexOnly - brake (never negative) is an upper bound on the lexer-only versions that are not brake installs: F1/F3
            /// failures, F7 sources served before a buffer's first install, F6 bridge crashes; rare races can add one.</summary>
            public int? Brake { get; set; }
            /// <summary>The Find All References calls ("XSharp.FindReferences lex=bridge|old files=.. bridgelex=.. ms=.."),
            /// the ones per lexer and their milliseconds; null when the log has no such line.</summary>
            public int? FarCalls { get; set; }
            public int? FarBridge { get; set; }
            public int? FarOld { get; set; }
            public Distribution? FarMs { get; set; }
            /// <summary>The native and today's lexes of the new path (lexnative=, lexantlr= on the new-parser
            /// lines; process-wide cumulative counters, so the last values of the log); null when the log has no such fields.</summary>
            public int? LexNative { get; set; }
            public int? LexAntlr { get; set; }
            /// <summary>The walker's files per lexer route (lex= on the "walk new" lines: "native", "native:cond",
            /// "native:pp(&lt;reason&gt;)" or "antlr:&lt;reason&gt;");
            /// null when the log has no such field.</summary>
            public Dictionary<string, int>? WalkLexRoutes { get; set; }
        }

        private static readonly Regex s_replay = new Regex(@"XSharpClassifier\.Replay edit=(\d+) kind=(insert|undo) v=(\d+)", RegexOptions.CultureInvariant);
        private static readonly Regex s_new = new Regex(
            @"XSharpClassifier\.ParseAsync new parser v=(\d+) reparse=([\d.]+) adapter=([\d.]+) convert=([\d.]+) apply=([\d.]+) total=([\d.]+) incremental=(\w+) gc=(\d+)/(\d+)/(\d+)",
            RegexOptions.CultureInvariant);
        /// <summary>The optional fragment fields, behind the fields of <see cref="s_new"/> on the same line.</summary>
        private static readonly Regex s_fragments = new Regex(@" reused=(\d+) built=(\d+) reusefallbacks=(\d+)", RegexOptions.CultureInvariant);
        private static readonly Regex s_old = new Regex(@"XSharpClassifier\.ParseAsync old parser v=(\d+) step=([\d.]+)", RegexOptions.CultureInvariant);
        /// <summary>The optional apply fields: the old line's apply, behind its step, then the parts on both lines.</summary>
        private static readonly Regex s_oldApply = new Regex(@"\G apply=([\d.]+)", RegexOptions.CultureInvariant);
        private static readonly Regex s_applyParts = new Regex(@" settypes=([\d.]+) save=([\d.]+) notify=([\d.]+)", RegexOptions.CultureInvariant);
        /// <summary>The token seam counters of the classifier (cumulative), behind the fields of <see cref="s_new"/>.</summary>
        private static readonly Regex s_seam = new Regex(@" oldlex=(\d+) linelex=(\d+)(?: udclex=(\d+))?(?: udcbuild=(\d+) udcbuildms=([\d.]+) udcfallback=(\d+) udcpending=(\d+))?(?: bridgelex=(\d+))?(?: lexonly=(\d+))?(?: lexnative=(\d+) lexantlr=(\d+))?(?: antlrlex=\d+)?(?: buffer=(\d+))?", RegexOptions.CultureInvariant);
        /// <summary>The walker's lexer route of a file: "XModel.SourceWalker walk new ... lex=ROUTE file=..".</summary>
        private static readonly Regex s_walkLex = new Regex(@"walk new .* lex=(\S+) file=", RegexOptions.CultureInvariant);
        /// <summary>A brake install: "XSharpClassifier.Colors source=lexonly v=N reason=brake lexonly=N buffer=..". The counter feeds lexOnly.</summary>
        private static readonly Regex s_brake = new Regex(@"XSharpClassifier\.Colors source=lexonly v=\d+ reason=brake lexonly=(\d+)", RegexOptions.CultureInvariant);
        /// <summary>A failed lexer-only version (F1): "XSharpClassifier.ParseAsync lexonly v=N model kept lexonly=N". The counter feeds lexOnly.</summary>
        private static readonly Regex s_lexOnlyFailed = new Regex(@"XSharpClassifier\.ParseAsync lexonly v=\d+ model kept lexonly=(\d+)", RegexOptions.CultureInvariant);
        /// <summary>A Find All References call: "XSharp.FindReferences lex=bridge|old files=N bridgelex=N ms=..".</summary>
        private static readonly Regex s_far = new Regex(@"XSharp\.FindReferences lex=(bridge|old) files=(\d+) bridgelex=(\d+) ms=([\d.]+)", RegexOptions.CultureInvariant);
        /// <summary>A synchronous build of the UDC rules: "XSharpClassifier.Udc build v=N header=0|1 ms=.. ui=0|1".</summary>
        private static readonly Regex s_udcBuild = new Regex(@"XSharpClassifier\.Udc build v=(\d+) header=([01]) ms=([\d.]+) ui=([01])", RegexOptions.CultureInvariant);

        /// <summary>
        /// The per-version color cost of the new path, its own line written when the version is superseded:
        /// "XSharpClassifier.Colors cost v=N colors=.. colorsui=.. lazylex=..".
        /// </summary>
        private static readonly Regex s_colorsCost = new Regex(
            @"XSharpClassifier\.Colors cost v=(\d+) colors=([\d.]+) colorsui=([\d.]+) lazylex=(\d+)(?: lazylexms=([\d.]+))?", RegexOptions.CultureInvariant);
        /// <summary>The old path's color cost (ClassifyBuffer), behind the step on the old-parser line.</summary>
        private static readonly Regex s_oldColors = new Regex(@" colors=([\d.]+)", RegexOptions.CultureInvariant);

        private static double D(string s) => double.Parse(s, CultureInfo.InvariantCulture);

        /// <summary>The (edit, version) of every timed insert in <paramref name="lines"/>, in order.</summary>
        private static List<(int Edit, int Version)> Inserts(IEnumerable<string> lines)
        {
            var result = new List<(int, int)>();
            foreach (var line in lines)
            {
                var m = s_replay.Match(line);
                if (m.Success && m.Groups[2].Value == "insert")
                {
                    result.Add((int.Parse(m.Groups[1].Value, CultureInfo.InvariantCulture), int.Parse(m.Groups[3].Value, CultureInfo.InvariantCulture)));
                }
            }
            return result;
        }

        public static Result Analyze(IReadOnlyList<string> newLog, IReadOnlyList<string>? oldLog)
        {
            var parses = new Dictionary<int, Match>();
            var fragments = new Dictionary<int, Match>();
            var applyParts = new Dictionary<int, Match>();
            // the last (oldlex, linelex, udclex) per buffer, over every new-parser line (not only the timed inserts)
            var seam = new Dictionary<string, (int OldLex, int LineLex, int? UdcLex, int? UdcBuild, double? UdcBuildMs, int? UdcFallback, int? UdcPending)>();
            int udcUiBuilds = 0;
            int udcUiHeaderBuilds = 0;
            bool udcBuildLines = false;
            int? bridgeLex = null;
            int? lexOnly = null;
            int brake = 0;
            var farMs = new List<double>();
            int farBridge = 0;
            int? lexNative = null;
            int? lexAntlr = null;
            Dictionary<string, int>? walkLexRoutes = null;
            foreach (var line in newLog)
            {
                var walkLex = s_walkLex.Match(line);
                if (walkLex.Success)
                {
                    walkLexRoutes ??= new Dictionary<string, int>(StringComparer.Ordinal);
                    walkLexRoutes.TryGetValue(walkLex.Groups[1].Value, out var routeCount);
                    walkLexRoutes[walkLex.Groups[1].Value] = routeCount + 1;
                }
                var brakeMatch = s_brake.Match(line);
                if (brakeMatch.Success)
                {
                    brake++;
                    lexOnly = Math.Max(lexOnly ?? 0, int.Parse(brakeMatch.Groups[1].Value, CultureInfo.InvariantCulture));
                }
                var failedMatch = s_lexOnlyFailed.Match(line);
                if (failedMatch.Success)
                {
                    lexOnly = Math.Max(lexOnly ?? 0, int.Parse(failedMatch.Groups[1].Value, CultureInfo.InvariantCulture));
                }
                var far = s_far.Match(line);
                if (far.Success)
                {
                    farMs.Add(D(far.Groups[4].Value));
                    if (far.Groups[1].Value == "bridge")
                    {
                        farBridge++;
                    }
                }
                var ub = s_udcBuild.Match(line);
                if (ub.Success)
                {
                    udcBuildLines = true;
                    if (ub.Groups[4].Value == "1")
                    {
                        udcUiBuilds++;
                        if (ub.Groups[2].Value == "1")
                        {
                            udcUiHeaderBuilds++;
                        }
                    }
                }
                var m = s_new.Match(line);
                if (m.Success)
                {
                    var s = s_seam.Match(line, m.Index + m.Length);
                    if (s.Success)
                    {
                        if (s.Groups[8].Success)
                        {
                            bridgeLex = Math.Max(bridgeLex ?? 0, int.Parse(s.Groups[8].Value, CultureInfo.InvariantCulture));
                        }
                        if (s.Groups[9].Success)
                        {
                            lexOnly = Math.Max(lexOnly ?? 0, int.Parse(s.Groups[9].Value, CultureInfo.InvariantCulture));
                        }
                        if (s.Groups[10].Success)
                        {
                            lexNative = int.Parse(s.Groups[10].Value, CultureInfo.InvariantCulture);
                            lexAntlr = int.Parse(s.Groups[11].Value, CultureInfo.InvariantCulture);
                        }
                        seam[s.Groups[12].Success ? s.Groups[12].Value : ""] =(int.Parse(s.Groups[1].Value, CultureInfo.InvariantCulture),
                            int.Parse(s.Groups[2].Value, CultureInfo.InvariantCulture),
                            s.Groups[3].Success ? int.Parse(s.Groups[3].Value, CultureInfo.InvariantCulture) : (int?)null,
                            s.Groups[4].Success ? int.Parse(s.Groups[4].Value, CultureInfo.InvariantCulture) : (int?)null,
                            s.Groups[5].Success ? D(s.Groups[5].Value) : (double?)null,
                            s.Groups[6].Success ? int.Parse(s.Groups[6].Value, CultureInfo.InvariantCulture) : (int?)null,
                            s.Groups[7].Success ? int.Parse(s.Groups[7].Value, CultureInfo.InvariantCulture) : (int?)null);
                    }
                }
                var version = m.Success ? int.Parse(m.Groups[1].Value, CultureInfo.InvariantCulture) : 0;
                if (m.Success && !parses.ContainsKey(version))
                {
                    // the first parse of a version counts: the classifier parses a version twice (LexAsync and Parse), and
                    // the second run only repeats convert and apply on the document's result
                    parses[version] = m;
                    var f = s_fragments.Match(line, m.Index + m.Length);
                    if (f.Success)
                    {
                        fragments[version] = f;
                    }
                    var a = s_applyParts.Match(line, m.Index + m.Length);
                    if (a.Success)
                    {
                        applyParts[version] = a;
                    }
                }
            }
            var costs = new Dictionary<int, Match>();
            foreach (var line in newLog)
            {
                var c = s_colorsCost.Match(line);
                if (c.Success)
                {
                    var costVersion = int.Parse(c.Groups[1].Value, CultureInfo.InvariantCulture);
                    if (!costs.ContainsKey(costVersion))
                    {
                        costs[costVersion] = c;
                    }
                }
            }
            var result = new Result();
            if (seam.Count > 0)
            {
                result.OldLex = seam.Values.Sum(v => v.OldLex);
                result.LineLex = seam.Values.Sum(v => v.LineLex);
                if (seam.Values.Any(v => v.UdcLex != null))
                {
                    result.UdcLex = seam.Values.Sum(v => v.UdcLex ?? 0);
                }
                if (seam.Values.Any(v => v.UdcBuild != null))
                {
                    result.UdcBuild = seam.Values.Sum(v => v.UdcBuild ?? 0);
                    result.UdcBuildMs = seam.Values.Sum(v => v.UdcBuildMs ?? 0);
                    result.UdcFallback = seam.Values.Sum(v => v.UdcFallback ?? 0);
                    result.UdcPending = seam.Values.Sum(v => v.UdcPending ?? 0);
                }
            }
            if (udcBuildLines || result.UdcBuild != null)
            {
                result.UdcUiBuilds = udcUiBuilds;
                result.UdcUiHeaderBuilds = udcUiHeaderBuilds;
            }
            result.BridgeLex = bridgeLex;
            result.LexOnly = lexOnly;
            result.Brake = brake > 0 ? brake : (int?)null;
            result.LexNative = lexNative;
            result.LexAntlr = lexAntlr;
            result.WalkLexRoutes = walkLexRoutes;
            if (farMs.Count > 0)
            {
                result.FarCalls = farMs.Count;
                result.FarBridge = farBridge;
                result.FarOld = farMs.Count - farBridge;
                result.FarMs = Distribution.Of(farMs);
            }
            var colors = new List<double>();
            var colorsUi = new List<double>();
            int lazyLex = 0;
            double? lazyLexMs = null;
            var reparse = new List<double>();
            var adapter = new List<double>();
            var convert = new List<double>();
            var apply = new List<double>();
            var total = new List<double>();
            var gcReparse = new List<double>();
            var reused = new List<double>();
            var built = new List<double>();
            var parts = new List<Match>();
            int fallbacks = 0;
            foreach (var (edit, version) in Inserts(newLog))
            {
                result.Inserts++;
                if (!parses.TryGetValue(version, out var m))
                {
                    result.Missing.Add(edit);
                    continue;
                }
                double r = D(m.Groups[2].Value);
                reparse.Add(r);
                adapter.Add(D(m.Groups[3].Value));
                convert.Add(D(m.Groups[4].Value));
                apply.Add(D(m.Groups[5].Value));
                total.Add(D(m.Groups[6].Value));
                if (string.Equals(m.Groups[7].Value, "True", StringComparison.OrdinalIgnoreCase))
                {
                    result.IncrementalEdits++;
                }
                if (int.Parse(m.Groups[8].Value, CultureInfo.InvariantCulture) + int.Parse(m.Groups[9].Value, CultureInfo.InvariantCulture) +
                    int.Parse(m.Groups[10].Value, CultureInfo.InvariantCulture) > 0)
                {
                    result.GcEdits++;
                    gcReparse.Add(r);
                }
                if (fragments.TryGetValue(version, out var f))
                {
                    reused.Add(D(f.Groups[1].Value));
                    built.Add(D(f.Groups[2].Value));
                    fallbacks += int.Parse(f.Groups[3].Value, CultureInfo.InvariantCulture);
                }
                if (applyParts.TryGetValue(version, out var a))
                {
                    parts.Add(a);
                }
                if (costs.TryGetValue(version, out var c))
                {
                    colors.Add(D(c.Groups[2].Value));
                    colorsUi.Add(D(c.Groups[3].Value));
                    lazyLex += int.Parse(c.Groups[4].Value, CultureInfo.InvariantCulture);
                    if (c.Groups[5].Success)
                    {
                        lazyLexMs = (lazyLexMs ?? 0) + D(c.Groups[5].Value);
                    }
                }
            }
            result.ColorsSamples = colors.Count;
            if (colors.Count > 0)
            {
                result.LazyLexMs = lazyLexMs;
                result.Colors = Distribution.Of(colors);
                result.ColorsUi = Distribution.Of(colorsUi);
                result.LazyLex = lazyLex;
            }
            result.ApplyParts = ApplyPartDistributions.Of(parts);
            if (reused.Count > 0)
            {
                result.FragmentsReused = Distribution.Of(reused);
                result.FragmentsBuilt = Distribution.Of(built);
                result.ReuseFallbacks = fallbacks;
            }
            result.Reparse = Distribution.Of(reparse);
            result.Adapter = Distribution.Of(adapter);
            result.Convert = Distribution.Of(convert);
            result.Apply = Distribution.Of(apply);
            result.Total = Distribution.Of(total);
            result.GcReparse = Distribution.Of(gcReparse);
            result.VerdictA = reparse.Count == 0 ? (bool?)null : result.Reparse.P95 < 10;
            if (oldLog != null)
            {
                var oldParses = new Dictionary<int, double>();
                var oldApply = new Dictionary<int, double>();
                var oldParts = new Dictionary<int, Match>();
                var oldColors = new Dictionary<int, double>();
                foreach (var line in oldLog)
                {
                    var m = s_old.Match(line);
                    var version = m.Success ? int.Parse(m.Groups[1].Value, CultureInfo.InvariantCulture) : 0;
                    if (m.Success && !oldParses.ContainsKey(version))
                    {
                        oldParses[version] = D(m.Groups[2].Value);
                        var oc = s_oldColors.Match(line, m.Index + m.Length);
                        if (oc.Success)
                        {
                            oldColors[version] = D(oc.Groups[1].Value);
                        }
                        var a = s_oldApply.Match(line, m.Index + m.Length);
                        if (a.Success)
                        {
                            oldApply[version] = D(a.Groups[1].Value);
                            var p = s_applyParts.Match(line, a.Index + a.Length);
                            if (p.Success)
                            {
                                oldParts[version] = p;
                            }
                        }
                    }
                }
                var oldInserts = Inserts(oldLog);
                var steps = oldInserts.Where(i => oldParses.ContainsKey(i.Version)).Select(i => oldParses[i.Version]).ToList();
                result.OldStep = Distribution.Of(steps);
                var applies = oldInserts.Where(i => oldApply.ContainsKey(i.Version)).Select(i => oldApply[i.Version]).ToList();
                result.OldApply = applies.Count == 0 ? null : Distribution.Of(applies);
                result.OldApplyParts = ApplyPartDistributions.Of(oldInserts.Where(i => oldParts.ContainsKey(i.Version)).Select(i => oldParts[i.Version]).ToList());
                result.VerdictC = total.Count == 0 || steps.Count == 0 ? (bool?)null : result.Total.P95 <= result.OldStep.P95;
                var oldColorValues = oldInserts.Where(i => oldColors.ContainsKey(i.Version)).Select(i => oldColors[i.Version]).ToList();
                result.OldInserts = oldInserts.Count;
                result.OldColorsSamples = oldColorValues.Count;
                if (oldColorValues.Count > 0)
                {
                    result.OldColors = Distribution.Of(oldColorValues);
                    result.ColorsFaster = result.Colors == null ? (bool?)null : result.Colors.P95 < result.OldColors.P95;
                }
            }
            return result;
        }

        /// <summary>XSharp.Syntax.Bench --analyze-vs-log &lt;log&gt; [--log-old &lt;log&gt;] --out &lt;json&gt;.</summary>
        public static int Run(string log, string? oldLog, string output)
        {
            var result = Analyze(ReadShared(log), oldLog == null ? null : ReadShared(oldLog));
            var json = new JsonObject
            {
                ["log"] = Path.GetFileName(log),
                ["logOld"] = oldLog == null ? null : Path.GetFileName(oldLog),
                ["inserts"] = result.Inserts,
                ["missing"] = new JsonArray(result.Missing.Select(e => (JsonNode)e).ToArray()),
                ["incrementalEdits"] = result.IncrementalEdits,
                ["reparse"] = result.Reparse.ToJson(),
                ["adapter"] = result.Adapter.ToJson(),
                ["convert"] = result.Convert.ToJson(),
                ["apply"] = result.Apply.ToJson(),
                ["total"] = result.Total.ToJson(),
                ["gcEdits"] = result.GcEdits,
                ["gcReparse"] = result.GcReparse.ToJson(),
                ["oldStep"] = result.OldStep?.ToJson(),
                ["verdictA"] = result.VerdictA,
                ["verdictC"] = result.VerdictC,
            };
            if (result.FragmentsReused != null)
            {
                json["fragments"] = new JsonObject { ["reused"] = result.FragmentsReused.ToJson(), ["built"] = result.FragmentsBuilt!.ToJson() };
                json["reuseFallbacks"] = result.ReuseFallbacks;
            }
            if (result.ApplyParts != null)
            {
                json["applyParts"] = result.ApplyParts.ToJson();
            }
            json["colorsSamples"] = result.ColorsSamples;
            json["oldInserts"] = result.OldInserts;
            json["oldColorsSamples"] = result.OldColorsSamples;
            if (result.Colors != null)
            {
                json["colors"] = result.Colors.ToJson();
                json["colorsUi"] = result.ColorsUi!.ToJson();
                json["lazyLex"] = result.LazyLex;
                json["lazyLexMs"] = result.LazyLexMs;
            }
            if (result.OldColors != null)
            {
                json["oldColors"] = result.OldColors.ToJson();
            }
            json["colorsFaster"] = result.ColorsFaster;
            if (result.OldLex != null)
            {
                json["oldLex"] = result.OldLex;
                json["lineLex"] = result.LineLex;
                if (result.UdcLex != null)
                {
                    json["udcLex"] = result.UdcLex;
                }
                if (result.UdcBuild != null)
                {
                    json["udcBuild"] = result.UdcBuild;
                    json["udcBuildMs"] = result.UdcBuildMs;
                    json["udcFallback"] = result.UdcFallback;
                    json["udcPending"] = result.UdcPending;
                }
            }
            if (result.UdcUiBuilds != null)
            {
                json["udcUiBuilds"] = result.UdcUiBuilds;
                json["udcUiHeaderBuilds"] = result.UdcUiHeaderBuilds;
            }
            if (result.BridgeLex != null)
            {
                json["bridgeLex"] = result.BridgeLex;
            }
            if (result.LexOnly != null)
            {
                json["lexOnly"] = result.LexOnly;
            }
            if (result.Brake != null)
            {
                json["brake"] = result.Brake;
            }
            if (result.FarCalls != null)
            {
                json["farCalls"] = result.FarCalls;
                json["farBridge"] = result.FarBridge;
                json["farOld"] = result.FarOld;
                json["farMs"] = new JsonObject { ["p50"] = result.FarMs!.P50, ["max"] = result.FarMs.Max };
            }
            if (result.LexNative != null)
            {
                json["lexNative"] = result.LexNative;
                json["lexAntlr"] = result.LexAntlr;
            }
            if (result.WalkLexRoutes != null)
            {
                var routes = new JsonObject();
                foreach (var route in result.WalkLexRoutes.OrderBy(r => r.Key, StringComparer.Ordinal))
                {
                    routes[route.Key] = route.Value;
                }
                json["walkLexRoutes"] = routes;
            }
            if (result.OldApply != null)
            {
                json["oldApply"] = result.OldApply.ToJson();
                json["oldApplyParts"] = result.OldApplyParts?.ToJson();
            }
            File.WriteAllText(output, json.ToJsonString(new JsonSerializerOptions { WriteIndented = true }) + Environment.NewLine);
            Console.WriteLine("written: " + output + " (a: " + result.VerdictA + ", c: " + result.VerdictC + ", colorsFaster: " + result.ColorsFaster + ", colors samples " + result.ColorsSamples + "/" + result.Inserts +
                " inserts, old " + result.OldColorsSamples + "/" + result.OldInserts + ", missing " + result.Missing.Count +
                (result.OldLex == null ? "" : ", oldLex " + result.OldLex + ", lineLex " + result.LineLex + (result.UdcLex == null ? "" : ", udcLex " + result.UdcLex)) +
                (result.UdcBuild == null ? "" : ", udcBuild " + result.UdcBuild + " (" + result.UdcBuildMs!.Value.ToString("F3", CultureInfo.InvariantCulture) + " ms), udcFallback " + result.UdcFallback + ", udcPending " + result.UdcPending) +
                (result.UdcUiBuilds == null ? "" : ", udcUiBuilds " + result.UdcUiBuilds + ", udcUiHeaderBuilds " + result.UdcUiHeaderBuilds) +
                (result.BridgeLex == null ? "" : ", bridgeLex " + result.BridgeLex) +
                (result.LexOnly == null ? "" : ", lexOnly " + result.LexOnly) +
                (result.Brake == null ? "" : ", brake " + result.Brake) +
                (result.LexNative == null ? "" : ", lexNative " + result.LexNative + ", lexAntlr " + result.LexAntlr) +
                (result.WalkLexRoutes == null ? "" : ", walkLexRoutes " + string.Join(" ", result.WalkLexRoutes.OrderBy(r => r.Key, StringComparer.Ordinal).Select(r => r.Key + "=" + r.Value))) +
                (result.FarCalls == null ? "" : ", farCalls " + result.FarCalls + " (bridge " + result.FarBridge + ", old " + result.FarOld + ", ms p50 " +
                    result.FarMs!.P50.ToString("F3", CultureInfo.InvariantCulture) + " max " + result.FarMs.Max.ToString("F3", CultureInfo.InvariantCulture) + ")") + ")");
            return 0;
        }

        /// <summary>The lines of a log that VS may still hold open for writing.</summary>
        private static List<string> ReadShared(string path)
        {
            var lines = new List<string>();
            using var stream = new FileStream(path, FileMode.Open, FileAccess.Read, FileShare.ReadWrite);
            using var reader = new StreamReader(stream);
            string? line;
            while ((line = reader.ReadLine()) != null)
            {
                lines.Add(line);
            }
            return lines;
        }
    }
}
