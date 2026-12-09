//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using XSharp.Syntax.Bridge;

namespace XSharp.Syntax.Bench.Bridge
{
    /// <summary>
    /// Gate 2, the tree-shape gate (a Bench command next to the parity gates):
    /// <c>--bridge-trees &lt;target&gt; --gate [--baseline &lt;tsv&gt;] [--update-baseline]</c>. The gate passes when every unit of every
    /// compared file (all dialects) is bridged and identical to ANTLR's tree or allowlisted (<see cref="BridgeAllowlist"/>), no file
    /// crashes or fails the token map, and the files that are not compared (a syntax error in either parser, a preprocessor failure)
    /// are exactly those of the baseline: a file that newly drops out, or one that is compared again, fails the gate until the
    /// baseline is updated (<c>--update-baseline</c>), so no file leaves the comparison unnoticed.
    /// <para>
    /// Baseline: a TSV of <c>S &lt;tab&gt; path &lt;tab&gt; status</c> lines, sorted ordinally by path; the path is relative to the corpus
    /// root. Defaults: <c>bridge-baseline-corpus.tsv</c> and <c>bridge-baseline-fixtures.tsv</c> next to this source for the targets
    /// <c>corpus</c> and <c>fixtures</c>; a folder target needs <c>--baseline</c> (kept outside the repository for external code).
    /// </para>
    /// </summary>
    internal static class BridgeGate
    {
        public static string? DefaultBaseline(string target)
            => target == "corpus" || target == "fixtures"
                ? Path.Combine(Shared.CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Bench", "Bridge", "bridge-baseline-" + target + ".tsv")
                : null;

        /// <summary>Checks the results; returns the report lines and whether the gate passed. Updates the baseline when asked.</summary>
        public static (bool Pass, List<string> Lines) Check(FileResult[] results, Func<string, string> relative, string? baselinePath, bool update)
        {
            var lines = new List<string>();
            var skipped = results.Where(r => r.Status is FileStatus.SyntaxError or FileStatus.PreprocessorFailure)
                .Select(r => (Path: relative(r.File), Status: r.Status.ToString()))
                .OrderBy(s => s.Path, StringComparer.Ordinal).ToList();
            int crashes = results.Count(r => r.Status is FileStatus.Crash or FileStatus.TokenMapFailure);
            var units = results.Where(r => r.Status == FileStatus.Compared).SelectMany(r => r.Units.Select(u => (File: r.File, Unit: u))).ToList();
            var different = units.Where(x => x.Unit.Result == UnitResult.Different).ToList();
            var notBridged = units.Where(x => x.Unit.Result == UnitResult.NotBridged).ToList();
            int allowlisted = units.Count(x => x.Unit.Result == UnitResult.Allowlisted);

            bool pass = crashes == 0 && different.Count == 0 && notBridged.Count == 0;
            lines.Add("gate 2: units " + units.Count + ", different " + different.Count + ", not bridged " + notBridged.Count + ", allowlisted " + allowlisted +
                ", crashes/token-map failures " + crashes + ", not compared " + skipped.Count);
            foreach (var x in different.Concat(notBridged).Take(20))
            {
                lines.Add("  " + x.Unit.Result + " " + relative(x.File) + ":" + x.Unit.Line + " " + x.Unit.Key);
            }
            foreach (var r in results.Where(r => r.Status is FileStatus.Crash or FileStatus.TokenMapFailure).Take(10))
            {
                lines.Add("  " + r.Status + " " + relative(r.File) + ": " + r.Message);
            }

            if (baselinePath == null)
            {
                lines.Add("gate 2: no baseline (--baseline <tsv>): the not-compared files are not checked");
                pass = false;
            }
            else if (update)
            {
                if (results.Length == 0)
                {
                    throw new InvalidOperationException("no files");
                }
                var sb = new StringBuilder();
                foreach (var s in skipped)
                {
                    sb.Append("S\t").Append(s.Path).Append('\t').Append(s.Status).Append("\r\n");
                }
                File.WriteAllText(baselinePath, sb.ToString());
                lines.Add("gate 2: baseline written (" + skipped.Count + " not-compared files): " + baselinePath);
            }
            else if (!File.Exists(baselinePath))
            {
                lines.Add("gate 2: baseline missing: " + baselinePath + " (--update-baseline writes it)");
                pass = false;
            }
            else
            {
                var expected = File.ReadAllLines(baselinePath).Where(l => l.StartsWith("S\t", StringComparison.Ordinal))
                    .Select(l => l.Split('\t')).ToDictionary(p => p[1], p => p[2], StringComparer.Ordinal);
                var actual = skipped.ToDictionary(s => s.Path, s => s.Status, StringComparer.Ordinal);
                var dropped = actual.Where(a => !expected.TryGetValue(a.Key, out var st) || st != a.Value).ToList();
                // only the files of this run count (a --files run sees a part of the corpus)
                var run = new HashSet<string>(results.Select(r => relative(r.File)), StringComparer.Ordinal);
                var back = expected.Keys.Where(k => run.Contains(k) && !actual.ContainsKey(k)).ToList();
                if (dropped.Count > 0 || back.Count > 0)
                {
                    pass = false;
                }
                lines.Add("gate 2: baseline " + expected.Count + " not-compared files; newly not compared " + dropped.Count + ", compared again " + back.Count);
                foreach (var d in dropped.Take(20))
                {
                    lines.Add("  newly not compared: " + d.Key + " (" + d.Value + ")");
                }
                foreach (var b in back.Take(20))
                {
                    lines.Add("  compared again (or gone): " + b);
                }
            }
            lines.Add("gate 2: " + (pass ? "PASS" : "FAIL"));
            return (pass, lines);
        }
    }
}
