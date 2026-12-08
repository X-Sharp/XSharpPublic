//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;

namespace XSharp.Syntax.Diff
{
    /// <summary>The outcome of comparing the oracle C1 verdict disagreements of a run with the V lines of the baseline.</summary>
    public sealed class OracleClassification
    {
        /// <summary>Disagreements of a file without a V line.</summary>
        public List<(string Path, string Antlr, string New)> New { get; } = new List<(string Path, string Antlr, string New)>();
        /// <summary>Disagreements of a file whose V line has different verdicts (the run's verdicts).</summary>
        public List<(string Path, string Antlr, string New)> Changed { get; } = new List<(string Path, string Antlr, string New)>();
        /// <summary>V lines (the baseline's verdicts) of a compared file that no longer disagrees.</summary>
        public List<(string Path, string Antlr, string New)> Fixed { get; } = new List<(string Path, string Antlr, string New)>();

        public bool Fails { get { return New.Count + Changed.Count > 0; } }
    }

    /// <summary>Classifies and updates the V lines of the baseline (the oracle C1 syntax verdicts, ANTLR vs the new parser).</summary>
    public static class OracleComparer
    {
        /// <summary>
        /// Only files in <paramref name="comparedFiles"/> without <paramref name="staleFiles"/> are classified (a stale file's
        /// baseline entries no longer describe its text; a file outside the run, or a removed or crash-excluded one, was not compared
        /// and has no result). Paths are repo-relative with '/' separators, compared ordinally.
        /// </summary>
        public static OracleClassification Classify(Baseline baseline, IReadOnlyDictionary<string, (string Antlr, string New)> runDisagreements,
            ISet<string> comparedFiles, ISet<string> staleFiles)
        {
            var result = new OracleClassification();
            foreach (var kv in runDisagreements.OrderBy(k => k.Key, StringComparer.Ordinal))
            {
                if (!IsClassified(kv.Key, comparedFiles, staleFiles))
                    continue;
                if (!baseline.Verdicts.TryGetValue(kv.Key, out var old))
                    result.New.Add((kv.Key, kv.Value.Antlr, kv.Value.New));
                else if (old != kv.Value)
                    result.Changed.Add((kv.Key, kv.Value.Antlr, kv.Value.New));
            }
            foreach (var kv in baseline.Verdicts.OrderBy(k => k.Key, StringComparer.Ordinal))
                if (IsClassified(kv.Key, comparedFiles, staleFiles) && !runDisagreements.ContainsKey(kv.Key))
                    result.Fixed.Add((kv.Key, kv.Value.Antlr, kv.Value.New));
            return result;
        }

        /// <summary>
        /// Updates <paramref name="baseline"/> in place: fixed V lines are removed; the V line of a stale compared file is replaced
        /// by the run's disagreement (or dropped without one); new and changed disagreements are only taken over for files
        /// <paramref name="accept"/> accepts (null accepts nothing). <paramref name="removedFiles"/> are the files removed from the
        /// corpus (stale and not in the run, as BaselineComparer.Update computes them): their V lines are dropped. V lines of other
        /// files that were not compared (outside the run, or crash-excluded: neither compared nor stale) stay verbatim.
        /// All paths are repo-relative with '/' separators, as BaselineComparer's Norm yields them; they are compared ordinally.
        /// </summary>
        public static void Update(Baseline baseline, IReadOnlyDictionary<string, (string Antlr, string New)> runDisagreements,
            ISet<string> comparedFiles, ISet<string> staleFiles, ISet<string> removedFiles, OracleClassification result, Func<string, bool> accept)
        {
            foreach (var path in removedFiles)
                baseline.Verdicts.Remove(path);
            foreach (var f in result.Fixed)
                baseline.Verdicts.Remove(f.Path);
            foreach (var path in staleFiles)
            {
                if (!comparedFiles.Contains(path))
                    continue;
                if (runDisagreements.TryGetValue(path, out var v))
                    baseline.Verdicts[path] = v;
                else
                    baseline.Verdicts.Remove(path);
            }
            if (accept == null)
                return;
            foreach (var n in result.New.Concat(result.Changed))
                if (accept(n.Path))
                    baseline.Verdicts[n.Path] = (n.Antlr, n.New);
        }

        private static bool IsClassified(string path, ISet<string> comparedFiles, ISet<string> staleFiles)
        {
            return comparedFiles.Contains(path) && !staleFiles.Contains(path);
        }
    }
}
