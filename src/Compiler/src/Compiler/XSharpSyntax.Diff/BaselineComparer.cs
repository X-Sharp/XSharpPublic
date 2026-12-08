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
    /// <summary>The outcome of comparing a run with the baseline (spec 2.3).</summary>
    public sealed class BaselineResult
    {
        /// <summary>Mismatches whose identity is not in the baseline (or more often than the baseline counts).</summary>
        public List<IdeDiff> New { get; } = new List<IdeDiff>();
        /// <summary>Mismatches whose identity is in the baseline with a different old or new value.</summary>
        public List<IdeDiff> Changed { get; } = new List<IdeDiff>();
        /// <summary>Baseline entries that the run no longer produces (the baseline objects themselves).</summary>
        public List<BaselineMismatch> Fixed { get; } = new List<BaselineMismatch>();
        /// <summary>Frozen allowlisted diffs (<see cref="IdeDiff.Frozen"/>) whose identity is not among the A lines (or more often).</summary>
        public List<IdeDiff> NewAllowlisted { get; } = new List<IdeDiff>();
        /// <summary>Frozen allowlisted diffs whose identity is among the A lines with a different old or new value.</summary>
        public List<IdeDiff> ChangedAllowlisted { get; } = new List<IdeDiff>();
        /// <summary>A lines that the run no longer produces.</summary>
        public List<BaselineMismatch> FixedAllowlisted { get; } = new List<BaselineMismatch>();
        public List<(string Path, string Construct, int Old, int New)> UnsupportedUp { get; } = new List<(string Path, string Construct, int Old, int New)>();
        public List<(string Path, string Construct, int Old, int New)> UnsupportedDown { get; } = new List<(string Path, string Construct, int Old, int New)>();
        /// <summary>Files whose baseline data is not comparable (hash changed, new file, removed file), '/' separators.</summary>
        public List<string> StaleFiles { get; } = new List<string>();

        public bool Fails
        {
            get { return New.Count + Changed.Count + NewAllowlisted.Count + ChangedAllowlisted.Count + UnsupportedUp.Count > 0; }
        }
    }

    /// <summary>Classifies a run against the key-set baseline and computes the updated baseline. Pure: no I/O.</summary>
    public static class BaselineComparer
    {
        private static string Norm(string path)
        {
            return path == null ? null : path.Replace('\\', '/');
        }

        private static int CompareOldNew(string oldA, string newA, string oldB, string newB)
        {
            int c = string.CompareOrdinal(oldA, oldB);
            return c != 0 ? c : string.CompareOrdinal(newA, newB);
        }

        /// <summary>Allowlisted by an entry with "when": compared with the A lines.</summary>
        private static bool IsFrozen(IdeDiff d)
        {
            return d.Category == DiffCategory.Allowlisted && d.Frozen;
        }

        /// <summary>
        /// Classifies <paramref name="diffs"/> (only Mismatch, Unsupported and frozen Allowlisted matter) against <paramref name="baseline"/>.
        /// <paramref name="runHashes"/> maps the path of every file of the run to its hash; <paramref name="removedCandidate"/>
        /// tells whether a baseline file that is not in the run counts as removed (stale) or is simply not part of this run.
        /// </summary>
        public static BaselineResult Classify(Baseline baseline, IReadOnlyList<IdeDiff> diffs, IReadOnlyDictionary<string, string> runHashes, Func<string, bool> removedCandidate)
        {
            var result = new BaselineResult();
            var stale = FindStale(baseline, runHashes, removedCandidate);
            var run = new HashSet<string>(runHashes.Keys.Select(Norm), StringComparer.Ordinal);
            RequireDiffsInRun(diffs, run);
            result.StaleFiles.AddRange(stale.OrderBy(p => p, StringComparer.Ordinal));

            // Mismatches (M lines) and frozen allowlisted diffs (A lines): the same multiset classification, separate key sets.
            var mismatches = new List<IdeDiff>();
            var frozen = new List<IdeDiff>();
            foreach (var d in diffs)
            {
                if (d.Category != DiffCategory.Mismatch && d.Category != DiffCategory.Unsupported && !IsFrozen(d))
                    continue;
                var path = Norm(d.File);
                if (!run.Contains(path))
                    continue;
                if (stale.Contains(path))
                {
                    d.Baseline = "stale";
                    continue;
                }
                if (d.Category == DiffCategory.Mismatch)
                    mismatches.Add(d);
                else if (IsFrozen(d))
                    frozen.Add(d);
            }
            ClassifyEntries(mismatches, baseline.Mismatches, run, stale, result.New, result.Changed, result.Fixed);
            ClassifyEntries(frozen, baseline.Allowlisted, run, stale, result.NewAllowlisted, result.ChangedAllowlisted, result.FixedAllowlisted);

            // Unsupported constructs, per (path, construct).
            var runCounts = CountUnsupported(diffs, run, stale);
            var allKeys = new HashSet<(string Path, string Construct)>(runCounts.Keys);
            var baseCounts = new Dictionary<(string Path, string Construct), int>();
            foreach (var kv in baseline.Unsupported)
            {
                var key = (Norm(kv.Key.Path), kv.Key.Construct);
                if (!run.Contains(key.Item1) || stale.Contains(key.Item1))
                    continue;
                baseCounts[key] = kv.Value;
                allKeys.Add(key);
            }
            foreach (var key in allKeys.OrderBy(k => k.Path, StringComparer.Ordinal).ThenBy(k => k.Construct, StringComparer.Ordinal))
            {
                int o, n;
                baseCounts.TryGetValue(key, out o);
                runCounts.TryGetValue(key, out n);
                if (n > o)
                    result.UnsupportedUp.Add((key.Path, key.Construct, o, n));
                else if (n < o)
                    result.UnsupportedDown.Add((key.Path, key.Construct, o, n));
            }
            return result;
        }

        /// <summary>
        /// The multiset classification of one key set (M or A lines), per identity: equal (Old, New) pairs are known; the
        /// rest pair in ordinal (Old, New) order as changed; surplus run diffs are new, surplus entries fixed.
        /// <paramref name="runDiffs"/> are the run's diffs of that kind in non-stale files of the run, in run order.
        /// </summary>
        private static void ClassifyEntries(List<IdeDiff> runDiffs, List<BaselineMismatch> entries, HashSet<string> run, HashSet<string> stale,
            List<IdeDiff> newOut, List<IdeDiff> changedOut, List<BaselineMismatch> fixedOut)
        {
            var runGroups = new Dictionary<string, List<(IdeDiff Diff, BaselineMismatch Entry)>>(StringComparer.Ordinal);
            var order = new List<string>();
            foreach (var d in runDiffs)
            {
                var entry = BaselineMismatch.From(d);
                List<(IdeDiff, BaselineMismatch)> list;
                if (!runGroups.TryGetValue(entry.Identity, out list))
                {
                    list = new List<(IdeDiff, BaselineMismatch)>();
                    runGroups[entry.Identity] = list;
                    order.Add(entry.Identity);
                }
                list.Add((d, entry));
            }

            var baseGroups = new Dictionary<string, List<BaselineMismatch>>(StringComparer.Ordinal);
            foreach (var m in entries)
            {
                var path = Norm(m.Path);
                if (!run.Contains(path) || stale.Contains(path))
                    continue;
                List<BaselineMismatch> list;
                if (!baseGroups.TryGetValue(Identity(m), out list))
                {
                    list = new List<BaselineMismatch>();
                    baseGroups[Identity(m)] = list;
                }
                list.Add(m);
            }

            var newSet = new HashSet<IdeDiff>();
            var changedSet = new HashSet<IdeDiff>();
            var fixedList = new List<BaselineMismatch>();
            foreach (var identity in order)
            {
                var runList = runGroups[identity];
                List<BaselineMismatch> baseList;
                if (!baseGroups.TryGetValue(identity, out baseList))
                    baseList = new List<BaselineMismatch>();
                var remainingBase = new List<BaselineMismatch>(baseList);
                var remainingRun = new List<(IdeDiff Diff, BaselineMismatch Entry)>();
                // equal (Old, New) first
                foreach (var r in runList)
                {
                    int i = remainingBase.FindIndex(b => b.Old == r.Entry.Old && b.New == r.Entry.New);
                    if (i >= 0)
                    {
                        remainingBase.RemoveAt(i);
                        r.Diff.Baseline = "known";
                    }
                    else
                        remainingRun.Add(r);
                }
                // then ordinal order of (Old, New)
                remainingBase.Sort((a, b) => CompareOldNew(a.Old, a.New, b.Old, b.New));
                remainingRun.Sort((a, b) => CompareOldNew(a.Entry.Old, a.Entry.New, b.Entry.Old, b.Entry.New));
                int paired = Math.Min(remainingBase.Count, remainingRun.Count);
                for (int i = 0; i < paired; i++)
                {
                    remainingRun[i].Diff.Baseline = "changed";
                    changedSet.Add(remainingRun[i].Diff);
                }
                for (int i = paired; i < remainingRun.Count; i++)
                {
                    remainingRun[i].Diff.Baseline = "new";
                    newSet.Add(remainingRun[i].Diff);
                }
                for (int i = paired; i < remainingBase.Count; i++)
                    fixedList.Add(remainingBase[i]);
                baseGroups.Remove(identity);
            }
            // identities that are only in the baseline
            foreach (var kv in baseGroups)
                fixedList.AddRange(kv.Value);

            foreach (var d in runDiffs)
            {
                if (changedSet.Contains(d))
                    changedOut.Add(d);
                else if (newSet.Contains(d))
                    newOut.Add(d);
            }
            fixedOut.AddRange(fixedList.OrderBy(Identity, StringComparer.Ordinal)
                                       .ThenBy(m => m.Old, StringComparer.Ordinal)
                                       .ThenBy(m => m.New, StringComparer.Ordinal));
        }

        /// <summary>
        /// Returns the baseline after this run (spec 2.4): stale files are taken over completely (removed ones dropped),
        /// fixed entries (M and A) are removed and unsupported counts lowered; new/changed/unsupported+ are only taken over for files
        /// <paramref name="accept"/> accepts (null accepts nothing). The input baseline is not modified.
        /// </summary>
        public static Baseline Update(Baseline baseline, IReadOnlyList<IdeDiff> diffs, IReadOnlyDictionary<string, string> runHashes, BaselineResult result, Func<string, bool> accept)
        {
            var run = new HashSet<string>(runHashes.Keys.Select(Norm), StringComparer.Ordinal);
            RequireDiffsInRun(diffs, run);
            var stale = new HashSet<string>(result.StaleFiles, StringComparer.Ordinal);
            var removed = new HashSet<string>(stale.Where(p => !run.Contains(p)), StringComparer.Ordinal);
            // files whose entries are replaced by the run's: stale files of the run and accepted files
            var takeOver = new HashSet<string>(stale.Where(run.Contains), StringComparer.Ordinal);
            if (accept != null)
                foreach (var p in run)
                    if (accept(p))
                        takeOver.Add(p);

            var updated = new Baseline();
            foreach (var kv in baseline.FileHashes)
                if (!removed.Contains(Norm(kv.Key)))
                    updated.FileHashes[kv.Key] = kv.Value;
            foreach (var kv in runHashes)
                updated.FileHashes[Norm(kv.Key)] = kv.Value;

            UpdateEntries(baseline.Mismatches, diffs.Where(d => d.Category == DiffCategory.Mismatch), result.Fixed, removed, takeOver, updated.Mismatches);
            UpdateEntries(baseline.Allowlisted, diffs.Where(IsFrozen), result.FixedAllowlisted, removed, takeOver, updated.Allowlisted);

            var lowered = new Dictionary<(string, string), int>();
            foreach (var t in result.UnsupportedDown)
                lowered[(t.Path, t.Construct)] = t.New;
            foreach (var kv in baseline.Unsupported)
            {
                var key = (Norm(kv.Key.Path), kv.Key.Construct);
                if (removed.Contains(key.Item1) || takeOver.Contains(key.Item1))
                    continue;
                int n;
                if (lowered.TryGetValue(key, out n))
                {
                    if (n > 0)
                        updated.Unsupported[key] = n;
                }
                else
                    updated.Unsupported[kv.Key] = kv.Value;
            }
            foreach (var kv in CountUnsupported(diffs, run, new HashSet<string>(StringComparer.Ordinal)))
                if (takeOver.Contains(kv.Key.Path))
                    updated.Unsupported[kv.Key] = kv.Value;
            return updated;
        }

        /// <summary>
        /// The updated entries of one key set (M or A lines): the baseline's, without removed, taken-over and fixed ones, plus
        /// the run's <paramref name="runDiffs"/> of the taken-over files.
        /// </summary>
        private static void UpdateEntries(List<BaselineMismatch> entries, IEnumerable<IdeDiff> runDiffs, List<BaselineMismatch> fixedEntries,
            HashSet<string> removed, HashSet<string> takeOver, List<BaselineMismatch> target)
        {
            var fixedSet = new HashSet<BaselineMismatch>(fixedEntries);
            foreach (var m in entries)
            {
                var path = Norm(m.Path);
                if (removed.Contains(path) || takeOver.Contains(path) || fixedSet.Contains(m))
                    continue;
                target.Add(m);
            }
            foreach (var d in runDiffs)
            {
                if (takeOver.Contains(Norm(d.File)))
                    target.Add(BaselineMismatch.From(d));
            }
        }

        /// <summary>runHashes holds every file of the run, so a Mismatch/Unsupported/frozen diff outside it means the caller's path forms disagree.</summary>
        private static void RequireDiffsInRun(IReadOnlyList<IdeDiff> diffs, HashSet<string> run)
        {
            foreach (var d in diffs)
            {
                if (d.Category != DiffCategory.Mismatch && d.Category != DiffCategory.Unsupported && !IsFrozen(d))
                    continue;
                if (!run.Contains(Norm(d.File)))
                    throw new InvalidOperationException("Diff of file '" + d.File + "' is not in the run's file hashes.");
            }
        }

        private static string Identity(BaselineMismatch m)
        {
            return Norm(m.Path) + "|" + m.Area + "|" + m.Rule + "|" + m.Key + "|" + m.Field;
        }

        private static HashSet<string> FindStale(Baseline baseline, IReadOnlyDictionary<string, string> runHashes, Func<string, bool> removedCandidate)
        {
            var stale = new HashSet<string>(StringComparer.Ordinal);
            var baseHashes = new Dictionary<string, string>(StringComparer.Ordinal);
            foreach (var kv in baseline.FileHashes)
                baseHashes[Norm(kv.Key)] = kv.Value;
            var run = new HashSet<string>(StringComparer.Ordinal);
            foreach (var kv in runHashes)
            {
                var path = Norm(kv.Key);
                run.Add(path);
                string h;
                if (!baseHashes.TryGetValue(path, out h) || !string.Equals(h, kv.Value, StringComparison.Ordinal))
                    stale.Add(path);
            }
            foreach (var path in baseHashes.Keys)
                if (!run.Contains(path) && removedCandidate != null && removedCandidate(path))
                    stale.Add(path);
            return stale;
        }

        private static Dictionary<(string Path, string Construct), int> CountUnsupported(IReadOnlyList<IdeDiff> diffs, HashSet<string> run, HashSet<string> stale)
        {
            var counts = new Dictionary<(string Path, string Construct), int>();
            foreach (var d in diffs)
            {
                if (d.Category != DiffCategory.Unsupported)
                    continue;
                var path = Norm(d.File);
                if (!run.Contains(path) || stale.Contains(path))
                    continue;
                var key = (path, d.Construct);
                int n;
                counts.TryGetValue(key, out n);
                counts[key] = n + 1;
            }
            return counts;
        }
    }
}
