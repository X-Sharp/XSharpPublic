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
using System.Text.Json;
using System.Text.RegularExpressions;
using XSharp.Syntax.Ide;

namespace XSharp.Syntax.Diff
{
    /// <summary>
    /// The scope class of a corpus file: the gate (Gate A: U 0 and only xsparser:* causes; Gate C1: V 0)
    /// applies to <see cref="InScope"/> files; the other classes keep their frozen U/M/V lines in the baseline (new, changed and
    /// unsupported+ still fail the run) and get their own report section.
    /// </summary>
    public enum ScopeClass
    {
        /// <summary>A Core, VO, XBase++, Harbour or FoxPro file (also Vulcan and XBaseNet projects, which the new parser handles as Core).</summary>
        InScope,
        /// <summary>A listed script of a dialect the new parser does not handle (no project dialect is foreign).</summary>
        ForeignDialect,
        /// <summary>A listed file that is invalid code on purpose (compiler crash tests); valid only while the oracle says error/error.</summary>
        InvalidCode,
    }

    /// <summary>The spelling of the scope classes in scope.json and in the reports.</summary>
    public static class ScopeNames
    {
        public const string InScope = "in-scope";
        public const string ForeignDialect = "foreign-dialect";
        public const string InvalidCode = "invalid-code";

        public static string Text(ScopeClass scope)
        {
            switch (scope)
            {
                case ScopeClass.ForeignDialect: return ForeignDialect;
                case ScopeClass.InvalidCode: return InvalidCode;
                default: return InScope;
            }
        }
    }

    /// <summary>
    /// The scope of the corpus (scope.json) and the classification of a file. JSON: an array of
    /// { "files": glob, "class": "foreign-dialect" | "invalid-code", "reason": text }, all mandatory. The first entry whose glob
    /// matches the repo-relative path decides; a file no entry lists is foreign when the Dialect of its project is in the foreign list
    /// (<see cref="XSharp.Syntax.Shared.CorpusFiles.ProjectDialectFor"/>; empty), else in scope. Setup errors
    /// are <see cref="AllowlistException"/>s (the runner maps them to exit 2).
    /// </summary>
    public sealed class CorpusScope
    {
        private sealed class Entry
        {
            public string Glob;
            public Regex Files;
            public ScopeClass Class;
            public string Reason;
        }

        /// <summary>The project dialects whose files are foreign (the dialects of a later sub-project): none, XBase++, Harbour and FoxPro are in scope.</summary>
        private static readonly string[] s_foreignDialects = { };

        private readonly List<Entry> entries;

        public static CorpusScope Empty { get { return new CorpusScope(new List<Entry>()); } }

        private CorpusScope(List<Entry> entries)
        {
            this.entries = entries;
        }

        /// <summary>Number of entries of scope.json.</summary>
        public int Count { get { return entries.Count; } }

        /// <summary>The glob of entry <paramref name="index"/>.</summary>
        public string Glob(int index) { return entries[index].Glob; }

        /// <summary>The reason of entry <paramref name="index"/>.</summary>
        public string Reason(int index) { return entries[index].Reason; }

        /// <summary>The class of entry <paramref name="index"/>.</summary>
        public ScopeClass ClassOf(int index) { return entries[index].Class; }

        public static CorpusScope Load(string path)
        {
            JsonDocument doc;
            try { doc = JsonDocument.Parse(File.ReadAllText(path, Encoding.UTF8)); }
            catch (JsonException ex) { throw new AllowlistException("Scope file '" + path + "' is not valid JSON: " + ex.Message); }
            using (doc)
            {
                if (doc.RootElement.ValueKind != JsonValueKind.Array)
                    throw new AllowlistException("Scope file '" + path + "' must be a JSON array.");
                var list = new List<Entry>();
                int i = 0;
                foreach (var el in doc.RootElement.EnumerateArray())
                {
                    list.Add(Parse(el, i));
                    i++;
                }
                return new CorpusScope(list);
            }
        }

        private static string Str(JsonElement obj, string name, int index)
        {
            foreach (var p in obj.EnumerateObject())
            {
                if (!string.Equals(p.Name, name, StringComparison.OrdinalIgnoreCase)) continue;
                if (p.Value.ValueKind != JsonValueKind.String)
                    throw new AllowlistException("Scope entry " + index + ": '" + name + "' must be a string.");
                return p.Value.GetString();
            }
            return null;
        }

        private static Entry Parse(JsonElement el, int index)
        {
            if (el.ValueKind != JsonValueKind.Object)
                throw new AllowlistException("Scope entry " + index + " must be an object.");
            var files = Str(el, "files", index);
            if (string.IsNullOrWhiteSpace(files))
                throw new AllowlistException("Scope entry " + index + ": 'files' is missing or blank.");
            var cls = Str(el, "class", index);
            ScopeClass scope;
            if (cls == ScopeNames.ForeignDialect) scope = ScopeClass.ForeignDialect;
            else if (cls == ScopeNames.InvalidCode) scope = ScopeClass.InvalidCode;
            else if (cls == null)
                throw new AllowlistException("Scope entry " + index + ": 'class' is missing.");
            else
                throw new AllowlistException("Scope entry " + index + ": invalid 'class' '" + cls + "' (expected '" + ScopeNames.ForeignDialect + "' or '" + ScopeNames.InvalidCode + "').");
            var reason = Str(el, "reason", index);
            if (string.IsNullOrWhiteSpace(reason))
                throw new AllowlistException("Scope entry " + index + ": 'reason' is missing or blank.");
            var glob = files.Replace('\\', '/');
            return new Entry { Glob = glob, Files = Allowlist.GlobToRegex(glob), Class = scope, Reason = reason };
        }

        /// <summary>
        /// The class of a file and why: the first listed entry that matches <paramref name="relativePath"/> ('/' separators),
        /// else foreign for a <paramref name="projectDialect"/> of the foreign list (any case; empty), else in scope
        /// (also for a null dialect: a file in no project).
        /// </summary>
        public (ScopeClass Class, string Reason) Classify(string relativePath, string projectDialect)
        {
            var file = (relativePath ?? "").Replace('\\', '/');
            foreach (var e in entries)
            {
                if (e.Files.IsMatch(file)) return (e.Class, e.Reason);
            }
            if (projectDialect != null && s_foreignDialects.Contains(projectDialect, StringComparer.OrdinalIgnoreCase))
            {
                return (ScopeClass.ForeignDialect, "project dialect " + projectDialect);
            }
            return (ScopeClass.InScope, null);
        }

        /// <summary>The indexes of the entries whose glob matches none of <paramref name="files"/> (repo-relative, '/' separators).</summary>
        public IReadOnlyList<int> EntriesMatchingNothing(IEnumerable<string> files)
        {
            var list = files.Select(f => (f ?? "").Replace('\\', '/')).ToList();
            var result = new List<int>();
            for (int i = 0; i < entries.Count; i++)
            {
                if (!list.Any(f => entries[i].Files.IsMatch(f))) result.Add(i);
            }
            return result;
        }
    }

    /// <summary>The U, M and V lines of one scope class.</summary>
    public readonly record struct ScopeCounts(int U, int M, int V);

    /// <summary>
    /// The gate view of a run: the numbers the gate is judged on, per scope class. Gate A is U 0 and every
    /// Mismatch cause <c>xsparser:*</c>, Gate C1 is V 0, all over the <see cref="ScopeClass.InScope"/> files. U counts the
    /// Unsupported diffs, M the Mismatch diffs, V the oracle disagreements the oracle allowlist does not cover.
    /// </summary>
    public sealed class GateView
    {
        public int InScopeUnsupported { get; private set; }
        /// <summary>The in-scope Mismatches per cause (null cause: "(none)"), sorted by cause.</summary>
        public IReadOnlyDictionary<string, int> InScopeMismatchByCause { get; private set; } = new SortedDictionary<string, int>(StringComparer.Ordinal);
        public int InScopeV { get; private set; }
        public ScopeCounts Foreign { get; private set; }
        public ScopeCounts Invalid { get; private set; }
        /// <summary>Invalid-code files of the run whose oracle verdict is not error/error (the entry is stale), in corpus order.</summary>
        public IReadOnlyList<string> StaleInvalidCode { get; private set; } = Array.Empty<string>();
        /// <summary>Scope entries that match no file of the corpus.</summary>
        public IReadOnlyList<int> UnusedScopeEntries { get; private set; } = Array.Empty<int>();

        /// <summary>The prefix of the Mismatch causes that are known XsParser quirks.</summary>
        public const string QuirkCausePrefix = "xsparser:";

        /// <summary>Whether oracle C1 ran: without it there are no V lines to count, so Gate C1 is not judged and the gate cannot pass.</summary>
        public bool OracleRan { get; private set; }

        /// <summary>The run compared a part of the corpus (--files): its numbers are no gate verdict, so the gate cannot pass.</summary>
        public bool Partial { get; private set; }

        /// <summary>The three criteria over the in-scope files of the run: U 0, every Mismatch cause xsparser:*, V 0.</summary>
        public bool CriteriaPass
        {
            get
            {
                return InScopeUnsupported == 0 && InScopeV == 0 && NonQuirkMismatches == 0;
            }
        }

        /// <summary>
        /// Gate A and Gate C1 over the in-scope files: the criteria hold (<see cref="CriteriaPass"/>), the oracle ran (Gate C1 needs it)
        /// and the run covers the whole corpus (not <see cref="Partial"/>).
        /// </summary>
        public bool Pass
        {
            get
            {
                return CriteriaPass && OracleRan && !Partial;
            }
        }

        /// <summary>The gate verdict as the reports write it: PASS, FAIL, FAIL without the oracle, or PARTIAL for a --files run that meets the criteria.</summary>
        public string Verdict
        {
            get
            {
                if (!CriteriaPass) return "FAIL";
                if (!OracleRan) return "FAIL (no oracle: Gate C1 not judged)";
                if (Partial) return "PARTIAL (--files: not the whole corpus)";
                return "PASS";
            }
        }

        /// <summary>The in-scope Mismatches whose cause is not xsparser:*.</summary>
        public int NonQuirkMismatches
        {
            get
            {
                return InScopeMismatchByCause.Where(p => !p.Key.StartsWith(QuirkCausePrefix, StringComparison.Ordinal)).Sum(p => p.Value);
            }
        }

        /// <summary>The scope bookkeeping fails every run: a stale invalid-code entry or an entry that matches no corpus file.</summary>
        public bool BookkeepingFails { get { return StaleInvalidCode.Count > 0 || UnusedScopeEntries.Count > 0; } }

        /// <param name="diffs">The diffs of the run, each with its <see cref="IdeDiff.Scope"/>.</param>
        /// <param name="fileScopes">The scope class of every file of the run.</param>
        /// <param name="oracle">The oracle verdicts of the compared files, in corpus order (empty when the oracle did not run).</param>
        /// <param name="oracleRan">Whether the oracle ran; without it no invalid-code file can be checked and the gate does not pass.</param>
        /// <param name="unusedScopeEntries">The scope entries that match no corpus file.</param>
        /// <param name="partial">The run compared a part of the corpus (--files): the gate does not pass.</param>
        public static GateView Compute(IEnumerable<IdeDiff> diffs, IReadOnlyDictionary<string, (ScopeClass Class, string Reason)> fileScopes,
            IEnumerable<(string Path, OracleResult Result, int? AllowlistIndex)> oracle, bool oracleRan, IReadOnlyList<int> unusedScopeEntries,
            bool partial = false)
        {
            var byCause = new SortedDictionary<string, int>(StringComparer.Ordinal);
            int inScopeU = 0, inScopeV = 0;
            int[] u = new int[3], m = new int[3], v = new int[3];
            foreach (var d in diffs)
            {
                int c = (int)d.Scope;
                if (d.Category == DiffCategory.Unsupported)
                {
                    u[c]++;
                    if (d.Scope == ScopeClass.InScope) inScopeU++;
                }
                else if (d.Category == DiffCategory.Mismatch)
                {
                    m[c]++;
                    if (d.Scope == ScopeClass.InScope)
                    {
                        var cause = d.Cause ?? "(none)";
                        byCause.TryGetValue(cause, out var n);
                        byCause[cause] = n + 1;
                    }
                }
            }
            var stale = new List<string>();
            foreach (var (path, result, allowlistIndex) in oracle)
            {
                var scope = fileScopes.TryGetValue(path, out var s) ? s.Class : ScopeClass.InScope;
                if (!result.Agree && !allowlistIndex.HasValue)
                {
                    v[(int)scope]++;
                    if (scope == ScopeClass.InScope) inScopeV++;
                }
                if (oracleRan && scope == ScopeClass.InvalidCode && !(result.Antlr == OracleVerdict.Error && result.New == OracleVerdict.Error))
                {
                    stale.Add(path);
                }
            }
            return new GateView
            {
                OracleRan = oracleRan,
                Partial = partial,
                InScopeUnsupported = inScopeU,
                InScopeMismatchByCause = byCause,
                InScopeV = inScopeV,
                Foreign = new ScopeCounts(u[(int)ScopeClass.ForeignDialect], m[(int)ScopeClass.ForeignDialect], v[(int)ScopeClass.ForeignDialect]),
                Invalid = new ScopeCounts(u[(int)ScopeClass.InvalidCode], m[(int)ScopeClass.InvalidCode], v[(int)ScopeClass.InvalidCode]),
                StaleInvalidCode = stale,
                UnusedScopeEntries = unusedScopeEntries ?? Array.Empty<int>(),
            };
        }
    }
}
