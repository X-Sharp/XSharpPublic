//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;

namespace XSharp.Syntax.Diff
{
    /// <summary>
    /// Known, reasoned oracle C1 verdict disagreements (oracle-allowlist.json). JSON: an array of
    /// { "files": glob, "antlr": "ok"|"error", "new": "ok"|"error", "reason": string }, all mandatory, antlr != new; optional
    /// "newFirstDiagnostic": the new parser's first diagnostic, exact text (ruling F-R18), which narrows the entry to that one fact.
    /// A file's disagreement matches the first entry whose glob matches the path and whose verdicts are the file's.
    /// Setup errors are <see cref="AllowlistException"/>s (the runner maps them to exit 2).
    /// </summary>
    public sealed class OracleAllowlist
    {
        private sealed class Entry
        {
            public Regex Files;
            public string Antlr;
            public string New;
            // F-R18: optional, the new parser's first diagnostic (exact text); null matches any
            public string NewFirstDiagnostic;
        }

        private readonly List<Entry> entries;
        private readonly bool[] used;
        private readonly object gate = new object();

        public static OracleAllowlist Empty { get { return new OracleAllowlist(new List<Entry>()); } }

        private OracleAllowlist(List<Entry> entries)
        {
            this.entries = entries;
            used = new bool[entries.Count];
        }

        public static OracleAllowlist Load(string path)
        {
            JsonDocument doc;
            try { doc = JsonDocument.Parse(File.ReadAllText(path, Encoding.UTF8)); }
            catch (JsonException ex) { throw new AllowlistException("Oracle allowlist '" + path + "' is not valid JSON: " + ex.Message); }
            using (doc)
            {
                if (doc.RootElement.ValueKind != JsonValueKind.Array)
                    throw new AllowlistException("Oracle allowlist '" + path + "' must be a JSON array.");
                var list = new List<Entry>();
                int i = 0;
                foreach (var el in doc.RootElement.EnumerateArray())
                {
                    list.Add(Parse(el, i));
                    i++;
                }
                return new OracleAllowlist(list);
            }
        }

        private static string Str(JsonElement obj, string name, int index)
        {
            foreach (var p in obj.EnumerateObject())
            {
                if (!string.Equals(p.Name, name, StringComparison.OrdinalIgnoreCase)) continue;
                if (p.Value.ValueKind != JsonValueKind.String)
                    throw new AllowlistException("Oracle allowlist entry " + index + ": '" + name + "' must be a string.");
                return p.Value.GetString();
            }
            return null;
        }

        private static string Verdict(JsonElement obj, string name, int index)
        {
            var v = Str(obj, name, index);
            if (v == null)
                throw new AllowlistException("Oracle allowlist entry " + index + ": '" + name + "' is missing.");
            if (v != Baseline.VerdictOk && v != Baseline.VerdictError)
                throw new AllowlistException("Oracle allowlist entry " + index + ": invalid '" + name + "' verdict '" + v + "' (expected 'ok' or 'error').");
            return v;
        }

        private static Entry Parse(JsonElement el, int index)
        {
            if (el.ValueKind != JsonValueKind.Object)
                throw new AllowlistException("Oracle allowlist entry " + index + " must be an object.");
            if (string.IsNullOrWhiteSpace(Str(el, "reason", index)))
                throw new AllowlistException("Oracle allowlist entry " + index + ": 'reason' is missing or blank.");
            var files = Str(el, "files", index);
            if (string.IsNullOrEmpty(files))
                throw new AllowlistException("Oracle allowlist entry " + index + ": 'files' is missing or blank.");
            var antlr = Verdict(el, "antlr", index);
            var neu = Verdict(el, "new", index);
            if (antlr == neu)
                throw new AllowlistException("Oracle allowlist entry " + index + ": 'antlr' and 'new' must differ (an entry allowlists a disagreement).");
            var diagnostic = Str(el, "newFirstDiagnostic", index);
            if (diagnostic != null && string.IsNullOrWhiteSpace(diagnostic))
                throw new AllowlistException("Oracle allowlist entry " + index + ": 'newFirstDiagnostic' is blank.");
            return new Entry { Files = Allowlist.GlobToRegex(files), Antlr = antlr, New = neu, NewFirstDiagnostic = diagnostic };
        }

        /// <summary>
        /// Index of the first matching entry (which is then marked used), or null. An entry with a <c>newFirstDiagnostic</c> matches only
        /// when <paramref name="newFirstDiagnostic"/> is that text (ruling F-R18: one fact of a file, not the whole file).
        /// </summary>
        public int? Match(string path, string antlr, string newVerdict, string newFirstDiagnostic = null)
        {
            var file = (path ?? "").Replace('\\', '/');
            for (int i = 0; i < entries.Count; i++)
            {
                var e = entries[i];
                if (e.Antlr != antlr || e.New != newVerdict || !e.Files.IsMatch(file)) continue;
                if (e.NewFirstDiagnostic != null && !string.Equals(e.NewFirstDiagnostic, newFirstDiagnostic, StringComparison.Ordinal)) continue;
                lock (gate) used[i] = true;
                return i;
            }
            return null;
        }

        public IReadOnlyList<int> UnusedEntries()
        {
            var r = new List<int>();
            lock (gate)
                for (int i = 0; i < used.Length; i++)
                    if (!used[i]) r.Add(i);
            return r;
        }
    }
}
