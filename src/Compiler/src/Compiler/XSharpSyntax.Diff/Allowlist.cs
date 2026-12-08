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
    public sealed class AllowlistException : Exception
    {
        public AllowlistException(string message) : base(message) { }
    }

    /// <summary>
    /// Known, reasoned differences. JSON: an array of { "files": glob, "area"?: Entities|Blocks|Locals, "entityKind"?, "field"?,
    /// "rule"?: MissingInNew|ExtraInNew|Value, "old"?, "new"? (anchored .NET regexes over the whole value), "delta"?: integer,
    /// "reason": string }. An entry with "delta" matches only a diff whose Old and New are both integers with
    /// Old - New == delta (e.g. a span offset that XsParser shifts by exactly one). "when": an array of allowlistable
    /// <see cref="Fact"/> names, all of which must hold on the old element of the diff; the entry must also set "area" and
    /// either "field" or a MissingInNew/ExtraInNew "rule".
    /// </summary>
    public sealed class Allowlist
    {
        private sealed class Entry
        {
            public Regex Files;
            public IdeArea? Area;
            public string EntityKind;
            public string Field;
            public DiffRule? Rule;
            public Regex Old;
            public Regex New;
            public long? Delta;
            public Fact[] When;
        }

        private readonly List<Entry> entries;
        private readonly bool[] used;
        private readonly object gate = new object();

        public static Allowlist Empty { get { return new Allowlist(new List<Entry>()); } }

        /// <summary>True when an entry has a "when": the run then needs the per-file <see cref="OldFacts"/>.</summary>
        public bool UsesFacts { get; }

        private Allowlist(List<Entry> entries)
        {
            this.entries = entries;
            used = new bool[entries.Count];
            UsesFacts = entries.Exists(e => e.When != null);
        }

        public static Allowlist Load(string path)
        {
            JsonDocument doc;
            try { doc = JsonDocument.Parse(File.ReadAllText(path, Encoding.UTF8)); }
            catch (JsonException ex) { throw new AllowlistException("Allowlist '" + path + "' is not valid JSON: " + ex.Message); }
            using (doc)
            {
                if (doc.RootElement.ValueKind != JsonValueKind.Array)
                    throw new AllowlistException("Allowlist '" + path + "' must be a JSON array.");
                var list = new List<Entry>();
                int i = 0;
                foreach (var el in doc.RootElement.EnumerateArray())
                {
                    list.Add(Parse(el, i));
                    i++;
                }
                return new Allowlist(list);
            }
        }

        private static string Str(JsonElement obj, string name, int index)
        {
            foreach (var p in obj.EnumerateObject())
            {
                if (!string.Equals(p.Name, name, StringComparison.OrdinalIgnoreCase)) continue;
                if (p.Value.ValueKind != JsonValueKind.String)
                    throw new AllowlistException("Allowlist entry " + index + ": '" + name + "' must be a string.");
                return p.Value.GetString();
            }
            return null;
        }

        private static long? Int(JsonElement obj, string name, int index)
        {
            foreach (var p in obj.EnumerateObject())
            {
                if (!string.Equals(p.Name, name, StringComparison.OrdinalIgnoreCase)) continue;
                if (p.Value.ValueKind != JsonValueKind.Number || !p.Value.TryGetInt64(out long v))
                    throw new AllowlistException("Allowlist entry " + index + ": '" + name + "' must be an integer.");
                return v;
            }
            return null;
        }

        /// <summary>Old and New are integers and Old - New == <paramref name="delta"/>.</summary>
        private static bool HasDelta(IdeDiff d, long delta)
        {
            const System.Globalization.NumberStyles style = System.Globalization.NumberStyles.AllowLeadingSign;
            var culture = System.Globalization.CultureInfo.InvariantCulture;
            return long.TryParse(d.Old, style, culture, out long o) && long.TryParse(d.New, style, culture, out long n) && o - n == delta;
        }

        private static Regex Anchored(string pattern, string what, int index)
        {
            try { return new Regex("\\A(?:" + pattern + ")\\z", RegexOptions.CultureInvariant); }
            catch (ArgumentException ex) { throw new AllowlistException("Allowlist entry " + index + ": invalid regex in '" + what + "': " + ex.Message); }
        }

        private static T? Enum<T>(string text, string what, int index) where T : struct
        {
            if (text == null) return null;
            T v;
            if (!System.Enum.TryParse(text, false, out v) || !System.Enum.IsDefined(typeof(T), v))
                throw new AllowlistException("Allowlist entry " + index + ": invalid '" + what + "' value '" + text + "'.");
            return v;
        }

        private static Entry Parse(JsonElement el, int index)
        {
            if (el.ValueKind != JsonValueKind.Object)
                throw new AllowlistException("Allowlist entry " + index + " must be an object.");
            if (string.IsNullOrWhiteSpace(Str(el, "reason", index)))
                throw new AllowlistException("Allowlist entry " + index + ": 'reason' is missing or blank.");
            var files = Str(el, "files", index);
            if (string.IsNullOrEmpty(files))
                throw new AllowlistException("Allowlist entry " + index + ": 'files' is missing or blank.");
            var e = new Entry
            {
                Files = GlobToRegex(files),
                Area = Enum<IdeArea>(Str(el, "area", index), "area", index),
                EntityKind = Str(el, "entityKind", index),
                Field = Str(el, "field", index),
                Rule = Enum<DiffRule>(Str(el, "rule", index), "rule", index)
            };
            if (e.Area == IdeArea.All)
                throw new AllowlistException("Allowlist entry " + index + ": 'area' must be Entities, Blocks or Locals.");
            var old = Str(el, "old", index);
            var neu = Str(el, "new", index);
            if (old != null) e.Old = Anchored(old, "old", index);
            if (neu != null) e.New = Anchored(neu, "new", index);
            e.Delta = Int(el, "delta", index);
            e.When = When(el, index);
            if (e.When != null)
            {
                // facts on a Locals diff are evaluated on the owner entity: without a narrow area/field the entry would
                // allowlist every diff of every file whose anchor has the property
                bool narrow = e.Field != null || e.Rule == DiffRule.MissingInNew || e.Rule == DiffRule.ExtraInNew;
                if (!e.Area.HasValue || !narrow)
                    throw new AllowlistException("Allowlist entry " + index + ": an entry with 'when' must also set 'area' and either 'field' or 'rule' (MissingInNew/ExtraInNew).");
            }
            return e;
        }

        private static Fact[] When(JsonElement obj, int index)
        {
            foreach (var p in obj.EnumerateObject())
            {
                if (!string.Equals(p.Name, "when", StringComparison.OrdinalIgnoreCase)) continue;
                if (p.Value.ValueKind != JsonValueKind.Array)
                    throw new AllowlistException("Allowlist entry " + index + ": 'when' must be an array of predicate names.");
                var list = new List<Fact>();
                foreach (var item in p.Value.EnumerateArray())
                {
                    if (item.ValueKind != JsonValueKind.String)
                        throw new AllowlistException("Allowlist entry " + index + ": 'when' must be an array of strings.");
                    var name = item.GetString();
                    if (!OldFacts.TryParse(name, out Fact fact))
                        throw new AllowlistException("Allowlist entry " + index + ": unknown predicate '" + name + "' in 'when'.");
                    if (!OldFacts.IsAllowlistable(fact))
                        throw new AllowlistException("Allowlist entry " + index + ": predicate '" + name + "' is not allowlistable (it describes a new-parser issue).");
                    list.Add(fact);
                }
                if (list.Count == 0)
                    throw new AllowlistException("Allowlist entry " + index + ": 'when' must not be empty.");
                return list.ToArray();
            }
            return null;
        }

        /// <summary>Fallback for Microsoft.Extensions.FileSystemGlobbing (not centrally versioned): ** matches across '/', * within a segment; "**/" also matches no directory.</summary>
        internal static Regex GlobToRegex(string glob)
        {
            var sb = new StringBuilder("\\A");
            for (int i = 0; i < glob.Length; i++)
            {
                char c = glob[i];
                if (c == '*')
                {
                    if (i + 1 < glob.Length && glob[i + 1] == '*')
                    {
                        i++;
                        if (i + 1 < glob.Length && glob[i + 1] == '/')
                        {
                            i++;
                            sb.Append("(?:.*/)?");
                        }
                        else sb.Append(".*");
                    }
                    else sb.Append("[^/]*");
                }
                else sb.Append(Regex.Escape(c.ToString()));
            }
            sb.Append("\\z");
            return new Regex(sb.ToString(), RegexOptions.CultureInvariant | RegexOptions.Singleline);
        }

        /// <summary>Index of the first matching entry (which is then marked used), or null.</summary>
        public int? Match(IdeDiff d, Lazy<OldFacts> facts = null)
        {
            var file = (d.File ?? "").Replace('\\', '/');
            for (int i = 0; i < entries.Count; i++)
            {
                var e = entries[i];
                if (!e.Files.IsMatch(file)) continue;
                if (e.Area.HasValue && e.Area.Value != d.Area) continue;
                if (e.EntityKind != null && e.EntityKind != IdeLookup.KindOf(d)) continue;
                if (e.Field != null && e.Field != d.Field) continue;
                if (e.Rule.HasValue && e.Rule.Value != d.Rule) continue;
                if (e.Old != null && !e.Old.IsMatch(d.Old ?? "")) continue;
                if (e.New != null && !e.New.IsMatch(d.New ?? "")) continue;
                if (e.Delta.HasValue && !HasDelta(d, e.Delta.Value)) continue;
                if (e.When != null && !WhenHolds(e.When, d, facts)) continue;
                lock (gate) used[i] = true;
                return i;
            }
            return null;
        }

        /// <summary>All predicates hold on the diff's old element; without facts none does.</summary>
        private static bool WhenHolds(Fact[] when, IdeDiff d, Lazy<OldFacts> facts)
        {
            if (facts == null) return false;
            var f = facts.Value;
            foreach (var fact in when)
                if (!f.Has(fact, d)) return false;
            return true;
        }

        /// <summary>True when entry <paramref name="index"/> has "when": its diffs are frozen in the baseline (A lines).</summary>
        public bool HasWhen(int index)
        {
            if (index < 0 || index >= entries.Count)
                throw new ArgumentOutOfRangeException(nameof(index));
            return entries[index].When != null;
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
