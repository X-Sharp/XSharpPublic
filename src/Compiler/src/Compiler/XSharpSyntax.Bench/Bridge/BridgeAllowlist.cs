//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text.Json;
using System.Text.RegularExpressions;
using XSharp.Syntax.Bridge;

namespace XSharp.Syntax.Bench.Bridge
{
    /// <summary>
    /// The known, reasoned tree-shape differences of the tree-equality runner: a JSON array of
    /// <c>{ "files": glob, "class": difference class, "reason": text }</c>, all mandatory. The glob is over the path relative to the
    /// corpus root (the repository for <c>corpus</c> and <c>fixtures</c>, the folder otherwise); a different unit whose file and class
    /// match an entry counts as allowlisted, not as different. Default file: <c>bridge-allowlist.json</c> next to this source.
    /// </summary>
    internal sealed class BridgeAllowlist
    {
        private sealed class Entry
        {
            public Regex Files = null!;
            public string Class = "";
            public string Reason = "";
        }

        private readonly List<Entry> _entries;

        private BridgeAllowlist(List<Entry> entries) => _entries = entries;

        public static BridgeAllowlist Load(string? path)
        {
            if (path == null || !File.Exists(path))
            {
                return new BridgeAllowlist(new List<Entry>());
            }
            var entries = new List<Entry>();
            using var doc = JsonDocument.Parse(File.ReadAllText(path));
            foreach (var e in doc.RootElement.EnumerateArray())
            {
                var files = e.GetProperty("files").GetString() ?? throw new InvalidDataException("bridge allowlist: files");
                entries.Add(new Entry
                {
                    Files = new Regex("^" + Regex.Escape(files).Replace(@"\*\*/", "(.*/)?").Replace(@"\*\*", ".*").Replace(@"\*", "[^/]*").Replace(@"\?", "[^/]") + "$",
                        RegexOptions.IgnoreCase | RegexOptions.CultureInvariant),
                    Class = e.GetProperty("class").GetString() ?? throw new InvalidDataException("bridge allowlist: class"),
                    Reason = e.GetProperty("reason").GetString() ?? throw new InvalidDataException("bridge allowlist: reason"),
                });
            }
            return new BridgeAllowlist(entries);
        }

        /// <summary>Marks the matching different units of every file as allowlisted (the reason goes to the unit's detail).</summary>
        public void Apply(IEnumerable<FileResult> results, Func<string, string> relative)
        {
            if (_entries.Count == 0)
            {
                return;
            }
            foreach (var r in results)
            {
                if (r.Units.All(u => u.Result != UnitResult.Different))
                {
                    continue;
                }
                var rel = relative(r.File);
                foreach (var u in r.Units.Where(u => u.Result == UnitResult.Different))
                {
                    var entry = _entries.FirstOrDefault(e => e.Class == u.Key && e.Files.IsMatch(rel));
                    if (entry != null)
                    {
                        u.Result = UnitResult.Allowlisted;
                        u.Detail = entry.Reason + " | " + u.Detail;
                    }
                }
            }
        }
    }
}
