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
using System.Text;
using System.Text.Json;
using System.Text.RegularExpressions;
using XSharp.Syntax.Ide;
using XSharp.Syntax.Shared;

namespace XSharp.Syntax.Diff
{
    /// <summary>report.md and report.json of a run.</summary>
    public static class ReportWriter
    {
        /// <summary>Fields XsParser never sets; they are not in the model and not compared.</summary>
        public const string ExcludedFields = "Dialect, GenericArgs, DeclaringType, InitExit";

        public const int MismatchesPerField = 20;

        private const string TimeFormat = "yyyy-MM-dd HH:mm:ss";

        private static readonly Regex FieldIndex = new Regex(@"\[[0-9]+\]", RegexOptions.CultureInvariant);

        private static string N(int v) => v.ToString(CultureInfo.InvariantCulture);

        /// <summary>"Entities typeName", "Locals span.start", "Blocks MissingInNew".</summary>
        internal static string FieldLabel(IdeDiff d) => d.Area + " " + (d.Field ?? d.Rule.ToString());

        public static void WriteMarkdown(DiffRunResult r, string path)
        {
            var sb = new StringBuilder();
            sb.Append("# Parser differential run\n\n");
            Header(sb, r);
            Totals(sb, r);
            BaselineSection(sb, r);
            OracleSection(sb, r);
            GateSection(sb, r);
            Causes(sb, r);
            Crashes(sb, r);
            Unsupported(sb, r);
            CommandLinesSection(sb, r);
            Mismatches(sb, r);
            Unused(sb, r);
            File.WriteAllText(path, sb.ToString().Replace("\n", "\r\n"), new UTF8Encoding(false));
        }

        private static void Header(StringBuilder sb, DiffRunResult r)
        {
            var info = r.DumpInfo ?? new DumpInfo();
            sb.Append("- Commit: ").Append(Commit()).Append('\n');
            sb.Append("- Corpus: ").Append(r.Corpus);
            if (!string.IsNullOrEmpty(r.FilesGlob))
            {
                sb.Append(", files `").Append(r.FilesGlob).Append('`');
            }
            sb.Append('\n');
            sb.Append("- Files compared: ").Append(N(r.Files)).Append(" (old-side dump: ").Append(N(info.Files)).Append(")\n");
            if (info.Files != r.Files)
            {
                sb.Append("- **Warning: the old-side dump reports ").Append(N(info.Files)).Append(" files, the run compared ").Append(N(r.Files))
                  .Append("** (dump-info.json does not belong to this file list)\n");
            }
            if (r.SelfCheck)
            {
                sb.Append("- Mode: self-check (the old dump compared with itself)\n");
            }
            sb.Append("- Excluded fields: ").Append(ExcludedFields).Append('\n');
            sb.Append("- XSharp.VSParser: `").Append(info.VsParserDll).Append("` (").Append(info.VsParserTime.ToString(TimeFormat, CultureInfo.InvariantCulture)).Append(")\n");
            sb.Append("- XSharp.CodeModel: `").Append(info.CodeModelDll).Append("` (").Append(info.CodeModelTime.ToString(TimeFormat, CultureInfo.InvariantCulture)).Append(")\n");
            sb.Append("- Allowlist: `").Append(r.AllowlistPath).Append('`').Append(r.AllowlistFound ? "" : " (absent: empty allowlist)").Append('\n');
            sb.Append("- Baseline: `").Append(r.BaselinePath).Append('`')
              .Append(r.BaselineUpdated ? " (updated)" : r.BaselineFound ? "" : " (absent, not used)").Append('\n');
            sb.Append("- Oracle C1: ").Append(r.OracleRan ? "run" : r.SelfCheck ? "not run (self-check)" : "not run (--no-oracle)").Append('\n');
            sb.Append("- Oracle allowlist: `").Append(r.OracleAllowlistPath).Append('`')
              .Append(r.OracleAllowlistFound ? "" : " (absent: empty oracle allowlist)").Append('\n');
            sb.Append("- Scope: `").Append(r.ScopePath).Append('`')
              .Append(r.ScopeFound ? " (" + N(r.Scope.Count) + " entries)" : " (absent: empty scope)").Append(r.GateRun ? ", gate run (--gate)" : "").Append('\n');
            sb.Append("- Crashes: old side ").Append(N(r.OldCrashes)).Append(", new side ").Append(N(r.NewCrashes))
              .Append(", comparer ").Append(N(r.ComparerCrashes)).Append(", oracle ").Append(N(r.OracleCrashes)).Append('\n');
            sb.Append("- Exit code: ").Append(N(r.ExitCode)).Append('\n');
            sb.Append("- Wall time: ").Append(Seconds(r.Elapsed)).Append(" (old side ").Append(Seconds(r.OldSideTime))
              .Append(", new side and comparison ").Append(Seconds(r.NewSideTime)).Append(")\n");
            sb.Append("- Threads: ").Append(N(r.Threads)).Append("\n\n");
        }

        private static string Seconds(TimeSpan t) => t.TotalSeconds.ToString("0.0", CultureInfo.InvariantCulture) + " s";

        private static Dictionary<string, int> TotalsByCategory(DiffRunResult r)
        {
            var totals = new Dictionary<string, int>(StringComparer.Ordinal);
            foreach (DiffCategory c in Enum.GetValues(typeof(DiffCategory)))
            {
                totals[c.ToString()] = r.Diffs.Count(d => d.Category == c);
            }
            return totals;
        }

        private static List<KeyValuePair<string, int>> MismatchesByField(DiffRunResult r)
            => r.Diffs.Where(d => d.Category == DiffCategory.Mismatch).GroupBy(FieldLabel)
                .Select(g => new KeyValuePair<string, int>(g.Key, g.Count()))
                .OrderByDescending(p => p.Value).ThenBy(p => p.Key, StringComparer.Ordinal).ToList();

        private sealed class ConstructCount
        {
            public string Construct;
            public int Files;
            public int Diffs;
        }

        private static List<ConstructCount> UnsupportedConstructs(DiffRunResult r)
            => r.Diffs.Where(d => d.Category == DiffCategory.Unsupported).GroupBy(d => d.Construct ?? "(unknown)")
                .Select(g => new ConstructCount { Construct = g.Key, Files = g.Select(d => d.File).Distinct(StringComparer.OrdinalIgnoreCase).Count(), Diffs = g.Count() })
                .OrderByDescending(c => c.Diffs).ThenBy(c => c.Construct, StringComparer.Ordinal).ToList();

        private static void Totals(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Totals\n\n| Category | Diffs |\n|---|---:|\n");
            foreach (var p in TotalsByCategory(r))
            {
                sb.Append("| ").Append(p.Key).Append(" | ").Append(N(p.Value)).Append(" |\n");
            }
            sb.Append("\n### Mismatches per field\n\n");
            var byField = MismatchesByField(r);
            if (byField.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            sb.Append("| Field | Mismatches |\n|---|---:|\n");
            foreach (var p in byField)
            {
                sb.Append("| ").Append(p.Key).Append(" | ").Append(N(p.Value)).Append(" |\n");
            }
            sb.Append('\n');
        }

        private static void Crashes(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Crashes\n\n");
            var crashes = r.Diffs.Where(d => d.Category == DiffCategory.Crash).ToList();
            if (crashes.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            foreach (var d in crashes)
            {
                sb.Append("- `").Append(d.File).Append("`: ");
                if (d.Old != null)
                {
                    // a comparer or oracle failure (DiffRun) carries its own prefix
                    var ownPrefix = d.Old.StartsWith("comparer", StringComparison.Ordinal) || d.Old.StartsWith(DiffRun.OracleCrashPrefix, StringComparison.Ordinal);
                    sb.Append(ownPrefix ? "" : "old side: ").Append(Short(d.Old)).Append(' ');
                }
                if (d.New != null)
                {
                    sb.Append("new side: ").Append(Short(d.New));
                }
                sb.Append('\n');
            }
            sb.Append('\n');
        }

        private static void Unsupported(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Unsupported constructs\n\n");
            var constructs = UnsupportedConstructs(r);
            if (constructs.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            sb.Append("| Construct | Files | Diffs |\n|---|---:|---:|\n");
            foreach (var c in constructs)
            {
                sb.Append("| ").Append(c.Construct.Replace("|", "\\|")).Append(" | ").Append(N(c.Files)).Append(" | ").Append(N(c.Diffs)).Append(" |\n");
            }
            sb.Append('\n');
        }

        private sealed class CommandLineCount
        {
            public string Word;
            public bool Known;
            public int Lines;
            public int Files;
            public int InScopeLines;
        }

        /// <summary>
        /// The opaque UDC lines of the new side by the word that accounts for them: a rule word (supported, no
        /// diagnostic) or, for an unknown command, its first token (unsupported, also in the Unsupported constructs table).
        /// </summary>
        private static List<CommandLineCount> CommandLineCounts(DiffRunResult r)
        {
            var counts = new Dictionary<(string Word, bool Known), CommandLineCount>();
            foreach (var (path, lines) in r.CommandLines)
            {
                bool inScope = !r.FileScopes.TryGetValue(path, out var scope) || scope.Class == ScopeClass.InScope;
                foreach (var group in lines.GroupBy(l => (l.Word, l.Known)))
                {
                    if (!counts.TryGetValue(group.Key, out var c))
                    {
                        c = new CommandLineCount { Word = group.Key.Word, Known = group.Key.Known };
                        counts.Add(group.Key, c);
                    }
                    int n = group.Count();
                    c.Lines += n;
                    c.Files++;
                    c.InScopeLines += inScope ? n : 0;
                }
            }
            return counts.Values.OrderByDescending(c => c.Known).ThenByDescending(c => c.Lines).ThenBy(c => c.Word, StringComparer.Ordinal).ToList();
        }

        private static void CommandLinesSection(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Command lines\n\n");
            var counts = CommandLineCounts(r);
            if (counts.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            sb.Append("Opaque UDC lines of the new side by the word that accounts for them: the first match word of a `#command` or `#translate` rule ")
              .Append("(a rule word: supported, no diagnostic), or the first token of an unknown command (unsupported).\n\n");
            sb.Append("| Word | Rule word | Lines | Files | In-scope lines |\n|---|---|---:|---:|---:|\n");
            foreach (var c in counts)
            {
                sb.Append("| `").Append(c.Word.Replace("|", "\\|").Replace("`", "'")).Append("` | ").Append(c.Known ? "yes" : "no").Append(" | ").Append(N(c.Lines))
                  .Append(" | ").Append(N(c.Files)).Append(" | ").Append(N(c.InScopeLines)).Append(" |\n");
            }
            sb.Append('\n');
        }

        private static void Mismatches(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Mismatches by field\n\n");
            var byField = MismatchesByField(r);
            if (byField.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            var sources = new Dictionary<string, string[]>(StringComparer.OrdinalIgnoreCase);
            foreach (var field in byField)
            {
                sb.Append("### ").Append(field.Key).Append(" (").Append(N(field.Value)).Append(")\n\n");
                foreach (var d in r.Diffs.Where(d => d.Category == DiffCategory.Mismatch && FieldLabel(d) == field.Key).Take(MismatchesPerField))
                {
                    MismatchItem(sb, r, sources, d, false);
                }
            }
        }

        /// <summary>One Mismatch diff with its old and new value and a source excerpt of both sides; <paramref name="withField"/> adds the field label.</summary>
        private static void MismatchItem(StringBuilder sb, DiffRunResult r, Dictionary<string, string[]> sources, IdeDiff d, bool withField)
        {
            r.NewLines.TryGetValue(d, out int newLine);
            sb.Append("- `").Append(d.File).Append(':').Append(N(d.Line)).Append("` ");
            if (withField)
            {
                sb.Append(FieldLabel(d)).Append(' ');
            }
            sb.Append('`').Append(d.Key).Append("`: old `")
              .Append(Short(d.Old ?? "(none)")).Append("`, new `").Append(Short(d.New ?? "(none)")).Append('`');
            if (d.AllowlistIndex.HasValue)
            {
                sb.Append(" (allowlist entry ").Append(N(d.AllowlistIndex.Value)).Append(')');
            }
            sb.Append("\n\n");
            var lines = SourceLines(sources, d.File);
            sb.Append("  ```\n");
            Excerpt(sb, "old", lines, d.Rule == DiffRule.ExtraInNew ? 0 : d.Line);
            Excerpt(sb, "new", lines, newLine);
            sb.Append("  ```\n\n");
        }

        /// <summary>
        /// Spec 2.5: the six baseline results, the new and changed frozen allowlisted diffs (A lines) separately; new, changed
        /// and unsupported+ completely, fixed and stale per file.
        /// </summary>
        private static void BaselineSection(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Baseline\n\n");
            var b = r.BaselineResult;
            if (b == null)
            {
                sb.Append("Not classified (self-check).\n\n");
                return;
            }
            sb.Append("| Result | Count |\n|---|---:|\n");
            sb.Append("| New | ").Append(N(b.New.Count)).Append(" |\n");
            sb.Append("| Changed | ").Append(N(b.Changed.Count)).Append(" |\n");
            sb.Append("| New (allowlisted, frozen) | ").Append(N(b.NewAllowlisted.Count)).Append(" |\n");
            sb.Append("| Changed (allowlisted, frozen) | ").Append(N(b.ChangedAllowlisted.Count)).Append(" |\n");
            sb.Append("| Unsupported increased | ").Append(N(b.UnsupportedUp.Count)).Append(" |\n");
            sb.Append("| Fixed | ").Append(N(b.Fixed.Count)).Append(" |\n");
            sb.Append("| Fixed (allowlisted, frozen) | ").Append(N(b.FixedAllowlisted.Count)).Append(" |\n");
            sb.Append("| Unsupported decreased | ").Append(N(b.UnsupportedDown.Count)).Append(" |\n");
            sb.Append("| Stale files | ").Append(N(b.StaleFiles.Count)).Append(" |\n");
            sb.Append("| Not compared (crash) | ").Append(N(r.NotComparedFiles.Count)).Append(" |\n\n");
            if (r.NotComparedFiles.Count > 0)
            {
                // a crashed file keeps its baseline entries unchanged; the crash fails the run
                sb.Append("Not compared (crash): ").Append(string.Join(", ", r.NotComparedFiles.Select(p => "`" + p + "`"))).Append("\n\n");
            }

            sb.Append("### New since baseline by cause\n\n");
            var newByCause = ByCause(b.New);
            if (newByCause.Count == 0)
            {
                sb.Append("None.\n\n");
            }
            else
            {
                sb.Append("| Cause | New |\n|---|---:|\n");
                foreach (var g in newByCause)
                {
                    sb.Append("| ").Append(g.Key).Append(" | ").Append(N(g.Count())).Append(" |\n");
                }
                sb.Append('\n');
            }

            var sources = new Dictionary<string, string[]>(StringComparer.OrdinalIgnoreCase);
            foreach (var (title, list) in new[] { ("New", b.New), ("Changed", b.Changed),
                ("New (allowlisted, frozen)", b.NewAllowlisted), ("Changed (allowlisted, frozen)", b.ChangedAllowlisted) })
            {
                sb.Append("### ").Append(title).Append("\n\n");
                if (list.Count == 0)
                {
                    sb.Append("None.\n\n");
                }
                foreach (var d in list)
                {
                    MismatchItem(sb, r, sources, d, true);
                }
            }

            sb.Append("### Unsupported increased\n\n");
            if (b.UnsupportedUp.Count == 0)
            {
                sb.Append("None.\n\n");
            }
            else
            {
                sb.Append("| File | Construct | Baseline | Run |\n|---|---|---:|---:|\n");
                foreach (var u in b.UnsupportedUp)
                {
                    sb.Append("| `").Append(u.Path).Append("` | ").Append(u.Construct.Replace("|", "\\|")).Append(" | ")
                      .Append(N(u.Old)).Append(" | ").Append(N(u.New)).Append(" |\n");
                }
                sb.Append('\n');
            }

            FixedPerFile(sb, "Fixed", b.Fixed);
            FixedPerFile(sb, "Fixed (allowlisted, frozen)", b.FixedAllowlisted);

            sb.Append("### Stale\n\n");
            if (b.StaleFiles.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            // per stale file: the run's diffs that were not compared with the baseline (0 for a file no longer in the run)
            var staleDiffs = r.Diffs.Where(d => d.Baseline == "stale").ToLookup(d => d.File.Replace('\\', '/'), StringComparer.Ordinal);
            sb.Append("| File | Mismatches | Allowlisted (frozen) | Unsupported |\n|---|---:|---:|---:|\n");
            foreach (var path in b.StaleFiles)
            {
                var stale = staleDiffs[path];
                sb.Append("| `").Append(path).Append("` | ").Append(N(stale.Count(d => d.Category == DiffCategory.Mismatch)))
                  .Append(" | ").Append(N(stale.Count(d => d.Category == DiffCategory.Allowlisted)))
                  .Append(" | ").Append(N(stale.Count(d => d.Category == DiffCategory.Unsupported))).Append(" |\n");
            }
            sb.Append('\n');
        }

        /// <summary>
        /// Spec 2.2: the oracle C1 verdicts. Files per verdict pair, the disagreements (allowlisted, and the V line results new,
        /// changed and fixed, each file with its first source line), the first-error ordinals of the files with an error, and the
        /// unused oracle allowlist entries.
        /// </summary>
        private static void OracleSection(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Oracle\n\n");
            if (!r.OracleRan)
            {
                sb.Append(r.SelfCheck ? "Not run (self-check).\n\n" : "Not run (--no-oracle); the V lines of the baseline are left untouched.\n\n");
                return;
            }
            sb.Append("| ANTLR | New | Files |\n|---|---|---:|\n");
            foreach (var antlr in new[] { OracleVerdict.Ok, OracleVerdict.Error })
            {
                foreach (var neu in new[] { OracleVerdict.Ok, OracleVerdict.Error })
                {
                    sb.Append("| ").Append(DiffRun.VerdictText(antlr)).Append(" | ").Append(DiffRun.VerdictText(neu)).Append(" | ")
                      .Append(N(r.Oracle.Count(o => o.Result.Antlr == antlr && o.Result.New == neu))).Append(" |\n");
                }
            }
            sb.Append('\n');
            if (r.OracleCrashes > 0)
            {
                sb.Append("Oracle crashes (no verdicts, see Crashes): ").Append(N(r.OracleCrashes)).Append("\n\n");
            }

            var c = r.OracleClassification;
            sb.Append("| Disagreements | Count |\n|---|---:|\n");
            sb.Append("| Allowlisted | ").Append(N(r.Oracle.Count(o => o.AllowlistIndex.HasValue))).Append(" |\n");
            if (c != null)
            {
                sb.Append("| New | ").Append(N(c.New.Count)).Append(" |\n");
                sb.Append("| Changed | ").Append(N(c.Changed.Count)).Append(" |\n");
                sb.Append("| Fixed | ").Append(N(c.Fixed.Count)).Append(" |\n");
            }
            sb.Append('\n');

            // reported only (not a gate): where the parsers report their first error, as an ordinal of the preprocessed tokens
            sb.Append("### First error (token ordinal)\n\n| First error | Files |\n|---|---:|\n");
            var withError = r.Oracle.Where(o => o.Result.AntlrFirstError.HasValue || o.Result.NewFirstError.HasValue).ToList();
            int both = withError.Count(o => o.Result.AntlrFirstError.HasValue && o.Result.NewFirstError.HasValue);
            int equal = withError.Count(o => o.Result.AntlrFirstError.HasValue && o.Result.AntlrFirstError == o.Result.NewFirstError);
            sb.Append("| Equal | ").Append(N(equal)).Append(" |\n");
            sb.Append("| Different | ").Append(N(both - equal)).Append(" |\n");
            sb.Append("| One side only | ").Append(N(withError.Count - both)).Append(" |\n\n");

            if (c != null)
            {
                var sources = new Dictionary<string, string[]>(StringComparer.OrdinalIgnoreCase);
                var byPath = r.Oracle.ToDictionary(o => o.Path, o => o.Result, StringComparer.Ordinal);
                foreach (var (title, list) in new[] { ("New", c.New), ("Changed", c.Changed), ("Fixed", c.Fixed) })
                {
                    sb.Append("### ").Append(title).Append("\n\n");
                    if (list.Count == 0)
                    {
                        sb.Append("None.\n\n");
                    }
                    foreach (var (path, antlr, neu) in list)
                    {
                        sb.Append("- `").Append(path).Append("`: antlr ").Append(antlr).Append(", new ").Append(neu);
                        if (title == "Fixed")
                        {
                            sb.Append(" (baseline)");
                        }
                        if (byPath.TryGetValue(path, out var o))
                        {
                            sb.Append("; first error: antlr ").Append(Ordinal(o.AntlrFirstError)).Append(", new ").Append(Ordinal(o.NewFirstError));
                        }
                        sb.Append("\n\n  ```\n");
                        FirstSourceLine(sb, SourceLines(sources, path));
                        sb.Append("  ```\n\n");
                    }
                }
            }

            sb.Append("### Unused oracle allowlist entries\n\n");
            if (r.UnusedOracleAllowlistEntries.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            var entries = AllowlistEntries(r.OracleAllowlistPath);
            foreach (var i in r.UnusedOracleAllowlistEntries)
            {
                sb.Append("- #").Append(N(i));
                if (i < entries.Count)
                {
                    sb.Append(": `").Append(entries[i]).Append('`');
                }
                sb.Append('\n');
            }
            sb.Append('\n');
        }

        /// <summary>
        /// Decision D3: the gate view. The numbers per scope class, the in-scope Mismatches per cause, the gate criteria (what
        /// <c>--gate</c> judges), the scope bookkeeping (stale invalid-code files, unused scope entries) and the files of the
        /// foreign-dialect and invalid-code classes that carry U, M or V lines.
        /// </summary>
        private static void GateSection(StringBuilder sb, DiffRunResult r)
        {
            var g = r.Gate;
            sb.Append("## Gate view\n\n");
            sb.Append("U counts Unsupported diffs, M Mismatch diffs, V oracle disagreements outside the oracle allowlist. The gate applies to the in-scope files.\n\n");
            sb.Append("| Scope class | Files | U | M | V |\n|---|---:|---:|---:|---:|\n");
            foreach (var cls in new[] { ScopeClass.InScope, ScopeClass.ForeignDialect, ScopeClass.InvalidCode })
            {
                int files = r.FileScopes.Count(p => p.Value.Class == cls);
                int u = r.Diffs.Count(d => d.Scope == cls && d.Category == DiffCategory.Unsupported);
                int m = r.Diffs.Count(d => d.Scope == cls && d.Category == DiffCategory.Mismatch);
                int v = cls == ScopeClass.InScope ? g.InScopeV : cls == ScopeClass.ForeignDialect ? g.Foreign.V : g.Invalid.V;
                sb.Append("| ").Append(ScopeNames.Text(cls)).Append(" | ").Append(N(files)).Append(" | ").Append(N(u)).Append(" | ")
                  .Append(N(m)).Append(" | ").Append(N(v)).Append(" |\n");
            }
            sb.Append('\n');

            sb.Append("### In-scope Mismatches by cause\n\n");
            if (g.InScopeMismatchByCause.Count == 0)
            {
                sb.Append("None.\n\n");
            }
            else
            {
                sb.Append("| Cause | M |\n|---|---:|\n");
                foreach (var p in g.InScopeMismatchByCause.OrderByDescending(p => p.Value).ThenBy(p => p.Key, StringComparer.Ordinal))
                {
                    sb.Append("| ").Append(p.Key).Append(" | ").Append(N(p.Value)).Append(" |\n");
                }
                sb.Append('\n');
            }

            sb.Append("### Gate criteria\n\n| Criterion | Value | Result |\n|---|---:|---|\n");
            sb.Append("| In-scope U = 0 | ").Append(N(g.InScopeUnsupported)).Append(" | ").Append(g.InScopeUnsupported == 0 ? "PASS" : "FAIL").Append(" |\n");
            sb.Append("| In-scope M with a cause other than xsparser:* = 0 | ").Append(N(g.NonQuirkMismatches)).Append(" | ").Append(g.NonQuirkMismatches == 0 ? "PASS" : "FAIL").Append(" |\n");
            sb.Append("| In-scope V = 0 | ").Append(N(g.InScopeV)).Append(" | ").Append(g.InScopeV == 0 ? "PASS" : "FAIL").Append(" |\n");
            sb.Append("| Oracle C1 ran (Gate C1 is judged on its verdicts) | ").Append(g.OracleRan ? "yes" : "no").Append(" | ").Append(g.OracleRan ? "PASS" : "FAIL").Append(" |\n");
            sb.Append("| Whole corpus (no --files) | ").Append(g.Partial ? "no" : "yes").Append(" | ").Append(g.Partial ? "PARTIAL" : "PASS").Append(" |\n");
            sb.Append("| Gate | | ").Append(g.Verdict).Append(" |\n\n");
            sb.Append(r.GateRun ? "This is a gate run (--gate): a failing gate gives exit code 1.\n\n" : "Not a gate run: the exit code does not depend on the criteria above.\n\n");

            sb.Append("### Scope bookkeeping (fails every run)\n\n");
            if (!r.OracleRan)
            {
                sb.Append("Invalid-code files are not checked without the oracle.\n\n");
            }
            sb.Append("Invalid-code files whose oracle verdict is not error/error: ");
            if (g.StaleInvalidCode.Count == 0)
            {
                sb.Append("none.\n\n");
            }
            else
            {
                sb.Append(N(g.StaleInvalidCode.Count)).Append(" (remove the scope entry, or fix the parser)\n\n");
                foreach (var path in g.StaleInvalidCode)
                {
                    sb.Append("- `").Append(path).Append("`\n");
                }
                sb.Append('\n');
            }
            sb.Append("Scope entries that match no corpus file: ");
            ScopeEntryList(sb, r, g.UnusedScopeEntries);
            sb.Append("Scope entries unused in this run (reported only; a partial run does not see every corpus file): ");
            ScopeEntryList(sb, r, r.ScopeEntriesUnusedInRun);

            sb.Append("### Foreign-dialect and invalid-code files with U, M or V lines\n\n");
            var oracleDisagrees = new HashSet<string>(r.Oracle.Where(o => !o.Result.Agree && !o.AllowlistIndex.HasValue).Select(o => o.Path), StringComparer.Ordinal);
            var rows = new List<(ScopeClass Class, string Path, string Reason, int U, int M, int V)>();
            var outOfScope = r.Diffs.Where(d => d.Scope != ScopeClass.InScope).ToLookup(d => d.File, StringComparer.Ordinal);
            foreach (var p in r.FileScopes.OrderBy(p => p.Key, StringComparer.Ordinal))
            {
                if (p.Value.Class == ScopeClass.InScope)
                {
                    continue;
                }
                int u = outOfScope[p.Key].Count(d => d.Category == DiffCategory.Unsupported);
                int m = outOfScope[p.Key].Count(d => d.Category == DiffCategory.Mismatch);
                int v = oracleDisagrees.Contains(p.Key) ? 1 : 0;
                if (u + m + v > 0)
                {
                    rows.Add((p.Value.Class, p.Key, p.Value.Reason, u, m, v));
                }
            }
            if (rows.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            sb.Append("| Class | File | Reason | U | M | V |\n|---|---|---|---:|---:|---:|\n");
            foreach (var row in rows.OrderBy(x => x.Class).ThenBy(x => x.Path, StringComparer.Ordinal))
            {
                sb.Append("| ").Append(ScopeNames.Text(row.Class)).Append(" | `").Append(row.Path).Append("` | ").Append((row.Reason ?? "").Replace("|", "\\|"))
                  .Append(" | ").Append(N(row.U)).Append(" | ").Append(N(row.M)).Append(" | ").Append(N(row.V)).Append(" |\n");
            }
            sb.Append('\n');
        }

        /// <summary>"none." or the scope entries (index, glob, class, reason) as a list.</summary>
        private static void ScopeEntryList(StringBuilder sb, DiffRunResult r, IReadOnlyList<int> indexes)
        {
            if (indexes.Count == 0)
            {
                sb.Append("none.\n\n");
                return;
            }
            sb.Append(N(indexes.Count)).Append("\n\n");
            foreach (var i in indexes)
            {
                sb.Append("- #").Append(N(i)).Append(": `").Append(r.Scope.Glob(i)).Append("` (").Append(ScopeNames.Text(r.Scope.ClassOf(i))).Append("): ")
                  .Append(r.Scope.Reason(i)).Append('\n');
            }
            sb.Append('\n');
        }

        private static string Ordinal(int? value) => value.HasValue ? N(value.Value) : "-";

        /// <summary>The first non-blank source line, numbered; "(none)" for an empty or unreadable file.</summary>
        private static void FirstSourceLine(StringBuilder sb, string[] lines)
        {
            for (int i = 0; i < lines.Length; i++)
            {
                if (lines[i].Trim().Length > 0)
                {
                    sb.Append("  ").Append((i + 1).ToString(CultureInfo.InvariantCulture).PadLeft(5)).Append(" | ").Append(lines[i].TrimEnd()).Append('\n');
                    return;
                }
            }
            sb.Append("  (none)\n");
        }

        /// <summary>The fixed baseline entries (M or A lines) per file.</summary>
        private static void FixedPerFile(StringBuilder sb, string title, List<BaselineMismatch> entries)
        {
            sb.Append("### ").Append(title).Append("\n\n");
            var perFile = entries.GroupBy(m => m.Path, StringComparer.Ordinal).OrderBy(g => g.Key, StringComparer.Ordinal).ToList();
            if (perFile.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            sb.Append("| File | Fixed entries |\n|---|---:|\n");
            foreach (var g in perFile)
            {
                sb.Append("| `").Append(g.Key).Append("` | ").Append(N(g.Count())).Append(" |\n");
            }
            sb.Append('\n');
        }

        /// <summary>The Mismatches per cause, with the share and the three largest classes of each cause.</summary>
        private static void Causes(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Mismatches by cause\n\n");
            var mismatches = r.Diffs.Where(d => d.Category == DiffCategory.Mismatch).ToList();
            if (mismatches.Count == 0)
            {
                sb.Append("None.\n\n");
                return;
            }
            sb.Append("| Cause | Mismatches | Share | Largest classes (area rule field kind) |\n|---|---:|---:|---|\n");
            foreach (var g in ByCause(mismatches))
            {
                var classes = g.GroupBy(ClassLabel).OrderByDescending(c => c.Count()).ThenBy(c => c.Key, StringComparer.Ordinal).Take(3)
                    .Select(c => c.Key + " (" + N(c.Count()) + ")");
                sb.Append("| ").Append(g.Key).Append(" | ").Append(N(g.Count())).Append(" | ")
                  .Append((100.0 * g.Count() / mismatches.Count).ToString("0.0", CultureInfo.InvariantCulture)).Append(" % | ")
                  .Append(string.Join("; ", classes).Replace("|", "\\|")).Append(" |\n");
            }
            sb.Append('\n');
            if (r.AttributionErrors.Count > 0)
            {
                // the diffs of these files are kept (cause attribution-error); the exit code is not affected
                sb.Append("Attribution errors:\n\n");
                foreach (var (file, message) in r.AttributionErrors)
                {
                    sb.Append("- `").Append(file).Append("`: ").Append(Short(message)).Append('\n');
                }
                sb.Append('\n');
            }
        }

        /// <summary>Diffs grouped by cause ("(none)" for a diff without one), largest group first, then by name.</summary>
        private static List<IGrouping<string, IdeDiff>> ByCause(IEnumerable<IdeDiff> diffs)
            => diffs.GroupBy(d => d.Cause ?? "(none)").OrderByDescending(g => g.Count()).ThenBy(g => g.Key, StringComparer.Ordinal).ToList();

        /// <summary>A mismatch class: area, rule, field with folded indexes ("-" without a field), entity kind ("-" for blocks).</summary>
        private static string ClassLabel(IdeDiff d)
        {
            var field = d.Field == null ? "-" : FieldIndex.Replace(d.Field, "[*]");
            return d.Area + " " + d.Rule + " " + field + " " + (IdeLookup.KindOf(d) ?? "-");
        }

        private static string[] SourceLines(Dictionary<string, string[]> cache, string file)
        {
            if (!cache.TryGetValue(file, out var lines))
            {
                try
                {
                    lines = File.ReadAllText(CorpusFiles.ToAbsolute(file)).Replace("\r\n", "\n").Replace('\r', '\n').Split('\n');
                }
                catch (IOException)
                {
                    lines = Array.Empty<string>();
                }
                cache[file] = lines;
            }
            return lines;
        }

        /// <summary>Three source lines around 1-based <paramref name="line"/>, numbered; "(none)" without an element.</summary>
        private static void Excerpt(StringBuilder sb, string side, string[] lines, int line)
        {
            if (line <= 0 || line > lines.Length)
            {
                sb.Append("  ").Append(side).Append(": (none)\n");
                return;
            }
            sb.Append("  ").Append(side).Append(":\n");
            for (int i = Math.Max(1, line - 1); i <= Math.Min(lines.Length, line + 1); i++)
            {
                sb.Append("  ").Append(i == line ? "> " : "  ").Append(i.ToString(CultureInfo.InvariantCulture).PadLeft(5)).Append(" | ").Append(lines[i - 1].TrimEnd()).Append('\n');
            }
        }

        private static string Short(string value)
        {
            var v = value.Replace("\r", "\\r").Replace("\n", "\\n").Replace("`", "'");
            return v.Length <= 120 ? v : v.Substring(0, 117) + "...";
        }

        private static void Unused(StringBuilder sb, DiffRunResult r)
        {
            sb.Append("## Unused allowlist entries\n\n");
            var unused = r.UnusedAllowlistEntries ?? Array.Empty<int>();
            if (unused.Count == 0)
            {
                sb.Append("None.\n");
                return;
            }
            var entries = AllowlistEntries(r.AllowlistPath);
            foreach (var i in unused)
            {
                sb.Append("- #").Append(N(i));
                if (i < entries.Count)
                {
                    sb.Append(": `").Append(entries[i]).Append('`');
                }
                sb.Append('\n');
            }
        }

        /// <summary>The allowlist entries as compact JSON text (for the report), or none when the file cannot be read.</summary>
        private static List<string> AllowlistEntries(string path)
        {
            var result = new List<string>();
            try
            {
                using (var doc = JsonDocument.Parse(File.ReadAllText(path, Encoding.UTF8)))
                {
                    foreach (var e in doc.RootElement.EnumerateArray())
                    {
                        result.Add(e.GetRawText().Replace("\r", "").Replace("\n", " ").Replace("`", "'"));
                    }
                }
            }
            catch (Exception ex) when (ex is IOException || ex is JsonException || ex is InvalidOperationException)
            {
            }
            return result;
        }

        /// <summary>git rev-parse HEAD in the repository, or "unknown".</summary>
        private static string Commit()
        {
            try
            {
                var psi = new ProcessStartInfo("git", "rev-parse HEAD")
                {
                    WorkingDirectory = CorpusFiles.RepoRoot,
                    UseShellExecute = false,
                    RedirectStandardOutput = true,
                    RedirectStandardError = true,
                    CreateNoWindow = true,
                };
                using (var p = Process.Start(psi))
                {
                    var output = p.StandardOutput.ReadToEnd().Trim();
                    p.WaitForExit();
                    return p.ExitCode == 0 && output.Length > 0 ? output : "unknown";
                }
            }
            catch (Exception ex) when (ex is System.ComponentModel.Win32Exception || ex is InvalidOperationException)
            {
                return "unknown";
            }
        }

        public static void WriteJson(DiffRunResult r, string path)
        {
            var info = r.DumpInfo ?? new DumpInfo();
            using (var stream = File.Create(path))
            using (var w = new Utf8JsonWriter(stream, new JsonWriterOptions { Indented = true }))
            {
                w.WriteStartObject();
                w.WriteStartObject("header");
                w.WriteString("commit", Commit());
                w.WriteString("corpus", r.Corpus);
                w.WriteString("filesGlob", r.FilesGlob);
                w.WriteNumber("files", r.Files);
                w.WriteNumber("dumpFiles", info.Files);
                w.WriteBoolean("selfCheck", r.SelfCheck);
                w.WriteString("excludedFields", ExcludedFields);
                w.WriteString("vsParserDll", info.VsParserDll);
                w.WriteString("vsParserTime", info.VsParserTime.ToString(TimeFormat, CultureInfo.InvariantCulture));
                w.WriteString("codeModelDll", info.CodeModelDll);
                w.WriteString("codeModelTime", info.CodeModelTime.ToString(TimeFormat, CultureInfo.InvariantCulture));
                w.WriteString("allowlist", r.AllowlistPath);
                w.WriteBoolean("allowlistFound", r.AllowlistFound);
                w.WriteString("baseline", r.BaselinePath);
                w.WriteBoolean("baselineFound", r.BaselineFound);
                w.WriteBoolean("baselineUpdated", r.BaselineUpdated);
                w.WriteNumber("oldCrashes", r.OldCrashes);
                w.WriteNumber("newCrashes", r.NewCrashes);
                w.WriteNumber("comparerCrashes", r.ComparerCrashes);
                w.WriteNumber("oracleCrashes", r.OracleCrashes);
                w.WriteBoolean("oracleRan", r.OracleRan);
                w.WriteString("oracleAllowlist", r.OracleAllowlistPath);
                w.WriteBoolean("oracleAllowlistFound", r.OracleAllowlistFound);
                w.WriteString("scope", r.ScopePath);
                w.WriteBoolean("scopeFound", r.ScopeFound);
                w.WriteBoolean("gateRun", r.GateRun);
                w.WriteNumber("exitCode", r.ExitCode);
                w.WriteNumber("threads", r.Threads);
                w.WriteNumber("elapsedSeconds", Math.Round(r.Elapsed.TotalSeconds, 1));
                w.WriteNumber("oldSideSeconds", Math.Round(r.OldSideTime.TotalSeconds, 1));
                w.WriteNumber("newSideSeconds", Math.Round(r.NewSideTime.TotalSeconds, 1));
                w.WriteEndObject();

                w.WriteStartObject("totals");
                foreach (var p in TotalsByCategory(r))
                {
                    w.WriteNumber(p.Key, p.Value);
                }
                w.WriteEndObject();

                w.WriteStartObject("mismatchesByField");
                foreach (var p in MismatchesByField(r))
                {
                    w.WriteNumber(p.Key, p.Value);
                }
                w.WriteEndObject();

                w.WriteStartArray("unsupportedConstructs");
                foreach (var c in UnsupportedConstructs(r))
                {
                    w.WriteStartObject();
                    w.WriteString("construct", c.Construct);
                    w.WriteNumber("files", c.Files);
                    w.WriteNumber("diffs", c.Diffs);
                    w.WriteEndObject();
                }
                w.WriteEndArray();

                w.WriteStartArray("commandLines");
                foreach (var c in CommandLineCounts(r))
                {
                    w.WriteStartObject();
                    w.WriteString("word", c.Word);
                    w.WriteBoolean("ruleWord", c.Known);
                    w.WriteNumber("lines", c.Lines);
                    w.WriteNumber("files", c.Files);
                    w.WriteNumber("inScopeLines", c.InScopeLines);
                    w.WriteEndObject();
                }
                w.WriteEndArray();

                if (r.BaselineResult != null)
                {
                    BaselineJson(w, r.BaselineResult, r.OracleClassification);
                }

                // the verdicts of every file the oracle checked, in corpus order (empty without the oracle)
                w.WriteStartArray("oracle");
                foreach (var (file, result, allowlistIndex) in r.Oracle)
                {
                    w.WriteStartObject();
                    w.WriteString("file", file);
                    w.WriteString("scope", ScopeNames.Text(r.FileScopes.TryGetValue(file, out var fileScope) ? fileScope.Class : ScopeClass.InScope));
                    w.WriteString("antlr", DiffRun.VerdictText(result.Antlr));
                    w.WriteString("new", DiffRun.VerdictText(result.New));
                    NumberOrNull(w, "antlrFirstError", result.AntlrFirstError);
                    NumberOrNull(w, "newFirstError", result.NewFirstError);
                    if (result.NewFirstDiagnostic != null)
                    {
                        w.WriteString("newFirstDiagnostic", result.NewFirstDiagnostic);
                    }
                    else
                    {
                        w.WriteNull("newFirstDiagnostic");
                    }
                    NumberOrNull(w, "allowlistIndex", allowlistIndex);
                    w.WriteEndObject();
                }
                w.WriteEndArray();

                GateJson(w, r.Gate);

                w.WriteStartArray("diffs");
                foreach (var d in r.Diffs)
                {
                    w.WriteStartObject();
                    w.WriteString("file", d.File);
                    w.WriteString("scope", ScopeNames.Text(d.Scope));
                    w.WriteString("area", d.Area.ToString());
                    w.WriteString("category", d.Category.ToString());
                    w.WriteString("rule", d.Rule.ToString());
                    w.WriteString("key", d.Key);
                    w.WriteString("field", d.Field);
                    w.WriteString("old", d.Old);
                    w.WriteString("new", d.New);
                    if (d.Construct != null)
                    {
                        w.WriteString("construct", d.Construct);
                    }
                    w.WriteNumber("line", d.Line);
                    if (r.NewLines.TryGetValue(d, out int newLine))
                    {
                        w.WriteNumber("newLine", newLine);
                    }
                    if (d.AllowlistIndex.HasValue)
                    {
                        w.WriteNumber("allowlistIndex", d.AllowlistIndex.Value);
                    }
                    if (d.Cause != null)
                    {
                        w.WriteString("cause", d.Cause);
                    }
                    if (d.Baseline != null)
                    {
                        w.WriteString("baseline", d.Baseline);
                    }
                    w.WriteEndObject();
                }
                w.WriteEndArray();

                w.WriteStartArray("unusedAllowlistEntries");
                foreach (var i in r.UnusedAllowlistEntries ?? Array.Empty<int>())
                {
                    w.WriteNumberValue(i);
                }
                w.WriteEndArray();
                w.WriteStartArray("unusedOracleAllowlistEntries");
                foreach (var i in r.UnusedOracleAllowlistEntries)
                {
                    w.WriteNumberValue(i);
                }
                w.WriteEndArray();
                w.WriteEndObject();
            }
        }

        /// <summary>The gate object: the in-scope numbers, the other classes' U/M/V, the scope bookkeeping and the verdict.</summary>
        private static void GateJson(Utf8JsonWriter w, GateView g)
        {
            w.WriteStartObject("gate");
            w.WriteNumber("inScopeUnsupported", g.InScopeUnsupported);
            w.WriteStartObject("inScopeMismatchByCause");
            foreach (var p in g.InScopeMismatchByCause)
            {
                w.WriteNumber(p.Key, p.Value);
            }
            w.WriteEndObject();
            w.WriteNumber("inScopeV", g.InScopeV);
            ScopeCountsJson(w, "foreign", g.Foreign);
            ScopeCountsJson(w, "invalid", g.Invalid);
            w.WriteStartArray("staleInvalidCode");
            foreach (var path in g.StaleInvalidCode)
            {
                w.WriteStringValue(path);
            }
            w.WriteEndArray();
            w.WriteStartArray("unusedScopeEntries");
            foreach (var i in g.UnusedScopeEntries)
            {
                w.WriteNumberValue(i);
            }
            w.WriteEndArray();
            w.WriteBoolean("oracleRan", g.OracleRan);
            w.WriteBoolean("partial", g.Partial);
            w.WriteBoolean("pass", g.Pass);
            w.WriteString("verdict", g.Verdict);
            w.WriteEndObject();
        }

        private static void ScopeCountsJson(Utf8JsonWriter w, string name, ScopeCounts c)
        {
            w.WriteStartObject(name);
            w.WriteNumber("U", c.U);
            w.WriteNumber("M", c.M);
            w.WriteNumber("V", c.V);
            w.WriteEndObject();
        }

        private static void NumberOrNull(Utf8JsonWriter w, string name, int? value)
        {
            if (value.HasValue)
            {
                w.WriteNumber(name, value.Value);
            }
            else
            {
                w.WriteNull(name);
            }
        }

        /// <summary>
        /// Spec 2.5: the fixed entries (M and A lines) and the unsupported changes (new/changed/known/stale are on each diff);
        /// The V line results in "oracle" (only when the oracle ran).
        /// </summary>
        private static void BaselineJson(Utf8JsonWriter w, BaselineResult b, OracleClassification oracle)
        {
            w.WriteStartObject("baseline");
            FixedJson(w, "fixed", b.Fixed);
            FixedJson(w, "fixedAllowlisted", b.FixedAllowlisted);
            UnsupportedChangesJson(w, "unsupportedUp", b.UnsupportedUp);
            UnsupportedChangesJson(w, "unsupportedDown", b.UnsupportedDown);
            w.WriteStartArray("staleFiles");
            foreach (var path in b.StaleFiles)
            {
                w.WriteStringValue(path);
            }
            w.WriteEndArray();
            if (oracle != null)
            {
                w.WriteStartObject("oracle");
                VerdictsJson(w, "new", oracle.New);
                VerdictsJson(w, "changed", oracle.Changed);
                VerdictsJson(w, "fixed", oracle.Fixed);
                w.WriteEndObject();
            }
            w.WriteEndObject();
        }

        private static void VerdictsJson(Utf8JsonWriter w, string name, List<(string Path, string Antlr, string New)> entries)
        {
            w.WriteStartArray(name);
            foreach (var (path, antlr, neu) in entries)
            {
                w.WriteStartObject();
                w.WriteString("file", path);
                w.WriteString("antlr", antlr);
                w.WriteString("new", neu);
                w.WriteEndObject();
            }
            w.WriteEndArray();
        }

        private static void FixedJson(Utf8JsonWriter w, string name, List<BaselineMismatch> entries)
        {
            w.WriteStartArray(name);
            foreach (var m in entries)
            {
                w.WriteStartObject();
                w.WriteString("file", m.Path);
                w.WriteString("area", m.Area.ToString());
                w.WriteString("rule", m.Rule.ToString());
                w.WriteString("key", m.Key);
                w.WriteString("field", m.Field);
                w.WriteString("old", m.Old);
                w.WriteString("new", m.New);
                w.WriteEndObject();
            }
            w.WriteEndArray();
        }

        private static void UnsupportedChangesJson(Utf8JsonWriter w, string name, List<(string Path, string Construct, int Old, int New)> changes)
        {
            w.WriteStartArray(name);
            foreach (var u in changes)
            {
                w.WriteStartObject();
                w.WriteString("file", u.Path);
                w.WriteString("construct", u.Construct);
                w.WriteNumber("old", u.Old);
                w.WriteNumber("new", u.New);
                w.WriteEndObject();
            }
            w.WriteEndArray();
        }
    }
}
