//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Globalization;
using System.IO;
using System.Linq;

namespace XSharp.Syntax.Diff
{
    /// <summary>The command line; public for the tests (an InternalsVisibleTo would clash with their copy of CorpusFiles).</summary>
    public static class Program
    {
        private const string Usage =
            "Usage: XSharp.Syntax.Diff [--corpus core-vo | --corpus-root <folder>] [--files <glob>] [--allowlist <file>] [--baseline <file>]\n" +
            "                          [--update-baseline [--accept <glob>]] [--self-check] [--threads <n>]\n" +
            "                          [--no-oracle] [--oracle-allowlist <file>] [--scope <file>] [--gate] [--write-lists] [--native-lexer on|off] --out <dir>\n" +
            "  --files            glob over repo-relative paths, e.g. \"src/Runtime/XSharp.Core/**\"\n" +
            "  --allowlist        default src/Compiler/src/Compiler/XSharpSyntax.Diff/allowlist.json (absent: empty)\n" +
            "  --baseline         key-set baseline, default src/Compiler/src/Compiler/XSharpSyntax.Diff/baseline.tsv\n" +
            "                     (a missing file is a setup error unless --update-baseline or --self-check)\n" +
            "  --update-baseline  rewrite the baseline: take over stale files, drop fixed entries, lower unsupported counts\n" +
            "  --accept           with --update-baseline: also take over new, changed and unsupported+ entries of matching files\n" +
            "  --self-check       compare the old dump with itself (must give zero differences)\n" +
            "  --threads          degree of parallelism for the new side (default: processor count; the output does not depend on it)\n" +
            "  --no-oracle        skip oracle C1 (ANTLR vs new parser syntax verdicts); the V lines of the baseline stay untouched\n" +
            "  --oracle-allowlist default src/Compiler/src/Compiler/XSharpSyntax.Diff/oracle-allowlist.json (absent: empty)\n" +
            "  --scope            corpus scope (foreign-dialect and invalid-code files), default src/Compiler/src/Compiler/XSharpSyntax.Diff/scope.json\n" +
            "                     (default absent: empty, every file in scope unless its project dialect is foreign; a given file must exist)\n" +
            "  --native-lexer     on (default) or off: the new side lexes with the native lexer (IdeOptions.NativeLexer) or with today's lexer\n" +
            "  --gate             also exit 1 unless the gate view passes: in-scope U 0, every in-scope M cause xsparser:*, in-scope V 0\n" +
            "                     (needs the oracle: not with --no-oracle or --self-check; a --files run is partial and never passes)\n" +
            "  --write-lists      only write corpus-list.txt (the selected files as the old side's list) and scope.tsv (path, scope\n" +
            "                     class, reason) to --out, for XsParserBaseline colorseam scope=<file>; nothing is compared\n" +
            "Exit code: 0 ok, 1 crashes, or new, changed (mismatches, frozen allowlisted diffs or oracle verdicts) or unsupported+\n" +
            "against the baseline, an invalid-code file the oracle no longer rejects with both parsers, a scope entry that matches\n" +
            "no corpus file, or (--gate) a failing gate view; 2 usage or setup error.";

        private static int Main(string[] args) => Run(args);

        /// <summary>The options of a command line; an <see cref="ArgumentException"/> for a usage error.</summary>
        public static DiffRunOptions Parse(string[] args)
        {
            var options = new DiffRunOptions();
            for (int i = 0; i < args.Length; i++)
            {
                string Value()
                {
                    if (i + 1 >= args.Length)
                    {
                        throw new ArgumentException(args[i] + " needs a value.");
                    }
                    return args[++i];
                }
                switch (args[i])
                {
                    case "--corpus": options.Corpus = Value(); break;
                    case "--files": options.FilesGlob = Value(); break;
                    case "--corpus-root": options.CorpusRoot = Value(); break;
                    case "--allowlist": options.AllowlistPath = Value(); break;
                    case "--baseline": options.BaselinePath = Value(); break;
                    case "--update-baseline": options.UpdateBaseline = true; break;
                    case "--accept": options.AcceptGlob = Value(); break;
                    case "--self-check": options.SelfCheck = true; break;
                    case "--no-oracle": options.NoOracle = true; break;
                    case "--oracle-allowlist": options.OracleAllowlistPath = Value(); break;
                    case "--scope": options.ScopePath = Value(); break;
                    case "--gate": options.Gate = true; break;
                    case "--write-lists": options.WriteLists = true; break;
                    case "--out": options.OutDir = Value(); break;
                    case "--native-lexer":
                        var lexerText = Value();
                        if (lexerText != "on" && lexerText != "off")
                        {
                            throw new ArgumentException("--native-lexer needs on or off (was '" + lexerText + "').");
                        }
                        options.NativeLexer = lexerText == "on";
                        break;
                    case "--threads":
                        var text = Value();
                        if (!int.TryParse(text, NumberStyles.Integer, CultureInfo.InvariantCulture, out var threads) || threads < 1)
                        {
                            throw new ArgumentException("--threads needs an integer of at least 1 (was '" + text + "').");
                        }
                        options.Threads = threads;
                        break;
                    default: throw new ArgumentException("Unknown argument '" + args[i] + "'.");
                }
            }
            if (string.IsNullOrEmpty(options.OutDir))
            {
                throw new ArgumentException("--out is missing.");
            }
            if (options.AcceptGlob != null && !options.UpdateBaseline)
            {
                throw new ArgumentException("--accept needs --update-baseline.");
            }
            if (options.Gate && (options.NoOracle || options.SelfCheck))
            {
                throw new ArgumentException(DiffRun.GateNeedsOracle);
            }
            return options;
        }

        /// <summary>Runs the command line and returns the exit code (0, 1, or 2 for usage and setup errors).</summary>
        public static int Run(string[] args)
        {
            DiffRunOptions options;
            try
            {
                options = Parse(args);
            }
            catch (ArgumentException ex)
            {
                Console.Error.WriteLine(ex.Message);
                Console.Error.WriteLine(Usage);
                return 2;
            }

            if (options.WriteLists)
            {
                try
                {
                    var counts = DiffRun.WriteLists(options);
                    var outPath = Path.GetFullPath(options.OutDir);
                    Console.WriteLine(string.Format(CultureInfo.InvariantCulture, "{0} files ({1}); {2}, {3}",
                        counts.Values.Sum(), string.Join(", ", counts.OrderBy(p => p.Key).Select(p => ScopeNames.Text(p.Key) + " " + p.Value)),
                        Path.Combine(outPath, DiffRun.ListFileName), Path.Combine(outPath, DiffRun.ScopeFileName)));
                    return 0;
                }
                catch (Exception ex) when (DiffRun.IsSetupError(ex))
                {
                    Console.Error.WriteLine("XSharp.Syntax.Diff: " + ex.Message);
                    return 2;
                }
            }

            DiffRunResult result;
            try
            {
                result = DiffRun.Run(options);
            }
            catch (Exception ex) when (DiffRun.IsSetupError(ex))
            {
                Console.Error.WriteLine("XSharp.Syntax.Diff: " + ex.Message);
                return 2;
            }
            var outDir = Path.GetFullPath(options.OutDir);
            var md = Path.Combine(outDir, "report.md");
            ReportWriter.WriteMarkdown(result, md);
            ReportWriter.WriteJson(result, Path.Combine(outDir, "report.json"));

            var c = CultureInfo.InvariantCulture;
            Console.WriteLine(string.Format(c, "{0} files; crashes: old side {1}, new side {2}", result.Files, result.OldCrashes, result.NewCrashes));
            foreach (DiffCategory category in Enum.GetValues(typeof(DiffCategory)))
            {
                int n = 0;
                foreach (var d in result.Diffs)
                {
                    if (d.Category == category)
                    {
                        n++;
                    }
                }
                Console.WriteLine(string.Format(c, "  {0,-12} {1}", category, n));
            }
            var b = result.BaselineResult;
            if (b == null)
            {
                Console.WriteLine(string.Format(c, "Mismatches {0}; baseline not classified (self-check); wall time {1:0.0} s", result.Mismatches, result.Elapsed.TotalSeconds));
            }
            else
            {
                Console.WriteLine(string.Format(c, "Mismatches {0}; baseline{1}: new {2}, changed {3}, fixed {4}, unsupported +{5}/-{6}, stale files {7}; wall time {8:0.0} s",
                    result.Mismatches, result.BaselineUpdated ? " (updated)" : "", b.New.Count, b.Changed.Count, b.Fixed.Count,
                    b.UnsupportedUp.Count, b.UnsupportedDown.Count, b.StaleFiles.Count, result.Elapsed.TotalSeconds));
                Console.WriteLine(string.Format(c, "Allowlisted (frozen, A lines): new {0}, changed {1}, fixed {2}",
                    b.NewAllowlisted.Count, b.ChangedAllowlisted.Count, b.FixedAllowlisted.Count));
            }
            var oracle = result.OracleClassification;
            if (oracle == null)
            {
                Console.WriteLine("Oracle C1: not run");
            }
            else
            {
                int disagreements = 0, allowlisted = 0;
                foreach (var o in result.Oracle)
                {
                    if (!o.Result.Agree)
                    {
                        disagreements++;
                        if (o.AllowlistIndex.HasValue)
                        {
                            allowlisted++;
                        }
                    }
                }
                Console.WriteLine(string.Format(c, "Oracle C1: {0} disagreements ({1} allowlisted), crashes {2}; V lines: new {3}, changed {4}, fixed {5}",
                    disagreements, allowlisted, result.OracleCrashes, oracle.New.Count, oracle.Changed.Count, oracle.Fixed.Count));
            }
            var gate = result.Gate;
            Console.WriteLine(string.Format(c, "Gate view: in-scope U {0}, M other than xsparser:* {1}, V {2}; foreign U {3}/M {4}/V {5}; invalid U {6}/M {7}/V {8}; stale invalid-code files {9}, unused scope entries {10}; gate {11}{12}",
                gate.InScopeUnsupported, gate.NonQuirkMismatches, gate.InScopeV, gate.Foreign.U, gate.Foreign.M, gate.Foreign.V,
                gate.Invalid.U, gate.Invalid.M, gate.Invalid.V, gate.StaleInvalidCode.Count, gate.UnusedScopeEntries.Count,
                gate.Verdict, result.GateRun ? " (--gate)" : ""));
            Console.WriteLine("Report: " + md);
            return result.ExitCode;
        }
    }
}
