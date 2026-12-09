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
using System.Text.Json.Nodes;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.SyntaxTree;
using LanguageService.SyntaxTree.Tree;
using XSharp.Syntax.Shared;
using XSharp.Syntax.Bridge;

namespace XSharp.Syntax.Bench.Bridge
{
    /// <summary>
    /// XSharp.Syntax.Bench --bridge-trees &lt;folder|corpus|fixtures&gt; --out &lt;dir&gt; [--files &lt;text&gt;] [--threads &lt;n&gt;] [--runs &lt;n&gt;]
    /// [--affinity &lt;hex mask&gt;] (compiler bridge): per file the ANTLR tree and the bridged tree of the new
    /// parser's Compiler-mode tree, compared unit by unit; counts, difference classes and not-bridged kinds in the output
    /// folder. --files keeps the files whose path contains the text. --runs &gt; 1 repeats the timed part single-threaded and reports
    /// medians. --allowlist &lt;json&gt; / --no-allowlist: the known differences (<see cref="BridgeAllowlist"/>). --gate [--baseline &lt;tsv&gt;]
    /// [--update-baseline]: gate 2 (<see cref="BridgeGate"/>), exit code 1 when it fails. XSharp.Syntax.Bench --bridge-dump &lt;file&gt;
    /// [--dialect D]: prints both trees of one file and the first divergence.
    /// </summary>
    internal static class BridgeTrees
    {
        public static int Execute(string[] args)
        {
            var target = Program.Value(args, "--bridge-trees");
            var outDir = Program.Value(args, "--out");
            if (string.IsNullOrEmpty(target) || string.IsNullOrEmpty(outDir))
            {
                Console.Error.WriteLine("--bridge-trees needs <folder|corpus|fixtures> and --out <dir>");
                return 2;
            }
            var files = target == "corpus" ? LexParityCheck.CorpusList() : target == "fixtures" ? LexParityCheck.FixtureList() : LexParityCheck.FolderList(target);
            var filter = Program.Value(args, "--files");
            if (!string.IsNullOrEmpty(filter))
            {
                files = files.Where(f => f.Path.Replace('\\', '/').IndexOf(filter, StringComparison.OrdinalIgnoreCase) >= 0).ToList();
            }
            int threads = int.Parse(Program.Value(args, "--threads") ?? Environment.ProcessorCount.ToString(CultureInfo.InvariantCulture), CultureInfo.InvariantCulture);
            int runs = int.Parse(Program.Value(args, "--runs") ?? "1", CultureInfo.InvariantCulture);
            long? mask = Program.Value(args, "--affinity") is string m ? long.Parse(m.Replace("0x", ""), NumberStyles.HexNumber, CultureInfo.InvariantCulture) : null;
            using var guard = mask is long mk ? new AffinityGuard(mk, TimeSpan.FromMilliseconds(500)) : null;
            ProcessQos.OptOutCurrentProcess();

            var watch = Stopwatch.StartNew();
            var results = new FileResult[files.Count];
            RunAll(files, results, runs > 1 ? 1 : threads);
            if (runs > 1)
            {
                // timing passes: single thread, medians of the three times per file
                var times = new List<double[]>[files.Count];
                for (int i = 0; i < files.Count; i++)
                {
                    times[i] = new List<double[]>();
                }
                for (int r = 0; r < runs; r++)
                {
                    var pass = new FileResult[files.Count];
                    RunAll(files, pass, 1);
                    for (int i = 0; i < files.Count; i++)
                    {
                        times[i].Add(new[] { pass[i].AntlrMs, pass[i].NewMs, pass[i].BridgeMs, pass[i].MapMs });
                    }
                }
                for (int i = 0; i < files.Count; i++)
                {
                    results[i].AntlrMs = Median(times[i].Select(t => t[0]));
                    results[i].NewMs = Median(times[i].Select(t => t[1]));
                    results[i].BridgeMs = Median(times[i].Select(t => t[2]));
                    results[i].MapMs = Median(times[i].Select(t => t[3]));
                }
            }
            watch.Stop();
            // the known, reasoned differences (bridge-allowlist.json; --allowlist <file> or none with --no-allowlist)
            var allowlistPath = Program.Has(args, "--no-allowlist") ? null : Program.Value(args, "--allowlist")
                ?? Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Bench", "Bridge", "bridge-allowlist.json");
            BridgeAllowlist.Load(allowlistPath).Apply(results,
                p => target == "corpus" || target == "fixtures" ? CorpusFiles.ToRelative(p) : Path.GetRelativePath(target, p).Replace('\\', '/'));
            Directory.CreateDirectory(outDir);
            Report.Write(outDir, target, files, results, watch.Elapsed.TotalSeconds, runs);
            bool gate = Program.Has(args, "--gate");
            bool update = Program.Has(args, "--update-baseline");
            int exitCode = 0;
            if (gate || update)
            {
                if (update && !string.IsNullOrEmpty(filter))
                {
                    Console.Error.WriteLine("--update-baseline needs the whole corpus (no --files)");
                    return 2;
                }
                var (pass, gateLines) = BridgeGate.Check(results,
                    p => target == "corpus" || target == "fixtures" ? CorpusFiles.ToRelative(p) : Path.GetRelativePath(target, p).Replace('\\', '/'),
                    Program.Value(args, "--baseline") ?? BridgeGate.DefaultBaseline(target), update);
                File.WriteAllLines(Path.Combine(outDir, "gate.txt"), gateLines);
                foreach (var line in gateLines)
                {
                    Console.WriteLine(line);
                }
                exitCode = gate && !pass ? 1 : 0;
            }
            // the main metric: Core, VO and Vulcan files; the other dialects apart
            static bool InScope(string d) => d.Equals("Core", StringComparison.OrdinalIgnoreCase) || d.Equals("VO", StringComparison.OrdinalIgnoreCase) ||
                d.Equals("Vulcan", StringComparison.OrdinalIgnoreCase);
            var inScope = results.Where(r => InScope(r.Dialect)).ToArray();
            var foreign = results.Where(r => !InScope(r.Dialect)).ToArray();
            Directory.CreateDirectory(Path.Combine(outDir, "inscope"));
            Console.WriteLine("== in scope (Core, VO, Vulcan)");
            Console.WriteLine(Report.Write(Path.Combine(outDir, "inscope"), target, files, inScope, watch.Elapsed.TotalSeconds, runs));
            if (foreign.Length > 0)
            {
                Directory.CreateDirectory(Path.Combine(outDir, "foreign"));
                var f = Report.Write(Path.Combine(outDir, "foreign"), target, files, foreign, watch.Elapsed.TotalSeconds, runs);
                Console.WriteLine("== foreign dialects: " + f.Split('\n')[0] + " | " + f.Split('\n')[1]);
            }
            return exitCode;
        }

        private static double Median(IEnumerable<double> values)
        {
            var v = values.OrderBy(x => x).ToArray();
            return v.Length == 0 ? 0 : v[v.Length / 2];
        }

        /// <summary>Runs every file on worker threads with a large stack (ANTLR and the bridge recurse on deep expressions).</summary>
        private static void RunAll(IReadOnlyList<LexParityCheck.Input> files, FileResult[] results, int threads)
        {
            int next = -1;
            var workers = new List<Thread>();
            for (int t = 0; t < Math.Max(1, threads); t++)
            {
                var thread = new Thread(() =>
                {
                    int i;
                    while ((i = Interlocked.Increment(ref next)) < files.Count)
                    {
                        results[i] = FileResult.Run(files[i]);
                    }
                }, 256 * 1024 * 1024);
                workers.Add(thread);
                thread.Start();
            }
            foreach (var w in workers)
            {
                w.Join();
            }
        }

        public static int Dump(string[] args)
        {
            var path = Program.Value(args, "--bridge-dump")!;
            var dialect = Program.Value(args, "--dialect") ?? CorpusFiles.DialectFor(Path.GetFullPath(path));
            var input = new LexParityCheck.Input(Path.GetFullPath(path), dialect, Array.Empty<string>());
            int code = 0;
            var thread = new Thread(() => code = DumpCore(input), 256 * 1024 * 1024);
            thread.Start();
            thread.Join();
            return code;
        }

        private static int DumpCore(LexParityCheck.Input input)
        {
            var fe = FrontEnd.Run(File.ReadAllText(input.Path), input.Path, LexParity.OptionsFor(input.Dialect, input.Values, false));
            Console.WriteLine("antlr error " + fe.AntlrError + ", new error " + fe.NewError + (fe.AntlrLL ? " (LL)" : ""));
            Console.WriteLine("== new tree");
            DumpNew(fe.NewTree!.GetRoot(), 0);
            Console.WriteLine("== ANTLR tree");
            DumpAntlr(fe.AntlrTree!, 0);
            var stream = StreamTokens.From(fe.Tokens, out var failure);
            if (stream == null)
            {
                Console.WriteLine("token stream failure: " + failure);
                return 1;
            }
            var bridge = new ContextBridge(stream, fe.Options);
            XSharpParserRuleContext bridged;
            try
            {
                bridged = bridge.BuildSource(fe.GreenRoot);
            }
            catch (TokenMismatchException e)
            {
                Console.WriteLine("token mismatch: " + e.Message);
                return 1;
            }
            Console.WriteLine("== bridged tree");
            DumpAntlr(bridged, 0);
            var result = FileResult.Compare(fe.AntlrTree!, bridged, bridge);
            foreach (var u in result.Units)
            {
                if (u.Result != UnitResult.Identical)
                {
                    Console.WriteLine(u.Result + " " + u.Kind + " line " + u.Line + ": " + u.Key + " | " + u.Path + " | " + u.Detail);
                }
            }
            Console.WriteLine("units " + result.Units.Count + ", identical " + result.Units.Count(u => u.Result == UnitResult.Identical));
            return 0;
        }

        private static void DumpNew(LanguageService.CodeAnalysis.SyntaxNode node, int depth)
        {
            var sb = new StringBuilder(new string(' ', depth * 2)).Append(((XsSyntaxKind)node.RawKind).ToString());
            Console.WriteLine(sb.ToString());
            foreach (var child in node.ChildNodesAndTokens())
            {
                if (child.IsNode)
                {
                    DumpNew(child.AsNode()!, depth + 1);
                }
                else
                {
                    var t = child.AsToken();
                    Console.WriteLine(new string(' ', (depth + 1) * 2) + (XsSyntaxKind)t.RawKind + " '" + t.Text.Replace("\r", "\\r").Replace("\n", "\\n") + "'" + (t.IsMissing ? " (missing)" : ""));
                }
            }
        }

        private static void DumpAntlr(IParseTree node, int depth)
        {
            var indent = new string(' ', depth * 2);
            if (node is ITerminalNode t)
            {
                Console.WriteLine(indent + "'" + t.Symbol.Text.Replace("\r", "\\r").Replace("\n", "\\n") + "' #" + t.Symbol.Type);
                return;
            }
            var c = (ParserRuleContext)node;
            Console.WriteLine(indent + TreeCompare.RuleName(c) + "  [" + c.Start?.Text + " .. " + c.Stop?.Text + "]");
            for (int i = 0; i < c.ChildCount; i++)
            {
                DumpAntlr(c.GetChild(i), depth + 1);
            }
        }
    }

    internal enum FileStatus
    {
        Compared,
        SyntaxError,
        /// <summary>The tree's tokens differ from the stream's (<see cref="TokenMismatchException"/>; the name and the report keys are those of the former token map).</summary>
        TokenMapFailure,
        PreprocessorFailure,
        Crash,
    }

    internal enum UnitResult
    {
        Identical,
        Different,
        NotBridged,
        /// <summary>Different, but a known difference with its reason (<see cref="BridgeAllowlist"/>).</summary>
        Allowlisted,
    }

    internal sealed class UnitRecord
    {
        public string Kind = "";
        public UnitResult Result;
        public string Key = "";
        public string Path = "";
        public string Detail = "";
        public int Line;
    }

    internal sealed class FileResult
    {
        public string File = "";
        public string Dialect = "";
        public FileStatus Status;
        public string Message = "";
        public List<UnitRecord> Units = new List<UnitRecord>();
        public bool? StringTreeEqual;
        /// <summary>BridgeMs includes MapMs (the stream's default-channel tokens); the rest is building the contexts over the green tree.</summary>
        public double AntlrMs, NewMs, MapMs, BridgeMs, CompareMs;
        public int Tokens;

        public static FileResult Run(LexParityCheck.Input input)
        {
            var result = new FileResult { File = input.Path, Dialect = input.Dialect };
            try
            {
                var options = LexParity.OptionsFor(input.Dialect, input.Values, false);
                FrontEnd fe;
                try
                {
                    fe = FrontEnd.Run(System.IO.File.ReadAllText(input.Path), input.Path, options);
                }
                catch (Exception e) when (e.StackTrace?.Contains("XSharpPreprocessor") == true)
                {
                    // the compiler's preprocessor throws (a bare #line): the compiler does not get this far either
                    result.Status = FileStatus.PreprocessorFailure;
                    result.Message = e.GetType().Name + ": " + e.Message;
                    return result;
                }
                result.AntlrMs = fe.AntlrMs;
                result.NewMs = fe.NewMs;
                if (fe.AntlrError || fe.NewError || fe.AntlrTree == null)
                {
                    result.Status = FileStatus.SyntaxError;
                    result.Message = "antlr " + (fe.AntlrError ? "error" : "ok") + ", new " + (fe.NewError ? "error" : "ok");
                    return result;
                }
                var root = fe.GreenRoot;
                var watch = Stopwatch.StartNew();
                var stream = StreamTokens.From(fe.Tokens, out var failure);
                if (stream == null)
                {
                    result.Status = FileStatus.TokenMapFailure;
                    result.Message = failure ?? "";
                    return result;
                }
                result.Tokens = stream.Tokens.Count;
                result.MapMs = watch.Elapsed.TotalMilliseconds;
                var bridge = new ContextBridge(stream, options);
                XSharpParserRuleContext bridged;
                try
                {
                    bridged = bridge.BuildSource(root);
                }
                catch (TokenMismatchException e)
                {
                    // the tree's tokens and the stream's differ: the file is not bridged (formerly the token map's failure)
                    result.Status = FileStatus.TokenMapFailure;
                    result.Message = e.Message;
                    return result;
                }
                catch (NotBridgedException e)
                {
                    // the start rule itself (FoxPro foxsource): every unit of the file is not bridged
                    result.Units = AllNotBridged(fe.AntlrTree, e);
                    result.Status = FileStatus.Compared;
                    return result;
                }
                result.BridgeMs = watch.Elapsed.TotalMilliseconds;
                watch.Restart();
                var compared = Compare(fe.AntlrTree, bridged, bridge);
                result.Units = compared.Units;
                if (bridge.NotBridged.Count == 0)
                {
                    result.StringTreeEqual = Trees.ToStringTree(fe.AntlrTree, XSharpParser.ruleNames) == Trees.ToStringTree(bridged, XSharpParser.ruleNames);
                }
                result.CompareMs = watch.Elapsed.TotalMilliseconds;
                result.Status = FileStatus.Compared;
            }
            catch (Exception e)
            {
                result.Status = FileStatus.Crash;
                result.Message = e.GetType().Name + ": " + e.Message + " " + e.StackTrace?.Split('\n').FirstOrDefault()?.Trim();
            }
            return result;
        }

        /// <summary>
        /// Range-matches the units of both trees and compares each ANTLR unit with its bridged counterpart; an ANTLR unit
        /// without one is not bridged when a not-bridged marker covers it, otherwise a unit-boundary difference.
        /// </summary>
        public static FileResult Compare(ParserRuleContext antlr, ParserRuleContext bridged, ContextBridge bridge)
        {
            var result = new FileResult();
            var antlrUnits = new List<ParserRuleContext>();
            var bridgedUnits = new List<ParserRuleContext>();
            CollectUnits(antlr, antlrUnits);
            CollectUnits(bridged, bridgedUnits);
            var byRange = new Dictionary<(IToken?, IToken?), ParserRuleContext>();
            foreach (var u in bridgedUnits)
            {
                byRange[(u.Start, u.Stop)] = u;
            }
            var markers = bridgedUnits.Where(u => u is INotBridgedUnit).ToList();
            // the whole source rule as a unit of its own (the skeleton: entities as boundaries, EOF)
            AddUnit(result, "source", antlr, bridged);
            foreach (var a in antlrUnits)
            {
                var kind = UnitKind(a);
                if (byRange.TryGetValue((a.Start, a.Stop), out var b))
                {
                    if (b is INotBridgedUnit nb)
                    {
                        result.Units.Add(new UnitRecord { Kind = kind, Result = UnitResult.NotBridged, Key = GapKey(nb.Kind, nb.Reason), Detail = nb.Reason, Line = a.Start?.Line ?? 0 });
                        continue;
                    }
                    AddUnit(result, kind, a, b);
                    continue;
                }
                var cover = markers.FirstOrDefault(mk => Covers(mk, a));
                if (cover != null)
                {
                    var nb = (INotBridgedUnit)cover;
                    result.Units.Add(new UnitRecord { Kind = kind, Result = UnitResult.NotBridged, Key = GapKey(nb.Kind, nb.Reason), Detail = nb.Reason, Line = a.Start?.Line ?? 0 });
                }
                else
                {
                    result.Units.Add(new UnitRecord { Kind = kind, Result = UnitResult.Different, Key = "unit-boundary:" + kind, Line = a.Start?.Line ?? 0, Detail = "no bridged unit with the same range" });
                }
            }
            return result;
        }

        private static List<UnitRecord> AllNotBridged(ParserRuleContext antlr, NotBridgedException e)
        {
            var units = new List<ParserRuleContext>();
            CollectUnits(antlr, units);
            var result = new List<UnitRecord> { new UnitRecord { Kind = "source", Result = UnitResult.NotBridged, Key = GapKey(e.Kind, e.Reason), Detail = e.Reason } };
            foreach (var u in units)
            {
                result.Add(new UnitRecord { Kind = UnitKind(u), Result = UnitResult.NotBridged, Key = GapKey(e.Kind, e.Reason), Detail = e.Reason, Line = u.Start?.Line ?? 0 });
            }
            return result;
        }

        /// <summary>The not-bridged class: the kind, with the reason when it names a construct (no positions or token texts).</summary>
        private static string GapKey(string kind, string reason)
            => reason.Any(char.IsDigit) || reason.Contains('\'') ? kind : kind + " (" + reason + ")";

        private static void AddUnit(FileResult result, string kind, ParserRuleContext a, ParserRuleContext b)
        {
            var d = TreeCompare.CompareUnit(a, b);
            result.Units.Add(d == null
                ? new UnitRecord { Kind = kind, Result = UnitResult.Identical, Line = a.Start?.Line ?? 0 }
                : new UnitRecord { Kind = kind, Result = UnitResult.Different, Key = d.Key, Path = d.Path, Detail = d.Detail, Line = d.Line });
        }

        private static bool Covers(ParserRuleContext marker, ParserRuleContext unit)
            => marker.Start != null && unit.Start != null && marker.Stop != null && unit.Stop != null &&
               marker.Start.TokenIndex <= unit.Start.TokenIndex && unit.Stop.TokenIndex <= marker.Stop.TokenIndex;

        private static void CollectUnits(IParseTree node, List<ParserRuleContext> units)
        {
            var stack = new Stack<IParseTree>();
            stack.Push(node);
            while (stack.Count > 0)
            {
                var n = stack.Pop();
                if (n is ParserRuleContext c)
                {
                    if (TreeCompare.IsUnit(c))
                    {
                        units.Add(c);
                    }
                    for (int i = c.ChildCount - 1; i >= 0; i--)
                    {
                        stack.Push(c.GetChild(i));
                    }
                }
            }
        }

        /// <summary>The unit kind: the rule of an entity's child, the alternative of a class member.</summary>
        public static string UnitKind(ParserRuleContext unit)
        {
            if (unit is XSharpParser.EntityContext && unit.ChildCount > 0)
            {
                return TreeCompare.RuleName(unit.GetChild(0));
            }
            return TreeCompare.RuleName(unit);
        }
    }
}
