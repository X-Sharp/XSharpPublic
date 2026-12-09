//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.Linq;
using System.Threading;
using LanguageService.CodeAnalysis;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Shared;
using XSharp.Syntax.Bridge;

namespace XSharp.Syntax.Bench.Bridge
{
    /// <summary>
    /// XSharp.Syntax.Bench --bridge-cost &lt;folder|corpus&gt; [--files &lt;text&gt;] [--runs &lt;n&gt;] [--affinity &lt;mask&gt;]: where the
    /// bridge's time goes, single thread, warm (one warm-up pass, medians of the passes), per corpus sums of: the new parse
    /// (ParseTokens, the IDE's entry: red root and text included), the green parse the compiler runs (ParseTokensGreen), the
    /// stream's default-channel tokens, the bridge over the green tree (those tokens included), the clone floor,
    /// and ANTLR's parse for scale.
    /// </summary>
    internal static class CostSplit
    {
        public static int Execute(string[] args)
        {
            var target = Program.Value(args, "--bridge-cost")!;
            var files = target == "corpus" ? LexParityCheck.CorpusList() : LexParityCheck.FolderList(target);
            var filter = Program.Value(args, "--files");
            if (!string.IsNullOrEmpty(filter))
            {
                files = files.Where(f => f.Path.Replace('\\', '/').IndexOf(filter, StringComparison.OrdinalIgnoreCase) >= 0).ToList();
            }
            files = files.Where(f => f.Dialect.Equals("Core", StringComparison.OrdinalIgnoreCase) || f.Dialect.Equals("VO", StringComparison.OrdinalIgnoreCase) ||
                                     f.Dialect.Equals("Vulcan", StringComparison.OrdinalIgnoreCase)).ToList();
            int runs = int.Parse(Program.Value(args, "--runs") ?? "3", CultureInfo.InvariantCulture);
            long? mask = Program.Value(args, "--affinity") is string m ? long.Parse(m.Replace("0x", ""), NumberStyles.HexNumber, CultureInfo.InvariantCulture) : null;
            using var guard = mask is long mk ? new AffinityGuard(mk, TimeSpan.FromMilliseconds(500)) : null;
            ProcessQos.OptOutCurrentProcess();
            var passes = new List<double[]>();
            var thread = new Thread(() =>
            {
                for (int r = 0; r <= runs; r++)
                {
                    var sums = new double[10];  // antlr, new, green parse, stream tokens, bridge, clone floor; MB: green parse, bridge, clone
                    foreach (var input in files)
                    {
                        FrontEnd fe;
                        try
                        {
                            fe = FrontEnd.Run(System.IO.File.ReadAllText(input.Path), input.Path, LexParity.OptionsFor(input.Dialect, input.Values, false));
                        }
                        catch (Exception)
                        {
                            continue;
                        }
                        if (fe.AntlrError || fe.NewError)
                        {
                            continue;
                        }
                        sums[0] += fe.AntlrMs;
                        sums[1] += fe.NewMs;
                        // the compiler's path: the green parse, then the bridge over the green tree
                        long b0 = GC.GetAllocatedBytesForCurrentThread();
                        var watch = Stopwatch.StartNew();
                        var green = XsSyntaxTree.ParseTokensGreen(fe.Tokens, fe.Options, XSharp.Syntax.XsParseMode.Compiler, null, out _);
                        sums[2] += watch.Elapsed.TotalMilliseconds;
                        long b1 = GC.GetAllocatedBytesForCurrentThread();
                        sums[6] += (b1 - b0) / 1048576.0;
                        watch.Restart();
                        var stream = StreamTokens.From(fe.Tokens, out _);
                        sums[3] += watch.Elapsed.TotalMilliseconds;
                        if (stream == null)
                        {
                            continue;
                        }
                        try
                        {
                            new ContextBridge(stream, fe.Options).BuildSource(green);
                        }
                        catch (Exception e) when (e is NotBridgedException || e is TokenMismatchException)
                        {
                        }
                        sums[4] += watch.Elapsed.TotalMilliseconds;
                        sums[7] += (GC.GetAllocatedBytesForCurrentThread() - b1) / 1048576.0;
                        if (fe.AntlrTree != null)
                        {
                            long c0 = GC.GetAllocatedBytesForCurrentThread();
                            watch.Restart();
                            Clone(fe.AntlrTree, null);
                            sums[5] += watch.Elapsed.TotalMilliseconds;
                            sums[8] += (GC.GetAllocatedBytesForCurrentThread() - c0) / 1048576.0;
                        }
                    }
                    if (r > 0)
                    {
                        passes.Add(sums);
                    }
                }
            }, 256 * 1024 * 1024);
            thread.Start();
            thread.Join();
            string Med(int i) => passes.Select(p => p[i]).OrderBy(v => v).ElementAt(passes.Count / 2).ToString("F0", CultureInfo.InvariantCulture);
            Console.WriteLine("files " + files.Count + ", passes " + passes.Count + " (ms, medians of corpus sums)");
            Console.WriteLine("antlr " + Med(0) + ", new parse " + Med(1) + ", green parse " + Med(2) + ", stream tokens " + Med(3) + ", bridge (green) incl. stream tokens " + Med(4) + ", clone floor " + Med(5));
            Console.WriteLine("clone, all passes: contexts " + s_contexts + ", terminals " + s_terminals + ", label lists " + s_labelLists);
            Console.WriteLine("allocated MB: green parse " + Med(6) + ", bridge (green) " + Med(7) + ", clone floor " + Med(8));
            return 0;
        }

        private static long s_contexts, s_terminals, s_labelLists;
        private static readonly System.Collections.Concurrent.ConcurrentDictionary<Type, int> s_listFields = new System.Collections.Concurrent.ConcurrentDictionary<Type, int>();
        private static readonly System.Collections.Concurrent.ConcurrentDictionary<Type, Func<ParserRuleContext?, ParserRuleContext>> s_factories =
            new System.Collections.Concurrent.ConcurrentDictionary<Type, Func<ParserRuleContext?, ParserRuleContext>>();

        /// <summary>
        /// The floor of any bridge: the same context objects as ANTLR's tree (type by type, with the generated constructors, so the
        /// generated list fields are allocated too), children, terminals, Start/Stop; no logic, no fields.
        /// </summary>
        private static ParserRuleContext Clone(ParserRuleContext node, ParserRuleContext? parent)
        {
            var factory = s_factories.GetOrAdd(node.GetType(), BuildFactory);
            s_contexts++;
            s_labelLists += s_listFields.GetOrAdd(node.GetType(), t => t.GetFields().Count(f => f.FieldType.IsGenericType && f.FieldType.GetGenericTypeDefinition() == typeof(IList<>)));
            var copy = factory(parent);
            parent?.AddChild(copy);
            copy.start = node.start;
            for (int i = 0; i < node.ChildCount; i++)
            {
                var child = node.GetChild(i);
                if (child is ParserRuleContext c)
                {
                    Clone(c, copy);
                }
                else
                {
                    copy.AddChild(((LanguageService.SyntaxTree.Tree.ITerminalNode)child).Symbol);
                    s_terminals++;
                }
            }
            copy.stop = node.stop;
            return copy;
        }

        private static Func<ParserRuleContext?, ParserRuleContext> BuildFactory(Type type)
        {
            var parent = System.Linq.Expressions.Expression.Parameter(typeof(ParserRuleContext), "parent");
            var direct = type.GetConstructor(new[] { typeof(ParserRuleContext), typeof(int) });
            System.Linq.Expressions.Expression body;
            if (direct != null)
            {
                body = System.Linq.Expressions.Expression.New(direct, parent, System.Linq.Expressions.Expression.Constant(-1));
            }
            else
            {
                var baseType = type.BaseType!;
                var baseCtor = baseType.GetConstructor(new[] { typeof(ParserRuleContext), typeof(int) })!;
                body = System.Linq.Expressions.Expression.New(type.GetConstructor(new[] { baseType })!,
                    System.Linq.Expressions.Expression.New(baseCtor, parent, System.Linq.Expressions.Expression.Constant(-1)));
            }
            return System.Linq.Expressions.Expression.Lambda<Func<ParserRuleContext?, ParserRuleContext>>(
                System.Linq.Expressions.Expression.Convert(body, typeof(ParserRuleContext)), parent).Compile();
        }
    }
}
