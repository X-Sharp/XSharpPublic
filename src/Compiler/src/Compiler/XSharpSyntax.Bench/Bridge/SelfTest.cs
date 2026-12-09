//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using LanguageService.SyntaxTree.Tree;
using XSharp.Syntax.Shared;
using XSharp.Syntax.Bridge;

namespace XSharp.Syntax.Bench.Bridge
{
    /// <summary>
    /// XSharp.Syntax.Bench --bridge-selftest [--files &lt;text&gt;]: the comparison must find what it claims to check. Per
    /// file, ANTLR's tree compared with itself must be identical; then, on every identical bridged unit, four mutations of the bridged
    /// tree (a labeled field set to null, Stop moved, the last child removed, a terminal over another token) must each be found.
    /// Every mutation is reverted before the next. Prints the counts; exit code 0 when every mutation was found.
    /// </summary>
    internal static class SelfTest
    {
        public static int Execute(string[] args)
        {
            var files = LexParityCheck.CorpusList();
            var filter = Program.Value(args, "--files");
            if (!string.IsNullOrEmpty(filter))
            {
                files = files.Where(f => f.Path.Replace('\\', '/').IndexOf(filter, StringComparison.OrdinalIgnoreCase) >= 0).ToList();
            }
            var counts = new Dictionary<string, (int Tried, int Found)>();
            int selfDifferent = 0, filesRun = 0;
            var thread = new Thread(() =>
            {
                foreach (var input in files)
                {
                    var fe = FrontEnd.Run(System.IO.File.ReadAllText(input.Path), input.Path, LexParity.OptionsFor(input.Dialect, input.Values, false));
                    if (fe.AntlrError || fe.NewError || fe.AntlrTree == null)
                    {
                        continue;
                    }
                    var stream = StreamTokens.From(fe.Tokens, out _);
                    if (stream == null)
                    {
                        continue;
                    }
                    filesRun++;
                    if (TreeCompare.CompareUnit(fe.AntlrTree, fe.AntlrTree) != null)
                    {
                        selfDifferent++;
                    }
                    var bridge = new ContextBridge(stream, fe.Options);
                    var bridged = bridge.BuildSource(fe.GreenRoot);
                    var antlrUnits = new List<ParserRuleContext>();
                    var bridgedUnits = new List<ParserRuleContext>();
                    Collect(fe.AntlrTree, antlrUnits);
                    Collect(bridged, bridgedUnits);
                    var byRange = bridgedUnits.Where(u => u is not INotBridgedUnit).GroupBy(u => (u.Start, u.Stop)).ToDictionary(g => g.Key, g => g.First());
                    foreach (var a in antlrUnits)
                    {
                        if (!byRange.TryGetValue((a.Start, a.Stop), out var b) || TreeCompare.CompareUnit(a, b) != null)
                        {
                            continue;
                        }
                        Mutate(counts, "field-null", a, b, MutateField);
                        Mutate(counts, "stop", a, b, MutateStop);
                        Mutate(counts, "child-removed", a, b, MutateChild);
                        Mutate(counts, "token", a, b, MutateToken);
                    }
                }
            }, 256 * 1024 * 1024);
            thread.Start();
            thread.Join();
            Console.WriteLine("files " + filesRun + ", ANTLR tree against itself different: " + selfDifferent);
            bool ok = selfDifferent == 0;
            foreach (var c in counts.OrderBy(c => c.Key))
            {
                Console.WriteLine("  " + c.Key + ": tried " + c.Value.Tried + ", found " + c.Value.Found);
                ok &= c.Value.Tried == c.Value.Found;
            }
            return ok ? 0 : 1;
        }

        private static void Collect(IParseTree node, List<ParserRuleContext> units)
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

        /// <summary>Applies a mutation (null when it does not apply), compares, reverts.</summary>
        private static void Mutate(Dictionary<string, (int Tried, int Found)> counts, string name, ParserRuleContext a, ParserRuleContext b,
            Func<ParserRuleContext, Action?> mutation)
        {
            var revert = mutation(b);
            if (revert == null)
            {
                return;
            }
            bool found = TreeCompare.CompareUnit(a, b) != null;
            revert();
            counts.TryGetValue(name, out var c);
            counts[name] = (c.Tried + 1, c.Found + (found ? 1 : 0));
        }

        /// <summary>The deepest non-unit context of the unit that has the property, depth-first from the right.</summary>
        private static ParserRuleContext? Find(ParserRuleContext unit, Func<ParserRuleContext, bool> property)
        {
            ParserRuleContext? found = null;
            var stack = new Stack<ParserRuleContext>();
            stack.Push(unit);
            while (stack.Count > 0)
            {
                var c = stack.Pop();
                if (property(c))
                {
                    found = c;
                }
                for (int i = 0; i < c.ChildCount; i++)
                {
                    if (c.GetChild(i) is ParserRuleContext child && !TreeCompare.IsUnit(child))
                    {
                        stack.Push(child);
                    }
                }
            }
            return found;
        }

        private static FieldInfo? LabeledField(ParserRuleContext c) => c.GetType().GetFields(BindingFlags.Public | BindingFlags.Instance)
            .FirstOrDefault(f => f.DeclaringType?.DeclaringType == typeof(XSharpParser) && !f.FieldType.IsGenericType &&
                                 (typeof(IToken).IsAssignableFrom(f.FieldType) || typeof(IParseTree).IsAssignableFrom(f.FieldType)) && f.GetValue(c) != null);

        private static Action? MutateField(ParserRuleContext unit)
        {
            var c = Find(unit, x => LabeledField(x) != null);
            if (c == null)
            {
                return null;
            }
            var f = LabeledField(c)!;
            var old = f.GetValue(c);
            f.SetValue(c, null);
            return () => f.SetValue(c, old);
        }

        private static Action? MutateStop(ParserRuleContext unit)
        {
            var c = Find(unit, x => x.start != null && x.stop != null && !ReferenceEquals(x.start, x.stop));
            if (c == null)
            {
                return null;
            }
            var old = c.stop;
            c.stop = c.start;
            return () => c.stop = old;
        }

        private static Action? MutateChild(ParserRuleContext unit)
        {
            var c = Find(unit, x => x.ChildCount > 1);
            if (c == null)
            {
                return null;
            }
            var last = c.GetChild(c.ChildCount - 1);
            c.RemoveLastChild();
            return () =>
            {
                if (last is RuleContext r)
                {
                    c.AddChild(r);
                }
                else
                {
                    c.AddChild((ITerminalNode)last);
                }
            };
        }

        private static Action? MutateToken(ParserRuleContext unit)
        {
            var c = Find(unit, x => x.ChildCount > 1 && x.GetChild(0) is TerminalNodeImpl && x.GetChild(x.ChildCount - 1) is TerminalNodeImpl);
            if (c == null)
            {
                return null;
            }
            var t = (TerminalNodeImpl)c.GetChild(0);
            var other = ((TerminalNodeImpl)c.GetChild(c.ChildCount - 1)).Symbol;
            if (ReferenceEquals(t.Symbol, other))
            {
                return null;
            }
            var old = t.symbol;
            t.symbol = other;
            return () => t.symbol = old;
        }
    }
}
