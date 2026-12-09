//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Antlr4.Runtime;
using Antlr4.Runtime.Tree;

namespace XSharp.Syntax.Bridge
{
    /// <summary>The first point where a bridged unit differs from ANTLR's.</summary>
    internal sealed class Divergence
    {
        public string What = "";        // class, children, token, terminal-kind, start, stop, parent, field
        public string AntlrRule = "";
        public string BridgedRule = "";
        public string Detail = "";
        public string Path = "";        // rule chain from the unit to the divergence (ANTLR side)
        public int Line;                // line of the first token of the ANTLR node

        /// <summary>The automatic difference class: what differs and the rules involved.</summary>
        public string Key => What + ":" + AntlrRule + (BridgedRule.Length > 0 && BridgedRule != AntlrRule ? "/" + BridgedRule : "") +
            (What == "field" ? "." + Detail.Split(' ')[0] : "");
    }

    /// <summary>
    /// Structural equality of an ANTLR subtree and a bridged one: the same context class (the labeled-alternative subclass),
    /// the same children in the same order, terminals over the same token object and of the same node type, the same Start and Stop
    /// tokens, parents that correspond, and the labeled fields of the generated context classes (tokens, contexts, lists) pointing to
    /// corresponding nodes. Children that are units (<see cref="IsUnit"/>) are compared as boundaries only (class family, Start, Stop);
    /// they are compared on their own. Iterative: deep expressions do not recurse.
    /// </summary>
    internal static class TreeCompare
    {
        private static readonly ConcurrentDictionary<Type, FieldInfo[]> s_fields = new ConcurrentDictionary<Type, FieldInfo[]>();

        /// <summary>A unit of the comparison: an entity of the file or a member of a type.</summary>
        public static bool IsUnit(IParseTree node) => node is XSharpParser.EntityContext || node is XSharpParser.ClassmemberContext ||
            node is XSharpParser.FoxclassmemberContext || node is XSharpParser.XppclassMemberContext;

        public static string RuleName(IParseTree node) => node switch
        {
            INotBridgedUnit nb => "notBridged(" + nb.Kind + ")",
            ParserRuleContext ctx => ctx.GetType().Name.Replace("Context", ""),
            ITerminalNode t => "'" + t.Symbol.Text + "'",
            _ => node.GetType().Name,
        };

        /// <summary>Compares unit <paramref name="a"/> (ANTLR) with <paramref name="b"/> (bridged); null when equal.</summary>
        public static Divergence? CompareUnit(ParserRuleContext a, ParserRuleContext b)
        {
            var map = new Dictionary<IParseTree, IParseTree>(ReferenceComparer.Instance);
            var stack = new Stack<(IParseTree A, IParseTree B, int Depth)>();
            var path = new List<string>();
            stack.Push((a, b, 0));
            while (stack.Count > 0)
            {
                var (x, y, depth) = stack.Pop();
                while (path.Count > depth)
                {
                    path.RemoveAt(path.Count - 1);
                }
                path.Add(RuleName(x));
                map[x] = y;
                bool boundary = depth > 0 && IsUnit(x);
                var d = CompareNode(x, y, boundary);
                if (d != null)
                {
                    d.Path = string.Join(">", path);
                    return d;
                }
                if (depth > 0 && x.Parent != null && (!map.TryGetValue(x.Parent, out var expected) || !ReferenceEquals(expected, y.Parent)))
                {
                    return Make("parent", x, y, "parent does not correspond", path);
                }
                if (boundary || x is ITerminalNode)
                {
                    continue;
                }
                for (int i = x.ChildCount - 1; i >= 0; i--)
                {
                    stack.Push((x.GetChild(i), y.GetChild(i), depth + 1));
                }
            }
            // fields, once the structure is known to correspond
            foreach (var pair in map)
            {
                if (pair.Key is ParserRuleContext ca && pair.Value is ParserRuleContext cb && (ReferenceEquals(ca, a) || !IsUnit(ca)))
                {
                    var d = CompareFields(ca, cb, map);
                    if (d != null)
                    {
                        return d;
                    }
                }
            }
            return null;
        }

        private static Divergence? CompareNode(IParseTree x, IParseTree y, bool boundary)
        {
            if (x is ITerminalNode tx)
            {
                if (y is not ITerminalNode ty)
                {
                    return Make("token", x, y, "ANTLR terminal '" + tx.Symbol.Text + "', bridged " + RuleName(y));
                }
                if (!ReferenceEquals(tx.Symbol, ty.Symbol))
                {
                    return Make("token", x, y, "'" + tx.Symbol.Text + "' vs '" + ty.Symbol.Text + "'");
                }
                if (x.GetType() != y.GetType())
                {
                    return Make("terminal-kind", x, y, x.GetType().Name + " vs " + y.GetType().Name);
                }
                return null;
            }
            var cx = (ParserRuleContext)x;
            if (y is not ParserRuleContext cy)
            {
                return Make("class", x, y, "bridged is a terminal");
            }
            if (boundary)
            {
                // a child unit: compared on its own; here only that it is a unit at the same place
                if (!IsUnit(cy) || (cx is XSharpParser.EntityContext) != (cy is XSharpParser.EntityContext))
                {
                    return Make("class", x, y, "unit boundary");
                }
                if (cy is INotBridgedUnit)
                {
                    return null;
                }
            }
            else if (cx.GetType() != cy.GetType())
            {
                return Make("class", x, y, cx.GetType().Name + " vs " + cy.GetType().Name);
            }
            if (!ReferenceEquals(cx.Start, cy.Start))
            {
                return Make("start", x, y, Text(cx.Start) + " vs " + Text(cy.Start));
            }
            if (!ReferenceEquals(cx.Stop, cy.Stop))
            {
                return Make("stop", x, y, Text(cx.Stop) + " vs " + Text(cy.Stop));
            }
            if (!boundary && cx.ChildCount != cy.ChildCount)
            {
                return Make("children", x, y, cx.ChildCount + " vs " + cy.ChildCount + ": " + Children(cx) + " | " + Children(cy));
            }
            return null;
        }

        private static Divergence? CompareFields(ParserRuleContext a, ParserRuleContext b, Dictionary<IParseTree, IParseTree> map)
        {
            foreach (var field in FieldsOf(a.GetType()))
            {
                var va = field.GetValue(a);
                var vb = field.GetValue(b);
                if (va is IList la)
                {
                    var lb = vb as IList;
                    if (lb == null || la.Count != lb.Count)
                    {
                        return Make("field", a, b, field.Name + " count " + la.Count + " vs " + (lb?.Count.ToString() ?? "null"));
                    }
                    for (int i = 0; i < la.Count; i++)
                    {
                        if (!Corresponds(la[i], lb[i], map))
                        {
                            return Make("field", a, b, field.Name + "[" + i + "]");
                        }
                    }
                }
                else if (!Corresponds(va, vb, map))
                {
                    return Make("field", a, b, field.Name + " " + Describe(va) + " vs " + Describe(vb));
                }
            }
            return null;
        }

        private static bool Corresponds(object? va, object? vb, Dictionary<IParseTree, IParseTree> map)
        {
            if (va == null || vb == null)
            {
                return va == null && vb == null;
            }
            if (va is IToken)
            {
                return ReferenceEquals(va, vb);
            }
            if (va is IParseTree pa)
            {
                // a field may point outside the compared unit only to a child unit, which the map holds as a boundary
                return map.TryGetValue(pa, out var expected) && ReferenceEquals(expected, vb);
            }
            return Equals(va, vb);
        }

        /// <summary>The labeled fields of a generated context class: tokens, contexts and lists of them.</summary>
        private static FieldInfo[] FieldsOf(Type type) => s_fields.GetOrAdd(type, t => t
            .GetFields(BindingFlags.Public | BindingFlags.Instance)
            .Where(f => f.DeclaringType?.DeclaringType == typeof(XSharpParser) &&
                        (typeof(IToken).IsAssignableFrom(f.FieldType) || typeof(IParseTree).IsAssignableFrom(f.FieldType) ||
                         (f.FieldType.IsGenericType && typeof(IList).IsAssignableFrom(f.FieldType)) ||
                         (f.FieldType.IsGenericType && f.FieldType.GetGenericTypeDefinition() == typeof(IList<>))))
            .OrderBy(f => f.Name, StringComparer.Ordinal)
            .ToArray());

        private static string Describe(object? v) => v switch
        {
            null => "null",
            IToken t => Text(t),
            IParseTree p => RuleName(p),
            _ => v.ToString() ?? "",
        };

        private static string Text(IToken? t) => t == null ? "null" : "'" + t.Text + "'@" + t.Line;

        private static string Children(ParserRuleContext c)
        {
            var parts = new List<string>();
            for (int i = 0; i < c.ChildCount && i < 8; i++)
            {
                parts.Add(RuleName(c.GetChild(i)));
            }
            return string.Join(" ", parts) + (c.ChildCount > 8 ? " ..." : "");
        }

        private static Divergence Make(string what, IParseTree x, IParseTree y, string detail, List<string>? path = null)
        {
            var first = x is ITerminalNode t ? t.Symbol : (x as ParserRuleContext)?.Start;
            return new Divergence
            {
                What = what,
                AntlrRule = RuleName(x),
                BridgedRule = RuleName(y),
                Detail = detail,
                Path = path == null ? "" : string.Join(">", path),
                Line = first?.Line ?? 0,
            };
        }
    }

    /// <summary>Marks a unit the bridge could not build: an entity or member with the node kind that stopped it.</summary>
    internal interface INotBridgedUnit
    {
        string Kind { get; }
        string Reason { get; }
    }

    internal sealed class NotBridgedEntity : XSharpParser.EntityContext, INotBridgedUnit
    {
        public NotBridgedEntity(Antlr4.Runtime.ParserRuleContext parent, string kind, string reason) : base(parent, -1)
        {
            Kind = kind;
            Reason = reason;
        }

        public string Kind { get; }
        public string Reason { get; }
    }

    internal sealed class NotBridgedFoxMember : XSharpParser.FoxclassmemberContext, INotBridgedUnit
    {
        public NotBridgedFoxMember(Antlr4.Runtime.ParserRuleContext parent, string kind, string reason) : base(parent, -1)
        {
            Kind = kind;
            Reason = reason;
        }

        public string Kind { get; }
        public string Reason { get; }
    }

    internal sealed class NotBridgedXppMember : XSharpParser.XppclassMemberContext, INotBridgedUnit
    {
        public NotBridgedXppMember(Antlr4.Runtime.ParserRuleContext parent, string kind, string reason) : base(parent, -1)
        {
            Kind = kind;
            Reason = reason;
        }

        public string Kind { get; }
        public string Reason { get; }
    }

    internal sealed class NotBridgedMember : XSharpParser.ClassmemberContext, INotBridgedUnit
    {
        public NotBridgedMember(Antlr4.Runtime.ParserRuleContext parent, string kind, string reason) : base(parent, -1)
        {
            Kind = kind;
            Reason = reason;
        }

        public string Kind { get; }
        public string Reason { get; }
    }

    /// <summary>Reference equality for the node map of <see cref="TreeCompare"/> (netstandard2.0 has no ReferenceEqualityComparer).</summary>
    internal sealed class ReferenceComparer : IEqualityComparer<IParseTree>
    {
        public static readonly ReferenceComparer Instance = new ReferenceComparer();

        public bool Equals(IParseTree? x, IParseTree? y) => ReferenceEquals(x, y);

        public int GetHashCode(IParseTree obj) => System.Runtime.CompilerServices.RuntimeHelpers.GetHashCode(obj);
    }
}
