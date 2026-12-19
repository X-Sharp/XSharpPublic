//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Linq;
using Antlr4.Runtime;
using Antlr4.Runtime.Tree;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// The facts check of the <c>xs-facts</c> parser mode: for every side object (<see cref="XsNode"/>) of a file, each parameterless fact
    /// that the new tree answers is compared with the answer of the side object's context. The compiler uses the tree answer; the check
    /// asks the context itself (<see cref="XsNode.Context"/>), so it compares the two answers and not the used answer with itself.
    /// </summary>
    internal static class XsFactsCheck
    {
        /// <summary>The names of the facts the check compares.</summary>
        public static IEnumerable<string> FactNames => XsNode.FactTable.Select(f => f.Name);

        /// <summary>The side objects of the contexts of a bridged tree, in tree order.</summary>
        public static IEnumerable<XsNode> SideObjects(IParseTree? tree)
        {
            if (tree == null)
            {
                yield break;
            }
            var stack = new Stack<IParseTree>();
            stack.Push(tree);
            while (stack.Count > 0)
            {
                var current = stack.Pop();
                if (current is XSharpParserRuleContext { XsNode: { } xsnode })
                {
                    yield return xsnode;
                }
                for (int i = current.ChildCount - 1; i >= 0; i--)
                {
                    stack.Push(current.GetChild(i));
                }
            }
        }

        /// <summary>
        /// The first fact of <paramref name="node"/> whose tree answer differs from its context's answer, as
        /// <c>"&lt;Fact&gt; at line &lt;n&gt;: context &lt;a&gt; vs tree &lt;b&gt;"</c>; null when every answered fact is the same.
        /// An exception while computing either answer is a difference.
        /// </summary>
        public static string? Compare(XsNode node)
        {
            foreach (var (name, context, tree) in XsNode.FactTable)
            {
                object? treeAnswer;
                Exception? treeError = null;
                try
                {
                    if (!node.TryTreeAnswer(name, tree, out treeAnswer))
                    {
                        continue;
                    }
                }
                catch (Exception e)
                {
                    treeAnswer = null;
                    treeError = e;
                }
                object? contextAnswer = null;
                Exception? contextError = null;
                try
                {
                    contextAnswer = context(node.Context);
                }
                catch (Exception e)
                {
                    contextError = e;
                }
                if (treeError != null || contextError != null || !Same(contextAnswer, treeAnswer))
                {
                    return name + " at line " + node.Context.Start?.Line + ": context " + Describe(contextAnswer, contextError)
                        + " vs tree " + Describe(treeAnswer, treeError);
                }
            }
            return null;
        }

        /// <summary>Nodes by their context (a side object and its context are the same node), tokens and other objects by identity, values by Equals.</summary>
        private static bool Same(object? a, object? b)
        {
            if (a == null || b == null)
            {
                return a == null && b == null;
            }
            if (a is IXParseTree na && b is IXParseTree nb)
            {
                return ReferenceEquals(na.ContextOf() ?? na, nb.ContextOf() ?? nb);
            }
            if (a is string || a.GetType().IsValueType)
            {
                return a.Equals(b);
            }
            return ReferenceEquals(a, b);
        }

        private static string Describe(object? answer, Exception? error)
        {
            if (error != null)
            {
                return "throws " + error.GetType().Name;
            }
            switch (answer)
            {
                case null:
                    return "null";
                case bool b:
                    return b ? "true" : "false";
                case string s:
                    return "\"" + s + "\"";
                case IToken t:
                    return "token '" + t.Text + "' " + t.Line + ":" + t.Column;
                case IXParseTree n:
                    var ctx = n.ContextOf();
                    return ctx != null ? ctx.GetType().Name + " " + ctx.Start?.Line + ":" + ctx.Start?.Column : n.GetType().Name;
                default:
                    return answer.ToString() ?? answer.GetType().Name;
            }
        }
    }
}
