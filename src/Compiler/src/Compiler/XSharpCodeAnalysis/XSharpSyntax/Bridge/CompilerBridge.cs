//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using Antlr4.Runtime;
using Antlr4.Runtime.Tree;
using Microsoft.CodeAnalysis.CSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;

namespace XSharp.Syntax.Bridge
{
    /// <summary>The recognizer the compiler parses a file with.</summary>
    internal enum CompilerParserMode
    {
        /// <summary>The generated ANTLR parser (<c>/parser:antlr</c>; also every parse whose options do not come from the command line).</summary>
        Antlr,
        /// <summary>The new parser plus the bridge (the compiler's default); ANTLR for a file the new parser rejects or the bridge cannot build.</summary>
        Xs,
        /// <summary>As <see cref="Xs"/>, but ANTLR parses every file too, its tree is used, and a difference is reported.</summary>
        XsVerify,
    }

    /// <summary>
    /// The compiler's entry into the new parser: the mode (<see cref="Resolve"/>, <see cref="ModeFor"/>), the parse of the preprocessed tokens with <see cref="XsSyntaxTree.ParseTokens(IList{IToken}, CSharpParseOptions, XsParseMode, IList{PragmaOption})"/>
    /// and the bridge to the ANTLR contexts the error analysis and the tree transformations consume. Every failure is a fallback
    /// (null with a reason): the caller then runs the ANTLR parser as without the switch (syntax errors keep
    /// ANTLR's messages).
    /// </summary>
    internal static class CompilerBridge
    {
        /// <summary>
        /// The mode as "antlr", "xs" or "xs-verify", resolved once where the compiler parses its command line and stored in the
        /// parse options: the <c>/parser:</c> value, else <c>XSHARP_PARSER</c>, else "xs". An unknown value counts as not given.
        /// </summary>
        public static string Resolve(string? parserOption, Func<string, string?> environment)
        {
            var value = Known(parserOption);
            if (value.Length == 0)
            {
                value = Known(environment("XSHARP_PARSER"));
            }
            return value.Length == 0 ? "xs" : value;
        }

        private static string Known(string? value)
        {
            var normalized = (value ?? string.Empty).Trim().ToLowerInvariant();
            return normalized == "antlr" || normalized == "xs" || normalized == "xs-verify" ? normalized : string.Empty;
        }

        /// <summary>
        /// The mode stored in the options. Empty (options not made by the command line: the macro compiler, the debugger's
        /// evaluator, tools and tests) or unknown is <see cref="CompilerParserMode.Antlr"/>; the environment is never read here.
        /// </summary>
        public static CompilerParserMode ModeFor(CSharpParseOptions options)
        {
            switch (options.ParserMode.Trim().ToLowerInvariant())
            {
                case "xs":
                    return CompilerParserMode.Xs;
                case "xs-verify":
                    return CompilerParserMode.XsVerify;
                default:
                    return CompilerParserMode.Antlr;
            }
        }

        /// <summary>
        /// Parses the preprocessed tokens (all channels, as the preprocessor returns them) with the new parser and bridges the tree.
        /// Returns null and the reason when the new parser reports a diagnostic, the tree's tokens differ from the stream's, or the
        /// bridge cannot build a unit or throws. Part C: the bridge walks the green tree; no red tree, no text, no token map.
        /// </summary>
        public static XSharpParserRuleContext? TryParse(IList<IToken> tokens, CSharpParseOptions options, IList<PragmaOption> pragmaOptions, out string? reason)
        {
            reason = null;
            try
            {
                var green = XsSyntaxTree.ParseTokensGreen(tokens, options, XsParseMode.Compiler, pragmaOptions, out var memvarPragmas);
                // a green node without an error mark has no parse diagnostics (XsParseDiagnostics.ErrorMark); with one the
                // diagnostics decide (a mark can stand for nothing reported, such as the missing EOS at the end of the file)
                if ((green.Flags & XsParseDiagnostics.ErrorMark) != 0 &&
                    XsSyntaxTree.FromParsedTokens(green, options, XsParseMode.Compiler, memvarPragmas).GetParseDiagnostics().Length > 0)
                {
                    reason = "the new parser reports a syntax error";
                    return null;
                }
                var stream = StreamTokens.From(tokens, out var failure);
                if (stream == null)
                {
                    reason = "token stream: " + failure;
                    return null;
                }
                var bridge = new ContextBridge(stream, options);
                var result = bridge.BuildSource(green);
                if (bridge.NotBridged.Count > 0)
                {
                    reason = "not bridged: " + bridge.NotBridged[0].Kind + " (" + bridge.NotBridged[0].Reason + ")";
                    return null;
                }
                return result;
            }
            catch (NotBridgedException e)
            {
                reason = "not bridged: " + e.Kind + " (" + e.Reason + ")";
                return null;
            }
            catch (TokenMismatchException e)
            {
                reason = "token stream: " + e.Message;
                return null;
            }
            catch (InsufficientExecutionStackException)
            {
                reason = "nesting too deep for the bridge";
                return null;
            }
            catch (Exception e)
            {
                reason = "internal error: " + e.GetType().Name + ": " + e.Message;
                return null;
            }
        }

        /// <summary>
        /// The tree comparison inside the compiler (<see cref="CompilerParserMode.XsVerify"/>): the units (entities and class members) of both trees
        /// in document order, compared with <see cref="TreeCompare.CompareUnit"/>, and the root as a unit of its own. Returns null when
        /// the trees are equal, otherwise the first difference.
        /// </summary>
        public static string? Verify(XSharpParserRuleContext antlr, XSharpParserRuleContext bridged)
        {
            var a = new List<ParserRuleContext> { antlr };
            var b = new List<ParserRuleContext> { bridged };
            CollectUnits(antlr, a);
            CollectUnits(bridged, b);
            if (a.Count != b.Count)
            {
                return "unit count " + a.Count + " (ANTLR) vs " + b.Count + " (bridge)";
            }
            for (int i = 0; i < a.Count; i++)
            {
                var d = TreeCompare.CompareUnit(a[i], b[i]);
                if (d != null)
                {
                    return d.Key + " at line " + d.Line + ": " + d.Path + " | " + d.Detail;
                }
            }
            return null;
        }

        private static void CollectUnits(IParseTree node, List<ParserRuleContext> units)
        {
            var stack = new Stack<IParseTree>();
            for (int i = node.ChildCount - 1; i >= 0; i--)
            {
                stack.Push(node.GetChild(i));
            }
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
    }
}
