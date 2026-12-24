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
using XSharp.Syntax.InternalSyntax;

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
        /// <summary>As <see cref="Xs"/>; after the tree transformation the facts of every side object are compared with its context's (<see cref="XsFactsCheck"/>).</summary>
        XsFacts,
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
        /// The mode as "antlr", "xs", "xs-verify" or "xs-facts", resolved once where the compiler parses its command line and stored in the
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

        /// <summary>
        /// The parser of the full macro compiler (XSharpMacroCompiler): "antlr" when <c>XSHARP_MACRO_PARSER</c> is antlr, else "xs";
        /// there is no verify mode for macros. The macro compiler stores it in its parse options with the lexer to match.
        /// </summary>
        public static string ResolveMacro(Func<string, string?> environment)
            => Known(environment("XSHARP_MACRO_PARSER")) == "antlr" ? "antlr" : "xs";

        /// <summary>
        /// Appends <c>file|text</c> to the fallback log (<paramref name="logPath"/>, XSHARP_PARSER_LOG; nothing when empty): one line per
        /// file that falls back to ANTLR (the reason) or whose bridged tree differs (<c>differs: ...</c>). Opened, appended and closed per
        /// line with sharing, retried on IOException, so compilations running in parallel can write the same file.
        /// </summary>
        public static void LogFallback(string? logPath, string? file, string? text)
        {
            if (string.IsNullOrEmpty(logPath))
            {
                return;
            }
            var line = (file ?? string.Empty) + "|" + (text ?? string.Empty).Replace("\r", " ").Replace("\n", " ") + "\r\n";
            var bytes = new System.Text.UTF8Encoding(false).GetBytes(line);
            for (int attempt = 0; ; attempt++)
            {
                try
                {
                    // two handles opened for appending at the same time can seek to the same end and overwrite each other's line
                    // (also across processes): a machine-wide mutex per log file serializes the writes
                    using var mutex = new System.Threading.Mutex(false, "XSharpParserLog_" + StableHash(logPath).ToString("x"));
                    // a writer that died while holding the mutex abandons it: the wait then throws, but the caller owns the mutex
                    bool acquired;
                    try
                    {
                        acquired = mutex.WaitOne(5000);
                    }
                    catch (System.Threading.AbandonedMutexException)
                    {
                        acquired = true;
                    }
                    if (!acquired)
                    {
                        // a writer that holds the mutex for seconds is stuck: skip the line instead of blocking the compilation
                        return;
                    }
                    try
                    {
                        using var stream = new System.IO.FileStream(logPath, System.IO.FileMode.Append, System.IO.FileAccess.Write, System.IO.FileShare.ReadWrite);
                        stream.Write(bytes, 0, bytes.Length);
                    }
                    finally
                    {
                        mutex.ReleaseMutex();
                    }
                    return;
                }
                catch (Exception e) when ((e is System.IO.IOException || e is UnauthorizedAccessException) && attempt < 50)
                {
                    System.Threading.Thread.Sleep(20);
                }
                catch (Exception)
                {
                    return;
                }
            }
        }

        /// <summary>FNV-1a of the lower-case path: the same in every process (string.GetHashCode is not).</summary>
        private static uint StableHash(string path)
        {
            uint hash = 2166136261;
            foreach (var c in path.ToLowerInvariant())
            {
                hash = (hash ^ c) * 16777619;
            }
            return hash;
        }

        private static string Known(string? value)
        {
            var normalized = (value ?? string.Empty).Trim().ToLowerInvariant();
            return normalized == "antlr" || normalized == "xs" || normalized == "xs-verify" || normalized == "xs-facts" ? normalized : string.Empty;
        }

        /// <summary>True for the modes that compile the bridged tree (<see cref="CompilerParserMode.Xs"/> and <see cref="CompilerParserMode.XsFacts"/>).</summary>
        public static bool UsesBridgedTree(CompilerParserMode mode) => mode == CompilerParserMode.Xs || mode == CompilerParserMode.XsFacts;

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
                case "xs-facts":
                    return CompilerParserMode.XsFacts;
                default:
                    return CompilerParserMode.Antlr;
            }
        }

        /// <summary>
        /// The syntax errors of the new parser (<paramref name="marks"/>, positions in the text of the tree parsed from
        /// <paramref name="tokens"/>) at the compiler's tokens, as ANTLR's errors are: each error at the lexer token of the green token
        /// its position falls on; a zero-width error (a missing token) or one in trivia at the next token; behind the last token at
        /// the end-of-file token. The token knows its file and position, also inside an include file or a UDC result.
        /// Two adjustments for the compiler's output: the text of unexpected tokens is their code on the first line without
        /// comments, at most about <see cref="MaxUnexpectedText"/> characters (<see cref="UnexpectedText"/>); a missing token next to
        /// unexpected tokens on the same line (the error before or after it) is one problem and reported once, as the unexpected tokens.
        /// </summary>
        internal static List<ParseErrorData> SyntaxErrors(IList<IToken> tokens, List<XsParseDiagnostics.Mark> marks)
        {
            var green = XsTokenAdapter.ConvertWithSources(tokens, out var sources);
            var spanStarts = new int[green.Length];
            var spanEnds = new int[green.Length];
            int position = 0;
            for (int k = 0; k < green.Length; k++)
            {
                spanStarts[k] = position + green[k].GetLeadingTriviaWidth();
                spanEnds[k] = spanStarts[k] + green[k].Width;
                position += green[k].FullWidth;
            }
            IToken? eof = null;
            for (int i = tokens.Count - 1; i >= 0 && eof == null; i--)
            {
                if (tokens[i].Type == TokenConstants.Eof)
                {
                    eof = tokens[i];
                }
            }
            var errors = new List<(ParseErrorData Error, IToken? Token)>(marks.Count);
            foreach (var mark in marks)
            {
                int at = mark.Span.Start;
                // the first green token that ends behind the position: the token the position falls on, or the next one
                int k = 0;
                int high = green.Length;
                while (k < high)
                {
                    int middle = (k + high) / 2;
                    if (spanEnds[middle] <= at)
                    {
                        k = middle + 1;
                    }
                    else
                    {
                        high = middle;
                    }
                }
                var token = (k < sources.Count ? sources[k] : null) ?? eof;
                var argument = mark.Code == ErrorCode.ERR_UnexpectedToken
                    ? UnexpectedText(sources, spanStarts, spanEnds, k, mark.Span.End) ?? mark.Argument
                    : mark.Argument;
                errors.Add((new ParseErrorData(token, mark.Code, argument), token));
            }
            var result = new List<ParseErrorData>(errors.Count);
            for (int i = 0; i < errors.Count; i++)
            {
                if (errors[i].Error.Code == ErrorCode.ERR_SyntaxError &&
                    ((i > 0 && IsUnexpectedOnSameLine(errors[i - 1].Token, errors[i].Token, errors[i - 1].Error)) ||
                     (i + 1 < errors.Count && IsUnexpectedOnSameLine(errors[i + 1].Token, errors[i].Token, errors[i + 1].Error))))
                {
                    continue;       // "'x' expected" next to "unexpected token" on the same line: one problem, the latter says more
                }
                result.Add(errors[i].Error);
            }
            return result;
        }

        private static bool IsUnexpectedOnSameLine(IToken? unexpected, IToken? missing, ParseErrorData error)
        {
            if (error.Code != ErrorCode.ERR_UnexpectedToken || unexpected == null || missing == null)
            {
                return false;
            }
            if (unexpected == missing)
            {
                return true;
            }
            return unexpected.Line == missing.Line && unexpected is XSharpToken u && missing is XSharpToken m &&
                string.Equals(u.SourceName, m.SourceName, StringComparison.OrdinalIgnoreCase);
        }

        /// <summary>
        /// The message argument of the XS9002 of a file whose nesting is within the parser's limit (XsLanguageParser.MaxNestingDepth) but
        /// needs more stack than the thread has left (a thread with less than 1 MB, or a caller deep in its own stack). It is reported at
        /// the first token of the file: the stack can run out in any step from the parser to the transformation, which know no place.
        /// </summary>
        internal const string StackTooSmallMessage = "the code is nested too deeply for the stack of this thread; split the expression or move code to another function (the file is not compiled)";

        private static IToken? FirstToken(IList<IToken> tokens)
        {
            foreach (var token in tokens)
            {
                if (token.Channel == TokenConstants.DefaultChannel)
                {
                    return token;
                }
            }
            return tokens.Count > 0 ? tokens[0] : null;
        }

        /// <summary>The length from which <see cref="UnexpectedText"/> cuts the text of unexpected tokens.</summary>
        internal const int MaxUnexpectedText = 40;

        /// <summary>
        /// The text of the unexpected tokens from green token <paramref name="first"/> up to <paramref name="end"/>: the texts of the
        /// compiler's tokens on the line of the first one, joined with one blank where the source has white space or a comment between
        /// them, and cut behind the token that reaches <see cref="MaxUnexpectedText"/> characters (marked with " ..."). Null when no
        /// token lies in the range.
        /// </summary>
        private static string? UnexpectedText(List<IToken?> sources, int[] spanStarts, int[] spanEnds, int first, int end)
        {
            var text = new System.Text.StringBuilder();
            IToken? firstToken = null;
            for (int j = first; j < sources.Count && spanEnds[j] <= end; j++)
            {
                var token = sources[j];
                if (token == null || token.Type == XSharpLexer.EOS || (firstToken != null && token.Line != firstToken.Line))
                {
                    break;
                }
                if (firstToken == null)
                {
                    firstToken = token;
                }
                else if (text.Length >= MaxUnexpectedText)
                {
                    text.Append(" ...");
                    break;
                }
                else if (spanStarts[j] > spanEnds[j - 1])
                {
                    text.Append(' ');
                }
                text.Append(token.Text);
            }
            return firstToken == null ? null : text.ToString();
        }

        /// <summary>
        /// Parses the preprocessed tokens (all channels, as the preprocessor returns them) with the new parser and bridges the tree.
        /// Returns null and the reason when the new parser reports a diagnostic, the tree's tokens differ from the stream's, or the
        /// bridge cannot build a unit or throws. Part C: the bridge walks the green tree; no red tree, no text, no token map.
        /// When the new parser reports syntax errors, <paramref name="syntaxErrors"/> holds them at the compiler's tokens
        /// (<see cref="SyntaxErrors"/>); the caller reports them instead of running ANTLR (<see cref="CompilerParserMode.Xs"/>).
        /// </summary>
        public static XSharpParserRuleContext? TryParse(IList<IToken> tokens, CSharpParseOptions options, IList<PragmaOption> pragmaOptions, out string? reason,
            out List<ParseErrorData>? syntaxErrors)
        {
            reason = null;
            syntaxErrors = null;
            try
            {
                var green = XsSyntaxTree.ParseTokensGreen(tokens, options, XsParseMode.Compiler, pragmaOptions, out var memvarPragmas);
                // a green node without an error mark has no parse diagnostics (XsParseDiagnostics.ErrorMark); with one the
                // marks decide (a mark can stand for nothing reported, such as the missing EOS at the end of the file)
                if ((green.Flags & XsParseDiagnostics.ErrorMark) != 0)
                {
                    var marks = XsParseDiagnostics.CollectMarkData(XsSyntaxTree.FromParsedTokens(green, options, XsParseMode.Compiler, memvarPragmas));
                    if (marks.Count > 0)
                    {
                        reason = "the new parser reports a syntax error";
                        syntaxErrors = SyntaxErrors(tokens, marks);
                        return null;
                    }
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
                // the facts are read during binding and emit, in parallel: what they read is computed now, on this thread
                ContextBridge.LinkEnclosing(result);
                XsNode.ComputeSpans(XsFactsCheck.SideObjects(result), options, pragmaOptions);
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
                // no fallback: ANTLR recurses too and does not check the stack, so it could end the process
                reason = "nesting too deep for the stack";
                syntaxErrors = new List<ParseErrorData> { new ParseErrorData(FirstToken(tokens), ErrorCode.ERR_ParserError, StackTooSmallMessage) };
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
