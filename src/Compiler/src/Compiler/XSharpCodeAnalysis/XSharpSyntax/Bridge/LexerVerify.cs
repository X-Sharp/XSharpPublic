//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Globalization;
using System.Threading;
using Antlr4.Runtime;
using Antlr4.Runtime.Tree;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// Verify mode of the compiler's lexer (<see cref="CompilerLexerMode.NativeVerify"/>): the comparison of the
    /// old engine's tokens, flags and errors with the native engine's. The token fields are those of <c>TokenParity</c> (type,
    /// channel, start, stop, line, column, token index, source name, text); XSharpCodeAnalysis cannot reference XSharpSyntax.Shared,
    /// hence a comparer of its own.
    /// </summary>
    internal static class LexerVerify
    {
        private static int s_differences;

        /// <summary>The lexers of this process that reported a difference (one per lexer, whatever the number of differences).</summary>
        internal static int Differences => Volatile.Read(ref s_differences);

        /// <summary>Tests only: changes the native tokens before the comparison (null: unchanged).</summary>
        internal static Func<IList<IToken>, IList<IToken>>? MutateNativeForTests;

        /// <summary>Counts a lexer with a difference.</summary>
        internal static void CountDifference() => Interlocked.Increment(ref s_differences);

        /// <summary>
        /// The first token that differs in a field (<c>"token &lt;index&gt;: old &lt;token&gt; native &lt;token&gt;"</c>), or the counts;
        /// null when equal. A token without a token index (-1) counts as numbered by its position in the list: a token stream numbers
        /// a token after <c>NextToken</c> returned it, so the EOF token of a lexer is not numbered yet when the lexer compares.
        /// </summary>
        internal static string? FirstDifference(IList<IToken> old, IList<IToken> native)
        {
            int count = Math.Min(old.Count, native.Count);
            for (int i = 0; i < count; i++)
            {
                var o = Describe(old[i], i);
                var n = Describe(native[i], i);
                if (!string.Equals(o, n, StringComparison.Ordinal))
                {
                    return "token " + i + ": old " + o + " native " + n;
                }
            }
            return old.Count == native.Count ? null : "count: old " + old.Count + " native " + native.Count;
        }

        /// <summary>A token as <c>type/channel/start-stop/line:column/#index/source/'text'</c>; <paramref name="position"/> stands in for a missing token index.</summary>
        internal static string Describe(IToken? t, int position)
        {
            if (t == null)
            {
                return "null";
            }
            var index = t.TokenIndex < 0 ? position : t.TokenIndex;
            var source = t.TokenSource?.SourceName?.ToUpperInvariant();
            return t.Type.ToString(CultureInfo.InvariantCulture) + "/" + t.Channel.ToString(CultureInfo.InvariantCulture) + "/"
                + t.StartIndex.ToString(CultureInfo.InvariantCulture) + "-" + t.StopIndex.ToString(CultureInfo.InvariantCulture) + "/"
                + t.Line.ToString(CultureInfo.InvariantCulture) + ":" + t.Column.ToString(CultureInfo.InvariantCulture) + "/#"
                + index.ToString(CultureInfo.InvariantCulture) + "/" + source + "/'" + t.Text + "'";
        }

        /// <summary>The first of the nine flags of <c>XSharpLexer</c> that differs (<c>"&lt;flag&gt;: old &lt;value&gt; native &lt;value&gt;"</c>); null when all are equal.</summary>
        internal static string? FlagsDifference(XSharpLexer old, XsAntlrInput native)
        {
            return Flag("HasPreprocessorTokens", old.HasPreprocessorTokens, native.HasPreprocessorTokens)
                ?? Flag("HasPPDefines", old.HasPPDefines, native.HasPPDefines)
                ?? Flag("HasPPIfdefs", old.HasPPIfdefs, native.HasPPIfdefs)
                ?? Flag("HasPPIncludes", old.HasPPIncludes, native.HasPPIncludes)
                ?? Flag("HasPPRegions", old.HasPPRegions, native.HasPPRegions)
                ?? Flag("HasPPMessages", old.HasPPMessages, native.HasPPMessages)
                ?? Flag("HasPPUDCs", old.HasPPUDCs, native.HasPPUDCs)
                ?? Flag("HasPPMacros", old.HasPPMacros, native.HasPPMacros)
                ?? Flag("HasDocComments", old.HasDocComments, native.HasDocComments);
        }

        private static string? Flag(string name, bool old, bool native)
            => old == native ? null : name + ": old " + old + " native " + native;

        /// <summary>
        /// The first difference of the lexer errors: the count, then per error its code and the start index of its token
        /// (<c>"lex error &lt;i&gt;: old &lt;code&gt;@&lt;start&gt; native ..."</c>); null when equal.
        /// </summary>
        internal static string? ErrorsDifference(IList<ParseErrorData> old, IList<ParseErrorData> native)
        {
            if (old.Count != native.Count)
            {
                return "lex errors: old " + old.Count + " native " + native.Count;
            }
            for (int i = 0; i < old.Count; i++)
            {
                var o = Describe(old[i]);
                var n = Describe(native[i]);
                if (!string.Equals(o, n, StringComparison.Ordinal))
                {
                    return "lex error " + i + ": old " + o + " native " + n;
                }
            }
            return null;
        }

        private static string Describe(ParseErrorData error)
        {
            var token = (error.Node as ITerminalNode)?.Symbol ?? error.Node?.SourceSymbol;
            return error.Code + "@" + (token == null ? "?" : token.StartIndex.ToString(CultureInfo.InvariantCulture));
        }

        /// <summary>The first difference of tokens, flags and errors, in that order; null when everything is equal.</summary>
        internal static string? Difference(XSharpLexer old, IList<IToken> oldTokens, XsAntlrInput native)
        {
            var nativeTokens = native.Tokens;
            var mutate = MutateNativeForTests;
            if (mutate != null)
            {
                nativeTokens = mutate(nativeTokens);
            }
            return FirstDifference(oldTokens, nativeTokens)
                ?? FlagsDifference(old, native)
                ?? ErrorsDifference(old.LexErrors, native.LexErrors);
        }

        /// <summary>The report line of a lexer with a difference: <c>"{file}: lexer: native differs: {detail}"</c>.</summary>
        internal static string Message(string file, string detail) => file + ": lexer: native differs: " + detail;
    }
}
