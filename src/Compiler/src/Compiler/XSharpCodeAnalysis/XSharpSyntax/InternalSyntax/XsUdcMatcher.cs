//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Runtime.CompilerServices;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>A token of a statement that a UDC rule matched (<see cref="XsUdcMatcher.Match"/>).</summary>
    internal readonly struct XsUdcMatch
    {
        internal XsUdcMatch(int start, int length, int originalKind, PPRule rule)
        {
            Start = start;
            Length = length;
            OriginalKind = originalKind;
            Rule = rule;
        }

        /// <summary>The position of the token in the document (the statement's start added).</summary>
        internal int Start { get; }

        internal int Length { get; }

        /// <summary>The token's kind before it was marked (the VSParser <c>Original.Type</c>).</summary>
        internal int OriginalKind { get; }

        /// <summary>The rule that marked the token.</summary>
        internal PPRule Rule { get; }

        public override string ToString() => Start + "+" + Length + " " + OriginalKind + " " + Rule.Name;
    }

    /// <summary>
    /// The UDC match of one statement: the statement is lexed alone and run through the shared preprocessor in
    /// <see cref="PPMode.Match"/> against a rule set at a directive ordinal; the tokens are marked as the VSParser build marks them.
    /// </summary>
    internal static class XsUdcMatcher
    {
        private static int s_passLimitHits;

        /// <summary>
        /// The <see cref="Match"/> runs so far (process wide) that stopped at <see cref="XSharpPreprocessor.MaxMatchPasses"/>
        /// (two rules that produce each other); the colorseam area udc reports it.
        /// </summary>
        internal static int PassLimitHits => Volatile.Read(ref s_passLimitHits);

        /// <summary>
        /// The tokens of <paramref name="statementText"/> that the rules of <paramref name="set"/> up to <paramref name="ordinal"/>
        /// match, in start order, positions offset by <paramref name="statementStart"/>.
        /// </summary>
        /// <remarks>
        /// The statement is lexed with the options of the document (<paramref name="lexer"/>); the preprocessor starts from
        /// the set's rules and <see cref="XsUdcRuleSet.DefinesAt"/> the ordinal, substitutes the defines first and runs the translate and
        /// command passes as the compiler does. Each rule match marks its matched tokens with the VSParser marking loop
        /// (<see cref="PPRule.MarkUdcKeywords"/>: not an operator, <c>Original</c> a copy, kind UDC_KEYWORD), so a later round sees the
        /// marks as in the VSParser build. Reported are the marked tokens of the statement's own lexer stream (by reference; tokens a
        /// define or a rule result produced are copies and never reported), each with the kind before its last mark and the rule of
        /// that mark. A statement that is a directive gives none. The set is never changed.
        /// </remarks>
        /// <param name="lexer">The lexer of the statement's tokens: <see cref="XsLexerKind.Native"/> produces them from the
        /// native lexer and the preprocessor gets the native lexer services (<see cref="XsAntlrTokens.Preprocessor"/>), equal field by
        /// field and without an <c>XSharpLexer</c>; the switch of the document's parse.</param>
        internal static IReadOnlyList<XsUdcMatch> Match(XsUdcRuleSet set, int ordinal, string statementText, int statementStart, CSharpParseOptions options, string? path,
            XsLexerKind lexer = XsLexerKind.Antlr)
        {
            if (!s_timing)
            {
                return MatchCore(set, ordinal, statementText, statementStart, options, path, lexer);
            }
            var begin = Stopwatch.GetTimestamp();
            try
            {
                return MatchCore(set, ordinal, statementText, statementStart, options, path, lexer);
            }
            finally
            {
                Interlocked.Add(ref s_matchTicks, Stopwatch.GetTimestamp() - begin);
                Interlocked.Increment(ref s_matchRuns);
            }
        }

        private static bool s_timing;
        private static long s_matchTicks;
        private static int s_matchRuns;

        /// <summary>
        /// Measurement hook of the bench: while on, <see cref="Match"/> adds its elapsed ticks (statement lexing included) to
        /// <see cref="MatchTicks"/> and counts the run in <see cref="MatchRuns"/>; off (the default) it costs one static read.
        /// </summary>
        internal static bool TimingEnabled
        {
            get => Volatile.Read(ref s_timing);
            set => Volatile.Write(ref s_timing, value);
        }

        /// <summary>The Stopwatch ticks spent in <see cref="Match"/> while <see cref="TimingEnabled"/> was on.</summary>
        internal static long MatchTicks => Volatile.Read(ref s_matchTicks);

        /// <summary>The <see cref="Match"/> runs counted while <see cref="TimingEnabled"/> was on.</summary>
        internal static int MatchRuns => Volatile.Read(ref s_matchRuns);

        internal static void ResetTiming()
        {
            Interlocked.Exchange(ref s_matchTicks, 0);
            Interlocked.Exchange(ref s_matchRuns, 0);
        }

        private static IReadOnlyList<XsUdcMatch> MatchCore(XsUdcRuleSet set, int ordinal, string statementText, int statementStart, CSharpParseOptions options, string? path,
            XsLexerKind lexer)
        {
            if (string.IsNullOrEmpty(statementText))
            {
                return Array.Empty<XsUdcMatch>();
            }
            var fileName = XsTokenAdapter.PreprocessorFileName(path);
            var start = new PPState(set.Commands, set.Translates, set.DefinesAt(ordinal));
            var pp = XsAntlrTokens.Preprocessor(lexer, XsAntlrLexSite.UdcMatch, statementText, fileName, options, PPMode.Match, start, out var stream);
            pp.MaxRuleOrdinal = ordinal;
            var own = new HashSet<XSharpToken>(ReferenceComparer.Instance);
            foreach (var token in stream.GetTokens())
            {
                own.Add((XSharpToken)token);
            }
            var marks = new Dictionary<XSharpToken, (int Kind, PPRule Rule)>(ReferenceComparer.Instance);
            pp.MatchObserver = (rule, matched) => rule.MarkUdcKeywords(matched, token =>
            {
                if (own.Contains(token))
                {
                    // a later mark of the same token object overwrites the entry (the VSParser fields are overwritten too)
                    marks[token] = (token.Original.Type, rule);
                }
            });
            pp.MatchAll();
            if (pp.MatchPassLimitReached)
            {
                Interlocked.Increment(ref s_passLimitHits);
            }
            if (marks.Count == 0)
            {
                return Array.Empty<XsUdcMatch>();
            }
            var result = new List<XsUdcMatch>(marks.Count);
            foreach (var pair in marks)
            {
                var token = pair.Key;
                result.Add(new XsUdcMatch(token.StartIndex + statementStart, token.StopIndex - token.StartIndex + 1, pair.Value.Kind, pair.Value.Rule));
            }
            result.Sort((a, b) => a.Start.CompareTo(b.Start));
            return result;
        }

        private sealed class ReferenceComparer : IEqualityComparer<XSharpToken>
        {
            internal static readonly ReferenceComparer Instance = new ReferenceComparer();

            public bool Equals(XSharpToken? x, XSharpToken? y) => ReferenceEquals(x, y);

            public int GetHashCode(XSharpToken obj) => RuntimeHelpers.GetHashCode(obj);
        }
    }
}
