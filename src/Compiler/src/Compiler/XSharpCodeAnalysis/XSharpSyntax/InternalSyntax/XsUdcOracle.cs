//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Threading;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Text;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>The oracle's answer for one statement (<see cref="IXsUdcOracle.Ask"/>).</summary>
    internal readonly struct XsUdcAnswer
    {
        internal XsUdcAnswer(bool claimed, bool anyMatch, bool startsText, int firstMarkStart)
        {
            Claimed = claimed;
            AnyMatch = anyMatch;
            StartsText = startsText;
            FirstMarkStart = firstMarkStart;
        }

        /// <summary>A command-type rule (#command, #xcommand, #ycommand) marks the statement's first token: a UDC statement.</summary>
        internal bool Claimed { get; }

        /// <summary>Any rule (also a translate or a pseudo function define) marks a token of the statement.</summary>
        internal bool AnyMatch { get; }

        /// <summary>The claiming rule's result starts a #text block (<see cref="Claimed"/> only).</summary>
        internal bool StartsText { get; }

        /// <summary>The absolute start of the first marked token; -1 without a mark.</summary>
        internal int FirstMarkStart { get; }

        public override string ToString() => "claimed " + Claimed + " any " + AnyMatch + " text " + StartsText + " first " + FirstMarkStart;
    }

    /// <summary>
    /// The UDC decision of the IDE parser: whether a statement is a UDC statement, decided by the document's
    /// rule set (the rules the preprocessor would apply above the statement), not by a word list.
    /// </summary>
    internal interface IXsUdcOracle
    {
        /// <summary>The prefilter: a #command-type rule may start with <paramref name="firstWord"/> (one hash lookup).</summary>
        bool MayClaim(string firstWord);

        /// <summary>
        /// The answer for the statement from the token at <paramref name="firstTokenStart"/> to <paramref name="lastTokenEnd"/>
        /// (absolute positions; the statement text spans their lines); the characters before <paramref name="blankEnd"/> on the
        /// first line are blanked (the end of a block comment that starts above).
        /// </summary>
        XsUdcAnswer Ask(int firstTokenStart, int lastTokenEnd, int blankEnd);

        /// <summary>
        /// <paramref name="word"/> is the first word of a #command-type rule that a statement at <paramref name="position"/> sees (the
        /// rules up to the directive ordinal of its line), as the preprocessor compares it: the rule word, a #command abbreviation of at
        /// least four characters, never a longer word (XsUdcRuleSet.IsCommandWord). The <c>END &lt;word&gt;</c> rest-of-line rule.
        /// </summary>
        bool IsCommandWord(string word, int position);

        /// <summary>
        /// <see cref="IsCommandWord"/> for a rule whose result starts a #text block: a statement at <paramref name="position"/> whose
        /// first word is <paramref name="word"/> may start a text block (the claim itself is <see cref="Ask"/>'s).
        /// </summary>
        bool IsTextWord(string word, int position);
    }

    /// <summary>How <see cref="XsUdcOracle.Resolve"/> gets the rule set.</summary>
    internal enum XsUdcRulesMode : byte
    {
        /// <summary>Build the rule set when it is not cached (a parse off the UI thread).</summary>
        Build,

        /// <summary>Take a cached rule set only; a miss leaves the rules pending (a parse on the UI thread, spec C3).</summary>
        CachedOnly,
    }

    /// <summary>The rule set of a parse (<see cref="XsUdcOracle.Resolve"/>): the set and its oracle, pending, or failed.</summary>
    internal sealed class XsUdcRulesState
    {
        internal XsUdcRulesState(XsUdcRuleSet? set, bool pending, Exception? failure, XsUdcOracle? oracle)
        {
            Set = set;
            Pending = pending;
            Failure = failure;
            Oracle = oracle;
        }

        /// <summary>The document's rule set; null when pending or failed.</summary>
        internal XsUdcRuleSet? Set { get; }

        /// <summary>The rule set is not cached and was not built (<see cref="XsUdcRulesMode.CachedOnly"/>).</summary>
        internal bool Pending { get; }

        /// <summary>The exception of the build (latched per key by <see cref="XsUdcRuleSets"/>); null when none.</summary>
        internal Exception? Failure { get; }

        /// <summary>The oracle over <see cref="Set"/>; null without a set.</summary>
        internal XsUdcOracle? Oracle { get; }
    }

    /// <summary>
    /// The UDC oracle over a document's rule set: the prefilter is the rule set's key lookup; a statement that passes it
    /// is matched (<see cref="XsUdcMatcher.Match"/>) at the directive ordinal of its first line, through the match cache of the rule
    /// set that the colors share (<see cref="XsUdcMatchCache"/>). Thread safe.
    /// </summary>
    internal sealed class XsUdcOracle : IXsUdcOracle
    {
        private readonly SourceText _text;
        private readonly IReadOnlyList<int> _directiveStarts;
        private readonly CSharpParseOptions _options;
        private readonly string _path;
        private readonly XsLexerKind _lexer;
        private int _asked;
        private int _matcherRuns;

        /// <param name="lexer">The lexer of the matcher's statement tokens: the switch of the parse.</param>
        internal XsUdcOracle(XsUdcRuleSet set, SourceText text, IReadOnlyList<int> directiveStarts, CSharpParseOptions options, string path,
            XsLexerKind lexer = XsLexerKind.Antlr)
        {
            RuleSet = set;
            _text = text;
            _directiveStarts = directiveStarts ?? Array.Empty<int>();
            _options = options;
            _path = path;
            _lexer = lexer;
        }

        internal XsUdcRuleSet RuleSet { get; }

        /// <summary>Diagnostics: the <see cref="Ask"/> calls of this oracle.</summary>
        internal int Asked => Volatile.Read(ref _asked);

        /// <summary>Diagnostics: the <see cref="Ask"/> calls that ran the matcher (match cache misses).</summary>
        internal int MatcherRuns => Volatile.Read(ref _matcherRuns);

        /// <summary>
        /// The rule set of the document <paramref name="path"/> with the directives at <paramref name="directiveStarts"/> and its
        /// oracle: <see cref="XsUdcRulesMode.Build"/> builds it when it is not cached (an exception gives
        /// <see cref="XsUdcRulesState.Failure"/> and no set), <see cref="XsUdcRulesMode.CachedOnly"/> takes the cached set only (a
        /// miss gives <see cref="XsUdcRulesState.Pending"/>).
        /// </summary>
        /// <param name="lexer">The lexer of a build and of the oracle's matches: the switch of the parse.</param>
        internal static XsUdcRulesState Resolve(SourceText text, CSharpParseOptions o, string path, IReadOnlyList<int> directiveStarts, XsUdcRulesMode mode,
            XsLexerKind lexer = XsLexerKind.Antlr)
        {
            var directives = XsUdcDirectives.Of(text, directiveStarts);
            XsUdcRuleSet? set;
            if (mode == XsUdcRulesMode.Build)
            {
                try
                {
                    set = XsUdcRuleSets.GetOrBuild(o, path, directives, out _, out _, lexer);
                }
                catch (Exception e)
                {
                    return new XsUdcRulesState(null, false, e, null);
                }
            }
            else if (!XsUdcRuleSets.TryGet(o, path, directives, out set))
            {
                return new XsUdcRulesState(null, true, null, null);
            }
            return new XsUdcRulesState(set, false, null, new XsUdcOracle(set, text, directiveStarts ?? Array.Empty<int>(), o, path, lexer));
        }

        public bool MayClaim(string firstWord) => RuleSet.MayStartCommand(firstWord);

        public bool IsCommandWord(string word, int position) => RuleSet.IsCommandWord(word, OrdinalAt(position));

        public bool IsTextWord(string word, int position) => RuleSet.IsTextWord(word, OrdinalAt(position));

        /// <summary><see cref="IsCommandWord(string, int)"/> below the last directive line (every rule of the set); tests.</summary>
        internal bool IsCommandWord(string word) => RuleSet.IsCommandWord(word);

        /// <summary><see cref="IsTextWord(string, int)"/> below the last directive line (every rule of the set); tests.</summary>
        internal bool IsTextWord(string word) => RuleSet.IsTextWord(word);

        /// <summary>The directive ordinal of the line of <paramref name="position"/>, as <see cref="Ask"/> takes it for a statement there.</summary>
        private int OrdinalAt(int position)
            => OrdinalBefore(XsUdcDirectives.LineStart(_text, Math.Min(Math.Max(position, 0), _text.Length)));

        public XsUdcAnswer Ask(int firstTokenStart, int lastTokenEnd, int blankEnd)
        {
            Interlocked.Increment(ref _asked);
            // the line bounds from the characters (XsUdcDirectives.LineStart): the text of an incremental parse can be a CompositeText,
            // whose line table is wrong behind a split CRLF
            int lineStart = XsUdcDirectives.LineStart(_text, firstTokenStart);
            int lastLineEnd = XsUdcDirectives.LineEnd(_text, Math.Min(Math.Max(firstTokenStart, lastTokenEnd), _text.Length));
            var statement = StatementTextAt(_text, lineStart, lastLineEnd, blankEnd);
            var matches = XsUdcMatchCache.Match(RuleSet, OrdinalBefore(lineStart), statement, _options, _path, out bool ran, _lexer);
            if (ran)
            {
                Interlocked.Increment(ref _matcherRuns);
            }
            if (matches.Length == 0)
            {
                return new XsUdcAnswer(false, false, false, -1);
            }
            bool claimed = false;
            bool startsText = false;
            foreach (var m in matches)
            {
                if (lineStart + m.Start == firstTokenStart && m.Rule.isCommand)
                {
                    claimed = true;
                    startsText = m.Rule.ResultStartsText;
                    break;
                }
            }
            return new XsUdcAnswer(claimed, true, startsText, lineStart + matches[0].Start);
        }

        /// <summary>The directives that start before <paramref name="position"/>: the ordinal of the rule state a statement there sees.</summary>
        private int OrdinalBefore(int position)
        {
            int low = 0;
            int high = _directiveStarts.Count;
            while (low < high)
            {
                int mid = (low + high) / 2;
                if (_directiveStarts[mid] < position)
                {
                    low = mid + 1;
                }
                else
                {
                    high = mid;
                }
            }
            return low;
        }

        /// <summary>
        /// The text of a statement as the UDC matcher reads it: the source from the start of the 0 based <paramref name="firstLine"/>
        /// to the end of <paramref name="lastLine"/> without its line break; every character in [first line start,
        /// <paramref name="blankEnd"/>) other than a line break is a space (the end of a block comment that starts above the
        /// statement), so the statement lexes as the whole-file preprocessor sees it. Shared by the parser's oracle and the colors
        /// (XSharp.Syntax.Ide IdeTokenView.TryGetUdcStatement), so both hit the same match cache entry.
        /// </summary>
        internal static string StatementText(SourceText text, int firstLine, int lastLine, int blankEnd)
        {
            var lines = text.Lines;
            return StatementTextAt(text, lines[firstLine].Start, lines[lastLine].End, blankEnd);
        }

        /// <summary>
        /// <see cref="StatementText(SourceText, int, int, int)"/> for the statement from the line start <paramref name="start"/> to the line
        /// end <paramref name="end"/> (positions, without the line table).
        /// </summary>
        internal static string StatementTextAt(SourceText text, int start, int end, int blankEnd)
        {
            var result = text.ToString(TextSpan.FromBounds(start, end));
            int blank = Math.Min(blankEnd, end) - start;
            if (blank <= 0)
            {
                return result;
            }
            var chars = result.ToCharArray();
            for (int i = 0; i < blank; i++)
            {
                if (chars[i] != '\r' && chars[i] != '\n')
                {
                    chars[i] = ' ';
                }
            }
            return new string(chars);
        }
    }
}
