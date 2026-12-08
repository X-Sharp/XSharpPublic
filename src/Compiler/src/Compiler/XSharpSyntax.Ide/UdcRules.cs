//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Diagnostics;
using System.Runtime.ExceptionServices;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Ide
{
    /// <summary>The location of a UDC rule: its first match token (the VSParser <c>UDCLocation</c>) and its kind.</summary>
    public sealed class UdcRuleLocation : IEquatable<UdcRuleLocation>
    {
        internal UdcRuleLocation(string fileName, int line, int column, string text, int udcType)
        {
            FileName = fileName;
            Line = line;
            Column = column;
            Text = text;
            UdcType = udcType;
        }

        /// <summary>The file that defines the rule: the document for its own rules, else the header or include file.</summary>
        public string FileName { get; }

        /// <summary>The 1 based line of the rule's first match token.</summary>
        public int Line { get; }

        /// <summary>The 0 based column of the rule's first match token.</summary>
        public int Column { get; }

        /// <summary>The text of the rule's first match token.</summary>
        public string Text { get; }

        /// <summary>The kind of the rule as the VSParser <c>UDCType</c>: 1 #define, 2 #command, 3 #translate, 4 #xcommand, 5 #xtranslate, 6 #ycommand, 7 #ytranslate.</summary>
        public int UdcType { get; }

        public bool Equals(UdcRuleLocation other)
            => other != null && FileName == other.FileName && Line == other.Line && Column == other.Column && Text == other.Text && UdcType == other.UdcType;

        public override bool Equals(object obj) => obj is UdcRuleLocation other && Equals(other);

        public override int GetHashCode() => ((Line * 31 + Column) * 31 + UdcType) ^ (Text?.GetHashCode() ?? 0);

        public override string ToString() => FileName + "(" + Line + "," + Column + ") " + Text + " " + UdcType;
    }

    /// <summary>A token of a statement that a UDC rule matched: it is a UDC keyword (the VSParser UDC_KEYWORD).</summary>
    public readonly struct UdcMatch : IEquatable<UdcMatch>
    {
        internal UdcMatch(int start, int length, int originalKind, UdcRuleLocation rule)
        {
            Start = start;
            Length = length;
            OriginalKind = originalKind;
            Rule = rule;
        }

        /// <summary>The position of the token in the document.</summary>
        public int Start { get; }

        public int Length { get; }

        /// <summary>The token's kind before it was marked (the VSParser <c>Original.Type</c>).</summary>
        public int OriginalKind { get; }

        /// <summary>The rule that marked the token.</summary>
        public UdcRuleLocation Rule { get; }

        public bool Equals(UdcMatch other)
            => Start == other.Start && Length == other.Length && OriginalKind == other.OriginalKind && Equals(Rule, other.Rule);

        public override bool Equals(object obj) => obj is UdcMatch other && Equals(other);

        public override int GetHashCode() => (Start * 31 + Length) * 31 + OriginalKind;

        public override string ToString() => Start + "+" + Length + " " + OriginalKind + " " + Rule;
    }

    /// <summary>The outcome of <see cref="UdcDocumentRules.EnsureBuilt"/>.</summary>
    public readonly struct UdcBuildInfo
    {
        internal UdcBuildInfo(bool built, bool headerBuilt, double milliseconds)
        {
            Built = built;
            HeaderBuilt = headerBuilt;
            Milliseconds = milliseconds;
        }

        /// <summary>This call built the document's rule set (false: it was cached or already there).</summary>
        public bool Built { get; }

        /// <summary>This call built the header layer.</summary>
        public bool HeaderBuilt { get; }

        /// <summary>The time of the call.</summary>
        public double Milliseconds { get; }
    }

    /// <summary>
    /// The UDC rules of one parse result: the document's directive lines, its rule set (shared and cached across
    /// documents and threads) and the match of a statement against the rules above it, with the VSParser build's marking.
    /// Thread safe.
    /// </summary>
    public sealed class UdcDocumentRules
    {
        private readonly XSharpParseOptions _options;
        private readonly string _path;
        private readonly IReadOnlyList<XsUdcDirective> _directives;
        private readonly XsLexerKind _lexer;    // the tree's: the lexer of the build and of the matches
        private readonly ConcurrentDictionary<PPRule, UdcRuleLocation> _locations = new ConcurrentDictionary<PPRule, UdcRuleLocation>();
        private XsUdcRuleSet _set;
        private Exception _failure;     // the first exception of a build of this instance

        /// <summary>
        /// Tests: called with the operation ("build" in <see cref="EnsureBuilt"/>, "match" in <see cref="Match"/>) and the document
        /// path; an exception it returns is thrown there.
        /// </summary>
        internal static Func<string, string, Exception> FaultForTests;

        /// <summary>
        /// Diagnostics (colorseam area udc): the matcher runs of <see cref="Match"/> so far, process wide, that stopped at the
        /// preprocessor's bound on its passes over a statement (two rules that produce each other); the marks of such a run are
        /// kept. A statement answered from the match cache (<see cref="MatchRuns"/>) is not counted again.
        /// </summary>
        public static int MatchPassLimitHits => XsUdcMatcher.PassLimitHits;

        private static int s_matchRuns;

        /// <summary>
        /// Diagnostics: the statements <see cref="Match"/> ran the matcher for so far, process wide (lexed and run
        /// through the rules); a statement answered from the match cache is not counted.
        /// </summary>
        public static int MatchRuns => Volatile.Read(ref s_matchRuns);

        /// <summary>
        /// Diagnostics: the statements answered without the matcher so far, process wide (the parser's oracle and
        /// <see cref="Match"/>): no rule of the document's set can match them (XsUdcRuleSet.MayMatch), so their match is empty.
        /// </summary>
        public static int MatchSkips => XsUdcMatchCache.Skipped;

        private UdcDocumentRules(XSharpParseOptions options, string path, IReadOnlyList<XsUdcDirective> directives, XsLexerKind lexer)
        {
            _options = options;
            _path = path;
            _directives = directives;
            _lexer = lexer;
            if (XsUdcRuleSets.TryGet(options, path, directives, out var set))
            {
                _set = set;
            }
        }

        /// <summary>The rules of a parse with the rule set it parsed with (<paramref name="set"/>; null: unbuilt, no lookup).</summary>
        private UdcDocumentRules(XSharpParseOptions options, string path, IReadOnlyList<XsUdcDirective> directives, XsUdcRuleSet set, XsLexerKind lexer)
        {
            _options = options;
            _path = path;
            _directives = directives;
            _set = set;
            _lexer = lexer;
        }

        /// <summary>
        /// The rules of <paramref name="result"/>: the directive lines of its tree (the lexer's list,
        /// XsSyntaxTree.DirectiveStarts) and the rule set the parser decided with, so the colors and the parse cannot disagree and no
        /// second build happens. A tree whose rules are pending or failed (<see cref="IdeParseResult.UdcRulesPending"/>,
        /// <see cref="IdeParseResult.UdcRulesFailure"/>) gives unbuilt rules: <see cref="EnsureBuilt"/> builds them, the failure
        /// latch of the key applies. Null when the result has no tree. Never builds.
        /// </summary>
        public static UdcDocumentRules Of(IdeParseResult result)
        {
            var tree = result?.Tokens?.Tree;
            if (tree == null)
            {
                return null;
            }
            return new UdcDocumentRules(tree.Options, tree.FilePath, XsUdcDirectives.Of(tree.Text, tree.DirectiveStarts), tree.UdcRuleSet, tree.Lexer);
        }

        /// <summary>The rules of the tree of <paramref name="view"/> (its directive lines from a walk of the tree); null without a view. Never builds.</summary>
        public static UdcDocumentRules Of(IdeTokenView view)
        {
            var tree = view?.Tree;
            if (tree == null)
            {
                return null;
            }
            return Of(tree, XsUdcDirectives.Walk(tree));
        }

        private static UdcDocumentRules Of(XsSyntaxTree tree, IReadOnlyList<int> directiveStarts)
            => new UdcDocumentRules(tree.Options, tree.FilePath, XsUdcDirectives.Of(tree.Text, directiveStarts), tree.Lexer);

        /// <summary>The rule set is there: <see cref="Match"/> can run.</summary>
        public bool IsBuilt => Volatile.Read(ref _set) != null;

        /// <summary>The rule set, null when it is not built (tests).</summary>
        internal XsUdcRuleSet RuleSet => Volatile.Read(ref _set);

        /// <summary>
        /// The exception of a build of this instance that threw (<see cref="EnsureBuilt"/>); null when none threw. Once set, the
        /// rules stay unbuilt: the next version (a new instance) builds again.
        /// </summary>
        public Exception BuildFailure => Volatile.Read(ref _failure);

        /// <summary>
        /// Builds the rule set when it is not there (synchronously; a parallel build of the same key is waited for). An exception of
        /// the build reaches the caller, and the rules stay unbuilt. The exception is remembered
        /// (<see cref="BuildFailure"/>), and every later call rethrows it without building again, so the one-line lexes of a
        /// version (the UI thread, one per line of a Format Document) do not repeat a failing build.
        /// </summary>
        public UdcBuildInfo EnsureBuilt()
        {
            if (IsBuilt)
            {
                return new UdcBuildInfo(false, false, 0);
            }
            var failure = BuildFailure;
            if (failure != null)
            {
                ExceptionDispatchInfo.Capture(failure).Throw();
            }
            var watch = Stopwatch.StartNew();
            XsUdcRuleSet set;
            bool built;
            bool headerBuilt;
            try
            {
                var fault = FaultForTests?.Invoke("build", _path);
                if (fault != null)
                {
                    throw fault;
                }
                set = XsUdcRuleSets.GetOrBuild(_options, _path, _directives, out built, out headerBuilt, _lexer);
            }
            catch (Exception e)
            {
                Interlocked.CompareExchange(ref _failure, e, null);
                throw;
            }
            Interlocked.CompareExchange(ref _set, set, null);
            return new UdcBuildInfo(built, headerBuilt, watch.Elapsed.TotalMilliseconds);
        }

        /// <summary>The number of directive lines of the document.</summary>
        public int DirectiveCount => _directives.Count;

        /// <summary>
        /// Diagnostics (colorseam lexline.file-rules): the files of the standard header layer the rules were built on (the
        /// standard header and its includes, as the build resolved them; the name of an embedded header); empty when the rules are
        /// not built or there is no standard header (NoStdDef).
        /// </summary>
        public IReadOnlyList<string> HeaderFiles
        {
            get
            {
                var set = RuleSet;
                if (set == null)
                {
                    return Array.Empty<string>();
                }
                // a document without directives gets the header layer itself
                var includes = (set.Header ?? set).Includes;
                var files = new string[includes.Count];
                for (int i = 0; i < files.Length; i++)
                {
                    files[i] = includes[i].Path;
                }
                return files;
            }
        }

        /// <summary>The number of directives whose first line is before the 0 based <paramref name="line"/>: the rule state a statement on that line sees.</summary>
        public int OrdinalAt(int line)
        {
            int low = 0;
            int high = _directives.Count;
            while (low < high)
            {
                int mid = (low + high) / 2;
                if (_directives[mid].FirstLine < line)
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
        /// The tokens of a statement that the rules above its first line match, in start order: <paramref name="statementText"/> is the
        /// text of the statement from the start of its 0 based <paramref name="firstLine"/> (with its ';' continuation lines), at
        /// <paramref name="statementStart"/> in the document. Empty for a directive.
        /// </summary>
        /// <remarks>
        /// The match is a pure function of the rule set (immutable), the directive ordinal, the statement text, the
        /// document's options and path; positions are relative to the statement. So it is kept in the match cache of the rule set
        /// (<see cref="XsUdcMatchCache"/>), which every version of the document with the same directives shares: an unchanged
        /// statement of the next version (a new UdcDocumentRules, a new matcher view) is not lexed and matched again. The parser's
        /// UDC oracle (XsUdcOracle) reads the same cache. The rule locations are those of this instance (an own rule at the
        /// line of its directive in this version).
        /// </remarks>
        /// <exception cref="InvalidOperationException">The rule set is not built (<see cref="EnsureBuilt"/>).</exception>
        public IReadOnlyList<UdcMatch> Match(string statementText, int statementStart, int firstLine)
        {
            var set = Volatile.Read(ref _set) ?? throw new InvalidOperationException("The UDC rules are not built (EnsureBuilt).");
            var fault = FaultForTests?.Invoke("match", _path);
            if (fault != null)
            {
                throw fault;
            }
            if (string.IsNullOrEmpty(statementText))
            {
                return Array.Empty<UdcMatch>();
            }
            var matches = XsUdcMatchCache.Match(set, OrdinalAt(firstLine), statementText, _options, _path, out bool ran, _lexer);
            if (ran)
            {
                Interlocked.Increment(ref s_matchRuns);
            }
            if (matches.Length == 0)
            {
                return Array.Empty<UdcMatch>();
            }
            var result = new UdcMatch[matches.Length];
            for (int i = 0; i < result.Length; i++)
            {
                var m = matches[i];
                result[i] = new UdcMatch(m.Start + statementStart, m.Length, m.OriginalKind, LocationOf(set, m.Rule));
            }
            return result;
        }

        /// <summary>
        /// The location of <paramref name="rule"/>, one per rule: an own rule of the document at the line of its directive in the
        /// current directive list (the cached rule set may come from an earlier version with the directives elsewhere), any other
        /// rule where its first match token is.
        /// </summary>
        private UdcRuleLocation LocationOf(XsUdcRuleSet set, PPRule rule)
        {
            if (_locations.TryGetValue(rule, out var location))
            {
                return location;
            }
            var token = rule.FirstMatchToken;
            var (ordinal, lineOffset) = set.OwnRuleLine(rule);
            if (ordinal > 0 && ordinal <= _directives.Count)
            {
                location = new UdcRuleLocation(string.IsNullOrEmpty(_path) ? token.SourceName : _path,
                    _directives[ordinal - 1].FirstLine + lineOffset + 1, token.Column, token.Text, (int)rule.Type);
            }
            else
            {
                location = new UdcRuleLocation(token?.SourceName, token?.Line ?? 0, token?.Column ?? 0, token?.Text, (int)rule.Type);
            }
            return _locations.GetOrAdd(rule, location);
        }
    }
}
