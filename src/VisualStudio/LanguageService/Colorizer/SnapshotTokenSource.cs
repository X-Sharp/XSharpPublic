//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// No Microsoft.VisualStudio types in this folder: the files are linked into
// the color seam tool.
using System;
using System.Collections.Generic;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>Where a line of a requested snapshot comes from in the snapshot of a base token source.</summary>
    internal readonly struct LineOrigin
    {
        internal LineOrigin(int baseLine, int delta, bool changed)
        {
            BaseLine = baseLine;
            Delta = delta;
            Changed = changed;
        }

        /// <summary>The 0 based line of the base snapshot the line maps to (for a changed line: where its start maps to); -1 for
        /// none (an untranslated version or no base: the line is changed and read as code).</summary>
        internal int BaseLine { get; }

        /// <summary>Start of the line minus the start of <see cref="BaseLine"/>: added to every position of the base line.</summary>
        internal int Delta { get; }

        /// <summary>The line's text is not the base line's text (or the line cannot be followed): it is lexed alone.</summary>
        internal bool Changed { get; }
    }

    /// <summary>
    /// The lines of the requested snapshot and their origin in the snapshot of the base source (VS-free view of
    /// SnapshotLines, Classifier folder). Line numbers 0 based.
    /// </summary>
    internal interface ISnapshotLines
    {
        int Version { get; }
        int LineCount { get; }
        int LineStart(int line);
        /// <summary>The text of the line without its line break.</summary>
        string LineText(int line);
        /// <summary>The line that holds <paramref name="position"/> (clamped to the text).</summary>
        int LineOf(int position);
        string GetText(int start, int length);
        LineOrigin Origin(int line);
    }

    /// <summary>
    /// The token seam counters of one classifier: the old-lexer (VSParser) calls for document tokens on the new
    /// path (oldlex, must reach 0; a line lexed alone through the old lexer's source after a switch to it counts here too), the
    /// one-line lexes of lines typed after the installed source (linelex, the seam's call of the base's LexText), and the UDC rule
    /// match of the tree source's one-line lex: its synchronous rule-set builds (udcbuild, their milliseconds) and its
    /// fallbacks without a UDC marking (udcfallback; udcpending, the part whose rules were still being built, is included in it).
    /// Logged cumulatively on the new-parser line. Thread safe.
    /// </summary>
    internal sealed class TokenSeamCounters
    {
        private int _oldLex;
        private int _lineLex;
        private int _udcBuild;
        private double _udcBuildMs;
        private int _udcFallback;
        private int _udcPending;
        private int _exception;

        internal int OldLex => Volatile.Read(ref _oldLex);

        internal int LineLex => Volatile.Read(ref _lineLex);

        internal void CountOldLex() => Interlocked.Increment(ref _oldLex);

        internal void CountLineLex() => Interlocked.Increment(ref _lineLex);

        /// <summary>The synchronous UDC rule-set builds (UdcDocumentRules.EnsureBuilt) of a one-line lex.</summary>
        internal int UdcBuild => Volatile.Read(ref _udcBuild);

        /// <summary>The milliseconds of the <see cref="UdcBuild"/> builds, summed.</summary>
        internal double UdcBuildMs => Volatile.Read(ref _udcBuildMs);

        internal void CountUdcBuild(double ms)
        {
            Interlocked.Increment(ref _udcBuild);
            double initial;
            do
            {
                initial = Volatile.Read(ref _udcBuildMs);
            }
            while (Interlocked.CompareExchange(ref _udcBuildMs, initial + ms, initial) != initial);
        }

        /// <summary>The one-line lexes that marked no UDC keyword because the rule match was not available (no word list).</summary>
        internal int UdcFallback => Volatile.Read(ref _udcFallback);

        /// <summary>The part of <see cref="UdcFallback"/> whose rules were still being built.</summary>
        internal int UdcPending => Volatile.Read(ref _udcPending);

        /// <summary>Counts a fallback without a UDC marking; <paramref name="pending"/> (the rules were still being built) counts both.</summary>
        internal void CountUdcFallback(bool pending)
        {
            Interlocked.Increment(ref _udcFallback);
            if (pending)
                Interlocked.Increment(ref _udcPending);
        }

        /// <summary>True for the first call only: an exception of a base source is logged once per classifier.</summary>
        internal bool FirstException() => Interlocked.Exchange(ref _exception, 1) == 0;

        private static int s_bridgeLex;

        /// <summary>
        /// The whole-file lexes of the token bridge (TokenBridge.Lex: the new path's token list that replaces the old
        /// XDocument.Tokens lex for Find All References, signature help and lookup), process wide (not per classifier: the
        /// bridge runs for files without an editor buffer too).
        /// </summary>
        internal static int BridgeLex => Volatile.Read(ref s_bridgeLex);

        internal static void CountBridgeLex() => Interlocked.Increment(ref s_bridgeLex);

        private static int s_lexOnly;

        /// <summary>
        /// No old-lexer fallback: the versions and files served by the lexer-only source of the new lexer because the
        /// new parser failed on them (TreeTokenSource.LexOnly: the bridge's whole-file list of a crashed parse, the classifier's
        /// failed versions), process wide like <see cref="BridgeLex"/>; the classifier's log field lexonly=.
        /// </summary>
        internal static int LexOnly => Volatile.Read(ref s_lexOnly);

        internal static void CountLexOnly() => Interlocked.Increment(ref s_lexOnly);
    }

    /// <summary>
    /// The oldlex hook of one document (XDocument). Unset (the old path, option off) a read counts
    /// nothing; set by the classifier on the new path, every read of a document-token accessor calls the counter
    /// (TokenSeamCounters.CountOldLex), and the first counted read of the document logs its caller (the frame outside the
    /// frames <c>skip</c> names), as the caller probe of the lazy whole-file lex does. Thread safe.
    /// </summary>
    internal sealed class OldLexProbe
    {
        private readonly Func<System.Reflection.MethodBase, bool> _skip;
        private readonly Action<string> _log;
        private Action _counter;
        private int _logged;

        /// <param name="skip">The frames that are not the caller (the document, the token seam).</param>
        /// <param name="log">Writes the line of the first counted read.</param>
        internal OldLexProbe(Func<System.Reflection.MethodBase, bool> skip, Action<string> log)
        {
            _skip = skip;
            _log = log;
        }

        /// <summary>The counter is set: the document is on the new path.</summary>
        internal bool IsSet => Volatile.Read(ref _counter) != null;

        /// <summary>Sets the counter (the new path) or, with null, clears it (the old path). The first-read log stays once per probe.</summary>
        internal void Set(Action counter) => Volatile.Write(ref _counter, counter);

        /// <summary>Counts a read of <paramref name="accessor"/> when the counter is set; true when it was counted.</summary>
        internal bool Count(string accessor)
        {
            var counter = Volatile.Read(ref _counter);
            if (counter == null)
                return false;
            counter();
            if (Interlocked.Exchange(ref _logged, 1) == 0)
            {
                var caller = FirstCaller(new System.Diagnostics.StackTrace(1, false), _skip);
                _log?.Invoke("XSharpClassifier.Colors oldlex first read accessor=" + accessor + " caller=" + caller +
                    " tid=" + Environment.CurrentManagedThreadId.ToString(System.Globalization.CultureInfo.InvariantCulture));
            }
            return true;
        }

        /// <summary>
        /// The first frame of <paramref name="trace"/> that <paramref name="skip"/> does not skip, as "Type.Method"; "?" for none.
        /// The lazy whole-file lex logs its caller with it too.
        /// </summary>
        internal static string FirstCaller(System.Diagnostics.StackTrace trace, Func<System.Reflection.MethodBase, bool> skip)
        {
            for (int i = 0; i < trace.FrameCount; i++)
            {
                var method = trace.GetFrame(i)?.GetMethod();
                if (method == null || (skip != null && skip(method)))
                    continue;
                return method.DeclaringType?.FullName + "." + method.Name;
            }
            return "?";
        }

        /// <summary>True when <paramref name="method"/> is declared in <paramref name="type"/> or a type nested in it (lambdas).</summary>
        internal static bool IsDeclaredIn(System.Reflection.MethodBase method, Type type)
        {
            for (var declaring = method?.DeclaringType; declaring != null; declaring = declaring.DeclaringType)
            {
                if (declaring == type)
                    return true;
            }
            return false;
        }
    }

    /// <summary>
    /// The token source of one snapshot for the consumers: a base source (the installed source of the same or an
    /// older version) read through the origin of every line. Same version: the base as it is (on the old path the classifier's
    /// own token objects). Otherwise per line: unchanged, the base line's tokens and pieces with their positions shifted by
    /// <see cref="LineOrigin.Delta"/>, Line renumbered and clipped to the line (a piece over several lines, e.g. a block
    /// comment, gives each unchanged line its own part); changed, the line text lexed alone (counted as linelex).
    /// <para>An exception of the base (a bug of the tree source) is logged once and that call lexes the line alone with
    /// the fallback lexer (counted as oldlex; as linelex when it is the new lexer, fallbackIsOld false). Immutable; nothing is cached, so a consumer must not keep it across calls.</para>
    /// </summary>
    internal sealed class SnapshotTokenSource : IXsTokenSource
    {
        private readonly IXsTokenSource _base;
        private readonly ISnapshotLines _lines;
        private readonly LineLexer _lineLexer;
        private readonly LineLexer _fallbackLexer;
        private readonly Func<int, bool> _isContinued;
        private readonly TokenSeamCounters _counters;
        private readonly Action<Exception> _log;
        private readonly bool _same;    // the requested snapshot is the base's version: every call goes to the base
        private int _logged;            // without counters: logged once per source

        /// <param name="baseSource">The installed source the lines are read from.</param>
        /// <param name="lines">The requested snapshot's lines and their origin in the base's snapshot.</param>
        /// <param name="lineLexer">The one-line lex of a changed line (the base's LexText on the new path, B6).</param>
        /// <param name="fallbackLexer">The one-line lex of a line after an exception of the base (XDocument.LexLineAlone).</param>
        /// <param name="isContinued">The line continuation rule of LineTokens(line, true) (XDocument.HasLineState(IsContinued)).</param>
        /// <param name="counters">The classifier's counters; null on the old path (nothing is counted).</param>
        /// <param name="log">Logs the first exception of the base.</param>
        /// <param name="lineLexIsOld"><paramref name="lineLexer"/> is the old lexer (the base is no tree source, e.g. the
        /// LexerTokenSource after a switch to the old lexer): a line lexed alone counts as oldlex instead of linelex.</param>
        /// <param name="fallbackIsOld">No old-lexer fallback (F4): <paramref name="fallbackLexer"/> is the old lexer
        /// (XDocument.LexLineAlone), a fallback lex counts as oldlex; false (the lexer-only source's line lex, the new lexer): as
        /// linelex.</param>
        internal SnapshotTokenSource(IXsTokenSource baseSource, ISnapshotLines lines, LineLexer lineLexer, LineLexer fallbackLexer,
            Func<int, bool> isContinued, TokenSeamCounters counters, Action<Exception> log, bool lineLexIsOld = false, bool fallbackIsOld = true)
        {
            _base = baseSource ?? throw new ArgumentNullException(nameof(baseSource));
            _lines = lines ?? throw new ArgumentNullException(nameof(lines));
            _lineLexer = lineLexer ?? throw new ArgumentNullException(nameof(lineLexer));
            _fallbackLexer = fallbackLexer ?? lineLexer;
            _isContinued = isContinued;
            _counters = counters;
            _log = log;
            _lineLexIsOld = lineLexIsOld;
            _fallbackIsOld = fallbackIsOld;
            _same = lines.Version == baseSource.Version && lines.LineCount == baseSource.LineCount;
        }

        private readonly bool _lineLexIsOld;
        private readonly bool _fallbackIsOld;

        /// <summary>
        /// The old path's source of <paramref name="lines"/> (XDocument.OldPathTokenSource): over <paramref name="installed"/>, the
        /// document's LexerTokenSource; without one over <paramref name="cachedLine"/>, the document's per-line lists of the
        /// requested version (null when it is not the document's version: every line lexed alone). Nothing counted.
        /// </summary>
        internal static SnapshotTokenSource OldPath(LexerTokenSource installed, ISnapshotLines lines, Func<int, IList<IToken>> cachedLine,
            LineLexer lexer, Func<int, bool> isContinued, Action<Exception> log)
        {
            IXsTokenSource baseSource = installed;
            if (baseSource == null)
            {
                // the same version without an installed source: the document's per-line lists, as before the token sources
                baseSource = cachedLine != null
                    ? (IXsTokenSource)new LineListTokenSource(lines, cachedLine, lexer, isContinued)
                    : new LexerTokenSource(null, null, -1, lexer);
            }
            return new SnapshotTokenSource(baseSource, lines, lexer, lexer, isContinued, null, log);
        }

        public int Version => _lines.Version;

        public int LineCount => _lines.LineCount;

        public string GetText(int start, int length) => _lines.GetText(start, length);

        public int LineOf(int position) => _lines.LineOf(position);

        public int LineStart(int line) => _lines.LineStart(line);

        /// <summary>As the base: the old path's tokens are shared objects, a translated line of it gives copies.</summary>
        public bool CopiesTokens => _base.CopiesTokens;

        public XsToken TokenAt(int position)
        {
            bool fallback = false;
            if (_same)
            {
                try
                {
                    return _base.TokenAt(position);
                }
                catch (Exception e)
                {
                    Report(e);
                    fallback = true;
                }
            }
            // the last piece that starts at or before the position, on its line or an earlier one
            for (int line = LineOf(position); line >= 0; line--)
            {
                var pieces = fallback ? PiecesOf(FallbackLex(line)) : TokensOnLine(line, false);
                bool found = false;
                XsToken result = default;
                for (int i = 0; i < pieces.Count; i++)
                {
                    if (pieces[i].Start > position)
                        break;
                    result = pieces[i];
                    found = true;
                }
                if (found)
                    return result;
            }
            return default;
        }

        public IReadOnlyList<XsToken> TokensOnLine(int line, bool withContinuation)
        {
            if (line < 0 || line >= LineCount)
                return Array.Empty<XsToken>();
            if (withContinuation && !_same)
            {
                var all = new List<XsToken>(TokensOnLine(line, false));
                for (int next = line + 1; next < LineCount && IsContinued(next); next++)
                    all.AddRange(TokensOnLine(next, false));
                return all;
            }
            try
            {
                if (_same)
                    return _base.TokensOnLine(line, withContinuation);
                if (TryUnchanged(line, out var origin))
                    return Clip(_base.TokensOnLine(origin.BaseLine, false), origin);
                var text = _lines.LineText(line);
                if (text.Length == 0)
                    return Array.Empty<XsToken>();
                var tokens = _lineLexer(text, _lines.LineStart(line), line);
                CountLineLex();
                return PiecesOf(tokens);
            }
            catch (Exception e)
            {
                Report(e);
                return PiecesOf(FallbackLex(line));
            }
        }

        public IList<IToken> LineTokens(int line, bool withContinuation)
        {
            if (withContinuation)
            {
                // the rule of XDocument.GetTokensInLineAndFollowing: the next lines while their line state says IsContinued
                var result = new List<IToken>(LineTokens(line, false));
                for (int next = line + 1; next < LineCount && IsContinued(next); next++)
                    result.AddRange(LineTokens(next, false));
                return result;
            }
            if (line < 0 || line >= LineCount || _lines.LineText(line).Length == 0)
                return new List<IToken>();
            try
            {
                if (_same)
                    return _base.LineTokens(line, false);
                if (TryUnchanged(line, out var origin))
                    return Shifted(_base.LineTokens(origin.BaseLine, false), origin, line);
                var tokens = _lineLexer(_lines.LineText(line), _lines.LineStart(line), line);
                CountLineLex();
                return tokens;
            }
            catch (Exception e)
            {
                Report(e);
                return FallbackLex(line);
            }
        }

        public IList<IToken> LexText(string lineText, int lineStart, int line)
        {
            try
            {
                var tokens = _lineLexer(lineText, lineStart, line);
                CountLineLex();
                return tokens;
            }
            catch (Exception e)
            {
                Report(e);
                return Fallback(lineText, lineStart, line);
            }
        }

        /// <summary>
        /// The base line's answer; for a changed line too (a line typed inside a block comment or an excluded branch stays
        /// non-code until the reparse), unless its new text contains '#', "/*", "*/" or ENDTEXT, which may end or open such a
        /// region: then false (the line is read as code).
        /// </summary>
        public bool IsNonCodeLine(int line)
        {
            if (line < 0 || line >= LineCount)
                return false;
            try
            {
                if (_same)
                    return _base.IsNonCodeLine(line);
                var origin = _lines.Origin(line);
                if (origin.BaseLine < 0 || origin.BaseLine >= _base.LineCount)
                    return false;
                if (origin.Changed && MayChangeRegions(_lines.LineText(line)))
                    return false;
                return _base.IsNonCodeLine(origin.BaseLine);
            }
            catch (Exception e)
            {
                Report(e);
                return false;
            }
        }

        public IList<IToken> LexLine(int line)
        {
            if (line < 0 || line >= LineCount)
                return new List<IToken>();
            if (IsNonCodeLine(line))
                return null;
            var text = _lines.LineText(line);
            if (text.Length == 0)
                return new List<IToken>();
            return LexText(text, _lines.LineStart(line), line);
        }

        private bool IsContinued(int line) => _isContinued != null && _isContinued(line);

        /// <summary>A line lexed alone: linelex, or oldlex when the one-line lex is the old lexer (lineLexIsOld).</summary>
        private void CountLineLex()
        {
            if (_lineLexIsOld)
                _counters?.CountOldLex();
            else
                _counters?.CountLineLex();
        }

        /// <summary>True when <paramref name="line"/> is unchanged and its base line exists.</summary>
        private bool TryUnchanged(int line, out LineOrigin origin)
        {
            origin = _lines.Origin(line);
            return !origin.Changed && origin.BaseLine >= 0 && origin.BaseLine < _base.LineCount;
        }

        /// <summary>The end (exclusive, base positions) of the base line incl. its line break; int.MaxValue for the last line.</summary>
        private int BaseLineEnd(int baseLine)
            => baseLine + 1 < _base.LineCount ? _base.LineStart(baseLine + 1) : int.MaxValue;

        /// <summary>The base pieces of an unchanged line: clipped to the base line, then shifted.</summary>
        private IReadOnlyList<XsToken> Clip(IReadOnlyList<XsToken> pieces, LineOrigin origin)
        {
            int lineStart = _base.LineStart(origin.BaseLine);
            int lineEnd = BaseLineEnd(origin.BaseLine);
            var result = new XsToken[pieces.Count];
            for (int i = 0; i < pieces.Count; i++)
            {
                var piece = pieces[i];
                int start = Math.Max(piece.Start, lineStart);
                int end = Math.Max(start, Math.Min(piece.End, lineEnd));
                result[i] = new XsToken(piece.Kind, start + origin.Delta, end - start, piece.Role, piece.IsUdcKeyword, piece.OriginalKind);
            }
            return result;
        }

        /// <summary>
        /// The base tokens of an unchanged line, shifted, renumbered (Line = <paramref name="line"/> + 1) and clipped to the base
        /// line. The tokens of a copying base are fresh and changed in place; the shared tokens of the old path are copied.
        /// </summary>
        private IList<IToken> Shifted(IList<IToken> tokens, LineOrigin origin, int line)
        {
            int lineEnd = BaseLineEnd(origin.BaseLine);
            bool copy = !_base.CopiesTokens;
            var result = new List<IToken>(tokens.Count);
            for (int i = 0; i < tokens.Count; i++)
            {
                var token = tokens[i];
                var moved = copy || !(token is XSharpToken) ? SyntheticTokens.Copy(token) : (XSharpToken)token;
                string clippedText = null;
                int clippedStop = -1;
                if (token.StopIndex >= lineEnd)
                {
                    clippedStop = lineEnd - 1 + origin.Delta;
                    int start = token.StartIndex + origin.Delta;
                    clippedText = _lines.GetText(start, clippedStop - start + 1);
                }
                SyntheticTokens.Move(moved, origin.Delta, line, clippedStop, clippedText);
                result.Add(moved);
            }
            return result;
        }

        /// <summary>The fallback lex of the line (after an exception of the base), counted as oldlex (linelex when the fallback
        /// lexer is the new lexer: fallbackIsOld false).</summary>
        private IList<IToken> FallbackLex(int line)
        {
            if (line < 0 || line >= LineCount)
                return new List<IToken>();
            var text = _lines.LineText(line);
            if (text.Length == 0)
                return new List<IToken>();
            return Fallback(text, _lines.LineStart(line), line);
        }

        private IList<IToken> Fallback(string text, int lineStart, int line)
        {
            if (_fallbackIsOld)
                _counters?.CountOldLex();
            else
                _counters?.CountLineLex();
            try
            {
                return _fallbackLexer(text, lineStart, line) ?? new List<IToken>();
            }
            catch (Exception e)
            {
                Report(e);
                return new List<IToken>();
            }
        }

        /// <summary>Logs the first exception (per classifier through the counters, else per source).</summary>
        private void Report(Exception e)
        {
            bool first = _counters != null ? _counters.FirstException() : Interlocked.Exchange(ref _logged, 1) == 0;
            if (first)
                _log?.Invoke(e);
        }

        private static bool MayChangeRegions(string text)
        {
            return text.IndexOf('#') >= 0
                || text.IndexOf("/*", StringComparison.Ordinal) >= 0
                || text.IndexOf("*/", StringComparison.Ordinal) >= 0
                || text.IndexOf("ENDTEXT", StringComparison.OrdinalIgnoreCase) >= 0;
        }

        /// <summary>The pieces of a line lexed alone; roles as LexerTokenSource's table (channel first, then the token type).</summary>
        internal static IReadOnlyList<XsToken> PiecesOf(IList<IToken> tokens)
        {
            if (tokens == null || tokens.Count == 0)
                return Array.Empty<XsToken>();
            var result = new XsToken[tokens.Count];
            for (int i = 0; i < tokens.Count; i++)
            {
                var t = tokens[i];
                int type = t.Type;
                int length = t.StopIndex - t.StartIndex + 1;
                bool udc = type == XSharpLexer.UDC_KEYWORD;
                int originalKind = udc && t is XSharpToken xt ? xt.Original.Type : type;
                result[i] = new XsToken(type, t.StartIndex, length < 0 ? 0 : length, RoleOf(t), udc, originalKind);
            }
            return result;
        }

        private static XsTokenRole RoleOf(IToken t)
        {
            switch (t.Channel)
            {
                case XSharpLexer.PREPROCESSORCHANNEL:
                    return XsTokenRole.Preprocessor;
                case XSharpLexer.DEFOUTCHANNEL:
                    return XsTokenRole.Excluded;
                case XSharpLexer.XMLDOCCHANNEL:
                    return XsTokenRole.DocComment;
            }
            switch (t.Type)
            {
                case XSharpLexer.LINE_CONT:
                case XSharpLexer.LINE_CONT_OLD:
                    return XsTokenRole.LineContinuation;
                case XSharpLexer.WS:
                case XSharpLexer.NL:
                    return IsLineBreakOnly(t.Text) ? XsTokenRole.EndOfLine : XsTokenRole.Whitespace;
            }
            if (t.Channel == XSharpLexer.Hidden)
                return XSharpLexer.IsComment(t.Type) ? XsTokenRole.Comment : XsTokenRole.Whitespace;
            return XsTokenRole.Code;
        }

        private static bool IsLineBreakOnly(string text)
        {
            if (string.IsNullOrEmpty(text))
                return false;
            foreach (char ch in text)
            {
                if (ch != '\r' && ch != '\n')
                    return false;
            }
            return true;
        }
    }

    /// <summary>
    /// The old path's base for the document's own version when the document has per-line lists (SetTokens) but
    /// no LexerTokenSource (SetTokenSource), e.g. Find All References' private documents: the lists as they are, as
    /// XDocument.TokensInSingleLine returned them before the token sources. A line whose list is gone (the lookup gives null: the document
    /// moved to another version) is lexed alone. Every line is code (B2). Reads the document per call, keeps nothing.
    /// </summary>
    internal sealed class LineListTokenSource : IXsTokenSource
    {
        private readonly ISnapshotLines _lines;
        private readonly Func<int, IList<IToken>> _cachedLine;
        private readonly LineLexer _lexer;
        private readonly Func<int, bool> _isContinued;

        /// <param name="lines">The lines of the document's version.</param>
        /// <param name="cachedLine">A copy of the document's list of a line (empty without one); null when the version is gone.</param>
        /// <param name="lexer">The one-line lex of a line without its list (XDocument.LexLineAlone).</param>
        /// <param name="isContinued">The line continuation rule (XDocument.HasLineState(IsContinued)).</param>
        internal LineListTokenSource(ISnapshotLines lines, Func<int, IList<IToken>> cachedLine, LineLexer lexer, Func<int, bool> isContinued)
        {
            _lines = lines ?? throw new ArgumentNullException(nameof(lines));
            _cachedLine = cachedLine ?? throw new ArgumentNullException(nameof(cachedLine));
            _lexer = lexer ?? throw new ArgumentNullException(nameof(lexer));
            _isContinued = isContinued;
        }

        public int Version => _lines.Version;

        public int LineCount => _lines.LineCount;

        public string GetText(int start, int length) => _lines.GetText(start, length);

        public int LineOf(int position) => _lines.LineOf(position);

        public int LineStart(int line) => _lines.LineStart(line);

        /// <summary>The document's own token objects, shared as before.</summary>
        public bool CopiesTokens => false;

        public XsToken TokenAt(int position)
        {
            // the last piece that starts at or before the position, on its line or an earlier one
            for (int line = LineOf(position); line >= 0; line--)
            {
                var pieces = TokensOnLine(line, false);
                bool found = false;
                XsToken result = default;
                for (int i = 0; i < pieces.Count; i++)
                {
                    if (pieces[i].Start > position)
                        break;
                    result = pieces[i];
                    found = true;
                }
                if (found)
                    return result;
            }
            return default;
        }

        public IReadOnlyList<XsToken> TokensOnLine(int line, bool withContinuation)
        {
            if (line < 0 || line >= LineCount)
                return Array.Empty<XsToken>();
            if (!withContinuation)
                return SnapshotTokenSource.PiecesOf(LineTokens(line, false));
            var all = new List<XsToken>(TokensOnLine(line, false));
            for (int next = line + 1; next < LineCount && IsContinued(next); next++)
                all.AddRange(TokensOnLine(next, false));
            return all;
        }

        public IList<IToken> LineTokens(int line, bool withContinuation)
        {
            if (withContinuation)
            {
                var result = new List<IToken>(LineTokens(line, false));
                for (int next = line + 1; next < LineCount && IsContinued(next); next++)
                    result.AddRange(LineTokens(next, false));
                return result;
            }
            if (line < 0 || line >= LineCount)
                return new List<IToken>();
            var text = _lines.LineText(line);
            if (text.Length == 0)
                return new List<IToken>();
            var cached = _cachedLine(line);
            if (cached != null)
                return new List<IToken>(cached);
            return _lexer(text, _lines.LineStart(line), line);
        }

        public IList<IToken> LexText(string lineText, int lineStart, int line) => _lexer(lineText, lineStart, line);

        /// <summary>The old path reads every line as code (B2).</summary>
        public bool IsNonCodeLine(int line) => false;

        public IList<IToken> LexLine(int line)
        {
            if (line < 0 || line >= LineCount)
                return new List<IToken>();
            var text = _lines.LineText(line);
            if (text.Length == 0)
                return new List<IToken>();
            return LexText(text, _lines.LineStart(line), line);
        }

        private bool IsContinued(int line) => _isContinued != null && _isContinued(line);
    }
}
