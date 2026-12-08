//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Threading;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Ide;

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>
    /// The token source of the new path: a thin wrapper around the <see cref="IdeTokenView"/> of one parse
    /// result (one immutable tree). Role and kind come 1:1 from the view's pieces (<see cref="IdeTokenPiece"/>), which mirror the
    /// table of LexerTokenSource (rulings P4, P4a); the color seam (XsParserBaseline colorseam) checks that both sources give the
    /// colorizer core the same colors, line flags and lexer regions.
    /// <para>The ONLY file of this folder that references XSharp.Syntax.Ide: with the new-parser option off nothing may
    /// instantiate it (or name it in a method that runs then), so that the assembly stays unloaded (classifier's _ideGate
    /// comment). Immutable; the converted pieces of a line are cached on first use (a race converts twice, equal results).</para>
    /// <para>The UDC keywords of the colors come from the matcher (a view WithUdcRules) when the document's rules are
    /// built at construction; otherwise the source is pending: no UDC keyword (no word list), each painted line (NotePainted) recorded
    /// (PendingLines) and counted once as udcpending, until the classifier swaps in the source StartUdcBuild delivers.</para>
    /// </summary>
    internal sealed class TreeTokenSource : IXsTokenSource
    {
        private const char ByteOrderMark = (char)0xFEFF;
        private readonly IdeTokenView _view;
        private readonly string _text;
        private readonly int _version;
        private XsToken[][] _lines;     // the converted pieces of TokensOnLine(line, false), array created on first use

        /// <param name="view">The token view of the parse result of <paramref name="text"/> (IdeParseResult.Tokens). A
        /// plain view is wrapped here (<see cref="IdeTokenView.WithUdcRules"/>) when <paramref name="rules"/> are built; a view
        /// WithUdcRules is taken as it is.</param>
        /// <param name="text">The text the tree was parsed from (for GetText).</param>
        /// <param name="rules">The UDC rules of the parse result (UdcDocumentRules.Of); when given, <see cref="LexText"/>
        /// marks UDC keywords by their match (see there), and the colors too once they are built: built now, the matcher
        /// view; not built yet, the source is pending (<see cref="PendingLines"/>, <see cref="StartUdcBuild"/>). Null: no UDC
        /// keyword is marked (no word list).</param>
        /// <param name="counters">The classifier's counters (udcbuild, udcfallback, udcpending); null: nothing counted.</param>
        /// <param name="onSyncBuild">Called after a synchronous build of <paramref name="rules"/> in <see cref="LexText"/>.</param>
        /// <param name="log">Logs the first exception of the rule build or match of this source.</param>
        /// <param name="lexOnly">The view is a lexer-only view (<see cref="LexOnly"/>, <see cref="IsLexOnly"/>).</param>
        internal TreeTokenSource(IdeTokenView view, string text, int version, UdcDocumentRules rules = null, TokenSeamCounters counters = null,
            Action<UdcBuildInfo> onSyncBuild = null, Action<Exception> log = null, bool lexOnly = false)
        {
            _givenView = view ?? throw new ArgumentNullException(nameof(view));
            _text = text ?? string.Empty;
            _version = version;
            _rules = rules;
            _counters = counters;
            _onSyncBuild = onSyncBuild;
            _log = log;
            _lexOnly = lexOnly;
            // read once: a build that ends between two reads must leave the source either wrapped or pending
            bool built = rules != null && rules.IsBuilt;
            _view = built && !view.HasUdcRules ? view.WithUdcRules(rules, OnFallback) : view;
            if (rules != null && !built)
            {
                _pendingLines = new ConcurrentDictionary<int, byte>();
            }
        }

        private readonly IdeTokenView _givenView;   // the view as given (the base of the source StartUdcBuild delivers)
        private readonly UdcDocumentRules _rules;
        private readonly TokenSeamCounters _counters;
        private readonly Action<UdcBuildInfo> _onSyncBuild;
        private readonly Action<Exception> _log;
        private int _logged;            // the first exception of the UDC rules is logged once per source
        // the lines painted while the source is pending (its rules were not built at construction), null otherwise
        private readonly ConcurrentDictionary<int, byte> _pendingLines;
        private int _buildStarted;      // StartUdcBuild runs once per source
        private readonly bool _lexOnly;

        public int Version => _version;

        /// <summary>
        /// No old-lexer fallback: the source is over a lexer-only view (<see cref="LexOnly"/>: the new lexer alone, no
        /// parse), the colors of a version the new parser failed on. False on a source of a parse result.
        /// </summary>
        internal bool IsLexOnly => _lexOnly;

        /// <summary>The view the pieces come from (tests).</summary>
        internal IdeTokenView View => _view;

        /// <summary>The UDC keywords of the colors come from the matcher (a view WithUdcRules).</summary>
        internal bool HasUdcRules => _view.HasUdcRules;

        /// <summary>
        /// The source's rules were not built at its construction; its colors mark no UDC keyword (no word list) until
        /// <see cref="StartUdcBuild"/> delivers the source of the same version on the matcher view.
        /// </summary>
        internal bool IsUdcPending => _pendingLines != null;

        /// <summary>
        /// The 0 based lines painted (<see cref="NotePainted"/>) from a pending source (<see cref="IsUdcPending"/>), in line
        /// order: the lines whose colors to repaint when the matcher source arrives. Empty on any other source. Thread safe.
        /// </summary>
        internal IReadOnlyList<int> PendingLines
        {
            get
            {
                if (_pendingLines == null)
                    return Array.Empty<int>();
                var lines = new List<int>(_pendingLines.Keys);
                lines.Sort();
                return lines;
            }
        }

        /// <summary>
        /// On a pending source (<see cref="IsUdcPending"/>, once per source), builds the rules on a thread-pool thread
        /// (UdcDocumentRules.EnsureBuilt), then calls <paramref name="onBuilt"/> there with a new source of the same view, text,
        /// version, rules, counters and callbacks, which is on the matcher view. An exception (the build, <paramref name="onBuilt"/>)
        /// never escapes: counted as one udcfallback, the first exception of the source logged. Not counted as udcbuild (a
        /// synchronous build of a one-line lex). Nothing on any other source.
        /// </summary>
        internal void StartUdcBuild(Action<TreeTokenSource> onBuilt)
        {
            if (_pendingLines == null || onBuilt == null || Interlocked.Exchange(ref _buildStarted, 1) != 0)
                return;
            Task.Run(() =>
            {
                try
                {
                    _rules.EnsureBuilt();
                    onBuilt(new TreeTokenSource(_givenView, _text, _version, _rules, _counters, _onSyncBuild, _log, _lexOnly));
                }
                catch (Exception e)
                {
                    OnFallback(e);
                }
            });
        }

        /// <summary>
        /// The classifier paints <paramref name="firstLine"/>..
        /// <paramref name="lastLine"/> from this source (GetSourceClassificationSpans, called before the colors are read). On a
        /// pending source each line is recorded for the repaint (<see cref="PendingLines"/>), and the first time while the rules
        /// are not built it is counted as udcpending. Other reads (the region walk, line flags, the identifier index) are no
        /// paint and record nothing. Nothing on any other source. Thread safe.
        /// </summary>
        internal void NotePainted(int firstLine, int lastLine)
        {
            if (_pendingLines == null)
                return;
            bool notBuilt = !_rules.IsBuilt;
            int first = Math.Max(firstLine, 0);
            int last = Math.Min(lastLine, _view.LineCount - 1);
            for (int line = first; line <= last; line++)
            {
                if (_pendingLines.TryAdd(line, 0) && notBuilt)
                    _counters?.CountUdcFallback(true);
            }
        }

        public int LineCount => _view.LineCount;

        /// <summary>The source text of the range. Unlike LexerTokenSource (IToken.Text) no lexer rewriting of the text.</summary>
        public string GetText(int start, int length)
        {
            start = Clamp(start, 0, _text.Length);
            length = Clamp(length, 0, _text.Length - start);
            return _text.Substring(start, length);
        }

        public XsToken TokenAt(int position) => Convert(_view.PieceAt(position));

        public IReadOnlyList<XsToken> TokensOnLine(int line, bool withContinuation)
        {
            if (line < 0 || line >= _view.LineCount)
                return Array.Empty<XsToken>();
            if (withContinuation)
                return ConvertAll(_view.PiecesOnLine(line, true));
            // read before the conversion (a build that ends during it must not let an unmarked line be kept)
            bool notBuilt = _pendingLines != null && !_rules.IsBuilt;
            var lines = Volatile.Read(ref _lines);
            if (lines == null)
            {
                Interlocked.CompareExchange(ref _lines, new XsToken[_view.LineCount][], null);
                lines = _lines;
            }
            var pieces = Volatile.Read(ref lines[line]);
            if (pieces == null)
            {
                pieces = ConvertAll(_view.PiecesOnLine(line, false));
                // a view WithUdcRules over rules not built yet gives unmarked pieces for now (not kept by the view): not kept here
                if (!(notBuilt && _view.HasUdcRules))
                    Volatile.Write(ref lines[line], pieces);
            }
            return pieces;
        }

        public int LineOf(int position) => _view.LineOf(position);

        public int LineStart(int line) => _view.LineStart(line);

        /// <summary>New XSharpTokens (<see cref="SyntheticTokens"/>) for the pieces that start on the line, per call. A zero width
        /// piece other than the EOS and the EOF at the end of the text (the tree's omitted expression token, e.g. "{ |x|, x }")
        /// is left out: the old lexer has no such token. The tree's ">>" (RSHIFT, joined by the parser) is the old lexer's two GT
        /// tokens. A byte order mark at the start of a token (inside the text) is left out of the token's text, not of its span,
        /// as the old lexer does. A UDC keyword carries the rule location and type of the view (IdeTokenView.UdcRuleAt: on a
        /// view WithUdcRules), as the old lexer's UDCLocation and UDCType.</summary>
        public IList<IToken> LineTokens(int line, bool withContinuation)
        {
            if (withContinuation)
                return XsTokenExtensions.LineTokensWithContinuation(this, line);
            var tokens = new List<IToken>();
            if (line < 0 || line >= _view.LineCount || LineLength(line) == 0)
                return tokens;
            AddLineTokens(tokens, line);
            return tokens;
        }

        /// <summary>Adds the tokens that start on <paramref name="line"/> (in range) to <paramref name="tokens"/>, as
        /// <see cref="LineTokens"/> without continuation, also for a line of length 0 (its line break: <see cref="WholeFile"/>).</summary>
        private void AddLineTokens(List<IToken> tokens, int line)
        {
            int lineStart = _view.LineStart(line);
            var pieces = TokensOnLine(line, false);
            for (int i = 0; i < pieces.Count; i++)
            {
                var piece = pieces[i];
                // a piece that starts on an earlier line belongs to that line
                if (piece.Start < lineStart
                    || (piece.Length == 0 && piece.Kind != XSharpLexer.EOS && piece.Kind != IdeTokenView.EndOfFileKind))
                {
                    continue;
                }
                if (piece.Kind == XSharpLexer.RSHIFT && piece.Length == 2)
                {
                    // the old lexer's two GT tokens (the parser joins them into the tree's one RSHIFT)
                    for (int c = 0; c < 2; c++)
                    {
                        var gt = new XsToken(XSharpLexer.GT, piece.Start + c, 1, piece.Role, false, XSharpLexer.GT);
                        tokens.Add(SyntheticTokens.Create(gt, ">", line, gt.Start - lineStart));
                    }
                    continue;
                }
                var pieceText = GetText(piece.Start, piece.Length);
                if (pieceText.Length > 1 && pieceText[0] == ByteOrderMark)
                {
                    // the old lexer skips a byte order mark in the token's text and keeps it in the span
                    pieceText = pieceText.Substring(1);
                }
                var rule = piece.IsUdcKeyword ? _view.UdcRuleAt(piece.Start) : null;
                tokens.Add(Create(piece, pieceText, line, piece.Start - lineStart, rule));
            }
        }

        /// <summary>A new token for <paramref name="piece"/>; a UDC keyword with the location and type of <paramref name="rule"/>
        /// (a new rule token per call; null: none, as on a view without rules).</summary>
        private static IToken Create(XsToken piece, string text, int line, int column, UdcRuleLocation rule)
            => rule == null
                ? SyntheticTokens.Create(piece, text, line, column)
                : SyntheticTokens.Create(piece, text, line, column, SyntheticTokens.RuleToken(rule.FileName, rule.Line, rule.Column, rule.Text),
                    (byte)rule.UdcType);

        /// <summary>
        /// The pieces of <see cref="IdeTokenView.LexLine(string, int, int, UdcDocumentRules, Action{Exception})"/> as new
        /// XSharpTokens, text and positions from <paramref name="lineText"/>. With rules a UDC keyword exactly
        /// where a rule of the document matches the line alone, as the preprocessor marks it (a command word whose rule needs more,
        /// ENDIF, NEXT, a variable "total", stays as it is, so its format-on-type case follows its own kind). Rules not built yet:
        /// built here, synchronously (counted, <c>onSyncBuild</c>). A build or match that throws: no UDC keyword for this call
        /// (no word list; counted as udcfallback, the first exception logged). Never the old lexer. A UDC keyword of a match carries its rule location and
        /// type.
        /// </summary>
        public IList<IToken> LexText(string lineText, int lineStart, int line)
        {
            var pieces = _view.LexLine(lineText, lineStart, line, BuiltRules(), OnFallback, out var matches);
            var tokens = new List<IToken>(pieces.Count);
            for (int i = 0; i < pieces.Count; i++)
            {
                var piece = Convert(pieces[i]);
                int column = piece.Start - lineStart;
                var rule = piece.IsUdcKeyword ? RuleOf(matches, piece) : null;
                tokens.Add(Create(piece, lineText.Substring(column, piece.Length), line, column, rule));
            }
            return tokens;
        }

        /// <summary>The rule of the match with the start and length of <paramref name="piece"/>; null without one.</summary>
        private static UdcRuleLocation RuleOf(IReadOnlyList<UdcMatch> matches, XsToken piece)
        {
            if (matches == null)
                return null;
            for (int i = 0; i < matches.Count; i++)
            {
                var match = matches[i];
                if (match.Start == piece.Start && match.Length == piece.Length)
                    return match.Rule;
            }
            return null;
        }

        /// <summary>The rules, built when they are not (synchronously); null without rules or when the build throws.
        /// A build of the rules that threw before (here, in StartUdcBuild or on a source sharing the rules) is not repeated;
        /// the call marks no UDC keyword, counted and logged as the first failure was.</summary>
        private UdcDocumentRules BuiltRules()
        {
            var rules = _rules;
            if (rules == null || rules.IsBuilt)
                return rules;
            var failure = rules.BuildFailure;
            if (failure != null)
            {
                OnFallback(failure);
                return null;
            }
            UdcBuildInfo info;
            try
            {
                info = rules.EnsureBuilt();
            }
            catch (Exception e)
            {
                OnFallback(e);
                return null;
            }
            _counters?.CountUdcBuild(info.Milliseconds);
            _onSyncBuild?.Invoke(info);
            return rules;
        }

        /// <summary>A fallback (no UDC keyword marked): counted, the first exception of this source logged.</summary>
        private void OnFallback(Exception e)
        {
            _counters?.CountUdcFallback(false);
            if (Interlocked.Exchange(ref _logged, 1) == 0)
                _log?.Invoke(e);
        }

        public bool IsNonCodeLine(int line)
        {
            var pieces = TokensOnLine(line, false);
            for (int i = 0; i < pieces.Count; i++)
            {
                var piece = pieces[i];
                if (piece.Role == XsTokenRole.Code && piece.Kind != XSharpLexer.EOS && piece.Kind != IdeTokenView.EndOfFileKind
                    && piece.Kind != XSharpLexer.TEXT_STRING_CONST)
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>Null on a line that is no code in its context ("context wins": a lex of the line alone would read
        /// a line in a block comment, an excluded branch or a text block as code).</summary>
        public IList<IToken> LexLine(int line)
        {
            if (IsNonCodeLine(line))
                return null;
            int start = _view.LineStart(line);
            return LexText(_text.Substring(start, LineLength(line)), start, line);
        }

        public bool CopiesTokens => true;

        private int LineLength(int line)
        {
            int start = _view.LineStart(line);
            int next = line + 1 < _view.LineCount ? _view.LineStart(line + 1) : _text.Length;
            return XsTokenExtensions.LineEnd(_text, start, next) - start;
        }

        private static XsToken[] ConvertAll(IReadOnlyList<IdeTokenPiece> pieces)
        {
            int count = pieces.Count;
            if (count == 0)
                return Array.Empty<XsToken>();
            var result = new XsToken[count];
            for (int i = 0; i < count; i++)
                result[i] = Convert(pieces[i]);
            return result;
        }

        private static XsToken Convert(IdeTokenPiece piece)
            => new XsToken(piece.Kind, piece.Start, piece.Length, RoleOf(piece.Role), piece.IsUdcKeyword, piece.OriginalKind);

        /// <summary>The roles have the same members (IdeTokenRole mirrors XsTokenRole); mapped by name, not by number.</summary>
        private static XsTokenRole RoleOf(IdeTokenRole role)
        {
            switch (role)
            {
                case IdeTokenRole.Code:
                    return XsTokenRole.Code;
                case IdeTokenRole.Whitespace:
                    return XsTokenRole.Whitespace;
                case IdeTokenRole.Comment:
                    return XsTokenRole.Comment;
                case IdeTokenRole.DocComment:
                    return XsTokenRole.DocComment;
                case IdeTokenRole.Preprocessor:
                    return XsTokenRole.Preprocessor;
                case IdeTokenRole.Excluded:
                    return XsTokenRole.Excluded;
                case IdeTokenRole.LineContinuation:
                    return XsTokenRole.LineContinuation;
                case IdeTokenRole.EndOfLine:
                    return XsTokenRole.EndOfLine;
                default:
                    throw new ArgumentOutOfRangeException(nameof(role), role, null);
            }
        }

        /// <summary>
        /// The token bridge: the whole-file token list of <paramref name="text"/> on the new path, in place of the old
        /// whole-file VSParser lex (XDocument.Tokens): a full parse without blocks, locals or unsupported regions (bodies not
        /// skimmed: see there), a source on its UDC rules (UdcDocumentRules.Of: the matcher view when the parse built or found
        /// them; never built here, so inside XsIdeDocument.CachedUdcRulesOnly an uncached rule set leaves the UDC words unmarked),
        /// and the tokens of every line (<see cref="LineTokens"/>, an empty line's line break too) concatenated.
        /// The list ends with the end of file token as the old list does; TokenIndex is the index in the list. Two old-list
        /// details the view does not have are added: an empty line of a text block holds a plain NL, and a directive on the last
        /// line without a line break ends with a zero width EOS (preprocessor channel). New tokens per call (the consumers change
        /// Text and Type). Only with the new-parser option on: it names XSharp.Syntax.Ide types (NoInlining, TokenBridge calls it).
        /// </summary>
        /// <param name="path">The document's path (SourcePath: the includes and the rule locations of the document's rules).</param>
        /// <param name="dialect">The dialect name (XsIdeDocument.Supports).</param>
        /// <param name="vsValues">The project's option values (XParseOptions.VsValues).</param>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        internal static IList<IToken> WholeFile(string text, string path, string dialect, IReadOnlyList<string> vsValues)
            => WholeFile(text, path, dialect, vsValues, false, out _);

        /// <summary>
        /// <see cref="WholeFile(string, string, string, IReadOnlyList{string})"/> that also returns its parse (Find All References
        /// hands it to SourceWalker.Parse instead of parsing the file a second time): an IdeParseResult, as an
        /// object so that the callers name no XSharp.Syntax.Ide type. <paramref name="comments"/>: the parse collects the comments
        /// too, as the walker's own parse does (the code model's comment tasks); the token list does not change.
        /// <para>F6: a parse without a token view (a crash) gives the list of the lexer-only source
        /// (<see cref="LexOnly"/>, same shape: every line, the end of file token last) in place of an exception, counted
        /// (<see cref="TokenSeamCounters.LexOnly"/>) and logged once per path through <paramref name="log"/>; <paramref name="parse"/>
        /// is the failed result as it came.</para>
        /// </summary>
        /// <param name="log">Writes the line of the first lexer-only list of a path; null: nothing logged.</param>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        internal static IList<IToken> WholeFile(string text, string path, string dialect, IReadOnlyList<string> vsValues, bool comments, out object parse,
            Action<string> log = null)
        {
            text = text ?? string.Empty;
            var options = WholeFileOptions(path, dialect, vsValues, comments);
            var parseForTests = ParseForTests;
            var result = parseForTests != null ? parseForTests(text, options) : XsIdeDocument.Parse(text, options).Current;
            parse = result;
            TreeTokenSource source;
            if (result?.Tokens == null)
            {
                // F6: the parse failed (a crash gives no token view): the list of the lexer-only source
                source = LexOnly(text, path, dialect, vsValues, 0, null, null);
                TokenSeamCounters.CountLexOnly();
                if (log != null && s_lexOnlyPaths.TryAdd(path ?? string.Empty, 0))
                    log("TokenBridge: the new parser failed for " + path + "; lexer-only tokens");
            }
            else
            {
                source = new TreeTokenSource(result.Tokens, text, 0, UdcDocumentRules.Of(result));
            }
            return source.WholeFileTokens();
        }

        /// <summary>
        /// The whole-file token list of this source in the shape of the old list (<see cref="WholeFile(string, string, string,
        /// IReadOnlyList{string}, bool, out object, Action{string})"/>): the tokens of every line, an empty line's line break too,
        /// the end of file token last, TokenIndex the index in the list. New tokens per call. Also the list of a
        /// lexer-only source in brake mode (NewPathSources.LexOnlyTokens), without a parse.
        /// </summary>
        internal IList<IToken> WholeFileTokens()
        {
            var text = _text;
            var source = this;
            var tokens = new List<IToken>();
            // every line, an empty one too (its line break token, which the old list holds; LineTokens gives none for it)
            int last = source.LineCount - 1;
            for (int line = 0; line <= last; line++)
            {
                int first = tokens.Count;
                source.AddLineTokens(tokens, line);
                if (source.LineLength(line) == 0)
                {
                    // an empty line of a text block: the view types its line break as text (TEXT_STRING_CONST), the old list as NL
                    for (int i = first; i < tokens.Count; i++)
                    {
                        if (tokens[i].Type == XSharpLexer.TEXT_STRING_CONST)
                            ((CommonToken)tokens[i]).Type = XSharpLexer.NL;
                    }
                }
            }
            if (tokens.Count == 0 || tokens[tokens.Count - 1].Type != XSharpLexer.Eof)
            {
                // no end of file piece on the last line: add one
                var eof = new XsToken(IdeTokenView.EndOfFileKind, text.Length, 0, XsTokenRole.Code, false, IdeTokenView.EndOfFileKind);
                tokens.Add(SyntheticTokens.Create(eof, string.Empty, last, text.Length - source.LineStart(last)));
            }
            if (source.LineLength(last) > 0 && StartsWithDirective(tokens, last)
                && !(tokens.Count > 1 && tokens[tokens.Count - 2].Type == XSharpLexer.EOS && tokens[tokens.Count - 2].StartIndex == text.Length))
            {
                // a directive on the last line without a line break: the old list ends it with a zero width EOS on the
                // preprocessor channel before the EOF (the view has none)
                var eos = new XsToken(XSharpLexer.EOS, text.Length, 0, XsTokenRole.Preprocessor, false, XSharpLexer.EOS);
                tokens.Insert(tokens.Count - 1, SyntheticTokens.Create(eos, string.Empty, last, text.Length - source.LineStart(last)));
            }
            for (int i = 0; i < tokens.Count; i++)
                ((CommonToken)tokens[i]).TokenIndex = i;
            return tokens;
        }

        /// <summary>The first token of the 0 based <paramref name="line"/> in <paramref name="tokens"/> that is not hidden is on
        /// the preprocessor channel (a directive line).</summary>
        private static bool StartsWithDirective(List<IToken> tokens, int line)
        {
            int start = tokens.Count;
            while (start > 0 && tokens[start - 1].Line == line + 1)
                start--;
            for (int i = start; i < tokens.Count; i++)
            {
                if (tokens[i].Channel != XSharpLexer.Hidden)
                    return tokens[i].Channel == XSharpLexer.PREPROCESSORCHANNEL;
            }
            return false;
        }

        /// <summary>The parse options of <see cref="WholeFile(string, string, string, IReadOnlyList{string}, bool, out object, Action{string})"/>
        /// and <see cref="LexOnly"/>.</summary>
        internal static IdeParseOptions WholeFileOptions(string path, string dialect, IReadOnlyList<string> vsValues, bool comments)
            => new IdeParseOptions
            {
                // the lexer of the session, as in the walker's parse (SourceWalker.NewDocument)
                NativeLexer = XSharp.Settings.XSettings.UseNativeLexer,
                Dialect = dialect,
                VsValues = vsValues ?? Array.Empty<string>(),
                SourcePath = path,
                Blocks = false,
                Locals = false,
                Unsupported = false,
                Comments = comments,
                // not skimmed: the token view types the text lines of a text block from its parsed UDC statement, which a
                // skimmed body does not have (a TEXT ... ENDTEXT in a body would keep its lexer kinds, unlike the old list)
                SkipBodies = false,
            };

        /// <summary>
        /// Tests only (no old-lexer fallback): replaces the parse of <see cref="WholeFile(string, string, string,
        /// IReadOnlyList{string}, bool, out object, Action{string})"/> (XsIdeDocument.Parse(text, options).Current), e.g. by the
        /// result of a crashed parse for one path. Null in production: never set outside the tests.
        /// </summary>
        internal static Func<string, IdeParseOptions, IdeParseResult> ParseForTests = null;

        /// <summary>The paths whose lexer-only whole-file list was logged (once per path and session).</summary>
        private static readonly ConcurrentDictionary<string, byte> s_lexOnlyPaths = new ConcurrentDictionary<string, byte>(StringComparer.OrdinalIgnoreCase);

        /// <summary>
        /// No old-lexer fallback (N1 colors, N3): the source of <paramref name="text"/> from the new lexer alone
        /// (XsIdeDocument.LexOnly with the options of <see cref="WholeFile(string, string, string, IReadOnlyList{string})"/>: the
        /// preprocessor runs, no parser), for a version or file the new parser failed on. <see cref="IsLexOnly"/>; its line lex is
        /// the new lexer's one-line lex (<see cref="LexText"/>). UDC words: marked only when the document's rule set is cached
        /// already (UdcDocumentRules.Of(view) looks it up and never builds); otherwise none, and the source is not pending (no
        /// StartUdcBuild, no synchronous build in LexText). Differences to a parsed source: the view's (RSHIFT as two GT, no
        /// zero-width parser tokens, the lines of a TEXT block keep their lexer kinds), and no keyword-as-identifier decision of a
        /// tree. A native-lexer failure gives a source without code tokens (XsIdeDocument.LexOnly: whitespace and line breaks,
        /// the end of file token last), no exception. Only with the new-parser option on (names XSharp.Syntax.Ide types).
        /// </summary>
        /// <param name="counters">The classifier's counters (udcfallback of a failed rule match); null: nothing counted.</param>
        /// <param name="log">Logs the first exception of the rule match of this source.</param>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        internal static TreeTokenSource LexOnly(string text, string path, string dialect, IReadOnlyList<string> vsValues, int version,
            TokenSeamCounters counters, Action<Exception> log)
        {
            text = text ?? string.Empty;
            var view = XsIdeDocument.LexOnly(text, WholeFileOptions(path, dialect, vsValues, false));
            // a cached rule set only: rules that are not built are not passed, so nothing builds them
            var rules = UdcDocumentRules.Of(view);
            if (rules != null && !rules.IsBuilt)
                rules = null;
            return new TreeTokenSource(view, text, version, rules, counters, null, log, lexOnly: true);
        }

        /// <summary>The new parser supports <paramref name="dialect"/> (XsIdeDocument.Supports). NoInlining: names an
        /// XSharp.Syntax.Ide type.</summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        internal static bool Supports(string dialect) => XsIdeDocument.Supports(dialect);

        /// <summary>F5: the scope of XsIdeDocument.CachedUdcRulesOnly, in which a parse never builds the UDC rule
        /// set (TokenBridge on the UI thread). NoInlining: names an XSharp.Syntax.Ide type.</summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        internal static IDisposable CachedUdcRulesOnly() => XsIdeDocument.CachedUdcRulesOnly();

        private static int Clamp(int value, int min, int max)
        {
            if (value < min)
                return min;
            return value > max ? max : value;
        }
    }
}
