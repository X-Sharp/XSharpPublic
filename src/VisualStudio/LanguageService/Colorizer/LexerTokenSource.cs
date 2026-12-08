//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using System;
using System.Collections;
using System.Collections.Generic;

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>
    /// The token source of the old path: the IToken list the old lexer (with the preprocessor) produced
    /// for one buffer version, plus its text. Immutable after construction; the per-line views are created lazily (a race
    /// creates two equal views, which is harmless).
    /// <para>Role and kind of a piece (IdeTokenView in XSharp.Syntax.Ide must mirror this table):</para>
    /// <code>
    /// channel                    token type                                   Role
    /// -------------------------  -------------------------------------------  ----------------------------------------
    /// PREPROCESSORCHANNEL        any (also WS / EOS / comments on it)         Preprocessor
    /// DEFOUTCHANNEL              any (also WS / EOS / comments on it)         Excluded
    /// XMLDOCCHANNEL              any (DOC_COMMENT)                            DocComment
    /// Hidden                     LINE_CONT, LINE_CONT_OLD                     LineContinuation
    /// Hidden                     WS, NL whose text is only CR / LF chars      EndOfLine
    /// Hidden                     WS, NL otherwise                             Whitespace
    /// Hidden                     XSharpLexer.IsComment (SL, ML, DOC comment)  Comment
    /// Hidden                     anything else (e.g. a leading ';' SEMI)      Whitespace
    /// any other (Default)        WS, NL (by type; the lexer never does this)  EndOfLine / Whitespace as on Hidden
    /// any other (Default)        LINE_CONT, LINE_CONT_OLD (by type; never)    LineContinuation
    /// any other (Default)        anything else, EOS and EOF included          Code
    /// </code>
    /// Kind is always the token type (UDC_KEYWORD stays UDC_KEYWORD; IsUdcKeyword is true for it).
    /// <para>The by-type trivia roles (Whitespace, EndOfLine, LineContinuation for WS / NL / LINE_CONT) apply on
    /// the Hidden and Default channels ONLY. On the PREPROCESSOR and DEFOUT channels the channel role wins for every token
    /// type (Preprocessor / Excluded), because the old classifier colors every token on those channels; in the tree a
    /// preprocessor line and disabled text are one trivia each, so the number of pieces on such lines may differ between
    /// the two sources.</para>
    /// Every role except Code, Preprocessor, Excluded and DocComment is a hidden-channel piece (<see cref="XsToken.IsHidden"/>).
    /// </summary>
    internal sealed class LexerTokenSource : IXsTokenSource
    {
        private readonly IList<IToken> _tokens;
        private readonly XsToken[] _pieces;     // the tokens as pieces, built once (the core reads every token several times)
        private readonly string _text;
        private readonly int _version;
        private readonly int[] _lineStarts;     // start position of every line
        private readonly int[] _lineFirst;      // index of the first token that intersects the line, -1 for none
        private readonly int[] _lineLast;       // index of the last token that intersects the line, -1 for none
        private LineView[] _views;              // lazily created views of TokensOnLine(line, false), array created on first use
        private int _hint;                      // last token index found by FindToken (any value is valid)
        private readonly LineLexer _lexText;    // the one-line lex of LexText (XDocument's), null when the caller gives none
        private Dictionary<int, List<IToken>> _lineTokens;  // XDocument's per-line lists, built on first use

        /// <param name="lexText">The one-line lex of <see cref="LexText"/>; without it LexText and LexLine throw.</param>
        internal LexerTokenSource(IList<IToken> tokens, string text, int version, LineLexer lexText = null)
        {
            _lexText = lexText;
            // own copy: the caller's list (the editor document's) is cleared and refilled for the next version while an
            // installed fallback source lives on; one reference array, small against the pieces below
            if (tokens == null)
                _tokens = Array.Empty<IToken>();
            else
            {
                var copy = new IToken[tokens.Count];
                tokens.CopyTo(copy, 0);
                _tokens = copy;
            }
            _text = text ?? string.Empty;
            _version = version;
            _lineStarts = BuildLineStarts(_text);
            int lineCount = _lineStarts.Length;
            _lineFirst = new int[lineCount];
            _lineLast = new int[lineCount];
            for (int i = 0; i < lineCount; i++)
            {
                _lineFirst[i] = -1;
                _lineLast[i] = -1;
            }
            // tokens and lines are both in text order: walk them together
            int line = 0;
            int textLength = _text.Length;
            _pieces = new XsToken[_tokens.Count];
            for (int i = 0; i < _pieces.Length; i++)
            {
                var t = _tokens[i];
                int type = t.Type;
                int startIndex = t.StartIndex;
                int stopIndex = t.StopIndex;
                int length = stopIndex - startIndex + 1;
                bool udc = type == XSharpLexer.UDC_KEYWORD;
                int originalKind = udc && t is XSharpToken xt ? xt.Original.Type : type;
                _pieces[i] = new XsToken(type, startIndex, length < 0 ? 0 : length, RoleOf(t.Channel, type, startIndex, stopIndex),
                    udc, originalKind);
                int start = Clamp(startIndex, 0, textLength);
                int last = Clamp(stopIndex, start, textLength);     // the last character (the start for an empty token)
                while (line + 1 < lineCount && _lineStarts[line + 1] <= start)
                    line++;
                while (line > 0 && _lineStarts[line] > start)     // tokens out of order (should not happen)
                    line--;
                int endLine = line;
                while (endLine + 1 < lineCount && _lineStarts[endLine + 1] <= last)
                    endLine++;
                for (int l = line; l <= endLine; l++)
                {
                    if (_lineFirst[l] < 0)
                        _lineFirst[l] = i;
                    _lineLast[l] = i;
                }
            }
        }

        public int Version => _version;

        // read-only access for ColorCore.ClassifyAll (the fused old-path pass); callers must not write
        internal XsToken[] Pieces => _pieces;
        internal int[] LineStarts => _lineStarts;
        internal int TextLength => _text.Length;
        internal int FirstPieceOfLine(int line) => _lineFirst[line];

        public int LineCount => _lineStarts.Length;

        public string GetText(int start, int length)
        {
            // the text of a whole token is the token's own string (no allocation)
            int index = FindToken(start);
            if (index >= 0)
            {
                var piece = _pieces[index];
                if (piece.Start == start && piece.Length == length && length > 0)
                {
                    var text = _tokens[index].Text;
                    if (text != null)
                        return text;
                }
            }
            start = Clamp(start, 0, _text.Length);
            length = Clamp(length, 0, _text.Length - start);
            return _text.Substring(start, length);
        }

        public XsToken TokenAt(int position)
        {
            int index = FindToken(position);
            return index >= 0 ? _pieces[index] : default;
        }

        public IReadOnlyList<XsToken> TokensOnLine(int line, bool withContinuation)
        {
            if (line < 0 || line >= _lineStarts.Length || _lineFirst[line] < 0)
                return LineView.Empty;
            if (!withContinuation)
            {
                var views = _views;
                if (views == null)
                {
                    views = new LineView[_lineStarts.Length];
                    _views = views;
                }
                var view = views[line];
                if (view == null)
                {
                    view = new LineView(_pieces, _lineFirst[line], _lineLast[line] - _lineFirst[line] + 1);
                    views[line] = view;
                }
                return view;
            }
            int endLine = line;
            while (endLine + 1 < _lineStarts.Length && EndsWithContinuation(endLine) && _lineFirst[endLine + 1] >= 0)
                endLine++;
            return new LineView(_pieces, _lineFirst[line], _lineLast[endLine] - _lineFirst[line] + 1);
        }

        public int LineOf(int position)
        {
            position = Clamp(position, 0, _text.Length);
            int lo = 0, hi = _lineStarts.Length - 1;
            while (lo < hi)
            {
                int mid = (lo + hi + 1) >> 1;
                if (_lineStarts[mid] <= position)
                    lo = mid;
                else
                    hi = mid - 1;
            }
            return lo;
        }

        public int LineStart(int line) => _lineStarts[line];

        /// <summary>The original token objects of the line, in XDocument's per-line grouping (the same lists, copied).</summary>
        public IList<IToken> LineTokens(int line, bool withContinuation)
        {
            if (withContinuation)
                return XsTokenExtensions.LineTokensWithContinuation(this, line);
            var tokens = new List<IToken>();
            if (line < 0 || line >= _lineStarts.Length || LineLength(line) == 0)
                return tokens;
            if (LineLists().TryGetValue(line, out var list))
                tokens.AddRange(list);
            return tokens;
        }

        public IList<IToken> LexText(string lineText, int lineStart, int line)
        {
            if (_lexText == null)
                throw new InvalidOperationException("LexerTokenSource: no one-line lexer was given");
            return _lexText(lineText, lineStart, line);
        }

        /// <summary>The old path reads every line as code (B2).</summary>
        public bool IsNonCodeLine(int line) => false;

        public IList<IToken> LexLine(int line)
        {
            if (line < 0 || line >= _lineStarts.Length)
                return new List<IToken>();
            int start = _lineStarts[line];
            int length = LineLength(line);
            if (length == 0)
                return new List<IToken>();      // as XDocument.TokensInSingleLine: no lex of an empty line
            return LexText(_text.Substring(start, length), start, line);
        }

        public bool CopiesTokens => false;

        private int LineLength(int line)
        {
            int start = _lineStarts[line];
            int next = line + 1 < _lineStarts.Length ? _lineStarts[line + 1] : _text.Length;
            return XsTokenExtensions.LineEnd(_text, start, next) - start;
        }

        /// <summary>
        /// The tokens per line as the classifier stores them for XDocument (XSharpClassifier.BuildColorClassifications): the
        /// loop copied, so that the grouping is the same, including its quirks (the list of a line follows the token's 1 based
        /// Line; a line met again later appends to the current list).
        /// </summary>
        private Dictionary<int, List<IToken>> LineLists()
        {
            var lineTokens = System.Threading.Volatile.Read(ref _lineTokens);
            if (lineTokens != null)
                return lineTokens;
            lineTokens = new Dictionary<int, List<IToken>>();
            List<IToken> currentLine = null;
            int iLastLine = -1;
            for (var iToken = 0; iToken < _tokens.Count; iToken++)
            {
                var token = _tokens[iToken];
                var line = token.Line - 1;
                if (token.Line != iLastLine)
                {
                    iLastLine = token.Line;
                    if (!lineTokens.ContainsKey(line))
                    {
                        currentLine = new List<IToken>();
                        lineTokens.Add(line, currentLine);
                    }
                }
                currentLine.Add(token);
            }
            System.Threading.Volatile.Write(ref _lineTokens, lineTokens);     // a race builds two equal dictionaries
            return lineTokens;
        }

        private bool EndsWithContinuation(int line)
        {
            for (int i = _lineFirst[line]; i <= _lineLast[line]; i++)
            {
                if (_pieces[i].Role == XsTokenRole.LineContinuation)
                    return true;
            }
            return false;
        }

        private XsTokenRole RoleOf(int channel, int type, int start, int stop)
        {
            switch (channel)
            {
                case XSharpLexer.PREPROCESSORCHANNEL:
                    return XsTokenRole.Preprocessor;
                case XSharpLexer.DEFOUTCHANNEL:
                    return XsTokenRole.Excluded;
                case XSharpLexer.XMLDOCCHANNEL:
                    return XsTokenRole.DocComment;
                case XSharpLexer.Hidden:
                    switch (type)
                    {
                        case XSharpLexer.LINE_CONT:
                        case XSharpLexer.LINE_CONT_OLD:
                            return XsTokenRole.LineContinuation;
                        case XSharpLexer.WS:
                        case XSharpLexer.NL:
                            return IsLineBreakOnly(start, stop) ? XsTokenRole.EndOfLine : XsTokenRole.Whitespace;
                        default:
                            return XSharpLexer.IsComment(type) ? XsTokenRole.Comment : XsTokenRole.Whitespace;
                    }
                default:
                    switch (type)
                    {
                        case XSharpLexer.LINE_CONT:
                        case XSharpLexer.LINE_CONT_OLD:
                            return XsTokenRole.LineContinuation;
                        case XSharpLexer.WS:
                        case XSharpLexer.NL:
                            return IsLineBreakOnly(start, stop) ? XsTokenRole.EndOfLine : XsTokenRole.Whitespace;
                        default:
                            return XsTokenRole.Code;
                    }
            }
        }

        private bool IsLineBreakOnly(int start, int stop)
        {
            if (start < 0 || stop < start || stop >= _text.Length)
                return false;
            for (int i = start; i <= stop; i++)
            {
                char ch = _text[i];
                if (ch != '\r' && ch != '\n')
                    return false;
            }
            return true;
        }

        /// <summary>Index of the token that contains <paramref name="position"/>, or of the last token that starts before
        /// it; -1 when there is none. Sequential lookups are O(1) through the hint.</summary>
        private int FindToken(int position)
        {
            var pieces = _pieces;
            int count = pieces.Length;
            if (count == 0 || pieces[0].Start > position)
                return -1;
            int hint = _hint;
            if (hint >= 0 && hint < count && pieces[hint].Start <= position)
            {
                // a few steps forward from the last hit
                for (int i = hint, n = 0; i < count && n < 8; i++, n++)
                {
                    if (i + 1 >= count || pieces[i + 1].Start > position)
                    {
                        _hint = i;
                        return i;
                    }
                }
            }
            int lo = 0, hi = count - 1;
            while (lo < hi)
            {
                int mid = (lo + hi + 1) >> 1;
                if (pieces[mid].Start <= position)
                    lo = mid;
                else
                    hi = mid - 1;
            }
            _hint = lo;
            return lo;
        }

        private static int[] BuildLineStarts(string text)
        {
            var starts = new List<int>(text.Length / 32 + 1) { 0 };
            for (int i = 0; i < text.Length; i++)
            {
                switch (text[i])
                {
                    case '\r':
                        if (i + 1 < text.Length && text[i + 1] == '\n')
                            i++;
                        starts.Add(i + 1);
                        break;
                    case '\n':
                    case '\u0085':
                    case '\u2028':
                    case '\u2029':
                        starts.Add(i + 1);
                        break;
                }
            }
            return starts.ToArray();
        }

        private static int Clamp(int value, int min, int max)
        {
            if (value < min)
                return min;
            return value > max ? max : value;
        }

        /// <summary>A contiguous range of the pieces.</summary>
        private sealed class LineView : IReadOnlyList<XsToken>
        {
            internal static readonly LineView Empty = new LineView(Array.Empty<XsToken>(), 0, 0);
            private readonly XsToken[] _pieces;
            private readonly int _first;
            private readonly int _count;

            internal LineView(XsToken[] pieces, int first, int count)
            {
                _pieces = pieces;
                _first = first;
                _count = count;
            }

            public XsToken this[int index]
            {
                get
                {
                    if ((uint)index >= (uint)_count)
                        throw new ArgumentOutOfRangeException(nameof(index));
                    return _pieces[_first + index];
                }
            }

            public int Count => _count;

            public IEnumerator<XsToken> GetEnumerator()
            {
                for (int i = 0; i < _count; i++)
                    yield return _pieces[_first + i];
            }

            IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();
        }
    }
}
