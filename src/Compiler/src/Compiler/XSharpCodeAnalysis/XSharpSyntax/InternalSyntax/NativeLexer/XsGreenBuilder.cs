//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using InternalSyntaxList = Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// Builds green tokens with trivia from the token arrays of the native lexer: a port of <c>XsTokenAdapter.Convert</c>
    /// that reads every text as a span of the source, so its result equals the adapter's for the same token stream (see the
    /// trivia rules on <see cref="XsTokenAdapter"/>). Short token texts and whitespace / end-of-line trivia are interned in
    /// per-thread tables, so equal texts share one string and equal trivia one node.
    /// </summary>
    internal sealed class XsGreenBuilder
    {
        private const int DefaultCh = 0;
        private const int HiddenCh = 1;

        /// <summary>Token texts up to this length are interned.</summary>
        private const int MaxInternedText = 32;

        /// <summary>Whitespace and end-of-line trivia up to this length are interned.</summary>
        private const int MaxInternedTrivia = 64;

        /// <summary>An intern table is emptied when it holds more entries than this.</summary>
        private const int MaxInternedEntries = 16384;

        [ThreadStatic] private static XsGreenBuilder? t_builder;

        private readonly InternTable<string> _texts = new InternTable<string>();
        private readonly InternTable<XsGreenTrivia> _trivia = new InternTable<XsGreenTrivia>();
        private readonly List<XsGreenTrivia> _leading = new List<XsGreenTrivia>();
        private readonly List<XsGreenTrivia> _trailing = new List<XsGreenTrivia>();

        private string _s = "";
        private XsNativeTokens _t = null!;
        private List<int>? _directiveStarts;

        /// <summary>The builder of the current thread (its intern tables live as long as the thread).</summary>
        internal static XsGreenBuilder ForThread() => t_builder ??= new XsGreenBuilder();

        /// <summary>
        /// The green tokens of <paramref name="tokens"/>, the native tokens of <paramref name="source"/>: one per default-channel
        /// token, plus a zero-width <see cref="XsSyntaxKind.EndOfFileToken"/> when trivia is left over at the end (the unlexed
        /// tail behind a Ctrl-Z included, as <see cref="XsSyntaxKind.SkippedTokensTrivia"/>).
        /// </summary>
        /// <param name="disabledEnds">As <c>XsTokenAdapter.Convert</c>'s: true for the last token of each re-applied disabled span
        /// (LexSlice); null: excluded lines are merged as the preprocessor marked them.</param>
        /// <param name="directiveStarts">When not null: receives the start of each preprocessor line that becomes a
        /// <see cref="XsSyntaxKind.PreprocessorLineTrivia"/> (the start of its first token that is no blank and no comment), in document
        /// order (<c>XsTokenAdapter.Convert</c>'s <c>directiveStarts</c>).</param>
        /// <param name="sourceIndex">When not null: receives, per green token of the result, the index of the native token it
        /// was made from, and -1 for the synthesized end-of-file token.</param>
        internal ImmutableArray<XsGreenToken> Build(string source, XsNativeTokens tokens, bool[]? disabledEnds = null, List<int>? directiveStarts = null,
            List<int>? sourceIndex = null)
        {
            _s = source;
            _t = tokens;
            _directiveStarts = directiveStarts;
            try
            {
                return BuildCore(disabledEnds, sourceIndex);
            }
            finally
            {
                _s = "";
                _t = null!;
                _directiveStarts = null;
                _leading.Clear();
                _trailing.Clear();
            }
        }

        private ImmutableArray<XsGreenToken> BuildCore(bool[]? disabledEnds, List<int>? sourceIndex)
        {
            int n = _t.Count;
            var channel = _t.Channel;
            // one green token per default-channel token, plus an end-of-file token for trailing trivia (as the adapter)
            int capacity = 1;
            for (int j = 0; j < n; j++)
            {
                if (channel[j] == DefaultCh)
                    capacity++;
            }
            var result = ImmutableArray.CreateBuilder<XsGreenToken>(capacity);
            var leading = _leading;
            var trailing = _trailing;
            leading.Clear();
            int covered = 0;
            int i = 0;
            while (i < n)
            {
                if (channel[i] != DefaultCh)
                {
                    i = ReadLeadingTrivia(i, leading, disabledEnds);
                }
                else
                {
                    int t = i;
                    i++;
                    trailing.Clear();
                    if (!ContainsLineBreak(t))
                        i = ReadTrailingTrivia(i, trailing);
                    var token = new XsGreenToken((XsSyntaxKind)_t.Type[t], Text(_t.Start[t], _t.Stop[t]), MakeList(leading), MakeList(trailing));
                    covered += token.FullWidth;
                    result.Add(token);
                    sourceIndex?.Add(t);
                    leading.Clear();
                }
            }
            foreach (var trivia in leading)
                covered += trivia.FullWidth;
            if (covered < _s.Length)
                leading.Add(new XsGreenTrivia(XsSyntaxKind.SkippedTokensTrivia, _s.Substring(covered)));
            if (leading.Count > 0)
            {
                result.Add(new XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, MakeList(leading), null));
                sourceIndex?.Add(-1);
                leading.Clear();
            }
            return result.Count == result.Capacity ? result.MoveToImmutable() : result.ToImmutable();
        }

        /// <summary>The source text from <paramref name="start"/> to the inclusive <paramref name="stop"/>, interned when short.</summary>
        private string Text(int start, int stop)
        {
            int length = stop - start + 1;
            if (length <= 0)
                return string.Empty;
            if (length > MaxInternedText)
                return _s.Substring(start, length);
            int hash = InternTable<string>.Hash(_s, start, length);
            if (_texts.TryGet(_s, start, length, hash, out var text))
                return text;
            text = _s.Substring(start, length);
            _texts.Add(text, hash, text);
            return text;
        }

        /// <summary>The text of native tokens <paramref name="first"/> to <paramref name="last"/> (they cover the source without a gap).</summary>
        private string TextOfRange(int first, int last)
        {
            int start = _t.Start[first];
            int length = _t.Stop[last] - start + 1;
            return length <= 0 ? string.Empty : _s.Substring(start, length);
        }

        /// <summary>A trivia node; whitespace and end-of-line trivia are interned when short.</summary>
        private XsGreenTrivia Trivia(XsSyntaxKind kind, int start, int stop)
        {
            int length = stop - start + 1;
            if (length <= 0)
                return new XsGreenTrivia(kind, string.Empty);
            if (length > MaxInternedTrivia || (kind != XsSyntaxKind.WhitespaceTrivia && kind != XsSyntaxKind.EndOfLineTrivia))
                return new XsGreenTrivia(kind, _s.Substring(start, length));
            // the kind follows from the text (IsLineBreakOnly), so the text alone is the key
            int hash = InternTable<XsGreenTrivia>.Hash(_s, start, length);
            if (_trivia.TryGet(_s, start, length, hash, out var trivia))
                return trivia;
            var text = _s.Substring(start, length);
            trivia = new XsGreenTrivia(kind, text);
            _trivia.Add(text, hash, trivia);
            return trivia;
        }

        private XsGreenTrivia TokenTrivia(XsSyntaxKind kind, int i) => Trivia(kind, _t.Start[i], _t.Stop[i]);

        private bool ContainsLineBreak(int i)
        {
            int stop = _t.Stop[i];
            for (int k = _t.Start[i]; k <= stop; k++)
            {
                char c = _s[k];
                if (c == '\r' || c == '\n')
                    return true;
            }
            return false;
        }

        private bool IsLineBreakOnly(int i)
        {
            int start = _t.Start[i], stop = _t.Stop[i];
            if (stop < start)
                return false;
            for (int k = start; k <= stop; k++)
            {
                char c = _s[k];
                if (c != '\r' && c != '\n')
                    return false;
            }
            return true;
        }

        private bool IsLineContinuation(int i) => _t.Type[i] == XSharpLexer.LINE_CONT || _t.Type[i] == XSharpLexer.LINE_CONT_OLD;

        /// <summary>Kind of the trivia for a hidden channel token (<c>XsTokenAdapter.HiddenKind</c>).</summary>
        private XsSyntaxKind HiddenKind(int i)
        {
            switch (_t.Type[i])
            {
                case XSharpLexer.SL_COMMENT:
                    return XsSyntaxKind.SingleLineCommentTrivia;
                case XSharpLexer.ML_COMMENT:
                    return XsSyntaxKind.MultiLineCommentTrivia;
                case XSharpLexer.DOC_COMMENT:
                    return XsSyntaxKind.DocCommentTrivia;
                case XSharpLexer.LINE_CONT:
                case XSharpLexer.LINE_CONT_OLD:
                    return XsSyntaxKind.LineContinuationTrivia;
                case XSharpLexer.WS:
                case XSharpLexer.NL:
                    return IsLineBreakOnly(i) ? XsSyntaxKind.EndOfLineTrivia : XsSyntaxKind.WhitespaceTrivia;
                case XSharpLexer.SEMI:
                    return XsSyntaxKind.CommandTextTrivia;      // a ';' statement delimiter at the start of a statement
                default:
                    return XsSyntaxKind.SkippedTokensTrivia;
            }
        }

        /// <summary>
        /// Reads the hidden tokens that follow a token on its line (<c>XsTokenAdapter.ReadTrailingTrivia</c>). Returns the index
        /// of the first token that is not part of the trailing trivia.
        /// </summary>
        private int ReadTrailingTrivia(int i, List<XsGreenTrivia> trivia)
        {
            int n = _t.Count;
            bool continued = false;
            while (i < n)
            {
                if (_t.Channel[i] != HiddenCh)
                    break;
                var kind = HiddenKind(i);
                if (kind == XsSyntaxKind.EndOfLineTrivia)
                {
                    if (!continued)
                        break;      // the line break belongs to the next token
                    trivia.Add(TokenTrivia(kind, i));
                    i++;
                    break;          // the line continued: the line break is part of this trivia, the next line starts fresh
                }
                if (kind == XsSyntaxKind.LineContinuationTrivia)
                    continued = true;
                trivia.Add(TokenTrivia(kind, i));
                i++;
            }
            return i;
        }

        /// <summary>Reads one trivia element (a preprocessor line counts as one) and returns the next index.</summary>
        private int ReadLeadingTrivia(int i, List<XsGreenTrivia> trivia, bool[]? disabledEnds)
        {
            switch (_t.Channel[i])
            {
                case XSharpLexer.PREPROCESSORCHANNEL:
                    return ReadPreprocessorLine(i, trivia);
                case XSharpLexer.DEFOUTCHANNEL:
                    return disabledEnds != null ? ReadDisabledSpan(i, trivia, disabledEnds) : ReadDisabledText(i, trivia);
                case XSharpLexer.XMLDOCCHANNEL:
                    trivia.Add(TokenTrivia(XsSyntaxKind.DocCommentTrivia, i));
                    return i + 1;
                default:
                    trivia.Add(TokenTrivia(HiddenKind(i), i));
                    return i + 1;
            }
        }

        /// <summary>
        /// Excluded lines (DEFOUT channel) become one <see cref="XsSyntaxKind.DisabledTextTrivia"/> that runs to the end of the last
        /// excluded line, line break included (<c>XsTokenAdapter.ReadDisabledText</c>): the EOS that ends an excluded line belongs
        /// to it when no active token precedes the excluded tokens on the line, and hidden tokens between two excluded lines are
        /// part of the same trivia.
        /// </summary>
        private int ReadDisabledText(int i, List<XsGreenTrivia> trivia)
        {
            int n = _t.Count;
            int first = i;
            while (true)
            {
                // the rest of the excluded line; its EOS only when no active token precedes the excluded tokens on the line
                bool wholeLine = StartsLine(i);
                while (i < n)
                {
                    int ch = _t.Channel[i];
                    if (ch == XSharpLexer.DEFOUTCHANNEL || (ch == HiddenCh && !ContainsLineBreak(i)))
                    {
                        i++;
                    }
                    else if (wholeLine && ch == DefaultCh && _t.Type[i] == XSharpLexer.EOS)
                    {
                        bool endsLine = ContainsLineBreak(i);
                        i++;
                        if (endsLine)
                            break;
                    }
                    else
                    {
                        break;
                    }
                }
                // does another excluded line follow after hidden tokens only?
                int k = i;
                while (k < n && _t.Channel[k] == HiddenCh)
                    k++;
                if (k >= n || _t.Channel[k] != XSharpLexer.DEFOUTCHANNEL)
                    break;
                i = k;
            }
            trivia.Add(new XsGreenTrivia(XsSyntaxKind.DisabledTextTrivia, TextOfRange(first, i - 1)));
            return i;
        }

        /// <summary>
        /// A disabled span of LexSlice (<c>XsTokenAdapter.ReadDisabledSpan</c>): its tokens up to the one flagged in
        /// <paramref name="disabledEnds"/> become one <see cref="XsSyntaxKind.DisabledTextTrivia"/>.
        /// </summary>
        private int ReadDisabledSpan(int i, List<XsGreenTrivia> trivia, bool[] disabledEnds)
        {
            int first = i;
            while (!disabledEnds[i++])
            {
            }
            trivia.Add(new XsGreenTrivia(XsSyntaxKind.DisabledTextTrivia, TextOfRange(first, i - 1)));
            return i;
        }

        /// <summary>True when only hidden or excluded tokens precede token <paramref name="i"/> on its line.</summary>
        private bool StartsLine(int i)
        {
            for (int j = i - 1; j >= 0; j--)
            {
                if (ContainsLineBreak(j))
                    return true;
                if (_t.Channel[j] == DefaultCh)
                    return false;
            }
            return true;
        }

        /// <summary>
        /// A preprocessor line (<c>XsTokenAdapter.ReadPreprocessorLine</c>): from a preprocessor channel token to the token that
        /// contains the line break; line continuations (';' at the end of the line, #command and #translate) continue it.
        /// </summary>
        private int ReadPreprocessorLine(int i, List<XsGreenTrivia> trivia)
        {
            int n = _t.Count;
            int first = i;
            bool continued = false;
            while (i < n)
            {
                int t = i;
                i++;
                if (IsLineContinuation(t))
                {
                    continued = true;
                }
                else if (ContainsLineBreak(t))
                {
                    if (continued && _t.Channel[t] == HiddenCh && IsLineBreakOnly(t))
                        continued = false;      // the line break that belongs to the line continuation
                    else
                        break;                  // end of the preprocessor line
                }
            }
            trivia.Add(new XsGreenTrivia(XsSyntaxKind.PreprocessorLineTrivia, TextOfRange(first, i - 1)));
            if (_directiveStarts != null)
            {
                // the first token that is no blank and no comment; none for the rest of a line whose block comment
                // ended on this line (its line break is no directive of its own)
                int directive = FirstDirectiveToken(first, i);
                if (directive >= 0)
                    _directiveStarts.Add(_t.Start[directive]);
            }
            return i;
        }

        /// <summary>
        /// The first token in [<paramref name="from"/>, <paramref name="to"/>) on the preprocessor or default channel that is no comment
        /// and whose text is no blank (<c>XsTokenAdapter.FirstDirectiveToken</c>); -1 when none.
        /// </summary>
        private int FirstDirectiveToken(int from, int to)
        {
            for (int k = from; k < to; k++)
            {
                int channel = _t.Channel[k];
                if ((channel == XSharpLexer.PREPROCESSORCHANNEL || channel == DefaultCh) && !XSharpLexer.IsComment(_t.Type[k]) && !IsBlank(k))
                    return k;
            }
            return -1;
        }

        /// <summary>True when token <paramref name="i"/> has no text or only white space (<c>string.IsNullOrWhiteSpace</c>).</summary>
        private bool IsBlank(int i)
        {
            int stop = _t.Stop[i];
            for (int k = _t.Start[i]; k <= stop; k++)
            {
                if (!char.IsWhiteSpace(_s[k]))
                    return false;
            }
            return true;
        }

        private static GreenNode? MakeList(List<XsGreenTrivia> trivia)
        {
            switch (trivia.Count)
            {
                case 0:
                    return null;
                case 1:
                    return trivia[0];
                case 2:
                    return InternalSyntaxList.List(trivia[0], trivia[1]);
                case 3:
                    return InternalSyntaxList.List(trivia[0], trivia[1], trivia[2]);
                default:
                    var array = new GreenNode?[trivia.Count];
                    for (int k = 0; k < array.Length; k++)
                        array[k] = trivia[k];
                    return InternalSyntaxList.List(array);
            }
        }

        /// <summary>
        /// An intern table keyed by text and looked up by a span of a string (open addressing, linear probing): netstandard2.0 has
        /// no span lookup for a Dictionary. It grows with a load factor of at most one half and is emptied when it would hold more
        /// than <see cref="MaxInternedEntries"/> entries.
        /// </summary>
        private sealed class InternTable<TValue> where TValue : class
        {
            private const int InitialSize = 256;

            private string?[] _keys = new string?[InitialSize];
            private int[] _hashes = new int[InitialSize];
            private TValue?[] _values = new TValue?[InitialSize];
            private int _mask = InitialSize - 1;
            private int _count;

            internal static int Hash(string s, int start, int length)
            {
                // FNV-1a
                uint h = 2166136261;
                for (int i = 0; i < length; i++)
                {
                    h ^= s[start + i];
                    h *= 16777619;
                }
                return (int)h;
            }

            internal bool TryGet(string s, int start, int length, int hash, out TValue value)
            {
                int i = hash & _mask;
                string? key;
                while ((key = _keys[i]) != null)
                {
                    if (_hashes[i] == hash && key.Length == length && string.CompareOrdinal(key, 0, s, start, length) == 0)
                    {
                        value = _values[i]!;
                        return true;
                    }
                    i = (i + 1) & _mask;
                }
                value = null!;
                return false;
            }

            /// <summary>Adds a key that <see cref="TryGet"/> did not find.</summary>
            internal void Add(string key, int hash, TValue value)
            {
                if (_count >= MaxInternedEntries)
                {
                    Array.Clear(_keys, 0, _keys.Length);
                    Array.Clear(_values, 0, _values.Length);
                    _count = 0;
                }
                else if ((_count + 1) * 2 > _keys.Length)
                {
                    Grow();
                }
                Insert(key, hash, value);
                _count++;
            }

            private void Insert(string key, int hash, TValue value)
            {
                int i = hash & _mask;
                while (_keys[i] != null)
                    i = (i + 1) & _mask;
                _keys[i] = key;
                _hashes[i] = hash;
                _values[i] = value;
            }

            private void Grow()
            {
                var keys = _keys;
                var hashes = _hashes;
                var values = _values;
                int size = keys.Length * 2;
                _keys = new string?[size];
                _hashes = new int[size];
                _values = new TValue?[size];
                _mask = size - 1;
                for (int i = 0; i < keys.Length; i++)
                {
                    var key = keys[i];
                    if (key != null)
                        Insert(key, hashes[i], values[i]!);
                }
            }
        }
    }
}
