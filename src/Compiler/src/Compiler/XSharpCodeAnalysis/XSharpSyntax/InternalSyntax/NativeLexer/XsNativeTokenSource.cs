//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System.Collections.Generic;
using Antlr4.Runtime;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// An ANTLR token source over a produced token list: what <c>XSharpLexer</c> is for the token stream and the
    /// preprocessor, without lexing. <see cref="NextToken"/> walks the list up to and including the EOF token and then keeps
    /// returning the EOF token.
    /// </summary>
    internal sealed class XsNativeTokenSource : ITokenSource
    {
        private readonly IList<IToken> _tokens;
        private int _next;

        internal XsNativeTokenSource(IList<IToken> tokens, ICharStream inputStream, string sourceName, ITokenFactory tokenFactory)
        {
            _tokens = tokens;
            InputStream = inputStream;
            SourceName = sourceName;
            TokenFactory = tokenFactory;
        }

        public IToken NextToken()
        {
            int index = _next < _tokens.Count ? _next++ : _tokens.Count - 1;
            return _tokens[index];
        }

        /// <summary>
        /// True while <see cref="XsAntlrTokens"/> builds the list: the token constructor asks for the position once per
        /// token, and nothing has been read yet, so it is that of the first token, (1, 0), without looking at the list.
        /// </summary>
        internal bool Building { get; set; }

        /// <summary>
        /// The list is complete and a token stream took it as its buffer without reading it through <see cref="NextToken"/> (<see cref="XsTrackedTokenStream.Adopt"/>): the state after the stream's <c>Fill</c>, every token read.
        /// </summary>
        internal void EndBuild()
        {
            Building = false;
            _next = _tokens.Count;
        }

        /// <summary>The position of the next token; (1, 0) while the list is still being built (the token constructor asks).</summary>
        public int Line => Building || _tokens.Count == 0 ? 1 : Current.Line;

        public int Column => Building || _tokens.Count == 0 ? 0 : Current.Column;

        public ICharStream InputStream { get; }

        public string SourceName { get; }

        public ITokenFactory TokenFactory { get; set; }

        /// <summary>
        /// The broken directive lines of an include file lexed by <see cref="XsNativeLexerServices.LexInclude"/>, whose
        /// directive tokens were retyped as <c>#error</c>; null when it has none, and for every other produced source. The preprocessor's
        /// include cache keeps the tokens, and their clones keep this source, so a later run finds the lines through any clone.
        /// </summary>
        internal XsPpBrokenLines? Broken { get; set; }

        private IToken Current => _tokens[_next < _tokens.Count ? _next : _tokens.Count - 1];
    }

    /// <summary>
    /// The character stream of the produced tokens: <c>AntlrInputStream</c> over the source string itself, without its copy
    /// of the text as a character array (one array of the size of the file per produced source, on the large object heap for a large
    /// file). The produced tokens carry their text, so the stream is read only where a token's surroundings are looked at
    /// (<c>XSharpPPTokenExtensions.TrailingWs</c>) and for its name; every member answers as <c>AntlrInputStream</c> does.
    /// </summary>
    internal sealed class XsStringCharStream : ICharStream
    {
        private readonly string _text;
        private readonly string _name;
        private int _p;

        internal XsStringCharStream(string text, string name)
        {
            _text = text;
            _name = name;
        }

        public void Consume()
        {
            if (_p >= _text.Length)
            {
                throw new System.InvalidOperationException("cannot consume EOF");
            }
            _p++;
        }

        public int La(int i)
        {
            if (i == 0)
            {
                return 0;
            }
            if (i < 0)
            {
                i++;
                if (_p + i - 1 < 0)
                {
                    return IntStreamConstants.Eof;
                }
            }
            if (_p + i - 1 >= _text.Length)
            {
                return IntStreamConstants.Eof;
            }
            return _text[_p + i - 1];
        }

        public int Mark() => -1;

        public void Release(int marker)
        {
        }

        public int Index => _p;

        public void Seek(int index)
        {
            _p = index <= _p ? index : System.Math.Min(index, _text.Length);
        }

        public int Size => _text.Length;

        public string SourceName => string.IsNullOrEmpty(_name) ? IntStreamConstants.UnknownSourceName : _name;

        public string GetText(Antlr4.Runtime.Misc.Interval interval)
        {
            int start = interval.a;
            int stop = interval.b;
            if (stop >= _text.Length)
            {
                stop = _text.Length - 1;
            }
            if (start >= _text.Length)
            {
                return string.Empty;
            }
            return _text.Substring(start, stop - start + 1);
        }

        public override string ToString() => _text;
    }
}
