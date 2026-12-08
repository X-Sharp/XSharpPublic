//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// No Microsoft.VisualStudio types in this folder: the files are linked
// into the color seam tool.

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>The role of a token or trivia piece (mapping table in LexerTokenSource).</summary>
    internal enum XsTokenRole : byte
    {
        Code,
        Whitespace,
        Comment,
        DocComment,
        Preprocessor,
        Excluded,
        LineContinuation,
        EndOfLine,
    }

    /// <summary>
    /// One token or trivia piece of a buffer version. <see cref="Kind"/> is the XSharpLexer token type the old lexer gives
    /// the piece (for trivia too, for example WS, NL, SL_COMMENT); the text is taken from the source on request.
    /// </summary>
    internal readonly struct XsToken
    {
        public readonly int Kind;
        public readonly int Start;
        public readonly int Length;
        public readonly XsTokenRole Role;
        public readonly bool IsUdcKeyword;
        /// <summary>The lexer kind of the word of a UDC keyword (the kind of XSharpToken.Original); <see cref="Kind"/> otherwise.</summary>
        public readonly int OriginalKind;

        public XsToken(int kind, int start, int length, XsTokenRole role, bool isUdcKeyword)
            : this(kind, start, length, role, isUdcKeyword, kind)
        {
        }

        public XsToken(int kind, int start, int length, XsTokenRole role, bool isUdcKeyword, int originalKind)
        {
            Kind = kind;
            Start = start;
            Length = length;
            Role = role;
            IsUdcKeyword = isUdcKeyword;
            OriginalKind = originalKind;
        }

        /// <summary>The position after the last character.</summary>
        public int End => Start + Length;

        /// <summary>
        /// True for the roles the old lexer puts on the hidden channel (whitespace, comments, line continuations, line
        /// breaks). Doc comments are on their own channel and are not hidden.
        /// </summary>
        public bool IsHidden => Role == XsTokenRole.Whitespace || Role == XsTokenRole.Comment
            || Role == XsTokenRole.LineContinuation || Role == XsTokenRole.EndOfLine;
    }
}
