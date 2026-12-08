//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using LanguageService.SyntaxTree;

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>
    /// Lexes <paramref name="lineText"/> alone (no context) as the 0 based <paramref name="line"/> that starts at
    /// <paramref name="lineStart"/>; the old path's one-line lex (XDocument.LexLineAlone), see LexerTokenSource.
    /// </summary>
    internal delegate IList<IToken> LineLexer(string lineText, int lineStart, int line);

    /// <summary>
    /// The tokens of one buffer version. Immutable; line numbers are 0 based and follow the line
    /// breaks of the editor (CR LF, CR, LF, U+0085, U+2028, U+2029). No VS types: the colorizer core works on this only.
    /// </summary>
    internal interface IXsTokenSource
    {
        /// <summary>The buffer version the tokens belong to.</summary>
        int Version { get; }

        /// <summary>Number of lines of the text (an empty last line after a final line break counts).</summary>
        int LineCount { get; }

        string GetText(int start, int length);

        /// <summary>The piece that contains <paramref name="position"/>; at a gap or past the end the last piece that
        /// starts before it; default when there is none.</summary>
        XsToken TokenAt(int position);

        /// <summary>
        /// All pieces that intersect <paramref name="line"/>, in order, whitespace and comments included; a piece that
        /// spans several lines is in the list of every line it touches. With <paramref name="withContinuation"/> the
        /// following lines that are joined by line continuations are included. Empty for a line out of range.
        /// </summary>
        IReadOnlyList<XsToken> TokensOnLine(int line, bool withContinuation);

        /// <summary>The 0 based line that holds <paramref name="position"/> (clamped to the text).</summary>
        int LineOf(int position);

        // ---- the IToken lines of the consumers ----

        /// <summary>The position of the first character of the 0 based <paramref name="line"/> (in range).</summary>
        int LineStart(int line);

        /// <summary>
        /// The tokens that start on <paramref name="line"/> (grouped by start line as XDocument's per-line lists), in a new list
        /// per call; empty for a line of length 0 (without its line break) or out of range, as XDocument.TokensInSingleLine.
        /// With <paramref name="withContinuation"/> the tokens of the following lines are appended while their line flags
        /// (<see cref="ColorCore.FlagsOf"/>) hold <see cref="LineFlags.IsContinued"/>. Line is 1 based, Column 0 based.
        /// </summary>
        IList<IToken> LineTokens(int line, bool withContinuation);

        /// <summary>A lex of <paramref name="lineText"/> alone, no context, as the 0 based <paramref name="line"/> that starts at
        /// <paramref name="lineStart"/> (for a line typed after this source's version).</summary>
        IList<IToken> LexText(string lineText, int lineStart, int line);

        /// <summary>
        /// True when no piece that intersects <paramref name="line"/> is code other than EOS, the end of file and
        /// TEXT_STRING_CONST: a line in a block comment, an excluded #ifdef branch, a text block, or a preprocessor, comment or
        /// empty line. Always false on the old path (B2).
        /// </summary>
        bool IsNonCodeLine(int line);

        /// <summary>Null when <see cref="IsNonCodeLine"/>; else <see cref="LexText"/> of the line's own text (without its line
        /// break), an empty list for an empty line.</summary>
        IList<IToken> LexLine(int line);

        /// <summary>True when <see cref="LineTokens"/> returns new token objects per call: compare tokens by position, not by
        /// reference.</summary>
        bool CopiesTokens { get; }
    }
}
