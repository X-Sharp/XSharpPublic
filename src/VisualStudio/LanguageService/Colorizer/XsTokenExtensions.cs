//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// No Microsoft.VisualStudio types in this folder: the files are linked into
// the color seam tool.
using System.Collections.Generic;
using LanguageService.SyntaxTree;

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>The text, line and column of a piece, and helpers the two sources share for their IToken lines.</summary>
    internal static class XsTokenExtensions
    {
        /// <summary>The text of <paramref name="t"/> as the source gives it (<see cref="IXsTokenSource.GetText"/>).</summary>
        internal static string TextOf(this IXsTokenSource s, XsToken t) => s.GetText(t.Start, t.Length);

        /// <summary>The 0 based line <paramref name="t"/> starts on.</summary>
        internal static int LineOf(this IXsTokenSource s, XsToken t) => s.LineOf(t.Start);

        /// <summary>The 0 based column of the start of <paramref name="t"/> on its start line.</summary>
        internal static int ColumnOf(this IXsTokenSource s, XsToken t) => t.Start - s.LineStart(s.LineOf(t.Start));

        /// <summary>
        /// The end of the line that starts at <paramref name="lineStart"/> without its line break (CR LF, CR, LF, U+0085,
        /// U+2028, U+2029); <paramref name="nextLineStart"/> is the start of the next line or the text length.
        /// </summary>
        internal static int LineEnd(string text, int lineStart, int nextLineStart)
        {
            int end = nextLineStart;
            if (end > lineStart)
            {
                char ch = text[end - 1];
                if (ch == '\n')
                {
                    end--;
                    if (end > lineStart && text[end - 1] == '\r')
                        end--;
                }
                else if (ch == '\r' || ch == '\u0085' || ch == '\u2028' || ch == '\u2029')
                {
                    end--;
                }
            }
            return end;
        }

        /// <summary>
        /// <see cref="IXsTokenSource.LineTokens"/> with continuation: the tokens of <paramref name="line"/>, then those of every
        /// following line while its flags hold IsContinued (XDocument.GetTokensInLineAndFollowing).
        /// </summary>
        internal static IList<IToken> LineTokensWithContinuation(IXsTokenSource s, int line)
        {
            var result = new List<IToken>(s.LineTokens(line, false));
            for (int next = line + 1; next < s.LineCount && ColorCore.FlagsOf(s, next).HasFlag(LineFlags.IsContinued); next++)
                result.AddRange(s.LineTokens(next, false));
            return result;
        }
    }
}
