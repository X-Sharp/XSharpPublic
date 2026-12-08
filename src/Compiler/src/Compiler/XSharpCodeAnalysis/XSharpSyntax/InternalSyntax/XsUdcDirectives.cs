//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.Text;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// One directive line of a file for its UDC rule set (<see cref="XsUdcRuleSets"/>): <see cref="Start"/> is the directive's
    /// start (its first parsed token), <see cref="FirstLine"/> its 0-based line, <see cref="LineCount"/> the lines it spans with
    /// its ';' continuation lines, and <see cref="Text"/> the text from the start of the first line through the end of the last
    /// line, without the final line break (so a column in the text is the column in the file).
    /// </summary>
    internal readonly struct XsUdcDirective
    {
        public XsUdcDirective(int start, int firstLine, int lineCount, string text)
        {
            Start = start;
            FirstLine = firstLine;
            LineCount = lineCount;
            Text = text;
        }

        public int Start { get; }
        public int FirstLine { get; }
        public int LineCount { get; }
        public string Text { get; }

        public override string ToString() => Start + "@" + FirstLine + "+" + LineCount + ": " + Text;
    }

    /// <summary>The directive lines of a file, in document order, for <see cref="XsUdcRuleSets"/>.</summary>
    internal static class XsUdcDirectives
    {
        /// <summary>
        /// The directives that start at <paramref name="directiveStarts"/> (in document order; IdeParseResult.DirectiveStarts or
        /// <see cref="Walk(XsSyntaxTree)"/>): each from the start of its line through its ';' continuation lines. A line continues when its last
        /// non-blank character outside a comment is ';' (the lexer's LINE_CONT: only blanks, block comments and a '//' comment
        /// may follow it).
        /// </summary>
        internal static IReadOnlyList<XsUdcDirective> Of(SourceText text, IReadOnlyList<int> directiveStarts)
        {
            if (directiveStarts == null || directiveStarts.Count == 0)
            {
                return Array.Empty<XsUdcDirective>();
            }
            // the line bounds come from the characters, not from text.Lines: the incremental parse resolves the rule set on the edited
            // text, and Roslyn's CompositeText (SourceText.WithChanges) answers a line number one too high behind a CRLF that the
            // change splits, so its line table cannot be indexed there. Only FirstLine (the IDE's directive lookup, which
            // works on flat texts) reads it.
            var lines = text.Lines;
            var result = new XsUdcDirective[directiveStarts.Count];
            for (int i = 0; i < result.Length; i++)
            {
                int start = directiveStarts[i];
                int lineStart = LineStart(text, start);
                int lineEnd = LineEnd(text, start);
                int count = 1;
                int from = start;
                while (EndsWithContinuation(text, from, lineEnd) && lineEnd < text.Length)
                {
                    from = NextLineStart(text, lineEnd);
                    lineEnd = LineEnd(text, from);
                    count++;
                }
                result[i] = new XsUdcDirective(start, lines.IndexOf(start), count, text.ToString(TextSpan.FromBounds(lineStart, lineEnd)));
            }
            return result;
        }

        /// <summary>A line break character as Roslyn's line table counts it (CR, LF, NEL, LS, PS).</summary>
        internal static bool IsLineBreak(char c) => c == '\r' || c == '\n' || c == '\u0085' || c == (char)0x2028 || c == (char)0x2029;

        /// <summary>The start of the line that holds <paramref name="position"/> (behind the line break in front of it), from the characters.</summary>
        internal static int LineStart(SourceText text, int position)
        {
            int i = Math.Min(Math.Max(position, 0), text.Length);
            while (i > 0 && !IsLineBreak(text[i - 1]))
            {
                i--;
            }
            return i;
        }

        /// <summary>The end of the line that holds <paramref name="position"/> (in front of its line break), from the characters.</summary>
        internal static int LineEnd(SourceText text, int position)
        {
            int i = Math.Min(Math.Max(position, 0), text.Length);
            while (i < text.Length && !IsLineBreak(text[i]))
            {
                i++;
            }
            return i;
        }

        /// <summary>The start of the line behind the line break at <paramref name="lineEnd"/> (CRLF is one line break).</summary>
        private static int NextLineStart(SourceText text, int lineEnd)
        {
            if (lineEnd >= text.Length)
            {
                return text.Length;
            }
            return text[lineEnd] == '\r' && lineEnd + 1 < text.Length && text[lineEnd + 1] == '\n' ? lineEnd + 2 : lineEnd + 1;
        }

        /// <summary>
        /// The directive starts of the old text moved through the single change <paramref name="change"/> (the incremental parse):
        /// a start before the change stays, one behind it moves by the change's length delta. Null when a start is in
        /// the change or at one of its ends (the edit may touch the directive, or join or split its line): the caller parses in
        /// full.
        /// </summary>
        internal static IReadOnlyList<int>? Shift(IReadOnlyList<int> starts, TextChangeRange change)
        {
            if (starts == null || starts.Count == 0)
            {
                return starts;
            }
            int from = change.Span.Start;
            int to = change.Span.End;
            int delta = change.NewLength - change.Span.Length;
            int[]? result = null;
            for (int i = 0; i < starts.Count; i++)
            {
                int start = starts[i];
                if (start >= from && start <= to)
                {
                    return null;
                }
                if (start > to && delta != 0)
                {
                    if (result == null)
                    {
                        result = new int[starts.Count];
                        for (int k = 0; k < i; k++)
                        {
                            result[k] = starts[k];
                        }
                    }
                    result[i] = start + delta;
                }
                else if (result != null)
                {
                    result[i] = start;
                }
            }
            return result ?? starts;
        }

        /// <summary>
        /// The text from <paramref name="start"/> to <paramref name="end"/> (one line) ends with a ';' that continues the line:
        /// behind it only blanks, block comments that end on the line and a '//' or '&amp;&amp;' comment. A '//' comment, an open block
        /// comment or an open string literal in front of the last ';' ends the search.
        /// </summary>
        private static bool EndsWithContinuation(SourceText text, int start, int end)
        {
            int i = start;
            while (i < end)
            {
                char c = text[i];
                if (c == '"' || c == '\'')
                {
                    int close = IndexOf(text, c, i + 1, end);
                    if (close < 0)
                    {
                        return false;       // an open string literal: the lexer does not see a ';' in it
                    }
                    i = close + 1;
                    continue;
                }
                if (c == '/' && i + 1 < end && text[i + 1] == '/')
                {
                    break;
                }
                if (c == '/' && i + 1 < end && text[i + 1] == '*')
                {
                    int close = IndexOfBlockEnd(text, i + 2, end);
                    if (close < 0)
                    {
                        break;              // a block comment that runs into the next line
                    }
                    i = close + 2;
                    continue;
                }
                if (c == ';')
                {
                    i++;
                    // behind the ';': blanks and block comments, then a line comment or the end of the line
                    while (i < end)
                    {
                        c = text[i];
                        if (c == ' ' || c == '\t')
                        {
                            i++;
                        }
                        else if (c == '/' && i + 1 < end && text[i + 1] == '*')
                        {
                            int close = IndexOfBlockEnd(text, i + 2, end);
                            if (close < 0)
                            {
                                return false;
                            }
                            i = close + 2;
                        }
                        else if ((c == '/' || c == '&') && i + 1 < end && text[i + 1] == c)
                        {
                            return true;
                        }
                        else
                        {
                            break;
                        }
                    }
                    if (i >= end)
                    {
                        return true;
                    }
                    continue;
                }
                i++;
            }
            return false;
        }

        private static int IndexOf(SourceText text, char c, int from, int end)
        {
            for (int i = from; i < end; i++)
            {
                if (text[i] == c)
                {
                    return i;
                }
            }
            return -1;
        }

        private static int IndexOfBlockEnd(SourceText text, int from, int end)
        {
            for (int i = from; i + 1 < end; i++)
            {
                if (text[i] == '*' && text[i + 1] == '/')
                {
                    return i;
                }
            }
            return -1;
        }

        /// <summary>
        /// The starts of the directive lines of <paramref name="tree"/>, in document order, defined as the IDE adapter defines them
        /// (XSharp.Syntax.Ide BlockBuilder.Directives over TreeScan): for each <see cref="XsSyntaxKind.PreprocessorLineTrivia"/> the
        /// start of its first token on the default or the preprocessor channel, its text lexed alone with the tree's options; a
        /// trivia without such a token gives none. The tree's lexer kind lexes the trivia texts (<see cref="XsSyntaxTree.Lexer"/>).
        /// </summary>
        internal static IReadOnlyList<int> Walk(XsSyntaxTree tree) => Walk(tree, tree.Lexer);

        /// <summary><see cref="Walk(XsSyntaxTree)"/> with the trivia texts lexed by <paramref name="lexer"/> (the parity checks).</summary>
        internal static IReadOnlyList<int> Walk(XsSyntaxTree tree, XsLexerKind lexer)
        {
            var result = new List<int>();
            var text = tree.Text;
            var stack = new Stack<(GreenNode Node, int Position)>();
            stack.Push((tree.Root.Green, tree.Root.Position));
            while (stack.Count > 0)
            {
                var (node, start) = stack.Pop();
                if (node.IsToken)
                {
                    int afterLeading = AddDirectives(result, text, tree, lexer, node.GetLeadingTriviaCore(), start);
                    AddDirectives(result, text, tree, lexer, node.GetTrailingTriviaCore(), afterLeading + node.Width);
                    continue;
                }
                // the children go on the stack last to first, so the first child comes off first
                int end = start + node.FullWidth;
                for (int i = node.SlotCount - 1; i >= 0; i--)
                {
                    var child = node.GetSlot(i);
                    if (child != null)
                    {
                        end -= child.FullWidth;
                        stack.Push((child, end));
                    }
                }
            }
            return result;
        }

        /// <summary>Adds the directive start of each preprocessor line in a trivia list (or a single trivia) at <paramref name="position"/>; returns its end.</summary>
        private static int AddDirectives(List<int> result, SourceText text, XsSyntaxTree tree, XsLexerKind lexer, GreenNode? trivia, int position)
        {
            if (trivia == null)
            {
                return position;
            }
            if (!trivia.IsList)
            {
                AddDirective(result, text, tree, lexer, trivia, position);
                return position + trivia.FullWidth;
            }
            for (int i = 0; i < trivia.SlotCount; i++)
            {
                var item = trivia.GetSlot(i);
                if (item != null)
                {
                    AddDirective(result, text, tree, lexer, item, position);
                    position += item.FullWidth;
                }
            }
            return position;
        }

        private static void AddDirective(List<int> result, SourceText text, XsSyntaxTree tree, XsLexerKind lexer, GreenNode trivia, int position)
        {
            if ((XsSyntaxKind)trivia.RawKind != XsSyntaxKind.PreprocessorLineTrivia || trivia.FullWidth == 0)
            {
                return;
            }
            foreach (var t in XsAntlrTokens.Tokens(lexer, XsAntlrLexSite.UdcDirectives, text.ToString(new TextSpan(position, trivia.FullWidth)), "", tree.Options))
            {
                if (t.Type < 0)
                {
                    continue;   // end of file
                }
                if (t.Channel == XSharpLexer.DefaultTokenChannel || t.Channel == XSharpLexer.PREPROCESSORCHANNEL)
                {
                    result.Add(position + t.StartIndex);
                    return;
                }
            }
        }
    }
}
