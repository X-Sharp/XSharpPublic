//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;

namespace XSharp.Syntax.Ide
{
    /// <summary>A token of a trivia's text, at its position in the file.</summary>
    internal readonly struct LexedToken
    {
        public LexedToken(int type, int channel, int start, int stop, string text)
        {
            Type = type;
            Channel = channel;
            Start = start;
            Stop = stop;
            Text = text;
        }

        /// <summary>XSharpLexer token type.</summary>
        public int Type { get; }
        public int Channel { get; }
        /// <summary>Start offset in the file.</summary>
        public int Start { get; }
        /// <summary>Inclusive stop offset in the file (Stop = Start - 1 for an empty token).</summary>
        public int Stop { get; }
        /// <summary>The token text as the lexer reports it (IToken.Text).</summary>
        public string Text { get; }

        /// <summary>
        /// A token XsParser reads (its token list holds the default and the preprocessor channel); the others are
        /// whitespace and comments.
        /// </summary>
        public bool IsParsed => Channel == TokenDefaultChannel || Channel == XSharpLexer.PREPROCESSORCHANNEL;

        private const int TokenDefaultChannel = 0;
    }

    /// <summary>
    /// Lexes a part of the source (a preprocessor line or skipped tokens, which the new tree keeps as trivia text or as
    /// unparsed tokens) with the tree's lexer options, the way XsParser's token list has them: with the token types of the
    /// lexer, on their channels, with the lexer's token texts.
    /// </summary>
    internal static class SourceLexer
    {
        /// <summary>Test hook: called just before a native <see cref="LexText(string, int, XSharpParseOptions, InternalSyntax.XsLexerKind)"/>; a test makes it throw. Thread-static; the test resets it in a finally.</summary>
        [System.ThreadStatic]
        internal static System.Action NativeFailureHook;

        private static int s_failureTraced;

        /// <summary>All tokens of the trivia (every channel, without the end-of-file token), in order.</summary>
        internal static List<LexedToken> Lex(XsSyntaxTree tree, SyntaxTrivia trivia)
            => Lex(tree, trivia.FullSpan.Start, trivia.FullSpan.End);

        /// <summary>
        /// All tokens of the source from <paramref name="start"/> to <paramref name="end"/> (exclusive), lexed on their own:
        /// <paramref name="start"/> should be the start of a line (or only white space in front of it). The lexer ends its
        /// input with an empty EOS token.
        /// </summary>
        internal static List<LexedToken> Lex(XsSyntaxTree tree, int start, int end)
        {
            if (end <= start)
            {
                return new List<LexedToken>();
            }
            return LexText(tree.Text.ToString(TextSpan.FromBounds(start, end)), start, tree.Options, tree.Lexer);
        }

        /// <summary><see cref="LexText(string, int, XSharpParseOptions, InternalSyntax.XsLexerKind)"/> with today's lexer.</summary>
        internal static List<LexedToken> LexText(string text, int offset, XSharpParseOptions options)
            => LexText(text, offset, options, InternalSyntax.XsLexerKind.Antlr);

        /// <summary>
        /// All tokens of <paramref name="text"/> lexed alone with <paramref name="options"/> (every channel, without the end-of-file
        /// token), positions offset by <paramref name="offset"/>, in order: the one place that lexes short texts here. With
        /// <see cref="InternalSyntax.XsLexerKind.Native"/> (the tree's lexer) the tokens come from the native lexer
        /// (<see cref="InternalSyntax.XsAntlrTokens.Tokens"/>, equal to XSharpLexer's) and no XSharpLexer is built; a failure of the
        /// native lexer propagates, there is no ANTLR fallback.
        /// </summary>
        internal static List<LexedToken> LexText(string text, int offset, XSharpParseOptions options, InternalSyntax.XsLexerKind lexerKind)
        {
            var result = new List<LexedToken>();
            if (string.IsNullOrEmpty(text))
            {
                return result;
            }
            try
            {
                if (lexerKind == InternalSyntax.XsLexerKind.Native)
                {
                    NativeFailureHook?.Invoke();
                }
                foreach (var t in InternalSyntax.XsAntlrTokens.Tokens(lexerKind, InternalSyntax.XsAntlrLexSite.SourceLexer, text, "", options))
                {
                    if (t.Type < 0)
                    {
                        continue;   // end of file
                    }
                    result.Add(new LexedToken(t.Type, t.Channel, offset + t.StartIndex, offset + t.StopIndex, t.Text ?? ""));
                }
            }
            catch (System.Exception e) when (lexerKind == InternalSyntax.XsLexerKind.Native)
            {
                // No fallback to today's lexer; traced once per process, counted as XsLex.File counts it, and rethrown
                if (System.Threading.Interlocked.Exchange(ref s_failureTraced, 1) == 0)
                {
                    System.Diagnostics.Trace.TraceWarning("SourceLexer: the native lexer failed: {0}", e);
                }
                InternalSyntax.XsLexCounters.Count(InternalSyntax.XsLexRoute.AntlrInternalFailure);
                throw;
            }
            return result;
        }

        /// <summary>
        /// The tokens of the source from <paramref name="start"/> to <paramref name="end"/> (exclusive) as the lexing of the whole file
        /// has them (IdeTokenView): lexed from the start of <paramref name="start"/>'s line to the end of the line that holds the
        /// range's last character, so the lexer sees what surrounds the range on its lines (the start of a line decides about some
        /// tokens; a ';' is a line continuation only before a line end), and only the tokens inside the range kept. When a token of
        /// that lexing crosses a range boundary, the range is lexed on its own.
        /// </summary>
        internal static List<LexedToken> LexInLine(XsSyntaxTree tree, int start, int end)
        {
            if (end <= start)
            {
                return new List<LexedToken>();
            }
            var lines = tree.Text.Lines;
            int from = lines.GetLineFromPosition(start).Start;
            int to = System.Math.Max(end, lines.GetLineFromPosition(end - 1).EndIncludingLineBreak);
            if (from == start && to == end)
            {
                return Lex(tree, start, end);
            }
            var tokens = Lex(tree, from, to);
            var result = new List<LexedToken>(tokens.Count);
            foreach (var t in tokens)
            {
                bool empty = t.Stop < t.Start;
                if (empty ? t.Start < start || t.Start >= end : t.Stop < start || t.Start >= end)
                {
                    continue;           // outside the range
                }
                if (t.Start < start || t.Stop >= end)
                {
                    return Lex(tree, start, end);
                }
                result.Add(t);
            }
            return result;
        }
    }
}
