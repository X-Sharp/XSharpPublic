//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The two token sources over a fixture text: the old path as the classifier builds it
    /// (the VSParser lexer with the preprocessor over the whole file) and the new path (the token view of the new parser).
    /// </summary>
    internal static class SeamFixtures
    {
        /// <summary>
        /// The document path of both sources: the old lexer's file name, and the new parse's
        /// SourcePath, so that the rule location of a rule of the document itself names the same file on both paths.
        /// </summary>
        internal const string DocumentPath = "test.prg";

        /// <summary>The old path: the whole-file VSParser lex; LexText lexes the line alone as XDocument.LexLineAlone does.</summary>
        internal static LexerTokenSource Old(string text, params string[] vsValues)
        {
            var options = XSharpParseOptions.FromVsValues(vsValues.ToList());
            return new LexerTokenSource(Lex(text, options), text, 1,
                (lineText, lineStart, line) => LexAlone(lineText, lineStart, line, options));
        }

        /// <summary>The whole-file VSParser lex the old source of <see cref="Old"/> is built from.</summary>
        internal static IList<IToken> LexWhole(string text, params string[] vsValues)
            => Lex(text, XSharpParseOptions.FromVsValues(vsValues.ToList()));

        /// <summary>The new path: the token view of the new parser's parse of <paramref name="text"/> with the document's UDC rules
        /// (built here): the matcher view (UDC pieces and their rules from the matcher per statement) and the rules for
        /// the UDC keywords of a line lexed alone.</summary>
        internal static TreeTokenSource New(string text, string dialect, params string[] vsValues)
        {
            var result = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = dialect, VsValues = vsValues, SourcePath = DocumentPath }).Current;
            Assert.NotNull(result.Tokens);
            var rules = UdcDocumentRules.Of(result);
            Assert.NotNull(rules);
            rules.EnsureBuilt();
            return new TreeTokenSource(result.Tokens.WithUdcRules(rules), text, 1, rules);
        }

        /// <summary><see cref="New"/> on the plain view with the rules as they come from the parse result (not built here) and
        /// <paramref name="counters"/>, as the classifier installs it; <paramref name="path"/> the document's path
        /// (<see cref="DocumentPath"/> when null). Parsed cached-only, as on the UI thread, so the rules of a key
        /// nothing has built yet stay unbuilt (a parse off the UI thread builds them itself).</summary>
        internal static TreeTokenSource NewCounted(string text, string dialect, TokenSeamCounters counters, string path = null,
            System.Action<System.Exception> log = null)
        {
            IdeParseResult result;
            using (XsIdeDocument.CachedUdcRulesOnly())
            {
                result = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = dialect, SourcePath = path ?? DocumentPath }).Current;
            }
            Assert.NotNull(result.Tokens);
            var rules = UdcDocumentRules.Of(result);
            Assert.NotNull(rules);
            return new TreeTokenSource(result.Tokens, text, 1, rules, counters, null, log);
        }

        /// <summary><see cref="New"/> without the UDC rules: no UDC keyword is marked (no word list).</summary>
        internal static TreeTokenSource NewWithoutRules(string text, string dialect, params string[] vsValues)
        {
            var result = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = dialect, VsValues = vsValues, SourcePath = DocumentPath }).Current;
            Assert.NotNull(result.Tokens);
            return new TreeTokenSource(result.Tokens, text, 1);
        }

        /// <summary>No old-lexer fallback: the lexer-only source of <paramref name="text"/>
        /// (TreeTokenSource.LexOnly: the new lexer alone, no parse) with the options of <see cref="New"/>; UDC words marked only when
        /// the document's rule set is cached already (never built here).</summary>
        internal static TreeTokenSource LexOnly(string text, string dialect, params string[] vsValues)
            => TreeTokenSource.LexOnly(text, DocumentPath, dialect, vsValues, 1, null, null);

        /// <summary>
        /// The classifier's per-line lists (XSharpClassifier.BuildColorClassifications, MaterializeTokens), the loop copied: the
        /// list of line n holds the tokens whose 1 based Line is n + 1; lines without a list are empty here.
        /// </summary>
        internal static IList<IList<IToken>> XDocumentLines(IList<IToken> tokens)
        {
            var lineTokens = new Dictionary<int, IList<IToken>>();
            IList<IToken> currentLine = null;
            int iLastLine = -1;
            for (var iToken = 0; iToken < tokens.Count; iToken++)
            {
                var token = tokens[iToken];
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
            int count = lineTokens.Count == 0 ? 0 : lineTokens.Keys.Max() + 1;
            var result = new List<IList<IToken>>(count);
            for (int line = 0; line < count; line++)
                result.Add(lineTokens.TryGetValue(line, out var list) ? list : new List<IToken>());
            return result;
        }

        /// <summary>The members of the tokens the consumers read.</summary>
        /// <param name="compareColumn">False skips Column (the old lexer's Column after a token over several lines, see
        /// LineTokensTests.TreeSource_LineTokens_EqualLexerSource).</param>
        internal static void AssertSameTokens(IList<IToken> expected, IList<IToken> actual, string context = "", bool compareColumn = true)
        {
            Assert.True(expected.Count == actual.Count, context + ": count " + expected.Count + " != " + actual.Count
                + "\n expected " + Show(expected) + "\n actual   " + Show(actual));
            for (int i = 0; i < expected.Count; i++)
            {
                var e = expected[i];
                var a = actual[i];
                string at = context + " token " + i + " (" + Show(e) + " / " + Show(a) + ")";
                Assert.True(e.Type == a.Type, at + ": Type");
                Assert.True(e.Text == a.Text, at + ": Text");
                Assert.True(e.StartIndex == a.StartIndex, at + ": StartIndex");
                Assert.True(e.StopIndex == a.StopIndex, at + ": StopIndex");
                Assert.True(e.Line == a.Line, at + ": Line " + e.Line + " / " + a.Line);
                Assert.True(!compareColumn || e.Column == a.Column, at + ": Column " + e.Column + " / " + a.Column);
                Assert.True(e.Channel == a.Channel, at + ": Channel " + e.Channel + " / " + a.Channel);
                if (e.Type == XSharpLexer.UDC_KEYWORD)
                    Assert.True(((XSharpToken)e).Original.Type == ((XSharpToken)a).Original.Type, at + ": Original.Type");
            }
        }

        internal static string Show(IList<IToken> tokens) => string.Join(" ", tokens.Select(Show));

        internal static string Show(IToken t)
            => "[" + (t.Text ?? "").Replace("\r", "\\r").Replace("\n", "\\n") + "|" + t.Type + "|" + t.StartIndex + ".." + t.StopIndex
                + "|L" + t.Line + "C" + t.Column + "|ch" + t.Channel + "]";

        private static IList<IToken> Lex(string text, XSharpParseOptions options)
        {
            XSharp.Parser.VsParser.Lex(text, DocumentPath, options, new NullErrorListener(), out ITokenStream stream, out _);
            return ((BufferedTokenStream)stream).GetTokens();
        }

        /// <summary>XDocument.LexLineAlone on a line it lexes alone, with the options of
        /// <paramref name="vsValues"/>.</summary>
        internal static IList<IToken> LexAlone(string lineText, int lineStart, int line, params string[] vsValues)
            => LexAlone(lineText, lineStart, line, XSharpParseOptions.FromVsValues(vsValues.ToList()));

        /// <summary>XDocument.LexLineAlone on a line it lexes alone: indexes offset, Line the 0 based line number.</summary>
        private static IList<IToken> LexAlone(string lineText, int lineStart, int line, XSharpParseOptions options)
        {
            var tokens = new List<IToken>();
            tokens.AddRange(Lex(lineText, options));
            foreach (var token in tokens)
            {
                if (token is XSharpToken xt)
                {
                    xt.StartIndex += lineStart;
                    xt.StopIndex += lineStart;
                    xt.Line = line;
                }
            }
            return tokens;
        }

        private sealed class NullErrorListener : XSharp.Parser.VsParser.IErrorListener
        {
            public void ReportError(string fileName, LinePositionSpan span, string errorCode, string message, object[] args) { }
            public void ReportWarning(string fileName, LinePositionSpan span, string errorCode, string message, object[] args) { }
        }
    }
}
