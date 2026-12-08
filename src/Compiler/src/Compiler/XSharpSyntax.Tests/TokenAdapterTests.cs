//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Reflection;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class TokenAdapterTests
    {
        private static ImmutableArray<XsGreenToken> Lex(string text, XSharpParseOptions? options = null)
            => XsTokenAdapter.Lex(SourceText.From(text), options ?? XSharpParseOptions.Default);

        private static string FullText(IEnumerable<XsGreenToken> tokens)
            => string.Concat(tokens.Select(x => x.ToFullString()));

        private static IEnumerable<XsSyntaxKind> Kinds(GreenNode? trivia)
        {
            if (trivia == null)
            {
                yield break;
            }
            if (trivia.IsTrivia)
            {
                yield return (XsSyntaxKind)trivia.RawKind;
                yield break;
            }
            for (int i = 0; i < trivia.SlotCount; i++)
            {
                var slot = trivia.GetSlot(i);
                if (slot != null)
                {
                    yield return (XsSyntaxKind)slot.RawKind;
                }
            }
        }

        private static IEnumerable<XsSyntaxKind> TrailingKinds(XsGreenToken t) => Kinds(t.TrailingTrivia);

        private static IEnumerable<XsSyntaxKind> LeadingKinds(XsGreenToken t) => Kinds(t.LeadingTrivia);

        [Fact]
        public void Lex_SimpleStatement_TokensAndTrivia()
        {   // "LOCAL x := 1 // c\r\n"
            var t = Lex("LOCAL x := 1 // c\r\n");
            Assert.Equal(new[] { "LOCAL", "x", ":=", "1", "\r\n" }, t.Select(x => x.Text));      // last = EOS
            Assert.Equal(XsSyntaxKind.SingleLineCommentTrivia, TrailingKinds(t[3]).Last(k => k != XsSyntaxKind.WhitespaceTrivia));
            Assert.Equal(XsSyntaxKind.EOS, t[4].Kind);
        }

        [Fact]
        public void Lex_LineContinuation_IsTrivia()
        {   // "x := 1 + ;\r\n  2\r\n"
            var t = Lex("x := 1 + ;\r\n  2\r\n");
            Assert.DoesNotContain(t, x => x.Text == ";");
            Assert.Contains(t.SelectMany(x => LeadingKinds(x).Concat(TrailingKinds(x))), k => k == XsSyntaxKind.LineContinuationTrivia);
            Assert.Equal("x := 1 + ;\r\n  2\r\n", FullText(t));
        }

        [Fact]
        public void Lex_TokenKindsEqualLexerTokenTypes()
        {
            var lexerConsts = typeof(XSharpLexer)
                .GetFields(BindingFlags.Public | BindingFlags.Static)
                .Where(f => f.IsLiteral && f.FieldType == typeof(int))
                .ToDictionary(f => f.Name, f => (int)f.GetRawConstantValue()!);
            int checkedKinds = 0;
            foreach (XsSyntaxKind kind in Enum.GetValues(typeof(XsSyntaxKind)))
            {
                int value = (int)kind;
                if (value < 1 || value > 363)
                {
                    continue;
                }
                Assert.True(lexerConsts.TryGetValue(kind.ToString(), out var expected), "XSharpLexer has no token " + kind);
                Assert.Equal(expected, value);
                checkedKinds++;
            }
            Assert.Equal(363, checkedKinds);
            Assert.Equal(lexerConsts["LAST"], (int)XsSyntaxKind.LAST);
        }

        [Fact]
        public void Lex_BlankLinesAndCommentLines_AreLeadingTriviaOfNextToken()
        {
            var t = Lex("// head\r\n\r\n  /* m */ x := 1\r\n");
            Assert.Equal("x", t[0].Text);
            var leading = LeadingKinds(t[0]).ToList();
            Assert.Contains(XsSyntaxKind.SingleLineCommentTrivia, leading);
            Assert.Contains(XsSyntaxKind.MultiLineCommentTrivia, leading);
            Assert.Contains(XsSyntaxKind.EndOfLineTrivia, leading);
            Assert.Equal("// head\r\n\r\n  /* m */ x := 1\r\n", FullText(t));
        }

        [Fact]
        public void Lex_TrailingTrivia_StopsAtEndOfStatement()
        {
            var t = Lex("a := 1  // one\r\nb := 2\r\n");
            Assert.Equal(new[] { "a", ":=", "1", "\r\n", "b", ":=", "2", "\r\n" }, t.Select(x => x.Text));
            Assert.Equal(new[] { XsSyntaxKind.WhitespaceTrivia, XsSyntaxKind.SingleLineCommentTrivia }, TrailingKinds(t[2]));
            Assert.Null(t[3].TrailingTrivia);
            Assert.Null(t[4].LeadingTrivia);
        }

        [Fact]
        public void Lex_PreprocessorLines_AreTrivia()
        {
            var src = "#define FOO 1\r\n#ifdef FOO\r\nx := 1\r\n#else\r\nx := 2\r\n#endif\r\n";
            var t = Lex(src);
            Assert.Equal(src, FullText(t));
            var all = t.SelectMany(x => LeadingKinds(x).Concat(TrailingKinds(x))).ToList();
            Assert.Contains(XsSyntaxKind.PreprocessorLineTrivia, all);
            Assert.DoesNotContain(t, x => x.Text == "#define" || x.Text == "#ifdef");
        }

        [Fact]
        public void Convert_DisabledChannelText_BecomesDisabledTextTrivia()
        {
            var tokens = new List<IToken>
            {
                Tok(XSharpLexer.ID, "a", 0),
                Tok(XSharpLexer.WS, " ", 1),
                Tok(XSharpLexer.ID, "dead code", XSharpLexer.DEFOUTCHANNEL),
                Tok(XSharpLexer.EOS, "\r\n", 0),
            };
            var t = XsTokenAdapter.Convert(tokens);
            Assert.Equal(new[] { "a", "\r\n" }, t.Select(x => x.Text));
            Assert.Contains(XsSyntaxKind.DisabledTextTrivia, TrailingKinds(t[0]).Concat(LeadingKinds(t[1])));
            Assert.Equal("a dead code\r\n", FullText(t));
        }

        /// <summary>
        /// A line with only excluded tokens: its EOS (left on the default channel by the preprocessor) is part of the disabled
        /// text, and the next excluded line after hidden tokens joins the same trivia.
        /// </summary>
        [Fact]
        public void Convert_ExcludedLines_EosIsDisabledText()
        {
            var tokens = new List<IToken>
            {
                Tok(XSharpLexer.ID, "dead", XSharpLexer.DEFOUTCHANNEL),
                Tok(XSharpLexer.EOS, "\r\n", 0),
                Tok(XSharpLexer.WS, "  ", 1),
                Tok(XSharpLexer.ID, "code", XSharpLexer.DEFOUTCHANNEL),
                Tok(XSharpLexer.EOS, "\r\n", 0),
                Tok(XSharpLexer.ID, "a", 0),
                Tok(XSharpLexer.EOS, "\r\n", 0),
            };
            var t = XsTokenAdapter.Convert(tokens);
            Assert.Equal(new[] { "a", "\r\n" }, t.Select(x => x.Text));
            Assert.Equal(new[] { XsSyntaxKind.DisabledTextTrivia }, LeadingKinds(t[0]));
            Assert.Equal("dead\r\n  code\r\na\r\n", FullText(t));
        }

        [Fact]
        public void Lex_NoFinalNewline_StillRoundTrips()
        {
            var src = "x := 1";
            var t = Lex(src);
            Assert.Equal(src, FullText(t));
        }

        [Fact]
        public void Lex_NormalizedTokenText_RoundTripsSourceText()
        {
            // the lexer removes the '_' from numbers and collapses doubled quotes in the token text
            var src = "a := 300_000_000\r\nb := \"x\"\"y\"\r\n";
            var t = Lex(src);
            Assert.Equal(src, FullText(t));
            Assert.Contains(t, x => x.Text == "300_000_000");
        }

        [Fact]
        public void Lex_DosEndOfFileMarker_TailIsKept()
        {
            // the lexer stops at Ctrl-Z; the rest of the file must not get lost
            var src = "RETURN\r\n\u001a\r\n";
            var t = Lex(src);
            Assert.Equal(src, FullText(t));
            Assert.Equal(XsSyntaxKind.EndOfFileToken, t[t.Length - 1].Kind);
            Assert.Contains(XsSyntaxKind.SkippedTokensTrivia, LeadingKinds(t[t.Length - 1]));
        }

        [Fact]
        public void Lex_TrailingCommentsAtEndOfFile_AreKept()
        {
            var src = "x := 1\r\n// the end\r\n\r\n";
            var t = Lex(src);
            Assert.Equal(src, FullText(t));
            Assert.Equal(XsSyntaxKind.EndOfFileToken, t[t.Length - 1].Kind);
            Assert.Equal(0, t[t.Length - 1].Width);
        }

        [Fact]
        public void GreenToken_WidthsAndMissing()
        {
            var t = Lex("x := 1  // c\r\n");
            var one = t[2];
            Assert.Equal(1, one.Width);
            Assert.Equal(one.FullWidth, one.Width + one.GetLeadingTriviaWidth() + one.GetTrailingTriviaWidth());
            Assert.False(one.IsMissing);
            var missing = XsGreenToken.Missing(XsSyntaxKind.RPAREN);
            Assert.True(missing.IsMissing);
            Assert.Equal(string.Empty, missing.Text);
            Assert.Equal(0, missing.FullWidth);
            Assert.Equal(string.Empty, missing.ToFullString());
        }

        [Theory, MemberData(nameof(Corpus.AllFiles), MemberType = typeof(Corpus))]
        public void RoundTrip_CorpusFiles(string path)
        {
            if (Corpus.KnownGapReason(path) != null)
            {
                return;
            }
            var src = File.ReadAllText(Corpus.ToAbsolute(path));
            var tokens = XsTokenAdapter.Lex(SourceText.From(src), Corpus.OptionsFor(path));
            Assert.Equal(src, FullText(tokens));
        }

        /// <summary>
        /// Without a <c>#pragma options</c> that names memvars the lexed file gets no memvar table (and the conversion no
        /// <c>sources</c> list: MemvarStates takes a null list), and the green tokens are those of the plain conversion of the same
        /// lexer tokens. Also with a pragma option that is not a memvar one.
        /// </summary>
        [Theory]
        [InlineData("FUNCTION F()\r\nLOCAL x := 1\r\n#ifdef FOO\r\nx := 2\r\n#endif\r\nRETURN x\r\n")]
        [InlineData("#pragma options(\"vo1\", on)\r\nFUNCTION F()\r\nLOCAL x := 1\r\nRETURN x\r\n")]
        public void LexFile_WithoutMemvarPragma_NoMemvarTable_SameTokens(string source)
        {
            var green = XsTokenAdapter.LexFile(source, TestParser.VO, "", out _, out _, out var memvarsAt);
            Assert.Null(memvarsAt);

            var tokens = XsTokenAdapter.LexFileTokens(source, TestParser.VO, "", conditionalsOnly: true, out _, out _, out _, out var pragmas);
            var converted = XsTokenAdapter.Convert(tokens);
            Assert.Equal(converted.Select(t => (t.Kind, t.Text)), green.Select(t => (t.Kind, t.Text)));
            Assert.Equal(FullText(converted), FullText(green));

            var oracle = XsTokenAdapter.Convert(tokens, TestParser.VO, pragmas, out var table);
            Assert.Null(table);
            Assert.Equal(converted.Select(t => (t.Kind, t.Text)), oracle.Select(t => (t.Kind, t.Text)));

            Assert.Null(XsTokenAdapter.MemvarStates(null, TestParser.VO, null));
            Assert.Null(XsTokenAdapter.MemvarStates(null, TestParser.VO, pragmas));
        }

        private static IToken Tok(int type, string text, int channel)
        {
            var t = new XSharpToken(type, text) { Channel = channel };
            return t;
        }
    }
}
