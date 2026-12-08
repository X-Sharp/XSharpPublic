//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The line reads of the lookup (the statement's first token for a
    /// pseudo-function, the UDC keyword case) and of quick info (the UDC keyword at the start of the line) on the old source
    /// (as today) and on the new source (same answer; the UDC rule location on the new path: UdcLookupTests).
    /// </summary>
    public class LookupLineTests
    {
        private static string[] Values(string dialect) => new[] { "dialect:" + dialect };

        private static string Join(params string[] lines) => string.Join("\r\n", lines);

        private static readonly string[] Lines =
        {
            "FUNCTION F(x, lOk) AS VOID",           // 0
            "    IIF(lOk, Foo(), Bar())",           // 1
            "    x := IIF(lOk, 1, 2)",              // 2
            "    DEFAULT x TO 1",                   // 3 (VO: a UDC)
            "DEFAULT x TO 2",                       // 4 (VO: a UDC in column 0)
            "    RETURN",                           // 5
        };

        private static readonly string Text = Join(Lines);

        private static LexerTokenSource Old() => SeamFixtures.Old(Text, Values("VO"));

        private static TreeTokenSource New() => SeamFixtures.New(Text, "VO", Values("VO"));

        /// <summary>The IIF token of <paramref name="line"/> from a fresh token list (TokenListCore.GetTokenList), as the
        /// lookup gets it: the caret right after "IIF".</summary>
        private static IToken IifToken(IXsTokenSource s, int line)
        {
            int column = Lines[line].IndexOf("IIF") + 3;
            var tokens = TokenListCore.GetTokenList(s, line, s.LineStart(line) + column, false, out _);
            var iif = tokens.Single(t => t.Type == XSharpLexer.IIF);
            Assert.True(XSharpLexer.IsPseudoFunction(iif.Type));
            return iif;
        }

        private static void AssertFirstTokenOfStatement(IXsTokenSource s)
        {
            Assert.True(XSharpLookup.IsFirstTokenOfStatement(s, IifToken(s, 1)));
            Assert.False(XSharpLookup.IsFirstTokenOfStatement(s, IifToken(s, 2)));
        }

        [Fact]
        public void FirstTokenOfStatement_PseudoFunction_BothSources()
        {
            var old = Old();
            var tree = New();
            Assert.False(old.CopiesTokens);
            Assert.True(tree.CopiesTokens);
            AssertFirstTokenOfStatement(old);
            AssertFirstTokenOfStatement(tree);
        }

        private static XSharpToken DefaultToken(IXsTokenSource s)
            => (XSharpToken)s.LineTokens(3, false).First(t => t.Text == "DEFAULT");

        /// <summary>A source without rules (the plain view) marks no UDC keyword (no word list), so its DEFAULT has no rule
        /// location and no UDC symbol (the matcher source has one, UdcLookupTests).</summary>
        [Fact]
        public void UdcSymbol_SourceWithoutRules_IsNull()
        {
            var token = DefaultToken(SeamFixtures.NewWithoutRules(Text, "VO", Values("VO")));
            Assert.NotEqual(XSharpLexer.UDC_KEYWORD, token.Type);
            Assert.Null(token.UDCLocation);
            Assert.Null(XSharpLookup.UdcSymbol(token));
        }

        [Fact]
        public void UdcSymbol_OldSource_AsToday()
        {
            var token = DefaultToken(Old());
            Assert.Equal(XSharpLexer.UDC_KEYWORD, token.Type);
            Assert.NotNull(token.UDCLocation);
            var symbol = XSharpLookup.UdcSymbol(token);
            Assert.NotNull(symbol);
            var member = Assert.IsType<XSourceMemberSymbol>(symbol);
            // the rule's file is the installed standard header; its folder and the rule's line and column depend on the installed
            // header, so only the file name and that the rule has a location
            Assert.Equal("XCommand|DEFAULT|XSharpDefs.xh|True", member.Kind + "|" + member.Name + "|"
                + System.IO.Path.GetFileName(member.File.FullPath) + "|" + (member.Parent == member.File.GlobalType));
            Assert.True(member.StartLine >= 0, "the rule has a line");
            Assert.True(member.StartColumn >= 0, "the rule has a column");
            // range and interval from the rule location in the token, as today
            Assert.Equal(token.UDCLocation.StartIndex, member.Start);
            Assert.Equal(token.UDCLocation.Line - 1, member.StartLine);     // TextRange: 0 based line
        }

        /// <summary>Quick info's re-read (XSharpQuickInfo): the line of the last token of the list under the cursor, with the
        /// continued lines; the check reads its first token, whitespace included (today: an indented UDC line starts with WS
        /// and is not seen as a UDC line; a UDC keyword in column 0 is).</summary>
        private static void AssertQuickInfoLine(IXsTokenSource s)
        {
            // cursor on "x" of "    DEFAULT x TO 1" (column 12): the first token is the indentation
            var tokens = TokenListCore.GetTokensUnderCursor(s, 3, s.LineStart(3) + 12, false, out _);
            var lastToken = tokens.Last();
            Assert.Equal("x", lastToken.Text);
            var lineTokens = s.LineTokens(lastToken.Line - 1, true);
            Assert.Equal(XSharpLexer.WS, lineTokens.First()?.Type);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, lineTokens[1].Type);
            // cursor on "x" of "DEFAULT x TO 2" (column 8): the first token is the UDC keyword
            tokens = TokenListCore.GetTokensUnderCursor(s, 4, s.LineStart(4) + 8, false, out _);
            lastToken = tokens.Last();
            Assert.Equal("x", lastToken.Text);
            lineTokens = s.LineTokens(lastToken.Line - 1, true);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, lineTokens.First()?.Type);
            Assert.Equal("DEFAULT", lineTokens[0].Text);
            // a line without a UDC keyword
            tokens = TokenListCore.GetTokensUnderCursor(s, 2, s.LineStart(2) + 4, false, out _);
            lastToken = tokens.Last();
            Assert.Equal("x", lastToken.Text);
            Assert.NotEqual(XSharpLexer.UDC_KEYWORD, s.LineTokens(lastToken.Line - 1, true).First()?.Type);
        }

        [Fact]
        public void QuickInfoLine_FirstTokenUdc_BothSources()
        {
            AssertQuickInfoLine(Old());
            AssertQuickInfoLine(New());
        }
    }
}
