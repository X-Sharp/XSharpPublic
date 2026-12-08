//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The per-line IToken lists of the token sources. The old path must hand out
    /// the classifier's own token objects (bit-identical); the new path builds equal tokens, fresh per call.
    /// </summary>
    public class LineTokensTests
    {
        // a block comment over three lines, a ';' continuation, an excluded #ifdef branch, TEXT ... ENDTEXT, '///', a #define
        // with a comment, an empty line, a VO DEFAULT x TO 1 and no final line break
        private static readonly string[] FixtureLines =
        {
            "FUNCTION Start(y) AS VOID",            // 0
            "    LOCAL x AS INT",                   // 1
            "    /* block",                         // 2
            "       comment",                       // 3
            "       end */ x := 1",                 // 4
            "    x := 1 + ;",                       // 5
            "        2",                            // 6
            "#ifdef NOT_DEFINED",                   // 7
            "    x := 3",                           // 8
            "#endif",                               // 9
            "    TEXT",                             // 10
            "    some text",                        // 11
            "    ENDTEXT",                          // 12
            "    /// <summary>doc</summary>",       // 13
            "#define X 1 // c",                     // 14
            "",                                     // 15
            "    DEFAULT y TO 1",                   // 16
            "    RETURN",                           // 17
        };

        private static readonly string Fixture = string.Join("\r\n", FixtureLines);

        private static string[] Values(string dialect) => new[] { "dialect:" + dialect };

        private static LexerTokenSource Old(string dialect) => SeamFixtures.Old(Fixture, Values(dialect));

        private static TreeTokenSource New(string dialect) => SeamFixtures.New(Fixture, dialect, Values(dialect));

        private static int LineStartOf(int line)
        {
            int start = 0;
            for (int i = 0; i < line; i++)
                start += FixtureLines[i].Length + 2;
            return start;
        }

        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void LexerSource_LineTokens_SameObjectsAsXDocument(string dialect)
        {
            var tokens = SeamFixtures.LexWhole(Fixture, Values(dialect));
            var source = new LexerTokenSource(tokens, Fixture, 1);
            var expected = SeamFixtures.XDocumentLines(tokens);
            Assert.False(source.CopiesTokens);
            Assert.Equal(FixtureLines.Length, source.LineCount);
            for (int line = 0; line < source.LineCount; line++)
            {
                // XDocument.TokensInSingleLine: nothing for a line of length 0
                var want = FixtureLines[line].Length == 0 || line >= expected.Count ? new List<IToken>() : expected[line];
                var actual = source.LineTokens(line, false);
                Assert.True(want.Count == actual.Count, "line " + line + ": " + SeamFixtures.Show(want) + " / " + SeamFixtures.Show(actual));
                for (int i = 0; i < want.Count; i++)
                    Assert.Same(want[i], actual[i]);
            }
            // a new list per call
            Assert.NotSame(source.LineTokens(1, false), source.LineTokens(1, false));
        }

        [Fact]
        public void LexerSource_LineTokens_EmptyLineEmpty()
        {
            var source = Old("Core");
            Assert.Empty(source.LineTokens(15, false));
            Assert.Empty(source.LineTokens(-1, false));
            Assert.Empty(source.LineTokens(FixtureLines.Length, false));
        }

        [Fact]
        public void LexerSource_WithContinuation_JoinsContinuedLines()
        {
            const string text = "x := 1 + ;\n  2\ny := 3";
            var source = SeamFixtures.Old(text);
            var line0 = source.LineTokens(0, false);
            var line1 = source.LineTokens(1, false);
            Assert.NotEmpty(line0);
            Assert.NotEmpty(line1);
            var joined = source.LineTokens(0, true);
            var expected = line0.Concat(line1).ToList();
            Assert.Equal(expected.Count, joined.Count);
            for (int i = 0; i < expected.Count; i++)
                Assert.Same(expected[i], joined[i]);
            var alone = source.LineTokens(1, true);
            Assert.Equal(line1.Count, alone.Count);
            for (int i = 0; i < line1.Count; i++)
                Assert.Same(line1[i], alone[i]);
        }

        [Fact]
        public void LexerSource_LexLine_AsXDocumentLexAlone()
        {
            var source = Old("VO");
            Assert.False(source.IsNonCodeLine(3));
            for (int line = 0; line < FixtureLines.Length; line++)
            {
                var actual = source.LexLine(line);
                Assert.NotNull(actual);
                var lineText = FixtureLines[line];
                if (lineText.Length == 0)
                {
                    Assert.Empty(actual);
                    continue;
                }
                // an independent lex of the line alone, positions as XDocument.LexLineAlone leaves them
                var alone = SeamFixtures.LexWhole(lineText, Values("VO"));
                int offset = LineStartOf(line);
                Assert.True(alone.Count == actual.Count, "line " + line + ": " + SeamFixtures.Show(alone) + " / " + SeamFixtures.Show(actual));
                for (int i = 0; i < alone.Count; i++)
                {
                    Assert.Equal(alone[i].Type, actual[i].Type);
                    Assert.Equal(alone[i].Text, actual[i].Text);
                    Assert.Equal(alone[i].StartIndex + offset, actual[i].StartIndex);
                    Assert.Equal(alone[i].StopIndex + offset, actual[i].StopIndex);
                    // today's quirks: Line is set to the 0 based line, but a UDC keyword's Line reads its Original's, which
                    // the rewrite leaves alone (1 based within the line text)
                    var xt = (XSharpToken)alone[i];
                    Assert.Equal(ReferenceEquals(xt.Original, xt) ? line : xt.Original.Line, actual[i].Line);
                    Assert.Equal(alone[i].Column, actual[i].Column);
                }
            }
        }

        [Fact]
        public void LexerSource_LexText_WithoutDelegateThrows()
        {
            var source = new LexerTokenSource(SeamFixtures.LexWhole(Fixture), Fixture, 1);
            Assert.Throws<InvalidOperationException>(() => source.LexText("x := 1", 0, 0));
        }

        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void TreeSource_LineTokens_EqualLexerSource(string dialect)
        {
            var old = Old(dialect);
            var tree = New(dialect);
            Assert.Equal(old.LineCount, tree.LineCount);
            int quirks = 0;
            var gaps = new List<string>();
            for (int line = 0; line < old.LineCount; line++)
            {
                var expected = old.LineTokens(line, false);
                var tokens = tree.LineTokens(line, false);
                // the word-list gap of the plain view (IdeTokenView): a UDC word other than the first word of a command
                // (TO of DEFAULT ... TO) is not marked there; the tree has the word's own kind, the old lexer's Original kind. Updated
                // for the one rule set for every consumer: New is the matcher view, which marks TO, so no gap is left
                var gap = new HashSet<int>();
                for (int i = 0; i < Math.Min(expected.Count, tokens.Count); i++)
                {
                    if (expected[i].Type == XSharpLexer.UDC_KEYWORD && tokens[i].Type != XSharpLexer.UDC_KEYWORD)
                    {
                        Assert.Equal(((XSharpToken)expected[i]).Original.Type, tokens[i].Type);
                        gap.Add(i);
                        gaps.Add(line + ":" + tokens[i].Text);
                    }
                }
                SeamFixtures.AssertSameTokens(expected.Where((t, i) => !gap.Contains(i)).ToList(),
                    tokens.Where((t, i) => !gap.Contains(i)).ToList(), dialect + " line " + line, compareColumn: false);
                // Column: the tree's are the real ones. The old lexer's differ in two places (its column bookkeeping): on the
                // line where a block comment over several lines ends (line 4) they run on from the comment's start, and the
                // line break piece right behind a ';' continuation is one short (line 5)
                bool afterMultiLineToken = old.TokenAt(old.LineStart(line)).Start < old.LineStart(line);
                for (int i = 0; i < tokens.Count; i++)
                {
                    Assert.Equal(tokens[i].StartIndex - tree.LineStart(line), tokens[i].Column);
                    bool afterContinuation = i > 0 && (expected[i - 1].Type == XSharpLexer.LINE_CONT || expected[i - 1].Type == XSharpLexer.LINE_CONT_OLD);
                    if (afterMultiLineToken || afterContinuation)
                        quirks += expected[i].Column != tokens[i].Column ? 1 : 0;
                    else
                        Assert.True(expected[i].Column == tokens[i].Column, dialect + " line " + line + " token " + i + ": Column");
                }
            }
            Assert.True(quirks >= 2, "the old lexer's Column quirks are gone: compare Column on every line");
            // was { "16:TO" } on the word-list view (the matcher view marks as the old lexer does)
            Assert.Empty(gaps);
            // with the continuation of line 5
            SeamFixtures.AssertSameTokens(old.LineTokens(5, true), tree.LineTokens(5, true), dialect + " line 5 joined", compareColumn: false);
            Assert.Equal(old.LineTokens(5, false).Count + old.LineTokens(6, false).Count, tree.LineTokens(5, true).Count);
        }

        [Fact]
        public void TreeSource_LineTokens_NoZeroWidthToken()
        {
            // colorseam lines: an omitted entry of a codeblock is a zero width token of the tree
            // (OmittedExpressionToken), which the old lexer does not have; the IToken line must not hand it out
            const string text = "FUNCTION F() AS VOID\r\n    VAR omitted := { |x|, x[1] == 1 }\r\n    RETURN\r\n";
            var old = SeamFixtures.Old(text, "dialect:Core");
            var tree = SeamFixtures.New(text, "Core", "dialect:Core");
            Assert.Equal(old.LineCount, tree.LineCount);
            for (int line = 0; line < old.LineCount; line++)
            {
                SeamFixtures.AssertSameTokens(old.LineTokens(line, false), tree.LineTokens(line, false), "line " + line);
                SeamFixtures.AssertSameTokens(old.LineTokens(line, true), tree.LineTokens(line, true), "line " + line + " joined");
            }
        }

        [Fact]
        public void TreeSource_LineTokens_ShiftRightIsTwoGreaterThan()
        {
            // colorseam lines: the old lexer gives ">>" as two GT tokens (the parser joins them, a closing nested type
            // argument list looks the same); the tree's token is one RSHIFT. ">>=" is one ASSIGN_RSHIFT on both sides.
            const string text = "FUNCTION F(b AS INT) AS INT\r\n    b := b >> 2\r\n    b >>= 1\r\n    RETURN (b>>1)\r\n";
            var old = SeamFixtures.Old(text, "dialect:Core");
            var tree = SeamFixtures.New(text, "Core", "dialect:Core");
            Assert.Equal(old.LineCount, tree.LineCount);
            for (int line = 0; line < old.LineCount; line++)
            {
                SeamFixtures.AssertSameTokens(old.LineTokens(line, false), tree.LineTokens(line, false), "line " + line);
                SeamFixtures.AssertSameTokens(old.LineTokens(line, true), tree.LineTokens(line, true), "line " + line + " joined");
            }
            Assert.Equal(2, tree.LineTokens(1, false).Count(t => t.Type == XSharpLexer.GT));
        }

        [Fact]
        public void TreeSource_LineTokens_ByteOrderMarkNotInText()
        {
            // a byte order mark inside the text (files concatenated) belongs to the span of the next token;
            // the old lexer skips it in the token's text and keeps the span (StartIndex on the mark), so must the tree's token
            string bom = ((char)0xFEFF).ToString();
            string text = "FUNCTION F() AS VOID\r\n    RETURN\r\n" + bom + "CLASS C\r\nEND CLASS\r\n";
            var old = SeamFixtures.Old(text, "dialect:Core");
            var tree = SeamFixtures.New(text, "Core", "dialect:Core");
            Assert.Equal(old.LineCount, tree.LineCount);
            for (int line = 0; line < old.LineCount; line++)
                SeamFixtures.AssertSameTokens(old.LineTokens(line, false), tree.LineTokens(line, false), "line " + line);
            var keyword = tree.LineTokens(2, false)[0];
            Assert.Equal("CLASS", keyword.Text);
            Assert.Equal(text.IndexOf(bom, StringComparison.Ordinal), keyword.StartIndex);
        }

        [Fact]
        public void TreeSource_LineTokens_FreshPerCall()
        {
            var tree = New("Core");
            Assert.True(tree.CopiesTokens);
            var first = tree.LineTokens(1, false);
            var second = tree.LineTokens(1, false);
            Assert.NotEmpty(first);
            Assert.Equal(first.Count, second.Count);
            for (int i = 0; i < first.Count; i++)
                Assert.NotSame(first[i], second[i]);
            var keyword = (XSharpToken)first.First(t => t.Text == "LOCAL");
            keyword.Text = "local";
            keyword.Type = XSharpLexer.ID;
            Assert.Equal("LOCAL", second.First(t => t.StartIndex == keyword.StartIndex).Text);
            Assert.Equal(XSharpLexer.LOCAL, second.First(t => t.StartIndex == keyword.StartIndex).Type);
            SeamFixtures.AssertSameTokens(second, tree.LineTokens(1, false), "third call");
        }

        [Fact]
        public void TreeSource_ChannelFromRole()
        {
            var tree = New("VO");
            AssertChannel(tree, 1, "LOCAL", XsTokenRole.Code, 0);
            AssertChannel(tree, 1, "    ", XsTokenRole.Whitespace, XSharpLexer.Hidden);
            AssertChannel(tree, 2, "/* block\r\n       comment\r\n       end */", XsTokenRole.Comment, XSharpLexer.Hidden);
            AssertChannel(tree, 5, ";", XsTokenRole.LineContinuation, XSharpLexer.Hidden);
            AssertChannel(tree, 5, "\r\n", XsTokenRole.EndOfLine, XSharpLexer.Hidden);
            AssertChannel(tree, 8, "x", XsTokenRole.Excluded, XSharpLexer.DEFOUTCHANNEL);
            AssertChannel(tree, 13, "/// <summary>doc</summary>", XsTokenRole.DocComment, XSharpLexer.XMLDOCCHANNEL);
            AssertChannel(tree, 14, "#define", XsTokenRole.Preprocessor, XSharpLexer.PREPROCESSORCHANNEL);
            foreach (XsTokenRole role in Enum.GetValues(typeof(XsTokenRole)))
                Assert.Equal(role == XsTokenRole.Code ? 0 : ExpectedChannel(role), SyntheticTokens.ChannelOf(role));
        }

        private static int ExpectedChannel(XsTokenRole role)
        {
            switch (role)
            {
                case XsTokenRole.DocComment:
                    return XSharpLexer.XMLDOCCHANNEL;
                case XsTokenRole.Preprocessor:
                    return XSharpLexer.PREPROCESSORCHANNEL;
                case XsTokenRole.Excluded:
                    return XSharpLexer.DEFOUTCHANNEL;
                default:
                    return XSharpLexer.Hidden;
            }
        }

        private static void AssertChannel(TreeTokenSource tree, int line, string text, XsTokenRole role, int channel)
        {
            var token = tree.LineTokens(line, false).First(t => t.Text == text);
            Assert.Equal(role, tree.TokenAt(token.StartIndex).Role);
            Assert.Equal(channel, token.Channel);
        }

        /// <summary>The new path's UDC keyword carries the Original and the rule location and type of the old
        /// token (the header's DEFAULT rule).</summary>
        [Fact]
        public void TreeSource_UdcKeyword_OriginalWithLocation()
        {
            var old = Old("VO");
            var tree = New("VO");
            var oldDefault = (XSharpToken)old.LineTokens(16, false).First(t => t.Text == "DEFAULT");
            var token = (XSharpToken)tree.LineTokens(16, false).First(t => t.Text == "DEFAULT");
            Assert.Equal(XSharpLexer.UDC_KEYWORD, oldDefault.Type);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, token.Type);
            Assert.NotSame(token, token.Original);
            Assert.Equal(oldDefault.Original.Type, token.Original.Type);
            Assert.Equal("DEFAULT", token.Original.Text);
            Assert.Equal(token.StartIndex, token.Original.StartIndex);
            Assert.Equal(token.StopIndex, token.Original.StopIndex);
            Assert.NotNull(oldDefault.UDCLocation);
            Assert.NotNull(token.UDCLocation);
            Assert.Equal((oldDefault.UDCLocation.SourceName, oldDefault.UDCLocation.Line, oldDefault.UDCLocation.Column, oldDefault.UDCLocation.Text),
                (token.UDCLocation.SourceName, token.UDCLocation.Line, token.UDCLocation.Column, token.UDCLocation.Text));
            Assert.Equal(oldDefault.UDCType, token.UDCType);
            Assert.Equal(4, token.UDCType);                                     // #xcommand
            // fresh per call: a second read gives another location object
            var again = (XSharpToken)tree.LineTokens(16, false).First(t => t.Text == "DEFAULT");
            Assert.NotSame(token.UDCLocation, again.UDCLocation);
            // the pieces carry the original kind too
            Assert.Equal(oldDefault.Original.Type, old.TokenAt(oldDefault.StartIndex).OriginalKind);
            Assert.Equal(oldDefault.Original.Type, tree.TokenAt(token.StartIndex).OriginalKind);
            Assert.Equal(XSharpLexer.LOCAL, tree.TokenAt(LineStartOf(1) + 4).OriginalKind);
        }

        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void TreeSource_LineIsOneBased(string dialect)
        {
            var tree = New(dialect);
            int count = 0;
            for (int line = 0; line < tree.LineCount; line++)
            {
                foreach (var token in tree.LineTokens(line, false))
                {
                    Assert.Equal(line + 1, token.Line);
                    count++;
                }
            }
            Assert.True(count > 50);
        }

        [Fact]
        public void TreeSource_LexLine_NullOnNonCodeLines()
        {
            var tree = New("VO");
            foreach (var line in new[] { 3, 8, 11 })
            {
                Assert.True(tree.IsNonCodeLine(line), "line " + line);
                Assert.Null(tree.LexLine(line));
            }
            Assert.False(tree.IsNonCodeLine(1));
            var tokens = tree.LexLine(1);
            Assert.NotNull(tokens);
            var local = tokens.First(t => t.Text == "LOCAL");
            Assert.Equal(XSharpLexer.LOCAL, local.Type);
            Assert.Equal(LineStartOf(1) + 4, local.StartIndex);
            Assert.Equal(LineStartOf(1) + 8, local.StopIndex);
            Assert.Equal(2, local.Line);
            Assert.Equal(4, local.Column);
            // a lex of other text than the source's (a line typed after the parse): text and positions from that text
            var typed = tree.LexText("  LOCAL zz", LineStartOf(1), 1);
            var zz = typed.First(t => t.Type == XSharpLexer.ID);
            Assert.Equal("zz", zz.Text);
            Assert.Equal(LineStartOf(1) + 8, zz.StartIndex);
            Assert.Equal(8, zz.Column);
            Assert.Equal(2, zz.Line);
        }

        [Fact]
        public void LexText_FileRuleKnown_LexLineAloneDoesNot()
        {
            // one rule set for every consumer: the tree source's one-line lex marks the file's own command on
            // the line; the old one-line lex (XDocument.LexLineAlone) knows only the standard header's rules
            string[] lines =
            {
                "#command FOO <x> TO <y> => <y> := <x>",    // 0
                "FUNCTION Start(y) AS VOID",                // 1
                "    LOCAL a AS INT",                       // 2
                "    FOO 1 TO a",                           // 3
                "    DEFAULT y TO 1",                       // 4
                "    RETURN",                               // 5
            };
            string text = string.Join("\r\n", lines);
            int StartOf(int line) => lines.Take(line).Sum(l => l.Length + 2);
            var tree = SeamFixtures.New(text, "VO", Values("VO"));
            string Marks(IList<IToken> tokens) => string.Join(" ", tokens
                .Where(t => t.Channel == XSharpLexer.DefaultTokenChannel && t.Type == XSharpLexer.UDC_KEYWORD)
                .Select(t => t.Text + "@" + t.StartIndex + ":" + ((XSharpToken)t).Original.Type));

            var own = tree.LexLine(3);
            var ownAlone = SeamFixtures.LexAlone(lines[3], StartOf(3), 3, Values("VO"));
            Assert.Equal("FOO@" + (StartOf(3) + 4) + ":" + XSharpLexer.ID + " TO@" + (StartOf(3) + 10) + ":" + XSharpLexer.TO, Marks(own));
            Assert.Equal("", Marks(ownAlone));
            // a command of the standard header: marked equally by both
            var header = tree.LexLine(4);
            var headerAlone = SeamFixtures.LexAlone(lines[4], StartOf(4), 4, Values("VO"));
            Assert.NotEqual("", Marks(header));
            Assert.Equal(Marks(headerAlone), Marks(header));
        }

        [Fact]
        public void Extensions_TextLineColumn()
        {
            IXsTokenSource[] sources = { Old("VO"), New("VO") };
            int position = LineStartOf(4) + FixtureLines[4].IndexOf("x :=", StringComparison.Ordinal);
            foreach (var source in sources)
            {
                var piece = source.TokenAt(position);
                Assert.Equal("x", source.TextOf(piece));
                Assert.Equal(4, source.LineOf(piece));
                Assert.Equal(14, source.ColumnOf(piece));
                Assert.Equal(LineStartOf(4), source.LineStart(4));
                // a piece that starts on an earlier line: its own start line and column
                var comment = source.TokenAt(LineStartOf(3) + 2);
                Assert.Equal(2, source.LineOf(comment));
                Assert.Equal(4, source.ColumnOf(comment));
            }
        }
    }
}
