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
using XSharp.Settings;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The token logic of the line formatter and of the line keywords
    /// (LineTokenConsumers) on the old source (characterization, expected values recorded from the first run and checked by
    /// hand) and on the new source (equal results, the documented differences asserted explicitly).
    /// </summary>
    public class LineFormatterTests
    {
        private static string[] Values(string dialect) => new[] { "dialect:" + dialect };

        private static string Join(params string[] lines) => string.Join("\r\n", lines);

        // ---- Keywords_PerLine ----

        private static readonly string[] KeywordLines =
        {
            "CLASS Foo",                    // 0
            "METHOD M() AS VOID",           // 1
            "    IF x",                     // 2
            "    ENDIF",                    // 3
            "PUBLIC PROPERTY P AS INT",     // 4
            "    DEFAULT x TO 1",           // 5 (VO: a UDC)
            "FUNCTION F(a AS INT, ;",       // 6
            "    b AS INT) AS VOID",        // 7
        };

        /// <summary>XKeyword.ToString of Tokens2Keyword(LineTokens(line, false)) per line, "-" for a line without tokens.</summary>
        private static string[] KeywordsPerLine(IXsTokenSource source)
        {
            var result = new string[source.LineCount];
            for (int line = 0; line < source.LineCount; line++)
            {
                var tokens = source.LineTokens(line, false);
                result[line] = tokens.Count == 0 ? "-" : XSharpLineKeywords.Tokens2Keyword(tokens).ToString();
            }
            return result;
        }

        /// <summary>LineTokenConsumers.LineKeywords as "line:keyword".</summary>
        private static string[] LineKeywords(IXsTokenSource source)
            => LineTokenConsumers.LineKeywords(source).Select(k => k.Line + ":" + k.Keyword.ToString()).ToArray();

        /// <summary>The UDC branch of LineFormatter.GetFirstKeywordInLine(int) (the Original of the first token other than
        /// whitespace, its keyword), copied: that code stays in the formatter.</summary>
        private static XKeyword OriginalKeyword(IList<IToken> tokens)
        {
            var token = tokens.Where(t => t.Type != XSharpLexer.WS).FirstOrDefault();
            var t2 = (XSharpToken)token;
            var list = new List<IToken> { t2.Original };
            return XSharpLineKeywords.Tokens2Keyword(list);
        }

        private static readonly string[] ExpectedKeywords =
        {
            // line 5: the UDC keyword DEFAULT's Original is an ID (the word), and an ID gives the empty keyword
            "Class", "Method", "If", "Endif", "Property", "None", "Function", "None",
        };

        private static void AssertKeywordsPerLine(IXsTokenSource source)
        {
            Assert.Equal(ExpectedKeywords, KeywordsPerLine(source));
            // LineKeywords: every line with tokens, in order (the empty keyword of the continued line 7 too; addKw skips it)
            Assert.Equal(ExpectedKeywords.Select((k, i) => i + ":" + k).ToArray(), LineKeywords(source));
            // the UDC line: DEFAULT is a UDC_KEYWORD whose Original is the ID "DEFAULT"; Tokens2Keyword reads the Original
            // already, so the formatter's Udc_keyword branch is not taken, and the Original path gives the same (empty) keyword
            var udcLine = source.LineTokens(5, false);
            var first = (XSharpToken)udcLine.First(t => t.Type != XSharpLexer.WS);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, first.Type);
            Assert.Equal(XSharpLexer.ID, first.Original.Type);
            Assert.Equal("DEFAULT", first.Original.Text);
            var kw = XSharpLineKeywords.Tokens2Keyword(udcLine);
            Assert.NotEqual(XTokenType.Udc_keyword, kw.Kw1);
            Assert.True(kw.IsEmpty);
            Assert.Equal(kw, OriginalKeyword(udcLine));
        }

        [Fact]
        public void Keywords_PerLine()
        {
            AssertKeywordsPerLine(SeamFixtures.Old(Join(KeywordLines), Values("VO")));
        }

        // ---- CaseEdits_KeywordsUdcIdentifiers ----

        private static readonly string[] CaseLines =
        {
            "local x as int",               // 0
            "x := o:y",                     // 1
            "default x to 1",               // 2 (VO: a UDC)
        };

        private static readonly Dictionary<string, string> IdentifierMap = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase)
        {
            { "x", "X" }, { "o", "O" }, { "y", "Y" },
        };

        /// <summary>The identifier case of LineFormatter.FormatToken: the first spelling in the document, else the id.</summary>
        private static string IdentifierCaseOf(string id) => IdentifierMap.TryGetValue(id, out var text) ? text : id;

        private static string Upper(string keyword) => XLiterals.FormatKeyword(keyword, KeywordCase.Upper);

        private static string Edits(IXsTokenSource source, int line, bool syncKeywords, bool udcKeywordCase, bool identifierCase)
        {
            var tokens = source.LexLine(line);
            Assert.NotNull(tokens);
            var edits = LineTokenConsumers.CaseEdits(tokens, Upper, syncKeywords, udcKeywordCase, identifierCase, IdentifierCaseOf);
            int lineStart = source.LineStart(line);
            return string.Join(" ", edits.Select(e => (e.Start - lineStart) + "," + e.Length + "," + e.Text));
        }

        private static void AssertCaseEdits(IXsTokenSource source, bool tree)
        {
            // keywords at their starts (offsets in the line), the identifier only with the identifier case on
            Assert.Equal("0,5,LOCAL 8,2,AS 11,3,INT", Edits(source, 0, true, false, false));
            Assert.Equal("0,5,LOCAL 6,1,X 8,2,AS 11,3,INT", Edits(source, 0, true, false, true));
            Assert.Equal("6,1,X", Edits(source, 0, false, false, true));
            Assert.Equal("", Edits(source, 0, false, true, false));
            // an identifier after ':' keeps its case
            Assert.Equal("0,1,X 5,1,O", Edits(source, 1, true, true, true));
            // the UDC keyword DEFAULT follows the UDC keyword case, not the keyword case; the old lexer marks TO as a UDC word
            // too. The tree's lex of the line alone marks by the document's rule match (the word-list gap
            // stays in the colors only), so both sources agree
            Assert.Equal("0,7,DEFAULT 10,2,TO", Edits(source, 2, true, true, false));
            Assert.Equal("0,7,DEFAULT 10,2,TO", Edits(source, 2, false, true, false));
            Assert.Equal("", Edits(source, 2, true, false, false));
            Assert.Equal("", Edits(source, 2, false, false, false));
            Assert.Equal("0,7,DEFAULT 8,1,X 10,2,TO", Edits(source, 2, true, true, true));
        }

        [Fact]
        public void CaseEdits_KeywordsUdcIdentifiers()
        {
            AssertCaseEdits(SeamFixtures.Old(Join(CaseLines), Values("VO")), false);
        }

        // ---- CanChangeLine_Cases ----

        private static readonly string[] ChangeLines =
        {
            "FUNCTION F() AS VOID",         // 0
            "    // comment",               // 1
            "    TEXT",                     // 2
            "    some text",                // 3
            "    ENDTEXT",                  // 4
            "    x := 1",                   // 5
            "    ",                         // 6
            "",                             // 7
            "    RETURN",                   // 8
        };

        private static string CanChange(IXsTokenSource source)
        {
            var result = new char[source.LineCount];
            for (int line = 0; line < source.LineCount; line++)
                result[line] = LineTokenConsumers.CanChangeLine(source.LineTokens(line, false)) ? 'T' : 'F';
            return new string(result);
        }

        private static void AssertCanChangeLine(IXsTokenSource source)
        {
            // comment line false, TEXT block text false, code true, whitespace-only true; an empty line has no tokens: false
            // here (the formatter answers true for it before it asks the tokens)
            Assert.Equal("TFTFTTTFT", CanChange(source));
        }

        [Fact]
        public void CanChangeLine_Cases()
        {
            AssertCanChangeLine(SeamFixtures.Old(Join(ChangeLines), Values("VO")));
        }

        // ---- FormatLine_ExcludedBranch_NewPathNoEdits_OldPathAsToday (Review Focus 4) ----

        private static readonly string[] ExcludedLines =
        {
            "FUNCTION F() AS VOID",         // 0
            "#ifdef NOT_DEFINED",           // 1
            "    local x as int",           // 2
            "#endif",                       // 3
            "    RETURN",                   // 4
        };

        [Fact]
        public void FormatLine_ExcludedBranch_NewPathNoEdits_OldPathAsToday()
        {
            var text = Join(ExcludedLines);
            var old = SeamFixtures.Old(text, Values("VO"));
            var tree = SeamFixtures.New(text, "VO", Values("VO"));
            // old path: the line is lexed alone and formatted as today
            Assert.Equal("4,5,LOCAL 12,2,AS 15,3,INT", Edits(old, 2, true, false, false));
            // new path: an excluded line is left alone
            Assert.True(tree.IsNonCodeLine(2));
            Assert.Null(tree.LexLine(2));
            // the line just typed there, before the reparse: a changed line of a newer snapshot in the excluded branch
            var newer = (string[])ExcludedLines.Clone();
            newer[2] = "    local y as int";
            LineOrigin Origin(int l) => l == 2 ? new LineOrigin(2, 0, true) : new LineOrigin(l, 0, false);
            var lines = new SnapshotTokenSourceTests.FakeSnapshotLines(newer, 2, Origin);
            var treeSnapshot = new SnapshotTokenSource(tree, lines, tree.LexText, old.LexText,
                l => false, new TokenSeamCounters(), e => throw e);
            Assert.True(treeSnapshot.IsNonCodeLine(2));
            Assert.Null(treeSnapshot.LexLine(2));
            // the same newer snapshot over the old source: lexed and formatted as today
            var oldSnapshot = new SnapshotTokenSource(old, lines, old.LexText, old.LexText, l => false, null, e => throw e);
            Assert.Equal("4,5,LOCAL 12,2,AS 15,3,INT", Edits(oldSnapshot, 2, true, false, false));
        }

        // ---- CaseEdits_DefaultSettings_TreeEqualsLexer ----

        private static readonly string[] DefaultSettingLines =
        {
            "FUNCTION F() AS VOID",         // 0
            "    LOCAL total AS INT",       // 1
            "    IF total > 0",             // 2
            "        total := 1",           // 3 a line-start identifier that is a command word (TOTAL)
            "    endif",                    // 4 a block end that is a command word (ENDIF <*x*>)
            "    FOR total := 1 TO 3",      // 5
            "    next",                     // 6
            "    RETURN",                   // 7
        };

        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void CaseEdits_DefaultSettings_TreeEqualsLexer(string dialect)
        {
            // the default formatting options: keyword case Upper, identifier case on, UDC keyword case off. The tree's lex of a line
            // alone must mark UDC keywords as the old lexer's preprocessor does, else "endif" stays lower case and "total" loses its
            // identifier case
            var map = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase) { { "total", "Total" } };
            var old = SeamFixtures.Old(Join(DefaultSettingLines), Values(dialect));
            var tree = SeamFixtures.New(Join(DefaultSettingLines), dialect, Values(dialect));
            for (int line = 0; line < DefaultSettingLines.Length; line++)
            {
                string EditsOf(IXsTokenSource s) => string.Join(" ", LineTokenConsumers.CaseEdits(s.LexLine(line), Upper, true, false, true,
                    id => map.TryGetValue(id, out var text) ? text : id).Select(e => e.Start + "," + e.Length + "," + e.Text));
                Assert.True(EditsOf(old) == EditsOf(tree), dialect + " line " + line + ": old " + EditsOf(old) + " / tree " + EditsOf(tree));
            }
            Assert.Contains("ENDIF", string.Join(" ", LineTokenConsumers.CaseEdits(tree.LexLine(4), Upper, true, false, true, id => id).Select(e => e.Text)));
            // without rules nothing is marked (no word list), with the rules ENDIF is no UDC keyword either
            var withoutRules = SeamFixtures.NewWithoutRules(Join(DefaultSettingLines), dialect, Values(dialect));
            Assert.Equal(XSharpLexer.ENDIF, withoutRules.LexLine(4).First(t => t.Channel == XSharpLexer.DefaultTokenChannel).Type);
            Assert.Equal(XSharpLexer.ENDIF, tree.LexLine(4).First(t => t.Channel == XSharpLexer.DefaultTokenChannel).Type);
        }

        // ---- FormatLine_NativeLineLexFailure_EmptyNoThrow ----

        /// <summary>
        /// The native lexer fails on the line that format-on-type lexes alone (SourceLexer.NativeFailureHook). The tree
        /// source rethrows (no fallback); the source of a snapshot that GetTokenSource gives LineFormatter
        /// (NewPathSources.Seam) catches it: an empty token list and so no case edit, the exception logged once, nothing thrown on
        /// the UI thread; for a changed line and for the installed version alike.
        /// </summary>
        [Fact]
        public void FormatLine_NativeLineLexFailure_EmptyNoThrow()
        {
            var text = Join(DefaultSettingLines);
            var result = XSharp.Syntax.Ide.XsIdeDocument.Parse(text, new XSharp.Syntax.Ide.IdeParseOptions
            {
                Dialect = "VO",
                VsValues = Values("VO"),
                SourcePath = SeamFixtures.DocumentPath,
                NativeLexer = true,
            }).Current;
            Assert.NotNull(result.Tokens);
            var tree = new TreeTokenSource(result.Tokens, text, 1);
            Assert.NotEmpty(tree.LexLine(1));
            var newer = (string[])DefaultSettingLines.Clone();
            newer[1] = "    local total as int";
            var counters = new TokenSeamCounters();
            var logged = new List<Exception>();
            var changed = NewPathSources.Seam(tree, new SnapshotTokenSourceTests.FakeSnapshotLines(newer, 2, l => new LineOrigin(l, 0, l == 1)),
                null, l => false, counters, logged.Add);
            var installed = NewPathSources.Seam(tree, new SnapshotTokenSourceTests.FakeSnapshotLines(DefaultSettingLines, 1, l => new LineOrigin(l, 0, false)),
                null, l => false, counters, logged.Add);
            XSharp.Syntax.Ide.SourceLexer.NativeFailureHook = () => throw new InvalidOperationException("forced native lexer failure");
            try
            {
                Assert.Throws<InvalidOperationException>(() => tree.LexLine(1));
                foreach (var source in new[] { changed, installed })
                {
                    var tokens = source.LexLine(1);
                    Assert.NotNull(tokens);
                    Assert.Empty(tokens);
                    Assert.Empty(LineTokenConsumers.CaseEdits(tokens, Upper, true, false, true, id => id));
                }
            }
            finally
            {
                XSharp.Syntax.Ide.SourceLexer.NativeFailureHook = null;
            }
            Assert.Equal("forced native lexer failure", Assert.Single(logged).Message);
        }

        // ---- Group1a_TreeEqualsLexer ----

        [Fact]
        public void Group1a_TreeEqualsLexer()
        {
            AssertKeywordsPerLine(SeamFixtures.New(Join(KeywordLines), "VO", Values("VO")));
            AssertCaseEdits(SeamFixtures.New(Join(CaseLines), "VO", Values("VO")), true);
            AssertCanChangeLine(SeamFixtures.New(Join(ChangeLines), "VO", Values("VO")));
        }
    }
}
