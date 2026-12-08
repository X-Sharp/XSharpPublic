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
    /// The token source of a snapshot (SnapshotTokenSource) over the installed
    /// source of an older or the same version: unchanged lines shifted from the base, changed lines lexed alone, the counters.
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class SnapshotTokenSourceTests
    {
        private static readonly string[] BaseLines =
        {
            "FUNCTION Start() AS VOID",         // 0
            "    LOCAL x AS INT",               // 1
            "    x := 1",                       // 2
            "    x := 2",                       // 3
            "    x := 3 + ;",                   // 4
            "        4",                        // 5
            "    /* block",                     // 6
            "       comment",                   // 7
            "       end */ x := 5",             // 8
            "#ifdef NOT_DEFINED",               // 9
            "    x := 6",                       // 10
            "#endif",                           // 11
            "",                                 // 12
            "    RETURN",                       // 13
        };

        private static readonly string BaseText = Join(BaseLines);

        private static string Join(string[] lines) => string.Join("\r\n", lines);

        private static LexerTokenSource Old() => SeamFixtures.Old(BaseText);

        private static TreeTokenSource New() => SeamFixtures.New(BaseText, "Core");

        private static LineOrigin Same(int line) => new LineOrigin(line, 0, false);

        private static SnapshotTokenSource Wrap(IXsTokenSource baseSource, ISnapshotLines lines, TokenSeamCounters counters,
            LineLexer fallback = null, Action<Exception> log = null)
            => new SnapshotTokenSource(baseSource, lines, baseSource.LexText, fallback ?? Old().LexText,
                l => ColorCore.FlagsOf(baseSource, l).HasFlag(LineFlags.IsContinued), counters, log ?? (e => { }));

        /// <summary>The lines of <paramref name="lines"/> with <paramref name="replace"/> applied (index, new text).</summary>
        private static string[] Edit(params (int Line, string Text)[] replace)
        {
            var lines = (string[])BaseLines.Clone();
            foreach (var r in replace)
                lines[r.Line] = r.Text;
            return lines;
        }

        [Fact]
        public void SameVersion_DelegatesToBase()
        {
            var counters = new TokenSeamCounters();
            var old = Old();
            var lines = new FakeSnapshotLines(BaseLines, old.Version, Same);
            var source = Wrap(old, lines, counters);
            Assert.False(source.CopiesTokens);
            Assert.Equal(old.LineCount, source.LineCount);
            Assert.Equal(old.Version, source.Version);
            for (int line = 0; line < old.LineCount; line++)
            {
                var expected = old.LineTokens(line, false);
                var actual = source.LineTokens(line, false);
                Assert.Equal(expected.Count, actual.Count);
                for (int i = 0; i < expected.Count; i++)
                    Assert.Same(expected[i], actual[i]);
                Assert.Equal(old.TokensOnLine(line, false), source.TokensOnLine(line, false));
                Assert.Equal(old.IsNonCodeLine(line), source.IsNonCodeLine(line));
                Assert.Equal(old.LineStart(line), source.LineStart(line));
            }
            // continuation as the line flags say (line 4 continues on line 5): the same objects
            var joined = source.LineTokens(4, true);
            var want = old.LineTokens(4, true);
            Assert.Equal(old.LineTokens(4, false).Count + old.LineTokens(5, false).Count, joined.Count);
            Assert.Equal(want.Count, joined.Count);
            for (int i = 0; i < want.Count; i++)
                Assert.Same(want[i], joined[i]);

            var tree = New();
            var treeSource = Wrap(tree, new FakeSnapshotLines(BaseLines, tree.Version, Same), counters);
            Assert.True(treeSource.CopiesTokens);
            for (int line = 0; line < tree.LineCount; line++)
            {
                SeamFixtures.AssertSameTokens(tree.LineTokens(line, false), treeSource.LineTokens(line, false), "tree line " + line);
                Assert.Equal(tree.TokensOnLine(line, false), treeSource.TokensOnLine(line, false));
                Assert.Equal(tree.IsNonCodeLine(line), treeSource.IsNonCodeLine(line));
            }
            for (int position = 0; position < BaseText.Length; position += 7)
                Assert.Equal(tree.TokenAt(position), treeSource.TokenAt(position));
            Assert.Equal(0, counters.LineLex);
            Assert.Equal(0, counters.OldLex);
        }

        [Fact]
        public void Newer_LineInsertedAbove_Shifted()
        {
            const string inserted = "    LOCAL y AS INT";
            int insertedLength = inserted.Length + 2;
            var newer = BaseLines.Take(2).Concat(new[] { inserted }).Concat(BaseLines.Skip(2)).ToArray();
            Func<int, LineOrigin> origin = l => l < 2 ? Same(l) : l == 2 ? new LineOrigin(2, 0, true) : new LineOrigin(l - 1, insertedLength, false);
            var counters = new TokenSeamCounters();

            var tree = New();
            var source = Wrap(tree, new FakeSnapshotLines(newer, 2, origin), counters);
            Assert.True(source.CopiesTokens);
            Assert.Equal(newer.Length, source.LineCount);
            // line 5 of the newer text is line 4 of the base
            var expected = tree.LineTokens(4, false);
            var actual = source.LineTokens(5, false);
            AssertShifted(expected, actual, insertedLength, 6, "tree");
            var pieces = source.TokensOnLine(5, false);
            var basePieces = tree.TokensOnLine(4, false);
            Assert.Equal(basePieces.Count, pieces.Count);
            for (int i = 0; i < pieces.Count; i++)
            {
                Assert.Equal(basePieces[i].Kind, pieces[i].Kind);
                Assert.Equal(basePieces[i].Role, pieces[i].Role);
                Assert.Equal(basePieces[i].Start + insertedLength, pieces[i].Start);
                Assert.Equal(basePieces[i].Length, pieces[i].Length);
            }
            Assert.Equal(source.LineStart(5) + 4, source.TokenAt(source.LineStart(5) + 4).Start);
            Assert.Equal(0, counters.LineLex);

            // over the old path's objects: copies, the base's tokens are left alone
            var old = Old();
            var oldSource = Wrap(old, new FakeSnapshotLines(newer, 2, origin), counters);
            var oldExpected = old.LineTokens(4, false);
            var starts = oldExpected.Select(t => t.StartIndex).ToList();
            var oldActual = oldSource.LineTokens(5, false);
            AssertShifted(oldExpected, oldActual, insertedLength, 6, "old");
            for (int i = 0; i < oldActual.Count; i++)
                Assert.NotSame(oldExpected[i], oldActual[i]);
            Assert.Equal(starts, old.LineTokens(4, false).Select(t => t.StartIndex).ToList());
            Assert.Equal(5, old.LineTokens(4, false)[0].Line);
        }

        private static void AssertShifted(IList<IToken> expected, IList<IToken> actual, int delta, int line, string context)
        {
            Assert.True(expected.Count == actual.Count, context + ": " + SeamFixtures.Show(expected) + " / " + SeamFixtures.Show(actual));
            Assert.NotEmpty(actual);
            for (int i = 0; i < expected.Count; i++)
            {
                Assert.Equal(expected[i].Type, actual[i].Type);
                Assert.Equal(expected[i].Text, actual[i].Text);
                Assert.Equal(expected[i].Channel, actual[i].Channel);
                Assert.Equal(expected[i].StartIndex + delta, actual[i].StartIndex);
                Assert.Equal(expected[i].StopIndex + delta, actual[i].StopIndex);
                Assert.Equal(expected[i].Column, actual[i].Column);
                Assert.Equal(line, actual[i].Line);
            }
        }

        [Fact]
        public void Newer_ChangedLine_LexedAlone_CountsLineLex()
        {
            const string changed = "    LOCAL yy AS INT";
            var newer = Edit((1, changed));
            var counters = new TokenSeamCounters();
            var tree = New();
            var lines = new FakeSnapshotLines(newer, 2, l => l == 0 ? Same(0) : l == 1 ? new LineOrigin(1, 0, true) : new LineOrigin(l, 1, false));
            var source = Wrap(tree, lines, counters);
            var actual = source.LineTokens(1, false);
            SeamFixtures.AssertSameTokens(tree.LexText(changed, lines.LineStart(1), 1), actual, "changed line");
            Assert.Contains(actual, t => t.Text == "yy" && t.StartIndex == lines.LineStart(1) + 10);
            Assert.Equal(1, counters.LineLex);
            Assert.Equal(0, counters.OldLex);
            // the next line comes shifted from the base, no lex
            AssertShifted(tree.LineTokens(2, false), source.LineTokens(2, false), 1, 3, "line 2");
            Assert.Equal(1, counters.LineLex);
        }

        [Fact]
        public void Newer_EditAboveAndInsideBlockComment_ShiftedAndLexedAlone()
        {
            // An edit on line 2 and one inside the block comment of lines 6-8
            var newer = Edit((2, "    x := 11"), (7, "       commentX"));
            Func<int, LineOrigin> origin = l => l < 2 ? Same(l)
                : l == 2 ? new LineOrigin(2, 0, true)
                : l < 7 ? new LineOrigin(l, 1, false)
                : l == 7 ? new LineOrigin(7, 1, true)
                : new LineOrigin(l, 2, false);
            var counters = new TokenSeamCounters();
            var tree = New();
            var lines = new FakeSnapshotLines(newer, 2, origin);
            var source = Wrap(tree, lines, counters);

            // nothing throws on any line or position
            for (int line = 0; line < source.LineCount; line++)
            {
                source.LineTokens(line, false);
                source.LineTokens(line, true);
                source.TokensOnLine(line, false);
                source.TokensOnLine(line, true);
                source.IsNonCodeLine(line);
                source.LexLine(line);
            }
            for (int position = 0; position <= lines.Text.Length; position++)
                source.TokenAt(position);

            // lines between the edits: shifted by the first edit
            AssertShifted(tree.LineTokens(3, false), source.LineTokens(3, false), 1, 4, "line 3");
            // the comment's first line: the comment piece clipped to the line (its line break included)
            int commentStart = lines.LineStart(6) + 4;
            var comment = source.TokensOnLine(6, false).Last();
            Assert.Equal(XsTokenRole.Comment, comment.Role);
            Assert.Equal(commentStart, comment.Start);
            Assert.Equal(lines.LineStart(7), comment.End);
            Assert.Equal("/* block\r\n", source.TextOf(comment));
            var commentToken = source.LineTokens(6, false).Last();
            Assert.Equal("/* block\r\n", commentToken.Text);
            Assert.Equal(commentStart, commentToken.StartIndex);
            Assert.Equal(lines.LineStart(7) - 1, commentToken.StopIndex);
            Assert.Equal(7, commentToken.Line);
            // the changed line inside the comment: lexed alone, still a non-code line of the base
            Assert.True(source.IsNonCodeLine(7));
            Assert.Null(source.LexLine(7));
            // the comment's last line: shifted by both edits, the clipped comment piece first
            var lastLine = source.TokensOnLine(8, false);
            Assert.Equal(XsTokenRole.Comment, lastLine[0].Role);
            Assert.Equal(lines.LineStart(8), lastLine[0].Start);
            Assert.Equal("       end */", source.TextOf(lastLine[0]));
            var x = source.LineTokens(8, false).First(t => t.Text == "x");
            Assert.Equal(lines.LineStart(8) + 14, x.StartIndex);
            Assert.Equal(9, x.Line);
            Assert.Equal(XsTokenRole.Comment, source.TokenAt(lines.LineStart(8) + 2).Role);
            Assert.Equal(0, counters.OldLex);
        }

        [Fact]
        public void ChangedLineInsideExcluded_NonCode()
        {
            var newer = Edit((10, "    x := 66"));
            var source = Wrap(New(), new FakeSnapshotLines(newer, 2, l => l == 10 ? new LineOrigin(10, 0, true) : new LineOrigin(l, l > 10 ? 1 : 0, false)),
                new TokenSeamCounters());
            Assert.True(source.IsNonCodeLine(10));
            Assert.Null(source.LexLine(10));
        }

        [Theory]
        [InlineData("#endif")]
        [InlineData("    x := 6 /* c")]
        [InlineData("    x := 6 */")]
        [InlineData("    endtext")]
        public void ChangedLineTypedEndif_IsCode(string text)
        {
            var newer = Edit((10, text));
            int delta = text.Length - BaseLines[10].Length;
            var counters = new TokenSeamCounters();
            var lines = new FakeSnapshotLines(newer, 2, l => l == 10 ? new LineOrigin(10, 0, true) : new LineOrigin(l, l > 10 ? delta : 0, false));
            var source = Wrap(New(), lines, counters);
            Assert.False(source.IsNonCodeLine(10));
            var lexed = source.LexLine(10);
            Assert.NotNull(lexed);
            Assert.NotEmpty(lexed);
            Assert.Equal(lines.LineStart(10), lexed[0].StartIndex);
            Assert.Equal(1, counters.LineLex);
            // an unchanged line of the excluded branch stays non-code
            Assert.True(source.IsNonCodeLine(9) == New().IsNonCodeLine(9));
        }

        [Fact]
        public void BaseThrows_FallsBackOncePerCall_LogsOnce()
        {
            var counters = new TokenSeamCounters();
            var logged = new List<Exception>();
            var old = Old();
            var throwing = new ThrowingSource(New());
            var lines = new FakeSnapshotLines(BaseLines, throwing.Version, Same);
            var source = Wrap(throwing, lines, counters, old.LexText, logged.Add);
            var expected = SeamFixtures.LexAlone(BaseLines[1], lines.LineStart(1), 1);
            SeamFixtures.AssertSameTokens(expected, source.LineTokens(1, false), "first call");
            SeamFixtures.AssertSameTokens(expected, source.LineTokens(1, false), "second call");
            Assert.Equal(2, counters.OldLex);
            Assert.Equal(0, counters.LineLex);
            Assert.Single(logged);
            // the pieces and the non-code answer of the call fall back too, no further log
            Assert.NotEmpty(source.TokensOnLine(1, false));
            Assert.False(source.IsNonCodeLine(1));
            Assert.Single(logged);
            // the counters are the classifier's: a second source of the same buffer logs nothing more
            var second = Wrap(throwing, lines, counters, old.LexText, logged.Add);
            second.LineTokens(2, false);
            Assert.Single(logged);
            Assert.Equal(4, counters.OldLex);
        }

        /// <summary>
        /// No old-lexer fallback: with the new lexer as the fallback lex (fallbackIsOld false: the lexer-only
        /// source's line lex), a line lexed after an exception of the base counts as linelex, never oldlex; the tokens are the
        /// lexer-only source's, the first exception logged once.
        /// </summary>
        [Fact]
        public void SnapshotTokenSource_Fallback_NewLexer_CountsLineLex()
        {
            var counters = new TokenSeamCounters();
            var logged = new List<Exception>();
            var lexOnly = SeamFixtures.LexOnly(BaseText, "Core");
            var throwing = new ThrowingSource(New());
            var lines = new FakeSnapshotLines(BaseLines, throwing.Version, Same);
            var source = new SnapshotTokenSource(throwing, lines, throwing.LexText, lexOnly.LexText,
                l => false, counters, logged.Add, fallbackIsOld: false);
            var expected = lexOnly.LexText(BaseLines[1], lines.LineStart(1), 1);
            SeamFixtures.AssertSameTokens(expected, source.LineTokens(1, false), "first call");
            SeamFixtures.AssertSameTokens(expected, source.LineTokens(1, false), "second call");
            Assert.Equal(0, counters.OldLex);
            Assert.Equal(2, counters.LineLex);
            Assert.Single(logged);
            Assert.NotEmpty(source.TokensOnLine(1, false));
            Assert.Equal(0, counters.OldLex);
            Assert.Equal(3, counters.LineLex);

            // the default (the old lexer as the fallback) counts oldlex as before
            var oldDefault = new SnapshotTokenSource(throwing, lines, throwing.LexText, Old().LexText, l => false, counters, logged.Add);
            oldDefault.LineTokens(2, false);
            Assert.Equal(1, counters.OldLex);
            Assert.Equal(3, counters.LineLex);
        }

        [Fact]
        public void OldPath_UntranslatedVersion_EveryLineLexedAlone()
        {
            // the old path for a version the document has not lexed: every line changed, lexed alone as XDocument does today
            var newer = BaseLines.Take(3).Concat(new[] { "    LOCAL y AS INT" }).Concat(BaseLines.Skip(3)).ToArray();
            var old = Old();
            var lines = new FakeSnapshotLines(newer, 2, l => new LineOrigin(-1, 0, true));
            var source = new SnapshotTokenSource(old, lines, old.LexText, old.LexText,
                l => ColorCore.FlagsOf(old, l).HasFlag(LineFlags.IsContinued), null, e => throw new InvalidOperationException("no log expected", e));
            Assert.False(source.CopiesTokens);
            for (int line = 0; line < newer.Length; line++)
            {
                var expected = newer[line].Length == 0 ? new List<IToken>() : SeamFixtures.LexAlone(newer[line], lines.LineStart(line), line);
                SeamFixtures.AssertSameTokens(expected, source.LineTokens(line, false), "line " + line);
                Assert.False(source.IsNonCodeLine(line));
            }
            // fresh per call, as today's lex alone
            Assert.NotSame(source.LineTokens(1, false)[0], source.LineTokens(1, false)[0]);
        }

        /// <summary>The base lines and a #define unique to this call: a rule-set key no other test has built.</summary>
        private static string[] UniqueRuleLines()
            => BaseLines.Concat(new[] { "#define SEAM_" + Guid.NewGuid().ToString("N") }).ToArray();

        [Fact]
        public void NewPath_LexText_SyncBuildCounted_NoOldLex()
        {
            // the new path's one-line lex marks UDC keywords by the rule match, never by the old lexer; rules not built yet
            // are built synchronously on the first one-line lex (counted as udcbuild), once
            var counters = new TokenSeamCounters();
            var baseLines = UniqueRuleLines();
            var tree = SeamFixtures.NewCounted(Join(baseLines), "Core", counters);
            var edited = (string[])baseLines.Clone();
            edited[2] = "    x := 10";
            var lines = new FakeSnapshotLines(edited, 2, l => l == 2 ? new LineOrigin(2, 0, true) : Same(l));
            var source = new SnapshotTokenSource(tree, lines, tree.LexText, Old().LexText,
                l => ColorCore.FlagsOf(tree, l).HasFlag(LineFlags.IsContinued), counters, e => throw new InvalidOperationException("no log expected", e));
            var endif = source.LexText("    ENDIF", lines.LineStart(3), 3);
            Assert.Equal(1, counters.UdcBuild);
            Assert.True(counters.UdcBuildMs > 0);
            Assert.Equal(1, counters.LineLex);
            Assert.Equal(0, counters.OldLex);
            Assert.Equal(0, counters.UdcFallback);
            // the header's ENDIF rule needs more than the word: not marked
            Assert.Equal(XSharpLexer.ENDIF, endif.First(t => t.Channel == XSharpLexer.DefaultTokenChannel).Type);
            // a changed line read through the seam: one more linelex, no second build
            source.LineTokens(2, false);
            Assert.Equal(1, counters.UdcBuild);
            Assert.Equal(2, counters.LineLex);
            // an unchanged line comes from the tree: no lex at all
            source.LineTokens(1, false);
            Assert.Equal(1, counters.UdcBuild);
            Assert.Equal(2, counters.LineLex);
            Assert.Equal(0, counters.OldLex);
            Assert.Equal(0, counters.UdcFallback);
        }

        [Fact]
        public void NewPath_LexText_BuildThrows_NoMarkingCounted()
        {
            // a build of the rules that throws marks no UDC keyword for that call (no word list), counted as
            // udcfallback; the first exception of the source is logged; nothing reaches the caller and the old lexer is not called
            string path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "xs-seam-" + Guid.NewGuid().ToString("N") + ".prg");
            var counters = new TokenSeamCounters();
            var logged = new List<Exception>();
            XSharp.Syntax.Ide.UdcDocumentRules.FaultForTests = (operation, p) => operation == "build" && p == path ? new InvalidOperationException("test build") : null;
            try
            {
                var tree = SeamFixtures.NewCounted(Join(UniqueRuleLines()), "Core", counters, path, logged.Add);
                var first = tree.LexText("    ENDIF", tree.LineStart(3), 3);
                Assert.Equal(XSharpLexer.ENDIF, first.First(t => t.Channel == XSharpLexer.DefaultTokenChannel).Type);
                Assert.Equal(1, counters.UdcFallback);
                Assert.Equal(0, counters.UdcPending);
                Assert.Equal(0, counters.UdcBuild);
                Assert.Equal(0, counters.OldLex);
                tree.LexText("    ENDIF", tree.LineStart(3), 3);
                Assert.Equal(2, counters.UdcFallback);
                Assert.Single(logged);
                Assert.Equal("test build", logged[0].Message);
            }
            finally
            {
                XSharp.Syntax.Ide.UdcDocumentRules.FaultForTests = null;
            }
        }

        [Fact]
        public void SwitchedToLexer_ChangedLine_CountsOldLex()
        {
            // after a switch to the old lexer (XSharpClassifier.SwitchToLexer) the seam's base is a LexerTokenSource
            // whose one-line lex is the old lexer, not wrapped; the seam (lineLexIsOld, !IsTree) counts each changed line once as oldlex
            var counters = new TokenSeamCounters();
            var replacement = Old();
            var lines = new FakeSnapshotLines(Edit((2, "    x := 10"), (3, "    x := 20")), 2,
                l => l == 2 || l == 3 ? new LineOrigin(l, 0, true) : Same(l));
            var source = new SnapshotTokenSource(replacement, lines, replacement.LexText, replacement.LexText,
                l => ColorCore.FlagsOf(replacement, l).HasFlag(LineFlags.IsContinued), counters,
                e => throw new InvalidOperationException("no log expected", e), lineLexIsOld: true);
            source.LineTokens(2, false);
            Assert.Equal(1, counters.OldLex);
            Assert.Equal(0, counters.LineLex);
            // an unchanged line: no lex
            source.LineTokens(1, false);
            Assert.Equal(1, counters.OldLex);
            // the second changed line, and the one-line lex of a line: one each
            source.TokensOnLine(3, false);
            Assert.Equal(2, counters.OldLex);
            source.LexLine(2);
            Assert.Equal(3, counters.OldLex);
            Assert.Equal(0, counters.LineLex);
        }

        [Fact]
        public void OldPath_DocumentVersionWithoutSource_ServesCachedLines()
        {
            // A document with SetTokens but no SetTokenSource (Find All References' private documents) reads the
            // per-line lists it was given for its own version, e.g. the spliced expression tokens of an interpolated string,
            // not a lex of the line alone (which gives the string token)
            string[] text = { "FUNCTION Start() AS VOID", "    ? i\"{x + 1}\"", "", "    RETURN" };
            var lines = new FakeSnapshotLines(text, 5, l => new LineOrigin(-1, 0, true));
            LineLexer lexer = (lineText, lineStart, line) => SeamFixtures.LexAlone(lineText, lineStart, line);
            // line 1: the expression "x + 1" at its place in the string, 1 based Line as the document's lists have it
            var spliced = SeamFixtures.LexAlone("x + 1", lines.LineStart(1) + 8, 2).Where(t => t.Type != XSharpLexer.Eof).ToList();
            var cached = new Dictionary<int, IList<IToken>>
            {
                [1] = spliced,
                [3] = SeamFixtures.LexAlone(text[3], lines.LineStart(3), 4),
            };
            var source = SnapshotTokenSource.OldPath(null, lines, l => cached.TryGetValue(l, out var list) ? list : new List<IToken>(),
                lexer, l => false, e => throw new InvalidOperationException("no log expected", e));
            Assert.Equal(5, source.Version);
            Assert.Equal(text.Length, source.LineCount);
            Assert.False(source.CopiesTokens);
            for (int line = 0; line < text.Length; line++)
            {
                var expected = cached.TryGetValue(line, out var list) ? list : new List<IToken>();
                foreach (var withContinuation in new[] { false, true })
                {
                    var actual = source.LineTokens(line, withContinuation);
                    Assert.Equal(expected.Count, actual.Count);
                    for (int i = 0; i < expected.Count; i++)
                        Assert.Same(expected[i], actual[i]);
                }
                Assert.False(source.IsNonCodeLine(line));
            }
            Assert.Equal(XSharpLexer.ID, source.TokensOnLine(1, false)[0].Kind);
            Assert.Equal(XSharpLexer.ID, source.TokenAt(lines.LineStart(1) + 8).Kind);
            // a line whose list is gone (the document moved to another version): lexed alone
            var gone = SnapshotTokenSource.OldPath(null, lines, l => null, lexer, l => false, e => { });
            SeamFixtures.AssertSameTokens(SeamFixtures.LexAlone(text[1], lines.LineStart(1), 1), gone.LineTokens(1, false), "gone");
            // without the lists (not the document's version): every line lexed alone, as before
            var untranslated = SnapshotTokenSource.OldPath(null, lines, null, lexer, l => false, e => { });
            SeamFixtures.AssertSameTokens(SeamFixtures.LexAlone(text[1], lines.LineStart(1), 1), untranslated.LineTokens(1, false), "untranslated");
        }

        [Fact]
        public void Untranslated_CodeLineOnExcludedBaseIndex_IsCode()
        {
            // three lines pasted above the #ifdef: the code line "    x := 8" lands on the index of the excluded base line 10;
            // untranslated (old path) or without a base the origin has no base line, so the line is code and lexed alone
            var newer = BaseLines.Take(9).Concat(new[] { "    x := 7", "    x := 8", "    x := 9" }).Concat(BaseLines.Skip(9)).ToArray();
            Assert.Equal("    x := 8", newer[10]);
            var tree = New();
            Assert.True(tree.IsNonCodeLine(10));
            var counters = new TokenSeamCounters();
            var lines = new FakeSnapshotLines(newer, 2, l => new LineOrigin(-1, 0, true));
            var source = Wrap(tree, lines, counters);
            Assert.False(source.IsNonCodeLine(10));
            var lexed = source.LexLine(10);
            Assert.NotNull(lexed);
            Assert.Contains(lexed, t => t.Text == "8" && t.StartIndex == lines.LineStart(10) + 9);
            Assert.Contains(source.LineTokens(10, false), t => t.Text == "8");
            // the excluded lines themselves moved to 12..14 and are read as code too (today's lex alone)
            Assert.False(source.IsNonCodeLine(13));
        }

        /// <summary>The lines of a newer (or the same) snapshot with an explicit origin per line.</summary>
        internal sealed class FakeSnapshotLines : ISnapshotLines
        {
            private readonly string[] _lines;
            private readonly int[] _starts;
            private readonly Func<int, LineOrigin> _origin;

            internal FakeSnapshotLines(string[] lines, int version, Func<int, LineOrigin> origin)
            {
                _lines = lines;
                Version = version;
                _origin = origin;
                Text = Join(lines);
                _starts = new int[lines.Length];
                for (int i = 1; i < lines.Length; i++)
                    _starts[i] = _starts[i - 1] + lines[i - 1].Length + 2;
            }

            internal string Text { get; }
            public int Version { get; }
            public int LineCount => _lines.Length;
            public int LineStart(int line) => _starts[line];
            public string LineText(int line) => _lines[line];

            public int LineOf(int position)
            {
                int line = 0;
                while (line + 1 < _starts.Length && _starts[line + 1] <= position)
                    line++;
                return line;
            }

            public string GetText(int start, int length)
            {
                start = Math.Max(0, Math.Min(start, Text.Length));
                length = Math.Max(0, Math.Min(length, Text.Length - start));
                return Text.Substring(start, length);
            }

            public LineOrigin Origin(int line) => _origin(line);
        }

        /// <summary>A base whose token reads throw (a bug in the tree source).</summary>
        private sealed class ThrowingSource : IXsTokenSource
        {
            private readonly IXsTokenSource _inner;

            internal ThrowingSource(IXsTokenSource inner) => _inner = inner;

            public int Version => _inner.Version;
            public int LineCount => _inner.LineCount;
            public string GetText(int start, int length) => _inner.GetText(start, length);
            public XsToken TokenAt(int position) => throw new InvalidOperationException("TokenAt");
            public IReadOnlyList<XsToken> TokensOnLine(int line, bool withContinuation) => throw new InvalidOperationException("TokensOnLine");
            public int LineOf(int position) => _inner.LineOf(position);
            public int LineStart(int line) => _inner.LineStart(line);
            public IList<IToken> LineTokens(int line, bool withContinuation) => throw new InvalidOperationException("LineTokens");
            public IList<IToken> LexText(string lineText, int lineStart, int line) => throw new InvalidOperationException("LexText");
            public bool IsNonCodeLine(int line) => throw new InvalidOperationException("IsNonCodeLine");
            public IList<IToken> LexLine(int line) => throw new InvalidOperationException("LexLine");
            public bool CopiesTokens => true;
        }
    }
}
