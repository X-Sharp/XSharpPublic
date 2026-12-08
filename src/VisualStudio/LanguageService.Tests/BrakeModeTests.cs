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
using static XSharp.LanguageService.Tests.SnapshotTokenSourceTests;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The brake mode of the classifier (new-parser option on, supported dialect, Disable Entity
    /// Parsing or Disable Syntax Colorization ticked): the choice of the mode, the per-mode steps of a lex, the lexer-only source
    /// of a version (counted once), and the whole-file list without a parse. The classifier itself needs Visual Studio; its
    /// decisions are the VS-free helpers of NewPathSources tested here. In the bridge-lex collection: they read the process-wide
    /// lexonly and bridgelex counters.
    /// </summary>
    [Collection(nameof(BridgeLexCounterCollection))]
    public class BrakeModeTests
    {
        private static readonly string[] Lines =
        {
            "FUNCTION Start() AS VOID",     // 0
            "    LOCAL x AS INT",           // 1
            "    x := 1",                   // 2
            "    // a comment",             // 3
            "    RETURN",                   // 4
        };

        private static readonly string Text = string.Join("\r\n", Lines);

        private static readonly string[] NoValues = Array.Empty<string>();

        private static void NoLog(Exception e) => throw new InvalidOperationException("no log expected", e);

        /// <summary>Brake mode = option on (a supported dialect) and a box ticked; tree = option on, both boxes off;
        /// old = the option off (or an unsupported dialect), whatever the boxes say.</summary>
        [Fact]
        public void ModeOf_Table()
        {
            foreach (var entity in new[] { false, true })
            {
                foreach (var highlighting in new[] { false, true })
                {
                    Assert.Equal(ClassifierMode.Old, NewPathSources.ModeOf(false, entity, highlighting));
                }
            }
            Assert.Equal(ClassifierMode.Tree, NewPathSources.ModeOf(true, false, false));
            Assert.Equal(ClassifierMode.Brake, NewPathSources.ModeOf(true, true, false));
            Assert.Equal(ClassifierMode.Brake, NewPathSources.ModeOf(true, false, true));
            Assert.Equal(ClassifierMode.Brake, NewPathSources.ModeOf(true, true, true));
        }

        /// <summary>A consumer asks for the tokens of version v before its brake install (BeforeInstall); the install takes the same source from the cache: lexonly +1, not +2.</summary>
        [Fact]
        public void Brake_ConsumerBeforeInstall_CountsOnce()
        {
            var counters = new TokenSeamCounters();
            var cache = new VersionCache();
            var buffer = new object();
            int before = TokenSeamCounters.LexOnly;
            int reads = 0;
            var lines = new FakeSnapshotLines(Lines, 7, l => new LineOrigin(l, 0, false));
            Func<string> text = () => { reads++; return lines.Text; };
            NewPathSources.BeforeInstall(cache, buffer, lines, text, SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            var cached = cache.Get(buffer, 7, () => throw new InvalidOperationException("cached"));
            var installed = NewPathSources.BrakeInstallSource(cache, buffer, 7, text, SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            Assert.Same(cached, installed);
            Assert.True(((TreeTokenSource)installed).IsLexOnly);
            Assert.Equal(1, reads);
            Assert.Equal(1, TokenSeamCounters.LexOnly - before);
            // the install first, without a consumer: built and counted once too
            var next = NewPathSources.BrakeInstallSource(cache, buffer, 8, () => Text, SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            Assert.Equal(8, next.Version);
            Assert.Equal(2, TokenSeamCounters.LexOnly - before);
            Assert.Equal(0, counters.OldLex);
            Assert.Equal(0, counters.LineLex);
        }

        /// <summary>The whole-file list of a version in brake mode (MaterializeTokens) is the list of
        /// its lexer-only source: every line's tokens in order, the end of file token last, TokenIndex the index; no token bridge
        /// (no parse), no lexonly beyond the source's own.</summary>
        [Fact]
        public void Brake_Materialize_UsesLexOnlyList()
        {
            var counters = new TokenSeamCounters();
            var cache = new VersionCache();
            var buffer = new object();
            int bridgeBefore = TokenSeamCounters.BridgeLex;
            int lexOnlyBefore = TokenSeamCounters.LexOnly;
            var source = NewPathSources.BrakeInstallSource(cache, buffer, 3, () => Text, SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            var tokens = NewPathSources.LexOnlyTokens(source);
            var expected = new List<IToken>();
            for (int line = 0; line < source.LineCount; line++)
                expected.AddRange(source.LineTokens(line, false));
            Assert.Equal(XSharpLexer.Eof, tokens[tokens.Count - 1].Type);
            var withoutEof = tokens.Take(tokens.Count - 1).ToList();
            Assert.Equal(expected.Where(t => t.Type != XSharpLexer.Eof).Select(Describe), withoutEof.Select(Describe));
            for (int i = 0; i < tokens.Count; i++)
                Assert.Equal(i, tokens[i].TokenIndex);
            Assert.Contains(tokens, t => t.Text == "Start");
            // a second call: new tokens (the consumers change Text and Type), the same list
            var again = NewPathSources.LexOnlyTokens(source);
            Assert.NotSame(tokens[0], again[0]);
            Assert.Equal(tokens.Select(Describe), again.Select(Describe));
            Assert.Equal(0, TokenSeamCounters.BridgeLex - bridgeBefore);
            Assert.Equal(1, TokenSeamCounters.LexOnly - lexOnlyBefore);
            Assert.Equal(0, counters.OldLex);
        }

        private static string Describe(IToken t) => t.Type + ":" + t.Text + "@" + t.StartIndex + "/" + t.Line;

        /// <summary>Parse() in brake mode (CompletionXmlDoc) parses nothing and raises no
        /// ParseCompleted: ParseAsync returns false at once in brake mode, whichever box is ticked. The classifier's guard reads
        /// this helper; the event itself is a VS-check item.</summary>
        [Fact]
        public void Brake_ParseCall_NoParseNoEvent()
        {
            Assert.False(NewPathSources.MayParse(NewPathSources.ModeOf(true, true, false)));
            Assert.False(NewPathSources.MayParse(NewPathSources.ModeOf(true, false, true)));
            Assert.False(NewPathSources.MayParse(NewPathSources.ModeOf(true, true, true)));
            Assert.True(NewPathSources.MayParse(ClassifierMode.Tree));
            // the old path keeps its own guard (DisableEntityParsing in ParseAsync), unchanged
            Assert.True(NewPathSources.MayParse(ClassifierMode.Old));
            // a lex in brake mode never hands over to ParseAsync
            Assert.False(NewPathSources.LexParses(NewPathSources.LexStepOf(ClassifierMode.Brake, false)));
            Assert.False(NewPathSources.LexParses(NewPathSources.LexStepOf(ClassifierMode.Brake, true)));
        }

        /// <summary>A box ticked while the file is open, a tree source of version 5 installed. Entity
        /// parsing off: version 5 again installs nothing (the tree source keeps its colors), version 6 gets the lexer-only
        /// install; never a parse, never the old path's ClassifyBuffer (which would drop the installed source). Colorization off:
        /// no install, no parse, the installed source kept.</summary>
        [Fact]
        public void Brake_TickedWhileOpen_KeepsSourceNoParse()
        {
            var buffer = new object();
            var mode = NewPathSources.ModeOf(true, true, false);
            var step = NewPathSources.LexStepOf(mode, false);
            Assert.Equal(LexStep.BrakeInstall, step);
            Assert.False(NewPathSources.LexParses(step));
            Assert.False(NewPathSources.NeedsBrakeInstall(true, buffer, 5, buffer, 5));
            Assert.True(NewPathSources.NeedsBrakeInstall(true, buffer, 5, buffer, 6));
            // an older version than the installed one: Install would refuse it, nothing to do
            Assert.False(NewPathSources.NeedsBrakeInstall(true, buffer, 6, buffer, 5));
            // nothing installed yet, or another buffer's source: install
            Assert.True(NewPathSources.NeedsBrakeInstall(false, null, -1, buffer, 1));
            Assert.True(NewPathSources.NeedsBrakeInstall(true, new object(), 9, buffer, 1));
            var off = NewPathSources.LexStepOf(NewPathSources.ModeOf(true, false, true), true);
            Assert.Equal(LexStep.Nothing, off);
            Assert.False(NewPathSources.LexParses(off));
            Assert.False(NewPathSources.MayParse(mode));
        }

        /// <summary>The box unticked: the next version is on the tree path again, its lex hands over to
        /// the parse (which installs a tree source over the lexer-only one).</summary>
        [Fact]
        public void Brake_Unticked_NextVersionTree()
        {
            var mode = NewPathSources.ModeOf(true, false, false);
            Assert.Equal(ClassifierMode.Tree, mode);
            var step = NewPathSources.LexStepOf(mode, false);
            Assert.Equal(LexStep.TreeParse, step);
            Assert.True(NewPathSources.LexParses(step));
            Assert.True(NewPathSources.MayParse(mode));
            // the option off: the old path's ClassifyBuffer, as today
            Assert.Equal(LexStep.Old, NewPathSources.LexStepOf(NewPathSources.ModeOf(false, true, false), false));
        }

        /// <summary>Disable Syntax Colorization (alone or with entity parsing off), the file opened with the box
        /// ticked: LexAsync prepares no version (no document is created) and parses nothing; GetTokenSource gives the empty source
        /// as today (every line lexed alone into nothing): no token, nothing lexed, lexonly unchanged.</summary>
        [Fact]
        public void ColorizationOff_NoDocument_NoLex()
        {
            foreach (var entity in new[] { false, true })
            {
                var step = NewPathSources.LexStepOf(NewPathSources.ModeOf(true, entity, true), true);
                Assert.Equal(LexStep.Nothing, step);
                Assert.False(NewPathSources.PreparesVersion(step, false));
                Assert.False(NewPathSources.LexParses(step));
                Assert.Equal(ConsumerSource.Empty, NewPathSources.ConsumerSourceOf(step, false, false));
            }
            int lexOnlyBefore = TokenSeamCounters.LexOnly;
            int bridgeBefore = TokenSeamCounters.BridgeLex;
            var lines = new FakeSnapshotLines(Lines, 4, l => new LineOrigin(-1, 0, true));
            var empty = NewPathSources.EmptySource(lines);
            for (int line = 0; line < Lines.Length; line++)
                Assert.Empty(empty.LineTokens(line, false));
            Assert.Equal(0, TokenSeamCounters.LexOnly - lexOnlyBefore);
            Assert.Equal(0, TokenSeamCounters.BridgeLex - bridgeBefore);
        }

        /// <summary>Disable Syntax Colorization ticked while the file is open (a document exists):
        /// LexAsync prepares the new version lazily (oldlex attached), no parse; GetTokenSource serves an installed source through
        /// the seam (it is not dropped), without one the before-install lexer-only source of the version (counted once as lexonly, shared with
        /// the whole-file list of MaterializeTokens), never the old path's OldPathTokenSource; oldlex 0, no token bridge.</summary>
        [Fact]
        public void ColorizationOff_TickedWhileOpen_TokensFromLexOnly()
        {
            var step = NewPathSources.LexStepOf(NewPathSources.ModeOf(true, false, true), true);
            Assert.True(NewPathSources.PreparesVersion(step, true));
            Assert.False(NewPathSources.LexParses(step));
            Assert.Equal(ConsumerSource.Installed, NewPathSources.ConsumerSourceOf(step, true, true));
            Assert.Equal(ConsumerSource.BeforeInstall, NewPathSources.ConsumerSourceOf(step, false, true));
            var counters = new TokenSeamCounters();
            var cache = new VersionCache();
            var buffer = new object();
            int lexOnlyBefore = TokenSeamCounters.LexOnly;
            int bridgeBefore = TokenSeamCounters.BridgeLex;
            var lines = new FakeSnapshotLines(Lines, 9, l => new LineOrigin(l, 0, false));
            var source = NewPathSources.BeforeInstall(cache, buffer, lines, () => lines.Text, SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            Assert.Contains(source.LineTokens(0, false), t => t.Text == "Start");
            Assert.Contains(source.LineTokens(1, false), t => t.Text == "x");
            // the whole-file list of the same version (BrakeTokens): the cached lexer-only source, not lexed again
            var whole = NewPathSources.BrakeInstallSource(cache, buffer, 9, () => throw new InvalidOperationException("lexed again"),
                SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            Assert.True(((TreeTokenSource)whole).IsLexOnly);
            Assert.Contains(NewPathSources.LexOnlyTokens(whole), t => t.Text == "Start");
            Assert.Equal(1, TokenSeamCounters.LexOnly - lexOnlyBefore);
            Assert.Equal(0, TokenSeamCounters.BridgeLex - bridgeBefore);
            Assert.Equal(0, counters.OldLex);
        }

        /// <summary>The consumers' token source per step: an installed source first (every mode, as today); in
        /// brake mode and on the tree path never the old path's source; the old path unchanged (the document's OldPathTokenSource,
        /// the empty source without a document). LexAsync prepares a version on the new path, in brake mode with colorization off
        /// only of an existing document, never on the old path.</summary>
        [Fact]
        public void ConsumerSource_Table()
        {
            foreach (var step in new[] { LexStep.TreeParse, LexStep.BrakeInstall, LexStep.Nothing, LexStep.Old })
            {
                foreach (var document in new[] { false, true })
                {
                    Assert.Equal(ConsumerSource.Installed, NewPathSources.ConsumerSourceOf(step, true, document));
                    var choice = NewPathSources.ConsumerSourceOf(step, false, document);
                    if (step != LexStep.Old)
                        Assert.NotEqual(ConsumerSource.OldPath, choice);
                }
            }
            Assert.Equal(ConsumerSource.BeforeInstall, NewPathSources.ConsumerSourceOf(LexStep.TreeParse, false, false));
            Assert.Equal(ConsumerSource.BeforeInstall, NewPathSources.ConsumerSourceOf(LexStep.BrakeInstall, false, false));
            Assert.Equal(ConsumerSource.OldPath, NewPathSources.ConsumerSourceOf(LexStep.Old, false, true));
            Assert.Equal(ConsumerSource.Empty, NewPathSources.ConsumerSourceOf(LexStep.Old, false, false));
            Assert.True(NewPathSources.PreparesVersion(LexStep.TreeParse, false));
            Assert.True(NewPathSources.PreparesVersion(LexStep.BrakeInstall, false));
            Assert.False(NewPathSources.PreparesVersion(LexStep.Old, true));
        }
    }
}
