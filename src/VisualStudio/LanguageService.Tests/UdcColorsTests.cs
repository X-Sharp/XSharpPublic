//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.LanguageService.Colorizer;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The test classes that set the static UdcDocumentRules.FaultForTests run alone: one class resetting
    /// the hook must not clear it while a fault test of another class runs.
    /// </summary>
    [CollectionDefinition(nameof(UdcFaultHookCollection), DisableParallelization = true)]
    public class UdcFaultHookCollection { }

    /// <summary>
    /// The colors of an installed tree source mark UDC keywords with the matcher (the view WithUdcRules) when
    /// the document's rules are built at install; while they are still being built, no UDC keyword (L2: no word list; each
    /// painted line counted once as udcpending and recorded for the repaint), then a background build (StartUdcBuild) delivers the
    /// source of the same version on the matcher view.
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class UdcColorsTests
    {
        private static readonly TimeSpan Wait = TimeSpan.FromSeconds(30);

        private static string Join(params string[] lines) => string.Join("\r\n", lines);

        /// <summary>A #define unique to this call: a rule-set key nothing has built.</summary>
        private static string UniqueDefine() => "#define UC_" + Guid.NewGuid().ToString("N");

        /// <summary>
        /// The plain view of the new parse of <paramref name="text"/> (VO) and its rules, as the classifier gets them. A parse builds its rule set, so its rules are built; the pending window of the colors remains for a parse on the
        /// UI thread with an uncached set, which <paramref name="pending"/> runs (cached-only, a key of its own needed).
        /// </summary>
        private static (IdeTokenView View, UdcDocumentRules Rules) Parse(string text, string path = null, bool pending = false)
        {
            var options = new IdeParseOptions
            {
                Dialect = "VO",
                VsValues = new[] { "dialect:VO" },
                SourcePath = path ?? SeamFixtures.DocumentPath,
            };
            IdeParseResult result;
            using (pending ? XsIdeDocument.CachedUdcRulesOnly() : null)
            {
                result = XsIdeDocument.Parse(text, options).Current;
            }
            Assert.NotNull(result.Tokens);
            Assert.Equal(pending, result.UdcRulesPending);
            var rules = UdcDocumentRules.Of(result);
            Assert.NotNull(rules);
            return (result.Tokens, rules);
        }

        /// <summary>A parse result's rules are the tree's built set: the installed source is not pending and counts nothing.</summary>
        [Fact]
        public void TreeSet_SourceNotPending_NoFallback()
        {
            string text = Join(UniqueDefine(),     // 0
                "FUNCTION F() AS VOID",             // 1
                " LOCAL x AS INT",                  // 2
                " DEFAULT x TO 1",                  // 3
                " RETURN",                          // 4
                "");
            var (view, rules) = Parse(text);
            Assert.True(rules.IsBuilt);
            var counters = new TokenSeamCounters();
            var source = new TreeTokenSource(view, text, 1, rules, counters);
            Assert.False(source.IsUdcPending);
            Assert.True(source.HasUdcRules);

            source.NotePainted(0, source.LineCount - 1);
            Assert.Equal(new[] { "DEFAULT", "TO" }, UdcWords(text, source.TokensOnLine(3, false)));
            Assert.Equal(0, counters.UdcPending);
            Assert.Equal(0, counters.UdcFallback);
            Assert.Equal(0, counters.UdcBuild);
            Assert.Empty(source.PendingLines);
        }

        private static string[] UdcWords(string text, IReadOnlyList<XsToken> tokens)
            => tokens.Where(t => t.IsUdcKeyword).Select(t => text.Substring(t.Start, t.Length)).ToArray();

        private static XsToken FirstCode(IReadOnlyList<XsToken> tokens)
            => tokens.First(t => t.Role == XsTokenRole.Code && t.Kind != XSharpLexer.EOS);

        [Fact]
        public void Pending_PaintedLines_Unmarked_CountsAndRecordsLines()
        {
            string text = Join(UniqueDefine(),     // 0
                "FUNCTION F() AS VOID",             // 1
                " LOCAL x AS INT",                  // 2
                " DEFAULT x TO 1",                  // 3
                " RETURN",                          // 4
                "");
            var (view, rules) = Parse(text, pending: true);
            Assert.False(rules.IsBuilt);
            var counters = new TokenSeamCounters();
            var source = new TreeTokenSource(view, text, 1, rules, counters);
            Assert.False(source.HasUdcRules);
            Assert.True(source.IsUdcPending);

            // no UDC keyword until the rules are built (no word list); a read alone records nothing
            Assert.Empty(UdcWords(text, source.TokensOnLine(3, false)));
            Assert.Empty(source.PendingLines);
            Assert.Equal(0, counters.UdcFallback);
            // the paint of line 3 (GetSourceClassificationSpans): recorded and counted once
            source.NotePainted(3, 3);
            Assert.Equal(1, counters.UdcPending);
            Assert.Equal(1, counters.UdcFallback);
            Assert.Equal(new[] { 3 }, source.PendingLines);
            // a second paint of the line counts nothing; a range is clipped to the lines of the text
            source.NotePainted(3, 3);
            Assert.Equal(1, counters.UdcPending);
            source.NotePainted(4, 99);
            Assert.Equal(new[] { 3, 4, 5 }, source.PendingLines);
            Assert.Equal(3, counters.UdcPending);
            Assert.Equal(3, counters.UdcFallback);
            Assert.False(rules.IsBuilt);
        }

        [Fact]
        public void Pending_WholeFileWalks_RecordNothing()
        {
            // the install's region walk, the line flags and the identifier index read every line of the pending
            // source; none of them is a paint, so no line is recorded or counted, and the repaint stays the painted lines
            string text = Join(UniqueDefine(),     // 0
                "FUNCTION F() AS VOID",             // 1
                " LOCAL x AS INT",                  // 2
                " DEFAULT x TO 1",                  // 3
                " x := 2",                          // 4
                " DEFAULT x TO 3",                  // 5
                " RETURN",                          // 6
                "");
            var (view, rules) = Parse(text, pending: true);
            var counters = new TokenSeamCounters();
            var source = new TreeTokenSource(view, text, 1, rules, counters);
            Assert.True(source.IsUdcPending);

            ColorCore.LexerRegionSetOf(source, false, false);
            for (int line = 0; line < source.LineCount; line++)
                ColorCore.FlagsOf(source, line);
            ColorCore.Identifiers(source).ToList();
            Assert.Empty(source.PendingLines);
            Assert.Equal(0, counters.UdcPending);
            Assert.Equal(0, counters.UdcFallback);

            source.NotePainted(2, 3);
            source.NotePainted(5, 5);
            Assert.Equal(new[] { (2, 3), (5, 5) }, ColorCore.LineRanges(source.PendingLines));
            Assert.Equal(3, counters.UdcPending);
        }

        [Fact]
        public void LineRanges_ConsecutiveLinesJoined()
        {
            Assert.Empty(ColorCore.LineRanges(Array.Empty<int>()));
            Assert.Equal(new[] { (4, 4) }, ColorCore.LineRanges(new[] { 4 }));
            Assert.Equal(new[] { (0, 2), (4, 4), (6, 8) }, ColorCore.LineRanges(new[] { 0, 1, 2, 4, 6, 7, 8 }));
        }

        [Fact]
        public void Built_TokensOnLine_Matcher_NoFallback()
        {
            string text = Join("#xtranslate MYTR(<x>) => (<x>)", // 0
                "FUNCTION F() AS VOID",                         // 1
                " LOCAL a AS INT",                              // 2
                " a := MYTR(1)",                                // 3
                " ENDIF",                                       // 4
                " RETURN",                                      // 5
                "");
            var (view, rules) = Parse(text);
            rules.EnsureBuilt();
            var counters = new TokenSeamCounters();
            var source = new TreeTokenSource(view, text, 1, rules, counters);
            Assert.True(source.HasUdcRules);

            // the header's ENDIF rule needs more than the word: not marked
            var endif = FirstCode(source.TokensOnLine(4, false));
            Assert.Equal((XSharpLexer.ENDIF, false), (endif.Kind, endif.IsUdcKeyword));
            // a translate word in an assignment: marked
            Assert.Equal(new[] { "MYTR" }, UdcWords(text, source.TokensOnLine(3, false)));
            for (int line = 0; line < source.LineCount; line++)
                source.TokensOnLine(line, false);
            Assert.Equal(0, counters.UdcFallback);
            Assert.Equal(0, counters.UdcPending);
            Assert.Empty(source.PendingLines);
        }

        [Fact]
        public void StartUdcBuild_DeliversMatcherSource()
        {
            string text = Join(UniqueDefine(),     // 0
                "FUNCTION F() AS VOID",             // 1
                " LOCAL x AS INT",                  // 2
                " DEFAULT x TO 1",                  // 3
                " RETURN",                          // 4
                "");
            var (view, rules) = Parse(text, pending: true);
            Assert.False(rules.IsBuilt);
            var counters = new TokenSeamCounters();
            var pending = new TreeTokenSource(view, text, 7, rules, counters);
            int calls = 0;
            var delivered = new TaskCompletionSource<TreeTokenSource>(TaskCreationOptions.RunContinuationsAsynchronously);
            Action<TreeTokenSource> onBuilt = s =>
            {
                Interlocked.Increment(ref calls);
                delivered.TrySetResult(s);
            };

            pending.StartUdcBuild(onBuilt);
            Assert.True(delivered.Task.Wait(Wait), "onBuilt was not called");
            var built = delivered.Task.Result;
            Assert.True(rules.IsBuilt);
            Assert.True(built.HasUdcRules);
            Assert.Equal(7, built.Version);
            Assert.Equal(new[] { "DEFAULT", "TO" }, UdcWords(text, built.TokensOnLine(3, false)));

            // no second build: not again for the pending source, never for the delivered one
            pending.StartUdcBuild(onBuilt);
            built.StartUdcBuild(onBuilt);
            Thread.Sleep(200);
            Assert.Equal(1, Volatile.Read(ref calls));
            // the background build is no synchronous build of a one-line lex, and no fallback
            Assert.Equal(0, counters.UdcBuild);
            Assert.Equal(0, counters.UdcFallback);
        }

        [Fact]
        public void StartUdcBuild_BuildThrows_CountedOnceNotEscaping()
        {
            string path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "xs-colors-" + Guid.NewGuid().ToString("N") + ".prg");
            string text = Join(UniqueDefine(), "FUNCTION F() AS VOID", " LOCAL x AS INT", " DEFAULT x TO 1", " RETURN", "");
            var (view, rules) = Parse(text, path, pending: true);
            var counters = new TokenSeamCounters();
            var logged = new List<Exception>();
            int calls = 0;
            UdcDocumentRules.FaultForTests = (operation, p) => operation == "build" && p == path ? new InvalidOperationException("test build") : null;
            try
            {
                Assert.False(rules.IsBuilt);
                var pending = new TreeTokenSource(view, text, 1, rules, counters, null, e => { lock (logged) logged.Add(e); });
                pending.StartUdcBuild(s => Interlocked.Increment(ref calls));
                var watch = Stopwatch.StartNew();
                while (counters.UdcFallback == 0 && watch.Elapsed < Wait)
                    Thread.Sleep(10);
                Thread.Sleep(100);
                Assert.Equal(1, counters.UdcFallback);
                Assert.Equal(0, counters.UdcPending);
                Assert.Equal(0, Volatile.Read(ref calls));
                lock (logged)
                    Assert.Equal("test build", Assert.Single(logged).Message);
            }
            finally
            {
                UdcDocumentRules.FaultForTests = null;
            }
        }

        [Fact]
        public void LexText_BuildThrows_NotBuiltAgain()
        {
            // udcbuild on the UI thread at most once: a one-line lex whose synchronous build throws
            // marks no UDC keyword (counted, logged once; no word list); later lexes of the version (the next line of a
            // Format Document, the successor source that shares the rules) do not build again
            string path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "xs-colors-" + Guid.NewGuid().ToString("N") + ".prg");
            string text = Join(UniqueDefine(), "FUNCTION F() AS VOID", " LOCAL x AS INT", " DEFAULT x TO 1", " RETURN", "");
            var (view, rules) = Parse(text, path, pending: true);
            var counters = new TokenSeamCounters();
            var logged = new List<Exception>();
            int builds = 0;
            UdcDocumentRules.FaultForTests = (operation, p) =>
            {
                if (operation != "build" || p != path)
                    return null;
                Interlocked.Increment(ref builds);
                return new InvalidOperationException("test build");
            };
            try
            {
                var source = new TreeTokenSource(view, text, 1, rules, counters, null, e => { lock (logged) logged.Add(e); });
                for (int i = 0; i < 3; i++)
                {
                    var tokens = source.LexText(" DEFAULT x TO 1", source.LineStart(3), 3);
                    // no word list: DEFAULT is not marked
                    Assert.DoesNotContain(tokens, t => t.Type == XSharpLexer.UDC_KEYWORD);
                }
                Assert.Equal(1, Volatile.Read(ref builds));
                Assert.Equal(3, counters.UdcFallback);
                Assert.Equal(0, counters.UdcBuild);
                lock (logged)
                    Assert.Equal("test build", Assert.Single(logged).Message);

                var successor = new TreeTokenSource(view, text, 1, rules, counters);
                successor.LexText(" DEFAULT x TO 1", successor.LineStart(3), 3);
                Assert.Equal(1, Volatile.Read(ref builds));
                Assert.Equal(4, counters.UdcFallback);
            }
            finally
            {
                UdcDocumentRules.FaultForTests = null;
            }
        }

        [Fact]
        public void StartUdcBuild_BuildThrows_LexTextDoesNotBuildAgain()
        {
            // the background build's failure is remembered too; the one-line lex then marks no UDC keyword
            string path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "xs-colors-" + Guid.NewGuid().ToString("N") + ".prg");
            string text = Join(UniqueDefine(), "FUNCTION F() AS VOID", " LOCAL x AS INT", " DEFAULT x TO 1", " RETURN", "");
            var (view, rules) = Parse(text, path, pending: true);
            var counters = new TokenSeamCounters();
            int builds = 0;
            UdcDocumentRules.FaultForTests = (operation, p) =>
            {
                if (operation != "build" || p != path)
                    return null;
                Interlocked.Increment(ref builds);
                return new InvalidOperationException("test build");
            };
            try
            {
                var pending = new TreeTokenSource(view, text, 1, rules, counters, null, e => { });
                pending.StartUdcBuild(s => { });
                var watch = Stopwatch.StartNew();
                while (counters.UdcFallback == 0 && watch.Elapsed < Wait)
                    Thread.Sleep(10);
                Assert.Equal(1, Volatile.Read(ref builds));
                pending.LexText(" DEFAULT x TO 1", pending.LineStart(3), 3);
                Assert.Equal(1, Volatile.Read(ref builds));
                Assert.Equal(2, counters.UdcFallback);
                Assert.Equal(0, counters.UdcBuild);
            }
            finally
            {
                UdcDocumentRules.FaultForTests = null;
            }
        }

        [Fact]
        public void TextAndExcludedLines_Unchanged()
        {
            string text = Join("FUNCTION F() AS VOID", // 0
                " LOCAL x AS INT",                      // 1
                " TEXT",                                // 2
                " DEFAULT x TO 1",                      // 3
                " ENDIF",                               // 4
                " ENDTEXT",                             // 5
                "#ifdef NOT_DEFINED",                   // 6
                " DEFAULT x TO 2",                      // 7
                " ENDIF",                               // 8
                "#endif",                               // 9
                " DEFAULT x TO 3",                      // 10
                " RETURN",                              // 11
                "");
            var (view, rules) = Parse(text);
            rules.EnsureBuilt();
            var matcher = new TreeTokenSource(view, text, 1, rules);
            var plain = new TreeTokenSource(view, text, 1);
            Assert.True(matcher.HasUdcRules);
            Assert.False(plain.HasUdcRules);

            foreach (int line in new[] { 3, 4, 6, 7, 8, 9 })
                Assert.Equal(plain.TokensOnLine(line, false), matcher.TokensOnLine(line, false));
            // a code line: the matcher is at work there (DEFAULT ... TO of the header marked); the plain view marks nothing
            Assert.Empty(UdcWords(text, plain.TokensOnLine(10, false)));
            Assert.Equal(new[] { "DEFAULT", "TO" }, UdcWords(text, matcher.TokensOnLine(10, false)));
        }

        /// <summary>
        /// The classifier installs a new source (a new matcher view) for every version; its region walk and line flags
        /// read every line, and an unchanged statement must come from the match cache of the previous versions: only the
        /// statement typed in runs the matcher. The marking stays the matcher's.
        /// </summary>
        [Fact]
        public void NextVersion_RegionWalkAndFlags_MatchOnlyTheChangedStatement()
        {
            string name = "x_" + Guid.NewGuid().ToString("N");
            string text = Join("FUNCTION F() AS VOID", " LOCAL " + name + " AS INT", " DEFAULT x TO 1", " // c", " DEFAULT x TO 2", " RETURN", "");
            var document = XsIdeDocument.Parse(text, new IdeParseOptions
            {
                Dialect = "VO",
                VsValues = new[] { "dialect:VO" },
                SourcePath = SeamFixtures.DocumentPath,
            });
            var rules = UdcDocumentRules.Of(document.Current);
            rules.EnsureBuilt();
            var first = new TreeTokenSource(document.Current.Tokens, text, 1, rules);
            Assert.True(first.HasUdcRules);
            ColorCore.LexerRegionSetOf(first, false, false);

            // the next version: a character typed in the LOCAL statement (line 1)
            var updated = document.Update(new[] { new IdeTextChange(text.IndexOf(name, StringComparison.Ordinal) + name.Length, 0, "y") });
            var newText = document.Text;
            var nextRules = UdcDocumentRules.Of(updated);
            Assert.True(nextRules.IsBuilt);
            var next = new TreeTokenSource(updated.Tokens, newText, 2, nextRules);
            Assert.True(next.HasUdcRules);
            int runs = UdcDocumentRules.MatchRuns;
            ColorCore.LexerRegionSetOf(next, false, false);
            for (int line = 0; line < next.LineCount; line++)
                ColorCore.FlagsOf(next, line);

            Assert.Equal(runs + 1, UdcDocumentRules.MatchRuns);
            Assert.Equal(new[] { "DEFAULT", "TO" }, UdcWords(newText, next.TokensOnLine(2, false)));
            Assert.Equal(new[] { "DEFAULT", "TO" }, UdcWords(newText, next.TokensOnLine(4, false)));
        }

        [Fact]
        public void PreWrappedView_NotWrappedTwice()
        {
            // the constructor wraps only a plain view; a view WithUdcRules is taken as it is
            string text = Join("FUNCTION F() AS VOID", " LOCAL x AS INT", " DEFAULT x TO 1", " RETURN", "");
            var (view, rules) = Parse(text);
            rules.EnsureBuilt();
            var wrapped = view.WithUdcRules(rules);
            var source = new TreeTokenSource(wrapped, text, 1, rules, new TokenSeamCounters());
            Assert.Same(wrapped, source.View);
            var plain = new TreeTokenSource(view, text, 1, rules);
            Assert.NotSame(view, plain.View);
            Assert.True(plain.View.HasUdcRules);
        }
    }
}
