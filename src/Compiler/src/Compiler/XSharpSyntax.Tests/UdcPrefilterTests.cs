//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The matcher view runs the UDC matcher only for a statement a rule of the document's set can match
    /// (XsUdcRuleSet.MayMatch in XsUdcMatchCache.Match). Each case compares the marks with today's (the prefilter off,
    /// XsUdcMatchCache.PrefilterOffForTests) and counts the matcher runs (UdcDocumentRules.MatchRuns, process wide: the
    /// non-parallel collection).
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class UdcPrefilterTests : IDisposable
    {
        private readonly string _dir = Path.Combine(Path.GetTempPath(), "xs-udc-prefilter-" + Guid.NewGuid().ToString("N"));

        public UdcPrefilterTests()
        {
            Directory.CreateDirectory(_dir);
        }

        public void Dispose()
        {
            XsUdcMatchCache.PrefilterOffForTests = false;
            XsUdcMatchCache.VerifySkipsForTests = false;
            try
            {
                Directory.Delete(_dir, recursive: true);
            }
            catch (IOException)
            {
                // a file still open on a slow machine: the temp folder is cleaned up later
            }
        }

        private static string Lines(params string[] lines) => string.Concat(lines.Select(l => l + "\r\n"));

        private static readonly string[] NoStdDefs = { "dialect:VO", "nostddefs+" };

        /// <summary>The pieces of every line of the matcher view, as text, kind, original kind, UDC flag and rule.</summary>
        private sealed class Run
        {
            internal List<string> Pieces = new List<string>();
            internal List<string> Marks = new List<string>();
            internal int MatchRuns;
            internal int Skips;
            internal UdcDocumentRules Rules = null!;
        }

        /// <summary>
        /// A fresh parse of <paramref name="text"/> (its own options object, so no match cache entry of an earlier parse is hit) and
        /// its matcher view over every line, with the prefilter on or off. The runs and skips count the parse too: its oracle asks
        /// the statements whose first word is a command key through the same match cache, so the view hits the cache for them.
        /// </summary>
        private Run Matched(string text, string[] values, bool prefilter, string name = "doc.prg")
        {
            var path = Path.Combine(_dir, name);
            XsUdcMatchCache.PrefilterOffForTests = !prefilter;
            try
            {
                int runs = UdcDocumentRules.MatchRuns;
                int oracleRuns;
                int skips = UdcDocumentRules.MatchSkips;
                var result = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "VO", VsValues = values, SourcePath = path }).Current;
                Assert.Null(result.File.Crash);
                oracleRuns = (result.Tokens.Tree.UdcOracle as XsUdcOracle)?.MatcherRuns ?? 0;
                var rules = UdcDocumentRules.Of(result);
                rules.EnsureBuilt();
                var view = result.Tokens.WithUdcRules(rules, e => throw new InvalidOperationException("no fallback expected", e));
                var run = new Run { Rules = rules };
                for (int line = 0; line < view.LineCount; line++)
                {
                    foreach (var p in view.PiecesOnLine(line, false))
                    {
                        var piece = line + ":" + text.Substring(p.Start, p.Length) + "|" + p.Kind + "|" + p.OriginalKind + "|" + p.Role + "|" + p.IsUdcKeyword;
                        run.Pieces.Add(piece);
                        if (p.IsUdcKeyword)
                        {
                            run.Marks.Add(text.Substring(p.Start, p.Length) + "@" + line + " " + view.UdcRuleAt(p.Start));
                        }
                    }
                }
                // the view's runs (UdcDocumentRules.Match) and the parse oracle's (XsUdcOracle.MatcherRuns)
                run.MatchRuns = UdcDocumentRules.MatchRuns - runs + oracleRuns;
                run.Skips = UdcDocumentRules.MatchSkips - skips;
                return run;
            }
            finally
            {
                XsUdcMatchCache.PrefilterOffForTests = false;
            }
        }

        /// <summary>The prefilter on and off: the same pieces; returns the run with the prefilter on.</summary>
        private Run AsToday(string text, string[] values)
        {
            var on = Matched(text, values, prefilter: true, "on.prg");
            var off = Matched(text, values, prefilter: false, "on.prg");
            Assert.Equal(off.Pieces, on.Pieces);
            Assert.Equal(off.Marks, on.Marks);
            Assert.Equal(0, off.Skips);
            return on;
        }

        [Fact]
        public void EmptyRuleSet_NoMatcherRun_SamePieces()
        {
            var text = Lines(
                "FUNCTION Start() AS VOID",
                "    LOCAL a := 1 AS INT",
                "    a := a + 2 // FROB in a comment",
                "    ? a, \"DEFAULT x TO 1\"",
                "    RETURN");
            var on = AsToday(text, NoStdDefs);
            var set = on.Rules.RuleSet!;
            Assert.Equal(0, set.Commands.Count);
            Assert.Equal(0, set.Translates.Count);
            Assert.Equal(0, on.MatchRuns);
            Assert.True(on.Skips >= 5, "skips " + on.Skips);
            Assert.Empty(on.Marks);
            // today the matcher ran for every statement
            Assert.True(Matched(text, NoStdDefs, prefilter: false, "off.prg").MatchRuns >= 5);
        }

        [Fact]
        public void CommandKeyFirstWord_Runs_MarksAsToday()
        {
            var text = Lines(
                "#command FROBNICATE <x> WITH <y> => QOut(<x>, <y>)",
                "FUNCTION Start() AS VOID",
                "    FROBNICATE 1 WITH 2",
                "    RETURN");
            var on = AsToday(text, NoStdDefs);
            Assert.Equal(new[] { "FROBNICATE@2", "WITH@2" }, on.Marks.Select(m => m.Substring(0, m.IndexOf(' '))));
            Assert.Equal(1, on.MatchRuns);
            Assert.True(on.Skips >= 2, "skips " + on.Skips);
        }

        [Fact]
        public void TranslateKeyNotFirstWord_Runs_MarksAsToday()
        {
            var text = Lines(
                "#xtranslate MYTR(<x>) => (<x>)",
                "FUNCTION Start() AS VOID",
                "    LOCAL a AS INT",
                "    a := 1 + MYTR(2)",
                "    RETURN");
            var on = AsToday(text, NoStdDefs);
            Assert.Equal(new[] { "MYTR@3" }, on.Marks.Select(m => m.Substring(0, m.IndexOf(' '))));
            Assert.Equal(1, on.MatchRuns);
        }

        [Fact]
        public void TextRule_Runs_MarksAsToday()
        {
            var text = Lines(
                "#xcommand MYTEXT INTO <v> => #text := <v>",
                "FUNCTION Start() AS STRING",
                "    LOCAL c AS STRING",
                "    MYTEXT INTO c",
                "    some text FROBNICATE",
                "    ENDTEXT",
                "    RETURN c");
            var on = AsToday(text, NoStdDefs);
            Assert.Contains(on.Marks, m => m.StartsWith("MYTEXT@3", StringComparison.Ordinal));
            Assert.True(on.MatchRuns >= 1);
            Assert.True(on.Rules.RuleSet!.IsTextWord("MYTEXT"));
        }

        [Fact]
        public void AbbreviatedAndCaseVariantFirstWord_Runs_MarksAsToday()
        {
            var text = Lines(
                "#command FROBNICATE <x> WITH <y> => QOut(<x>, <y>)",
                "FUNCTION Start() AS VOID",
                "    FROB 1 WITH 2",
                "    frobnicate 3 with 4",
                "    RETURN");
            var on = AsToday(text, NoStdDefs);
            Assert.Equal(new[] { "FROB@2", "WITH@2", "frobnicate@3", "with@3" }, on.Marks.Select(m => m.Substring(0, m.IndexOf(' '))));
            Assert.Equal(2, on.MatchRuns);
        }

        [Fact]
        public void ContinuedStatement_KeyOnContinuationLine_Runs_MarksAsToday()
        {
            var text = Lines(
                "#xtranslate MYTR(<x>) => (<x>)",
                "FUNCTION Start() AS VOID",
                "    LOCAL a AS INT",
                "    a := 1 + ;",
                "        MYTR(2)",
                "    RETURN");
            var on = AsToday(text, NoStdDefs);
            Assert.Equal(new[] { "MYTR@4" }, on.Marks.Select(m => m.Substring(0, m.IndexOf(' '))));
            Assert.Equal(1, on.MatchRuns);
        }

        [Fact]
        public void DefineThatGivesACommandKey_Runs_MarksAsToday()
        {
            // the define is substituted before the rule match: no word of the statement is a key, the define's value is
            var text = Lines(
                "#command FROBNICATE <x> WITH <y> => QOut(<x>, <y>)",
                "#define MYFROB FROBNICATE",
                "#define MYFROB2 MYFROB",
                "#define NOTHING 42",
                "FUNCTION Start() AS VOID",
                "    MYFROB2 1 WITH 2",
                "    ? NOTHING",
                "    RETURN");
            var on = AsToday(text, NoStdDefs);
            Assert.Equal(new[] { "WITH@5" }, on.Marks.Select(m => m.Substring(0, m.IndexOf(' '))));
            Assert.Equal(1, on.MatchRuns);
            var set = on.Rules.RuleSet!;
            Assert.True(set.MayMatch("MYFROB2 1 WITH 2"));
            Assert.True(set.MayMatch("MYFROB 1 WITH 2"));
            Assert.False(set.MayMatch("? NOTHING"));
        }

        [Fact]
        public void StatementWithoutKey_Skipped_InASetWithRules()
        {
            var text = Lines(
                "#command FROBNICATE <x> WITH <y> => QOut(<x>, <y>)",
                "FUNCTION Start() AS VOID",
                "    LOCAL a := 1 AS INT",
                "    a := a + 2",
                "    RETURN");
            var on = AsToday(text, NoStdDefs);
            Assert.Empty(on.Marks);
            Assert.Equal(0, on.MatchRuns);
        }

        /// <summary>The word scan of MayMatch: what makes a statement a candidate.</summary>
        [Fact]
        public void MayMatch_Words()
        {
            var text = Lines(
                "#command FROBNICATE <x> => QOut(<x>)",
                "#xcommand LONGWORD <x> => QOut(<x>)",
                "#xtranslate MYTR(<x>) => (<x>)",
                "FUNCTION Start() AS VOID",
                "    RETURN");
            var set = Matched(text, NoStdDefs, prefilter: true).Rules.RuleSet!;
            Assert.True(set.MayMatch("FROB 1"));
            Assert.True(set.MayMatch("frobx 1"));           // the key lookup passes a longer word with the four letters
            Assert.True(set.MayMatch("x := 1 // frob"));    // a comment counts (a superset)
            Assert.True(set.MayMatch("x := \"LONGWORD\""));  // a string too
            Assert.True(set.MayMatch("x := 12MYTR(1)"));    // a letter after a digit starts a word
            Assert.True(set.MayMatch("x := a.mytr"));
            Assert.False(set.MayMatch("x := LONGWORDX"));   // #xcommand: no abbreviation, a longer word is no key
            Assert.False(set.MayMatch("x := LONG"));
            Assert.False(set.MayMatch("x := aFROB"));       // not a word start
            Assert.False(set.MayMatch("x := FRO_B"));
            Assert.False(set.MayMatch(""));
        }

        /// <summary>A key that is not a word (an operator) is looked for in the text; then "__" (a macro's value) counts too.</summary>
        [Fact]
        public void MayMatch_OtherKeys()
        {
            var text = Lines(
                "#command ?? <x> => QQOut(<x>)",
                "FUNCTION Start() AS VOID",
                "    RETURN");
            var set = Matched(text, NoStdDefs, prefilter: true).Rules.RuleSet!;
            Assert.True(set.MayMatch("?? 1"));
            Assert.True(set.MayMatch("x := y ?? z"));
            Assert.True(set.MayMatch("x := __LINE__"));
            Assert.False(set.MayMatch("? 1"));
            Assert.False(set.MayMatch("x := y"));
        }

        /// <summary>The standard header of VO: the same pieces with the prefilter as without, and some statements skipped.</summary>
        [Fact]
        public void StandardHeader_SameAsToday_SomeSkipped()
        {
            var text = Lines(
                "FUNCTION Start(x) AS USUAL",
                "    LOCAL a := 1 AS INT",
                "    DEFAULT x TO 1",
                "    a := a + 2",
                "    ? a",
                "    RETURN x");
            var on = AsToday(text, new[] { "dialect:VO" });
            Assert.Contains(on.Marks, m => m.StartsWith("DEFAULT@2", StringComparison.Ordinal));
            Assert.True(on.Skips >= 1, "skips " + on.Skips);
        }

        /// <summary>The corpus check's mode: a skipped statement is matched anyway and a mark would count as a violation.</summary>
        [Fact]
        public void VerifySkips_NoViolation()
        {
            var text = Lines(
                "#command FROBNICATE <x> WITH <y> => QOut(<x>, <y>)",
                "FUNCTION Start() AS VOID",
                "    FROBNICATE 1 WITH 2",
                "    a := a + 2",
                "    RETURN");
            int violations = XsUdcMatchCache.SkipViolations;
            XsUdcMatchCache.VerifySkipsForTests = true;
            Run on;
            try
            {
                on = Matched(text, NoStdDefs, prefilter: true);
            }
            finally
            {
                XsUdcMatchCache.VerifySkipsForTests = false;
            }
            Assert.True(on.Skips >= 2);
            Assert.Equal(violations, XsUdcMatchCache.SkipViolations);
            Assert.Equal(2, on.Marks.Count);
        }
    }
}
