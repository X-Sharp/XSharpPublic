//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Threading;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The test classes that set the static UdcDocumentRules.FaultForTests run alone: one class resetting
    /// the hook must not clear it while a fault test of another class runs.
    /// </summary>
    [CollectionDefinition(nameof(UdcFaultHookCollection), DisableParallelization = true)]
    public class UdcFaultHookCollection { }

    /// <summary>
    /// The preprocessor's match mode, XsUdcMatcher.Match and the facade UdcDocumentRules. A statement
    /// is matched against the document's rule set at the ordinal of its first line, with the VSParser build's marking semantics.
    /// The literal expectations were taken from the VSParser build (the whole-file lex of the same text, 2026-11-07): marks, original
    /// kinds, rule locations and UDC types.
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class UdcMatcherTests : IDisposable
    {
        private const string FooRule = "#command FOO <x> TO <y> => <y> := <x>";

        private readonly string _dir = Path.Combine(Path.GetTempPath(), "xs-udc-matcher-" + Guid.NewGuid().ToString("N"));

        public UdcMatcherTests()
        {
            Directory.CreateDirectory(_dir);
        }

        public void Dispose()
        {
            UdcDocumentRules.FaultForTests = null;
            try
            {
                Directory.Delete(_dir, recursive: true);
            }
            catch (IOException)
            {
                // a file still open on a slow machine: the temp folder is cleaned up later
            }
        }

        private string PathOf(string name) => Path.Combine(_dir, name);

        private static string Lines(params string[] lines) => string.Concat(lines.Select(l => l + "\r\n"));

        private static IdeParseResult Parse(string text, string dialect, string path)
            => XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = dialect, SourcePath = path, Blocks = true }).Current;

        /// <summary>
        /// The rules of a document whose rule set is not built: an Ide parse builds the rule set itself, so these
        /// come from a parse that takes cached rule sets only. The document's file layer must not be cached (a path of its own).
        /// </summary>
        private static UdcDocumentRules PendingRules(string text, string dialect, string path)
        {
            var options = XsIdeDocument.MapOptions(new IdeParseOptions { Dialect = dialect, SourcePath = path, Blocks = true });
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), options, XsParseMode.Ide, path, skipBodies: false, XsUdcRulesMode.CachedOnly);
            Assert.True(tree.UdcRulesPending);
            return UdcDocumentRules.Of(new IdeTokenView(tree));
        }

        /// <summary>The built rules of a document <paramref name="text"/> at <paramref name="path"/>.</summary>
        private static UdcDocumentRules Rules(string text, string path, string dialect = "Core")
        {
            var rules = UdcDocumentRules.Of(Parse(text, dialect, path));
            Assert.NotNull(rules);
            rules.EnsureBuilt();
            Assert.True(rules.IsBuilt);
            return rules;
        }

        /// <summary>The matches of the 0 based <paramref name="line"/> of <paramref name="text"/>, matched alone.</summary>
        private static IReadOnlyList<UdcMatch> M(UdcDocumentRules rules, string text, int line)
        {
            var source = SourceText.From(text);
            var span = source.Lines[line];
            return rules.Match(source.ToString(span.Span), span.Start, line);
        }

        private IReadOnlyList<UdcMatch> M(string text, int line, string dialect = "Core")
            => M(Rules(text, PathOf("doc.prg"), dialect), text, line);

        /// <summary>
        /// A document parsed with the native lexer builds and matches its rules on the native producer's tokens; every line's
        /// marks (span, original kind, rule line, column, text and type) equal those of the same document with the switch off. Each
        /// document has a path of its own, so neither reads the other's rule set or match cache.
        /// </summary>
        [Fact]
        public void Match_NativeLexerDocument_SameAsSwitchOff()
        {
            var text = Lines(FooRule, "#xtranslate TWICE(<v>) => (<v> * 2)", "FOO TWICE(1) TO a", "x := TWICE(2) ; FOO 3 TO b", "SET DELETED ON");
            UdcDocumentRules RulesOf(string name, bool native)
            {
                var options = new IdeParseOptions { Dialect = "VO", SourcePath = PathOf(name), Blocks = true, NativeLexer = native };
                var rules = UdcDocumentRules.Of(XsIdeDocument.Parse(text, options).Current);
                rules.EnsureBuilt();
                return rules;
            }
            var antlr = RulesOf("antlr.prg", native: false);
            var native = RulesOf("native.prg", native: true);
            int marks = 0;
            for (int line = 0; line < SourceText.From(text).Lines.Count; line++)
            {
                string Describe(UdcMatch m) => m.Start + "+" + m.Length + " " + m.OriginalKind + " " + m.Rule.Line + ":" + m.Rule.Column + " " + m.Rule.Text + " " + m.Rule.UdcType;
                var expected = M(antlr, text, line).Select(Describe).ToList();
                Assert.Equal(expected, M(native, text, line).Select(Describe).ToList());
                marks += expected.Count;
            }
            Assert.True(marks >= 4, "marks " + marks);
        }

        private static int LineStart(string text, int line) => SourceText.From(text).Lines[line].Start;

        private static void AssertRule(UdcRuleLocation rule, string fileName, int line, int column, string text, int udcType)
        {
            Assert.Equal(fileName, rule.FileName);
            Assert.Equal(line, rule.Line);
            Assert.Equal(column, rule.Column);
            Assert.Equal(text, rule.Text);
            Assert.Equal(udcType, rule.UdcType);
        }

        [Fact]
        public void Match_OwnCommand_SpansKindsLocation()
        {
            var text = Lines(FooRule, "FOO 1 TO a");

            var matches = M(text, 1);

            int start = LineStart(text, 1);
            Assert.Equal(2, matches.Count);
            Assert.Equal((start, 3, XSharpLexer.ID), (matches[0].Start, matches[0].Length, matches[0].OriginalKind));
            Assert.Equal((start + 6, 2, XSharpLexer.TO), (matches[1].Start, matches[1].Length, matches[1].OriginalKind));
            AssertRule(matches[0].Rule, PathOf("doc.prg"), 1, 9, "FOO", 2);
            Assert.Same(matches[0].Rule, matches[1].Rule);
        }

        [Fact]
        public void Match_StateByOrdinal_AboveAndBelowDirectives()
        {
            var text = Lines(
                "FOO 1 TO a",                       // 0: above the rule
                FooRule,                            // 1: ordinal 1
                "FOO 1 TO a",                       // 2
                "#define SQR(x) ((x)*(x))",         // 3: ordinal 2
                "? SQR(2)",                         // 4
                "#define MYKW ON",                  // 5: ordinal 3
                "#command BAR <x:ON> => ? 1",       // 6: ordinal 4
                "BAR MYKW",                         // 7: MYKW is ON here
                "#undef MYKW",                      // 8: ordinal 5
                "BAR MYKW");                        // 9: MYKW is MYKW here
            var rules = Rules(text, PathOf("doc.prg"));

            Assert.Equal(5, rules.DirectiveCount);
            Assert.Equal(0, rules.OrdinalAt(0));
            Assert.Equal(1, rules.OrdinalAt(2));
            Assert.Equal(5, rules.OrdinalAt(9));
            Assert.Empty(M(rules, text, 0));
            Assert.Equal(new[] { "FOO", "TO" }, M(rules, text, 2).Select(m => text.Substring(m.Start, m.Length)));
            var sqr = Assert.Single(M(rules, text, 4));
            Assert.Equal(LineStart(text, 4) + 2, sqr.Start);
            AssertRule(sqr.Rule, PathOf("doc.prg"), 4, 8, "SQR", 1);
            // the define is substituted before the rule match: ON (a copy) is matched, only BAR is a token of the statement
            var bar = Assert.Single(M(rules, text, 7));
            Assert.Equal(LineStart(text, 7), bar.Start);
            AssertRule(bar.Rule, PathOf("doc.prg"), 7, 9, "BAR", 2);
            Assert.Empty(M(rules, text, 9));
        }

        [Fact]
        public void Match_StandardHeader_VoDefault()
        {
            var text = Lines("FUNCTION F(x)", "DEFAULT x TO 1", "RETURN x");

            var matches = M(text, 1, "VO");

            int start = LineStart(text, 1);
            Assert.Equal(2, matches.Count);
            Assert.Equal((start, 7, XSharpLexer.ID), (matches[0].Start, matches[0].Length, matches[0].OriginalKind));
            Assert.Equal((start + 10, 2, XSharpLexer.TO), (matches[1].Start, matches[1].Length, matches[1].OriginalKind));
            var rule = matches[0].Rule;
            Assert.EndsWith("XSharpDefs.xh", rule.FileName, StringComparison.OrdinalIgnoreCase);
            Assert.Equal("DEFAULT", rule.Text);
            Assert.Equal(4, rule.UdcType);      // #xcommand DEFAULT <v1> TO <x1> ...
            Assert.True(rule.Line > 0);
            Assert.Same(rule, matches[1].Rule);
        }

        [Fact]
        public void Match_Translate_AnywhereInLine()
        {
            var text = Lines("#xtranslate NOW() => DateTime.Now", "x := NOW()");

            var now = Assert.Single(M(text, 1));

            Assert.Equal((LineStart(text, 1) + 5, 3, XSharpLexer.ID), (now.Start, now.Length, now.OriginalKind));
            AssertRule(now.Rule, PathOf("doc.prg"), 1, 12, "NOW", 5);
        }

        [Fact]
        public void Match_DefineSubstitutedFirst_ExpansionNotReported()
        {
            var text = Lines(FooRule, "#define MYFOO FOO", "MYFOO 1 TO a");

            var to = Assert.Single(M(text, 2));

            Assert.Equal((LineStart(text, 2) + 8, 2, XSharpLexer.TO), (to.Start, to.Length, to.OriginalKind));
            AssertRule(to.Rule, PathOf("doc.prg"), 1, 9, "FOO", 2);
        }

        /// <summary>
        /// A token that a later round matches again: the VSParser build copies the pass-through tokens of a result (PPRule.Replace at
        /// top level), so the second rule marks the copy and the source token keeps the first rule and its own kind (oracle: ON with
        /// rule A, original kind ON). The "last rule wins" reading does not hold for the source tokens.
        /// </summary>
        [Fact]
        public void Match_TokenRematched_AsVsParser()
        {
            var text = Lines("#xcommand A <x:ON> => B <x>", "#xcommand B ON => ? 1", "A ON");

            var matches = M(text, 2);

            int start = LineStart(text, 2);
            Assert.Equal(2, matches.Count);
            Assert.Equal((start, 1, XSharpLexer.ID), (matches[0].Start, matches[0].Length, matches[0].OriginalKind));
            Assert.Equal((start + 2, 2, XSharpLexer.ON), (matches[1].Start, matches[1].Length, matches[1].OriginalKind));
            AssertRule(matches[0].Rule, PathOf("doc.prg"), 1, 10, "A", 4);
            Assert.Same(matches[0].Rule, matches[1].Rule);
        }

        /// <summary>
        /// A source token that a command matches only in a later pass (the translate's result needs the define of the next pass): the
        /// match mode keeps the token objects between the passes as the VSParser build does, so FOO is reported (oracle: FOO and ZZ).
        /// </summary>
        [Fact]
        public void Match_LaterPass_SourceTokenKept()
        {
            var text = Lines("#define QQ YY", "#xtranslate ZZ => QQ", "#command FOO YY => ? 1", "FOO ZZ");

            var matches = M(text, 3);

            int start = LineStart(text, 3);
            Assert.Equal(2, matches.Count);
            Assert.Equal((start, 3, XSharpLexer.ID), (matches[0].Start, matches[0].Length, matches[0].OriginalKind));
            AssertRule(matches[0].Rule, PathOf("doc.prg"), 3, 9, "FOO", 2);
            Assert.Equal((start + 4, 2, XSharpLexer.ID), (matches[1].Start, matches[1].Length, matches[1].OriginalKind));
            AssertRule(matches[1].Rule, PathOf("doc.prg"), 2, 12, "ZZ", 5);
        }

        [Fact]
        public void Match_OperatorNotReported()
        {
            var text = Lines("#command ? <x> => QOut(<x>)", "? 1");

            Assert.Empty(M(text, 1));
        }

        /// <summary>A result that is a directive, the header's TEXT TO (#text) and a rule cycle.</summary>
        [Fact]
        public void Match_DirectiveResultAndRecursion_StateUnchangedMarkKept()
        {
            var text = Lines(
                "#command BOOM <x> => #error <x>",  // 0
                "BOOM 1",                           // 1
                "#xcommand AA <x> => BB <x>",       // 2
                "#xcommand BB <x> => AA <x>",       // 3
                "AA 1",                             // 4
                "TEXT TO x",                        // 5
                "ENDTEXT");                         // 6
            var rules = Rules(text, PathOf("doc.prg"));
            var set = rules.RuleSet;
            var commands = set.Commands.Rules.ToList();
            var translates = set.Translates.Rules.ToList();
            var defines = set.DefinesAt(set.DirectiveCount).ToList();
            var headerCommands = set.Header!.Commands.Rules.ToList();

            var boom = Assert.Single(M(rules, text, 1));
            var aa = Assert.Single(M(rules, text, 4));
            var textTo = M(rules, text, 5);
            var endText = Assert.Single(M(rules, text, 6));

            Assert.Equal(LineStart(text, 1), boom.Start);
            AssertRule(boom.Rule, PathOf("doc.prg"), 1, 9, "BOOM", 2);
            Assert.Equal(LineStart(text, 4), aa.Start);
            AssertRule(aa.Rule, PathOf("doc.prg"), 3, 10, "AA", 4);
            Assert.Equal(new[] { "TEXT", "TO" }, textTo.Select(m => text.Substring(m.Start, m.Length)));
            Assert.Equal(new[] { XSharpLexer.ID, XSharpLexer.TO }, textTo.Select(m => m.OriginalKind));
            Assert.All(textTo, m =>
            {
                Assert.EndsWith("XSharpDefs.xh", m.Rule.FileName, StringComparison.OrdinalIgnoreCase);
                Assert.Equal("TEXT", m.Rule.Text);
                Assert.Equal(4, m.Rule.UdcType);
            });
            Assert.Equal(LineStart(text, 6), endText.Start);
            Assert.Equal("ENDTEXT", endText.Rule.Text);
            // the shared rule set is unchanged: no rule, no define added
            Assert.Equal(commands, set.Commands.Rules.ToList());
            Assert.Equal(translates, set.Translates.Rules.ToList());
            Assert.Equal(defines, set.DefinesAt(set.DirectiveCount).ToList());
            Assert.Equal(headerCommands, set.Header.Commands.Rules.ToList());
            // and a statement after them still matches as before
            Assert.Single(M(rules, text, 1));
        }

        [Fact]
        public void Match_Abbreviation_FourLetters()
        {
            var text = Lines("#command SETTINGS <x> => ? <x>", "SETT 1");

            var sett = Assert.Single(M(text, 1));

            Assert.Equal((LineStart(text, 1), 4, XSharpLexer.ID), (sett.Start, sett.Length, sett.OriginalKind));
            AssertRule(sett.Rule, PathOf("doc.prg"), 1, 9, "SETTINGS", 2);
        }

        [Fact]
        public void Match_DirectiveStatement_Empty()
        {
            var text = Lines(FooRule, "#define FOO2 1", "FOO 1 TO a");
            var rules = Rules(text, PathOf("doc.prg"));

            Assert.Empty(M(rules, text, 0));
            Assert.Empty(M(rules, text, 1));
            Assert.Equal(2, M(rules, text, 2).Count);
        }

        /// <summary>
        /// The rules of the next version (a new UdcDocumentRules on the same cached rule set) answer an unchanged
        /// statement from the match cache, at its new position; only a changed statement runs the matcher.
        /// </summary>
        [Fact]
        public void Match_NextVersion_UnchangedStatementFromCache()
        {
            var path = PathOf("versions.prg");
            // The statements sit in a function, so the edited LOCAL line is a valid statement the parser never asks the oracle
            // about (outside an entity it is a skipped line, which the parser's re-read asks about through the same match cache)
            var text = Lines(FooRule, "FUNCTION F() AS VOID", "FOO 1 TO a", "LOCAL n := 1", "FOO 2 TO b");
            var document = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "Core", SourcePath = path, Blocks = true });
            var rules = UdcDocumentRules.Of(document.Current);
            rules.EnsureBuilt();
            var before = M(rules, text, 4);
            Assert.Equal(2, before.Count);

            // a character typed in the statement of line 3
            var updated = document.Update(new[] { new IdeTextChange(LineStart(text, 3), 0, " ") });
            var newText = document.Text;
            var next = UdcDocumentRules.Of(updated);
            Assert.True(next.IsBuilt);
            int runs = UdcDocumentRules.MatchRuns;
            var after = M(next, newText, 4);

            Assert.Equal(runs, UdcDocumentRules.MatchRuns);
            Assert.Equal(before.Select(m => (m.Start + 1, m.Length, m.OriginalKind)), after.Select(m => (m.Start, m.Length, m.OriginalKind)));
            AssertRule(after[0].Rule, path, 1, 9, "FOO", 2);
            Assert.Empty(M(next, newText, 3));
            Assert.Equal(runs + 1, UdcDocumentRules.MatchRuns);
        }

        /// <summary>
        /// A statement answered from the match cache gets the rule location of the version that asks: lines inserted
        /// above the document's own rule move its location, not its match.
        /// </summary>
        [Fact]
        public void Match_NextVersion_RuleMoved_LocationOfNewVersion()
        {
            var path = PathOf("moved.prg");
            var text = Lines(FooRule, "FOO 1 TO a");
            var document = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "Core", SourcePath = path, Blocks = true });
            var rules = UdcDocumentRules.Of(document.Current);
            rules.EnsureBuilt();
            AssertRule(M(rules, text, 1)[0].Rule, path, 1, 9, "FOO", 2);

            var updated = document.Update(new[] { new IdeTextChange(0, 0, "\r\n\r\n") });
            var newText = document.Text;
            var next = UdcDocumentRules.Of(updated);
            Assert.True(next.IsBuilt);
            int runs = UdcDocumentRules.MatchRuns;
            var after = M(next, newText, 3);

            Assert.Equal(runs, UdcDocumentRules.MatchRuns);
            Assert.Equal(new[] { "FOO", "TO" }, after.Select(m => newText.Substring(m.Start, m.Length)));
            AssertRule(after[0].Rule, path, 3, 9, "FOO", 2);
        }

        [Fact]
        public void Match_NotBuilt_Throws()
        {
            // a directive no other test has, so the rule set is not cached
            var text = Lines("#define UNIQUE_" + Guid.NewGuid().ToString("N") + " 1", FooRule, "FOO 1 TO a");
            var rules = PendingRules(text, "Core", PathOf("notbuilt.prg"));
            Assert.NotNull(rules);
            Assert.False(rules.IsBuilt);

            Assert.Throws<InvalidOperationException>(() => M(rules, text, 2));

            var info = rules.EnsureBuilt();
            Assert.True(info.Built);
            Assert.True(info.Milliseconds >= 0);
            Assert.True(rules.IsBuilt);
            Assert.False(rules.EnsureBuilt().Built);
            Assert.Equal(2, M(rules, text, 2).Count);
        }

        [Fact]
        public void Of_TokenView_SameAsResult()
        {
            var text = Lines(FooRule, "FOO 1 TO a", "#define SQR(x) ((x)*(x))", "? SQR(2)");
            var result = Parse(text, "Core", PathOf("doc.prg"));
            var fromResult = UdcDocumentRules.Of(result);
            var fromView = UdcDocumentRules.Of(result.Tokens);
            fromResult.EnsureBuilt();
            fromView.EnsureBuilt();

            Assert.Equal(2, fromView.DirectiveCount);
            Assert.Equal(fromResult.DirectiveCount, fromView.DirectiveCount);
            Assert.Equal(M(fromResult, text, 1), M(fromView, text, 1));
            Assert.Equal(M(fromResult, text, 3), M(fromView, text, 3));
            Assert.Equal(2, M(fromView, text, 1).Count);
        }

        [Fact]
        public void Of_NoTree_Null()
        {
            Assert.Null(UdcDocumentRules.Of((IdeTokenView)null!));
        }

        [Fact]
        public void FaultForTests_BuildAndMatchThrow_OnlyForItsPath()
        {
            var text = Lines(FooRule, "FOO 1 TO a");
            var path = PathOf("fault.prg");
            var rules = PendingRules(text, "Core", path);
            var other = Rules(text, PathOf("other.prg"));
            try
            {
                UdcDocumentRules.FaultForTests = (operation, p) => operation == "build" && p == path ? new InvalidDataException("build") : null;
                Assert.Throws<InvalidDataException>(() => rules.EnsureBuilt());
                Assert.False(rules.IsBuilt);
                Assert.Equal(2, M(other, text, 1).Count);

                UdcDocumentRules.FaultForTests = (operation, p) => operation == "match" && p == path ? new InvalidDataException("match") : null;
                // the failed build is remembered by its instance: the next version's rules build
                rules = UdcDocumentRules.Of(Parse(text, "Core", path));
                rules.EnsureBuilt();
                Assert.Throws<InvalidDataException>(() => M(rules, text, 1));
                Assert.Equal(2, M(other, text, 1).Count);
            }
            finally
            {
                UdcDocumentRules.FaultForTests = null;
            }
            Assert.Equal(2, M(rules, text, 1).Count);
        }

        [Fact]
        public void EnsureBuilt_BuildThrew_RethrownWithoutBuildingAgain()
        {
            // A build that throws is remembered by the instance; a later call rethrows it without
            // building again (the one-line lex of a version runs on the UI thread, once per line); the next version builds again
            var text = Lines(FooRule, "FOO 1 TO a");
            var path = PathOf("latch.prg");
            var rules = PendingRules(text, "Core", path);
            int builds = 0;
            try
            {
                UdcDocumentRules.FaultForTests = (operation, p) =>
                {
                    if (operation == "build" && p == path)
                    {
                        builds++;
                        return new InvalidDataException("build");
                    }
                    return null;
                };
                var first = Assert.Throws<InvalidDataException>(() => rules.EnsureBuilt());
                var second = Assert.Throws<InvalidDataException>(() => rules.EnsureBuilt());
                Assert.Same(first, second);
                Assert.Equal(1, builds);
                Assert.False(rules.IsBuilt);

                // without the fault the instance still does not build
                UdcDocumentRules.FaultForTests = null;
                Assert.Same(first, Assert.Throws<InvalidDataException>(() => rules.EnsureBuilt()));
                Assert.False(rules.IsBuilt);
            }
            finally
            {
                UdcDocumentRules.FaultForTests = null;
            }
            Assert.Equal(2, M(Rules(text, path), text, 1).Count);
        }

        [Fact]
        public void EnsureBuilt_PreprocessorDirectiveCountDiffers_Throws()
        {
            // In Core '&&' is no comment, so for the lexer "; && x" does not continue the line,
            // while the directive list takes the next line into the first directive; the synthetic source then holds the second
            // directive twice and the preprocessor counts 3 directives against a list of 2. The build throws (the word-list
            // fallback counts and logs it) instead of applying rules and defines at shifted ordinals.
            var text = Lines("#define UC_A 1 ; && x", "#define UC_B 2", FooRule, "FOO 1 TO a");
            var rules = UdcDocumentRules.Of(Parse(text, "Core", PathOf("count.prg")));
            Assert.Equal(3, rules.DirectiveCount);
            var e = Assert.Throws<InvalidOperationException>(() => rules.EnsureBuilt());
            Assert.Contains("directive", e.Message);
            Assert.False(rules.IsBuilt);

            // the same lines in VO, where '&&' is a comment: both sides agree
            Assert.Equal(2, M(Rules(text, PathOf("count-vo.prg"), "VO"), text, 3).Count);
        }

        [Fact]
        public void EnsureBuilt_DirectiveEndsInOpenBlockComment_SameOrdinalsAsDocument()
        {
            // Found by the guard in the colorseam region chain (typing "/*" into a directive line): a block
            // comment opened in a directive line closes on a later line that is no directive; the synthetic source of the file
            // layer holds only the directives, where the comment would run over the next directives. Closed there, the rules
            // and the conditional state are those of the document.
            var text = Lines("#define UC_A 1 /* open", " still the comment */", FooRule, "FOO 1 TO a");
            Assert.Equal(2, M(Rules(text, PathOf("open-comment.prg")), text, 3).Count);

            var excluded = Lines("#ifdef UC_NOT_DEFINED /* open", " */", FooRule, "#endif", "FOO 1 TO a");
            Assert.Empty(M(Rules(excluded, PathOf("open-comment-ifdef.prg")), excluded, 4));
        }

        [Fact]
        public void EnsureBuilt_IncludeEndsInBlanks_NextDirectiveCounted()
        {
            // Found by the guard on the repo corpus: an include file whose last line holds only blanks (no line
            // break behind them) is read together with the next line of the document, so the rules-only run did not count that
            // directive as one of the document's (it looked at the line's first token, a blank of the include)
            File.WriteAllText(PathOf("blanks.xh"), "#translate UC_INC( <x> ) => <x>\r\n ");
            var text = Lines("#include \"blanks.xh\"", "#define UC_AFTER", FooRule, "FOO 1 TO a");
            var rules = Rules(text, PathOf("include-blanks.prg"));
            Assert.Equal(3, rules.DirectiveCount);
            Assert.Equal(2, M(rules, text, 3).Count);
        }

        /// <summary>The statements of the IDE fixtures, concatenated, matched by 8 threads at once: the same matches as one thread.</summary>
        [Fact]
        public void Match_Parallel_SameResults()
        {
            // the broken-directives fixture would make today's preprocessor (the rule build) throw for the whole concatenation
            var text = string.Concat(Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(f => f, StringComparer.OrdinalIgnoreCase)
                .Where(f => !IdeGoldenTests.IsBrokenDirectivesFixture(f))
                .Select(f => File.ReadAllText(f) + "\r\n"));
            var rules = Rules(text, Path.Combine(IdeGoldenTests.FixtureDir, "concat.prg"), "VO");
            var source = SourceText.From(text);
            var lines = Enumerable.Range(0, source.Lines.Count).Where(l => source.Lines[l].Span.Length > 0).ToList();
            List<UdcMatch>[] Run()
            {
                var result = new List<UdcMatch>[lines.Count];
                for (int i = 0; i < lines.Count; i++)
                {
                    var span = source.Lines[lines[i]];
                    result[i] = rules.Match(source.ToString(span.Span), span.Start, lines[i]).ToList();
                }
                return result;
            }

            var expected = Run();
            var actual = new List<UdcMatch>[8][];
            var threads = Enumerable.Range(0, 8).Select(t => new Thread(() => actual[t] = Run())).ToList();
            threads.ForEach(t => t.Start());
            threads.ForEach(t => t.Join());

            Assert.True(expected.Sum(m => m.Count) > 20, "the fixtures have UDC statements");
            for (int t = 0; t < 8; t++)
            {
                for (int i = 0; i < lines.Count; i++)
                {
                    Assert.True(expected[i].SequenceEqual(actual[t][i]), "thread " + t + ", line " + lines[i]);
                }
            }
        }
    }
}
