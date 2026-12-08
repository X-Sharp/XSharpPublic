//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The UDC sites of the new path (the rule match, the header and file rule builds, the open-comment
    /// check, the directive walk, the header cache's include names and stage 1 run) on the native producer's tokens give the same
    /// results as on <c>XSharpLexer</c>'s (<see cref="UdcParity"/>), and with <see cref="XsLexerKind.Native"/> none of them constructs
    /// an <c>XSharpLexer</c> of its own (<see cref="XsAntlrLexCounters"/>). In the collection that does not run in parallel, so the
    /// counter deltas are this class's own.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public class UdcNativeParityTests : IDisposable
    {
        private static readonly string[] s_dialects = { "Core", "VO", "Vulcan", "Harbour", "XPP", "FoxPro" };

        private static readonly XsAntlrLexSite[] s_udcSites =
        {
            XsAntlrLexSite.UdcMatch, XsAntlrLexSite.UdcHeaderRules, XsAntlrLexSite.UdcFileRules, XsAntlrLexSite.UdcCommentClose,
            XsAntlrLexSite.UdcDirectives, XsAntlrLexSite.HeaderIncludeNames,
        };

        /// <summary>UDC texts: own rules, continuation lines, translates, pseudo functions, comments in and after directives.</summary>
        public static IEnumerable<object[]> UdcTexts()
        {
            yield return new object[] { "command", "#command FOO <x> TO <y> => <y> := <x>\r\nFOO 1 TO a\r\nfoo 2 to b // lower\r\n" };
            yield return new object[] { "continued", "#xcommand SAY <x> ;\r\n   AT <y> => QOut(<x>, <y>)\r\nSAY \"a\" ;\r\n   AT 3\r\nx := 1 ; SAY 1 AT 2\r\n" };
            yield return new object[] { "translate", "#translate DOUBLE(<x>) => (<x> * 2)\r\n#xtranslate :Twice => :Double()\r\nx := DOUBLE(3) + o:Twice\r\n" };
            yield return new object[] { "define", "#define SQR(x) ((x)*(x))\r\n#define LIMIT 10\r\ny := SQR(LIMIT)\r\n#undef LIMIT\r\nz := LIMIT\r\n" };
            yield return new object[] { "comments", "#command BAR <x> => QOut(<x>) /* closed */\r\n#define A 1 /* open\r\n   still open */\r\n#command BAZ => QOut(A)\r\nBAR 1\r\nBAZ\r\n" };
            yield return new object[] { "strings", "#command PRN <x> => QOut(<x>)\r\nPRN 'single'\r\nPRN \"double\"\r\nPRN [bracket]\r\n" };
            yield return new object[] { "header", "SET DATE TO GERMAN\r\nSET DELETED ON\r\n? 1, 2\r\nUSE x\r\nCOUNT TO n FOR lActive\r\n" };
            yield return new object[] { "text", "#command SHOW TEXT => #text QOut\r\nSHOW TEXT\r\nline one\r\n#endtext\r\nx := 1\r\n" };
        }

        public static IEnumerable<object[]> UdcTextsInEveryDialect()
            => from t in UdcTexts() from d in s_dialects select new object[] { t[0], t[1], d };

        private static readonly string[] s_udcFixtures = { "udc_lines", "directives", "preprocessor" };

        public static IEnumerable<object[]> UdcFixtures() => s_udcFixtures.Select(f => new object[] { f });

        private readonly string _dir = Path.Combine(Path.GetTempPath(), "xs-udc-native-" + Guid.NewGuid().ToString("N"));

        public UdcNativeParityTests()
        {
            Directory.CreateDirectory(_dir);
        }

        public void Dispose()
        {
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

        private static XSharpParseOptions Options(string dialect, bool noStdDef = false) => LexParity.OptionsFor(dialect, null, noStdDef);

        private static string FixturePath(string name) => Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");

        private static string FixtureDialect(string path)
        {
            const string prefix = "// dialect: ";
            var first = File.ReadLines(path).FirstOrDefault() ?? "";
            return first.StartsWith(prefix, StringComparison.Ordinal) ? first.Substring(prefix.Length).Trim() : "Core";
        }

        private static int[] Counts() => s_udcSites.Select(XsAntlrLexCounters.Get).ToArray();

        /// <summary>The UDC site counters did not move since <paramref name="before"/> (<see cref="Counts"/>).</summary>
        private static void AssertNoUdcSiteCounted(int[] before, string label)
        {
            var after = Counts();
            for (int i = 0; i < s_udcSites.Length; i++)
            {
                Assert.True(before[i] == after[i], label + ": " + s_udcSites[i] + " " + before[i] + " -> " + after[i]);
            }
        }

        private static IReadOnlyList<XsUdcDirective> DirectivesOf(string text, XSharpParseOptions options, string path)
        {
            var source = SourceText.From(text);
            var tree = XsSyntaxTree.LexOnly(source, options, path, XsLexerKind.Antlr);
            return XsUdcDirectives.Of(source, tree.DirectiveStarts);
        }

        private void AssertFileParity(string text, XSharpParseOptions options, string path)
        {
            var result = UdcParity.CheckFile(text, options, path, new ConcurrentDictionary<string, UdcParity.HeaderPair>(), allStatements: true);
            Assert.True(result.Difference == null, result.Difference);
            Assert.True(result.Statements > 0, "no statement compared");
        }

        [Theory]
        [MemberData(nameof(UdcTextsInEveryDialect))]
        public void Match_Fixtures_SameAsAntlr(string name, string text, string dialect)
        {
            var options = Options(dialect);
            var path = PathOf(name + ".prg");
            AssertFileParity(text, options, path);
            // the native match runs no lexer of its own
            var directives = DirectivesOf(text, options, path);
            var set = XsUdcRuleSets.GetOrBuild(options, path, directives, out _, out _, XsLexerKind.Native);
            var source = SourceText.From(text);
            var before = Counts();
            int marked = 0;
            for (int line = 0; line < source.Lines.Count; line++)
            {
                // a statement runs through its ';' continuation lines
                int last = line;
                while (last + 1 < source.Lines.Count && source.ToString(source.Lines[last].Span).TrimEnd().EndsWith(";", StringComparison.Ordinal))
                {
                    last++;
                }
                int start = source.Lines[line].Start;
                int ordinal = directives.Count(d => d.Start < start);
                marked += XsUdcMatcher.Match(set, ordinal, source.ToString(TextSpan.FromBounds(start, source.Lines[last].End)), start, options, path, XsLexerKind.Native).Count;
                line = last;
            }
            AssertNoUdcSiteCounted(before, name);
            if (name == "command" || name == "continued" || name == "translate")
            {
                Assert.True(marked > 0, name + ": no mark");
            }
        }

        [Theory]
        [MemberData(nameof(UdcFixtures))]
        public void Match_IdeFixtures_SameAsAntlr(string name)
        {
            var path = FixturePath(name);
            var text = File.ReadAllText(path);
            foreach (var dialect in s_dialects.Prepend(FixtureDialect(path)).Distinct())
            {
                AssertFileParity(text, Options(dialect), path);
            }
        }

        [Fact]
        public void BuildHeader_EveryDialect_SameAsAntlr()
        {
            foreach (var dialect in s_dialects)
            {
                foreach (bool noStdDef in new[] { false, true })
                {
                    var options = Options(dialect, noStdDef);
                    var path = PathOf("header.prg");
                    var pair = UdcParity.CompareHeader(options, path);
                    Assert.True(pair.Difference == null, dialect + " " + noStdDef + ": " + pair.Difference);
                    Assert.Equal(noStdDef, pair.Antlr.Includes.Count == 0);
                    var before = Counts();
                    XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Native);
                    AssertNoUdcSiteCounted(before, dialect);
                }
            }
        }

        [Theory]
        [MemberData(nameof(UdcTexts))]
        public void BuildFile_UdcFixtures_SameAsAntlr(string name, string text)
        {
            foreach (var dialect in s_dialects)
            {
                var options = Options(dialect);
                var path = PathOf(name + ".prg");
                var directives = DirectivesOf(text, options, path);
                if (directives.Count == 0)
                {
                    continue;
                }
                var header = XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Antlr);
                var antlr = XsUdcRuleSets.BuildFile(options, path, directives, header, XsLexerKind.Antlr);
                var before = Counts();
                var native = XsUdcRuleSets.BuildFile(options, path, directives, header, XsLexerKind.Native);
                AssertNoUdcSiteCounted(before, name + " " + dialect);
                var difference = UdcParity.CompareSets(antlr, native);
                Assert.True(difference == null, name + " " + dialect + ": " + difference);
                Assert.Equal(directives.Count, native.DirectiveCount);
            }
        }

        [Theory]
        [InlineData("#define A 1")]
        [InlineData("#define A 1 /* closed */")]
        [InlineData("#define A 1 /* open")]
        [InlineData("#define A 1 /* open ;\r\n  still open")]
        [InlineData("#command X => Y // /* not a comment start")]
        [InlineData("#define S \"/* in a string\"")]
        [InlineData("#define A 1 /**/")]
        [InlineData("#define A 1 /*")]
        public void CommentClose_SameAsAntlr(string text)
        {
            foreach (var dialect in s_dialects)
            {
                var options = Options(dialect);
                var antlr = XsUdcRuleSets.WithOpenCommentClosed(text, options, XsLexerKind.Antlr);
                var before = Counts();
                var native = XsUdcRuleSets.WithOpenCommentClosed(text, options, XsLexerKind.Native);
                AssertNoUdcSiteCounted(before, dialect);
                Assert.Equal(antlr, native);
            }
            Assert.EndsWith("*/", XsUdcRuleSets.WithOpenCommentClosed("#define A 1 /* open", Options("Core"), XsLexerKind.Native));
        }

        [Fact]
        public void DirectiveStarts_SameAsAntlr()
        {
            var texts = IdeGoldenTests.Fixtures().Select(f => FixturePath((string)f[0])).Select(p => (p, File.ReadAllText(p)))
                .Concat(UdcTexts().Select(t => (PathOf((string)t[0] + ".prg"), (string)t[1])));
            foreach (var (path, text) in texts)
            {
                foreach (var dialect in s_dialects)
                {
                    var tree = XsSyntaxTree.LexOnly(SourceText.From(text), Options(dialect), path, XsLexerKind.Antlr);
                    var antlr = XsUdcDirectives.Walk(tree, XsLexerKind.Antlr);
                    var before = Counts();
                    var native = XsUdcDirectives.Walk(tree, XsLexerKind.Native);
                    AssertNoUdcSiteCounted(before, Path.GetFileName(path) + " " + dialect);
                    Assert.Equal(antlr, native);
                }
            }
        }

        [Fact]
        public void IncludeNames_SameAsAntlr()
        {
            var texts = new List<string>
            {
                "#include \"a.vh\"\r\n#include 'b.vh'\r\n// #include \"c.vh\"\r\n#ifdef X\r\n  #include \"d.vh\"\r\n#endif\r\n/* #include \"e.vh\" */\r\n#include <f.vh>\r\n",
                File.ReadAllText(Path.Combine(IdeGoldenTests.FixtureDir, "fixture.vh")),
                // The native names come from the arrays and the producer's string text, not from produced tokens
                "﻿#include \"bom.vh\"\r\n#include e\"esc.vh\"\r\n#include \"quo\"\"te.vh\"\r\n#include /* c */ \"after-comment.vh\"\r\n"
                    + "#include\r\n\"next-line.vh\"\r\n#include 42\r\n#include \"semi.vh\" ; \"x.vh\"\r\n#include \"fox;\r\npro.vh\"\r\n#include [br.vh]\r\n"
                    + "#include \"\"\r\n#include \"last.vh\"",
            };
            foreach (var dialect in s_dialects)
            {
                var header = XsUdcRuleSets.BuildHeader(Options(dialect), PathOf("x.prg"), XsLexerKind.Antlr);
                texts.AddRange(header.Includes.Select(i => Path.IsPathRooted(i.Path) ? File.ReadAllText(i.Path)
                    : LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.GetEmbeddedHeader(Path.GetFileNameWithoutExtension(i.Path).ToLowerInvariant())));
            }
            foreach (var text in texts.Where(t => t != null))
            {
                foreach (var dialect in s_dialects)
                {
                    var options = Options(dialect);
                    var antlr = new List<XsUdcRuleSets.Probe>();
                    var native = new List<XsUdcRuleSets.Probe>();
                    XsHeaderCache.AddIncludeNames(text, PathOf("inc.vh"), options, XsLexerKind.Antlr, antlr);
                    var before = Counts();
                    XsHeaderCache.AddIncludeNames(text, PathOf("inc.vh"), options, XsLexerKind.Native, native);
                    AssertNoUdcSiteCounted(before, dialect);
                    Assert.Equal(antlr.Select(p => p.Name + "|" + p.Includer), native.Select(p => p.Name + "|" + p.Includer));
                }
            }
            var names = new List<XsUdcRuleSets.Probe>();
            XsHeaderCache.AddIncludeNames(texts[0], PathOf("inc.vh"), Options("Core"), XsLexerKind.Native, names);
            // Core has no single quoted strings: 'b.vh' is a character literal, not an include name
            Assert.Equal(new[] { "a.vh", "d.vh" }, names.Select(p => p.Name));
        }

        [Fact]
        public void HeaderProbe_SameAsAntlr()
        {
            foreach (var dialect in s_dialects)
            {
                foreach (bool noStdDef in new[] { false, true })
                {
                    var options = Options(dialect, noStdDef);
                    var antlr = XsHeaderCache.Probe(options, PathOf("xs-probe.prg"), XsLexerKind.Antlr);
                    int fileLex = XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex);
                    var native = XsHeaderCache.Probe(options, PathOf("xs-probe.prg"), XsLexerKind.Native);
                    Assert.Equal(fileLex, XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex));
                    Assert.Equal(antlr.Failed, native.Failed);
                    Assert.Equal(antlr.HasPragmaOptions, native.HasPragmaOptions);
                    Assert.Equal(antlr.IncludeFiles.ToArray(), native.IncludeFiles.ToArray());
                    Assert.Equal(!noStdDef, native.IncludeFiles.Length > 0);
                }
            }
        }

        /// <summary>The checks find a difference: another rule set, a token with another field, a token without its trivia.</summary>
        [Fact]
        public void Parity_DetectsInjectedDifference()
        {
            var options = Options("VO");
            var path = PathOf("diff.prg");
            var header = XsUdcRuleSets.BuildHeader(options, path, XsLexerKind.Native);
            var one = XsUdcRuleSets.BuildFile(options, path, DirectivesOf("#command A <x> => QOut(<x>)\r\n", options, path), header, XsLexerKind.Native);
            var other = XsUdcRuleSets.BuildFile(options, path, DirectivesOf("#command A <x> =>  QOut( <x> )\r\n", options, path), header, XsLexerKind.Native);
            Assert.StartsWith("commands:", UdcParity.CompareSets(one, other));
            Assert.Null(UdcParity.CompareSets(one, one));

            const string text = "x := 1 // c\r\ny := 2\r\n";
            var expected = XsAntlrTokens.Produce(text, "a.prg", options).Tokens;
            Assert.Null(TokenParity.Compare(expected, XsAntlrTokens.Produce(text, "a.prg", options).Tokens));
            var changed = XsAntlrTokens.Produce(text, "a.prg", options).Tokens;
            ((LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpToken)changed[2]).Line = 9;
            Assert.StartsWith("token 2:", TokenParity.Compare(expected, changed));
            var noTrivia = XsAntlrTokens.Produce(text, "a.prg", options).Tokens;
            var withTrivia = noTrivia.Cast<LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpToken>().First(t => t.HasTrivia);
            withTrivia.Trivia = null;
            Assert.StartsWith("token " + noTrivia.IndexOf(withTrivia) + ":", TokenParity.Compare(expected, noTrivia));
        }

        /// <summary>The bench modes --udc-parity and --token-parity: exit code 0 on the fixtures, a JSON with counts and no path.</summary>
        [Theory]
        [InlineData("--udc-parity")]
        [InlineData("--token-parity")]
        public void BenchParityModes_Fixtures_ExitZeroWithoutPaths(string mode)
        {
            var output = PathOf(mode.TrimStart('-') + ".json");
            int exit = mode == "--udc-parity"
                ? XSharp.Syntax.Bench.UdcParityCheck.Execute(new[] { mode, "fixtures", "--out", output, "--dialect", "VO" })
                : XSharp.Syntax.Bench.TokenParityCheck.Execute(new[] { mode, "fixtures", "--out", output, "--dialect", "VO" });
            Assert.Equal(0, exit);
            var json = System.Text.Json.Nodes.JsonNode.Parse(File.ReadAllText(output))!.AsObject();
            Assert.Equal(0L, (long)json["different"]!);
            Assert.Equal(0L, (long)json["crashes"]!);
            if (mode == "--udc-parity")
            {
                // oi238_broken_directives includes a file with a bare #line; today's rule build fails on it, the native one does not
                Assert.Equal(1L, (long)json["brokenDirective"]!);
            }
            Assert.True((int)json["files"]! > 90);
            var text = json.ToJsonString();
            Assert.DoesNotContain(":\\\\", text);
            Assert.DoesNotContain(".prg", text);
            Assert.Equal(2, mode == "--udc-parity"
                ? XSharp.Syntax.Bench.UdcParityCheck.Execute(new[] { mode, "fixtures" })
                : XSharp.Syntax.Bench.TokenParityCheck.Execute(new[] { mode, "fixtures" }));
        }

        [Fact]
        public void NativeKind_NoUdcSiteCounted()
        {
            XsHeaderCache.Clear();
            XsUdcRuleSets.Clear();
            var text = "#command FOO <x> TO <y> => <y> := <x>\r\n#define A 1 /* open\r\n  */\r\nFUNCTION Start() AS VOID\r\n    FOO 1 TO a\r\n    SET DELETED ON\r\n    RETURN\r\n";
            var before = Counts();
            int total0 = XsAntlrLexCounters.Total;
            var options = new IdeParseOptions { Dialect = "VO", SourcePath = PathOf("native.prg"), Blocks = true, NativeLexer = true };
            var document = XsIdeDocument.Parse(text, options);
            var rules = UdcDocumentRules.Of(document.Current);
            rules.EnsureBuilt();
            var source = SourceText.From(text);
            int marked = 0;
            for (int line = 0; line < source.Lines.Count; line++)
            {
                var span = source.Lines[line];
                marked += rules.Match(source.ToString(span.Span), span.Start, line).Count;
            }
            var viewRules = UdcDocumentRules.Of(new IdeTokenView(document.Current.Tokens.Tree));
            viewRules.EnsureBuilt();
            XsIdeDocument.WarmUdcHeader(options).Wait();
            AssertNoUdcSiteCounted(before, "native document");
            Assert.True(marked >= 3, "marks " + marked);
            // The preprocessor runs of the native path take the native lexer services, no XSharpLexer at any site
            Assert.True(total0 == XsAntlrLexCounters.Total, "antlrlex " + total0 + " -> " + XsAntlrLexCounters.Total);
            // the same document with the switch off builds and matches with today's lexer (the sites count)
            XsUdcRuleSets.Clear();
            var off = Counts();
            var antlrDocument = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "VO", SourcePath = PathOf("antlr.prg"), Blocks = true, NativeLexer = false });
            var antlrRules = UdcDocumentRules.Of(antlrDocument.Current);
            antlrRules.EnsureBuilt();
            antlrRules.Match("    FOO 2 TO b", 0, 4);
            var after = Counts();
            Assert.True(after[Array.IndexOf(s_udcSites, XsAntlrLexSite.UdcMatch)] > off[Array.IndexOf(s_udcSites, XsAntlrLexSite.UdcMatch)], "switch off: no UdcMatch lexer");
            Assert.True(after[Array.IndexOf(s_udcSites, XsAntlrLexSite.UdcFileRules)] > off[Array.IndexOf(s_udcSites, XsAntlrLexSite.UdcFileRules)], "switch off: no UdcFileRules lexer");
        }

        /// <summary>
        /// The include cache keeps the spelling of the first <c>#include</c> that found a file (its keys ignore case), and the
        /// two sides of a parity check fill their own entries, so the same include can carry <c>dbcmd.xh</c> on one side and
        /// <c>DBCmd.xh</c> on the other. A token's source name is compared without case; another file still differs.
        /// </summary>
        [Fact]
        public void Describe_SourceNameCasing_Ignored()
        {
            var lower = Token(@"C:\include\dbcmd.xh");
            Assert.Equal(UdcParity.Describe(lower), UdcParity.Describe(Token(@"C:\include\DBCmd.xh")));
            Assert.NotEqual(UdcParity.Describe(lower), UdcParity.Describe(Token(@"C:\include\dbcmd2.xh")));
        }

        private static IToken Token(string sourceName)
        {
            var source = new ListTokenSource(new List<IToken>(), sourceName);
            return XSharpTokenFactory.Instance.Create(Tuple.Create<ITokenSource, ICharStream>(source, null!), 1, "COPY", 0, 10, 13, 2, 4);
        }
    }
}
