//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text.RegularExpressions;
using LanguageService.CodeAnalysis.Text;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The lexer switch is carried by the new parser's tree and the Ide options. The Ide default is the
    /// native lexer, the XCA default today's; a document's reparses keep the lexer of its tree. In <see cref="HeaderCacheCollection"/>
    /// with NativeLexFileTests: it reads the process-wide route counters before and after, and that collection's Reset must not run between.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public class NativeSwitchTests
    {
        /// <summary>The fixtures of <see cref="Switch_IncrementalKeepsLexer_AndEqualsFull"/>.</summary>
        private const int IncrementalFixtures = 10;

        private static readonly Regex HeaderLine = new Regex(@"^[ \t]*(FUNCTION|PROCEDURE|METHOD)[ \t]+(?<name>[A-Za-z_]\w*)", RegexOptions.Multiline | RegexOptions.IgnoreCase);

        private static readonly Regex ReturnLine = new Regex(@"^[ \t]+RETURN\b", RegexOptions.Multiline | RegexOptions.IgnoreCase);

        private static IdeParseOptions Options(string dialect, string path, bool native) => new IdeParseOptions
        {
            Dialect = dialect,
            VsValues = new[] { "dialect:" + dialect },
            SourcePath = path,
            Blocks = true,
            NativeLexer = native,
        };

        private static IEnumerable<string> FixturePaths()
            => Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal);

        [Fact]
        public void Switch_IdeDefault_IsNative()
        {
            Assert.True(new IdeParseOptions().NativeLexer);
            Assert.True(new IdeOptions().NativeLexer);
            var doc = XsIdeDocument.Parse("x := 1\r\n", new IdeParseOptions { Dialect = "Core" });
            Assert.Equal("native", doc.Current.LexRoute);
            Assert.Equal(XsLexerKind.Native, doc.Tree.Lexer);
        }

        [Fact]
        public void Switch_Off_IsAntlr()
        {
            var doc = XsIdeDocument.Parse("x := 1\r\n", new IdeParseOptions { Dialect = "Core", NativeLexer = false });
            Assert.Equal("antlr:off", doc.Current.LexRoute);
            Assert.Equal(XsLexerKind.Antlr, doc.Tree.Lexer);
        }

        [Fact]
        public void Switch_XcaDefault_IsAntlr()
        {
            var options = XsIdeAdapter.ParseOptionsFor("Core");
            var text = SourceText.From("x := 1\r\n");
            var tree = XsSyntaxTree.ParseText(text, options, XsParseMode.Ide, "");
            Assert.Equal(XsLexerKind.Antlr, tree.Lexer);
            Assert.Equal(XsLexRoute.AntlrOff, tree.LexRoute);
            Assert.Equal(XsLexerKind.Antlr, XsSyntaxTree.ParseText(text, options).Lexer);
            Assert.Equal(XsLexerKind.Antlr, XsSyntaxTree.LexOnly(text, options, "").Lexer);
            var native = XsSyntaxTree.ParseText(text, options, XsParseMode.Ide, "", skipBodies: false, XsUdcRulesMode.Build, XsLexerKind.Native);
            Assert.Equal(XsLexerKind.Native, native.Lexer);
            Assert.Equal(XsLexRoute.Native, native.LexRoute);
        }

        [Fact]
        public void Switch_IdeOptions_Adapter()
        {
            Assert.Null(XsIdeAdapter.Build("x := 1\r\n", null, new IdeOptions { Dialect = "Core" }).Crash);
            Assert.Null(XsIdeAdapter.Build("x := 1\r\n", null, new IdeOptions { Dialect = "Core", NativeLexer = false }).Crash);
            Assert.False(new IdeParseOptions { NativeLexer = false }.Clone().NativeLexer);
            Assert.True(new IdeParseOptions().Clone().NativeLexer);
        }

        /// <summary>
        /// For fixtures the native lexer takes, an insert inside a member body and one at a member header: the document's tree keeps the
        /// native lexer (the slice lexes and any fallback run on it), its route stays that of the full lex, and the tree equals the full
        /// parse of the new text with today's lexer.
        /// </summary>
        [Fact]
        public void Switch_IncrementalKeepsLexer_AndEqualsFull()
        {
            int fixtures = 0, incremental = 0;
            foreach (var path in FixturePaths())
            {
                var text = File.ReadAllText(path);
                var header = HeaderLine.Match(text);
                var body = ReturnLine.Match(text);
                if (!header.Success || !body.Success)
                {
                    continue;
                }
                var options = Options(IdeGoldenTests.DialectOf(path), path, native: true);
                var doc = XsIdeDocument.Parse(text, options);
                Assert.Null(doc.Current.File.Crash);
                if (doc.Current.LexRoute != "native")
                {
                    continue;
                }
                fixtures++;
                var edits = new[]
                {
                    new IdeTextChange(body.Index, 0, "   x := 1\r\n"),
                    new IdeTextChange(header.Groups["name"].Index, 0, "Zz"),
                };
                foreach (var edit in edits)
                {
                    // the hook counts the native slice lexes of this update (it does not throw)
                    int nativeSlices = 0;
                    XsLex.NativeSliceFailureHook = () => nativeSlices++;
                    IdeParseResult result;
                    try
                    {
                        result = doc.Update(new[] { edit });
                    }
                    finally
                    {
                        XsLex.NativeSliceFailureHook = null;
                    }
                    var label = Path.GetFileName(path) + " at " + edit.Start;
                    if (edit.Equals(edits[0]))
                    {
                        // the insert in a body: relexed natively as a slice and reparsed incrementally
                        Assert.True(nativeSlices > 0, label + ": no native slice lex");
                        Assert.True(result.Stats.Incremental, label + ": the body insert was not incremental");
                    }
                    Assert.True(result.File.Crash == null, label + ": " + result.File.Crash);
                    Assert.Equal(XsLexerKind.Native, doc.Tree.Lexer);
                    Assert.Equal("native", result.LexRoute);
                    if (result.Stats.Incremental)
                    {
                        incremental++;
                    }
                    AssertEqualsFullAntlrParse(doc.Tree, path, label);
                }
                if (fixtures == IncrementalFixtures)
                {
                    break;
                }
            }
            Assert.Equal(IncrementalFixtures, fixtures);
            Assert.True(incremental > 0, "no update was incremental");
        }

        private static void AssertEqualsFullAntlrParse(XsSyntaxTree tree, string path, string label)
        {
            var full = XsSyntaxTree.ParseText(tree.Text, tree.Options, tree.Mode, path);
            Assert.Equal(XsLexerKind.Antlr, full.Lexer);
            Assert.Equal(tree.Text.ToString(), tree.Root.ToFullString());
            Assert.True(TreeDump.Full(full.Root) == TreeDump.Full(tree.Root), label + ": the tree differs from the full parse");
            Assert.Equal(DiagnosticsDump(full), DiagnosticsDump(tree));
        }

        private static string DiagnosticsDump(XsSyntaxTree tree)
            => string.Join("\n", tree.GetParseDiagnostics().Select(d => d.Id + " " + d.Location.SourceSpan + " " + d.GetMessage()));

        private const string SliceSource = "FUNCTION F() AS INT\r\n   LOCAL a := 1 AS INT\r\n   RETURN a // one\r\n";

        /// <summary>An exception of the native slice lex gives the default array (full reparse), no ANTLR, counted as an internal failure.</summary>
        [Fact]
        public void Slice_InternalFailure_DefaultCounted()
        {
            var options = XsIdeAdapter.ParseOptionsFor("VO");
            var spans = Array.Empty<TextSpan>();
            int before = XsLexCounters.SliceFallbacks;
            int native = XsLexCounters.Native;
            int antlr = XsLexCounters.Antlr;
            int calls = 0;
            XsLex.NativeSliceFailureHook = () =>
            {
                calls++;
                throw new InvalidOperationException("test");
            };
            System.Collections.Immutable.ImmutableArray<XsGreenToken> actual;
            try
            {
                actual = XsLex.Slice(SliceSource, options, spans, XsLexerKind.Native);
            }
            finally
            {
                XsLex.NativeSliceFailureHook = null;
            }
            Assert.Equal(1, calls);
            Assert.True(actual.IsDefault);
            Assert.True(XsLexCounters.SliceFallbacks >= before + 1);
            // a slice lex is no whole-file lex: the route counters (lexnative= / lexantlr=) stay as they were
            Assert.Equal(native, XsLexCounters.Native);
            Assert.Equal(antlr, XsLexCounters.Antlr);
        }

        /// <summary>An update whose native slice lex throws is no crash: the parse falls back to a full native reparse, the tree stays native and equals the full parse.</summary>
        [Fact]
        public void Slice_InternalFailure_UpdateIsNoCrash()
        {
            var doc = XsIdeDocument.Parse(SliceSource, new IdeParseOptions { Dialect = "VO", Blocks = true });
            Assert.Equal("native", doc.Current.LexRoute);
            int before = XsLexCounters.SliceFallbacks;
            int calls = 0;
            XsLex.NativeSliceFailureHook = () =>
            {
                calls++;
                throw new InvalidOperationException("test");
            };
            IdeParseResult result;
            try
            {
                result = doc.Update(new[] { new IdeTextChange(SliceSource.IndexOf("RETURN", StringComparison.Ordinal), 0, "a := 2\r\n   ") });
            }
            finally
            {
                XsLex.NativeSliceFailureHook = null;
            }
            Assert.True(result.File.Crash == null, result.File.Crash);
            Assert.True(calls > 0, "no native slice lex ran");
            Assert.False(result.Stats.Incremental);
            Assert.True(XsLexCounters.SliceFallbacks >= before + calls);
            Assert.Equal(XsLexerKind.Native, doc.Tree.Lexer);
            AssertEqualsFullAntlrParse(doc.Tree, "", "update after a slice failure");
        }

        [Fact]
        public void Switch_LexOnly_Native()
        {
            int files = 0, native = 0;
            foreach (var path in FixturePaths())
            {
                if (IdeGoldenTests.IsBrokenDirectivesFixture(path))
                {
                    continue;       // differs on purpose (only the broken lines are dropped on the native path)
                }
                var text = File.ReadAllText(path);
                var dialect = IdeGoldenTests.DialectOf(path);
                var on = XsIdeDocument.LexOnly(text, Options(dialect, path, native: true));
                var off = XsIdeDocument.LexOnly(text, Options(dialect, path, native: false));
                Assert.Equal(XsLexerKind.Native, on.Tree.Lexer);
                Assert.Equal(XsLexerKind.Antlr, off.Tree.Lexer);
                Assert.Equal(XsLexRoute.AntlrOff, off.Tree.LexRoute);
                if (on.Tree.LexRoute == XsLexRoute.Native)
                {
                    native++;
                }
                Assert.Equal(off.LineCount, on.LineCount);
                for (int line = 0; line < off.LineCount; line++)
                {
                    Assert.Equal(off.PiecesOnLine(line, false), on.PiecesOnLine(line, false));
                }
                Assert.Equal<string>(off.Tree.IncludeFiles, on.Tree.IncludeFiles);
                files++;
            }
            Assert.True(files > 50, "fixtures: " + files);
            Assert.True(native > files / 2, "native: " + native + " of " + files);
        }

        [Fact]
        public void Switch_CountersCount()
        {
            const int parses = 3;
            int native = IdeLexCounters.Native;
            int antlr = IdeLexCounters.Antlr;
            for (int i = 0; i < parses; i++)
            {
                Assert.Equal("native", XsIdeDocument.Parse("x := " + i + "\r\n", new IdeParseOptions { Dialect = "Core" }).Current.LexRoute);
            }
            Assert.True(IdeLexCounters.Native >= native + parses, "native " + native + " -> " + IdeLexCounters.Native);
            XsIdeDocument.Parse("x := 1\r\n", new IdeParseOptions { Dialect = "Core", NativeLexer = false });
            Assert.True(IdeLexCounters.Antlr >= antlr + 1, "antlr " + antlr + " -> " + IdeLexCounters.Antlr);
            Assert.Matches(@"^lexnative=\d+ lexantlr=\d+ antlrlex=\d+$", IdeLexCounters.Summary());
        }

        /// <summary>
        /// A file lexed by the native conditionals pass (<c>native:cond</c>) counts in <c>lexnative=</c>, not in
        /// <c>lexantlr=</c>. Exact deltas: this collection runs alone, so nothing else lexes in between.
        /// </summary>
        [Fact]
        public void Switch_CountersCountNativeConditionals()
        {
            int native = IdeLexCounters.Native;
            int antlr = IdeLexCounters.Antlr;
            var result = XsIdeDocument.Parse("#ifdef NOT_DEFINED\r\nx := 1\r\n#endif\r\ny := 2\r\n", new IdeParseOptions { Dialect = "Core" }).Current;
            Assert.Equal("native:cond", result.LexRoute);
            Assert.Equal(native + 1, IdeLexCounters.Native);
            Assert.Equal(antlr, IdeLexCounters.Antlr);
        }

        /// <summary>
        /// A file that took today's path for a UDC is lexed natively with today's preprocessor: route
        /// <c>native:pp(udc)</c> (the reason in the result's route), counted in <c>lexnative=</c>, no whole-file <c>XSharpLexer</c>.
        /// Exact deltas: this collection runs alone.
        /// </summary>
        [Fact]
        public void Switch_CountersCountNativePreprocessor()
        {
            const string text = "#command SHOW <x> => QOut(<x>)\r\nFUNCTION F()\r\nSHOW 1\r\nRETURN\r\n";
            var options = new IdeParseOptions { Dialect = "VO", VsValues = new[] { "dialect:VO", "nostddefs+" } };
            XsIdeDocument.Parse(text, options);
            int native = IdeLexCounters.Native;
            int antlr = IdeLexCounters.Antlr;
            int fileLex = XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex);
            var result = XsIdeDocument.Parse(text, options).Current;
            Assert.Null(result.File.Crash);
            Assert.Equal("native:pp(udc)", result.LexRoute);
            Assert.Equal(native + 1, IdeLexCounters.Native);
            Assert.Equal(antlr, IdeLexCounters.Antlr);
            Assert.Equal(fileLex, XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex));
        }

        /// <summary>
        /// The lexer-only view (the fallback of the token paths) of a file the native lexer fails on
        /// is a view without tokens, not an exception and not today's lexer: the text is whitespace and line breaks, the end of file
        /// piece last; no whole-file <c>XSharpLexer</c> (FileLex) is built; the failure is counted.
        /// </summary>
        [Fact]
        public void LexOnly_NativeFailure_NoTokens()
        {
            const string text = "#command SHOW <x> => QOut(<x>)\r\nFUNCTION F()\r\n   SHOW 1\n\r\n   RETURN 1 // c\r\nx";
            var options = new IdeParseOptions { Dialect = "VO", VsValues = new[] { "dialect:VO" }, SourcePath = "c:\\nofail\\a.prg" };
            int fileLex = XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex);
            int failures = XsLexCounters.Get(XsLexRoute.AntlrInternalFailure);
            IdeTokenView view;
            using (XsIdeDocument.NativeLexerFailureForTests())
            {
                view = XsIdeDocument.LexOnly(text, options);
            }
            Assert.Equal(XsLexRoute.AntlrInternalFailure, view.Tree.LexRoute);
            Assert.Equal(text, view.Tree.Root.ToFullString());
            Assert.Equal(6, view.LineCount);
            var pieces = Enumerable.Range(0, view.LineCount).SelectMany(line => view.PiecesOnLine(line, false)).ToList();
            Assert.All(pieces, p => Assert.True(p.Kind == IdeTokenView.EndOfFileKind || p.Role == IdeTokenRole.Whitespace || p.Role == IdeTokenRole.EndOfLine,
                "piece " + p.Kind + " " + p.Role + " at " + p.Start));
            Assert.Equal(IdeTokenView.EndOfFileKind, pieces[pieces.Count - 1].Kind);
            Assert.Equal(fileLex, XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex));
            Assert.Equal(failures + 1, XsLexCounters.Get(XsLexRoute.AntlrInternalFailure));
            // without the failure the same text has code pieces
            var good = XsIdeDocument.LexOnly(text, options);
            Assert.Contains(Enumerable.Range(0, good.LineCount).SelectMany(line => good.PiecesOnLine(line, false)), p => p.Role == IdeTokenRole.Code && p.Kind != IdeTokenView.EndOfFileKind);
        }

        /// <summary>
        /// A native lexer failure on a full lex falls back to nothing: the update is a crash
        /// result (IdeFile.Crash, no tree), the result the caller holds from before stays the last good model, and the next update
        /// without the failure parses in full again and equals a fresh parse.
        /// </summary>
        [Fact]
        public void XsIdeDocument_NativeFailure_KeepsLastModel()
        {
            const string text = "#define X 1\r\nFUNCTION F()\r\nRETURN X\r\n";
            var options = new IdeParseOptions { Dialect = "VO", Blocks = true };
            var doc = XsIdeDocument.Parse(text, options);
            var good = doc.Current;
            Assert.Null(good.File.Crash);
            Assert.Equal("native", good.LexRoute);
            int failures = XsLexCounters.Get(XsLexRoute.AntlrInternalFailure);
            int calls = 0;
            XsLex.NativeFailureHook = _ =>
            {
                calls++;
                throw new InvalidOperationException("native test");
            };
            IdeParseResult failed;
            try
            {
                // an edit in a directive line: the incremental parser parses the file in full, so the whole-file lex runs
                failed = doc.Update(new[] { new IdeTextChange(text.IndexOf('1'), 1, "2") });
            }
            finally
            {
                XsLex.NativeFailureHook = null;
            }
            Assert.True(calls > 0, "no whole-file lex ran");
            Assert.NotNull(failed.File.Crash);
            Assert.Contains("native test", failed.File.Crash);
            Assert.Null(failed.LexRoute);
            Assert.Null(doc.Tree);
            Assert.Equal(failures + calls, XsLexCounters.Get(XsLexRoute.AntlrInternalFailure));
            // the model of the last good version is untouched
            Assert.Null(good.File.Crash);
            Assert.Equal("native", good.LexRoute);
            // the next version parses again, in full, and equals a fresh parse
            var next = doc.Update(new[] { new IdeTextChange(0, 0, "") });
            Assert.Null(next.File.Crash);
            Assert.Equal("native", next.LexRoute);
            Assert.False(next.Stats.Incremental);
            var fresh = XsIdeDocument.Parse(doc.Text, options);
            Assert.Equal(TreeDump.Full(fresh.Tree.Root), TreeDump.Full(doc.Tree.Root));
        }
    }
}
