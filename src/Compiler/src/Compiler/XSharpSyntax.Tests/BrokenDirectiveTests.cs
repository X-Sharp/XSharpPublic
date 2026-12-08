//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// A broken directive line (one on which today's preprocessor throws, or <c>#line n "file"</c>) is
    /// dropped on the new path: it stays <see cref="XsSyntaxKind.PreprocessorLineTrivia"/>, has no effect, and the rest of the file is
    /// evaluated normally (here: the <c>#ifdef</c> blocks after it are excluded as without the line). An active one gets one diagnostic
    /// on its line; an inactive one is silent; one in an include is reported on the <c>#include</c> line; one in the standard header is
    /// traced only. An include that is not found or cannot be read gets the same diagnostic and changes nothing else. The switch off
    /// keeps today's behaviour. In <see cref="HeaderCacheCollection"/>: header runs and include caches are process-wide.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public class BrokenDirectiveTests
    {
        /// <summary>The code after the line under test: the define before it decides the blocks.</summary>
        private const string Body =
            "FUNCTION F() AS VOID\r\n" +
            "#ifdef A\r\n" +
            "    LOCAL x := 1 AS INT\r\n" +
            "#else\r\n" +
            "    LOCAL y := 2 AS INT\r\n" +
            "#endif\r\n" +
            "#ifndef A\r\n" +
            "    LOCAL z := 3 AS INT\r\n" +
            "#endif\r\n" +
            "    RETURN\r\n";

        private static XSharpParseOptions MapValues(params string[] values)
            => XsIdeDocument.MapOptions(new IdeParseOptions { VsValues = values });

        private static XSharpParseOptions Vo(bool noStdDef = false)
            => noStdDef ? MapValues("dialect:VO", "nostddefs+") : MapValues("dialect:VO");

        private static string NewFolder()
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-broken-directive-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            return folder;
        }

        /// <summary><paramref name="text"/> with the first <paramref name="line"/> replaced by a comment of the same length.</summary>
        private static string Blank(string text, string line)
        {
            int at = text.IndexOf(line, StringComparison.Ordinal);
            Assert.True(at >= 0, line);
            return text.Substring(0, at) + "//" + new string(' ', line.Length - 2) + text.Substring(at + line.Length);
        }

        private static ImmutableArray<XsGreenToken> Native(string text, XSharpParseOptions options, string path, out XsFileLex lex)
            => XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out lex);

        private static ImmutableArray<XsDirectiveError> Errors(in XsFileLex lex)
            => lex.DirectiveErrors.IsDefault ? ImmutableArray<XsDirectiveError>.Empty : lex.DirectiveErrors;

        /// <summary>The full spans and kinds of the trivia of a token array, in source order.</summary>
        private static List<(int Start, int Length, XsSyntaxKind Kind)> Trivia(ImmutableArray<XsGreenToken> tokens)
        {
            var result = new List<(int, int, XsSyntaxKind)>();
            int position = 0;
            foreach (var token in tokens)
            {
                position = AddTrivia(token.LeadingTrivia, position, result);
                position += token.Text.Length;
                position = AddTrivia(token.TrailingTrivia, position, result);
            }
            return result;
        }

        private static int AddTrivia(LanguageService.CodeAnalysis.GreenNode? trivia, int position, List<(int, int, XsSyntaxKind)> result)
        {
            if (trivia == null)
            {
                return position;
            }
            int count = trivia.IsList ? trivia.SlotCount : 1;
            for (int k = 0; k < count; k++)
            {
                var element = trivia.IsList ? trivia.GetSlot(k)! : trivia;
                result.Add((position, element.FullWidth, (XsSyntaxKind)element.RawKind));
                position += element.FullWidth;
            }
            return position;
        }

        private static List<(int Start, int Length)> Disabled(ImmutableArray<XsGreenToken> tokens)
            => Trivia(tokens).Where(t => t.Kind == XsSyntaxKind.DisabledTextTrivia).Select(t => (t.Start, t.Length)).ToList();

        /// <summary>The trivia that holds <paramref name="position"/> is a preprocessor line.</summary>
        private static void AssertPreprocessorLine(ImmutableArray<XsGreenToken> tokens, int position)
        {
            var trivia = Trivia(tokens).Single(t => t.Start <= position && position < t.Start + t.Length);
            Assert.Equal(XsSyntaxKind.PreprocessorLineTrivia, trivia.Kind);
        }

        private static XsSyntaxTree ParseNative(string text, XSharpParseOptions options, string path)
            => XsSyntaxTree.ParseText(SourceText.From(text), options, XsParseMode.Ide, path, skipBodies: false, XsUdcRulesMode.Build, XsLexerKind.Native);

        /// <summary>
        /// <paramref name="text"/> (with <paramref name="line"/> on a line of its own) lexes natively on <paramref name="route"/> with one
        /// error of <paramref name="kind"/> on the line, the line stays a preprocessor line, the disabled code equals that of the text
        /// without the line, and the tree reports one diagnostic <paramref name="id"/> there and nothing else.
        /// </summary>
        private static void AssertOnlyLineDropped(string text, string line, string path, XSharpParseOptions options, XsDirectiveErrorKind kind, string id,
            string route = "native:cond", bool dropped = true, string? withoutText = null)
        {
            int at = text.IndexOf(line, StringComparison.Ordinal);
            var tokens = Native(text, options, path, out var lex);
            Assert.Equal(route, XsLexRoutes.Display(lex.Route, lex.Reason));
            Assert.False(lex.PreprocessorFailed);
            var error = Assert.Single(Errors(lex));
            Assert.Equal(kind, error.Kind);
            Assert.Equal(at, error.Position);
            Assert.True(error.Length > 0 && error.Position + error.Length <= at + line.Length, "length " + error.Length);
            Assert.Equal(dropped, lex.DroppedDirectives > 0);
            AssertPreprocessorLine(tokens, at);
            var without = Native(withoutText ?? Blank(text, line), options, path, out _);
            Assert.Equal(Disabled(without), Disabled(tokens));
            Assert.NotEmpty(Disabled(tokens));
            var diagnostics = ParseNative(text, options, path).GetParseDiagnostics();
            var diagnostic = Assert.Single(diagnostics);
            Assert.Equal(id, diagnostic.Id);
            Assert.Equal(DiagnosticSeverity.Error, diagnostic.Severity);
            Assert.Equal(new TextSpan(error.Position, error.Length), diagnostic.Location.SourceSpan);
        }

        private static void AssertKind(string line, XsDirectiveErrorKind kind, string id)
        {
            var folder = NewFolder();
            try
            {
                var text = "#define A\r\n" + line + "\r\n" + Body;
                AssertOnlyLineDropped(text, line, Path.Combine(folder, "a.prg"), Vo(), kind, id);
                AssertOnlyLineDropped(text, line, Path.Combine(folder, "a.prg"), Vo(noStdDef: true), kind, id);
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        [Theory]
        [InlineData("#line")]
        [InlineData("#line // c")]
        public void BrokenLine_LineWithoutNumber_OnlyLineDropped(string line)
            => AssertKind(line, XsDirectiveErrorKind.LineWithoutNumber, "XS1576");

        [Theory]
        [InlineData("#line 5 \"x.prg\"")]
        [InlineData("#line 12 \"other.prg\" // c")]
        public void BrokenLine_LineWithFileName_OnlyLineDropped(string line)
            => AssertKind(line, XsDirectiveErrorKind.LineWithFileName, "XS9150");

        [Theory]
        [InlineData("#pragma warnings ( pop")]
        [InlineData("#pragma warning ( pop")]
        [InlineData("#pragma warnings ( 123 , off")]
        [InlineData("#pragma warnings(123,off")]
        [InlineData("#pragma options ( pop")]
        [InlineData("#pragma options(\"memvar\", on")]
        public void BrokenLine_PragmaWarningsMalformed_OnlyLineDropped(string line)
            => AssertKind(line, XsDirectiveErrorKind.PragmaWarningsMalformed, "XS9151");

        /// <summary>Only where <c>Path.IsPathRooted</c> throws for invalid characters (a .NET Framework host).</summary>
        [NetFrameworkFact]
        public void BrokenLine_IncludePathInvalid_OnlyLineDropped()
            => AssertKind("#include \"a|b.vh\"", XsDirectiveErrorKind.IncludePathInvalid, "XS9003");

        [Fact]
        public void BrokenLine_IncludeNotFound_OnlyLineDropped()
        {
            var folder = NewFolder();
            try
            {
                const string line = "#include \"oi238_missing.vh\"";
                var text = "#define A\r\n" + line + "\r\n" + Body;
                AssertOnlyLineDropped(text, line, Path.Combine(folder, "a.prg"), Vo(), XsDirectiveErrorKind.IncludeNotFound, "XS9003", dropped: false);
                var tree = ParseNative(text, Vo(), Path.Combine(folder, "a.prg"));
                Assert.Contains("oi238_missing.vh", tree.GetParseDiagnostics().Single().GetMessage());
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        [Fact]
        public void BrokenLine_IncludeUnreadable_OnlyLineDropped()
        {
            var folder = NewFolder();
            try
            {
                var include = Path.Combine(folder, "locked.vh");
                File.WriteAllText(include, "#define B\r\n");
                const string line = "#include \"locked.vh\"";
                var text = "#define A\r\n" + line + "\r\n" + Body;
                using (new FileStream(include, FileMode.Open, FileAccess.ReadWrite, FileShare.None))
                {
                    AssertOnlyLineDropped(text, line, Path.Combine(folder, "a.prg"), Vo(), XsDirectiveErrorKind.IncludeUnreadable, "XS9003", dropped: false);
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        [Fact]
        public void BrokenLine_InIncludeFile_OnlyLineDropped()
        {
            var folder = NewFolder();
            try
            {
                // the include's line 2 is broken; its define on line 3 still counts: as in the same include without the line
                File.WriteAllText(Path.Combine(folder, "inc.vh"), "// include\r\n#line\r\n#define A\r\n");
                File.WriteAllText(Path.Combine(folder, "in2.vh"), "// include\r\n\r\n#define A\r\n");
                const string line = "#include \"inc.vh\"";
                var text = line + "\r\n" + Body;
                var path = Path.Combine(folder, "a.prg");
                AssertOnlyLineDropped(text, line, path, Vo(), XsDirectiveErrorKind.InIncludeFile, "XS9152", withoutText: text.Replace("inc.vh", "in2.vh"));
                Native(text, Vo(), path, out var lex);
                Assert.Equal(2, Errors(lex).Single().IncludeLine);
                Assert.Contains("line 2", ParseNative(text, Vo(), path).GetParseDiagnostics().Single().GetMessage());
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// A broken line in a nested include: reported once, on the document's <c>#include</c> line, with the line of the outer
        /// include's <c>#include</c>; the same after the native include cache took the include (second lex).
        /// </summary>
        [Fact]
        public void BrokenLine_InInclude_ReportedOnIncludeLine()
        {
            var folder = NewFolder();
            try
            {
                File.WriteAllText(Path.Combine(folder, "inner.vh"), "#define A\r\n// x\r\n#pragma warnings ( pop\r\n#define C\r\n");
                File.WriteAllText(Path.Combine(folder, "outer.vh"), "// outer\r\n// outer\r\n#include \"inner.vh\"\r\n");
                const string line = "#include \"outer.vh\"";
                var text = "// doc\r\n" + line + "\r\n" + Body;
                var path = Path.Combine(folder, "a.prg");
                for (int run = 0; run < 2; run++)
                {
                    var tokens = Native(text, Vo(), path, out var lex);
                    Assert.Equal("native:cond", XsLexRoutes.Name(lex.Route));
                    var error = Assert.Single(Errors(lex));
                    Assert.Equal(XsDirectiveErrorKind.InIncludeFile, error.Kind);
                    Assert.Equal(text.IndexOf(line, StringComparison.Ordinal), error.Position);
                    Assert.Equal(3, error.IncludeLine);
                    Assert.True(lex.DroppedDirectives > 0);
                    Assert.Equal(Disabled(Native(Blank(text, line).Replace("//" + new string(' ', line.Length - 2), "#define A" + new string(' ', line.Length - 9)), Vo(), path, out _)),
                        Disabled(tokens));
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>A broken line inside a false block: no diagnostic, and the result is that of the text without it.</summary>
        [Fact]
        public void BrokenLine_Inactive_Silent()
        {
            var folder = NewFolder();
            try
            {
                var lines = new[] { "#line", "#line // c", "#pragma warnings ( pop", "#line 5 \"x.prg\"", "#include \"oi238_missing.vh\"", "#pragma options ( pop" };
                var path = Path.Combine(folder, "a.prg");
                foreach (var udc in new[] { false, true })
                {
                    var head = (udc ? "#command FOO => x := 1\r\n" : "") + "#define A\r\n#ifdef NOPE\r\n" + string.Join("\r\n", lines) + "\r\n#endif\r\n";
                    var text = head + Body;
                    var tokens = Native(text, Vo(), path, out var lex);
                    Assert.Equal(udc ? "native:pp(udc)" : "native:cond", XsLexRoutes.Display(lex.Route, lex.Reason));
                    Assert.False(lex.PreprocessorFailed);
                    Assert.Empty(Errors(lex));
                    // the malformed #pragma lines make today's preprocessor throw also when inactive: dropped silently
                    Assert.True(lex.DroppedDirectives > 0);
                    // a directive line in a false block stays a preprocessor line (never disabled text), as on today's path
                    foreach (var line in lines)
                    {
                        AssertPreprocessorLine(tokens, text.IndexOf(line, StringComparison.Ordinal));
                    }
                    // the blocks after them: as without the lines (A is defined)
                    var without = Native("#define A\r\n" + Body, Vo(), path, out _);
                    Assert.Equal(Disabled(without).Select(s => (s.Start + head.Length - "#define A\r\n".Length, s.Length)), Disabled(tokens));
                    Assert.Empty(ParseNative(text, Vo(), path).GetParseDiagnostics());
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// A broken line in the standard header: no document diagnostic, the header still applies (its define after the line decides
        /// the file's blocks), and the broken line is traced.
        /// </summary>
        [Fact]
        public void BrokenLine_InStandardHeader_TracedHeaderApplies()
        {
            var folder = NewFolder();
            var listener = new RecordingListener();
            Trace.Listeners.Add(listener);
            try
            {
                var header = Path.Combine(folder, "hdr.xh");
                File.WriteAllText(header, "#line\r\n#define A\r\n#pragma warnings ( pop\r\n");
                var options = MapValues("dialect:VO", "stddefs:" + header);
                var path = Path.Combine(folder, "a.prg");
                var tokens = Native(Body, options, path, out var lex);
                Assert.Equal("native:cond", XsLexRoutes.Display(lex.Route, lex.Reason));
                Assert.Empty(Errors(lex));
                Assert.True(lex.DroppedDirectives > 0);
                Assert.Contains(lex.IncludeFiles, f => string.Equals(f, header, StringComparison.OrdinalIgnoreCase));
                Assert.Equal(Disabled(Native("#define A\r\n" + Body, Vo(noStdDef: true), path, out _)).Count, Disabled(tokens).Count);
                // A is defined: the #else and #ifndef branches are disabled
                Assert.DoesNotContain(Trivia(tokens), t => t.Kind == XsSyntaxKind.DisabledTextTrivia && Body.Substring(t.Start, t.Length).Contains("LOCAL x"));
                Assert.Contains(Trivia(tokens), t => t.Kind == XsSyntaxKind.DisabledTextTrivia && Body.Substring(t.Start, t.Length).Contains("LOCAL y"));
                Assert.Empty(ParseNative(Body, options, path).GetParseDiagnostics());
                Assert.Contains(listener.Messages, m => m.Contains(folder) && m.Contains("invalid directive"));
            }
            finally
            {
                Trace.Listeners.Remove(listener);
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// A broken line in a file that takes route <c>native:pp</c> (a UDC file) is neutralized before today's
        /// preprocessor sees it: the preprocessor does not throw, only the line is dropped.
        /// </summary>
        [Theory]
        [InlineData("#line", (int)XsDirectiveErrorKind.LineWithoutNumber, "XS1576", true)]
        [InlineData("#line 5 \"x.prg\"", (int)XsDirectiveErrorKind.LineWithFileName, "XS9150", true)]
        [InlineData("#pragma warnings ( pop", (int)XsDirectiveErrorKind.PragmaWarningsMalformed, "XS9151", true)]
        [InlineData("#include \"oi238_missing.vh\"", (int)XsDirectiveErrorKind.IncludeNotFound, "XS9003", false)]
        public void BrokenLine_InUdcFile_OnlyLineDropped(string line, int kind, string id, bool dropped)
        {
            var folder = NewFolder();
            try
            {
                var text = "#command FOO => x := 1\r\n#define A\r\n" + line + "\r\n" + Body;
                var path = Path.Combine(folder, "a.prg");
                AssertOnlyLineDropped(text, line, path, Vo(), (XsDirectiveErrorKind)kind, id, "native:pp(udc)", dropped);
                // the file's own rules are built as without the line (the rule-set run of the preprocessor does not throw either)
                var tree = ParseNative(text, Vo(), path);
                Assert.Null(tree.UdcRulesFailure);
                Assert.True(tree.UdcOracle!.IsCommandWord("FOO", text.Length));
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// On <c>native:pp</c> the preprocessor's includes are lexed by the native lexer
        /// services, which neutralize a broken line of the include: only that line is dropped, and it is reported on the document's
        /// <c>#include</c> line with its line in the include; a cold run and a run on the include cache alike.
        /// </summary>
        [Fact]
        public void BrokenLine_InInclude_NativePp_OnlyLineDropped()
        {
            var folder = NewFolder();
            try
            {
                foreach (var broken in new[] { "#line", "#pragma warnings ( pop", "#line 5 \"x.prg\"" })
                {
                    var id = Guid.NewGuid().ToString("N");
                    var name = "inc" + id + ".vh";
                    var clean = "cln" + id + ".vh";     // the same length: the text without the broken include has the same positions
                    File.WriteAllText(Path.Combine(folder, name), "// include\r\n" + broken + "\r\n#define A\r\n");
                    File.WriteAllText(Path.Combine(folder, clean), "// include\r\n\r\n#define A\r\n");
                    var line = "#include \"" + name + "\"";
                    var text = "#command FOO => x := 1\r\n" + line + "\r\n" + Body;
                    var path = Path.Combine(folder, "a.prg");
                    for (int run = 0; run < 2; run++)
                    {
                        AssertOnlyLineDropped(text, line, path, Vo(), XsDirectiveErrorKind.InIncludeFile, "XS9152", "native:pp(udc)",
                            withoutText: text.Replace(name, clean));
                        Native(text, Vo(), path, out var lex);
                        Assert.Equal(2, Errors(lex).Single().IncludeLine);
                        Assert.Empty(lex.DroppedLines.IsDefault ? ImmutableArray<TextSpan>.Empty : lex.DroppedLines);
                        Assert.Equal(0, lex.HeaderDroppedDirectives);
                        Assert.Contains("line 2", ParseNative(text, Vo(), path).GetParseDiagnostics().Single().GetMessage());
                    }
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// A broken line in a nested include on <c>native:pp</c>: reported once, on the document's <c>#include</c> line, with the line of
        /// the outer include's <c>#include</c> (as on <c>native:cond</c>, <see cref="BrokenLine_InInclude_ReportedOnIncludeLine"/>).
        /// </summary>
        [Fact]
        public void BrokenLine_InNestedInclude_NativePp_ReportedOnIncludeLine()
        {
            var folder = NewFolder();
            try
            {
                File.WriteAllText(Path.Combine(folder, "inner.vh"), "#define A\r\n// x\r\n#pragma warnings ( pop\r\n#define C\r\n");
                File.WriteAllText(Path.Combine(folder, "other.vh"), "#define D\r\n");
                File.WriteAllText(Path.Combine(folder, "outer.vh"), "// outer\r\n#include \"other.vh\"\r\n#include \"inner.vh\"\r\n");
                const string line = "#include \"outer.vh\"";
                var text = "#command FOO => x := 1\r\n// doc\r\n#include \"other.vh\"\r\n" + line + "\r\n" + Body;
                var path = Path.Combine(folder, "a.prg");
                for (int run = 0; run < 2; run++)
                {
                    var tokens = Native(text, Vo(), path, out var lex);
                    Assert.Equal("native:pp(udc)", XsLexRoutes.Display(lex.Route, lex.Reason));
                    Assert.False(lex.PreprocessorFailed);
                    var error = Assert.Single(Errors(lex));
                    Assert.Equal(XsDirectiveErrorKind.InIncludeFile, error.Kind);
                    Assert.Equal(text.IndexOf(line, StringComparison.Ordinal), error.Position);
                    Assert.Equal(3, error.IncludeLine);
                    Assert.True(lex.DroppedDirectives > 0);
                    // A (defined in inner.vh, after its broken line) decides the blocks
                    Assert.Contains(Trivia(tokens), t => t.Kind == XsSyntaxKind.DisabledTextTrivia && text.Substring(t.Start, t.Length).Contains("LOCAL y"));
                    Assert.DoesNotContain(Trivia(tokens), t => t.Kind == XsSyntaxKind.DisabledTextTrivia && text.Substring(t.Start, t.Length).Contains("LOCAL x"));
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// An exception of the include diagnostics on <c>native:pp</c> (<see cref="XsNativeLexerServices.IncludeErrors"/>,
        /// <see cref="XsNativeLexerServices.TraceHeader"/>, forced by <see cref="XsNativeLexerServices.DiagnosticsFaultForTests"/>) does
        /// not fail the file: it is lexed and parsed as without the fault, only without the diagnostics that need the failed part (a
        /// failed IncludeErrors: no error on the <c>#include</c> line; a failed TraceHeader: the include error is still reported).
        /// </summary>
        [Theory]
        [InlineData("IncludeErrors")]
        [InlineData("TraceHeader")]
        public void BrokenLine_InInclude_NativePp_DiagnosticsFault_FileStillLexed(string faulty)
        {
            var folder = NewFolder();
            try
            {
                var id = Guid.NewGuid().ToString("N");
                var name = "inc" + id + ".vh";
                var clean = "cln" + id + ".vh";
                File.WriteAllText(Path.Combine(folder, name), "// include\r\n#line\r\n#define A\r\n");
                File.WriteAllText(Path.Combine(folder, clean), "// include\r\n\r\n#define A\r\n");
                var line = "#include \"" + name + "\"";
                var text = "#command FOO => x := 1\r\n" + line + "\r\n" + Body;
                var path = Path.Combine(folder, "a.prg");
                var expected = Disabled(Native(text.Replace(name, clean), Vo(), path, out _));
                bool includeErrors = faulty == "IncludeErrors";
                int faults = 0;
                XsNativeLexerServices.DiagnosticsFaultForTests = method =>
                {
                    if (method == faulty)
                    {
                        faults++;
                        throw new InvalidOperationException("forced diagnostics fault");
                    }
                };
                try
                {
                    var tokens = Native(text, Vo(), path, out var lex);
                    Assert.Equal("native:pp(udc)", XsLexRoutes.Display(lex.Route, lex.Reason));
                    Assert.False(lex.PreprocessorFailed);
                    Assert.Equal(expected, Disabled(tokens));
                    Assert.NotEmpty(Disabled(tokens));
                    var diagnostics = ParseNative(text, Vo(), path).GetParseDiagnostics();
                    if (includeErrors)
                    {
                        Assert.Empty(Errors(lex));
                        Assert.Empty(diagnostics);
                    }
                    else
                    {
                        Assert.Equal(XsDirectiveErrorKind.InIncludeFile, Assert.Single(Errors(lex)).Kind);
                        Assert.Equal("XS9152", Assert.Single(diagnostics).Id);
                    }
                }
                finally
                {
                    XsNativeLexerServices.DiagnosticsFaultForTests = null;
                }
                Assert.True(faults >= 2, "faults " + faults);    // the lex and the parse (a run again without the include cache faults once more)
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// A broken line in the standard header of a file on <c>native:pp</c>: the preprocessor's header run goes through the native
        /// lexer services, so the header applies, the document has no diagnostic and the line is traced only.
        /// </summary>
        [Fact]
        public void BrokenLine_InStandardHeader_NativePp_TracedHeaderApplies()
        {
            var folder = NewFolder();
            var listener = new RecordingListener();
            Trace.Listeners.Add(listener);
            try
            {
                var header = Path.Combine(folder, "hdr.xh");
                File.WriteAllText(header, "#line\r\n#define A\r\n#pragma warnings ( pop\r\n");
                var options = MapValues("dialect:VO", "stddefs:" + header);
                var path = Path.Combine(folder, "a.prg");
                var text = "#command FOO => x := 1\r\n" + Body;
                var tokens = Native(text, options, path, out var lex);
                Assert.Equal("native:pp(udc)", XsLexRoutes.Display(lex.Route, lex.Reason));
                Assert.False(lex.PreprocessorFailed);
                Assert.Empty(Errors(lex));
                Assert.True(lex.DroppedDirectives > 0);
                Assert.Equal(lex.DroppedDirectives, lex.HeaderDroppedDirectives);
                Assert.Contains(lex.IncludeFiles, f => string.Equals(f, header, StringComparison.OrdinalIgnoreCase));
                // A is defined by the header: the #else and #ifndef branches are disabled
                Assert.DoesNotContain(Trivia(tokens), t => t.Kind == XsSyntaxKind.DisabledTextTrivia && text.Substring(t.Start, t.Length).Contains("LOCAL x"));
                Assert.Contains(Trivia(tokens), t => t.Kind == XsSyntaxKind.DisabledTextTrivia && text.Substring(t.Start, t.Length).Contains("LOCAL y"));
                Assert.Empty(ParseNative(text, options, path).GetParseDiagnostics());
                Assert.Contains(listener.Messages, m => m.Contains(folder) && m.Contains("invalid directive"));
            }
            finally
            {
                Trace.Listeners.Remove(listener);
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>An include that is not found changes nothing but the diagnostic: the tokens are those of the switch off.</summary>
        [Fact]
        public void IncludeNotFound_SquiggleOnly()
        {
            var folder = NewFolder();
            try
            {
                var path = Path.Combine(folder, "a.prg");
                foreach (var udc in new[] { false, true })
                {
                    var text = (udc ? "#command FOO => x := 1\r\n" : "") + "#define A\r\n#include \"oi238_missing.vh\"\r\n" + Body;
                    Assert.Null(LexParity.CompareFile(text, Vo(), path, out _));
                    var antlr = XsLex.File(text, Vo(), path, XsLexerKind.Antlr, collectDirectives: true, out var off);
                    var tokens = Native(text, Vo(), path, out var lex);
                    Assert.Null(LexParity.CompareTokens(antlr, tokens));
                    Assert.Equal(0, lex.DroppedDirectives);
                    Assert.Equal(XsDirectiveErrorKind.IncludeNotFound, Assert.Single(Errors(lex)).Kind);
                    Assert.Empty(Errors(off));
                    Assert.Equal("XS9003", Assert.Single(ParseNative(text, Vo(), path).GetParseDiagnostics()).Id);
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>The switch off keeps today's behaviour: the preprocessor throws on the line and the whole file loses its preprocessing.</summary>
        [Fact]
        public void SwitchOff_Unchanged()
        {
            var folder = NewFolder();
            try
            {
                var path = Path.Combine(folder, "a.prg");
                foreach (var line in new[] { "#line", "#pragma warnings ( pop" })
                {
                    var text = "#define A\r\n" + line + "\r\n" + Body;
                    var tokens = XsLex.File(text, Vo(), path, XsLexerKind.Antlr, collectDirectives: true, out var lex);
                    Assert.Equal("antlr:off", XsLexRoutes.Name(lex.Route));
                    Assert.True(lex.PreprocessorFailed);
                    Assert.Empty(Disabled(tokens));
                    Assert.Empty(Errors(lex));
                    Assert.Equal(0, lex.DroppedDirectives);
                    var doc = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "VO", VsValues = new[] { "dialect:VO" }, SourcePath = path, NativeLexer = false });
                    Assert.DoesNotContain(doc.Tree.GetParseDiagnostics(), d => d.Id is "XS1576" or "XS9150" or "XS9151" or "XS9152" or "XS9003");
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>An incremental reparse of an edit above the broken line keeps its diagnostic, moved with the text.</summary>
        [Fact]
        public void BrokenLine_IncrementalEdit_DiagnosticMoves()
        {
            var folder = NewFolder();
            try
            {
                const string line = "#line";
                var text = "FUNCTION G() AS VOID\r\n    LOCAL y := 2 AS INT\r\n    RETURN\r\nFUNCTION H() AS VOID\r\n    RETURN\r\n" + line + "\r\n";
                var tree = ParseNative(text, Vo(), Path.Combine(folder, "a.prg"));
                var before = Assert.Single(tree.GetParseDiagnostics()).Location.SourceSpan;
                const string inserted = " + 40";
                int edit = text.IndexOf("2 AS INT", StringComparison.Ordinal) + 1;
                var newText = tree.Text.WithChanges(new TextChange(new TextSpan(edit, 0), inserted));
                var next = tree.ParseIncremental(newText);
                Assert.True(next.LastParseWasIncremental, next.LastReparseOutcome.ToString());
                var after = Assert.Single(next.GetParseDiagnostics()).Location.SourceSpan;
                Assert.Equal(before.Start + inserted.Length, after.Start);
                Assert.Equal(before.Length, after.Length);
                Assert.Equal(line, newText.ToString(after));
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// The parity gate counts a file with a dropped line under its own cause, verified against today's lex of the text with the line
        /// blanked, and only such a file.
        /// </summary>
        [Fact]
        public void LexParity_BrokenDirective_OwnCause()
        {
            var options = LexParity.OptionsFor("VO", null, noStdDef: false);
            foreach (var line in new[] { "#line", "#pragma warnings ( pop", "#line 5 \"x.prg\"" })
            {
                foreach (var inactive in new[] { false, true })
                {
                    var text = "#define A\r\n" + (inactive ? "#ifdef NOPE\r\n" + line + "\r\n#endif\r\n" : line + "\r\n") + Body;
                    var r = LexParity.CheckFile(text, options, "", sliceEveryLines: 1);
                    Assert.True(r.File == null, line + ": " + r.File);
                    // today's preprocessor throws on an active #line or any malformed #pragma: that difference is the cause; #line n "file"
                    // and an inactive #line do not change today's result
                    bool throws = line.StartsWith("#pragma", StringComparison.Ordinal) || (line == "#line" && !inactive);
                    Assert.Equal(throws ? LexParity.BrokenDirectiveCause.Verified : LexParity.BrokenDirectiveCause.None, r.BrokenDirective);
                }
            }
            var notFound = LexParity.CheckFile("#define A\r\n#include \"oi238_missing.vh\"\r\n" + Body, options, "", sliceEveryLines: 1);
            Assert.Null(notFound.File);
            Assert.Equal(LexParity.BrokenDirectiveCause.None, notFound.BrokenDirective);
        }

        /// <summary>
        /// In a file that also has a dropped line, a difference outside that line is still reported (today's side lexed from a
        /// text that differs elsewhere: a changed define, so another block is excluded), and one inside the line is not.
        /// </summary>
        [Fact]
        public void LexParity_BrokenDirective_OtherDifferenceReported()
        {
            var options = LexParity.OptionsFor("VO", null, noStdDef: false);
            var text = "#define A\r\n#line\r\n" + Body;
            var tokens = Native(text, options, "", out var lex);
            Assert.Single(lex.DroppedLines);
            // the same text: equal
            Assert.Null(LexParity.CompareBlanked(text, text, options, "", tokens, lex));
            // another broken text of the same length on the same line: still equal (the line itself is left out)
            Assert.Null(LexParity.CompareBlanked(text, text.Replace("#line", "#lone"), options, "", tokens, lex));
            // a difference outside the line: reported
            var other = text.Replace("#define A\r\n", "#define B\r\n");
            Assert.NotNull(LexParity.CompareBlanked(text, other, options, "", tokens, lex));
            var outsideToken = text.Replace("LOCAL x := 1", "LOCAL x := 7");
            Assert.NotNull(LexParity.CompareBlanked(text, outsideToken, options, "", tokens, lex));
        }

        /// <summary>A broken line in the standard header excuses nothing in the document: the difference is reported.</summary>
        [Fact]
        public void LexParity_BrokenHeaderLine_NotExcused()
        {
            var folder = NewFolder();
            try
            {
                var header = Path.Combine(folder, "hdr.xh");
                File.WriteAllText(header, "#line\r\n#define A\r\n");
                var options = MapValues("dialect:VO", "stddefs:" + header);
                var path = Path.Combine(folder, "a.prg");
                // the document has its own broken line too: still not excused
                foreach (var text in new[] { Body, "#line\r\n" + Body })
                {
                    var difference = LexParity.CompareFile(text, options, path, out _, out _, out var cause);
                    Assert.NotNull(difference);
                    Assert.Equal(LexParity.BrokenDirectiveCause.None, cause);
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        private sealed class RecordingListener : TraceListener
        {
            private readonly List<string> _messages = new List<string>();

            internal IReadOnlyList<string> Messages
            {
                get
                {
                    lock (_messages)
                    {
                        return _messages.ToList();
                    }
                }
            }

            public override void Write(string? message) => Add(message);

            public override void WriteLine(string? message) => Add(message);

            public override void TraceEvent(TraceEventCache? eventCache, string source, TraceEventType eventType, int id, string? format, params object?[]? args)
                => Add(args == null || format == null ? format : string.Format(format, args));

            private void Add(string? message)
            {
                if (message != null)
                {
                    lock (_messages)
                    {
                        _messages.Add(message);
                    }
                }
            }
        }
    }

    /// <summary>A fact that runs only on .NET Framework, where <c>Path.IsPathRooted</c> throws for invalid path characters.</summary>
    public sealed class NetFrameworkFactAttribute : FactAttribute
    {
        public NetFrameworkFactAttribute()
        {
            if (!RuntimeInformation.FrameworkDescription.StartsWith(".NET Framework", StringComparison.Ordinal))
            {
                Skip = "needs a .NET Framework host: Path.IsPathRooted does not throw for invalid characters on .NET Core";
            }
        }
    }
}
