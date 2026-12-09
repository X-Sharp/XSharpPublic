//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The directive starts and the memvar table that the green builder and <see cref="XsNativeMemvars"/> take from
    /// the native token arrays equal those of <c>XsTokenAdapter.LexFile</c>. The per-file routing of <see cref="XsLex.File"/>,
    /// its counters and the internal-failure fallback. In <see cref="HeaderCacheCollection"/>: a test clears the header cache, and
    /// the route counters are process-wide.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public class NativeLexFileTests
    {
        private const string DefineOnly = "#define A 1\r\n#region R\r\nx := __VO2__\r\n#endregion\r\n#pragma warnings(165, off)\r\n";

        private static string FoxFixtureFolder => Path.Combine(CorpusFiles.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Tests", "FoxFixtures");

        /// <summary>The IDE fixtures (dialect from their first line) and the FoxPro fixtures (their project's options), optionally with nostddefs+.</summary>
        private static IEnumerable<(string Path, XSharpParseOptions Options)> Fixtures(bool noStdDef)
        {
            var extra = noStdDef ? new[] { "nostddefs+" } : Array.Empty<string>();
            foreach (var path in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal))
            {
                yield return (path, XsIdeAdapter.ParseOptionsFor(IdeGoldenTests.DialectOf(path), extra));
            }
            foreach (var file in ExternalCorpus.Files(FoxFixtureFolder))
            {
                yield return (file.Path, XsIdeAdapter.ParseOptionsFor(file.Dialect, file.Options.Concat(extra).ToList()));
            }
        }

        private static IEnumerable<(string Path, XSharpParseOptions Options)> AllFixtures()
            => Fixtures(noStdDef: false).Concat(Fixtures(noStdDef: true));

        /// <summary>The headers of <see cref="RouteOf_Stage2_Table"/> by name.</summary>
        private static XsHeaderInfo? HeaderNamed(string name)
        {
            var none = ImmutableArray<string>.Empty;
            switch (name)
            {
                case "none":
                    return null;
                case "clean":
                    return new XsHeaderInfo(none, definesAfter: XsDefineState.Initial(XsIdeAdapter.ParseOptionsFor("VO"), "a.prg"));
                case "failed":
                    return new XsHeaderInfo(none, failed: true);
                case "pragma":
                    // a pragma flag without the collected list (the header's native pass stopped)
                    return new XsHeaderInfo(none, hasPragmaOptions: true);
                case "pragmas":
                    // collected natively
                    return new XsHeaderInfo(none, hasPragmaOptions: true,
                        pragmas: ImmutableArray.Create(new XsPragmaOption(1, Pragmastate.On, CompilerOption.MemVars)),
                        definesAfter: XsDefineState.Initial(XsIdeAdapter.ParseOptionsFor("VO"), "a.prg"));
                case "ifexpr":
                    return new XsHeaderInfo(none, passRoute: XsLexRoute.AntlrIfExpression);
                case "open":
                    return new XsHeaderInfo(none, passRoute: XsLexRoute.AntlrIncludeText, leavesBlocksOpen: true);
                default:
                    throw new ArgumentException(name);
            }
        }

        /// <summary>
        /// Routing: a UDC and <c>#text</c> take today's path, then a failed header or one with pragma options
        /// that were not collected (or open blocks); a file without <c>#if</c> family, <c>#undef</c>, <c>#include</c>, <c>#line</c> or
        /// <c>#pragma</c> is native, one with them runs the conditionals pass (<c>native:cond</c>) unless the header's own pass
        /// stopped. Messages and <c>#nullable</c> are native. <c>#pragma options</c> in the file and a header's collected
        /// pragmas ("pragmas") stay native.
        /// </summary>
        [Theory]
        [InlineData((int)XsPpFlags.None, "none", "native")]
        [InlineData((int)XsPpFlags.None, "clean", "native")]
        [InlineData((int)XsPpFlags.Udc, "none", "antlr:udc")]
        [InlineData((int)XsPpFlags.Text, "none", "antlr:text")]
        [InlineData((int)XsPpFlags.PragmaOptions, "none", "native:cond")]
        [InlineData((int)XsPpFlags.PragmaOptions, "clean", "native:cond")]
        [InlineData((int)XsPpFlags.PragmaOptions, "ifexpr", "antlr:ifexpr")]
        [InlineData((int)XsPpFlags.Include, "none", "native:cond")]
        [InlineData((int)XsPpFlags.Conditional, "none", "native:cond")]
        [InlineData((int)XsPpFlags.Undef, "none", "native:cond")]
        [InlineData((int)XsPpFlags.Conditional, "clean", "native:cond")]
        [InlineData((int)XsPpFlags.Message, "none", "native")]
        [InlineData((int)XsPpFlags.Line, "clean", "native:cond")]
        [InlineData((int)XsPpFlags.Line, "none", "native:cond")]
        [InlineData((int)XsPpFlags.Line, "ifexpr", "antlr:ifexpr")]
        [InlineData((int)XsPpFlags.Nullable, "none", "native")]
        [InlineData((int)XsPpFlags.Define, "none", "native")]
        [InlineData((int)XsPpFlags.Region, "none", "native")]
        [InlineData((int)XsPpFlags.PragmaOther, "none", "native:cond")]
        [InlineData((int)XsPpFlags.PragmaOther, "ifexpr", "antlr:ifexpr")]
        [InlineData((int)XsPpFlags.Macro, "none", "native")]
        [InlineData((int)(XsPpFlags.Udc | XsPpFlags.Conditional), "none", "antlr:udc")]
        [InlineData((int)(XsPpFlags.Text | XsPpFlags.Include), "none", "antlr:text")]
        [InlineData((int)(XsPpFlags.PragmaOptions | XsPpFlags.Conditional), "none", "native:cond")]
        [InlineData((int)(XsPpFlags.Message | XsPpFlags.Conditional | XsPpFlags.Line), "clean", "native:cond")]
        [InlineData((int)(XsPpFlags.Define | XsPpFlags.Macro | XsPpFlags.Any), "clean", "native")]
        [InlineData((int)XsPpFlags.None, "failed", "antlr:headerfailed")]
        [InlineData((int)XsPpFlags.Conditional, "failed", "antlr:headerfailed")]
        [InlineData((int)XsPpFlags.Udc, "failed", "antlr:udc")]
        [InlineData((int)(XsPpFlags.Macro | XsPpFlags.Any), "pragma", "antlr:headerpragma")]
        [InlineData((int)XsPpFlags.Include, "pragma", "antlr:headerpragma")]
        [InlineData((int)XsPpFlags.PragmaOptions, "pragma", "antlr:headerpragma")]
        [InlineData((int)XsPpFlags.None, "pragmas", "native")]
        [InlineData((int)(XsPpFlags.Macro | XsPpFlags.Any), "pragmas", "native")]
        [InlineData((int)XsPpFlags.Conditional, "pragmas", "native:cond")]
        [InlineData((int)XsPpFlags.PragmaOptions, "pragmas", "native:cond")]
        [InlineData((int)XsPpFlags.None, "ifexpr", "native")]
        [InlineData((int)XsPpFlags.Define, "ifexpr", "native")]
        [InlineData((int)XsPpFlags.Conditional, "ifexpr", "antlr:ifexpr")]
        [InlineData((int)XsPpFlags.None, "open", "antlr:includetext")]
        [InlineData((int)XsPpFlags.Conditional, "open", "antlr:includetext")]
        public void RouteOf_Stage2_Table(int flags, string header, string expected)
        {
            Assert.Equal(expected, XsLexRoutes.Name(XsLex.RouteOf((XsPpFlags)flags, HeaderNamed(header))));
        }

        [Fact]
        public void Routes_NamesAndIsNative()
        {
            var expected = new Dictionary<XsLexRoute, string>
            {
                [XsLexRoute.Native] = "native",
                [XsLexRoute.AntlrOff] = "antlr:off",
                [XsLexRoute.AntlrConditional] = "antlr:cond",
                [XsLexRoute.AntlrUndef] = "antlr:undef",
                [XsLexRoute.AntlrInclude] = "antlr:include",
                [XsLexRoute.AntlrUdc] = "antlr:udc",
                [XsLexRoute.AntlrText] = "antlr:text",
                [XsLexRoute.AntlrPragmaOptions] = "antlr:pragma",
                [XsLexRoute.AntlrDirective] = "antlr:directive",
                [XsLexRoute.AntlrHeaderPragma] = "antlr:headerpragma",
                [XsLexRoute.AntlrHeaderFailed] = "antlr:headerfailed",
                [XsLexRoute.AntlrInternalFailure] = "antlr:failure",
                [XsLexRoute.NativeConditionals] = "native:cond",
                [XsLexRoute.AntlrIfExpression] = "antlr:ifexpr",
                [XsLexRoute.AntlrVolatileMacro] = "antlr:volatile",
                [XsLexRoute.AntlrIncludeText] = "antlr:includetext",
                [XsLexRoute.NativePreprocessor] = "native:pp",
            };
            Assert.Equal(Enum.GetValues(typeof(XsLexRoute)).Length, expected.Count);
            Assert.Equal(expected.Count, XsLexRoutes.Count);
            foreach (var pair in expected)
            {
                Assert.Equal(pair.Value, XsLexRoutes.Name(pair.Key));
                Assert.Equal(pair.Key == XsLexRoute.Native || pair.Key == XsLexRoute.NativeConditionals || pair.Key == XsLexRoute.NativePreprocessor,
                    XsLexRoutes.IsNative(pair.Key));
                // the display name is the name, except for native:pp, which shows its reason
                Assert.Equal(pair.Key == XsLexRoute.NativePreprocessor ? "native:pp(udc)" : pair.Value, XsLexRoutes.Display(pair.Key, XsLexRoute.AntlrUdc));
            }
            Assert.Equal("native", XsLexRoutes.Display(XsLexRoute.Native, XsLexRoute.Native));
            Assert.Equal("native:pp(udc)", XsLexRoutes.Display(XsLexRoute.NativePreprocessor, XsLexRoute.AntlrUdc));
            Assert.Equal("native:pp(ifexpr)", XsLexRoutes.Display(XsLexRoute.NativePreprocessor, XsLexRoute.AntlrIfExpression));
            Assert.Equal("native:pp(headerfailed)", XsLexRoutes.Display(XsLexRoute.NativePreprocessor, XsLexRoute.AntlrHeaderFailed));
        }

        /// <summary>
        /// The counters are process-wide and every parse counts (XsSyntaxTree and the Ide entry points lex through XsLex.File): the
        /// sums are checked as lower bounds. Reset is checked for 0: this collection runs alone (DisableParallelization), so nothing
        /// lexes in between. The tests that read a counter before and after (here, NativeSwitchTests) share this collection, so no
        /// Reset runs between their reads.
        /// </summary>
        [Fact]
        public void Counters_SumNativeAndAntlr()
        {
            int native = XsLexCounters.Native;
            int antlr = XsLexCounters.Antlr;
            int off = XsLexCounters.Get(XsLexRoute.AntlrOff);
            int udc = XsLexCounters.Get(XsLexRoute.AntlrUdc);
            XsLexCounters.Count(XsLexRoute.Native);
            XsLexCounters.Count(XsLexRoute.NativeConditionals);
            XsLexCounters.Count(XsLexRoute.AntlrOff);
            XsLexCounters.Count(XsLexRoute.AntlrUdc);
            XsLexCounters.Count(XsLexRoute.AntlrUdc);
            Assert.True(XsLexCounters.Native >= native + 2);
            Assert.True(XsLexCounters.Antlr >= antlr + 3);
            Assert.True(XsLexCounters.Get(XsLexRoute.AntlrOff) >= off + 1);
            Assert.True(XsLexCounters.Get(XsLexRoute.AntlrUdc) >= udc + 2);
            XsLexCounters.Reset();
            Assert.Equal(0, XsLexCounters.Native);
            Assert.Equal(0, XsLexCounters.Antlr);
            Assert.Equal(0, XsLexCounters.Get(XsLexRoute.AntlrUdc));
            Assert.Equal(0, XsLexCounters.SliceFallbacks);
        }

        /// <summary>The routes the conditionals pass can end with besides <c>native:cond</c>.</summary>
        private static readonly XsLexRoute[] s_passRoutes =
        {
            XsLexRoute.AntlrIfExpression, XsLexRoute.AntlrVolatileMacro, XsLexRoute.AntlrIncludeText, XsLexRoute.AntlrText,
            XsLexRoute.AntlrPragmaOptions,
        };

        /// <summary>
        /// Every fixture, with the standard header and with NoStdDef, lexes on the native path as on today's path
        /// (tokens, disabled spans, outputs); the route is <see cref="XsLex.RouteOf"/>'s, or for <c>native:cond</c> the pass's.
        /// Files with conditionals take the pass, and some of them have disabled text.
        /// </summary>
        [Fact]
        public void File_Stage2_FixturesEqualAntlr()
        {
            int files = 0;
            int native = 0;
            int cond = 0;
            int condWithDisabled = 0;
            foreach (var (path, options) in AllFixtures())
            {
                var text = File.ReadAllText(path);
                var difference = LexParity.CompareFile(text, options, path, out var route, out var reason, out var broken);
                // a fixture with a broken directive line differs on purpose (oi238_broken_directives), only by its cause
                Assert.True(difference == null, path + " (nostddef " + options.NoStdDef + "): " + difference);
                Assert.Equal(IdeGoldenTests.IsBrokenDirectivesFixture(path), broken != LexParity.BrokenDirectiveCause.None);
                var flags = XsNativeLexer.LexThread(text, options).Flags;
                var header = options.NoStdDef ? null : XsHeaderCache.Get(options, XsTokenAdapter.PreprocessorFileName(path));
                var expected = XsLex.RouteOf(flags, header);
                // every reason other than native / native:cond is lexed natively with today's preprocessor (native:pp)
                Assert.True(route == XsLexRoute.NativePreprocessor ? reason != route && !XsLexRoutes.IsNative(reason) : reason == route,
                    path + ": " + XsLexRoutes.Display(route, reason));
                if (expected == XsLexRoute.NativeConditionals)
                {
                    Assert.True(route == XsLexRoute.NativeConditionals || (route == XsLexRoute.NativePreprocessor && s_passRoutes.Contains(reason)),
                        path + ": " + XsLexRoutes.Display(route, reason));
                }
                else
                {
                    Assert.Equal(XsLexRoutes.Name(expected), XsLexRoutes.Name(reason));
                    Assert.Equal(XsLexRoutes.IsNative(expected) ? expected : XsLexRoute.NativePreprocessor, route);
                }
                files++;
                if (XsLexRoutes.IsNative(route))
                {
                    native++;
                }
                if (route == XsLexRoute.NativeConditionals)
                {
                    cond++;
                    var tokens = XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: false, out _);
                    if (tokens.Any(t => HasDisabled(t.LeadingTrivia) || HasDisabled(t.TrailingTrivia)))
                    {
                        condWithDisabled++;
                    }
                }
            }
            Assert.True(files > 100, "fixtures: " + files);
            Assert.True(native > files / 2, "native: " + native + " of " + files);
            Assert.True(cond >= 8, "native:cond: " + cond);
            Assert.True(condWithDisabled >= 4, "native:cond with disabled text: " + condWithDisabled);
        }

        private static bool HasDisabled(LanguageService.CodeAnalysis.GreenNode? trivia)
        {
            if (trivia == null)
            {
                return false;
            }
            int count = trivia.IsList ? trivia.SlotCount : 1;
            for (int k = 0; k < count; k++)
            {
                var element = trivia.IsList ? trivia.GetSlot(k)! : trivia;
                if (element.RawKind == (int)XsSyntaxKind.DisabledTextTrivia)
                {
                    return true;
                }
            }
            return false;
        }

        private static XSharpParseOptions MapValues(params string[] values)
            => XsIdeDocument.MapOptions(new IdeParseOptions { VsValues = values });

        /// <summary>A define of the standard header (here a <c>stddefs:</c> header) decides an <c>#ifdef</c> of the file.</summary>
        [Fact]
        public void File_HeaderDefineUsedInFile_SameAsAntlr()
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-native-file-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                var header = Path.Combine(folder, "hdr.xh");
                File.WriteAllText(header, "#define FROMHDR\r\n");
                var options = MapValues("dialect:VO", "stddefs:" + header);
                var path = Path.Combine(folder, "a.prg");
                const string text = "#ifdef FROMHDR\r\nx\r\n#else\r\ny\r\n#endif\r\n";
                Assert.Null(LexParity.CompareFile(text, options, path, out var route));
                Assert.Equal("native:cond", XsLexRoutes.Name(route));
                XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out var lex);
                Assert.Contains(lex.IncludeFiles, f => string.Equals(f, header, StringComparison.OrdinalIgnoreCase));
                Assert.False(lex.PreprocessorFailed);
                // without the define the other branch is active: the header decides
                var noHeader = MapValues("dialect:VO", "nostddefs+");
                Assert.Null(LexParity.CompareFile(text, noHeader, path, out route));
                Assert.Equal("native:cond", XsLexRoutes.Name(route));
                var with = XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: false, out _);
                var without = XsLex.File(text, noHeader, path, XsLexerKind.Native, collectDirectives: false, out _);
                Assert.NotNull(LexParity.CompareTokens(with, without));
                // NoStdDef with a stddefs: header: the preprocessor still includes it for a file it runs for (initStdDefines)
                var both = MapValues("dialect:VO", "nostddefs+", "stddefs:" + header);
                Assert.Null(LexParity.CompareFile(text, both, path, out route));
                Assert.Equal("native:cond", XsLexRoutes.Name(route));
                Assert.Null(LexParity.CompareTokens(with, XsLex.File(text, both, path, XsLexerKind.Native, collectDirectives: false, out var bothLex)));
                Assert.Contains(bothLex.IncludeFiles, f => string.Equals(f, header, StringComparison.OrdinalIgnoreCase));
                // a file without directives: today's path runs no preprocessor, no header
                Assert.Null(LexParity.CompareFile("x := 1\r\n", both, path, out route));
                Assert.Equal("native", XsLexRoutes.Name(route));
                XsLex.File("x := 1\r\n", both, path, XsLexerKind.Native, collectDirectives: false, out bothLex);
                Assert.Empty(bothLex.IncludeFiles);
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>When a directive shape makes the preprocessor throw (today's path: failed, nothing marked, no includes).</summary>
        private enum Throws
        {
            Never,
            /// <summary>Only on an active line (the handler checks IsActive first).</summary>
            Active,
            /// <summary>Also on an inactive line (doPragmaDirective does not check IsActive).</summary>
            Always,
        }

        /// <summary>
        /// The directive shapes of the parity sweep: the text (one or more lines), whether the
        /// file's lexer flags start the conditionals pass, when the preprocessor throws on it, and whether the pass routes it while
        /// active although it does not throw (<c>#line n "file"</c> renames the input).
        /// </summary>
        private static readonly (string Text, bool Pass, Throws Throws, bool RoutedActive)[] s_directiveShapes =
        {
            ("#error oops", false, Throws.Never, false),
            ("#error", false, Throws.Never, false),
            ("#warning hi", false, Throws.Never, false),
            ("#warning", false, Throws.Never, false),
            ("#stdout hello", false, Throws.Never, false),
            ("#stdout", false, Throws.Never, false),
            ("#nullable enable", false, Throws.Never, false),
            ("#nullable disable warnings", false, Throws.Never, false),
            ("#nullable", false, Throws.Never, false),
            ("#nullable foo", false, Throws.Never, false),
            ("#nullable enable warnings extra", false, Throws.Never, false),
            ("#line 10", true, Throws.Never, false),
            ("#line abc", true, Throws.Never, false),
            ("#line 5 abc", true, Throws.Never, false),
            ("#line 5 \"x.prg\"", true, Throws.Never, true),
            ("#line", true, Throws.Active, false),
            ("#line // c", true, Throws.Active, false),
            ("#pragma warnings(165, off)", true, Throws.Never, false),
            ("#pragma warning(165, off)", true, Throws.Never, false),
            ("#pragma warnings ( 123 , off )", true, Throws.Never, false),
            ("#pragma warnings ( pop )", true, Throws.Never, false),
            ("#pragma warnings ( pop", true, Throws.Always, false),
            ("#pragma warning ( pop", true, Throws.Always, false),
            ("#pragma warnings ( 123 , off", true, Throws.Always, false),
            ("#pragma warnings(123,off", true, Throws.Always, false),
            ("#pragma warnings", true, Throws.Never, false),
            ("#pragma warnings (", true, Throws.Never, false),
            ("#pragma warnings ( 123 ,", true, Throws.Never, false),
            ("#pragma warnings ( 123 off", true, Throws.Never, false),
            ("#pragma warnings ( 123 off x", true, Throws.Never, false),
            ("#pragma warnings ( 1 , 2 , 3", true, Throws.Never, false),
            ("#pragma warnings ( 123 , off ) extra", true, Throws.Never, false),
            ("#pragma warnings disable 1, 2", true, Throws.Never, false),
            ("#pragma warnings disable", true, Throws.Never, false),
            ("#define", false, Throws.Never, false),
            ("#define 123", false, Throws.Never, false),
            ("#define DUPX 1\r\n#define DUPX 1", false, Throws.Never, false),
            ("#define DUPX 1\r\n#define DUPX 2", false, Throws.Never, false),
            ("#define F(x) x", false, Throws.Never, false),
            ("#undef", true, Throws.Never, false),
            ("#undef 123", true, Throws.Never, false),
            ("#region", false, Throws.Never, false),
            ("#endregion", false, Throws.Never, false),
            ("#ifdef", true, Throws.Never, false),
            ("#ifdef 123", true, Throws.Never, false),
            ("#ifndef", true, Throws.Never, false),
            ("#else", true, Throws.Never, false),
            ("#endif", true, Throws.Never, false),
            ("#include", true, Throws.Never, false),
            ("#include 123", true, Throws.Never, false),
            ("=> x", false, Throws.Never, false),
        };

        public static IEnumerable<object[]> DirectiveShapeCases()
        {
            for (int shape = 0; shape < s_directiveShapes.Length; shape++)
            {
                foreach (var active in new[] { true, false })
                {
                    foreach (var location in new[] { "file", "include", "header" })
                    {
                        yield return new object[] { shape, active, location, false };
                        yield return new object[] { shape, active, location, true };
                    }
                }
            }
        }

        /// <summary>
        /// Every directive shape of the sweep (<c>#error</c>, <c>#warning</c>, <c>#stdout</c>,
        /// <c>#nullable</c>, <c>#line</c>, <c>#pragma warning(s)</c>, <c>#define</c>, <c>#undef</c>, <c>#region</c>, <c>#ifdef</c>,
        /// <c>#else</c>, <c>#endif</c>, <c>#include</c>, a UDC separator line), well-formed and malformed, active and inside a false
        /// <c>#ifdef</c>, in the file, in an include and in a <c>stddefs:</c> header, each with and without NoStdDef: the native result
        /// equals a cold run of today's path, and the route is the expected one. A shape on which the preprocessor
        /// throws, and an active <c>#line n "file"</c>, is dropped on the native path (route <c>native:cond</c>, in the header the header
        /// applies): the native lex says so (<see cref="XsFileLex.DroppedDirectives"/>), and only then may the result differ.
        /// </summary>
        [Theory]
        [MemberData(nameof(DirectiveShapeCases))]
        public void File_DirectiveShapes_SameAsAntlr(int shape, bool active, string location, bool noStdDef)
        {
            var (directive, pass, throwsWhen, routedActive) = s_directiveShapes[shape];
            var folder = Path.Combine(Path.GetTempPath(), "xs-native-file-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                var block = active ? directive + "\r\n" : "#ifdef NOPE\r\n" + directive + "\r\n#endif\r\n";
                bool throws = throwsWhen == Throws.Always || (throwsWhen == Throws.Active && active);
                bool dropped = throws || (active && routedActive);
                var path = Path.Combine(folder, "a.prg");
                var cases = new List<(string Text, XSharpParseOptions Options, string Route, bool Dropped)>();
                var std = noStdDef ? new[] { "dialect:VO", "nostddefs+" } : new[] { "dialect:VO" };
                switch (location)
                {
                    case "file":
                        cases.Add((block + "x := 1\r\n", MapValues(std), pass || !active ? "native:cond" : "native", dropped));
                        break;
                    case "include":
                        File.WriteAllText(Path.Combine(folder, "inc.xh"), block);
                        cases.Add(("#include \"inc.xh\"\r\nx := 1\r\n", MapValues(std), "native:cond", dropped));
                        break;
                    default:
                        var header = Path.Combine(folder, "hdr.xh");
                        File.WriteAllText(header, block);
                        var options = noStdDef ? MapValues("dialect:VO", "nostddefs+", "stddefs:" + header) : MapValues("dialect:VO", "stddefs:" + header);
                        // an inactive #ifdef with a non-name pushes a block upstream too (no name check when inactive): the
                        // header leaves it open, every file with the header takes today's path
                        bool leavesOpen = !active && directive == "#ifdef 123";
                        // with NoStdDef today's path runs no preprocessor for a file without directives: no header at all
                        cases.Add(("x := 1\r\n", options,
                            noStdDef ? "native" : leavesOpen ? "native:pp(includetext)" : "native", dropped && !noStdDef));
                        cases.Add(("#ifdef FOO\r\ny := 1\r\n#endif\r\nx := 1\r\n", options,
                            leavesOpen ? "native:pp(includetext)" : "native:cond", dropped));
                        break;
                }
                foreach (var (text, options, route, expectDropped) in cases)
                {
                    LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.ClearIncludeCache();
                    var difference = LexParity.CompareFile(text, options, path, out var actual, out var reason, out var broken);
                    XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out var native);
                    Assert.Equal(expectDropped, native.DroppedDirectives > 0);
                    Assert.Equal(route, XsLexRoutes.Display(actual, reason));
                    // today's path fails where the preprocessor throws; only that difference is excused, by its cause
                    bool differs = throws && expectDropped;
                    switch (location)
                    {
                        case "file":
                            // the file's own line: today's lex of the blanked text equals the native lex
                            Assert.True(difference == null, location + ": " + difference);
                            Assert.Equal(differs ? LexParity.BrokenDirectiveCause.Verified : LexParity.BrokenDirectiveCause.None, broken);
                            break;
                        case "include":
                            Assert.True(difference == null, location + ": " + difference);
                            Assert.Equal(differs ? LexParity.BrokenDirectiveCause.InInclude : LexParity.BrokenDirectiveCause.None, broken);
                            break;
                        default:
                            // a line in the standard header excuses nothing: the difference is reported
                            Assert.Equal(LexParity.BrokenDirectiveCause.None, broken);
                            Assert.True(differs == (difference != null), location + ": " + difference);
                            break;
                    }
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// A file whose include (or nested include) has <c>#pragma options</c> takes today's path,
        /// also when the include comes from the native include cache (second run). The reference is a cold run of today's path:
        /// the preprocessor's conditionals-only include cache drops a cached include's pragmas (upstream), so each lex here starts
        /// with an empty one.
        /// </summary>
        [Theory]
        [InlineData(false, false)]
        [InlineData(false, true)]
        [InlineData(true, false)]
        [InlineData(true, true)]
        public void File_IncludeWithPragmaOptions_TodaysPath(bool nested, bool noStdDef)
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-native-file-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                File.WriteAllText(Path.Combine(folder, "p.xh"), "#pragma options(\"memvar\", on)\r\n");
                File.WriteAllText(Path.Combine(folder, "outer.xh"), "#include \"p.xh\"\r\n");
                File.WriteAllText(Path.Combine(folder, "clean.xh"), "#define CLEAN\r\n");
                var options = noStdDef ? MapValues("dialect:VO", "nostddefs+") : MapValues("dialect:VO");
                var path = Path.Combine(folder, "a.prg");
                string text = "#include \"" + (nested ? "outer.xh" : "p.xh") + "\"\r\nFUNCTION F()\r\nx := 1\r\nRETURN\r\n";
                for (int run = 0; run < 2; run++)
                {
                    LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.ClearIncludeCache();
                    var expected = XsLex.File(text, options, path, XsLexerKind.Antlr, collectDirectives: true, out var antlr);
                    LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.ClearIncludeCache();
                    var actual = XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out var native);
                    Assert.Equal("native:pp(pragma)", XsLexRoutes.Display(native.Route, native.Reason));
                    Assert.Null(LexParity.CompareTokens(expected, actual));
                    // the pragma counts: the memvar table is there on both
                    Assert.NotNull(antlr.MemvarsAt);
                    Assert.Equal(antlr.MemvarsAt, native.MemvarsAt);
                    Assert.Equal<string>(antlr.IncludeFiles, native.IncludeFiles);
                }
                // the same file with an include without a pragma is native
                const string clean = "#include \"clean.xh\"\r\nFUNCTION F()\r\nx := 1\r\nRETURN\r\n";
                Assert.Null(LexParity.CompareFile(clean, options, path, out var cleanRoute));
                Assert.Equal("native:cond", XsLexRoutes.Name(cleanRoute));
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// The <c>#pragma options</c> shapes: the text (one or more lines), whether the preprocessor throws on it
        /// (doPragmaDirective reads past its list; it does not check IsActive), and whether it collects a pragma option that switches
        /// memvars (MemVars, or All from the pop form; <c>"all"</c> is no option name).
        /// </summary>
        private static readonly (string Text, bool Throws, bool Memvar)[] s_pragmaShapes =
        {
            ("#pragma options(\"memvar\", on)", false, true),
            ("#pragma options(\"memvar\", off)", false, true),
            ("#pragma options(\"memvar\", default)", false, true),
            ("#pragma options(\"MemVar\", ON)", false, true),
            ("#pragma options(\"memvars\", true)", false, true),
            ("#pragma options(\"memvar\", false)", false, true),
            ("#pragma options(\"memvar\", enable)", false, true),
            ("#pragma options(\"memvar\", disable)", false, true),
            ("#pragma options(\"memvar\", restore)", false, true),
            ("#pragma options(\"memvar\", pop)", false, true),
            ("#pragma options(memvar, on)", false, true),
            ("#pragma options ( \"memvar\" , on )", false, true),
            ("#pragma options(\"memvar\", on) extra", false, true),
            ("#pragma OPTIONS(\"memvar\", on) // c", false, true),
            ("#pragma options(pop)", false, true),
            ("#pragma options ( POP )", false, true),
            ("#pragma options(\"all\", on)", false, false),
            ("#pragma options(\"vo2\", on)", false, false),
            ("#pragma options(\"memvar\", maybe)", false, false),
            ("#pragma options(\"memvar\")", false, false),
            ("#pragma options(on)", false, false),
            ("#pragma options memvar on", false, false),
            ("#pragma options on memvar", false, true),
            ("#pragma options off , \"memvar\" , vo2", false, true),
            ("#pragma options(\"memvar\", ;\r\n on)", false, true),
            ("x := 0 ; #pragma options(\"memvar\", on)", false, false),
            ("#pragma options \"memvar\" on", false, false),
            ("#pragma options", false, false),
            ("#pragma options(\"\", on)", false, false),
            ("#pragma foo(\"memvar\", on)", false, false),
            ("#pragma options(\"memvar\", on", true, false),
            ("#pragma options ( pop", true, false),
            ("#pragma options(\"memvar\", on)\r\n#pragma options(\"memvar\", off)\r\n\r\n#pragma options(pop)", false, true),
            ("#pragma options(\"memvar\", off)\r\n#pragma warnings(165, off)\r\n#pragma options(\"memvar\", default)", false, true),
        };

        /// <summary>Option names whose pragma depends on the dialect or is refused (doPragmaDirective's switch).</summary>
        private static readonly string[] s_pragmaOptionNames =
        {
            "memvar", "az", "lb", "vo1", "vo2", "vo8", "vo15", "vo17", "xpp1", "fox1", "fox2", "fox3", "undeclared", "enforceself",
            "initlocals", "ovf", "fovf", "allowdot", "namedargs", "ins", "modernsyntax", "nothisform", "unknown",
        };

        public static IEnumerable<object[]> PragmaCollectCases()
        {
            foreach (var dialect in new[] { "VO", "XPP", "FoxPro", "Core" })
            {
                for (int shape = 0; shape < s_pragmaShapes.Length; shape++)
                {
                    if (!s_pragmaShapes[shape].Throws)
                    {
                        yield return new object[] { dialect, s_pragmaShapes[shape].Text };
                    }
                }
                foreach (var name in s_pragmaOptionNames)
                {
                    yield return new object[] { dialect, "#pragma options(\"" + name + "\", on)" };
                }
            }
        }

        /// <summary>
        /// <see cref="XsNativePragmas.Collect"/> gives the pragma options doPragmaDirective collects (line, state,
        /// option, in order), on active lines and inside a false <c>#ifdef</c> (it does not check IsActive), per dialect.
        /// </summary>
        [Theory]
        [MemberData(nameof(PragmaCollectCases))]
        public void PragmaOptions_Collect_SameAsPreprocessor(string dialect, string shape)
        {
            var options = XsIdeAdapter.ParseOptionsFor(dialect, new[] { "nostddefs+" });
            foreach (var active in new[] { true, false })
            {
                var block = active ? shape + "\r\n" : "#ifdef NOPE\r\n" + shape + "\r\n#endif\r\n";
                var text = "FUNCTION F()\r\nx := 1\r\n" + block + "y := 2\r\nRETURN\r\n";
                XsTokenAdapter.LexFileTokens(text, options, "", true, out _, out var failed, out _, out var pragmas);
                Assert.False(failed);
                var expected = pragmas.Select(p => (p.Line, p.State, p.Option)).ToArray();
                var actual = XsNativePragmas.Collect(text, XsNativeLexer.LexThread(text, options), options).Select(p => (p.Line, p.State, p.Option)).ToArray();
                Assert.Equal(expected, actual);
            }
        }

        /// <summary>
        /// The line of each of many <c>#pragma options</c> (the cursor of <see cref="XsNativeTokens.LineAt"/>, linear
        /// in the file) equals the preprocessor's, with LF and CRLF lines.
        /// </summary>
        [Fact]
        public void PragmaOptions_ManyPragmas_LinesAsPreprocessor()
        {
            var options = XsIdeAdapter.ParseOptionsFor("VO", new[] { "nostddefs+" });
            var sb = new System.Text.StringBuilder("FUNCTION F()\r\n");
            for (int i = 0; i < 300; i++)
            {
                sb.Append("x := ").Append(i).Append(i % 2 == 0 ? "\r\n" : "\n");
                sb.Append("#pragma options(\"memvar\", ").Append(i % 3 == 0 ? "off" : "on").Append(")\r\n");
            }
            sb.Append("RETURN\r\n");
            var text = sb.ToString();
            XsTokenAdapter.LexFileTokens(text, options, "", true, out _, out var failed, out _, out var pragmas);
            Assert.False(failed);
            Assert.Equal(300, pragmas.Count);
            var actual = XsNativePragmas.Collect(text, XsNativeLexer.LexThread(text, options), options).Select(p => (p.Line, p.State, p.Option)).ToArray();
            Assert.Equal(pragmas.Select(p => (p.Line, p.State, p.Option)).ToArray(), actual);
        }

        /// <summary><see cref="XsNativeTokens.LineAt"/> forward, backward, past the end and for another source.</summary>
        [Fact]
        public void Tokens_LineAt_Cursor()
        {
            var tokens = new XsNativeTokens();
            const string a = "a\nb\r\nc\nd";
            Assert.Equal(1, tokens.LineAt(a, 0));
            Assert.Equal(3, tokens.LineAt(a, 5));
            Assert.Equal(4, tokens.LineAt(a, 8));
            Assert.Equal(2, tokens.LineAt(a, 2));
            Assert.Equal(4, tokens.LineAt(a, 100));
            Assert.Equal(4, tokens.LineAt(a, 8));
            const string b = "\n\n\n";
            Assert.Equal(3, tokens.LineAt(b, 2));
            Assert.Equal(2, tokens.LineAt(a, 3));
            tokens.Clear();
            Assert.Equal(3, tokens.LineAt(a, 6));
        }

        public static IEnumerable<object[]> PragmaMemvarCases()
        {
            for (int shape = 0; shape < s_pragmaShapes.Length; shape++)
            {
                foreach (var active in new[] { true, false })
                {
                    foreach (var location in new[] { "file", "include", "header" })
                    {
                        yield return new object[] { shape, active, location, false };
                        yield return new object[] { shape, active, location, true };
                    }
                }
            }
        }

        /// <summary>
        /// A <c>#pragma options</c> shape (memvar on / off / default, the pop form, malformed ones), active and inside a
        /// false <c>#ifdef</c>, in the file, in an include and in a <c>stddefs:</c> header, with and without NoStdDef and with the
        /// memvar option off and on: the native result (memvar table included) equals a cold run of today's path. The file and the
        /// header collect natively (route native / native:cond); an include with a pragma still takes today's path. A
        /// shape on which the preprocessor throws is dropped in the file and in the header (the header applies), and the native lex says
        /// so; in an include the file takes native:pp, whose preprocessor gets the include from the native lexer services,
        /// which drop the line too: the difference is excused only by its own cause (today's lex fails as a whole).
        /// </summary>
        [Theory]
        [MemberData(nameof(PragmaMemvarCases))]
        public void PragmaOptions_MemvarTable_SameAsAntlr(int shape, bool active, string location, bool noStdDef)
        {
            var (directive, throws, memvar) = s_pragmaShapes[shape];
            var folder = Path.Combine(Path.GetTempPath(), "xs-native-file-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                var block = active ? directive + "\r\n" : "#ifdef NOPE\r\n" + directive + "\r\n#endif\r\n";
                const string code = "FUNCTION F()\r\nx := 1\r\ny := 2\r\nz := 3\r\nRETURN\r\n";
                var path = Path.Combine(folder, "a.prg");
                foreach (var memvarOption in new[] { false, true })
                {
                    var values = new List<string> { "dialect:VO" };
                    if (noStdDef)
                        values.Add("nostddefs+");
                    if (memvarOption)
                        values.Add("memvar+");
                    var cases = new List<(string Text, XSharpParseOptions Options, string Route, bool Memvar)>();
                    switch (location)
                    {
                        case "file":
                            cases.Add(("FUNCTION F()\r\nx := 1\r\n" + block + "y := 2\r\nRETURN\r\n", MapValues(values.ToArray()),
                                "native:cond", memvar && !throws));
                            break;
                        case "include":
                            File.WriteAllText(Path.Combine(folder, "inc.xh"), block);
                            cases.Add(("#include \"inc.xh\"\r\n" + code, MapValues(values.ToArray()), "native:pp(pragma)", memvar && !throws));
                            break;
                        default:
                            var header = Path.Combine(folder, "hdr.xh");
                            File.WriteAllText(header, block);
                            values.Add("stddefs:" + header);
                            var options = MapValues(values.ToArray());
                            // with NoStdDef today's path runs no preprocessor for a file without directives: no header at all
                            cases.Add((code, options, "native", memvar && !throws && !noStdDef));
                            cases.Add(("#ifdef FOO\r\ny := 1\r\n#endif\r\n" + code, options, "native:cond", memvar && !throws));
                            // the file's own pragmas follow the header's
                            cases.Add(("FUNCTION F()\r\nx := 1\r\n#pragma options(\"memvar\", off)\r\ny := 2\r\n#pragma options(pop)\r\nz := 3\r\nRETURN\r\n", options,
                                "native:cond", !throws));
                            break;
                    }
                    for (int c = 0; c < cases.Count; c++)
                    {
                        var (text, options, route, hasTable) = cases[c];
                        var what = location + " memvar " + memvarOption + " case " + c;
                        // the file, the header (for a file that takes it) and an include drop the broken line
                        bool dropped = throws && !(location == "header" && c == 0 && noStdDef);
                        if (!dropped)
                        {
                            AssertSameAsColdAntlr(text, options, path, route, hasTable, what);
                            continue;
                        }
                        LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.ClearIncludeCache();
                        var difference = LexParity.CompareFile(text, options, path, out var actual, out var reason, out var broken);
                        if (location == "file")
                        {
                            // equal to today's lex of the text with the line blanked
                            Assert.True(difference == null, what + ": " + difference);
                            Assert.Equal(LexParity.BrokenDirectiveCause.Verified, broken);
                        }
                        else if (location == "include")
                        {
                            // today's lex fails as a whole, the native one drops the include's line
                            Assert.True(difference == null, what + ": " + difference);
                            Assert.Equal(LexParity.BrokenDirectiveCause.InInclude, broken);
                        }
                        else
                        {
                            // a line in the standard header excuses nothing (today's header fails)
                            Assert.Equal(LexParity.BrokenDirectiveCause.None, broken);
                            Assert.True(difference != null, what);
                        }
                        Assert.Equal(route, XsLexRoutes.Display(actual, reason));
                        // the broken line collects nothing: the table is the one of the other pragmas
                        XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out var native);
                        Assert.False(native.PreprocessorFailed);
                        Assert.True((location == "header" && c == 2) == (native.MemvarsAt != null), what + ": native memvar table");
                    }
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// The native lex of <paramref name="text"/> equals a cold run of today's path (the preprocessor's include cache emptied
        /// before each lex: it drops a cached include's pragmas, upstream), memvar table included, with the expected route.
        /// </summary>
        private static void AssertSameAsColdAntlr(string text, XSharpParseOptions options, string path, string route, bool hasTable, string what)
        {
            LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.ClearIncludeCache();
            var expected = XsLex.File(text, options, path, XsLexerKind.Antlr, collectDirectives: true, out var antlr);
            LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.ClearIncludeCache();
            var actual = XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out var native);
            Assert.True(LexParity.CompareDisabled(expected, actual) == null, what + ": disabled");
            Assert.True(LexParity.CompareTokens(expected, actual) == null, what + ": tokens");
            Assert.Equal<string>(antlr.IncludeFiles, native.IncludeFiles);
            Assert.Equal(antlr.PreprocessorFailed, native.PreprocessorFailed);
            Assert.Equal(antlr.DirectiveStarts, native.DirectiveStarts);
            Assert.True(hasTable == (antlr.MemvarsAt != null), what + ": today's memvar table " + (antlr.MemvarsAt != null));
            Assert.Equal(antlr.MemvarsAt, native.MemvarsAt);
            Assert.Equal(route, XsLexRoutes.Display(native.Route, native.Reason));
        }

        /// <summary>
        /// The pragmas of a <c>stddefs:</c> header and its nested include come in the preprocessor's order (the
        /// header's lines, the include's at the <c>#include</c>, then the rest), before the file's; a header pragma on a line below a
        /// file token does not apply to it (CheckOption stops at the first pragma below the token's line). The second run takes the
        /// header's include from the native include cache, the third folder shares the header run: equal each time.
        /// </summary>
        [Fact]
        public void PragmaOptions_HeaderNestedIncludeOrder_SameAsAntlr()
        {
            var root = Path.Combine(Path.GetTempPath(), "xs-native-file-" + Guid.NewGuid().ToString("N"));
            var shared = Path.Combine(root, "shared");
            Directory.CreateDirectory(shared);
            try
            {
                File.WriteAllText(Path.Combine(shared, "p.xh"), "\r\n\r\n#pragma options(\"memvar\", off)\r\n");
                var header = Path.Combine(shared, "hdr.xh");
                File.WriteAllText(header, "#pragma options(\"memvar\", on)\r\n#include \"p.xh\"\r\n\r\n\r\n\r\n#pragma options(pop)\r\n#pragma options(\"memvar\", on)\r\n");
                const string text = "FUNCTION F()\r\nx := 1\r\ny := 2\r\nz := 3\r\nw := 4\r\nv := 5\r\nu := 6\r\nt := 7\r\n#pragma options(\"memvar\", off)\r\ns := 8\r\nRETURN\r\n";
                foreach (var memvarOption in new[] { false, true })
                {
                    var options = memvarOption ? MapValues("dialect:VO", "memvar+", "stddefs:" + header) : MapValues("dialect:VO", "stddefs:" + header);
                    foreach (var name in new[] { "a", "a", "b" })
                    {
                        var folder = Path.Combine(root, name);
                        Directory.CreateDirectory(folder);
                        if (name == "a")
                        {
                            XsHeaderCache.Clear();
                        }
                        AssertSameAsColdAntlr(text, options, Path.Combine(folder, "f.prg"), "native:cond", true, name);
                        AssertSameAsColdAntlr("x := 1\r\ny := 2\r\nz := 3\r\nw := 4\r\nv := 5\r\nu := 6\r\nt := 7\r\n", options, Path.Combine(folder, "g.prg"), "native", true, name);
                    }
                    // folder b shared a's run
                    Assert.Equal(1, XsHeaderCache.Runs);
                }
            }
            finally
            {
                Directory.Delete(root, recursive: true);
            }
        }

        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void File_DefineOnly_StdHeader_SameIncludesAsAntlr(string dialect)
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-native-file-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                var options = XsIdeAdapter.ParseOptionsFor(dialect);
                var path = Path.Combine(folder, "a.prg");
                // the #pragma warnings line runs the conditionals pass (its malformed shapes make the preprocessor throw)
                Assert.Null(LexParity.CompareFile(DefineOnly, options, path, out var route));
                Assert.Equal("native:cond", XsLexRoutes.Name(route));
                XsLex.File(DefineOnly, options, path, XsLexerKind.Native, collectDirectives: true, out var lex);
                Assert.Equal("native:cond", XsLexRoutes.Name(lex.Route));
                Assert.NotEmpty(lex.IncludeFiles);
                Assert.False(lex.PreprocessorFailed);
                Assert.Null(lex.MemvarsAt);
                // #define, #region, #endregion, #pragma (the macro word is on a code line)
                Assert.Equal(4, lex.DirectiveStarts!.Count);
                XsLex.File(DefineOnly, options, path, XsLexerKind.Native, collectDirectives: false, out lex);
                Assert.Null(lex.DirectiveStarts);
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        [Theory]
        [InlineData("")]
        [InlineData("c:\\bad|name.prg")]
        public void File_NoPathAndInvalidPath_SameAsAntlr(string path)
        {
            foreach (var options in new[] { XsIdeAdapter.ParseOptionsFor("VO"), NoStdDef(XSharpDialect.VO) })
            {
                Assert.Null(LexParity.CompareFile(DefineOnly, options, path, out _));
                Assert.Null(LexParity.CompareFile("FUNCTION F()\r\nRETURN 1\r\n", options, path, out _));
            }
        }

        [Fact]
        public void File_NoStdDef_InvalidPath_RouteByRuntime()
        {
            // .NET Framework cannot use the path (today's preprocessor fails on it): today's path; .NET Core can: native
            const string path = "c:\\bad|name.prg";
            var options = NoStdDef(XSharpDialect.VO);
            bool usable = XsHeaderCache.PathUsable(path);
            Assert.Null(LexParity.CompareFile(DefineOnly, options, path, out var route, out var reason));
            Assert.Equal(usable ? "native:cond" : "native:pp(headerfailed)", XsLexRoutes.Display(route, reason));
        }

        [Fact]
        public void File_NoStdDef_UnusablePath_IsTodaysPath()
        {
            const string path = "c:\\unusable.prg";
            var options = NoStdDef(XSharpDialect.VO);
            const string noDirectives = "FUNCTION F()\r\nRETURN 1\r\n";
            var expected = XsLex.File(DefineOnly, options, path, XsLexerKind.Antlr, collectDirectives: true, out var antlr);
            string? seen = null;
            XsLex.PathUsableForTests = p =>
            {
                seen = p;
                return false;
            };
            try
            {
                var actual = XsLex.File(DefineOnly, options, path, XsLexerKind.Native, collectDirectives: true, out var lex);
                Assert.Equal(path, seen);
                Assert.Equal("native:pp(headerfailed)", XsLexRoutes.Display(lex.Route, lex.Reason));
                Assert.Null(LexParity.CompareTokens(expected, actual));
                Assert.Equal(antlr.PreprocessorFailed, lex.PreprocessorFailed);
                Assert.Equal(antlr.DirectiveStarts, lex.DirectiveStarts);
                // without directives or macros today's path runs no preprocessor: the path does not matter, native
                XsLex.File(noDirectives, options, path, XsLexerKind.Native, collectDirectives: true, out lex);
                Assert.Equal("native", XsLexRoutes.Name(lex.Route));
                // with the standard header the header cache decides (no path check here)
                seen = null;
                XsLex.File(DefineOnly, XsIdeAdapter.ParseOptionsFor("VO"), path, XsLexerKind.Native, collectDirectives: true, out lex);
                Assert.Null(seen);
            }
            finally
            {
                XsLex.PathUsableForTests = null;
            }
        }

        /// <summary>
        /// An exception of the native path is traced, counted as <c>antlr:failure</c> and rethrown: no fallback to
        /// today's lexer, so no whole-file <c>XSharpLexer</c> (FileLex) is built for it.
        /// </summary>
        [Fact]
        public void NativeFailure_Rethrows_NoAntlr()
        {
            var options = XsIdeAdapter.ParseOptionsFor("VO");
            int before = XsLexCounters.Get(XsLexRoute.AntlrInternalFailure);
            int fileLex = XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex);
            string? seen = null;
            XsLex.NativeFailureHook = p =>
            {
                seen = p;
                throw new InvalidOperationException("native test");
            };
            InvalidOperationException e;
            try
            {
                e = Assert.Throws<InvalidOperationException>(() => XsLex.File(DefineOnly, options, "", XsLexerKind.Native, collectDirectives: true, out _));
            }
            finally
            {
                XsLex.NativeFailureHook = null;
            }
            Assert.Equal("native test", e.Message);
            Assert.Equal("", seen);
            Assert.Equal(before + 1, XsLexCounters.Get(XsLexRoute.AntlrInternalFailure));
            Assert.Equal(fileLex, XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex));
        }

        /// <summary>
        /// The files of <see cref="NativePp_UdcFixture_SameTokensAsToday"/> : each took today's path before for its
        /// reason; <c>p.xh</c> (an include with <c>#pragma options</c>) is written next to the file.
        /// </summary>
        private static readonly (string Name, string Text, XsLexRoute Reason)[] s_ppFixtures =
        {
            ("command", "#command SHOW <x> => QOut(<x>)\r\nFUNCTION F()\r\n#ifdef NOPE\r\nx := 0\r\n#endif\r\nSHOW 1\r\nRETURN\r\n", XsLexRoute.AntlrUdc),
            ("translate", "#translate TWICE(<x>) => (<x> * 2)\r\nFUNCTION F()\r\nx := TWICE(2)\r\nRETURN\r\n", XsLexRoute.AntlrUdc),
            ("text", "FUNCTION F()\r\n#text\r\nhello\r\n#endtext\r\n#ifdef NOPE\r\nx := 0\r\n#endif\r\nRETURN\r\n", XsLexRoute.AntlrText),
            ("pragma", "#include \"p.xh\"\r\nFUNCTION F()\r\nx := 1\r\nRETURN\r\n", XsLexRoute.AntlrPragmaOptions),
            ("ifexpr", "#if Foo(1)\r\nx := 1\r\n#else\r\ny := 2\r\n#endif\r\nFUNCTION F()\r\nRETURN\r\n", XsLexRoute.AntlrIfExpression),
            ("volatile", "#if __LINE__ > 1\r\nx := 1\r\n#endif\r\nFUNCTION F()\r\nRETURN\r\n", XsLexRoute.AntlrVolatileMacro),
            // a directive the preprocessor throws on no longer takes this route: BrokenDirectiveTests
        };

        public static IEnumerable<object[]> PpFixtureCases()
        {
            for (int i = 0; i < s_ppFixtures.Length; i++)
            {
                yield return new object[] { i, false };
                yield return new object[] { i, true };
            }
        }

        /// <summary>
        /// A file with <c>#command</c> / <c>#translate</c>, <c>#text</c>, an include with <c>#pragma options</c>, an
        /// <c>#if</c> expression the native evaluator does not reproduce or a volatile macro takes route
        /// <c>native:pp</c> with its former reason, and its green tokens, include files, memvar table, failure flag and directive
        /// starts equal the switch-off result (a cold run of today's path each).
        /// </summary>
        [Theory]
        [MemberData(nameof(PpFixtureCases))]
        public void NativePp_UdcFixture_SameTokensAsToday(int fixture, bool noStdDef)
        {
            var (name, text, reason) = s_ppFixtures[fixture];
            var folder = Path.Combine(Path.GetTempPath(), "xs-native-pp-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                File.WriteAllText(Path.Combine(folder, "p.xh"), "#pragma options(\"memvar\", on)\r\n");
                var options = noStdDef ? MapValues("dialect:VO", "nostddefs+") : MapValues("dialect:VO");
                var path = Path.Combine(folder, "a.prg");
                AssertSameAsColdAntlr(text, options, path, XsLexRoutes.Display(XsLexRoute.NativePreprocessor, reason), hasTable: reason == XsLexRoute.AntlrPragmaOptions,
                    name + " nostddef " + noStdDef);
                XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out var lex);
                Assert.Equal(XsLexRoute.NativePreprocessor, lex.Route);
                Assert.Equal(reason, lex.Reason);
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>
        /// The native:pp route builds no whole-file <c>XSharpLexer</c> (FileLex): the preprocessor gets
        /// the native lexer services and no <c>XSharpLexer</c> is built at all. Measured on a second lex of each file, so a first run of the
        /// standard header is not counted.
        /// </summary>
        [Fact]
        public void NativePp_NoFileLexConstruction()
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-native-pp-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                File.WriteAllText(Path.Combine(folder, "p.xh"), "#pragma options(\"memvar\", on)\r\n");
                var path = Path.Combine(folder, "a.prg");
                foreach (var options in new[] { MapValues("dialect:VO"), MapValues("dialect:VO", "nostddefs+") })
                {
                    foreach (var (name, text, _) in s_ppFixtures)
                    {
                        XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out _);
                        int fileLex = XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex);
                        int total = XsAntlrLexCounters.Total;
                        XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out var lex);
                        Assert.Equal(XsLexRoute.NativePreprocessor, lex.Route);
                        Assert.True(fileLex == XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex), name + ": FileLex " + fileLex + " -> " + XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex));
                        Assert.Equal(total, XsAntlrLexCounters.Total);
                    }
                }
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        [Fact]
        public void File_SwitchOff_IsAdapter()
        {
            var options = XsIdeAdapter.ParseOptionsFor("VO");
            int before = XsLexCounters.Get(XsLexRoute.AntlrOff);
            var actual = XsLex.File(DefineOnly, options, "", XsLexerKind.Antlr, collectDirectives: true, out var lex);
            var expected = XsTokenAdapter.LexFile(DefineOnly, options, "", out var includes, out var failed, out var memvars, out var starts, collectDirectives: true);
            Assert.Equal("antlr:off", XsLexRoutes.Name(lex.Route));
            Assert.True(XsLexCounters.Get(XsLexRoute.AntlrOff) >= before + 1);
            Assert.Null(LexParity.CompareTokens(expected, actual));
            Assert.NotEmpty(includes);
            Assert.Equal<string>(includes, lex.IncludeFiles);
            Assert.Equal(failed, lex.PreprocessorFailed);
            Assert.Equal(memvars, lex.MemvarsAt);
            Assert.Equal(starts, lex.DirectiveStarts);
        }

        [Fact]
        public void File_ParallelThreads_EqualsSerial()
        {
            XsHeaderCache.Clear();
            var inputs = AllFixtures().Select(f => (f.Path, f.Options, Text: File.ReadAllText(f.Path))).ToArray();
            var serial = new (ImmutableArray<XsGreenToken> Tokens, ImmutableArray<string> Includes)[inputs.Length];
            for (int i = 0; i < inputs.Length; i++)
            {
                var tokens = XsLex.File(inputs[i].Text, inputs[i].Options, inputs[i].Path, XsLexerKind.Native, collectDirectives: true, out var lex);
                serial[i] = (tokens, lex.IncludeFiles);
            }
            XsHeaderCache.Clear();
            var errors = new ConcurrentBag<string>();
            var threads = new Thread[8];
            for (int t = 0; t < threads.Length; t++)
            {
                int offset = t;
                threads[t] = new Thread(() =>
                {
                    try
                    {
                        for (int k = 0; k < inputs.Length; k++)
                        {
                            int i = (k + offset * 7) % inputs.Length;
                            var tokens = XsLex.File(inputs[i].Text, inputs[i].Options, inputs[i].Path, XsLexerKind.Native, collectDirectives: true, out var lex);
                            var difference = LexParity.CompareTokens(serial[i].Tokens, tokens);
                            if (difference != null)
                            {
                                errors.Add(inputs[i].Path + ": " + difference);
                            }
                            if (!serial[i].Includes.SequenceEqual(lex.IncludeFiles))
                            {
                                errors.Add(inputs[i].Path + ": includes differ");
                            }
                        }
                    }
                    catch (Exception e)
                    {
                        errors.Add(e.ToString());
                    }
                });
                threads[t].Start();
            }
            foreach (var thread in threads)
            {
                thread.Join();
            }
            Assert.Empty(errors);
        }

        private static XSharpParseOptions NoStdDef(XSharpDialect dialect)
            => XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { NoStdDef = true, Dialect = dialect });

        [Theory]
        [InlineData("#define A 1\r\n", 1)]
        [InlineData("  #ifdef A\r\n#endif\r\n", 2)]
        [InlineData("/* c */ #define X\r\n", 1)]
        [InlineData("#command FOO => BAR\r\n", 1)]
        [InlineData("x := 1 /* a\r\n b */ #define Y\r\n", 0)]
        public void DirectiveStarts_EqualAdapter(string text, int count)
        {
            var options = NoStdDef(XSharpDialect.Core);
            XsTokenAdapter.LexFile(text, options, "", out _, out _, out _, out var expected, collectDirectives: true);
            var starts = new List<int>();
            var tokens = XsNativeLexer.LexThread(text, options);
            XsGreenBuilder.ForThread().Build(text, tokens, directiveStarts: starts);
            // the last text has no directive line (its #define follows code on the line): none
            Assert.Equal(count, expected!.Count);
            Assert.Equal(expected, starts);
        }

        private const string MemvarSource =
            "FUNCTION A()\r\n" +
            "LOCAL x := 1\r\n" +
            "#pragma options(\"memvar\", on)\r\n" +
            "x := 2\r\n" +
            "y := 3\r\n" +
            "#pragma options(\"memvar\", default)\r\n" +
            "z := 4\r\n" +
            "RETURN\r\n";

        [Fact]
        public void MemvarStates_EqualAdapter()
        {
            var options = NoStdDef(XSharpDialect.VO);
            XsTokenAdapter.LexFile(MemvarSource, options, "", out _, out _, out var expected);
            XsTokenAdapter.LexFileTokens(MemvarSource, options, "", true, out _, out _, out _, out var pragmas);
            var tokens = XsNativeLexer.LexThread(MemvarSource, options);
            var sourceIndex = new List<int>();
            XsGreenBuilder.ForThread().Build(MemvarSource, tokens, sourceIndex: sourceIndex);
            var actual = XsNativeMemvars.States(MemvarSource, tokens, sourceIndex, options, pragmas);
            Assert.NotNull(expected);
            Assert.Contains(true, expected);
            Assert.Contains(false, expected);
            Assert.Equal(expected, actual);
        }

        [Fact]
        public void MemvarStates_TrailingTrivia_EofDefault_EqualAdapter()
        {
            // the pragma stays on to the end; the comment after the last token makes an EndOfFileToken that gets the default
            const string text = "FUNCTION A()\r\n#pragma options(\"memvar\", on)\r\nx := 2\r\nRETURN\r\n// trailing\r\n\r\n";
            var options = NoStdDef(XSharpDialect.VO);
            var adapter = XsTokenAdapter.LexFile(text, options, "", out _, out _, out var expected);
            XsTokenAdapter.LexFileTokens(text, options, "", true, out _, out _, out _, out var pragmas);
            var tokens = XsNativeLexer.LexThread(text, options);
            var sourceIndex = new List<int>();
            XsGreenBuilder.ForThread().Build(text, tokens, sourceIndex: sourceIndex);
            var actual = XsNativeMemvars.States(text, tokens, sourceIndex, options, pragmas);
            Assert.Equal(-1, sourceIndex[sourceIndex.Count - 1]);
            Assert.NotNull(expected);
            Assert.True(expected![expected.Length - 2]);
            Assert.False(expected[expected.Length - 1]);
            Assert.Equal(adapter.Length, sourceIndex.Count);
            Assert.Equal(expected, actual);
        }

        [Fact]
        public void MemvarStates_NoPragma_Null()
        {
            const string text = "FUNCTION A()\r\nx := 1\r\nRETURN\r\n";
            var options = NoStdDef(XSharpDialect.VO);
            XsTokenAdapter.LexFile(text, options, "", out _, out _, out var expected);
            XsTokenAdapter.LexFileTokens(text, options, "", true, out _, out _, out _, out var pragmas);
            var tokens = XsNativeLexer.LexThread(text, options);
            var sourceIndex = new List<int>();
            XsGreenBuilder.ForThread().Build(text, tokens, sourceIndex: sourceIndex);
            Assert.Null(expected);
            Assert.Null(XsNativeMemvars.States(text, tokens, sourceIndex, options, pragmas));
        }
    }
}
