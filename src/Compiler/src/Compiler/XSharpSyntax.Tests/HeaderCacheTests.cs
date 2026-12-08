//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Serializes the tests that clear the static <see cref="XsHeaderCache"/> and read its run counter, and runs them alone: a rerun
    /// after a header change empties the preprocessor's process-wide include cache, which LightModeMarkingTests counts hits of (it is in
    /// this collection: the parallel Ide-level tests reach the header cache too). The tests that read the process-wide
    /// lex route counters before and after (NativeLexFileTests, NativeSwitchTests) are here as well.
    /// </summary>
    [CollectionDefinition(nameof(HeaderCacheCollection), DisableParallelization = true)]
    public class HeaderCacheCollection
    {
    }

    /// <summary>
    /// The standard header's outputs (include-file list, <c>#pragma options</c>, failure) cached per options key.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public sealed class HeaderCacheTests : IDisposable
    {
        private readonly string _folder;

        public HeaderCacheTests()
        {
            XsHeaderCache.Clear();
            _folder = Path.Combine(Path.GetTempPath(), "xs-header-cache-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(_folder);
        }

        private long _now = 1_000_000_000;

        /// <summary>Puts this thread on a test clock (<see cref="XsUdcRuleSets.ClockForTests"/>, thread-static) that only <see cref="Advance"/> moves.</summary>
        private void UseTestClock() => XsUdcRuleSets.ClockForTests = () => _now;

        private void Advance(long ms) => _now += ms;

        public void Dispose()
        {
            XsHeaderCache.EvaluationFailureHook = null;
            XsHeaderCache.AfterEvaluationHook = null;
            XsUdcRuleSets.ClockForTests = null;
            XsHeaderCache.Clear();
            try
            {
                Directory.Delete(_folder, recursive: true);
            }
            catch (IOException)
            {
            }
        }

        private static XSharpParseOptions Map(params string[] values)
            => XsIdeDocument.MapOptions(new IdeParseOptions { VsValues = values });

        [Fact]
        public void HeaderCache_SameKey_OneRun()
        {
            var ide = new IdeParseOptions { VsValues = new[] { "dialect:VO" } };
            var path = Path.Combine(_folder, "a.prg");
            int before = XsHeaderCache.Runs;
            var first = XsHeaderCache.Get(XsIdeDocument.MapOptions(ide), path);
            var second = XsHeaderCache.Get(XsIdeDocument.MapOptions(ide), path);
            Assert.Equal(before + 1, XsHeaderCache.Runs);
            Assert.Same(first, second);
            Assert.False(first.Failed);
        }

        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void HeaderCache_IncludeList_EqualsAntlrFile(string dialect)
        {
            const string text = "FUNCTION F() AS VOID\r\n    RETURN\r\n";
            var options = Map("dialect:" + dialect);
            var path = Path.Combine(_folder, "a.prg");
            XsTokenAdapter.LexFile(text, options, path, out var expected);
            var info = XsHeaderCache.Get(options, path);
            Assert.NotEmpty(expected);
            Assert.Contains(expected, f => string.Equals(Path.GetFileName(f), "XSharpDefs.xh", StringComparison.OrdinalIgnoreCase));
            Assert.Equal(expected.ToArray(), info.IncludeFiles.ToArray());
            Assert.DoesNotContain(info.IncludeFiles, f => f.EndsWith(XsHeaderCache.ProbeFileName, StringComparison.OrdinalIgnoreCase));
        }

        [Fact]
        public void HeaderCache_KeyDiffersOnMemvarOption()
        {
            var path = Path.Combine(_folder, "a.prg");
            Assert.NotEqual(XsHeaderCache.KeyOf(Map("dialect:VO"), path), XsHeaderCache.KeyOf(Map("dialect:VO", "memvar+"), path));
            Assert.Equal(XsHeaderCache.KeyOf(Map("dialect:VO"), path), XsHeaderCache.KeyOf(Map("dialect:VO"), path));
        }

        [Fact]
        public void HeaderCache_KeyDiffersOnFolder()
        {
            var options = Map("dialect:VO");
            var a = XsHeaderCache.KeyOf(options, Path.Combine(_folder, "a", "x.prg"));
            var b = XsHeaderCache.KeyOf(options, Path.Combine(_folder, "b", "x.prg"));
            Assert.NotEqual(a, b);
            Assert.Equal(a, XsHeaderCache.KeyOf(options, Path.Combine(_folder, "a", "y.prg")));
        }

        [Fact]
        public void HeaderCache_ChangedHeader_RerunsAndRoutesAway()
        {
            var mydefs = Path.Combine(_folder, "mydefs.xh");
            var sub = Path.Combine(_folder, "sub.xh");
            File.WriteAllText(mydefs, "#include \"sub.xh\"\r\n");
            File.WriteAllText(sub, "");
            // the /stddefs: switch (XSharpCommandLineParser "stddefs"); VO: a memvar pragma needs a dialect with a runtime
            var options = Map("dialect:VO", "stddefs:" + mydefs);
            var path = Path.Combine(_folder, "a.prg");
            UseTestClock();

            int before = XsHeaderCache.Runs;
            var first = XsHeaderCache.Get(options, path);
            Assert.False(first.Failed);
            Assert.Contains(first.IncludeFiles, f => string.Equals(f, mydefs, StringComparison.OrdinalIgnoreCase));
            Assert.Contains(first.IncludeFiles, f => string.Equals(f, sub, StringComparison.OrdinalIgnoreCase));
            Assert.False(first.HasPragmaOptions);
            Assert.Same(first, XsHeaderCache.Get(options, path));
            Assert.Equal(before + 1, XsHeaderCache.Runs);

            File.WriteAllText(sub, "#pragma options(\"memvar\", on)\r\n");
            File.SetLastWriteTimeUtc(sub, File.GetLastWriteTimeUtc(sub).AddSeconds(2));
            // within the check interval the entry is not checked
            Assert.Same(first, XsHeaderCache.Get(options, path));
            Advance(XsUdcRuleSets.CheckIntervalMs);
            var second = XsHeaderCache.Get(options, path);
            Assert.Equal(before + 2, XsHeaderCache.Runs);
            Assert.False(second.Failed);
            Assert.True(second.HasPragmaOptions);
            Assert.True(XsHeaderCache.AntlrProbe(options, path).HasPragmaOptions);
        }

        private static bool Defines(XsHeaderInfo info, string name) => info.CloneDefinesAfter()?.IsDefined(name) == true;

        /// <summary>
        /// A header written after the first run read it and before the signature is taken is not stored as
        /// current (the signature would match the new text for good): the header runs again after the check interval.
        /// </summary>
        [Fact]
        public void HeaderCache_HeaderWrittenDuringFirstRun_RunsAgain()
        {
            var mydefs = Path.Combine(_folder, "mydefs.xh");
            File.WriteAllText(mydefs, "#define FIRST_TEXT 1\r\n");
            var options = Map("dialect:VO", "stddefs:" + mydefs);
            var path = Path.Combine(_folder, "a.prg");
            UseTestClock();
            int before = XsHeaderCache.Runs;
            var written = File.GetLastWriteTimeUtc(mydefs);
            XsHeaderCache.AfterEvaluationHook = _ =>
            {
                File.WriteAllText(mydefs, "#define SECOND_TEXT 1\r\n");
                // another write time for sure (both writes may fall into one tick of the file system's clock)
                File.SetLastWriteTimeUtc(mydefs, written.AddSeconds(2));
            };
            var first = XsHeaderCache.Get(options, path);
            XsHeaderCache.AfterEvaluationHook = null;
            Assert.True(Defines(first, "FIRST_TEXT"));
            Assert.Same(first, XsHeaderCache.Get(options, path));

            Advance(XsUdcRuleSets.CheckIntervalMs);
            var second = XsHeaderCache.Get(options, path);
            Assert.Equal(before + 2, XsHeaderCache.Runs);
            Assert.True(Defines(second, "SECOND_TEXT"));
            Assert.False(Defines(second, "FIRST_TEXT"));
        }

        /// <summary>
        /// A run of known probes: the signature is the one taken before the run, so a header written during the
        /// run (here with an older write time, which a check of the write time against the run's start would miss) is noticed.
        /// (Today the 2 s resolution cache of XsUdcRuleSets.Resolve also returns the pre-run resolution here; this guards the
        /// behaviour should that cache change.)
        /// </summary>
        [Fact]
        public void HeaderCache_HeaderWrittenDuringRerun_RunsAgain()
        {
            var mydefs = Path.Combine(_folder, "mydefs.xh");
            File.WriteAllText(mydefs, "#define FIRST_TEXT 1\r\n");
            var written = File.GetLastWriteTimeUtc(mydefs);
            var options = Map("dialect:VO", "stddefs:" + mydefs);
            var path = Path.Combine(_folder, "a.prg");
            UseTestClock();
            int before = XsHeaderCache.Runs;
            Assert.True(Defines(XsHeaderCache.Get(options, path), "FIRST_TEXT"));

            File.WriteAllText(mydefs, "#define SECOND_TEXT 1\r\n");
            File.SetLastWriteTimeUtc(mydefs, written.AddSeconds(2));
            Advance(XsUdcRuleSets.CheckIntervalMs);
            XsHeaderCache.AfterEvaluationHook = _ =>
            {
                File.WriteAllText(mydefs, "#define THIRD__TEXT 1\r\n");
                File.SetLastWriteTimeUtc(mydefs, written.AddHours(-1));
            };
            var second = XsHeaderCache.Get(options, path);
            XsHeaderCache.AfterEvaluationHook = null;
            Assert.Equal(before + 2, XsHeaderCache.Runs);
            Assert.True(Defines(second, "SECOND_TEXT"));

            Advance(XsUdcRuleSets.CheckIntervalMs);
            var third = XsHeaderCache.Get(options, path);
            Assert.Equal(before + 3, XsHeaderCache.Runs);
            Assert.True(Defines(third, "THIRD__TEXT"));
        }

        [Fact]
        public void HeaderCache_FailedRun_Failed()
        {
            var options = Map("dialect:VO");
            var path = Path.Combine(_folder, "a.prg");
            UseTestClock();
            // an exception of the native evaluation marks the key failed
            XsHeaderCache.EvaluationFailureHook = _ => throw new InvalidOperationException("forced");
            var info = XsHeaderCache.Get(options, path);
            XsHeaderCache.EvaluationFailureHook = null;
            Assert.True(info.Failed);
            Assert.True(info.IncludeFiles.IsEmpty);
            Assert.False(info.HasPragmaOptions);
            Assert.False(info.HasDefinesAfter);
            Assert.Null(info.CloneDefinesAfter());
            // a failure is kept for the check interval, then the header runs again (and succeeds)
            int runs = XsHeaderCache.Runs;
            Assert.Same(info, XsHeaderCache.Get(options, path));
            Assert.Equal(runs, XsHeaderCache.Runs);
            Advance(XsUdcRuleSets.CheckIntervalMs);
            Assert.False(XsHeaderCache.Get(options, path).Failed);
            Assert.Equal(runs + 1, XsHeaderCache.Runs);
        }

        [Fact]
        public void HeaderCache_FolderShadowsInstalledHeader_EqualsAntlr()
        {
            const string text = "FUNCTION F() AS VOID\r\n    RETURN\r\n";
            var customDefs = Path.Combine(_folder, "CustomDefs.xh");
            File.WriteAllText(customDefs, "#define MY_CUSTOM_DEFINE 1\r\n");
            var options = Map("dialect:VO");
            var path = Path.Combine(_folder, "a.prg");
            XsTokenAdapter.LexFile(text, options, path, out var expected);
            var info = XsHeaderCache.Get(options, path);
            Assert.Contains(expected, f => string.Equals(f, customDefs, StringComparison.OrdinalIgnoreCase));
            Assert.Equal(expected.ToArray(), info.IncludeFiles.ToArray());
        }

        [Fact]
        public void HeaderCache_HeaderAppearsLater_RerunsAfterInterval()
        {
            var options = Map("dialect:VO");
            var path = Path.Combine(_folder, "a.prg");
            var customDefs = Path.Combine(_folder, "CustomDefs.xh");
            UseTestClock();
            int before = XsHeaderCache.Runs;
            var first = XsHeaderCache.Get(options, path);
            Assert.False(first.HasPragmaOptions);
            Assert.DoesNotContain(first.IncludeFiles, f => string.Equals(f, customDefs, StringComparison.OrdinalIgnoreCase));

            File.WriteAllText(customDefs, "#pragma options(\"memvar\", on)\r\n");
            Advance(XsUdcRuleSets.CheckIntervalMs - 1);
            Assert.Same(first, XsHeaderCache.Get(options, path));
            Assert.Equal(before + 1, XsHeaderCache.Runs);
            Advance(1);
            var second = XsHeaderCache.Get(options, path);
            Assert.Equal(before + 2, XsHeaderCache.Runs);
            Assert.True(second.HasPragmaOptions);
            Assert.Contains(second.IncludeFiles, f => string.Equals(f, customDefs, StringComparison.OrdinalIgnoreCase));
            // today's path sees the new header too (the rerun emptied the preprocessor's include cache)
            XsTokenAdapter.LexFile("FUNCTION F() AS VOID\r\n", options, path, out var antlr);
            Assert.Equal(antlr.ToArray(), second.IncludeFiles.ToArray());

            // unchanged probes after the next interval: checked, not run again
            Advance(XsUdcRuleSets.CheckIntervalMs);
            Assert.Same(second, XsHeaderCache.Get(options, path));
            Assert.Equal(before + 2, XsHeaderCache.Runs);
        }

        [Fact]
        public void HeaderCache_FoldersWithoutLocalHeaders_ShareOneRun()
        {
            var options = Map("dialect:VO");
            var a = Path.Combine(_folder, "a", "x.prg");
            var b = Path.Combine(_folder, "b", "x.prg");
            Directory.CreateDirectory(Path.GetDirectoryName(a)!);
            Directory.CreateDirectory(Path.GetDirectoryName(b)!);
            int before = XsHeaderCache.Runs;
            var first = XsHeaderCache.Get(options, a);
            int lexes = XsHeaderCache.IncludeNameLexes;
            int recorded = XsHeaderCache.IncludeNamesRecorded;
            var second = XsHeaderCache.Get(options, b);
            Assert.Equal(before + 1, XsHeaderCache.Runs);
            Assert.Equal(lexes, XsHeaderCache.IncludeNameLexes);
            Assert.Equal(recorded, XsHeaderCache.IncludeNamesRecorded);
            Assert.Same(first, second);
            Assert.False(second.Failed);
            XsTokenAdapter.LexFile("FUNCTION F() AS VOID\r\n", options, b, out var antlr);
            Assert.Equal(antlr.ToArray(), second.IncludeFiles.ToArray());
        }

        [Fact]
        public void NativeIncludes_RecordedIncludeNames_SameAsAntlrLex()
        {
            // the include names a header run records while it lexes a file are those a lex of the file for its names gives
            var mydefs = Path.Combine(_folder, "mydefs.xh");
            var sub = Path.Combine(_folder, "sub.xh");
            File.WriteAllText(mydefs, "#include \"sub.xh\"\r\n// #include \"comment.vh\"\r\n#ifdef NOT_DEFINED\r\n  #include \"inactive.vh\"\r\n#endif\r\n"
                + "/* #include \"block.vh\" */\r\n#include \"sub.xh\"\r\n#define MYDEFS\r\n");
            File.WriteAllText(sub, "#include \"XSharpDefs.xh\"\r\n#define SUB\r\n");
            var probe = Path.Combine(_folder, XsHeaderCache.ProbeFileName);
            foreach (var dialect in new[] { "Core", "VO", "Vulcan", "Harbour", "XPP", "FoxPro" })
            {
                var options = Map("dialect:" + dialect, "stddefs:" + mydefs);
                var includes = new XsNativeIncludes(options, probe);
                includes.RecordIncludeNames();
                var route = includes.Include(XsHeaderCache.HeaderName(options), -1, XsDefineState.Initial(options, probe), new XsPpConditions());
                Assert.Equal(XsLexRoute.Native, route);
                var files = includes.SortedFiles();
                Assert.Contains(files, f => string.Equals(f, sub, StringComparison.OrdinalIgnoreCase));
                Assert.True(files.Length >= 3, dialect);
                foreach (var file in files)
                {
                    bool onDisk = Path.IsPathRooted(file);
                    long ticks = onDisk ? File.GetLastWriteTimeUtc(file).Ticks : 0;
                    Assert.True(includes.TryGetIncludeNames(file, ticks, out var recorded), file + " " + dialect);
                    var text = onDisk ? File.ReadAllText(file)
                        : LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.GetEmbeddedHeader(Path.GetFileNameWithoutExtension(file).ToLowerInvariant());
                    var antlr = new List<XsUdcRuleSets.Probe>();
                    XsHeaderCache.AddIncludeNames(text, file, options, XsLexerKind.Antlr, antlr);
                    Assert.Equal(antlr.Select(p => p.Name + "|" + p.Includer), recorded.Select(p => p.Name + "|" + p.Includer));
                }
                // a file written since the run lexed it: its names are not taken
                Assert.False(includes.TryGetIncludeNames(mydefs, File.GetLastWriteTimeUtc(mydefs).Ticks + 1, out _));
                // the includer of the names is the spelling asked for
                Assert.True(includes.TryGetIncludeNames(mydefs.ToUpperInvariant(), File.GetLastWriteTimeUtc(mydefs).Ticks, out var upper));
                Assert.All(upper, p => Assert.Equal(mydefs.ToUpperInvariant(), p.Includer));
                // names in inactive blocks too (the probes are a superset), none in comments, each once
                Assert.Equal(new[] { "sub.xh", "inactive.vh" }, upper.Select(p => p.Name));
            }
        }

        [Fact]
        public void HeaderCache_FolderWithShadowingHeader_OwnRun()
        {
            var options = Map("dialect:VO");
            var a = Path.Combine(_folder, "a", "x.prg");
            var b = Path.Combine(_folder, "b", "x.prg");
            Directory.CreateDirectory(Path.GetDirectoryName(a)!);
            Directory.CreateDirectory(Path.GetDirectoryName(b)!);
            var customDefs = Path.Combine(_folder, "b", "CustomDefs.xh");
            File.WriteAllText(customDefs, "#pragma options(\"memvar\", on)\r\n");
            int before = XsHeaderCache.Runs;
            var first = XsHeaderCache.Get(options, a);
            int lexes = XsHeaderCache.IncludeNameLexes;
            int recorded = XsHeaderCache.IncludeNamesRecorded;
            var second = XsHeaderCache.Get(options, b);
            Assert.Equal(before + 2, XsHeaderCache.Runs);
            // the embedded headers' include names come from the include-name cache, only the new CustomDefs.xh needs its own:
            // they are those the header run recorded when it lexed the file, no lex of its own
            Assert.Equal(lexes, XsHeaderCache.IncludeNameLexes);
            Assert.Equal(recorded + 1, XsHeaderCache.IncludeNamesRecorded);
            Assert.NotSame(first, second);
            Assert.False(first.HasPragmaOptions);
            Assert.True(second.HasPragmaOptions);
            Assert.DoesNotContain(first.IncludeFiles, f => string.Equals(f, customDefs, StringComparison.OrdinalIgnoreCase));
            Assert.Contains(second.IncludeFiles, f => string.Equals(f, customDefs, StringComparison.OrdinalIgnoreCase));
            XsTokenAdapter.LexFile("FUNCTION F() AS VOID\r\n", options, b, out var antlr);
            Assert.Equal(antlr.ToArray(), second.IncludeFiles.ToArray());
            // the folder without a local header still gets the shared result
            Assert.Same(first, XsHeaderCache.Get(options, Path.Combine(_folder, "c", "x.prg")));
            Assert.Equal(before + 2, XsHeaderCache.Runs);
        }

        [Fact]
        public void HeaderCache_ShadowingHeaderInEarlierIncludePath_NoSharedResultFromBeforeTheClear()
        {
            // mydefs.xh includes sub.xh, found next to mydefs.xh; later a sub.xh appears in the include path p1, which is searched
            // earlier, and shadows it
            var p1 = Path.Combine(_folder, "p1");
            var a = Path.Combine(_folder, "a");
            var c = Path.Combine(_folder, "c");
            Directory.CreateDirectory(p1);
            Directory.CreateDirectory(a);
            Directory.CreateDirectory(c);
            var mydefs = Path.Combine(_folder, "mydefs.xh");
            var sub = Path.Combine(_folder, "sub.xh");
            var shadow = Path.Combine(p1, "sub.xh");
            File.WriteAllText(mydefs, "#include \"sub.xh\"\r\n");
            File.WriteAllText(sub, "");
            var options = Map("dialect:VO", "stddefs:" + mydefs, "i:" + p1);
            UseTestClock();

            var first = XsHeaderCache.Get(options, Path.Combine(a, "x.prg"));
            Assert.Contains(first.IncludeFiles, f => string.Equals(f, sub, StringComparison.OrdinalIgnoreCase));
            // folder c: a conditionals-only lex warms the preprocessor's include cache for c before the shadowing header appears
            XsTokenAdapter.LexFileTokens(string.Empty, options, Path.Combine(c, "y.prg"), conditionalsOnly: true,
                out var warm, out var warmFailed, out _, out _);
            Assert.False(warmFailed);
            Assert.Contains(warm, f => string.Equals(f, sub, StringComparison.OrdinalIgnoreCase));

            File.WriteAllText(shadow, "#pragma options(\"memvar\", on)\r\n");
            // c is new to the header cache (no clear): the native evaluation does not replay the preprocessor's include
            // cache, so c's result has the shadowing header; it is published under the new resolution
            var cResult = XsHeaderCache.Get(options, Path.Combine(c, "x.prg"));
            Assert.Contains(cResult.IncludeFiles, f => string.Equals(f, shadow, StringComparison.OrdinalIgnoreCase));
            Assert.True(cResult.HasPragmaOptions);

            // a re-checks after the interval, sees the new resolution and empties the include caches (the preprocessor's and the
            // native one, whose entry for a's mydefs.xh holds the old nested sub.xh): it runs again, it does not take c's result
            Advance(XsUdcRuleSets.CheckIntervalMs);
            int runs = XsHeaderCache.Runs;
            var second = XsHeaderCache.Get(options, Path.Combine(a, "x.prg"));
            Assert.NotSame(cResult, second);
            Assert.Equal(runs + 1, XsHeaderCache.Runs);
            Assert.Contains(second.IncludeFiles, f => string.Equals(f, shadow, StringComparison.OrdinalIgnoreCase));
            Assert.True(second.HasPragmaOptions);
        }

        public static IEnumerable<object[]> HeaderDialects()
        {
            foreach (var dialect in new[] { "Core", "VO", "XPP", "Harbour", "FoxPro" })
            {
                yield return new object[] { dialect, false };
                yield return new object[] { dialect, true };
            }
        }

        /// <summary>
        /// The native evaluation of the standard header gives the include list and pragma state of the preprocessor run,
        /// and its define state makes the pass mark a file's text as the preprocessor does after the header.
        /// </summary>
        [Theory]
        [MemberData(nameof(HeaderDialects))]
        public void HeaderNative_EqualsAntlrProbe(string dialect, bool memvar)
        {
            var options = memvar ? Map("dialect:" + dialect, "memvar+") : Map("dialect:" + dialect);
            var path = Path.Combine(_folder, "a.prg");
            var native = XsHeaderCache.Get(options, path);
            var antlr = XsHeaderCache.AntlrProbe(options, path);
            Assert.False(antlr.Failed);
            Assert.False(native.Failed);
            Assert.NotEmpty(antlr.IncludeFiles);
            Assert.Equal(antlr.IncludeFiles.ToArray(), native.IncludeFiles.ToArray());
            Assert.Equal(antlr.HasPragmaOptions, native.HasPragmaOptions);
            // the collected list, as a cold run of the preprocessor collects it for a file without pragmas
            Assert.False(native.Pragmas.IsDefault);
            Assert.True(antlr.Pragmas.IsDefault);
            LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.XSharpPreprocessor.ClearIncludeCache();
            XsTokenAdapter.LexFileTokens("x := 1\r\n", options, path, conditionalsOnly: true, out _, out _, out _, out var coldPragmas);
            Assert.Equal(coldPragmas.Select(p => (p.Line, p.State, p.Option)), native.Pragmas.Select(p => (p.Line, p.State, p.Option)));
            Assert.False(antlr.HasDefinesAfter);
            Assert.True(native.HasDefinesAfter);
            Assert.Equal(XsLexRoute.Native, native.PassRoute);
            Assert.False(native.LeavesBlocksOpen);

            Assert.True(native.CloneDefinesAfter()!.IsDefined("XSHARPDEFS_XH"));
            // __MEMVAR__ is an option macro; the other names are #defines of the header files, some only in one dialect's header
            const string probe = "#ifdef __MEMVAR__\r\nx\r\n#endif\r\n" +
                "#ifdef XSHARPDEFS_XH\r\na\r\n#endif\r\n#ifndef SET_XH\r\nb\r\n#endif\r\n#ifdef DBCMD_XH\r\nc\r\n#endif\r\n" +
                "#ifdef XBASEPPCMD_XH\r\nd\r\n#endif\r\n#ifndef FOXPROCMD_XH\r\ne\r\n#endif\r\n#ifdef HARBOURCMD_XH\r\nf\r\n#endif\r\n" +
                "#ifdef MEMVAR_XH\r\ng\r\n#endif\r\n";
            var expected = XsTokenAdapter.LexFileTokens(probe, options, path, conditionalsOnly: true, out _, out var failed);
            Assert.False(failed);
            var tokens = XsNativeLexer.LexThread(probe, options);
            var route = XsNativeConditionals.Run(probe, tokens, native.CloneDefinesAfter()!, new XsNativeIncludes(options, path));
            Assert.Equal(XsLexRoute.Native, route);
            var channels = Enumerable.Range(0, tokens.Count).Select(i => tokens.Channel[i]).ToArray();
            Assert.Equal(expected.Where(t => t.Type != LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer.Eof).Select(t => t.Channel).ToArray(), channels);
        }

        [Fact]
        public void HeaderCache_ChangedHeaderText_IncludeNamesLexedAgain()
        {
            var mydefs = Path.Combine(_folder, "mydefs.xh");
            var sub = Path.Combine(_folder, "sub.xh");
            var sub2 = Path.Combine(_folder, "sub2.xh");
            File.WriteAllText(mydefs, "#include \"sub.xh\"\r\n");
            File.WriteAllText(sub, "");
            File.WriteAllText(sub2, "");
            var options = Map("dialect:VO", "stddefs:" + mydefs);
            var path = Path.Combine(_folder, "a.prg");
            UseTestClock();

            int before = XsHeaderCache.Runs;
            var first = XsHeaderCache.Get(options, path);
            Assert.False(first.Failed);
            Assert.DoesNotContain(first.IncludeFiles, f => string.Equals(f, sub2, StringComparison.OrdinalIgnoreCase));
            int lexes = XsHeaderCache.IncludeNameLexes;
            int recorded = XsHeaderCache.IncludeNamesRecorded;

            File.WriteAllText(mydefs, "#include \"sub.xh\"\r\n#include \"sub2.xh\"\r\n");
            File.SetLastWriteTimeUtc(mydefs, File.GetLastWriteTimeUtc(mydefs).AddSeconds(2));
            Assert.Same(first, XsHeaderCache.Get(options, path));
            Advance(XsUdcRuleSets.CheckIntervalMs);
            var second = XsHeaderCache.Get(options, path);
            Assert.Equal(before + 2, XsHeaderCache.Runs);
            Assert.Contains(second.IncludeFiles, f => string.Equals(f, sub2, StringComparison.OrdinalIgnoreCase));
            // mydefs.xh (new text) and sub2.xh are read again; sub.xh (unchanged) comes from the include-name cache. The two
            // are taken from the header run, which lexed them, not lexed a second time
            Assert.Equal(lexes, XsHeaderCache.IncludeNameLexes);
            Assert.Equal(recorded + 2, XsHeaderCache.IncludeNamesRecorded);
            Assert.Contains(second.IncludeFiles, f => string.Equals(f, sub, StringComparison.OrdinalIgnoreCase));

            // sub2.xh is a probe now: its change is noticed after the interval
            File.WriteAllText(sub2, "#pragma options(\"memvar\", on)\r\n");
            File.SetLastWriteTimeUtc(sub2, File.GetLastWriteTimeUtc(sub2).AddSeconds(2));
            Advance(XsUdcRuleSets.CheckIntervalMs);
            var third = XsHeaderCache.Get(options, path);
            Assert.Equal(before + 3, XsHeaderCache.Runs);
            Assert.True(third.HasPragmaOptions);
        }
    }
}
