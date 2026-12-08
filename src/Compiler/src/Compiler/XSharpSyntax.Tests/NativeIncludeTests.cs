//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using System.Linq;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// <c>#include</c> files on the native conditionals pass (<see cref="XsNativeIncludes"/>) give the same channels
    /// and the same include list as <c>XSharpPreprocessor</c> in ConditionalsOnly mode (<c>XsTokenAdapter.LexFileTokens</c>) for the
    /// same path and options. Every test writes its files to a fresh temp folder, so neither the preprocessor's include caches nor
    /// the native cache hold an entry of another test (the results do not depend on the order the tests run in).
    /// </summary>
    public class NativeIncludeTests
    {
        private static readonly string[] s_dialects = { "Core", "VO", "XPP", "Harbour", "FoxPro" };

        private static XSharpParseOptions Options(string dialect = "Core", params string[] values)
            => XsIdeAdapter.ParseOptionsFor(dialect, new[] { "nostddefs+" }.Concat(values).ToList());

        /// <summary>A fresh folder under the temp folder, deleted on dispose.</summary>
        private sealed class TempFolder : IDisposable
        {
            internal readonly string Path = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "xs-nativeinc-" + Guid.NewGuid().ToString("N"));

            internal TempFolder()
            {
                Directory.CreateDirectory(Path);
            }

            /// <summary>Writes <paramref name="text"/> to the file <paramref name="name"/> (relative, folders created) and returns its full path.</summary>
            internal string Write(string name, string text)
            {
                var full = System.IO.Path.Combine(Path, name);
                Directory.CreateDirectory(System.IO.Path.GetDirectoryName(full)!);
                File.WriteAllText(full, text);
                return full;
            }

            public void Dispose()
            {
                try
                {
                    Directory.Delete(Path, true);
                }
                catch (IOException)
                {
                }
            }
        }

        private sealed class NativeResult
        {
            internal XsLexRoute Route;
            internal int[] Channels = Array.Empty<int>();
            internal ImmutableArray<string> Files;
            internal XsNativeTokens Tokens = null!;
            /// <summary>Includes this parse took from the native cache.</summary>
            internal int Hits;
        }

        /// <summary>The native pass with an <see cref="XsNativeIncludes"/> handler over <paramref name="text"/> as the file <paramref name="path"/>.</summary>
        private static NativeResult RunNative(string text, XSharpParseOptions options, string path)
        {
            var fileName = XsTokenAdapter.PreprocessorFileName(path);
            var tokens = XsNativeLexer.LexThread(text, options);
            var state = XsDefineState.Initial(options, fileName);
            var includes = new XsNativeIncludes(options, fileName);
            var route = XsNativeConditionals.Run(text, tokens, state, includes);
            return new NativeResult
            {
                Route = route,
                Channels = tokens.Channel.Take(tokens.Count).ToArray(),
                Files = includes.SortedFiles(),
                Hits = includes.Hits,
                Tokens = tokens,
            };
        }

        /// <summary>The channels (EOF excluded) and the include list of today's path.</summary>
        private static (int[] Channels, ImmutableArray<string> Files, bool Failed) RunAntlr(string text, XSharpParseOptions options, string path)
        {
            var tokens = XsTokenAdapter.LexFileTokens(text, options, path, conditionalsOnly: true, out var files, out var failed);
            return (tokens.Where(t => t.Type != XSharpLexer.Eof).Select(t => t.Channel).ToArray(), files, failed);
        }

        /// <summary>The native pass runs to the end with the channels and the include list of today's path.</summary>
        private static NativeResult AssertSameAsAntlr(string text, XSharpParseOptions options, string path)
        {
            var expected = RunAntlr(text, options, path);
            Assert.False(expected.Failed);
            var native = RunNative(text, options, path);
            Assert.Equal(XsLexRoute.Native, native.Route);
            Assert.Equal(expected.Channels, native.Channels);
            Assert.Equal(string.Join("\n", expected.Files), string.Join("\n", native.Files));
            return native;
        }

        private static int ChannelOf(NativeResult result, string text, string tokenText, int occurrence = 0)
        {
            var tokens = result.Tokens;
            int seen = 0;
            for (int i = 0; i < tokens.Count; i++)
            {
                if (string.CompareOrdinal(text, tokens.Start[i], tokenText, 0, tokenText.Length) == 0
                    && tokens.Stop[i] - tokens.Start[i] + 1 == tokenText.Length && seen++ == occurrence)
                {
                    return result.Channels[i];
                }
            }
            throw new ArgumentException("token not found: " + tokenText);
        }

        private const string MainFromInc = "#include \"inc.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n";

        [Fact]
        public void Include_DefinesReachMainFile_SameAsAntlr()
        {
            foreach (var dialect in s_dialects)
            {
                using var folder = new TempFolder();
                var inc = folder.Write("inc.xh", "#define FROMINC\r\n");
                var main = folder.Write("main.prg", MainFromInc);
                var native = AssertSameAsAntlr(MainFromInc, Options(dialect), main);
                Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(native, MainFromInc, "x"));
                Assert.Equal(new[] { inc }, native.Files);
            }
        }

        [Fact]
        public void Include_SearchOrder_SameAsAntlr()
        {
            using var folder = new TempFolder();
            var own = folder.Write("inc.xh", "#define FROMINC\r\n");
            var other = folder.Write(Path.Combine("other", "inc.xh"), "#define OTHER\r\n");
            var onlyOther = folder.Write(Path.Combine("other", "only.xh"), "#define ONLY\r\n");
            const string text = "#include \"inc.xh\"\r\n#include \"only.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n#ifdef OTHER\r\ny\r\n#endif\r\n#ifdef ONLY\r\nz\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            var options = Options("Core", "i:" + Path.Combine(folder.Path, "other"));
            var native = AssertSameAsAntlr(text, options, main);
            Assert.Equal(new[] { own, onlyOther }.OrderBy(f => f, StringComparer.Ordinal), native.Files);
            Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(native, text, "x"));
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(native, text, "y"));
            Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(native, text, "z"));

            Assert.Equal(own, XsNativeIncludes.Resolve("inc.xh", main, XsNativeIncludes.IncludeDirs(options, main), null));
            Assert.Equal(onlyOther, XsNativeIncludes.Resolve("only.xh", main, XsNativeIncludes.IncludeDirs(options, main), null));
            Assert.Null(XsNativeIncludes.Resolve("nothere.xh", main, XsNativeIncludes.IncludeDirs(options, main), null));
            Assert.True(File.Exists(other));
        }

        [Fact]
        public void Include_Nested_RelativeToIncludingFile()
        {
            using var folder = new TempFolder();
            var a = folder.Write(Path.Combine("sub", "a.xh"), "#include \"b.xh\"\r\n#define FROMA\r\n");
            var b = folder.Write(Path.Combine("sub", "b.xh"), "#ifndef FROMA\r\n#define FROMB\r\n#endif\r\n");
            const string text = "#include \"sub\\a.xh\"\r\n#ifdef FROMB\r\nx\r\n#endif\r\n#ifdef FROMA\r\ny\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            var native = AssertSameAsAntlr(text, Options(), main);
            Assert.Equal(new[] { a, b }.OrderBy(f => f, StringComparer.Ordinal), native.Files);
            Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(native, text, "x"));
            Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(native, text, "y"));
            Assert.Equal(b, XsNativeIncludes.Resolve("b.xh", main, XsNativeIncludes.IncludeDirs(Options(), main), a));
            Assert.Null(XsNativeIncludes.Resolve("b.xh", main, XsNativeIncludes.IncludeDirs(Options(), main), null));
        }

        [Fact]
        public void Include_Missing_SameAsAntlr()
        {
            using var folder = new TempFolder();
            const string text = "#include \"nothere.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\ny\r\n";
            var main = folder.Write("main.prg", text);
            var native = AssertSameAsAntlr(text, Options(), main);
            Assert.Empty(native.Files);
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(native, text, "x"));
        }

        [Fact]
        public void Include_Cycle_SameAsAntlr()
        {
            using var folder = new TempFolder();
            folder.Write("a.xh", "#define FROMA\r\n#include \"b.xh\"\r\n#define AFTERB\r\n");
            folder.Write("b.xh", "#ifdef FROMB\r\n#define SECONDB\r\n#endif\r\n#define FROMB\r\n#include \"a.xh\"\r\n");
            folder.Write("c.xh", "#ifdef FROMC\r\n#define SECONDC\r\n#endif\r\n#define FROMC\r\n#include \"c.xh\"\r\n");
            const string text = "#include \"a.xh\"\r\n#include \"c.xh\"\r\n#ifdef SECONDB\r\nx\r\n#endif\r\n#ifdef AFTERB\r\ny\r\n#endif\r\n#ifdef SECONDC\r\nz\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            AssertSameAsAntlr(text, Options(), main);
        }

        [Fact]
        public void Include_MaxDepth_SameAsAntlr()
        {
            using var folder = new TempFolder();
            for (int i = 0; i < 20; i++)
            {
                folder.Write("d" + i + ".xh", "#define D" + i + "\r\n#include \"d" + (i + 1) + ".xh\"\r\n");
            }
            folder.Write("d20.xh", "#define D20\r\n");
            var text = "#include \"d0.xh\"\r\n" + string.Concat(Enumerable.Range(14, 7).Select(i => "#ifdef D" + i + "\r\nx" + i + "\r\n#endif\r\n"));
            var main = folder.Write("main.prg", text);
            var native = AssertSameAsAntlr(text, Options(), main);
            Assert.Equal(16, native.Files.Length);
        }

        [Fact]
        public void Include_CacheHit_SameResult()
        {
            using var folder = new TempFolder();
            folder.Write("inc.xh", "#define FROMINC\r\n#ifdef FROMMAIN\r\n#define BOTH\r\n#endif\r\n");
            const string text = "#define FROMMAIN\r\n#include \"inc.xh\"\r\n#ifdef BOTH\r\nx\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            int hits = XsNativeIncludes.CacheHits;
            var first = AssertSameAsAntlr(text, Options(), main);
            Assert.Equal(0, first.Hits);
            var second = AssertSameAsAntlr(text, Options(), main);
            Assert.Equal(1, second.Hits);
            Assert.True(XsNativeIncludes.CacheHits >= hits + 1);
            Assert.Equal(first.Channels, second.Channels);
            Assert.Equal(first.Files.ToArray(), second.Files.ToArray());

            // another define state before the include is another key: no hit, BOTH is not defined
            const string other = "#include \"inc.xh\"\r\n#ifdef BOTH\r\nx\r\n#endif\r\n";
            var third = AssertSameAsAntlr(other, Options(), main);
            Assert.Equal(0, third.Hits);
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(third, other, "x"));
        }

        [Fact]
        public void Include_ChangedFile_Reread()
        {
            using var folder = new TempFolder();
            var inc = folder.Write("inc.xh", "#define FROMINC\r\n");
            var main = folder.Write("main.prg", MainFromInc);
            var first = AssertSameAsAntlr(MainFromInc, Options(), main);
            Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(first, MainFromInc, "x"));

            var written = File.GetLastWriteTimeUtc(inc);
            File.WriteAllText(inc, "#define OTHER\r\n");
            File.SetLastWriteTimeUtc(inc, written.AddMinutes(1));
            var second = AssertSameAsAntlr(MainFromInc, Options(), main);
            Assert.Equal(0, second.Hits);
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(second, MainFromInc, "x"));
        }

        /// <summary>
        /// An include with a stray <c>#else</c> / <c>#endif</c>, included first on an empty <c>#if</c> stack (the
        /// directive is ignored) and then inside a block (it pops that block). The second include must not be served from the
        /// entry of the first. Reference: the cold preprocessor, i.e. the full run (no conditionals-only include cache; that
        /// cache has the same hole, so even right after <c>ClearIncludeCache()</c> its second include replays the first).
        /// </summary>
        public static IEnumerable<object[]> StrayDirective() => new[]
        {
            // #else pops the FOO block and pushes inactive: y excluded
            new object[] { "#else\r\n", "#define FOO\r\n#include \"x.xh\"\r\n#ifdef FOO\r\n#include \"x.xh\"\r\ny\r\n#endif\r\n", "y", XSharpLexer.DEFOUTCHANNEL },
            // #endif closes the inner FOO block, the next #endif the outer one, the #else is stray: y active
            new object[] { "#endif\r\n", "#define FOO\r\n#include \"x.xh\"\r\n#ifdef FOO\r\n#ifdef FOO\r\n#include \"x.xh\"\r\n#endif\r\n#else\r\ny\r\n#endif\r\n", "y", XSharpLexer.DefaultTokenChannel },
        };

        [Theory, MemberData(nameof(StrayDirective))]
        public void Include_StrayElseEndif_CacheEqualsColdRun(string include, string text, string token, int channel)
        {
            using var folder = new TempFolder();
            folder.Write("x.xh", include);
            var main = folder.Write("main.prg", text);
            var options = Options();
            var cold = XsTokenAdapter.LexFileTokens(text, options, main, conditionalsOnly: false, out var coldFiles, out var coldFailed);
            Assert.False(coldFailed);
            var expected = cold.Where(t => t.Type != XSharpLexer.Eof).Select(t => t.Channel).ToArray();

            var first = RunNative(text, options, main);
            var second = RunNative(text, options, main);
            Assert.True(second.Hits > first.Hits);
            foreach (var native in new[] { first, second })
            {
                Assert.Equal(XsLexRoute.Native, native.Route);
                Assert.Equal(expected, native.Channels);
                Assert.Equal(coldFiles.ToArray(), native.Files.ToArray());
                Assert.Equal(channel, ChannelOf(native, text, token));
            }
        }

        /// <summary>A nested include that changed is noticed on a hit of the outer include (its timestamp is checked).</summary>
        [Fact]
        public void Include_ChangedNestedFile_Reread()
        {
            using var folder = new TempFolder();
            folder.Write("outer.xh", "#include \"inner.xh\"\r\n");
            var inner = folder.Write("inner.xh", "#define FROMINC\r\n");
            const string text = "#include \"outer.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            AssertSameAsAntlr(text, Options(), main);
            var written = File.GetLastWriteTimeUtc(inner);
            File.WriteAllText(inner, "#define OTHER\r\n");
            File.SetLastWriteTimeUtc(inner, written.AddMinutes(1));
            var second = AssertSameAsAntlr(text, Options(), main);
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(second, text, "x"));
        }

        /// <summary>
        /// Includes without a final new line. The lexer ends the last line with an EOS all the same, unless it ends with a
        /// <c>;</c>: then it has no line end, and the preprocessor reads it together with the next line of the including file.
        /// </summary>
        public static IEnumerable<object[]> NoFinalNewLine() => new[]
        {
            new object[] { "#define FROMINC", "#include \"inc.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\ny\r\n" },
            new object[] { "#define FROMINC", "#include \"inc.xh\"\r\nx := 1\r\n#ifdef FROMINC\r\ny\r\n#endif\r\n" },
            new object[] { "#define FROMINC", "#include \"inc.xh\"\r\n" },
            new object[] { "#define FROMINC", "#include \"inc.xh\"" },
            new object[] { "#define A 1\r\n#ifdef A\r\n#define B\r\n#endif", "#ifdef U\r\n#include \"inc.xh\"\r\nx\r\n#endif\r\n#ifdef B\r\ny\r\n#endif\r\n" },
            new object[] { "#define A 1\r\n#ifdef A\r\n#define B\r\n#endif", "#include \"inc.xh\"\r\n#ifdef B\r\ny\r\n#endif\r\nz\r\n" },
            new object[] { "#ifdef FROMMAIN", "#define FROMMAIN\r\n#include \"inc.xh\"\r\n\r\nx\r\n#else\r\ny\r\n#endif\r\n" },
            new object[] { "#ifndef FROMMAIN", "#define FROMMAIN\r\n#include \"inc.xh\"\r\nx\r\n#else\r\ny\r\n#endif\r\nz\r\n" },
            new object[] { "#undef FROMMAIN", "#define FROMMAIN\r\n#include \"inc.xh\"\r\n#ifdef FROMMAIN\r\nx\r\n#endif\r\n" },
            new object[] { "#undef", "#define FROMMAIN\r\n#include \"inc.xh\"\r\nFROMMAIN\r\n#ifdef FROMMAIN\r\nx\r\n#endif\r\n" },
            new object[] { "#if", "#include \"inc.xh\"\r\n 1\r\nx\r\n#endif\r\n" },
            new object[] { "#ifdef", "#include \"inc.xh\"\r\nU\r\nx\r\n#endif\r\n" },
            new object[] { "// comment only", "#include \"inc.xh\"\r\n#ifdef FROMMAIN\r\nx\r\n#endif\r\n" },
            new object[] { "#define FROMINC\r\n/* comment */", "#include \"inc.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n" },
            new object[] { "#region R", "#include \"inc.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n" },
            new object[] { "x ;", "#ifdef U\r\n#endif\r\n#include \"inc.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n" },
            new object[] { "x ;", "#include \"inc.xh\"\r\n" },
            new object[] { "x ;", "#include \"inc.xh\"" },
            new object[] { "#define FROMINC ;", "#include \"inc.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n" },
            new object[] { "#ifdef U ;", "#include \"inc.xh\"\r\nx\r\n#endif\r\ny\r\n" },
            new object[] { "#define FROMINC\r\n#ifdef FROMINC\r\n#undef FROMINC\r\n#endif ;", "#include \"inc.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\ny\r\n" },
            new object[] { "x ;", "#ifdef U\r\n#else\r\n#include \"inc.xh\"\r\n#endif\r\n#ifdef U\r\nx\r\n#endif\r\n" },
            new object[] { "#ifdef U\r\nx ;", "#include \"inc.xh\"\r\ny\r\n#endif\r\nz\r\n" },
            new object[] { "#include \"nested.xh\"\r\n", "#include \"inc.xh\"\r\n#ifdef FROMNESTED\r\nx\r\n#endif\r\nz\r\n" },
            new object[] { "#ifdef U\r\n#include \"nested.xh\"\r\n#else", "#include \"inc.xh\"\r\n#ifdef FROMNESTED\r\nx\r\n#endif\r\nz\r\n#endif\r\n" },
        };

        [Theory, MemberData(nameof(NoFinalNewLine))]
        public void Include_NoFinalNewLine_SameAsAntlr(string include, string text)
        {
            foreach (var dialect in new[] { "Core", "VO" })
            {
                using var folder = new TempFolder();
                folder.Write("inc.xh", include);
                folder.Write("nested.xh", "#define FROMNESTED");
                var main = folder.Write("main.prg", text);
                AssertSameAsAntlr(text, Options(dialect), main);
            }
        }

        /// <summary>
        /// An include ending with <c>x ;</c> and no new line: the lexer ends the line with an EOS (the <c>;</c> is a line
        /// continuation), so the next line of the including file (<c>#ifdef U</c>) is a line of its own and y is excluded.
        /// </summary>
        [Fact]
        public void Include_LineContinuationAtEnd_NextLineOnItsOwn()
        {
            using var folder = new TempFolder();
            folder.Write("inc.xh", "x ;");
            const string text = "#include \"inc.xh\"\r\n#ifdef U\r\ny\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            var native = AssertSameAsAntlr(text, Options(), main);
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(native, text, "y"));
        }

        /// <summary>Nested includes without a final new line at the end of includes without one.</summary>
        [Fact]
        public void Include_NoFinalNewLine_Chained_SameAsAntlr()
        {
            using var folder = new TempFolder();
            folder.Write("inc.xh", "#define FROMINC\r\n#ifdef FROMINC\r\n#include \"nested.xh\"\r\n");
            folder.Write("nested.xh", "#ifdef FROMINC\r\n#define FROMNESTED\r\n#else ;");
            const string text = "#include \"inc.xh\"\r\n#ifdef FROMNESTED\r\nx\r\n#endif\r\ny\r\n#endif\r\nz\r\n";
            var main = folder.Write("main.prg", text);
            AssertSameAsAntlr(text, Options(), main);

            folder.Write("inc2.xh", "#include \"nested2.xh\"\r\nx ;");
            folder.Write("nested2.xh", "y ;");
            const string text2 = "#include \"inc2.xh\"\r\n#ifdef U\r\nz\r\n#endif\r\n";
            var native = AssertSameAsAntlr(text2, Options(), main);
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(native, text2, "z"));
        }

        /// <summary>
        /// An include whose last line has no line end (the lexer does not produce one: here the final EOS is dropped by hand) takes
        /// today's path: the preprocessor would read that line together with the next line of the including file.
        /// </summary>
        [Fact]
        public void RunInclude_LastLineWithoutLineEnd_Routes()
        {
            var options = Options();
            const string text = "#define A";
            var tokens = new XsNativeTokens();
            new XsNativeLexer().Lex(text, options, tokens);
            Assert.Equal(XSharpLexer.EOS, tokens.Type[tokens.Count - 1]);
            var state = XsDefineState.Initial(options, "x.prg");
            var includes = new XsNativeIncludes(options, "x.prg");
            Assert.Equal(XsLexRoute.Native, XsNativeConditionals.RunInclude(text, tokens, state, includes, new XsPpConditions()));
            Assert.True(state.IsDefined("A"));

            tokens.Count--;
            Assert.Equal(XsLexRoute.AntlrIncludeText, XsNativeConditionals.RunInclude(text, tokens, XsDefineState.Initial(options, "x.prg"), includes, new XsPpConditions()));
            // white space and comments without a line end are no line
            const string comment = "// c";
            new XsNativeLexer().Lex(comment, options, tokens);
            Assert.Equal(XsLexRoute.Native, XsNativeConditionals.RunInclude(comment, tokens, XsDefineState.Initial(options, "x.prg"), includes, new XsPpConditions()));
        }

        /// <summary>The <c>#if</c> blocks of an include and of the including file share one stack, as in the preprocessor.</summary>
        public static IEnumerable<object[]> Unbalanced() => new[]
        {
            new object[] { "#ifdef FROMMAIN\r\n", "#include \"inc.xh\"\r\nx\r\n#endif\r\ny\r\n" },
            new object[] { "#ifndef FROMMAIN\r\n", "#define FROMMAIN\r\n#include \"inc.xh\"\r\nx\r\n#else\r\ny\r\n#endif\r\nz\r\n" },
            new object[] { "#endif\r\n", "#ifdef FROMMAIN\r\n#include \"inc.xh\"\r\nx\r\n#endif\r\ny\r\n" },
            new object[] { "#endif\r\n", "#ifndef FROMMAIN\r\n#include \"inc.xh\"\r\nx\r\n#else\r\ny\r\n#endif\r\nz\r\n" },
            new object[] { "#else\r\n", "#ifndef FROMMAIN\r\n#include \"inc.xh\"\r\nx\r\n#endif\r\ny\r\n" },
            new object[] { "#else\r\n#define INELSE\r\n#endif\r\n#ifdef INELSE\r\n", "#ifndef FROMMAIN\r\n#include \"inc.xh\"\r\nx\r\n#endif\r\ny\r\n#endif\r\nz\r\n" },
            new object[] { "#endif\r\n#endif\r\n", "#ifndef FROMMAIN\r\n#include \"inc.xh\"\r\nx\r\n#endif\r\ny\r\n" },
        };

        [Theory, MemberData(nameof(Unbalanced))]
        public void Include_Unbalanced_SameAsAntlr(string include, string text)
        {
            using var folder = new TempFolder();
            folder.Write("inc.xh", include);
            var main = folder.Write("main.prg", text);
            AssertSameAsAntlr(text, Options(), main);
            // a second run may take the include from the cache: still the same
            AssertSameAsAntlr(text, Options(), main);
        }

        /// <summary>A VO SDK header whose defines come from a referenced runtime assembly is skipped (isObsoleteIncludeFile).</summary>
        [Fact]
        public void Include_Obsolete_SameAsAntlr()
        {
            using var folder = new TempFolder();
            folder.Write("set.ch", "#define FROMSET\r\n");
            folder.Write("class.ch", "#define FROMCLASS\r\n");
            const string text = "#include \"set.ch\"\r\n#include \"class.ch\"\r\n#ifdef FROMSET\r\nx\r\n#endif\r\n#ifdef FROMCLASS\r\ny\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            var plain = AssertSameAsAntlr(text, Options(), main);
            Assert.Equal(2, plain.Files.Length);
            var specific = new XSharpSpecificCompilationOptions { RuntimeAssemblies = RuntimeAssemblies.XSharpCore };
            specific.SetNoStdDef(true);
            var options = XSharpParseOptions.Default.WithXSharpSpecificOptions(specific);
            Assert.True(options.RuntimeAssemblies.HasFlag(RuntimeAssemblies.XSharpCore));
            var core = AssertSameAsAntlr(text, options, main);
            Assert.Single(core.Files);
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(core, text, "x"));
            Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(core, text, "y"));
        }

        [Fact]
        public void Include_InInactiveBlock_NotIncluded()
        {
            using var folder = new TempFolder();
            folder.Write("inc.xh", "#define FROMINC\r\n");
            const string text = "#ifdef U\r\n#include \"inc.xh\"\r\n#endif\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            var native = AssertSameAsAntlr(text, Options(), main);
            Assert.Empty(native.Files);
        }

        [Fact]
        public void Include_TwiceAndCase_SameAsAntlr()
        {
            using var folder = new TempFolder();
            folder.Write("inc.xh", "#ifdef FROMINC\r\n#define SECOND\r\n#endif\r\n#define FROMINC\r\n");
            const string text = "#include \"inc.xh\"\r\n#include \"INC.XH\"\r\n#ifdef SECOND\r\nx\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            var native = AssertSameAsAntlr(text, Options(), main);
            Assert.Single(native.Files);
        }

        [Fact]
        public void Include_RootedAndRelativePaths_SameAsAntlr()
        {
            using var folder = new TempFolder();
            var inc = folder.Write(Path.Combine("headers", "inc.xh"), "#define FROMINC\r\n");
            folder.Write(Path.Combine("headers", "two.xh"), "#define TWO\r\n");
            folder.Write(Path.Combine("src", "dummy.txt"), "");
            var text = "#include \"" + inc + "\"\r\n#include \"..\\headers/two.xh\"\r\n#ifdef FROMINC\r\nx\r\n#endif\r\n#ifdef TWO\r\ny\r\n#endif\r\n";
            var main = folder.Write(Path.Combine("src", "main.prg"), text);
            var native = AssertSameAsAntlr(text, Options(), main);
            Assert.Equal(2, native.Files.Length);
            Assert.Equal(inc, XsNativeIncludes.Resolve(inc, main, XsNativeIncludes.IncludeDirs(Options(), main), null));
        }

        /// <summary><c>XSharpLexer.HasPPIfdefs</c>: <c>#ifdef</c>, <c>#ifndef</c>, <c>#else</c>, <c>#endif</c>, not <c>#if</c>.</summary>
        [Theory]
        [InlineData("#ifdef A\r\n", true)]
        [InlineData("#ifndef A\r\n", true)]
        [InlineData("#else\r\n", true)]
        [InlineData("#endif\r\n", true)]
        [InlineData("#if 1\r\n", false)]
        [InlineData("#define A\r\n#include \"x.xh\"\r\n", false)]
        public void HasIfdefs_AsLexer(string text, bool expected)
        {
            var options = Options();
            var tokens = new XsNativeTokens();
            new XsNativeLexer().Lex(text, options, tokens);
            Assert.Equal(expected, XsNativeIncludes.HasIfdefs(tokens));
            var lexer = XSharpLexer.Create(text, "x.prg", options);
            lexer.GetTokenStream();
            Assert.Equal(expected, lexer.HasPPIfdefs);
        }

        [Fact]
        public void Include_TextDirective_Routes()
        {
            using var folder = new TempFolder();
            folder.Write("inc.xh", "#text\r\nabc\r\n#endtext\r\n");
            folder.Write("nested.xh", "#include \"inc.xh\"\r\n");
            const string text = "#include \"inc.xh\"\r\nx\r\n";
            var main = folder.Write("main.prg", text);
            Assert.Equal(XsLexRoute.AntlrIncludeText, RunNative(text, Options(), main).Route);
            const string nested = "#include \"nested.xh\"\r\nx\r\n";
            Assert.Equal(XsLexRoute.AntlrIncludeText, RunNative(nested, Options(), main).Route);

            // a #text in the result of a UDC (as in the standard header) is no #text line
            folder.Write("udc.xh", "#xcommand  TEXT TO PRINTER ;\r\n      =>  _TextSave(\"PRINTER\") ;;\r\n          #text QOut, _TextRestore\r\n#define FROMUDC\r\n");
            const string udc = "#include \"udc.xh\"\r\n#ifdef FROMUDC\r\nx\r\n#endif\r\n";
            AssertSameAsAntlr(udc, Options(), main);
        }

        /// <summary>An include of the standard header name: from disk when an include folder has it, otherwise the embedded text.</summary>
        [Fact]
        public void Include_StandardHeader_SameAsAntlr()
        {
            using var folder = new TempFolder();
            const string text = "#include \"XSharpDefs.xh\"\r\n#ifdef __XSHARP__\r\nx\r\n#endif\r\n";
            var main = folder.Write("main.prg", text);
            foreach (var dialect in s_dialects)
            {
                foreach (var options in new[] { Options(dialect), Options(dialect, "memvar+", "vo8+") })
                {
                    var native = AssertSameAsAntlr(text, options, main);
                    Assert.NotEmpty(native.Files);
                    Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(native, text, "x"));
                }
            }
        }

        /// <summary>Includes processed in parallel (the code-model walker): the same results, the cache shared between threads.</summary>
        [Fact]
        public void Include_Parallel_SameAsAntlr()
        {
            using var folder = new TempFolder();
            folder.Write("a.xh", "#define FROMA\r\n#include \"b.xh\"\r\n");
            folder.Write("b.xh", "#ifdef FROMA\r\n#define FROMB\r\n#endif\r\n");
            var texts = new[]
            {
                "#include \"a.xh\"\r\n#ifdef FROMB\r\nx\r\n#endif\r\n",
                "#define FROMB\r\n#include \"b.xh\"\r\n#ifdef FROMA\r\nx\r\n#endif\r\n",
                "#include \"b.xh\"\r\n#ifdef FROMB\r\nx\r\n#endif\r\n",
            };
            var main = folder.Write("main.prg", texts[0]);
            var expected = texts.Select(t => RunAntlr(t, Options(), main)).ToArray();
            var failures = new System.Collections.Concurrent.ConcurrentBag<string>();
            Parallel.For(0, 300, new ParallelOptions { MaxDegreeOfParallelism = 8 }, i =>
            {
                var k = i % texts.Length;
                var native = RunNative(texts[k], Options(), main);
                if (native.Route != XsLexRoute.Native || !native.Channels.SequenceEqual(expected[k].Channels) || !native.Files.SequenceEqual(expected[k].Files))
                {
                    failures.Add(i + ": " + XsLexRoutes.Name(native.Route));
                }
            });
            Assert.Empty(failures);
        }
    }
}
