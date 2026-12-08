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
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The conditionals-only preprocessor mode (<see cref="XSharpPreprocessor.ConditionalsOnly"/>) that the IDE marking uses
    /// must mark exactly the tokens the full preprocessor marks. In <see cref="HeaderCacheCollection"/>, which runs
    /// alone: it counts hits of the preprocessor's process-wide include cache, and since the Ide default is the native lexer
    /// every Ide-level test asks <see cref="XsHeaderCache"/>, whose header runs and probe changes can empty that cache.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public class LightModeMarkingTests
    {
        /// <summary>
        /// For every Core/VO corpus file (with its absolute path, so includes resolve as in the editor) the per-token channel
        /// array and the included files after the light run equal those after a full run with MarkInactiveCode. The files run
        /// in parallel; every mismatch is collected before the test fails.
        /// </summary>
        /// <remarks>
        /// The corpus runs twice: the first pass fills the conditionals-only include cache (and compares while it fills), the
        /// second pass compares with the cache warm and must take includes from it.
        /// </remarks>
        [Fact]
        public void LightMode_MarkingEqualsFullMode()
        {
            CompareCorpus();
            int hits = CompareCorpus();
            Assert.True(hits >= Corpus.Files().Count, $"the second pass must take the standard header from the include cache (hits: {hits})");
        }

        /// <returns>The includes the light runs of this pass took from the include cache.</returns>
        private static int CompareCorpus()
        {
            var files = Corpus.Files();
            var mismatches = new ConcurrentQueue<string>();
            int markedTokens = 0;
            int filesWithMarking = 0;
            int cacheHits = 0;
            Parallel.ForEach(files, new ParallelOptions { MaxDegreeOfParallelism = Environment.ProcessorCount }, file =>
            {
                var text = File.ReadAllText(file);
                var options = Corpus.OptionsFor(file);
                var full = XsTokenAdapter.LexFileTokens(text, options, file, conditionalsOnly: false, out var fullIncludes, out var fullFailed);
                var light = XsTokenAdapter.LexFileTokens(text, options, file, conditionalsOnly: true, out var lightIncludes, out var lightFailed, out var hits);
                Interlocked.Add(ref cacheHits, hits);
                var rel = Corpus.ToRelative(file);
                Assert.False(fullFailed, rel);
                if (fullFailed != lightFailed)
                {
                    mismatches.Enqueue($"{rel}: preprocessor failed full={fullFailed} light={lightFailed}");
                    return;
                }
                if (!fullIncludes.SequenceEqual(lightIncludes))
                {
                    mismatches.Enqueue($"{rel}: includes full=[{string.Join(", ", fullIncludes)}] light=[{string.Join(", ", lightIncludes)}]");
                }
                if (full.Count != light.Count)
                {
                    mismatches.Enqueue($"{rel}: token count full={full.Count} light={light.Count}");
                    return;
                }
                int marked = 0;
                for (int i = 0; i < full.Count; i++)
                {
                    if (full[i].Channel != light[i].Channel)
                    {
                        mismatches.Enqueue($"{rel}({full[i].Line},{full[i].Column + 1}): token '{full[i].Text}' channel full={full[i].Channel} light={light[i].Channel}");
                        return;
                    }
                    if (full[i].Channel == XSharpLexer.DEFOUTCHANNEL)
                    {
                        marked++;
                    }
                }
                if (marked > 0)
                {
                    Interlocked.Add(ref markedTokens, marked);
                    Interlocked.Increment(ref filesWithMarking);
                }
            });
            Assert.True(mismatches.IsEmpty, $"{mismatches.Count} file(s) differ:{Environment.NewLine}{string.Join(Environment.NewLine, mismatches.OrderBy(m => m, StringComparer.Ordinal).Take(50))}");
            // the corpus has inactive code (e.g. #ifdef blocks in the runtime), otherwise the comparison would prove nothing
            Assert.True(filesWithMarking > 0 && markedTokens > 0, $"no marked tokens in the corpus ({filesWithMarking} files, {markedTokens} tokens)");
            return cacheHits;
        }

        private const string UdcSource = "#command FOO <x> => QOut(<x>)\n#translate BAR => 42\n#define PF(x) ((x) + 1)\n#ifdef NOTDEFINED\nFOO 1\n#endif\nFUNCTION A() AS INT\nRETURN PF(BAR)\n";

        private static XSharpPreprocessor Run(string source, XSharpParseOptions options, bool conditionalsOnly, out IList<IToken> tokens, string fileName = "")
        {
            var lexer = XSharpLexer.Create(source, fileName, options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var pp = new XSharpPreprocessor(lexer, stream, options, fileName, Encoding.Unicode, SourceHashAlgorithm.None, new List<ParseErrorData>(), markInactiveCode: true, conditionalsOnly: conditionalsOnly);
            pp.PreProcess();
            tokens = stream.GetTokens();
            return pp;
        }

        private static XSharpParseOptions NoStdDefOptions()
        {
            var specific = new XSharpSpecificCompilationOptions();
            specific.SetNoStdDef(true);
            return XSharpParseOptions.Default.WithXSharpSpecificOptions(specific);
        }

        /// <summary>
        /// A file with #command, #translate and a pseudo function #define: the full run builds three rules, the light run none
        /// (also none from the standard header), and both mark the #ifdef block.
        /// </summary>
        [Fact]
        public void LightMode_SkipsUdcRules()
        {
            var full = Run(UdcSource, NoStdDefOptions(), conditionalsOnly: false, out var fullTokens);
            Assert.False(full.ConditionalsOnly);
            Assert.Equal(3, full.UdcRuleCount);

            var light = Run(UdcSource, NoStdDefOptions(), conditionalsOnly: true, out var lightTokens);
            Assert.True(light.ConditionalsOnly);
            Assert.Equal(0, light.UdcRuleCount);

            var withHeader = Run(UdcSource, XSharpParseOptions.Default, conditionalsOnly: true, out _);
            Assert.Equal(0, withHeader.UdcRuleCount);
            Assert.NotEmpty(withHeader.IncludedFiles);

            Assert.Contains(fullTokens, t => t.Line == 5 && t.Channel == XSharpLexer.DEFOUTCHANNEL);
            Assert.Equal(fullTokens.Select(t => t.Channel), lightTokens.Select(t => t.Channel));
        }

        /// <summary>Includes "inc.xh" from its own folder, then two blocks: line 3 depends on FOO, line 6 on BAR.</summary>
        private const string IncludingSource = "#include \"inc.xh\"\n#ifdef FOO\nx := 1\n#endif\n#ifdef BAR\ny := 2\n#endif\n";

        /// <summary>A fresh folder (unique, so no cache entry of another test matches) with main.prg and inc.xh.</summary>
        private static string MakeFolder(string include)
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-lightmode-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            File.WriteAllText(Path.Combine(folder, "main.prg"), IncludingSource);
            File.WriteAllText(Path.Combine(folder, "inc.xh"), include);
            return folder;
        }

        private static bool IsMarked(IList<IToken> tokens, int line)
        {
            var onLine = tokens.Where(t => t.Line == line && t.Type != XSharpLexer.EOS && t.Channel != XSharpLexer.Hidden).ToList();
            Assert.NotEmpty(onLine);
            return onLine.All(t => t.Channel == XSharpLexer.DEFOUTCHANNEL);
        }

        private static XSharpPreprocessor RunFolder(string folder, XSharpParseOptions options, out IList<IToken> tokens)
            => Run(IncludingSource, options, conditionalsOnly: true, out tokens, Path.Combine(folder, "main.prg"));

        /// <summary>The second parse of the same file takes the include from the cache, with the same marking and included files.</summary>
        [Fact]
        public void LightMode_CacheHit_SameMarkingAndIncludeFiles()
        {
            var folder = MakeFolder("#define FOO\n");
            try
            {
                var first = RunFolder(folder, NoStdDefOptions(), out var firstTokens);
                var second = RunFolder(folder, NoStdDefOptions(), out var secondTokens);
                Assert.Equal(0, first.IncludeCacheHits);
                Assert.Equal(1, second.IncludeCacheHits);
                Assert.False(IsMarked(secondTokens, 3));
                Assert.True(IsMarked(secondTokens, 6));
                Assert.Equal(firstTokens.Select(t => t.Channel), secondTokens.Select(t => t.Channel));
                Assert.Equal(first.IncludedFiles.Keys.OrderBy(k => k, StringComparer.Ordinal), second.IncludedFiles.Keys.OrderBy(k => k, StringComparer.Ordinal));
                Assert.Single(second.IncludedFiles);
            }
            finally
            {
                Directory.Delete(folder, true);
            }
        }

        /// <summary>A rewritten include (another #define, newer timestamp) is processed again: the new define wins.</summary>
        [Fact]
        public void LightMode_IncludeChanged_CacheInvalidated()
        {
            var folder = MakeFolder("#define FOO\n");
            try
            {
                RunFolder(folder, NoStdDefOptions(), out _);
                var cached = RunFolder(folder, NoStdDefOptions(), out var cachedTokens);
                Assert.Equal(1, cached.IncludeCacheHits);
                Assert.False(IsMarked(cachedTokens, 3));
                Assert.True(IsMarked(cachedTokens, 6));

                var include = Path.Combine(folder, "inc.xh");
                var before = File.GetLastWriteTimeUtc(include);
                File.WriteAllText(include, "#define BAR\n");
                File.SetLastWriteTimeUtc(include, before.AddSeconds(10));

                var changed = RunFolder(folder, NoStdDefOptions(), out var changedTokens);
                Assert.Equal(0, changed.IncludeCacheHits);
                Assert.True(IsMarked(changedTokens, 3));
                Assert.False(IsMarked(changedTokens, 6));
            }
            finally
            {
                Directory.Delete(folder, true);
            }
        }

        /// <summary>The same include with and without a project define: each state gets its own cache entry and result.</summary>
        [Fact]
        public void LightMode_DifferentInputDefines_SeparateEntries()
        {
            var folder = MakeFolder("#ifdef PROJ\n#define FOO\n#else\n#define BAR\n#endif\n");
            try
            {
                var plain = NoStdDefOptions();
                var withProj = (XSharpParseOptions)plain.WithPreprocessorSymbols("PROJ");
                for (int round = 0; round < 2; round++)
                {
                    var a = RunFolder(folder, withProj, out var aTokens);
                    var b = RunFolder(folder, plain, out var bTokens);
                    Assert.Equal(round, a.IncludeCacheHits);
                    Assert.Equal(round, b.IncludeCacheHits);
                    // PROJ: FOO defined, line 6 (BAR) inactive; without PROJ the other way round
                    Assert.False(IsMarked(aTokens, 3));
                    Assert.True(IsMarked(aTokens, 6));
                    Assert.True(IsMarked(bTokens, 3));
                    Assert.False(IsMarked(bTokens, 6));
                }
            }
            finally
            {
                Directory.Delete(folder, true);
            }
        }

        /// <summary>
        /// outer.xh includes missing.xh, which does not exist yet: outer.xh must not be cached, so once missing.xh is created
        /// (its #define controls a block of main.prg) the next parse sees it.
        /// </summary>
        [Fact]
        public void LightMode_MissingNestedInclude_NotCached()
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-lightmode-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                const string main = "#include \"outer.xh\"\n#ifdef FOO\nx := 1\n#endif\n";
                var mainPath = Path.Combine(folder, "main.prg");
                File.WriteAllText(mainPath, main);
                File.WriteAllText(Path.Combine(folder, "outer.xh"), "#include \"missing.xh\"\n");

                var first = Run(main, NoStdDefOptions(), conditionalsOnly: true, out var firstTokens, mainPath);
                Assert.True(IsMarked(firstTokens, 3));
                var again = Run(main, NoStdDefOptions(), conditionalsOnly: true, out _, mainPath);
                Assert.Equal(0, again.IncludeCacheHits);

                File.WriteAllText(Path.Combine(folder, "missing.xh"), "#define FOO\n");
                var created = Run(main, NoStdDefOptions(), conditionalsOnly: true, out var createdTokens, mainPath);
                Assert.Equal(0, created.IncludeCacheHits);
                Assert.False(IsMarked(createdTokens, 3));
                Assert.Contains(created.IncludedFiles.Keys, k => k.EndsWith("missing.xh", StringComparison.OrdinalIgnoreCase));

                // now everything resolves, so the include is cached and the next parse takes it from the cache
                var cached = Run(main, NoStdDefOptions(), conditionalsOnly: true, out var cachedTokens, mainPath);
                Assert.Equal(1, cached.IncludeCacheHits);
                Assert.False(IsMarked(cachedTokens, 3));
            }
            finally
            {
                Directory.Delete(folder, true);
            }
        }

        /// <summary>
        /// The embedded standard headers are loaded on first use. Many threads use them at once right after a reset: every
        /// thread must find the standard header (before the fix the table was published empty and filled afterwards).
        /// </summary>
        [Fact]
        public void EmbeddedHeaders_ParallelFirstUse_AllThreadsFindTheHeader()
        {
            int threads = Math.Max(8, Environment.ProcessorCount);
            for (int round = 0; round < 50; round++)
            {
                XSharpPreprocessor.ResetEmbeddedHeaders();
                var results = new string?[threads];
                using var barrier = new Barrier(threads);
                var workers = Enumerable.Range(0, threads).Select(i => new Thread(() =>
                {
                    barrier.SignalAndWait();
                    results[i] = XSharpPreprocessor.GetEmbeddedHeader("xsharpdefs");
                })).ToList();
                workers.ForEach(w => w.Start());
                workers.ForEach(w => w.Join());
                Assert.All(results, r => Assert.False(string.IsNullOrEmpty(r)));
            }
        }
    }
}
