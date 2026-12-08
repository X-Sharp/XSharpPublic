//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using BenchmarkDotNet.Attributes;
using BenchmarkDotNet.Columns;
using BenchmarkDotNet.Configs;
using BenchmarkDotNet.Engines;
using BenchmarkDotNet.Filters;
using BenchmarkDotNet.Jobs;
using BenchmarkDotNet.Loggers;
using BenchmarkDotNet.Running;
using BenchmarkDotNet.Toolchains.InProcess.Emit;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Bench
{
    /// <summary>One corpus file, read before any measurement (no file IO is timed).</summary>
    public sealed class CorpusText
    {
        public CorpusText(string path, string text, XSharpParseOptions options)
        {
            Path = path;
            Text = text;
            Options = options;
        }

        public string Path { get; }

        public string Text { get; }

        public XSharpParseOptions Options { get; }
    }

    /// <summary>
    /// Full parse of the whole corpus (one benchmark invocation = one pass over all files, single thread):
    /// the new parser (XsSyntaxTree.ParseText, Ide mode) and the existing ANTLR path
    /// (XSharpSyntaxTree.ParseText with an X# path: lexer, preprocessor, ANTLR parser and tree transformation, ParseLevel Complete).
    /// </summary>
    public class ParseBenchmarks
    {
        /// <summary>Set by <see cref="Measurements"/> before BenchmarkDotNet runs this class in process.</summary>
        public static IReadOnlyList<CorpusText> Corpus { get; set; } = Array.Empty<CorpusText>();

        private IReadOnlyList<CorpusText> _files = Array.Empty<CorpusText>();

        [GlobalSetup]
        public void Setup() => _files = Corpus;

        [Benchmark]
        public long NewParser() => ParseAllNew(_files);

        [Benchmark]
        public long AntlrPlusTransform() => ParseAllAntlr(_files, out _);

        /// <summary>
        /// XsSyntaxTree.ParseText of every file with its absolute path (Ide mode), so the preprocessor resolves #include files
        /// as in the editor. Returns the sum of the tree lengths.
        /// </summary>
        public static long ParseAllNew(IReadOnlyList<CorpusText> files)
        {
            long length = 0;
            foreach (var file in files)
            {
                length += XsSyntaxTree.ParseText(SourceText.From(file.Text), file.Options, XsParseMode.Ide, file.Path).Length;
            }
            return length;
        }

        /// <summary>XsTokenAdapter.Lex of every file (the lexer share of the new parser). Returns the token count.</summary>
        public static long LexAllNew(IReadOnlyList<CorpusText> files)
        {
            long tokens = 0;
            foreach (var file in files)
            {
                tokens += XsTokenAdapter.Lex(SourceText.From(file.Text), file.Options).Length;
            }
            return tokens;
        }

        /// <summary>The existing ANTLR + transformation path for every file. Returns the sum of the tree lengths.</summary>
        public static long ParseAllAntlr(IReadOnlyList<CorpusText> files, out int failures)
        {
            long length = 0;
            failures = 0;
            foreach (var file in files)
            {
                try
                {
                    length += XSharpSyntaxTree.ParseText(SourceText.From(file.Text), file.Options, file.Path).Length;
                }
                catch (Exception)
                {
                    failures++;
                }
            }
            return length;
        }

        /// <summary>
        /// Runs both benchmarks with BenchmarkDotNet, in process (the repo's Arcade build props do not support the
        /// generated benchmark projects), monitoring strategy: <paramref name="warmups"/> warm-up and
        /// <paramref name="runs"/> measured iterations of one invocation each. Returns the medians in ms by method name.
        /// </summary>
        public static IReadOnlyDictionary<string, double> RunWithBenchmarkDotNet(IReadOnlyList<CorpusText> corpus, int warmups, int runs, string artifactsPath, string? onlyMethod = null)
        {
            Corpus = corpus;
            var job = Job.Default
                .WithToolchain(new InProcessEmitToolchain(TimeSpan.FromMinutes(60), logOutput: true))
                .WithStrategy(RunStrategy.Monitoring)
                .WithLaunchCount(1)
                .WithWarmupCount(warmups)
                .WithIterationCount(runs)
                .WithInvocationCount(1)
                .WithUnrollFactor(1)
                .WithId("CorpusPass");
            var config = ManualConfig.CreateEmpty()
                .AddJob(job)
                .AddLogger(ConsoleLogger.Default)
                .AddColumnProvider(DefaultColumnProviders.Instance)
                .WithArtifactsPath(artifactsPath)
                .WithOptions(ConfigOptions.DisableLogFile);
            if (onlyMethod != null)
            {
                config = config.AddFilter(new NameFilter(name => name == onlyMethod));
            }
            var summary = BenchmarkRunner.Run<ParseBenchmarks>(config);
            var result = new Dictionary<string, double>();
            foreach (var report in summary.Reports)
            {
                var stats = report.ResultStatistics;
                if (stats != null)
                {
                    result[report.BenchmarkCase.Descriptor.WorkloadMethod.Name] = stats.Median / 1_000_000.0;
                }
            }
            return result;
        }
    }
}
