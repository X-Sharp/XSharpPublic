//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Text;
using System.Text.RegularExpressions;
using BenchmarkDotNet.Attributes;
using BenchmarkDotNet.Columns;
using BenchmarkDotNet.Configs;
using BenchmarkDotNet.Exporters;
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
    /// <summary>
    /// Micro-benchmarks of single costs of the new parser: BenchmarkDotNet's default job in process
    /// (<see cref="InProcessEmitToolchain"/>, as <see cref="ParseBenchmarks"/>) with the memory diagnoser, so every result has the
    /// mean, its error and the allocated bytes per operation. The texts are built once in <see cref="Setup"/>.
    /// Run: <c>XSharp.Syntax.Bench.exe --micro &lt;glob&gt;</c> (the benchmarks whose method name matches; <c>*</c> and <c>?</c>),
    /// artifacts in <c>Artifacts\parser-spike\micro\</c>.
    /// </summary>
    [MemoryDiagnoser]
    public class MicroBenchmarks
    {
        private string _voConcat = string.Empty;
        private string _accessorHeavy = string.Empty;
        private string _memvarHeavy = string.Empty;
        private string _commandHeavy = string.Empty;

        [GlobalSetup]
        public void Setup()
        {
            _accessorHeavy = AccessorHeavyText(500);
            _memvarHeavy = MemvarHeavyText(200, 10);
            _commandHeavy = CommandHeavyText(2000);
            var voFiles = BenchCorpus.Files()
                .Where(f => BenchCorpus.DialectFor(f) == XSharpDialect.VO)
                .Select(f => new CorpusText(f, File.ReadAllText(f), BenchCorpus.OptionsFor(f)))
                .ToList();
            _voConcat = Measurements.Concatenate(voFiles, XSharpDialect.VO, MeasurementSettings.Full.RealConcatLines).Text;
        }

        /// <summary>
        /// XsSyntaxTree.ParseText (Ide mode, no file path) of the VO concatenation of the keystroke runs (the largest VO corpus
        /// files appended to <see cref="MeasurementSettings.RealConcatLines"/> lines), <see cref="BenchCorpus.VoOptions"/>: the
        /// lexer, the preprocessor marking and the parser of one full parse. Returns the tree length.
        /// </summary>
        [Benchmark]
        public int FullParseVoConcat() => XsSyntaxTree.ParseText(SourceText.From(_voConcat), BenchCorpus.VoOptions, XsParseMode.Ide).Length;

        /// <summary>
        /// XsSyntaxTree.ParseText (Ide mode) of a class with 500 multi-line properties (<see cref="AccessorHeavyText"/>): every
        /// statement of every accessor body asks <c>IsAtAccessorBodyEnd</c> (one accessor-keyword scan per call). Returns the
        /// tree length.
        /// </summary>
        [Benchmark]
        public int AccessorHeavy() => XsSyntaxTree.ParseText(SourceText.From(_accessorHeavy), BenchCorpus.VoOptions, XsParseMode.Ide).Length;

        /// <summary>
        /// XsSyntaxTree.ParseText (Ide mode) of a class with 200 methods of ten <c>PRIVATE pN := N</c> lines each
        /// (<see cref="MemvarHeavyText"/>), with the memvar option on: every such line asks <c>IsAtMemberBoundary</c>, which scans the
        /// line for a type clause. Returns the tree length.
        /// </summary>
        [Benchmark]
        public int MemvarHeavy() => XsSyntaxTree.ParseText(SourceText.From(_memvarHeavy), s_voMemvars, XsParseMode.Ide).Length;

        /// <summary>
        /// XsSyntaxTree.ParseText (Ide mode, no file path, the standard header active: its command words are collected) of a function
        /// of 2,000 command lines (<see cref="CommandHeavyText"/>): every line asks the rule words whether its first word is a command
        /// word, the abbreviated ones (<c>REPL</c>, <c>Replace</c>, <c>DELETE</c>) through the four-character key. Returns the
        /// tree length.
        /// </summary>
        [Benchmark]
        public int CommandHeavy() => XsSyntaxTree.ParseText(SourceText.From(_commandHeavy), BenchCorpus.VoOptions, XsParseMode.Ide).Length;

        /// <summary>VO with the memvar option (/memvar), built as <c>TestParser.VOMemvars</c> of the tests builds it.</summary>
        private static readonly XSharpParseOptions s_voMemvars = XSharpParseOptions.Default.WithXSharpSpecificOptions(
            new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.VO, MemVars = true });

        /// <summary>A class with <paramref name="count"/> multi-line properties: a GET and a SET accessor of five statements each, one of them an IF block.</summary>
        internal static string AccessorHeavyText(int count)
        {
            var sb = new StringBuilder();
            sb.Append("CLASS Props\r\n");
            for (int n = 1; n <= count; n++)
            {
                sb.Append("PROPERTY P").Append(n).Append(" AS INT\r\n");
                sb.Append("GET\r\n");
                sb.Append("    LOCAL x := 1 AS INT\r\n");
                sb.Append("    LOCAL y := x + ").Append(n).Append(" AS INT\r\n");
                sb.Append("    IF y > 1\r\n");
                sb.Append("        y := y - 1\r\n");
                sb.Append("    ENDIF\r\n");
                sb.Append("    x := y\r\n");
                sb.Append("    RETURN x\r\n");
                sb.Append("END GET\r\n");
                sb.Append("SET\r\n");
                sb.Append("    LOCAL x := VALUE AS INT\r\n");
                sb.Append("    LOCAL y := x + ").Append(n).Append(" AS INT\r\n");
                sb.Append("    IF y > 1\r\n");
                sb.Append("        y := y - 1\r\n");
                sb.Append("    ENDIF\r\n");
                sb.Append("    x := y\r\n");
                sb.Append("    SELF:Field").Append(n).Append(" := x\r\n");
                sb.Append("END SET\r\n");
                sb.Append("END PROPERTY\r\n");
            }
            sb.Append("END CLASS\r\n");
            return sb.ToString();
        }

        /// <summary>A class with <paramref name="methods"/> methods of <paramref name="lines"/> <c>PRIVATE pN := N</c> lines each.</summary>
        internal static string MemvarHeavyText(int methods, int lines)
        {
            var sb = new StringBuilder();
            sb.Append("CLASS Memvars\r\n");
            for (int m = 1; m <= methods; m++)
            {
                sb.Append("METHOD M").Append(m).Append("() AS VOID\r\n");
                for (int n = 1; n <= lines; n++)
                {
                    sb.Append("    PRIVATE p").Append(n).Append(" := ").Append(n).Append("\r\n");
                }
                sb.Append("    RETURN\r\n");
            }
            sb.Append("END CLASS\r\n");
            return sb.ToString();
        }

        /// <summary>
        /// A function of <paramref name="lines"/> command lines of the standard header (a cycle of <c>SKIP 1</c>, <c>SEEK cKey</c>,
        /// <c>REPLACE fld WITH 1</c>, <c>REPL fld WITH 2</c>, <c>DELETE ALL</c>, <c>Skip 2</c>) and a RETURN.
        /// </summary>
        public static string CommandHeavyText(int lines)
        {
            var cycle = new[] { "SKIP 1", "SEEK cKey", "REPLACE fld WITH 1", "REPL fld WITH 2", "DELETE ALL", "Skip 2" };
            var sb = new StringBuilder();
            sb.Append("FUNCTION Commands() AS VOID\r\n");
            for (int n = 0; n < lines; n++)
            {
                sb.Append("    ").Append(cycle[n % cycle.Length]).Append("\r\n");
            }
            sb.Append("RETURN\r\n");
            return sb.ToString();
        }

        /// <summary>The names of the benchmark methods of this class.</summary>
        public static IReadOnlyList<string> Names()
            => typeof(MicroBenchmarks).GetMethods(BindingFlags.Public | BindingFlags.Instance | BindingFlags.DeclaredOnly)
                .Where(m => m.GetCustomAttribute<BenchmarkAttribute>() != null)
                .Select(m => m.Name)
                .ToList();

        /// <summary>Whether the method name matches the glob (<c>*</c> any text, <c>?</c> one character; case-insensitive; the whole name).</summary>
        public static bool Matches(string glob, string methodName)
        {
            var pattern = "^" + Regex.Escape(glob).Replace("\\*", ".*").Replace("\\?", ".") + "$";
            return Regex.IsMatch(methodName, pattern, RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        }

        /// <summary>
        /// Runs the benchmarks whose name matches <paramref name="glob"/> in this process and prints BenchmarkDotNet's summary;
        /// the GitHub markdown report is written to <c>&lt;artifactsPath&gt;\results</c>.
        /// </summary>
        public static void Run(string glob, string artifactsPath)
        {
            var job = Job.Default
                .WithToolchain(new InProcessEmitToolchain(TimeSpan.FromMinutes(60), logOutput: true))
                .WithId("Micro");
            var config = ManualConfig.CreateEmpty()
                .AddJob(job)
                .AddLogger(ConsoleLogger.Default)
                .AddColumnProvider(DefaultColumnProviders.Instance)
                .AddExporter(MarkdownExporter.GitHub)
                .AddFilter(new NameFilter(name => Matches(glob, name)))
                .WithArtifactsPath(artifactsPath)
                .WithOptions(ConfigOptions.DisableLogFile);
            BenchmarkRunner.Run<MicroBenchmarks>(config);
        }
    }
}
