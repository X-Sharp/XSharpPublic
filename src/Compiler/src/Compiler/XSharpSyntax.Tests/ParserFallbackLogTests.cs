//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The fallback log of the compiler (XSHARP_PARSER_LOG): one line per file that falls back to ANTLR in a new-parser mode, and in
    /// xs-verify mode per file whose bridged tree differs. It lets the compiler suite count the fallbacks, which the suite's own
    /// log drops for every test that passes.
    /// </summary>
    [Collection(nameof(CompilerLexerEnvironmentCollection))]
    public class ParserFallbackLogTests
    {
        // the bridge has no builder for an attribute on a later type parameter: the file falls back to ANTLR
        private const string FallbackSource = "CLASS C<T, [Obsolete] U>\r\nEND CLASS\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n";
        private const string BridgedSource = "FUNCTION F() AS INT\r\nRETURN 1\r\n";
        private const string SyntaxErrorSource = "FUNCTION F() AS INT\r\nRETURN (1\r\n";

        private static string TempLog() => Path.Combine(Path.GetTempPath(), "parser-fallback-" + Guid.NewGuid().ToString("N") + ".log");

        private static void Parse(string source, string mode, string? log, string path)
        {
            var options = XSharpParseOptions.Default.WithXSharpSpecificOptions(
                new XSharpSpecificCompilationOptions { ParserMode = mode, LexerMode = "native", ParserLog = log ?? string.Empty });
            SyntaxFactory.ParseSyntaxTree(source, options, path);
        }

        private static string[] Lines(string log) => File.Exists(log) ? File.ReadAllLines(log) : Array.Empty<string>();

        [Theory]
        [InlineData("xs")]
        [InlineData("xs-verify")]
        public void Fallback_WritesFileAndReason(string mode)
        {
            var log = TempLog();
            try
            {
                Parse(FallbackSource, mode, log, "fallback.prg");
                var line = Assert.Single(Lines(log));
                Assert.StartsWith("fallback.prg|not bridged: typeparameters", line);
            }
            finally
            {
                File.Delete(log);
            }
        }

        [Theory]
        [InlineData("xs")]
        [InlineData("xs-verify")]
        [InlineData("antlr")]
        public void BridgedAndSyntaxErrorFiles_WriteNothing(string mode)
        {
            var log = TempLog();
            try
            {
                Parse(BridgedSource, mode, log, "ok.prg");
                Parse(SyntaxErrorSource, mode, log, "error.prg");
                Assert.Empty(Lines(log));
            }
            finally
            {
                File.Delete(log);
            }
        }

        [Fact]
        public void AntlrMode_WritesNothing()
        {
            var log = TempLog();
            try
            {
                Parse(FallbackSource, "antlr", log, "fallback.prg");
                Assert.Empty(Lines(log));
            }
            finally
            {
                File.Delete(log);
            }
        }

        [Fact]
        public void NoLog_NoThrow()
        {
            Parse(FallbackSource, "xs", null, "fallback.prg");
        }

        [Fact]
        public void LogFallback_ParallelAppends_KeepEveryLine()
        {
            var log = TempLog();
            try
            {
                Parallel.For(0, 200, new ParallelOptions { MaxDegreeOfParallelism = 16 }, i => CompilerBridge.LogFallback(log, "f" + i + ".prg", "reason\r\nsecond line"));
                var lines = Lines(log);
                Assert.Equal(200, lines.Length);
                Assert.Equal(200, lines.Distinct().Count());
                Assert.All(lines, l => Assert.EndsWith("|reason  second line", l));
            }
            finally
            {
                File.Delete(log);
            }
        }

        // the name of the machine-wide mutex of a log file (FNV-1a of the lower-case path), as CompilerBridge.LogFallback derives it
        private static string MutexName(string logPath)
        {
            uint hash = 2166136261;
            foreach (var c in logPath.ToLowerInvariant())
            {
                hash = (hash ^ c) * 16777619;
            }
            return "XSharpParserLog_" + hash.ToString("x");
        }

        [Fact]
        public void LogFallback_AbandonedMutex_StillWritesAndDoesNotBlockLaterCalls()
        {
            var log = TempLog();
            try
            {
                // a writer that died while holding the mutex: the thread ends without releasing it
                var mutex = new Mutex(false, MutexName(log));
                var owner = new Thread(() => mutex.WaitOne());
                owner.Start();
                owner.Join();
                var work = Task.Run(() =>
                {
                    CompilerBridge.LogFallback(log, "first.prg", "reason");
                    CompilerBridge.LogFallback(log, "second.prg", "reason");
                });
                Assert.True(work.Wait(TimeSpan.FromSeconds(30)), "LogFallback hangs on an abandoned mutex");
                Assert.Equal(new[] { "first.prg|reason", "second.prg|reason" }, Lines(log));
                mutex.Dispose();
            }
            finally
            {
                File.Delete(log);
            }
        }

        [Fact]
        public void CommandLine_ReadsTheEnvironmentVariable()
        {
            var saved = Environment.GetEnvironmentVariable("XSHARP_PARSER_LOG");
            try
            {
                Environment.SetEnvironmentVariable("XSHARP_PARSER_LOG", "fallbacks.log");
                Assert.Equal("fallbacks.log", XSharpCommandLineParser.Default.Parse(new[] { "/dialect:VO" }, AppContext.BaseDirectory, null).ParseOptions.ParserLog);
                Environment.SetEnvironmentVariable("XSHARP_PARSER_LOG", null);
                Assert.Equal(string.Empty, XSharpCommandLineParser.Default.Parse(new[] { "/dialect:VO" }, AppContext.BaseDirectory, null).ParseOptions.ParserLog);
            }
            finally
            {
                Environment.SetEnvironmentVariable("XSHARP_PARSER_LOG", saved);
            }
        }
    }
}
