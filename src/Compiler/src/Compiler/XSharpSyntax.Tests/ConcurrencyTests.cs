//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Diagnostics;
using System.IO;
using System.Linq;
using System.Security.Cryptography;
using System.Text;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Runs ConcurrencyTests alone: the stress test replaces the global <see cref="Trace.Listeners"/>, which would turn
    /// a debug assertion of a test running in parallel into a failure of that test.
    /// </summary>
    [CollectionDefinition(nameof(ConcurrencyCollection), DisableParallelization = true)]
    public class ConcurrencyCollection
    {
    }

    /// <summary>The parser on several threads at once: the green-node cache is static and shared.</summary>
    [Collection(nameof(ConcurrencyCollection))]
    public class ConcurrencyTests
    {
        /// <summary>Parallel rounds after the sequential reference parse.</summary>
        private const int Rounds = 5;

        /// <summary>Seed of the per-round shuffle.</summary>
        private const int ShuffleSeed = 20261013;

        /// <summary>A Debug.Assert / Debug.Fail becomes an exception (and is recorded, in case the parser catches it).</summary>
        private sealed class ThrowingListener : TraceListener
        {
            public readonly ConcurrentQueue<string> Failures = new ConcurrentQueue<string>();

            public override void Fail(string? message, string? detailMessage)
            {
                var text = $"{message} {detailMessage}".Trim();
                Failures.Enqueue(text + Environment.NewLine + new StackTrace(1, false));
                throw new InvalidOperationException("Debug assertion failed: " + text);
            }

            public override void Write(string? message)
            {
            }

            public override void WriteLine(string? message)
            {
            }
        }

        /// <summary>
        /// Deterministic regression guard for the shared green-node cache: a SkippedEntity of three plain tokens (END CLASS EOS) is
        /// cacheable, so a second factory call with the same token list looks it up in the green-node cache. Before the fix
        /// that lookup asserted ("this.IsCacheable" in IsCacheEquivalent); it must stay assert-free.
        /// </summary>
        [Fact]
        public void SkippedEntity_FactoryLookupOfSameTokens_NoAssert()
        {
            var tree = XsSyntaxTree.ParseText(SourceText.From("FUNCTION F()\r\nRETURN 1\r\nEND CLASS\r\nFUNCTION G()\r\n"), XSharpParseOptions.Default);
            var skipped = (InternalSyntax.SkippedEntitySyntax)Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[1]).Green;
            var saved = Trace.Listeners.Cast<TraceListener>().ToArray();
            var listener = new ThrowingListener();
            Trace.Listeners.Clear();
            Trace.Listeners.Add(listener);
            try
            {
                InternalSyntax.XsSyntaxFactory.SkippedEntity(new LanguageService.CodeAnalysis.Syntax.InternalSyntax.SyntaxList<InternalSyntax.XsGreenToken>(skipped.GetSlot(0)));
                Assert.Empty(listener.Failures);
            }
            finally
            {
                Trace.Listeners.Clear();
                Trace.Listeners.AddRange(saved);
            }
        }

        [Fact]
        public void Parse_ParallelCorpusAndCuts_NoAssertAndSameTrees()
        {
            // every corpus file (cut -1) plus the cuts of the truncation theory
            var inputs = Corpus.Files().Select(f => (Path: Corpus.ToRelative(f), Cut: -1))
                .Concat(Corpus.TruncatedSamples().Select(row => (Path: (string)row[0], Cut: (int)row[1])))
                .ToArray();
            var fileTexts = new ConcurrentDictionary<string, string>(StringComparer.OrdinalIgnoreCase);
            SourceText TextOf((string Path, int Cut) input)
                => input.Cut < 0
                    ? SourceText.From(fileTexts.GetOrAdd(input.Path, p => File.ReadAllText(Corpus.ToAbsolute(p))))
                    : Corpus.Truncate(input.Path, input.Cut);

            var saved = Trace.Listeners.Cast<TraceListener>().ToArray();
            var listener = new ThrowingListener();
            Trace.Listeners.Clear();
            Trace.Listeners.Add(listener);
            try
            {
#if DEBUG
                // self-check: the listener must see Debug.Fail of this (Debug) assembly. In a Release build (the CI step)
                // Debug.Fail is compiled out here and Debug.Assert in XSharp.CodeAnalysis (NDEBUG), so only the same-trees part runs.
                Assert.Throws<InvalidOperationException>(() => Debug.Fail("self-check"));
                while (listener.Failures.TryDequeue(out _))
                {
                }
#endif

                // reference: sequential parse; dumps are kept as SHA-256 hashes (the cuts are prefixes, full dumps would be quadratic)
                var reference = new string[inputs.Length];
                for (int i = 0; i < inputs.Length; i++)
                {
                    reference[i] = ParseAndHash(TextOf(inputs[i]), inputs[i].Path);
                }

                var random = new Random(ShuffleSeed);
                var mismatches = new ConcurrentQueue<string>();
                // ProcessorCount, not more: at 2 x ProcessorCount the threads waited 40-210 s per round in locks without a faster round (report 2, follow-up 4)
                var options = new ParallelOptions { MaxDegreeOfParallelism = Environment.ProcessorCount };
                for (int round = 0; round < Rounds; round++)
                {
                    var order = Enumerable.Range(0, inputs.Length).OrderBy(_ => random.Next()).ToArray();
                    int r = round;
                    Parallel.ForEach(order, options, i =>
                    {
                        var hash = ParseAndHash(TextOf(inputs[i]), inputs[i].Path);
                        if (hash != reference[i])
                        {
                            mismatches.Enqueue($"round {r}: {inputs[i].Path} cut {inputs[i].Cut}");
                        }
                    });
                }

                Assert.Empty(listener.Failures);
                Assert.Empty(mismatches);
            }
            finally
            {
                Trace.Listeners.Clear();
                Trace.Listeners.AddRange(saved);
            }
        }

        /// <summary>
        /// The facade on several threads at once, as the code model's walker runs it: every corpus
        /// file parsed in parallel twice gives the same model JSON as a sequential pass.
        /// </summary>
        [Fact]
        public void Facade_ParallelEqualsSequential()
        {
            var files = Corpus.Files().Where(f => Corpus.KnownGapReason(f) == null).ToArray();
            var texts = files.Select(File.ReadAllText).ToArray();
            string ModelOf(int i)
            {
                var dialect = Corpus.DialectFor(files[i]) == XSharpDialect.VO ? "VO" : "Core";
                var options = new XSharp.Syntax.Ide.IdeParseOptions { Dialect = dialect, SourcePath = files[i], Blocks = true, Locals = true, Comments = true };
                var result = XSharp.Syntax.Ide.XsIdeDocument.Parse(texts[i], options).Current;
                var w = new StringWriter();
                XSharp.Syntax.Ide.IdeJson.Write(result.File, w);
                w.Write(string.Join("|", result.IncludeFiles));
                w.Write(string.Join("|", result.Comments.Select(c => c.Line + ":" + c.Column + ":" + c.Text)));
                return w.ToString();
            }
            var reference = Enumerable.Range(0, files.Length).Select(ModelOf).ToArray();
            var mismatches = new ConcurrentQueue<string>();
            var options = new ParallelOptions { MaxDegreeOfParallelism = Environment.ProcessorCount };
            for (int round = 0; round < 2; round++)
            {
                Parallel.For(0, files.Length, options, i =>
                {
                    if (ModelOf(i) != reference[i])
                    {
                        mismatches.Enqueue(Corpus.ToRelative(files[i]));
                    }
                });
            }
            Assert.Empty(mismatches);
        }

        /// <summary>
        /// Parses, checks the round trip and returns the hash of the <see cref="TreeDump.Full"/> (green structure, trivia
        /// included). Red spans are derived from the green widths, so <see cref="TreeDump.Dump"/> would add nothing here;
        /// <see cref="SpanTests"/> reads them once.
        /// </summary>
        private static string ParseAndHash(SourceText text, string path)
        {
            var tree = XsSyntaxTree.ParseText(text, Corpus.OptionsFor(path));
            var source = text.ToString();
            if (tree.Root.ToFullString() != source)
            {
                throw new InvalidOperationException("Round trip failed: " + path);
            }
            return Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes(TreeDump.Full(tree.Root))));
        }
    }
}
