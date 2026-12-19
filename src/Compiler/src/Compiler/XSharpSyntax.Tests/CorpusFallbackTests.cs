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
using System.Threading;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The files of the corpus that the compiler bridge cannot take (<c>CompilerBridge.TryParse</c> returns null with a reason and no
    /// syntax errors), so that the compiler falls back to ANTLR for them. CorpusFallbacks.txt lists them, one line per file:
    /// path relative to the repository root, dialect and the reason up to its first '('. A file that is fixed must be removed from
    /// the list; a new fallback must not appear.
    /// </summary>
    public sealed class CorpusFallbackTests
    {
        [Fact]
        public void CorpusFallbacks_AreTheKnownOnes()
        {
            var known = KnownLines(File.ReadAllLines(Path.Combine(AppContext.BaseDirectory, "CorpusFallbacks.txt")));
            var actual = Collect();
            var added = actual.Except(known, StringComparer.Ordinal).ToList();
            var removed = known.Except(actual, StringComparer.Ordinal).ToList();
            Assert.True(added.Count == 0 && removed.Count == 0,
                "new fallbacks:\n" + string.Join("\n", added) + "\nfallbacks that are gone:\n" + string.Join("\n", removed));
            Assert.Equal(known, actual);
        }

        [Fact]
        public void KnownLines_SkipsCommentsAndBlankLines()
        {
            var lines = new[] { "# known difference", "", "a.prg|VO|reason", "   ", "  # indented comment", "b.prg|Core|other" };
            Assert.Equal(new[] { "a.prg|VO|reason", "b.prg|Core|other" }, KnownLines(lines));
        }

        /// <summary>The entries of the list of known fallbacks: blank lines and lines starting with '#' (comments) are skipped.</summary>
        private static List<string> KnownLines(IEnumerable<string> lines) =>
            lines.Where(line => line.Trim().Length > 0 && !line.TrimStart().StartsWith("#", StringComparison.Ordinal)).ToList();

        /// <summary>The fallback line of every corpus file the bridge cannot take, sorted ordinal.</summary>
        private static List<string> Collect()
        {
            var files = CorpusFiles.Files().Where(f => CorpusFiles.KnownGapReason(f) == null).ToList();
            var lines = new ConcurrentBag<string>();
            var failures = new ConcurrentQueue<Exception>();
            int next = -1;
            // ANTLR and the bridge recurse on deep expressions: worker threads with a large stack, as the bridge gate runs them
            var workers = Enumerable.Range(0, Math.Max(1, Environment.ProcessorCount)).Select(_ => new Thread(() =>
            {
                int i;
                while ((i = Interlocked.Increment(ref next)) < files.Count)
                {
                    try
                    {
                        var line = Check(files[i]);
                        if (line != null)
                        {
                            lines.Add(line);
                        }
                    }
                    catch (Exception e)
                    {
                        failures.Enqueue(new InvalidOperationException(CorpusFiles.ToRelative(files[i]) + ": " + e.Message, e));
                    }
                }
            }, 256 * 1024 * 1024)).ToList();
            workers.ForEach(w => w.Start());
            workers.ForEach(w => w.Join());
            if (failures.TryDequeue(out var failure))
            {
                throw failure;
            }
            var result = lines.ToList();
            result.Sort(StringComparer.Ordinal);
            return result;
        }

        private static string? Check(string path)
        {
            var dialect = CorpusFiles.DialectFor(path);
            var options = LexParity.OptionsFor(dialect, CorpusFiles.OptionValuesFor(path), noStdDef: false);
            var fe = FrontEnd.Run(File.ReadAllText(path), path, options);
            var tree = CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out var reason, out var syntaxErrors);
            if (tree != null || syntaxErrors != null)
            {
                return null;
            }
            reason ??= "unknown";
            int paren = reason.IndexOf('(');
            if (paren >= 0)
            {
                reason = reason.Substring(0, paren).TrimEnd();
            }
            return CorpusFiles.ToRelative(path) + "|" + dialect + "|" + reason;
        }
    }
}
