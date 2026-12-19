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
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The facts check (<c>xs-facts</c> parser mode) over the corpus: every corpus file is parsed and transformed in xs-facts mode,
    /// and no side object may answer a fact from the new tree differently from its context. Files the bridge cannot take and files
    /// with syntax errors fall back to ANTLR and are not checked; the files of the known lexer gaps are left out.
    /// Runs alone: the transformation sets the XNode of a few shared generated nodes (see <see cref="XsNodeTests"/>).
    /// </summary>
    [Collection(nameof(CompilerLexerEnvironmentCollection))]
    public sealed class CorpusFactsTests
    {
        private const int Listed = 20;

        [Fact]
        public void CorpusFacts_NoDifference()
        {
            var files = CorpusFiles.Files().Where(f => CorpusFiles.KnownGapReason(f) == null).ToList();
            // the options are made up front: the command line parser that maps the option values is shared
            var options = new Dictionary<string, XSharpParseOptions>(StringComparer.Ordinal);
            var optionsOf = new XSharpParseOptions[files.Count];
            for (int k = 0; k < files.Count; k++)
            {
                var dialect = CorpusFiles.DialectFor(files[k]);
                var values = CorpusFiles.OptionValuesFor(files[k]);
                var key = dialect + "\t" + string.Join("\t", values);
                if (!options.TryGetValue(key, out var o))
                {
                    o = CompileOptions(dialect, values);
                    options.Add(key, o);
                }
                optionsOf[k] = o;
            }
            var differences = new ConcurrentBag<(string File, string[] Lines)>();
            int bridged = 0;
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
                        var lines = Check(files[i], optionsOf[i], ref bridged);
                        if (lines.Length > 0)
                        {
                            differences.Add((CorpusFiles.ToRelative(files[i]), lines));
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
            // the check ran: most files are bridged (the others fall back to ANTLR and have no side objects)
            Assert.True(bridged > files.Count / 2, bridged + " of " + files.Count + " files bridged");
            var all = differences.OrderBy(d => d.File, StringComparer.Ordinal)
                .SelectMany(d => d.Lines.Select(l => d.File + ": " + l)).ToList();
            Assert.True(all.Count == 0, all.Count + " fact differences, the first " + Listed + ":\n" + string.Join("\n", all.Take(Listed)));
        }

        /// <summary>
        /// The facts check of one file: the differences the parser reports in xs-facts mode, each with the type and role of the side
        /// object it was found on.
        /// </summary>
        private static string[] Check(string path, XSharpParseOptions options, ref int bridged)
        {
            var output = new StringWriter();
            var tree = SyntaxFactory.ParseSyntaxTree(File.ReadAllText(path), options.WithOutput(output), path);
            var root = (LanguageService.CodeAnalysis.XSharp.Syntax.CompilationUnitSyntax)tree.GetRoot();
            if (XsFactsCheck.SideObjects(root.XSource).Any())
            {
                Interlocked.Increment(ref bridged);
            }
            // the facts the transformation sets while it walks (the FoxPro member access flags) need a complete walk: an internal
            // error stops it, and every context after that point would lack that state
            var internalError = tree.GetDiagnostics().FirstOrDefault(d => d.Id == InternalErrorId);
            if (internalError != null)
            {
                return new[] { "the transformation stopped: " + internalError.GetMessage().Split('\n')[0] };
            }
            if (!output.ToString().Contains("fact differs"))
            {
                return Array.Empty<string>();
            }
            var detailed = new List<string>();
            foreach (var xsnode in XsFactsCheck.SideObjects(root.XSource))
            {
                var difference = XsFactsCheck.Compare(xsnode);
                if (difference != null)
                {
                    detailed.Add(xsnode.Context.GetType().Name + "/" + xsnode.Role + ": " + difference);
                }
            }
            // the output lines when the check after the parse finds nothing (state that changed after the parser's check)
            return detailed.Count > 0 ? detailed.ToArray()
                : output.ToString().Split(new[] { "\r\n", "\n" }, StringSplitOptions.RemoveEmptyEntries).Where(l => l.Contains("fact differs")).ToArray();
        }

        private const string InternalErrorId = "XS9999";

        /// <summary>
        /// The parse options of a compile of a corpus file: its dialect and project option values in xs-facts mode, with what the
        /// transformation reads from the compilation: the X# runtime references of a non-Core dialect (XSharpRuntime: the CLIPPER
        /// attribute, default parameters, ...) and the command line arguments (the output kind of the entry point check, the module
        /// name and the source files of the global class name). Without them the transformation stops with an internal error on
        /// files that need them, which <see cref="Check"/> reports as a difference. Not thread-safe: the
        /// command line parser that maps the option values is shared.
        /// </summary>
        private static XSharpParseOptions CompileOptions(string dialect, IReadOnlyList<string> values)
        {
            var all = values.Concat(new[] { "parser:xs-facts", "lexer:native" });
            if (!string.Equals(dialect, nameof(XSharpDialect.Core), StringComparison.OrdinalIgnoreCase))
            {
                all = all.Concat(new[] { "r:XSharp.Core.dll", "r:XSharp.RT.dll" });
            }
            var options = LexParity.OptionsFor(dialect, all.ToList(), noStdDef: false);
            // the arguments of a console application, as a compile without /target has them (not from the command line parser: it is
            // shared with the tests that run in parallel)
            options.SetOptions(new XSharpCommandLineArguments
            {
                CompilationOptions = new XSharpCompilationOptions(LanguageService.CodeAnalysis.OutputKind.ConsoleApplication),
                SourceFiles = ImmutableArray<LanguageService.CodeAnalysis.CommandLineSourceFile>.Empty,
            });
            return options;
        }
    }
}
