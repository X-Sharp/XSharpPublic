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
using Xunit.Abstractions;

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

        private readonly ITestOutputHelper _output;

        public CorpusFactsTests(ITestOutputHelper output) => _output = output;

        [Fact]
        public void CorpusFacts_NoDifference()
        {
            var differences = new ConcurrentBag<(string File, string[] Lines)>();
            int bridged = 0;
            int count = ForEachCorpusFile((path, options) =>
            {
                var lines = Check(path, options, ref bridged);
                if (lines.Length > 0)
                {
                    differences.Add((CorpusFiles.ToRelative(path), lines));
                }
            });
            // the check ran: most files are bridged (the others fall back to ANTLR and have no side objects)
            Assert.True(bridged > count / 2, bridged + " of " + count + " files bridged");
            var all = differences.OrderBy(d => d.File, StringComparer.Ordinal)
                .SelectMany(d => d.Lines.Select(l => d.File + ": " + l)).ToList();
            Assert.True(all.Count == 0, all.Count + " fact differences, the first " + Listed + ":\n" + string.Join("\n", all.Take(Listed)));
        }

        /// <summary>
        /// Every fact of every side object of the corpus is answered from the new tree, but in the documented cases of
        /// <see cref="UnansweredFacts.Rules"/>, where the context answers it. Writes the count of each documented case.
        /// </summary>
        [Fact]
        public void AllFacts_Answered()
        {
            // every parameterless member of the facts (but the CsNode state) is in the fact table; the methods are known
            var interfaces = new[] { typeof(IXNodeFacts), typeof(IXParseTree) };
            var properties = interfaces.SelectMany(t => t.GetProperties()).Select(p => p.Name)
                .Where(n => n != nameof(IXParseTree.CsNode)).OrderBy(n => n, StringComparer.Ordinal).ToList();
            Assert.Equal(properties, XsNode.FactTable.Select(f => f.Name).OrderBy(n => n, StringComparer.Ordinal).ToList());
            var methods = interfaces.SelectMany(t => t.GetMethods()).Where(m => !m.IsSpecialName).Select(m => m.Name)
                .OrderBy(n => n, StringComparer.Ordinal).ToList();
            // GetLeadingTrivia and GetFunctionDoc read the C# nodes; MarkEnclosingMemberHasUndeclared is checked as a pseudo fact below;
            // GetLocation is the span of the context's tokens
            Assert.Equal(new[]
            {
                nameof(IXNodeFacts.GetFunctionDoc), nameof(IXNodeFacts.GetLeadingTrivia), nameof(IXParseTree.GetLocation),
                nameof(IXNodeFacts.MarkEnclosingMemberHasUndeclared),
            }, methods);

            var rules = UnansweredFacts.Rules;
            var counts = new int[rules.Length];
            var undocumented = new ConcurrentBag<(string Key, string Where)>();
            int bridged = 0, sideObjects = 0;
            int files = ForEachCorpusFile((path, options) =>
            {
                var tree = SyntaxFactory.ParseSyntaxTree(File.ReadAllText(path), options.WithOutput(new StringWriter()), path);
                var root = (LanguageService.CodeAnalysis.XSharp.Syntax.CompilationUnitSyntax)tree.GetRoot();
                bool any = false;
                foreach (var xsnode in XsFactsCheck.SideObjects(root.XSource))
                {
                    any = true;
                    Interlocked.Increment(ref sideObjects);
                    foreach (var (name, _, answer) in XsNode.FactTable)
                    {
                        string? error = null;
                        try
                        {
                            if (xsnode.TryTreeAnswer(name, answer, out _))
                            {
                                continue;
                            }
                        }
                        catch (Exception e)
                        {
                            error = "throws " + e.GetType().Name;
                        }
                        Unanswered(name, xsnode, error);
                    }
                    if (!xsnode.TryMarkTarget(out _))
                    {
                        Unanswered(UnansweredFacts.MarkEnclosingMember, xsnode, null);
                    }
                }
                if (any)
                {
                    Interlocked.Increment(ref bridged);
                }

                void Unanswered(string fact, XsNode xsnode, string? error)
                {
                    var rule = error == null ? UnansweredFacts.Find(fact, xsnode) : null;
                    if (rule != null)
                    {
                        Interlocked.Increment(ref counts[Array.IndexOf(rules, rule)]);
                        return;
                    }
                    var parent = xsnode.Context.Parent;
                    var key = fact + " " + (error ?? "unanswered") + ": " + xsnode.Context.GetType().Name + "/" + xsnode.Role
                        + " in " + (parent == null ? "-" : parent.GetType().Name + (parent is XSharpParserRuleContext { XsNode: null } ? " (no side object)" : ""));
                    undocumented.Add((key, CorpusFiles.ToRelative(path) + ":" + xsnode.Context.Start?.Line));
                }
            });
            Assert.True(bridged > files / 2, bridged + " of " + files + " files bridged");

            _output.WriteLine(files + " files, " + bridged + " bridged, " + sideObjects + " side objects");
            _output.WriteLine("documented unanswered cases (fact: rule = count):");
            for (int r = 0; r < rules.Length; r++)
            {
                _output.WriteLine("  " + rules[r] + " = " + counts[r]);
            }
            var groups = undocumented.GroupBy(u => u.Key).OrderByDescending(g => g.Count()).ThenBy(g => g.Key, StringComparer.Ordinal)
                .Select(g => g.Count() + " x " + g.Key + " (first: " + g.Select(u => u.Where).OrderBy(w => w, StringComparer.Ordinal).First() + ")")
                .ToList();
            Assert.True(groups.Count == 0, undocumented.Count + " undocumented unanswered facts in " + groups.Count + " groups:\n" + string.Join("\n", groups));
        }

        /// <summary>
        /// Runs <paramref name="check"/> on each corpus file (but the known lexer gaps) with the parse options of its compile, on worker
        /// threads; rethrows the first failure. Returns the number of files.
        /// </summary>
        internal static int ForEachCorpusFile(Action<string, XSharpParseOptions> check, string parserMode = "xs-facts")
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
                    o = CompileOptions(dialect, values, parserMode);
                    options.Add(key, o);
                }
                optionsOf[k] = o;
            }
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
                        check(files[i], optionsOf[i]);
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
            return files.Count;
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
        /// The parse options of a compile of a corpus file: its dialect and project option values in a parser mode, with what the
        /// transformation reads from the compilation: the X# runtime references of a non-Core dialect (XSharpRuntime: the CLIPPER
        /// attribute, default parameters, ...) and the command line arguments (the output kind of the entry point check, the module
        /// name and the source files of the global class name). Without them the transformation stops with an internal error on
        /// files that need them, which <see cref="Check"/> reports as a difference. Not thread-safe: the
        /// command line parser that maps the option values is shared.
        /// </summary>
        private static XSharpParseOptions CompileOptions(string dialect, IReadOnlyList<string> values, string parserMode)
        {
            var all = values.Concat(new[] { "parser:" + parserMode, "lexer:" + (parserMode == "antlr" ? "antlr" : "native") });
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
