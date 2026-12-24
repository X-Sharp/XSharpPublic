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
using System.Text.RegularExpressions;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;
using Xunit.Abstractions;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The corpus files with an input that ends without a line break: each file without its final one, and each file cut in two, the
    /// first part in an include file without a final line break. The tree the new parser gives for them, transformed, and the
    /// diagnostics must be ANTLR's.
    /// Runs alone: the transformation sets the XNode of a few shared generated nodes (see <see cref="XsNodeTests"/>).
    /// </summary>
    [Collection(nameof(CompilerLexerEnvironmentCollection))]
    public sealed class CorpusLineBreakTests
    {
        /// <summary>The least part of the files that must be compared; the others have syntax errors or are not bridged as they are.</summary>
        private const double MinimumBridged = 0.85;

#if DEBUG
        /// <summary>The most files that may be left out for <see cref="IsNegativeWidthAssertion"/>.</summary>
        private const int MaximumLeftOut = 3;
#endif

        private readonly ITestOutputHelper _output;

        public CorpusLineBreakTests(ITestOutputHelper output) => _output = output;

        [Fact]
        public void Corpus_WithoutFinalLineBreak_SameAsAntlr()
            => Check((source, _, _) => source.TrimEnd('\r', '\n', ' ', '\t', '\u001A'));

        [Fact]
        public void Corpus_CutIntoIncludeWithoutFinalLineBreak_SameAsAntlr()
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-cut-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                Check((source, options, path) =>
                {
                    int cut = CutPosition(source, options);
                    if (cut < 0)
                    {
                        return null;
                    }
                    var include = Path.Combine(dir, Guid.NewGuid().ToString("N") + ".xh");
                    File.WriteAllText(include, source.Substring(0, cut));
                    return "#include \"" + include + "\"" + source.Substring(cut);
                });
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        /// <summary>
        /// Compares both parsers on the changed text of every corpus file (<paramref name="change"/> gives null for a file it leaves
        /// out). A changed file must still be bridged when the file itself is.
        /// </summary>
        private void Check(Func<string, XSharpParseOptions, string, string?> change)
        {
            var changed = new ConcurrentDictionary<string, string>(StringComparer.Ordinal);
            var antlr = new ConcurrentDictionary<string, (string Tree, string Diagnostics, bool Errors)>(StringComparer.Ordinal);
#if DEBUG
            var leftOut = new ConcurrentBag<string>();
#endif
            CorpusFactsTests.ForEachCorpusFile((path, options) =>
            {
                var text = change(File.ReadAllText(path), options, path);
                if (text != null)
                {
#if DEBUG
                    try
                    {
                        antlr[path] = Parse(text, options, path, out _);
                    }
                    catch (Exception e) when (IsNegativeWidthAssertion(e))
                    {
                        leftOut.Add(CorpusFiles.ToRelative(path));
                        return;
                    }
#else
                    antlr[path] = Parse(text, options, path, out _);
#endif
                    changed[path] = text;
                }
            }, "antlr");
#if DEBUG
            _output.WriteLine(leftOut.Count + " files left out, ANTLR's syntax error has a negative width: " + string.Join(", ", leftOut.OrderBy(f => f, StringComparer.Ordinal)));
            Assert.True(leftOut.Count <= MaximumLeftOut, leftOut.Count + " files left out: " + string.Join(", ", leftOut));
#endif
            var differences = new ConcurrentBag<string>();
            int bridgedFiles = 0;
            int originalNotBridged = 0;
            var errorFiles = new ConcurrentBag<string>();
            CorpusFactsTests.ForEachCorpusFile((path, options) =>
            {
                if (!changed.TryGetValue(path, out var text))
                {
                    return;
                }
                var expected = antlr[path];
                var actual = Parse(text, options, path, out bool bridged);
                var name = CorpusFiles.ToRelative(path);
                if (bridged)
                {
                    System.Threading.Interlocked.Increment(ref bridgedFiles);
                }
                else
                {
                    Parse(File.ReadAllText(path), options, path, out bool originalBridged);
                    if (!originalBridged)
                    {
                        System.Threading.Interlocked.Increment(ref originalNotBridged);
                    }
                    else if (expected.Errors)     // the parsers word a syntax error differently
                    {
                        errorFiles.Add(name);
                    }
                    else
                    {
                        differences.Add(name + ": not bridged " + actual.Diagnostics);
                    }
                    return;
                }
                if (actual.Diagnostics != expected.Diagnostics)
                {
                    differences.Add(name + ": " + actual.Diagnostics + " instead of " + expected.Diagnostics);
                }
                else if (actual.Tree != expected.Tree)
                {
                    int at = 0;
                    while (at < actual.Tree.Length && at < expected.Tree.Length && actual.Tree[at] == expected.Tree[at])
                    {
                        at++;
                    }
                    differences.Add(name + ": the transformed trees differ: '" + Excerpt(actual.Tree, at) + "' instead of '" + Excerpt(expected.Tree, at) + "'");
                }
            }, "xs");
            _output.WriteLine(changed.Count + " files, " + bridgedFiles + " bridged, " + originalNotBridged + " not bridged unchanged either, "
                + errorFiles.Count + " with a syntax error of both parsers through the change:");
            _output.WriteLine(string.Join("\n", errorFiles.OrderBy(f => f, StringComparer.Ordinal)));
            Assert.True(bridgedFiles > changed.Count * MinimumBridged, bridgedFiles + " of " + changed.Count + " files bridged");
            var all = differences.OrderBy(d => d, StringComparer.Ordinal).ToList();
            Assert.True(all.Count == 0, all.Count + " differences:\n" + string.Join("\n", all.Take(20)));
        }

#if DEBUG
        /// <summary>
        /// The assertion of a Debug build at a syntax error of ANTLR's parser that begins in an include file and ends in the file: the
        /// width of its diagnostic, cut at the end of the include file, is negative.
        /// </summary>
        private static bool IsNegativeWidthAssertion(Exception e)
        {
            var text = e.ToString();
            return text.Contains("width >= 0") && text.Contains("SyntaxDiagnosticInfo..ctor") && text.Contains("ParserErrorsAsTrivia");
        }
#endif

        private static (string Tree, string Diagnostics, bool Errors) Parse(string text, XSharpParseOptions options, string path, out bool bridged)
        {
            var tree = SyntaxFactory.ParseSyntaxTree(text, options.WithOutput(new StringWriter()), path);
            var root = (LanguageService.CodeAnalysis.XSharp.Syntax.CompilationUnitSyntax)tree.GetRoot();
            bridged = root.XSource != null && XsFactsCheck.SideObjects(root.XSource).Any();
            var infos = Infos(((SyntaxNode)root).Green).ToList();
            bool errors = infos.Any(d => d.Severity == DiagnosticSeverity.Error);
            string diagnostics;
            try
            {
                diagnostics = string.Join("; ", tree.GetDiagnostics().Select(d => d.ToString().Split('\n')[0]));
            }
            catch (ArgumentException)
            {
                // with both parsers: the location of a warning at a node that begins in the include file and ends in the file, or that
                // lies in an include file longer than the file; the ids and the messages are compared
                diagnostics = "without a valid location: " + string.Join("; ", infos.Select(d => d.MessageIdentifier + " " + d.GetMessage()));
            }
            // the version of [assembly: AssemblyVersion("1.0.*")] is made from the time
            return (Regex.Replace(root.ToFullString(), @"\b\d+\.\d+\.\d{4,5}\.\d+\b", "version"), diagnostics, errors);
        }

        /// <summary>The diagnostics on the nodes, tokens and trivia of <paramref name="node"/>, without their locations.</summary>
        private static IEnumerable<DiagnosticInfo> Infos(GreenNode? node)
        {
            if (node == null || !node.ContainsDiagnostics)
            {
                return Enumerable.Empty<DiagnosticInfo>();
            }
            var parts = node.IsToken
                ? new[] { node.GetLeadingTriviaCore(), node.GetTrailingTriviaCore() }
                : Enumerable.Range(0, node.SlotCount).Select(node.GetSlot);
            return node.GetDiagnostics().Concat(parts.SelectMany(Infos));
        }

        private static string Excerpt(string text, int at)
        {
            int start = Math.Max(0, at - 60);
            return text.Substring(start, Math.Min(160, text.Length - start));
        }

        /// <summary>
        /// The end of the text of the last statement in the first half of the source that ends its line outside #if regions and
        /// #region blocks; -1 when there is none.
        /// </summary>
        private static int CutPosition(string source, XSharpParseOptions options)
        {
            var lexer = XSharpLexer.Create(source, "cut.prg", options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            int depth = 0;
            int cut = -1;
            foreach (var token in stream.GetTokens())
            {
                if (token.StartIndex > source.Length / 2)
                {
                    break;
                }
                switch (token.Type)
                {
                    case XSharpLexer.PP_IF:
                    case XSharpLexer.PP_IFDEF:
                    case XSharpLexer.PP_IFNDEF:
                    case XSharpLexer.PP_REGION:
                        depth++;
                        break;
                    case XSharpLexer.PP_ENDIF:
                    case XSharpLexer.PP_ENDREGION:
                        depth--;
                        break;
                    case XSharpLexer.EOS when depth == 0 && token.Text != null && token.Text.StartsWith("\r\n", StringComparison.Ordinal):
                        cut = token.StartIndex;
                        break;
                }
            }
            return cut;
        }
    }
}
