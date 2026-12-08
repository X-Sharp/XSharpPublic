//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>Red <see cref="SyntaxNode.Span"/> must be readable on every node of every corpus tree.</summary>
    public class SpanTests
    {
        /// <summary>
        /// An empty body is a StatementBlock without children. As the last child of the method it used to make
        /// GreenNode.GetLastTerminal return null, so Span threw a NullReferenceException.
        /// </summary>
        [Fact]
        public void EmptyBody_AsLastChild_SpanEndsAtEos()
        {
            var text = "CLASS C\r\nMETHOD M() AS VOID // c\r\nMETHOD N() AS VOID\r\nEND CLASS\r\n";
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), XSharpParseOptions.Default);
            var method = tree.Root.DescendantNodes().OfType<MethodDeclarationSyntax>().First();
            Assert.Equal(0, method.Body.FullSpan.Length);
            Assert.Equal(method.Keyword.SpanStart, method.Span.Start);
            Assert.Equal(method.Eos.Span.End, method.Span.End);
        }

        /// <summary>Omitted arguments are ArgumentSyntax nodes without children, at both ends of the argument list.</summary>
        [Theory]
        [InlineData("x := F( ,1)\r\n", "( ,1)", " ,1")]
        [InlineData("x := F(1, )\r\n", "(1, )", "1, ")]
        [InlineData("x := F( , )\r\n", "( , )", " , ")]
        public void OmittedArguments_AtListEnds_SpanIsReadable(string statement, string parens, string arguments)
        {
            var text = "FUNCTION F()\r\n" + statement;
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), XSharpParseOptions.Default);
            var invocation = tree.Root.DescendantNodes().OfType<InvocationExpressionSyntax>().SingleOrDefault();
            Assert.True(invocation != null, TreeDump.Full(tree.Root));
            TreeDump.Dump(tree.Root);
            Assert.Equal("F" + parens, text.Substring(invocation!.Span.Start, invocation.Span.Length));
            Assert.Equal(arguments.Trim(), text.Substring(invocation.Arguments.Span.Start, invocation.Arguments.Span.Length));
        }

        [Fact]
        public void Corpus_SpanOfEveryNode_DoesNotThrow()
        {
            var failures = new List<string>();
            foreach (var file in Corpus.Files())
            {
                var rel = Corpus.ToRelative(file);
                CheckSpans(SourceText.From(File.ReadAllText(file)), rel, rel, failures);
            }
            Assert.True(failures.Count == 0, string.Join("\n", failures));
        }

        /// <summary>The truncated corpus samples: incomplete code, so the most recovery nodes and missing tokens.</summary>
        [Fact]
        public void TruncatedCorpus_SpanOfEveryNode_DoesNotThrow()
        {
            var failures = new List<string>();
            foreach (var row in Corpus.TruncatedSamples())
            {
                var rel = (string)row[0];
                int cut = (int)row[1];
                CheckSpans(Corpus.Truncate(rel, cut), rel, $"{rel} cut {cut}", failures);
            }
            Assert.True(failures.Count == 0, string.Join("\n", failures));
        }

        /// <summary>Reads Span of every node and token; adds the first one that throws to <paramref name="failures"/>.</summary>
        private static void CheckSpans(SourceText text, string path, string label, List<string> failures)
        {
            var tree = XsSyntaxTree.ParseText(text, Corpus.OptionsFor(path));
            foreach (var item in tree.Root.DescendantNodesAndTokensAndSelf())
            {
                try
                {
                    _ = item.Span;
                }
                catch (Exception ex)
                {
                    var node = item.AsNode();
                    failures.Add($"{label}: {(node != null ? ((XsSyntaxKind)node.RawKind).ToString() : "token")} at {item.FullSpan}: {ex.GetType().Name}");
                    return;
                }
            }
        }
    }
}
