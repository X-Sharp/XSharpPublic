//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>Tests of <see cref="TreeScan"/>, the one trivia pass per tree.</summary>
    public class TreeScanTests
    {
        private static IEnumerable<string> FixturePaths()
            => Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, System.StringComparer.Ordinal);

        private static XsSyntaxTree Parse(string path)
            => XsSyntaxTree.ParseText(SourceText.From(File.ReadAllText(path)), XsIdeAdapter.ParseOptionsFor(IdeGoldenTests.DialectOf(path)),
                XsParseMode.Ide, path);

        private static bool IsScanned(XsSyntaxKind kind)
            => kind == XsSyntaxKind.PreprocessorLineTrivia || kind == XsSyntaxKind.SkippedTokensTrivia || kind == XsSyntaxKind.DisabledTextTrivia
            || kind == XsSyntaxKind.SingleLineCommentTrivia || kind == XsSyntaxKind.MultiLineCommentTrivia;

        [Fact]
        public void TreeScan_ItemsInDocumentOrder()
        {
            int total = 0;
            foreach (var path in FixturePaths())
            {
                var tree = Parse(path);
                var scan = TreeScan.Of(tree);
                var expected = tree.Root.DescendantTrivia().Where(t => IsScanned(t.Kind())).ToList();
                Assert.Equal(expected.Count, scan.Items.Count);
                for (int i = 0; i < expected.Count; i++)
                {
                    Assert.Equal(expected[i].Kind(), scan.Items[i].Kind);
                    Assert.Equal(expected[i].FullSpan.Start, scan.Items[i].Start);
                    Assert.Equal(expected[i].FullSpan.End, scan.Items[i].End);
                    if (i > 0)
                    {
                        Assert.True(scan.Items[i].Start > scan.Items[i - 1].Start, Path.GetFileName(path) + ": item " + i);
                    }
                }
                total += expected.Count;
            }
            Assert.True(total > 0);
        }

        /// <summary>The member scan reads the green nodes; it must find what the red filter finds.</summary>
        [Fact]
        public void TreeScan_MemberScanMatchesRedWalk()
        {
            int members = 0;
            foreach (var path in FixturePaths())
            {
                var tree = Parse(path);
                foreach (var member in tree.Root.DescendantNodes().OfType<MemberDeclarationSyntax>())
                {
                    foreach (bool excludeMembers in new[] { false, true })
                    {
                        var scan = TreeScan.Of(tree, member, excludeMembers);
                        var expected = member.DescendantTrivia(n => n == member || !(excludeMembers && n is MemberDeclarationSyntax))
                            .Where(t => IsScanned(t.Kind())).ToList();
                        Assert.Equal(expected.Count, scan.Items.Count);
                        for (int i = 0; i < expected.Count; i++)
                        {
                            Assert.Equal(expected[i].Kind(), scan.Items[i].Kind);
                            Assert.Equal(expected[i].FullSpan.Start, scan.Items[i].Start);
                            Assert.Equal(expected[i].FullSpan.End, scan.Items[i].End);
                            Assert.Equal(expected[i].ToFullString(), scan.TextOf(i));
                        }
                    }
                    members++;
                }
            }
            Assert.True(members > 0);
        }

        [Theory]
        [InlineData("preprocessor")]
        [InlineData("directives")]
        [InlineData("if_regions")]
        public void TreeScan_DirectiveTokensMatchLexer(string name)
        {
            var tree = Parse(Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg"));
            var scan = TreeScan.Of(tree);
            Assert.NotEmpty(scan.Items);
            for (int i = 0; i < scan.Items.Count; i++)
            {
                var expected = SourceLexer.Lex(tree, tree.Root.FindTrivia(scan.Items[i].Start));
                var actual = scan.TokensOf(i);
                Assert.Equal(expected.Count, actual.Count);
                for (int k = 0; k < expected.Count; k++)
                {
                    Assert.Equal(expected[k].Type, actual[k].Type);
                    Assert.Equal(expected[k].Channel, actual[k].Channel);
                    Assert.Equal(expected[k].Start, actual[k].Start);
                    Assert.Equal(expected[k].Stop, actual[k].Stop);
                    Assert.Equal(expected[k].Text, actual[k].Text);
                }
                Assert.Same(actual, scan.TokensOf(i));
            }
        }

        /// <summary>
        /// The entity builder no longer pre-checks the tree for doc comments; the equality with the old shortcut is covered by
        /// IdeGoldenTests and the output hash guard. This only makes sure the case cannot silently disappear from the fixtures.
        /// </summary>
        [Fact]
        public void XmlComments_FixturesCoverDocComments()
        {
            bool withDocs = false, withoutAny = false;
            foreach (var path in FixturePaths())
            {
                var text = File.ReadAllText(path);
                if (!text.Contains("///"))
                {
                    withoutAny = true;
                }
                var file = XsIdeAdapter.Build(text, path, new IdeOptions { Dialect = IdeGoldenTests.DialectOf(path), SourcePath = path });
                if (file.Entities.Any(e => e.XmlComments != null))
                {
                    withDocs = true;
                }
            }
            Assert.True(withDocs, "no fixture yields an entity with XmlComments");
            Assert.True(withoutAny, "every fixture contains '///'");
        }
    }
}
