//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Threading;
using System.Threading.Tasks;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The colors and the IDE document take the rule set of the tree. A parse result's
    /// <see cref="UdcDocumentRules"/> carry the set the parser decided with (no second build); a parse inside
    /// <see cref="XsIdeDocument.CachedUdcRulesOnly"/> (the UI thread) only takes a cached set and leaves the rules pending; the header
    /// layer can be warmed in the background. The tests clear the rule-set tables or set the fault hook, so they share the
    /// non-parallel <see cref="UdcFaultHookCollection"/>.
    /// </summary>
    [Collection(nameof(UdcFaultHookCollection))]
    public class UdcDocumentRulesTreeTests : IDisposable
    {
        private readonly string _dir = Path.Combine(Path.GetTempPath(), "xs-udc-tree-" + Guid.NewGuid().ToString("N"));

        public UdcDocumentRulesTreeTests()
        {
            Directory.CreateDirectory(_dir);
        }

        public void Dispose()
        {
            XsUdcRuleSets.BuildFaultForTests = null;
            try
            {
                Directory.Delete(_dir, recursive: true);
            }
            catch (IOException)
            {
                // a file still open on a slow machine: the temp folder is cleaned up later
            }
        }

        private static string Lines(params string[] lines) => string.Concat(lines.Select(l => l + "\r\n"));

        /// <summary>A #define unique to this call: a file-layer key nothing has built.</summary>
        private static string UniqueDefine() => "#define UT_" + Guid.NewGuid().ToString("N");

        private string NewPath(string name = "doc") => Path.Combine(_dir, name + Guid.NewGuid().ToString("N") + ".prg");

        private static IdeParseOptions OptionsOf(string dialect, string path, params string[] vsValues)
            => new IdeParseOptions
            {
                Dialect = dialect,
                VsValues = new[] { "dialect:" + dialect }.Concat(vsValues).ToArray(),
                SourcePath = path,
                Blocks = true,
            };

        private static XsIdeDocument Parse(string text, string dialect, string path)
            => XsIdeDocument.Parse(text, OptionsOf(dialect, path));

        private static StatementSyntax StatementAt(XsSyntaxTree tree, string lineText)
        {
            int position = tree.Text.ToString().IndexOf(lineText, StringComparison.Ordinal);
            Assert.True(position >= 0, "no '" + lineText + "' in the text");
            return tree.Root.DescendantNodes().OfType<StatementSyntax>().Single(s => s.SpanStart == position);
        }

        /// <summary>C1: the rules of a parse result are the tree's rule set, built at once, also when the tables were cleared since.</summary>
        [Fact]
        public void Of_TakesTreeSet_NoSecondBuild()
        {
            var text = Lines(UniqueDefine(), "#command FOO <x> => QOut(<x>)", "FUNCTION F() AS VOID", "FOO 1", "RETURN");
            var document = Parse(text, "VO", NewPath());
            var tree = document.Current.Tokens.Tree;
            Assert.NotNull(tree.UdcRuleSet);
            // the cache no longer holds the set: a rule set looked up again by its key would be built a second time
            XsUdcRuleSets.Clear();

            var rules = UdcDocumentRules.Of(document.Current);

            Assert.True(rules.IsBuilt);
            Assert.Same(tree.UdcRuleSet, rules.RuleSet);
            Assert.Equal(tree.DirectiveStarts.Count, rules.DirectiveCount);
            var line = SourceLine(text, 3);
            Assert.Equal("FOO", Assert.Single(rules.Match(line.Text, line.Start, 3)).Rule.Text);
        }

        private static (string Text, int Start) SourceLine(string text, int line)
        {
            var source = LanguageService.CodeAnalysis.Text.SourceText.From(text);
            var span = source.Lines[line];
            return (source.ToString(span.Span), span.Start);
        }

        /// <summary>C1: the directive list of the result (the blocks' pairing) and the tree's (the lexer's) agree on the IDE fixtures.</summary>
        [Fact]
        public void DirectiveLists_TreeAndResult_Agree()
        {
            int directives = 0;
            foreach (var path in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal))
            {
                var dialect = IdeGoldenTests.DialectOf(path);
                var result = Parse(File.ReadAllText(path), dialect, path).Current;
                Assert.Null(result.File.Crash);
                Assert.NotNull(result.DirectiveStarts);
                Assert.Equal(result.Tokens.Tree.DirectiveStarts, result.DirectiveStarts);
                directives += result.DirectiveStarts.Count;
            }
            Assert.True(directives > 10, "the fixtures hold " + directives + " directives");
        }

        /// <summary>C1: a directive whose block comment ends on a later line (UdcMatcherTests' open-comment case): both lists agree, and the rules build.</summary>
        [Theory]
        [InlineData("#define UC_A 1 /* open", " still the comment */", "")]
        [InlineData("#ifdef UC_NOT_DEFINED /* open", " */", "#endif")]
        public void DirectiveLists_OpenBlockCommentInDirective_Agree(string first, string second, string endif)
        {
            var text = Lines(first, second, "#command FOO <x> TO <y> => <y> := <x>", endif, "FOO 1 TO a");
            var result = Parse(text, "Core", NewPath()).Current;
            var tree = result.Tokens.Tree;
            Assert.Equal(string.Join(",", XsUdcDirectives.Walk(tree)), string.Join(",", tree.DirectiveStarts));
            Assert.Equal(string.Join(",", result.DirectiveStarts), string.Join(",", tree.DirectiveStarts));
            Assert.Null(result.UdcRulesFailure);
        }

        /// <summary>
        /// A parse on the UI thread with an uncached rule set builds nothing; the tree is pending, nothing is claimed,
        /// no XS9002. The background build and a full parse then claim (the FoxPro header's ASSERT).
        /// </summary>
        [Fact]
        public void CachedOnly_Uncached_PendingLenient_ThenFullParseClaims()
        {
            var text = Lines(UniqueDefine(), "FUNCTION F(x)", "Assert(x)", "FROB2 customer", "RETURN x");
            var path = NewPath();
            IdeParseResult pending;
            using (XsIdeDocument.CachedUdcRulesOnly())
            {
                pending = Parse(text, "FoxPro", path).Current;
            }

            Assert.True(pending.UdcRulesPending);
            Assert.Null(pending.UdcRulesFailure);
            var pendingTree = pending.Tokens.Tree;
            Assert.IsType<ExpressionStatementSyntax>(StatementAt(pendingTree, "Assert(x)"));
            Assert.Empty(pendingTree.GetParseDiagnostics());
            var rules = UdcDocumentRules.Of(pending);
            Assert.False(rules.IsBuilt);

            Assert.True(rules.EnsureBuilt().Built);
            var full = Parse(text, "FoxPro", path).Current;

            Assert.False(full.UdcRulesPending);
            var fullTree = full.Tokens.Tree;
            Assert.IsType<UdcStatementSyntax>(StatementAt(fullTree, "Assert(x)"));
            Assert.Same(rules.RuleSet, fullTree.UdcRuleSet);
            Assert.True(UdcDocumentRules.Of(full).IsBuilt);
            // and the unknown command is reported now that the rules decide
            Assert.Contains(fullTree.GetParseDiagnostics(), d => d.Code == 9002);
        }

        /// <summary>C3: the scope is thread-static and nests; after it, an update builds and parses the pending tree in full.</summary>
        [Fact]
        public void CachedOnly_ThreadStatic_NestedAndUpdates()
        {
            var text = Lines(UniqueDefine(), "FUNCTION F(x)", "Assert(x)", "RETURN x");
            var path = NewPath();
            XsIdeDocument document;
            using (XsIdeDocument.CachedUdcRulesOnly())
            {
                using (XsIdeDocument.CachedUdcRulesOnly())
                {
                }
                // still inside the outer scope
                document = Parse(text, "FoxPro", path);
                Assert.True(document.Current.UdcRulesPending);
                // another thread is not in the scope: it builds
                var other = Task.Run(() => Parse(text, "FoxPro", path).Current).Result;
                Assert.False(other.UdcRulesPending);
                Assert.IsType<UdcStatementSyntax>(StatementAt(other.Tokens.Tree, "Assert(x)"));
            }
            // outside the scope the next update finds the set (another set than the pending tree's: a full parse)
            var updated = document.Update(new[] { new IdeTextChange(text.Length, 0, "// end\r\n") });
            Assert.False(updated.UdcRulesPending);
            Assert.False(updated.Stats.Incremental);
            Assert.IsType<UdcStatementSyntax>(StatementAt(updated.Tokens.Tree, "Assert(x)"));
        }

        /// <summary>C3, the typing path on the UI thread: once the set is cached, a cached-only parse and update claim, incrementally.</summary>
        [Fact]
        public void CachedOnly_Cached_ParseAndUpdateClaim()
        {
            var text = Lines(UniqueDefine(), "FUNCTION F(x)", "Assert(x)", "RETURN x", "", "FUNCTION G()", "RETURN 1");
            var path = NewPath();
            var built = Parse(text, "FoxPro", path).Current;
            Assert.False(built.UdcRulesPending);
            using (XsIdeDocument.CachedUdcRulesOnly())
            {
                var document = Parse(text, "FoxPro", path);
                Assert.False(document.Current.UdcRulesPending);
                Assert.Same(built.Tokens.Tree.UdcRuleSet, document.Current.Tokens.Tree.UdcRuleSet);
                Assert.IsType<UdcStatementSyntax>(StatementAt(document.Current.Tokens.Tree, "Assert(x)"));

                var updated = document.Update(new[] { new IdeTextChange(text.IndexOf("RETURN 1", StringComparison.Ordinal) + 8, 0, "0") });
                Assert.False(updated.UdcRulesPending);
                Assert.True(updated.Stats.Incremental);
                Assert.IsType<UdcStatementSyntax>(StatementAt(updated.Tokens.Tree, "Assert(x)"));
            }
        }

        /// <summary>
        /// A key whose build failed is latched. A Build parse reports the failure; a cached-only parse of it is pending,
        /// not failed, and its rules' build rethrows the latched exception without building again.
        /// </summary>
        [Fact]
        public void CachedOnly_LatchedFailure_PendingNoSecondBuild()
        {
            var path = NewPath();
            var fault = new InvalidOperationException("rule set fault for the test");
            int builds = 0;
            XsUdcRuleSets.BuildFaultForTests = (layer, p) =>
            {
                if (layer == "file" && string.Equals(p, path, StringComparison.OrdinalIgnoreCase))
                {
                    Interlocked.Increment(ref builds);
                    return fault;
                }
                return null;
            };
            try
            {
                var text = Lines("#command MYCMD <x> => QOut(<x>)", "FUNCTION F(x)", "Assert(x)", "RETURN x");
                var failed = Parse(text, "FoxPro", path).Current;
                Assert.False(failed.UdcRulesPending);
                Assert.Equal(fault.Message, failed.UdcRulesFailure);
                Assert.IsType<ExpressionStatementSyntax>(StatementAt(failed.Tokens.Tree, "Assert(x)"));
                Assert.Equal(1, builds);
                var failedRules = UdcDocumentRules.Of(failed);
                Assert.False(failedRules.IsBuilt);
                Assert.Same(fault, Assert.Throws<InvalidOperationException>(() => failedRules.EnsureBuilt()));

                IdeParseResult pending;
                using (XsIdeDocument.CachedUdcRulesOnly())
                {
                    pending = Parse(text, "FoxPro", path).Current;
                }
                Assert.True(pending.UdcRulesPending);
                Assert.Null(pending.UdcRulesFailure);
                var rules = UdcDocumentRules.Of(pending);
                Assert.False(rules.IsBuilt);
                Assert.Same(fault, Assert.Throws<InvalidOperationException>(() => rules.EnsureBuilt()));
                Assert.Same(fault, rules.BuildFailure);
                Assert.Equal(1, builds);
            }
            finally
            {
                XsUdcRuleSets.BuildFaultForTests = null;
                XsUdcRuleSets.Clear();      // the latch of the file key
            }
        }

        /// <summary>C3: the header layer of a dialect and options is built in the background and cached afterwards.</summary>
        [Fact]
        public void WarmUdcHeader_HeaderCachedAfterwards()
        {
            var path = NewPath();
            // a symbol of its own: a header key nothing has built
            var options = OptionsOf("VO", path, "d:WARM_" + Guid.NewGuid().ToString("N"));
            var parseOptions = XsIdeDocument.MapOptions(options);
            Assert.False(XsUdcRuleSets.TryGet(parseOptions, path, Array.Empty<XsUdcDirective>(), out _));

            var task = XsIdeDocument.WarmUdcHeader(options);
            Assert.True(task.Wait(TimeSpan.FromSeconds(60)), "the warm-up did not end");

            Assert.True(XsUdcRuleSets.TryGet(parseOptions, path, Array.Empty<XsUdcDirective>(), out var header));
            Assert.Null(header.Header);
        }

        /// <summary>C3: a warm-up whose build throws ends without an exception.</summary>
        [Fact]
        public void WarmUdcHeader_BuildThrows_Dropped()
        {
            var path = NewPath();
            var options = OptionsOf("VO", path, "d:WARMFAIL_" + Guid.NewGuid().ToString("N"));
            XsUdcRuleSets.BuildFaultForTests = (layer, p) => layer == "header" && string.Equals(p, path, StringComparison.OrdinalIgnoreCase)
                ? new InvalidOperationException("header fault for the test") : null;
            try
            {
                var task = XsIdeDocument.WarmUdcHeader(options);
                Assert.True(task.Wait(TimeSpan.FromSeconds(60)), "the warm-up did not end");
                Assert.Equal(TaskStatus.RanToCompletion, task.Status);
            }
            finally
            {
                XsUdcRuleSets.BuildFaultForTests = null;
                XsUdcRuleSets.Clear();      // the latch of the header key
            }
        }
    }
}
