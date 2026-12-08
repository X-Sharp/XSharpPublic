#nullable disable
//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The fragment build path: with an empty cache it gives the full-build output
    /// (<see cref="XsIdeAdapter"/> plus <see cref="XsIdeDocument.CommentsOf"/>), and a second build of the same tree reuses
    /// every member fragment.
    /// </summary>
    public class FragmentBuilderTests
    {
        /// <summary>The repo corpus (without the known gaps) with the editor and walker options of the hash guard.</summary>
        private static IEnumerable<(string Path, string Relative, Func<bool, IdeParseOptions> Options)> CorpusFiles()
            => Corpus.Files().Where(f => Corpus.KnownGapReason(f) == null)
                .Select(p => (p, Corpus.ToRelative(p), (Func<bool, IdeParseOptions>)(e => AdapterOutputTests.OptionsFor(p, e))));

        /// <summary>The golden fixtures of the adapter with their dialects.</summary>
        private static IEnumerable<(string Path, string Relative, Func<bool, IdeParseOptions> Options)> FixtureFiles()
            => Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(p => p, StringComparer.Ordinal)
                .Select(p => (p, Path.GetFileName(p), (Func<bool, IdeParseOptions>)(e => FixtureOptions(p, e))));

        private static IdeParseOptions FixtureOptions(string path, bool editor)
        {
            var dialect = IdeGoldenTests.DialectOf(path);
            return new IdeParseOptions
            {
                Dialect = dialect,
                VsValues = new[] { "dialect:" + dialect },
                SourcePath = path,
                Blocks = editor,
                Locals = false,
                Comments = true,
            };
        }

        private static XsSyntaxTree Parse(string path, IdeParseOptions options)
            => XsSyntaxTree.ParseText(SourceText.From(File.ReadAllText(path)), XsIdeDocument.MapOptions(options), XsParseMode.Ide, options.SourcePath ?? "");

        private static IdeOptions IdeOptionsOf(IdeParseOptions o)
            => new IdeOptions { Dialect = o.Dialect, SourcePath = o.SourcePath, Blocks = o.Blocks, Locals = o.Locals, Unsupported = o.Unsupported };

        private static string StageA(XsSyntaxTree tree, IdeParseOptions options, string relativePath)
        {
            var scan = TreeScan.Of(tree);
            var file = XsIdeAdapter.Build(tree, IdeOptionsOf(options), scan);
            var comments = XsIdeDocument.CommentsOf(tree, scan);
            return AdapterOutputTests.Snapshot(new IdeParseResult(file, tree.IncludeFiles, comments, new IdeUpdateStats()), relativePath);
        }

        private static string FragmentPath(XsSyntaxTree tree, IdeParseOptions options, string relativePath, FragmentCache previous, FragmentCache next,
            IdeUpdateStats stats)
        {
            var parts = FragmentBuilder.Build(tree, IdeOptionsOf(options), options.Comments, previous, next, stats);
            return AdapterOutputTests.Snapshot(new IdeParseResult(parts.File, tree.IncludeFiles, parts.Comments, stats), relativePath);
        }

        /// <summary>Where two snapshots first differ, with some context, for the failure message.</summary>
        private static string FirstDifference(string expected, string actual)
        {
            int i = 0;
            while (i < expected.Length && i < actual.Length && expected[i] == actual[i])
            {
                i++;
            }
            int from = Math.Max(0, i - 80);
            string Around(string s) => s.Substring(Math.Min(from, s.Length), Math.Min(200, Math.Max(0, s.Length - from))).Replace("\n", "\\n");
            return "at " + i + ": expected ..." + Around(expected) + "... actual ..." + Around(actual) + "...";
        }

        private static void AssertEqualsStageA(IEnumerable<(string Path, string Relative, Func<bool, IdeParseOptions> Options)> files)
        {
            var failures = new List<string>();
            int count = 0;
            foreach (var (path, relative, optionsFor) in files)
            {
                foreach (var editor in new[] { true, false })
                {
                    var options = optionsFor(editor);
                    var tree = Parse(path, options);
                    var expected = StageA(tree, options, relative);
                    string actual;
                    try
                    {
                        actual = FragmentPath(tree, options, relative, new FragmentCache(), new FragmentCache(), new IdeUpdateStats());
                    }
                    catch (Exception e)
                    {
                        actual = "EXCEPTION " + e;
                    }
                    count++;
                    if (expected != actual)
                    {
                        failures.Add(relative + " " + (editor ? "editor" : "walker") + " " + FirstDifference(expected, actual));
                    }
                }
            }
            Assert.True(count > 0);
            Assert.True(failures.Count == 0, failures.Count + " of " + count + " builds differ from stage A:\n" + string.Join("\n", failures.Take(10)));
        }

        [Fact]
        public void FragmentPath_EmptyCache_EqualsStageA() => AssertEqualsStageA(CorpusFiles());

        /// <summary>The golden fixtures hold the edge cases of the file-level rules (USING, END lines, pseudo-entities, preprocessor blocks).</summary>
        [Fact]
        public void FragmentPath_EmptyCache_EqualsStageA_Fixtures() => AssertEqualsStageA(FixtureFiles());

        [Fact]
        public void FragmentPath_SecondBuildSameTree_AllReused()
        {
            var failures = new List<string>();
            int count = 0;
            foreach (var (path, relative, optionsFor) in CorpusFiles().Concat(FixtureFiles()))
            {
                foreach (var editor in new[] { true, false })
                {
                    var options = optionsFor(editor);
                    var tree = Parse(path, options);
                    var first = new FragmentCache();
                    var firstStats = new IdeUpdateStats();
                    var expected = FragmentPath(tree, options, relative, new FragmentCache(), first, firstStats);
                    var secondStats = new IdeUpdateStats();
                    var actual = FragmentPath(tree, options, relative, first, new FragmentCache(), secondStats);
                    count++;
                    var name = relative + " " + (editor ? "editor" : "walker");
                    if (firstStats.FragmentsReused != 0 || firstStats.FragmentsBuilt < 1)
                    {
                        failures.Add(name + ": first build reused " + firstStats.FragmentsReused + ", built " + firstStats.FragmentsBuilt);
                    }
                    if (secondStats.FragmentsBuilt != 1 || secondStats.FragmentsReused != firstStats.FragmentsBuilt - 1)
                    {
                        failures.Add(name + ": second build reused " + secondStats.FragmentsReused + ", built " + secondStats.FragmentsBuilt
                            + " (first built " + firstStats.FragmentsBuilt + ")");
                    }
                    if (expected != actual)
                    {
                        failures.Add(name + ": second build differs " + FirstDifference(expected, actual));
                    }
                }
            }
            Assert.True(count > 0);
            Assert.True(failures.Count == 0, failures.Count + " failures in " + count + " builds:\n" + string.Join("\n", failures.Take(10)));
        }

        private static string Fixture(string name) => Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");

        /// <summary>
        /// A cache is valid for one set of build options: built with the editor options, it is ignored by a build with
        /// Blocks off or without comments, which builds every fragment and gives the full-build output.
        /// </summary>
        [Fact]
        public void FragmentPath_OtherOptions_PreviousIgnored()
        {
            var path = Fixture("nested_types");
            var editor = FixtureOptions(path, true);
            var tree = Parse(path, editor);
            var cache = new FragmentCache();
            FragmentPath(tree, editor, "nested_types.prg", new FragmentCache(), cache, new IdeUpdateStats());

            var walker = FixtureOptions(path, false);
            var stats = new IdeUpdateStats();
            var actual = FragmentPath(tree, walker, "nested_types.prg", cache, new FragmentCache(), stats);
            Assert.Equal(0, stats.FragmentsReused);
            Assert.Equal(StageA(tree, walker, "nested_types.prg"), actual);

            var noComments = FixtureOptions(path, true);
            noComments.Comments = false;
            stats = new IdeUpdateStats();
            var parts = FragmentBuilder.Build(tree, IdeOptionsOf(noComments), false, cache, new FragmentCache(), stats);
            Assert.Equal(0, stats.FragmentsReused);
            Assert.Empty(parts.Comments);
        }

        /// <summary>
        /// The tree's UDC rule set (the parser's UDC statements and the text blocks of BlockBuilder come from it) is part
        /// of the cache's validity: an incremental reparse keeps the set object, a tree with another #xcommand has another
        /// set, and a pending tree (no set) differs from a built one.
        /// </summary>
        [Fact]
        public void Validity_UdcRuleSet()
        {
            var options = FixtureOptions(Fixture("entities"), true);
            var ideOptions = IdeOptionsOf(options);
            const string text = "FUNCTION F() AS VOID\r\n    LOCAL s AS STRING\r\n    MYTEXT s\r\n    raw\r\n    ENDTEXT\r\n    RETURN\r\n";
            var parseOptions = XsIdeDocument.MapOptions(options);
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), parseOptions, XsParseMode.Ide, "");
            Assert.NotNull(tree.UdcRuleSet);
            int at = text.IndexOf("RETURN", StringComparison.Ordinal);
            var edited = (XsSyntaxTree)tree.WithChangedText(tree.Text.WithChanges(new TextChange(new TextSpan(at, 0), "x")));
            Assert.True(edited.LastParseWasIncremental);
            Assert.Same(tree.UdcRuleSet, edited.UdcRuleSet);
            var defined = XsSyntaxTree.ParseText(SourceText.From("#xcommand MYTEXT <v> => #text := <v>, chr(13)+chr(10)\r\n" + text), parseOptions, XsParseMode.Ide, "");
            Assert.NotSame(tree.UdcRuleSet, defined.UdcRuleSet);
            Assert.Equal(FragmentCacheValidity.Of(tree, ideOptions, true), FragmentCacheValidity.Of(edited, ideOptions, true));
            Assert.NotEqual(FragmentCacheValidity.Of(tree, ideOptions, true), FragmentCacheValidity.Of(defined, ideOptions, true));
            Assert.NotEqual(FragmentCacheValidity.Of(tree, ideOptions, true), FragmentCacheValidity.Of(tree, ideOptions, false));

            // a pending tree of the same text (the set not cached for its own key: a new #define line) has no set
            var pendingText = "#define VALIDITY_" + Guid.NewGuid().ToString("N") + " 1\r\n" + text;
            var pending = XsSyntaxTree.ParseText(SourceText.From(pendingText), parseOptions, XsParseMode.Ide, "", skipBodies: false, InternalSyntax.XsUdcRulesMode.CachedOnly);
            Assert.True(pending.UdcRulesPending);
            var built = XsSyntaxTree.ParseText(SourceText.From(pendingText), parseOptions, XsParseMode.Ide, "");
            Assert.False(built.UdcRulesPending);
            Assert.NotEqual(FragmentCacheValidity.Of(pending, ideOptions, true), FragmentCacheValidity.Of(built, ideOptions, true));
        }

        /// <summary>
        /// Building from a cache leaves its fragments unchanged: two builds of a shifted tree from the same
        /// cache are equal, and a build of the first tree from it still gives the first tree's output.
        /// </summary>
        [Fact]
        public void FragmentPath_BuildFromPrevious_LeavesPreviousUnchanged()
        {
            foreach (var name in new[] { "entities", "end_lines", "attributes", "nested_types" })
            {
                var path = Fixture(name);
                var options = FixtureOptions(path, true);
                var tree = Parse(path, options);
                var previous = new FragmentCache();
                var original = FragmentPath(tree, options, name, new FragmentCache(), previous, new IdeUpdateStats());

                // a line inserted after the first line of the first member with more than one line: every member after it moves by one line
                var lines = tree.Text.Lines;
                var first = tree.Root.Members.First(m => lines.GetLineFromPosition(m.Span.End).LineNumber > lines.GetLineFromPosition(m.Span.Start).LineNumber);
                int at = lines.GetLineFromPosition(first.Span.Start).EndIncludingLineBreak;
                var shifted = (XsSyntaxTree)tree.WithChangedText(tree.Text.WithChanges(new TextChange(new TextSpan(at, 0), "    // shifted\r\n")));
                Assert.True(shifted.LastParseWasIncremental, name);
                var stats1 = new IdeUpdateStats();
                var once = FragmentPath(shifted, options, name, previous, new FragmentCache(), stats1);
                var stats2 = new IdeUpdateStats();
                var twice = FragmentPath(shifted, options, name, previous, new FragmentCache(), stats2);
                Assert.True(stats1.FragmentsReused > 0, name);
                Assert.Equal(stats1.FragmentsReused, stats2.FragmentsReused);
                Assert.Equal(StageA(shifted, options, name), once);
                Assert.Equal(once, twice);

                var stats3 = new IdeUpdateStats();
                var again = FragmentPath(tree, options, name, previous, new FragmentCache(), stats3);
                Assert.Equal(1, stats3.FragmentsBuilt);
                Assert.Equal(original, again);
            }
        }

        /// <summary>
        /// A member after a <c>;</c> on the line of the previous member: the text in front of it on its line
        /// belongs to the previous member, so the same column does not mean the same text. Its fragment is never reused, not even by a
        /// second build of the same tree, and an edit in front of it that keeps its column gives the full build's output.
        /// </summary>
        [Fact]
        public void FragmentPath_MemberAfterSemicolon_NotReused()
        {
            var options = FixtureOptions(Fixture("entities"), true);
            const string text = "// two globals on one line\r\nGLOBAL a AS INT; GLOBAL b AS INT\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n";
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), XsIdeDocument.MapOptions(options), XsParseMode.Ide, "");
            var members = tree.Root.Members;
            var lines = tree.Text.Lines;
            Assert.Equal(3, members.Count);
            Assert.Equal(lines.GetLineFromPosition(members[0].Span.Start).LineNumber, lines.GetLineFromPosition(members[1].Span.Start).LineNumber);

            var first = new FragmentCache();
            var firstStats = new IdeUpdateStats();
            var expected = FragmentPath(tree, options, "semicolon", new FragmentCache(), first, firstStats);
            Assert.Equal(4, firstStats.FragmentsBuilt);
            var secondStats = new IdeUpdateStats();
            var again = FragmentPath(tree, options, "semicolon", first, new FragmentCache(), secondStats);
            // the first global and the function are reused; the second global and the end-of-file fragment are built
            Assert.Equal(2, secondStats.FragmentsReused);
            Assert.Equal(2, secondStats.FragmentsBuilt);
            Assert.Equal(expected, again);

            // the first global renamed: the text in front of the second one changes, its column stays
            int at = text.IndexOf("a AS INT", StringComparison.Ordinal);
            var edited = (XsSyntaxTree)tree.WithChangedText(tree.Text.WithChanges(new TextChange(new TextSpan(at, 1), "c")));
            Assert.Equal(members[1].FullSpan.Start, edited.Root.Members[1].FullSpan.Start);
            var editedStats = new IdeUpdateStats();
            var actual = FragmentPath(edited, options, "semicolon", first, new FragmentCache(), editedStats);
            Assert.Equal(StageA(edited, options, "semicolon"), actual);
            Assert.True(editedStats.FragmentsBuilt >= 2);
        }

        /// <summary>
        /// VerifyReuse's canonical text tells an empty string from null: IdeJson's schema output leaves both out, the
        /// verification text must not.
        /// </summary>
        [Fact]
        public void Canonical_NullAndEmptyDiffer()
        {
            IdeFile FileWith(string value) => new IdeFile
            {
                Entities = new List<IdeEntity> { new IdeEntity { Kind = "Function", Name = "F", Value = value } },
                Blocks = new List<IdeBlock>(),
                LocalsByEntity = new Dictionary<string, List<IdeLocal>>(),
                Unsupported = new List<IdeUnsupported>(),
            };
            var none = Array.Empty<IdeComment>();
            Assert.NotEqual(FragmentBuilder.Canonical(FileWith(null), none), FragmentBuilder.Canonical(FileWith(""), none));
            Assert.Equal(FragmentBuilder.Canonical(FileWith(null), none), FragmentBuilder.Canonical(FileWith(null), none));
            var schema = new StringWriter();
            IdeJson.Write(FileWith(""), schema);
            var schemaNull = new StringWriter();
            IdeJson.Write(FileWith(null), schemaNull);
            Assert.Equal(schemaNull.ToString(), schema.ToString());

            var nullText = new List<IdeComment> { new IdeComment { Line = 1, Column = 0, Text = null } };
            var emptyText = new List<IdeComment> { new IdeComment { Line = 1, Column = 0, Text = "" } };
            Assert.NotEqual(FragmentBuilder.Canonical(FileWith(null), nullText), FragmentBuilder.Canonical(FileWith(null), emptyText));
        }

        /// <summary>
        /// A fragment that does not move shares what the file-level passes leave alone, and copies the entities whose
        /// spans they change (END line, USING, end-of-file candidate), the pseudo-entities and the END-line spans; a moved fragment
        /// copies what holds positions.
        /// </summary>
        [Fact]
        public void Shifted_SharesOnlyWhatFileRulesKeep()
        {
            static IdeEntity Entity(string name) => new IdeEntity { Name = name, Span = new IdeSpan { StartLine = 5, Start = 100, Stop = 110 } };
            var fragment = new MemberFragment { Start = 100, Line = 5, LastFunction = 2 };
            fragment.Entities.AddRange(new[] { Entity("endLine"), Entity("using"), Entity("last"), Entity("plain") });
            fragment.EndLineEntities.Add((0, new IdeSpan { StartLine = 5, Start = 100, Stop = 120 }, 121));
            fragment.UsingIndices.Add(1);
            fragment.Pseudo.Add(new PseudoEntity { Entity = Entity("attribute") });
            fragment.Blocks.Add(new IdeBlock { Token = new IdeToken { Start = 105, Line = 5 } });
            fragment.Comments.Add(new IdeComment { Line = 6, Text = "// c" });
            fragment.DeclarationStarts[3] = 102;

            var same = fragment.Shifted(100, 5);
            Assert.Same(fragment.Entities[3], same.Entities[3]);
            for (int i = 0; i < 3; i++)
            {
                Assert.NotSame(fragment.Entities[i], same.Entities[i]);
                Assert.NotSame(fragment.Entities[i].Span, same.Entities[i].Span);
            }
            Assert.NotSame(fragment.Pseudo[0].Entity, same.Pseudo[0].Entity);
            Assert.NotSame(fragment.EndLineEntities[0].EosSpan, same.EndLineEntities[0].EosSpan);
            Assert.Same(fragment.Blocks, same.Blocks);
            Assert.Same(fragment.Comments, same.Comments);
            Assert.Same(fragment.DeclarationStarts, same.DeclarationStarts);

            var moved = fragment.Shifted(110, 7);
            Assert.NotSame(fragment.Entities[3], moved.Entities[3]);
            Assert.Equal(110, moved.Entities[3].Span.Start);
            Assert.Equal(7, moved.Entities[3].Span.StartLine);
            Assert.Equal(115, moved.Blocks[0].Token.Start);
            Assert.Equal(8, moved.Comments[0].Line);
            Assert.Equal(112, moved.DeclarationStarts[3]);
            // the source is unchanged
            Assert.Equal(100, fragment.Entities[3].Span.Start);
            Assert.Equal(105, fragment.Blocks[0].Token.Start);
            Assert.Equal(6, fragment.Comments[0].Line);
        }
    }
}
