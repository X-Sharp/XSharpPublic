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
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The preprocessor's rules-only mode and the cached rule set (XsUdcRuleSets): a header layer
    /// per header key, a file layer per header key, path and directive texts, every rule stamped with its directive ordinal, the
    /// define history by ordinal, and the directive list (XsUdcDirectives, IdeParseResult.DirectiveStarts).
    /// </summary>
    public class UdcRuleSetTests : IDisposable
    {
        private readonly string _dir = Path.Combine(Path.GetTempPath(), "xs-udc-ruleset-" + Guid.NewGuid().ToString("N"));

        public UdcRuleSetTests()
        {
            Directory.CreateDirectory(_dir);
        }

        public void Dispose()
        {
            XsUdcRuleSets.ClockForTests = null;
            try
            {
                Directory.Delete(_dir, recursive: true);
            }
            catch (IOException)
            {
                // a file still open on a slow machine: the temp folder is cleaned up later
            }
        }

        private static XSharpParseOptions Core => XsIdeAdapter.ParseOptionsFor("Core");

        private static XSharpParseOptions Vo => XsIdeAdapter.ParseOptionsFor("VO");

        /// <summary>A file of the test folder (a subfolder is created).</summary>
        private string PathOf(string name, string? text = null)
        {
            var path = Path.Combine(_dir, name);
            Directory.CreateDirectory(Path.GetDirectoryName(path)!);
            if (text != null)
            {
                File.WriteAllText(path, text);
            }
            return path;
        }

        /// <summary>The directive lines of <paramref name="text"/> as the tree has them (XsUdcDirectives.Walk, then Of).</summary>
        private static IReadOnlyList<XsUdcDirective> DirectivesOf(string text, XSharpParseOptions options, string path)
        {
            // An Ide parse builds the rule set itself, so the directives come from a parse that takes cached rule
            // sets only and the test's own GetOrBuild is the first build
            var source = SourceText.From(text);
            var tree = XsSyntaxTree.ParseText(source, options, XsParseMode.Ide, path, skipBodies: false, XsUdcRulesMode.CachedOnly);
            return XsUdcDirectives.Of(source, XsUdcDirectives.Walk(tree));
        }

        private static IEnumerable<PPRule> AllRules(XsUdcRuleSet set) => set.Commands.Rules.Concat(set.Translates.Rules);

        /// <summary>The one rule of <paramref name="set"/> for <paramref name="key"/>, or null.</summary>
        private static PPRule RuleOf(XsUdcRuleSet set, string key)
            => AllRules(set).SingleOrDefault(r => string.Equals(r.Key, key, StringComparison.OrdinalIgnoreCase))!;

        private static XsUdcRuleSet HeaderOf(XSharpParseOptions options, string path)
            => XsUdcRuleSets.GetOrBuild(options, path, Array.Empty<XsUdcDirective>(), out _, out _);

        /// <summary>
        /// A file layer built from the native producer's tokens equals today's, also with an include on disk whose rules the
        /// preprocessor lexes itself (its include path keeps XSharpLexer) and a define that the file redefines.
        /// </summary>
        [Fact]
        public void BuildFile_NativeLexer_WithInclude_SameAsAntlr()
        {
            PathOf("rules.vh", "#command INCLUDED <x> => QOut(<x>)\r\n#define LIMIT 5\r\n");
            var text = "#include \"rules.vh\"\r\n#xcommand OWN <a> [TO <b>] => <b> := <a> // trailing\r\n#undef LIMIT\r\n#define LIMIT 7\r\nOWN 1 TO x\r\n";
            var path = PathOf("native.prg", text);
            var directives = DirectivesOf(text, Vo, path);
            var header = XsUdcRuleSets.BuildHeader(Vo, path, XsLexerKind.Antlr);

            var antlr = XsUdcRuleSets.BuildFile(Vo, path, directives, header, XsLexerKind.Antlr);
            var native = XsUdcRuleSets.BuildFile(Vo, path, directives, header, XsLexerKind.Native);

            Assert.Null(XSharp.Syntax.Shared.UdcParity.CompareSets(antlr, native));
            Assert.NotNull(RuleOf(native, "INCLUDED"));
            Assert.NotNull(RuleOf(native, "OWN"));
            Assert.Contains(native.Includes, i => i.Path.EndsWith("rules.vh", StringComparison.OrdinalIgnoreCase));
        }

        [Fact]
        public void Header_HasStandardRules_OrdinalZero()
        {
            var path = PathOf("a.prg");

            var header = XsUdcRuleSets.GetOrBuild(Vo, path, Array.Empty<XsUdcDirective>(), out _, out _);

            Assert.Null(header.Header);
            Assert.True(header.Commands.Count > 0);
            Assert.Equal(0, header.DirectiveCount);
            Assert.All(AllRules(header), rule =>
            {
                Assert.Equal(0, rule.Ordinal);
                Assert.False(rule.InMainFile);
            });
            var again = XsUdcRuleSets.GetOrBuild(Vo, path, Array.Empty<XsUdcDirective>(), out bool built, out bool headerBuilt);
            Assert.Same(header, again);
            Assert.False(headerBuilt);
            Assert.False(built);
        }

        [Fact]
        public void HeaderKey_DiffersByDialectAndStdDefs_SameForEqualOptions()
        {
            var path = PathOf("a.prg");

            var vo = XsUdcRuleSets.HeaderKey(Vo, path);

            Assert.Equal(vo, XsUdcRuleSets.HeaderKey(XsIdeAdapter.ParseOptionsFor("VO"), path));
            Assert.NotEqual(vo, XsUdcRuleSets.HeaderKey(Core, path));
            // the same way of building the options (the VS values), only the standard header differs
            var mapped = XsUdcRuleSets.HeaderKey(XsIdeAdapter.ParseOptionsFor("VO", new[] { "memvar-" }), path);
            Assert.Equal(mapped, XsUdcRuleSets.HeaderKey(XsIdeAdapter.ParseOptionsFor("VO", new[] { "memvar-" }), path));
            Assert.NotEqual(mapped, XsUdcRuleSets.HeaderKey(XsIdeAdapter.ParseOptionsFor("VO", new[] { "memvar-", "stddefs:Other.xh" }), path));
            Assert.NotEqual(mapped, XsUdcRuleSets.HeaderKey(XsIdeAdapter.ParseOptionsFor("VO", new[] { "memvar-", "nostddefs+" }), path));
        }

        [Fact]
        public void RuleSets_ProjectLocalHeader_ReplacesStandardHeader()
        {
            var local = PathOf(Path.Combine("local", "XSharpDefs.xh"), "#command LOCALCMD => ? 1\r\n");
            var one = PathOf(Path.Combine("local", "one.prg"));
            var two = PathOf(Path.Combine("local", "two.prg"));
            var other = PathOf(Path.Combine("other", "three.prg"));

            var localHeader = HeaderOf(Core, one);
            var otherHeader = HeaderOf(Core, other);

            Assert.NotNull(RuleOf(localHeader, "LOCALCMD"));
            Assert.Contains(localHeader.Includes, i => string.Equals(i.Path, local, StringComparison.OrdinalIgnoreCase));
            Assert.Null(RuleOf(otherHeader, "LOCALCMD"));
            Assert.Same(localHeader, HeaderOf(Core, two));
            Assert.NotEqual(XsUdcRuleSets.HeaderKey(Core, one), XsUdcRuleSets.HeaderKey(Core, other));
        }

        /// <summary>
        /// The standard header includes CustomDefs.xh, which the preprocessor looks for in the document's folder first. A
        /// folder with its own CustomDefs.xh gets its rules; folders without one share one header layer.
        /// </summary>
        [Fact]
        public void RuleSets_ProjectLocalCustomDefs_UsedOnlyInItsFolder()
        {
            PathOf(Path.Combine("custom", "CustomDefs.xh"), "#command LOCALCUSTOM => ? 1\r\n");
            var custom = PathOf(Path.Combine("custom", "one.prg"));
            var plainA = PathOf(Path.Combine("plainA", "two.prg"));
            var plainB = PathOf(Path.Combine("plainB", "three.prg"));

            var customHeader = HeaderOf(Core, custom);
            var headerA = HeaderOf(Core, plainA);
            var headerB = HeaderOf(Core, plainB);

            Assert.NotNull(RuleOf(customHeader, "LOCALCUSTOM"));
            Assert.Null(RuleOf(headerA, "LOCALCUSTOM"));
            Assert.Same(headerA, headerB);
            Assert.NotSame(customHeader, headerA);
            Assert.Equal(XsUdcRuleSets.HeaderKey(Core, plainA), XsUdcRuleSets.HeaderKey(Core, plainB));
            Assert.NotEqual(XsUdcRuleSets.HeaderKey(Core, custom), XsUdcRuleSets.HeaderKey(Core, plainA));
            // a file layer of the custom folder sees the folder's rules too
            var file = XsUdcRuleSets.GetOrBuild(Core, custom, DirectivesOf("#command OWNINCUSTOM => ? 2\r\n", Core, custom), out _, out _);
            Assert.Same(customHeader, file.Header);
            Assert.NotNull(RuleOf(file, "LOCALCUSTOM"));
        }

        [Fact]
        public void RuleSets_CustomDefsCreatedLater_Rebuilt()
        {
            long now = 0;
            XsUdcRuleSets.ClockForTests = () => now;
            var path = PathOf(Path.Combine("later", "doc.prg"));
            var first = HeaderOf(Core, path);
            Assert.Null(RuleOf(first, "LATERCUSTOM"));
            Assert.True(XsUdcRuleSets.TryGet(Core, path, Array.Empty<XsUdcDirective>(), out var cached));
            Assert.Same(first, cached);

            PathOf(Path.Combine("later", "CustomDefs.xh"), "#command LATERCUSTOM => ? 1\r\n");
            // the resolutions are cached for 2 s
            now = XsUdcRuleSets.CheckIntervalMs - 1;
            Assert.True(XsUdcRuleSets.TryGet(Core, path, Array.Empty<XsUdcDirective>(), out cached));
            Assert.Same(first, cached);
            now = XsUdcRuleSets.CheckIntervalMs;

            Assert.False(XsUdcRuleSets.TryGet(Core, path, Array.Empty<XsUdcDirective>(), out _));
            var rebuilt = XsUdcRuleSets.GetOrBuild(Core, path, Array.Empty<XsUdcDirective>(), out _, out bool headerBuilt);
            Assert.True(headerBuilt);
            Assert.NotSame(first, rebuilt);
            Assert.NotNull(RuleOf(rebuilt, "LATERCUSTOM"));
        }

        /// <summary>
        /// A folder new to the resolutions sees a file that appeared after another folder's build at once (no shared file query
        /// is used to resolve an include).
        /// </summary>
        [Fact]
        public void Resolve_NewFolder_SeesFileAtOnce()
        {
            long now = 0;
            XsUdcRuleSets.ClockForTests = () => now;
            var includer = PathOf(Path.Combine("shared", "inc.xh"), "");
            var docA = PathOf(Path.Combine("a", "doc.prg"));
            var docB = PathOf(Path.Combine("b", "doc.prg"));
            Assert.StartsWith("missing:", XsUdcRuleSets.Resolve(Core, docA, "late.vh", includer));

            var late = PathOf(Path.Combine("shared", "late.vh"), "#define LATE\r\n");
            Assert.StartsWith(late + "|", XsUdcRuleSets.Resolve(Core, docB, "late.vh", includer), StringComparison.OrdinalIgnoreCase);
        }

        /// <summary>A file layer whose own #include was not found is rebuilt when the file appears (within 2 s).</summary>
        [Fact]
        public void FileLayer_MissingIncludeCreatedLater_Rebuilt()
        {
            long now = 0;
            XsUdcRuleSets.ClockForTests = () => now;
            var path = PathOf("appears.prg");
            var directives = DirectivesOf("#include \"appears.vh\"\r\n", Core, path);
            var first = XsUdcRuleSets.GetOrBuild(Core, path, directives, out _, out _);
            Assert.Null(RuleOf(first, "APPEARED"));

            PathOf("appears.vh", "#command APPEARED => ? 1\r\n");
            now = XsUdcRuleSets.CheckIntervalMs;

            Assert.False(XsUdcRuleSets.TryGet(Core, path, directives, out _));
            var rebuilt = XsUdcRuleSets.GetOrBuild(Core, path, directives, out bool built, out _);
            Assert.True(built);
            Assert.NotNull(RuleOf(rebuilt, "APPEARED"));
        }

        private const string OrdinalText =
            "#define A 1\r\n" +
            "FUNCTION F() AS VOID\r\n" +
            "#command FOO <x> => ? <x>\r\n" +
            "    RETURN\r\n" +
            "#undef A\r\n" +
            "#include \"fixture.vh\"\r\n";

        [Fact]
        public void FileLayer_OrdinalsFollowDirectiveLines()
        {
            PathOf("fixture.vh", "#command BAR <x> => ? <x>\r\n");
            var path = PathOf("ordinals.prg", OrdinalText);
            var directives = DirectivesOf(OrdinalText, Core, path);
            Assert.Equal(4, directives.Count);

            var set = XsUdcRuleSets.GetOrBuild(Core, path, directives, out bool built, out _);

            Assert.True(built);
            Assert.NotNull(set.Header);
            Assert.Equal(4, set.DirectiveCount);
            var foo = RuleOf(set, "FOO");
            var bar = RuleOf(set, "BAR");
            Assert.Equal(2, foo.Ordinal);
            Assert.True(foo.InMainFile);
            Assert.Equal(4, bar.Ordinal);
            Assert.False(bar.InMainFile);
            Assert.False(set.DefinesAt(0).ContainsKey("A"));
            Assert.True(set.DefinesAt(1).ContainsKey("A"));
            Assert.Equal("1", set.DefinesAt(2)["A"].Single().Text);
            Assert.False(set.DefinesAt(3).ContainsKey("A"));
            Assert.False(set.DefinesAt(4).TryGetValue("A", out _));
            Assert.Throws<NotSupportedException>(() => set.DefinesAt(1).Remove("A"));
            Assert.Equal((2, 0), set.OwnRuleLine(foo));
            Assert.Equal((-1, -1), set.OwnRuleLine(bar));
            Assert.Contains(set.Includes, i => i.Path.EndsWith("fixture.vh", StringComparison.OrdinalIgnoreCase));
        }

        [Fact]
        public void FileLayer_DoesNotChangeHeader()
        {
            var path = PathOf("own.prg");
            var header = HeaderOf(Vo, path);
            int commands = header.Commands.Count;
            int translates = header.Translates.Count;

            var set = XsUdcRuleSets.GetOrBuild(Vo, path, DirectivesOf("#command OWNCMD <x> => ? <x>\r\n#translate OWNTR(<x>) => (<x>)\r\n", Vo, path), out _, out _);

            Assert.Same(header, set.Header);
            Assert.NotNull(RuleOf(set, "OWNCMD"));
            Assert.Equal(commands, header.Commands.Count);
            Assert.Equal(translates, header.Translates.Count);
            Assert.Null(RuleOf(header, "OWNCMD"));
            Assert.All(AllRules(header), rule => Assert.Equal(0, rule.Ordinal));
        }

        [Fact]
        public void NoDirectives_SharesHeaderLayer()
        {
            var path = PathOf("plain.prg");
            var header = HeaderOf(Core, path);

            var none = XsUdcRuleSets.GetOrBuild(Core, path, DirectivesOf("FUNCTION F() AS VOID\r\n    RETURN\r\n", Core, path), out bool built, out _);
            var file = XsUdcRuleSets.GetOrBuild(Core, path, DirectivesOf("#command X1 => ? 1\r\n", Core, path), out _, out _);

            Assert.Same(header, none);
            Assert.False(built);
            Assert.Same(header, file.Header);
            Assert.True(XsUdcRuleSets.TryGet(Core, path, Array.Empty<XsUdcDirective>(), out var cached));
            Assert.Same(header, cached);
        }

        /// <summary>
        /// A file whose directives cannot change the rules or the defines (#region, #endregion, the conditionals, #pragma,
        /// #nullable) gets the header layer, with either lexer and without a build of its own.
        /// </summary>
        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void NoRuleDirectives_SharesHeaderLayer(bool native)
        {
            var lexer = native ? XsLexerKind.Native : XsLexerKind.Antlr;
            var path = PathOf("regions.prg");
            var header = HeaderOf(Core, path);
            const string Text = "#region Code\r\n#ifdef DEBUG\r\n#pragma warnings(165, off)\r\n#else\r\n#endif\r\n#IFNDEF NOTSET\r\n#endif\r\n"
                + "#if __XSHARP__\r\n#endif\r\n#nullable enable\r\n#endregion\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n";
            var directives = DirectivesOf(Text, Core, path);

            var set = XsUdcRuleSets.GetOrBuild(Core, path, directives, out bool built, out _, lexer);

            Assert.Equal(11, directives.Count);
            Assert.Same(header, set);
            Assert.False(built);
            Assert.True(XsUdcRuleSets.TryGet(Core, path, directives, out var cached));
            Assert.Same(header, cached);
        }

        /// <summary>A directive that can change the rules or the defines, or one not known to leave them alone, still gets a file layer.</summary>
        [Theory]
        [InlineData("#region R\r\n#define LIMIT 5\r\n#endregion\r\n")]
        [InlineData("#ifdef DEBUG\r\n#undef __XSHARP__\r\n#endif\r\n")]
        [InlineData("#region R\r\n#include \"inc.vh\"\r\n#endregion\r\n")]
        [InlineData("#region R\r\n#translate T1(<x>) => <x>\r\n#endregion\r\n")]
        [InlineData("#region R\r\n#xcommand C1 => ? 1\r\n#endregion\r\n")]
        [InlineData("#line 10\r\n")]
        [InlineData("#warning check\r\n")]
        [InlineData("#pragma options(\"vo2\", on)\r\n#pragma warnings ( pop\r\n")]
        public void RuleOrUnknownDirectives_BuildFileLayer(string text)
        {
            PathOf("inc.vh", "#define INC 1\r\n");
            var path = PathOf("withrules.prg");
            var header = HeaderOf(Core, path);
            var directives = DirectivesOf(text, Core, path);

            var set = XsUdcRuleSets.GetOrBuild(Core, path, directives, out bool built, out _, XsLexerKind.Native);

            Assert.True(built);
            Assert.NotSame(header, set);
            Assert.Same(header, set.Header);
            Assert.Equal(directives.Count, set.DirectiveCount);
        }

        /// <summary>
        /// A broken #pragma line (today's preprocessor throws on it) is no reason for the header layer; the
        /// ANTLR build still fails and is latched, as before.
        /// </summary>
        [Fact]
        public void BrokenPragma_AntlrBuildStillFails()
        {
            var path = PathOf("brokenpragma.prg");
            HeaderOf(Core, path);
            var directives = new[] { new XsUdcDirective(0, 0, 1, "#region R"), new XsUdcDirective(11, 1, 1, "#pragma warnings ( pop") };

            Assert.ThrowsAny<Exception>(() => XsUdcRuleSets.GetOrBuild(Core, path, directives, out _, out _, XsLexerKind.Antlr));
        }

        [Fact]
        public void Key_SameDirectivesOtherLines_SameSet()
        {
            var path = PathOf("lines.prg");
            const string Directive = "#command SAMEKEY <x> => ? <x>";
            var first = XsUdcRuleSets.GetOrBuild(Core, path, DirectivesOf(Directive + "\r\nFUNCTION F() AS VOID\r\n", Core, path), out bool firstBuilt, out _);

            var moved = DirectivesOf("FUNCTION G() AS VOID\r\n    RETURN\r\n\r\n" + Directive + "\r\nFUNCTION F() AS VOID\r\n", Core, path);
            var second = XsUdcRuleSets.GetOrBuild(Core, path, moved, out bool secondBuilt, out _);

            Assert.True(firstBuilt);
            Assert.Equal(3, moved[0].FirstLine);
            Assert.Same(first, second);
            Assert.False(secondBuilt);
            Assert.True(XsUdcRuleSets.TryGet(Core, path, moved, out var cached));
            Assert.Same(first, cached);
        }

        [Fact]
        public void Key_DirectiveTextChanged_NewSet()
        {
            var path = PathOf("changed.prg");
            var first = XsUdcRuleSets.GetOrBuild(Core, path, DirectivesOf("#command CHG1 <x> => ? <x>\r\n", Core, path), out _, out _);

            var changed = DirectivesOf("#command CHG2 <x> => ? <x>\r\n", Core, path);
            Assert.False(XsUdcRuleSets.TryGet(Core, path, changed, out _));
            var second = XsUdcRuleSets.GetOrBuild(Core, path, changed, out bool built, out _);

            Assert.NotSame(first, second);
            Assert.True(built);
            Assert.NotNull(RuleOf(second, "CHG2"));
            Assert.Null(RuleOf(second, "CHG1"));
        }

        [Fact]
        public void Include_Touched_Rebuilt()
        {
            long now = 0;
            XsUdcRuleSets.ClockForTests = () => now;
            var include = PathOf("touched.vh", "#command TOUCHED <x> => ? <x>\r\n");
            var path = PathOf("touch.prg");
            var directives = DirectivesOf("#include \"touched.vh\"\r\n", Core, path);
            var set = XsUdcRuleSets.GetOrBuild(Core, path, directives, out bool built, out _);
            Assert.True(built);
            Assert.NotNull(RuleOf(set, "TOUCHED"));

            File.SetLastWriteTimeUtc(include, File.GetLastWriteTimeUtc(include).AddSeconds(10));
            // checked at most every 2 s: still the cached set
            now = XsUdcRuleSets.CheckIntervalMs - 1;
            Assert.True(XsUdcRuleSets.TryGet(Core, path, directives, out var cached));
            Assert.Same(set, cached);
            now = XsUdcRuleSets.CheckIntervalMs;

            Assert.False(XsUdcRuleSets.TryGet(Core, path, directives, out _));
            var rebuilt = XsUdcRuleSets.GetOrBuild(Core, path, directives, out bool rebuiltNow, out _);
            Assert.True(rebuiltNow);
            Assert.NotSame(set, rebuilt);
        }

        [Fact]
        public void Build_IncompleteDirectives_NoThrow_InvalidRuleIgnored()
        {
            var path = PathOf("incomplete.prg");
            var directives = DirectivesOf("#command FOO <x> =\r\n#define\r\n#include \"x\r\nFUNCTION F() AS VOID\r\n", Core, path);
            Assert.Equal(3, directives.Count);

            var set = XsUdcRuleSets.GetOrBuild(Core, path, directives, out _, out _);

            Assert.Equal(3, set.DirectiveCount);
            Assert.Null(RuleOf(set, "FOO"));
        }

        [Fact]
        public void Build_MissingInclude_NoThrow()
        {
            var path = PathOf("missing.prg");
            var directives = DirectivesOf("#include \"does-not-exist.vh\"\r\n#command AFTERMISSING => ? 1\r\n", Core, path);

            var set = XsUdcRuleSets.GetOrBuild(Core, path, directives, out _, out _);

            Assert.Equal(2, set.DirectiveCount);
            Assert.Equal(2, RuleOf(set, "AFTERMISSING").Ordinal);
        }

        [Fact]
        public void EnsureBuilt_Parallel_BuildsOnce()
        {
            var path = PathOf("parallel.prg");
            var directives = DirectivesOf("#command P" + Guid.NewGuid().ToString("N") + " <x> => ? <x>\r\n", Core, path);
            HeaderOf(Core, path);
            const int Threads = 8;
            var results = new XsUdcRuleSet[Threads];
            var built = new bool[Threads];
            using (var barrier = new Barrier(Threads))
            {
                Parallel.For(0, Threads, new ParallelOptions { MaxDegreeOfParallelism = Threads }, i =>
                {
                    barrier.SignalAndWait();
                    results[i] = XsUdcRuleSets.GetOrBuild(Core, path, directives, out built[i], out _);
                });
            }

            Assert.Equal(1, built.Count(b => b));
            Assert.All(results, r => Assert.Same(results[0], r));
        }

        [Fact]
        public void Directives_Continuation_TextSpansLines()
        {
            const string Text = "#command FOO <x> ;\r\n   => ? <x>\r\nFUNCTION F() AS VOID\r\n";
            var path = PathOf("continued.prg");

            var directives = DirectivesOf(Text, Core, path);

            var directive = Assert.Single(directives);
            Assert.Equal(0, directive.Start);
            Assert.Equal(0, directive.FirstLine);
            Assert.Equal(2, directive.LineCount);
            Assert.Equal("#command FOO <x> ;\r\n   => ? <x>", directive.Text);
            var set = XsUdcRuleSets.GetOrBuild(Core, path, directives, out _, out _);
            Assert.Equal((1, 0), set.OwnRuleLine(RuleOf(set, "FOO")));
        }

        [Fact]
        public void Directives_ContinuationAfterComment_AndNone()
        {
            const string Text = "  #command A <x> ; // more\r\n => ? <x>\r\n#define B \"x;\" // c;\r\n#define C 1 /* ; */\r\nx\r\n";
            var text = SourceText.From(Text);

            var directives = XsUdcDirectives.Of(text, new[] { 2, Text.IndexOf("#define B", StringComparison.Ordinal), Text.IndexOf("#define C", StringComparison.Ordinal) });

            Assert.Equal(new[] { 2, 1, 1 }, directives.Select(d => d.LineCount));
            Assert.Equal("  #command A <x> ; // more\r\n => ? <x>", directives[0].Text);
            Assert.Equal(new[] { 0, 2, 3 }, directives.Select(d => d.FirstLine));
        }

        [Fact]
        public void Directives_ResultStartsEqualTreeWalk()
        {
            var failures = new List<string>();
            foreach (var fixture in Directory.GetFiles(IdeGoldenTests.FixtureDir, "*.prg").OrderBy(f => f, StringComparer.Ordinal))
            {
                var dialect = IdeGoldenTests.DialectOf(fixture);
                var options = new IdeParseOptions { Dialect = dialect, SourcePath = fixture, Blocks = true, Locals = false };
                var document = XsIdeDocument.Parse(File.ReadAllText(fixture), options);
                var starts = document.Current.DirectiveStarts;
                Assert.NotNull(starts);
                var walked = XsUdcDirectives.Walk(document.Tree);
                if (!starts.SequenceEqual(walked))
                {
                    failures.Add(Path.GetFileName(fixture) + ": result " + string.Join(",", starts) + " / walk " + string.Join(",", walked));
                }
            }
            Assert.True(failures.Count == 0, string.Join("\n", failures));
            Assert.NotEmpty(XsUdcDirectives.Walk(XsIdeDocument.Parse(File.ReadAllText(Path.Combine(IdeGoldenTests.FixtureDir, "directives.prg")),
                new IdeParseOptions { Dialect = "Core", Blocks = true }).Tree));
            Assert.Null(XsIdeDocument.Parse("FUNCTION F() AS VOID\r\n", new IdeParseOptions { Dialect = "Core", Blocks = false }).Current.DirectiveStarts);

            // a keystroke chain as FacadeKeystroke runs it (insert, then undo): the incremental result equals a full parse
            var path = Path.Combine(IdeGoldenTests.FixtureDir, "directives.prg");
            var original = File.ReadAllText(path);
            var chainOptions = new IdeParseOptions { Dialect = IdeGoldenTests.DialectOf(path), SourcePath = path, Blocks = true, Locals = false, Comments = true };
            var random = new Random(20261107);
            var chain = XsIdeDocument.Parse(original, chainOptions);
            int incremental = 0;
            for (int e = 0; e < 100; e++)
            {
                int position = (int)random.NextInt64(original.Length);
                if (position > 0 && position < original.Length && original[position - 1] == '\r' && original[position] == '\n')
                {
                    position--;
                }
                var letter = ((char)('a' + random.Next(26))).ToString();
                var inserted = original.Insert(position, letter);
                var result = chain.Update(new[] { new IdeTextChange(position, 0, letter) });
                Assert.Null(result.File.Crash);
                incremental += result.Stats.Incremental ? 1 : 0;
                CompareStarts(result, inserted, chainOptions, chain.Tree, "edit " + e + " insert", failures);
                var undone = chain.Update(new[] { new IdeTextChange(position, 1, "") });
                Assert.Null(undone.File.Crash);
                CompareStarts(undone, original, chainOptions, chain.Tree, "edit " + e + " undo", failures);
            }
            Assert.True(failures.Count == 0, string.Join("\n", failures.Take(20)));
            Assert.True(incremental > 0, "no update of the chain was incremental");
        }

        private static void CompareStarts(IdeParseResult result, string text, IdeParseOptions options, XsSyntaxTree tree, string label, List<string> failures)
        {
            var full = XsIdeDocument.Parse(text, options).Current.DirectiveStarts;
            if (!result.DirectiveStarts.SequenceEqual(full))
            {
                failures.Add(label + ": incremental " + string.Join(",", result.DirectiveStarts) + " / full " + string.Join(",", full));
            }
            var walked = XsUdcDirectives.Walk(tree);
            if (!result.DirectiveStarts.SequenceEqual(walked))
            {
                failures.Add(label + ": incremental " + string.Join(",", result.DirectiveStarts) + " / walk " + string.Join(",", walked));
            }
        }
    }
}
