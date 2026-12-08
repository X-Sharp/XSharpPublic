//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;
using XSharp.LanguageService.Colorizer;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The broken directive lines of the new parser's tree as the editor's error tags
    /// (DirectiveErrorTags.For): the span of the line and the message of the parse diagnostic; nothing for other parse errors,
    /// inactive lines, a lexer-only source or the native lexer switch off.
    /// </summary>
    public class DirectiveErrorTagsTests
    {
        private const string Body = "FUNCTION Start() AS VOID\r\n    RETURN\r\n";

        private static TreeTokenSource Source(string text, string path = null, bool nativeLexer = true)
        {
            var result = XsIdeDocument.Parse(text, new IdeParseOptions
            {
                Dialect = "VO",
                VsValues = new[] { "dialect:VO" },
                SourcePath = path ?? SeamFixtures.DocumentPath,
                NativeLexer = nativeLexer,
            }).Current;
            Assert.NotNull(result.Tokens);
            return new TreeTokenSource(result.Tokens, text, 1);
        }

        private static string LineText(string text, int start, int length) => text.Substring(start, length);

        /// <summary>A bare #line: one tag on exactly that line, with the text of XS1576.</summary>
        [Fact]
        public void BrokenLine_YieldsOneTagOnItsLine()
        {
            var text = "#define A\r\n#line\r\n" + Body;
            var tags = DirectiveErrorTags.For(Source(text));
            var tag = Assert.Single(tags);
            Assert.Equal("#line", LineText(text, tag.Start, tag.Length));
            Assert.Equal(text.IndexOf("#line", StringComparison.Ordinal), tag.Start);
            Assert.Contains("#line", tag.Message);
            Assert.Contains("missing or invalid", tag.Message);
        }

        /// <summary>An inactive broken line is silent.</summary>
        [Fact]
        public void InactiveBrokenLine_NoTag()
        {
            var text = "#ifdef NOT_DEFINED\r\n#line\r\n#endif\r\n" + Body;
            Assert.Empty(DirectiveErrorTags.For(Source(text)));
        }

        /// <summary>A broken line in an include file: the tag is on the #include line of this file.</summary>
        [Fact]
        public void IncludeWithBrokenLine_TagOnIncludeLine()
        {
            var folder = Path.Combine(Path.GetTempPath(), "oi238_tags_" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                File.WriteAllText(Path.Combine(folder, "inc.vh"), "#define B 1\r\n#line\r\n");
                var text = "#define A\r\n#include \"inc.vh\"\r\n" + Body;
                var tags = DirectiveErrorTags.For(Source(text, Path.Combine(folder, "a.prg")));
                var tag = Assert.Single(tags);
                Assert.Equal("#include \"inc.vh\"", LineText(text, tag.Start, tag.Length));
                Assert.Contains("line 2", tag.Message);
            }
            finally
            {
                Directory.Delete(folder, recursive: true);
            }
        }

        /// <summary>No broken directive: no tag, also when the text has other parse errors (XS9002 stays invisible).</summary>
        [Fact]
        public void NoBrokenLines_NoTags()
        {
            var text = "#define A\r\nFUNCTION Start( AS VOID\r\n    x := := 1\r\n    RETURN\r\nCLASS ENDCLASS ENDCLASS\r\n";
            var source = Source(text);
            Assert.Empty(DirectiveErrorTags.For(source));
            Assert.Empty(DirectiveErrorTags.For(null));
        }

        /// <summary>The native lexer switch off keeps today's behaviour: the preprocessor loses the line, no directive tag.</summary>
        [Fact]
        public void SwitchOff_NoDirectiveTags()
        {
            var text = "#define A\r\n#line\r\n" + Body;
            Assert.Empty(DirectiveErrorTags.For(Source(text, nativeLexer: false)));
        }

        /// <summary>A lexer-only source (the failed version's colors) has no tree: no tag.</summary>
        [Fact]
        public void LexOnlySource_NoDirectiveTags()
        {
            var text = "#define A\r\n#line\r\n" + Body;
            Assert.Empty(DirectiveErrorTags.For(SeamFixtures.LexOnly(text, "VO")));
        }

        /// <summary>The text is the diagnostic's own (one source of truth), several kinds in source order.</summary>
        [Fact]
        public void SeveralKinds_InSourceOrder()
        {
            var text = "#line\r\n#line 5 \"x.prg\"\r\n#pragma warnings ( pop\r\n" + Body;
            var tags = DirectiveErrorTags.For(Source(text));
            Assert.Equal(3, tags.Count);
            Assert.Equal(tags.OrderBy(t => t.Start).ToList(), tags.ToList());
            Assert.Equal(new[] { "#line", "#line 5 \"x.prg\"", "#pragma warnings ( pop" }, tags.Select(t => LineText(text, t.Start, t.Length)).ToArray());
            Assert.All(tags, t => Assert.False(string.IsNullOrEmpty(t.Message)));
        }
    }
}
