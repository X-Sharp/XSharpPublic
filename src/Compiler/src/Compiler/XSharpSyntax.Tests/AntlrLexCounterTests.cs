//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Every <c>XSharpLexer</c> construction of the new path goes through <see cref="XsAntlrLexCounters"/>, so the
    /// log field <c>antlrlex=</c> can show that none is left. The tests run in the collection that does not run in parallel with
    /// other lexing tests and assert deltas around their own calls.
    /// </summary>
    [Collection(nameof(HeaderCacheCollection))]
    public class AntlrLexCounterTests
    {
        [Fact]
        public void Create_CountsPerSite()
        {
            var options = XSharpParseOptions.Default;
            foreach (XsAntlrLexSite site in Enum.GetValues(typeof(XsAntlrLexSite)))
            {
                int site0 = XsAntlrLexCounters.Get(site);
                int total0 = XsAntlrLexCounters.Total;
                var lexer = XsAntlrLexCounters.Create(site, "x := 1\r\n", "", options);
                Assert.NotNull(lexer);
                Assert.Equal(site0 + 1, XsAntlrLexCounters.Get(site));
                Assert.Equal(total0 + 1, XsAntlrLexCounters.Total);
            }
        }

        [Fact]
        public void Summary_HasAntlrlexField()
        {
            Assert.Matches(@"^lexnative=\d+ lexantlr=\d+ antlrlex=\d+$", IdeLexCounters.Summary());
            int total = XsAntlrLexCounters.Total;
            XsAntlrLexCounters.Create(XsAntlrLexSite.PlainLex, "x := 1\r\n", "", XSharpParseOptions.Default);
            Assert.EndsWith(" antlrlex=" + (total + 1), IdeLexCounters.Summary());
        }

        [Fact]
        public void SwitchOff_FileLex_Counted()
        {
            int file0 = XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex);
            var doc = XsIdeDocument.Parse("x := 1\r\n", new IdeParseOptions { Dialect = "Core", NativeLexer = false });
            Assert.Equal("antlr:off", doc.Current.LexRoute);
            Assert.True(XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex) >= file0 + 1, "FileLex " + file0 + " -> " + XsAntlrLexCounters.Get(XsAntlrLexSite.FileLex));
        }
    }
}
