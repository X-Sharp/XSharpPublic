//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.IO;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>Which open documents a saved file concerns (their include list names it).</summary>
    public class IncludeSaveReparseTests
    {
        private static readonly string Folder = Path.Combine(Path.GetTempPath(), "xs-include-save");

        [Fact]
        public void Includes_SamePathIgnoringCaseAndDots()
        {
            var header = Path.Combine(Folder, "cond.xh");
            var includes = new[] { Path.Combine(Folder, "Other.xh"), Path.Combine(Folder, "sub", "..", "COND.XH") };

            Assert.True(IncludeSaveReparse.Includes(includes, header));
        }

        [Fact]
        public void Includes_OtherFileOrNoPath_False()
        {
            var header = Path.Combine(Folder, "cond.xh");

            Assert.False(IncludeSaveReparse.Includes(new[] { Path.Combine(Folder, "cond2.xh") }, header));
            Assert.False(IncludeSaveReparse.Includes(new[] { "XSharpDefs.xh|embedded", null, "" }, header));
            Assert.False(IncludeSaveReparse.Includes(null, header));
            Assert.False(IncludeSaveReparse.Includes(new[] { header }, null));
        }
    }
}
