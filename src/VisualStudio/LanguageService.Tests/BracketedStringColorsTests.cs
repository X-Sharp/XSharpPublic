//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using XSharp.LanguageService.Colorizer;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>A bracketed string is colored as a string wherever it stands, also behind a ( or a comma.</summary>
    public class BracketedStringColorsTests
    {
        [Theory]
        [InlineData("x := [text]")]
        [InlineData("Foo([text])")]
        [InlineData("Foo(1, [text])")]
        public void BracketedString_IsAString_BothSources(string statement)
        {
            var text = string.Join("\r\n", "FUNCTION F() AS VOID", "    " + statement, "    RETURN");
            var values = new[] { "dialect:VO" };
            int start = text.IndexOf("[text]", System.StringComparison.Ordinal);
            foreach (var source in new IXsTokenSource[] { SeamFixtures.Old(text, values), SeamFixtures.New(text, "VO", values) })
            {
                var color = ColorCore.ColorsOnLines(source, 1, 1).Single(c => c.Start == start);
                Assert.Equal(XsColorKind.String, color.Kind);
                Assert.Equal("[text]".Length, color.Length);
            }
        }
    }
}
