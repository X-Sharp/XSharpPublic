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
    /// <summary>
    /// A line inside TEXT … ENDTEXT is text to its end, a // or && in it included (the compiler appends every token of a
    /// text line to the string); its hidden pieces get the text-block color too, on the old and the new source alike.
    /// </summary>
    public class TextBlockColorsTests
    {
        private const string TextLine = "see http://x.com // no && none";

        private static string Source(string dialect)
            => string.Join("\r\n", "FUNCTION F() AS VOID", "    LOCAL cVar", dialect == "FoxPro" ? "    TEXT TO cVar" : "    TEXT",
                TextLine, "    ENDTEXT", "    RETURN");

        [Theory]
        [InlineData("FoxPro")]
        [InlineData("VO")]
        public void TextLine_IsTextBlockToItsEnd_BothSources(string dialect)
        {
            var text = Source(dialect);
            var values = new[] { "dialect:" + dialect };
            int start = text.IndexOf(TextLine, System.StringComparison.Ordinal);
            foreach (var source in new IXsTokenSource[] { SeamFixtures.Old(text, values), SeamFixtures.New(text, dialect, values) })
            {
                var colors = ColorCore.ColorsOnLines(source, 3, 3).Where(c => c.Start < start + TextLine.Length).ToList();
                Assert.All(colors, c => Assert.Equal(XsColorKind.TextBlock, c.Kind));
                // the colored pieces cover the line without a gap
                int next = start;
                foreach (var c in colors.OrderBy(c => c.Start))
                {
                    Assert.Equal(next, c.Start);
                    next = c.Start + c.Length;
                }
                Assert.Equal(start + TextLine.Length, next);
            }
        }
    }
}
