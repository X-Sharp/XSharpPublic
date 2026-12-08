//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// Goto Definition and quick info on a UDC keyword (XSharpLookup.UdcSymbol) give the same symbol on the
    /// new path (the matcher view) as on the old one (the VSParser whole-file lex), for every kind of rule (PPUDCType) of the
    /// document and for a rule of the standard header of VO, FoxPro and XBase++. Both sources lex the same document path
    /// (SeamFixtures.DocumentPath). The symbol's interval is not compared: the new path's rule token carries no offset.
    /// </summary>
    public class UdcLookupTests
    {
        private static string Join(params string[] lines) => string.Join("\r\n", lines);

        // one rule of every kind, each used once below
        private static readonly string OwnRules = Join(
            "#define PSEUDO(x) ((x) + 1)",          // 0  Define (a pseudo function)
            "#command CMDA <x> => QOut(<x>)",       // 1  Command
            "#translate TRA(<x>) => (<x>)",         // 2  Translate
            "#xcommand XCMDA <x> => QOut(<x>)",     // 3  XCommand
            "#xtranslate XTRA(<x>) => (<x>)",       // 4  XTranslate
            "#ycommand YCmdA <x> => QOut(<x>)",     // 5  YCommand
            "#ytranslate YTrA(<x>) => (<x>)",       // 6  YTranslate
            "FUNCTION Start() AS VOID",             // 7
            "    LOCAL a AS INT",                   // 8
            "    a := PSEUDO(1)",                   // 9
            "    CMDA 1",                           // 10
            "    a := TRA(2)",                      // 11
            "    XCMDA 1",                          // 12
            "    a := XTRA(3)",                     // 13
            "    YCmdA 1",                          // 14
            "    a := YTrA(4)",                     // 15
            "    DEFAULT a TO 1",                   // 16 the VO header's DEFAULT
            "    RETURN");                          // 17

        private static readonly string FoxPro = Join(
            "FUNCTION Start()",
            "    SET BELL TO 1",                    // 1 FoxProCmd.xh: #command SET BELL TO [<*any*>]
            "    RETURN");

        private static readonly string Xpp = Join(
            "FUNCTION Start()",
            "    REQUEST Foo",                      // 1 XbasePPCmd.xh: #xcommand REQUEST <id1> [,<idn> ]
            "    RETURN");

        /// <summary>The UDC keyword <paramref name="word"/> of <paramref name="line"/> on both sources: equal rule type, and
        /// XSharpLookup.UdcSymbol gives an equal symbol (kind, file, start line and column, name).</summary>
        private static void AssertNewEqualsOld(string text, string dialect, int line, string word, int udcType)
        {
            var values = new[] { "dialect:" + dialect };
            var old = (XSharpToken)SeamFixtures.Old(text, values).LineTokens(line, false).First(t => t.Text == word);
            var tree = (XSharpToken)SeamFixtures.New(text, dialect, values).LineTokens(line, false).First(t => t.Text == word);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, old.Type);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, tree.Type);
            Assert.Equal(udcType, old.UDCType);
            Assert.Equal(old.UDCType, tree.UDCType);

            var oldSymbol = Assert.IsType<XSourceMemberSymbol>(XSharpLookup.UdcSymbol(old));
            var newSymbol = XSharpLookup.UdcSymbol(tree);
            Assert.NotNull(newSymbol);
            var symbol = Assert.IsType<XSourceMemberSymbol>(newSymbol);
            Assert.Equal(Show(oldSymbol), Show(symbol));
        }

        private static string Show(XSourceMemberSymbol s)
            => s.Kind + "|" + s.File.FullPath + "|" + s.Range.StartLine + "|" + s.Range.StartColumn + "|" + s.Name;

        [Fact]
        public void UdcSymbol_NewEqualsOld_Define() => AssertNewEqualsOld(OwnRules, "VO", 9, "PSEUDO", 1);

        [Fact]
        public void UdcSymbol_NewEqualsOld_Command() => AssertNewEqualsOld(OwnRules, "VO", 10, "CMDA", 2);

        [Fact]
        public void UdcSymbol_NewEqualsOld_Translate() => AssertNewEqualsOld(OwnRules, "VO", 11, "TRA", 3);

        [Fact]
        public void UdcSymbol_NewEqualsOld_XCommand() => AssertNewEqualsOld(OwnRules, "VO", 12, "XCMDA", 4);

        [Fact]
        public void UdcSymbol_NewEqualsOld_XTranslate() => AssertNewEqualsOld(OwnRules, "VO", 13, "XTRA", 5);

        [Fact]
        public void UdcSymbol_NewEqualsOld_YCommand() => AssertNewEqualsOld(OwnRules, "VO", 14, "YCmdA", 6);

        [Fact]
        public void UdcSymbol_NewEqualsOld_YTranslate() => AssertNewEqualsOld(OwnRules, "VO", 15, "YTrA", 7);

        [Fact]
        public void UdcSymbol_NewEqualsOld_HeaderVo() => AssertNewEqualsOld(OwnRules, "VO", 16, "DEFAULT", 4);

        [Fact]
        public void UdcSymbol_NewEqualsOld_HeaderFoxPro() => AssertNewEqualsOld(FoxPro, "FoxPro", 1, "SET", 2);

        [Fact]
        public void UdcSymbol_NewEqualsOld_HeaderXpp() => AssertNewEqualsOld(Xpp, "XPP", 1, "REQUEST", 4);

        /// <summary>The one-line lex (LexText, a line typed after the parse): the UDC keywords of a header rule carry the rule
        /// location and type of the old one-line lex (XDocument.LexLineAlone).</summary>
        [Fact]
        public void LexText_UdcKeyword_RuleLocation()
        {
            var values = new[] { "dialect:VO" };
            const string lineText = "    DEFAULT b TO 2";
            int lineStart = OwnRules.IndexOf("    RETURN", System.StringComparison.Ordinal);
            var old = SeamFixtures.Old(OwnRules, values).LexText(lineText, lineStart, 17);
            var tree = SeamFixtures.New(OwnRules, "VO", values).LexText(lineText, lineStart, 17);
            foreach (var word in new[] { "DEFAULT", "TO" })
            {
                var o = (XSharpToken)old.First(t => t.Text == word);
                var n = (XSharpToken)tree.First(t => t.Text == word);
                Assert.Equal(XSharpLexer.UDC_KEYWORD, o.Type);
                Assert.Equal(XSharpLexer.UDC_KEYWORD, n.Type);
                Assert.NotNull(n.UDCLocation);
                Assert.Equal((o.UDCLocation.SourceName, o.UDCLocation.Line, o.UDCLocation.Column, o.UDCLocation.Text, o.UDCType),
                    (n.UDCLocation.SourceName, n.UDCLocation.Line, n.UDCLocation.Column, n.UDCLocation.Text, n.UDCType));
            }
            Assert.All(tree.Where(t => t.Type != XSharpLexer.UDC_KEYWORD), t => Assert.Null(((XSharpToken)t).UDCLocation));
        }
    }
}
