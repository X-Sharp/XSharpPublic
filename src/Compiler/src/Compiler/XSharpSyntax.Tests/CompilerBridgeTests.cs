//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The compiler's entry into the new parser: the green-tree bridge against ANTLR's tree for the
    /// same preprocessed tokens, the per-file fallback and the mode switch. Gate 2 (Bench --bridge-trees --gate) covers the corpora;
    /// these tests cover what the corpora no longer reach (a unit the bridge gives up on).
    /// </summary>
    public class CompilerBridgeTests
    {
        private static FrontEnd Run(string source)
        {
            var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor("VO", null, noStdDef: false));
            return fe;
        }

        private static XSharpParserRuleContext? TryParse(FrontEnd fe, out string? reason)
            => CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out reason);

        [Fact]
        public void MergedTokens_BridgedTreeEqualsAntlr()
        {
            // '>' '>' merged into RSHIFT (generic close and shift), ']' '[' merged into one RBRKT (VO dimensions)
            var fe = Run("CLASS C\r\nEXPORT x AS List<List<INT>>\r\nEXPORT y := a[1][2] AS USUAL\r\nEND CLASS\r\nFUNCTION F() AS INT\r\nRETURN 1 >> 2\r\n");
            Assert.False(fe.AntlrError);
            Assert.False(fe.NewError);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        [Fact]
        public void NoFinalLineBreak_Bridged()
        {
            // the missing EOS at the end of the file leaves an error mark that reports nothing: no fallback
            var fe = Run("FUNCTION F() AS INT\r\nRETURN 1");
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        [Fact]
        public void SyntaxError_FallsBack()
        {
            var fe = Run("FUNCTION F() AS INT\r\nRETURN (1\r\n");
            Assert.Null(TryParse(fe, out var reason));
            Assert.Equal("the new parser reports a syntax error", reason);
        }

        [Fact]
        public void NotBridgedUnit_FallsBack_NextUnitIdentical()
        {
            // the bridge has no builder for attributes on a later type parameter: the class becomes a marker, and the cursor
            // moves over its tokens (two of them merged) to the function, which is identical again
            var source = "CLASS C<T, [Obsolete] U>\r\nEXPORT x AS List<List<INT>>\r\nEXPORT y := a[1][2] AS USUAL\r\nEND CLASS\r\nFUNCTION F() AS INT\r\nRETURN 1 >> 2\r\n";
            var fe = Run(source);
            Assert.False(fe.AntlrError);
            Assert.False(fe.NewError);
            Assert.Null(TryParse(fe, out var reason));
            Assert.StartsWith("not bridged: typeparameters", reason);

            var bridge = new ContextBridge(StreamTokens.From(fe.Tokens, out _)!, fe.Options);
            var bridged = (XSharpParser.SourceContext)bridge.BuildSource(fe.GreenRoot);
            Assert.Single(bridge.NotBridged);
            var antlr = (XSharpParser.SourceContext)fe.AntlrTree!;
            Assert.Equal(2, bridged._Entities.Count);
            Assert.IsAssignableFrom<INotBridgedUnit>(bridged._Entities[0]);
            Assert.Null(TreeCompare.CompareUnit(antlr._Entities[1], bridged._Entities[1]));
            Assert.Same(antlr.Stop, bridged.Stop);
        }

        [Theory]
        [InlineData("xs", "Xs")]
        [InlineData("XS-Verify", "XsVerify")]
        [InlineData("antlr", "Antlr")]
        [InlineData("other", "Antlr")]
        [InlineData("", "Antlr")]
        public void ModeFor_Option(string value, string expected)
        {
            var options = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { ParserMode = value });
            Assert.Equal(expected, CompilerBridge.ModeFor(options).ToString());
        }

        [Theory]
        [InlineData("", null, "xs")]
        [InlineData("", "antlr", "antlr")]
        [InlineData("", "XS-Verify", "xs-verify")]
        [InlineData("antlr", "xs", "antlr")]
        [InlineData("xs", "antlr", "xs")]
        [InlineData("other", "antlr", "antlr")]
        [InlineData("other", "other", "xs")]
        public void Resolve_OptionThenEnvironmentThenXs(string option, string? environment, string expected)
        {
            Assert.Equal(expected, CompilerBridge.Resolve(option, n => n == "XSHARP_PARSER" ? environment : null));
        }
    }
}
