//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Valid code that the corpus does not contain: both parsers accept it, the bridged tree equals ANTLR's, the transformed trees and
    /// their diagnostics are the same, and every fact of a side object equals its context's.
    /// </summary>
    [Collection(nameof(CompilerLexerEnvironmentCollection))]
    public class AntlrParityTests
    {
        /// <summary>Checks <paramref name="source"/> in both parsers; returns the bridged tree.</summary>
        private static XSharpParserRuleContext AssertSameAsAntlr(string source, string dialect, params string[] options)
        {
            var where = dialect + ": " + source;
            var fe = FrontEnd.Run(source, "parity.prg", LexParity.OptionsFor(dialect, options, noStdDef: false));
            Assert.False(fe.AntlrError, "ANTLR rejects " + where);
            Assert.False(fe.NewError, "the new parser rejects " + where + "\n" + string.Join("\n", fe.NewTree!.GetParseDiagnostics()));
            var bridged = CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out var reason, out _);
            Assert.True(bridged != null, where + ": " + reason);
            Assert.True(CompilerBridge.Verify(fe.AntlrTree!, bridged!) is not { } difference, where + ": " + CompilerBridge.Verify(fe.AntlrTree!, bridged!));
            foreach (var xsnode in XsFactsCheck.SideObjects(bridged!))
            {
                Assert.True(XsFactsCheck.Compare(xsnode) is not { } fact, where + ": " + xsnode.Context.GetType().Name + ": " + XsFactsCheck.Compare(xsnode));
            }
            Assert.Equal(Transformed(source, dialect, "antlr", options), Transformed(source, dialect, "xs", options));
            return bridged!;
        }

        /// <summary>The transformed tree (normalized text) and its diagnostics.</summary>
        private static string Transformed(string source, string dialect, string parserMode, string[] options)
        {
            var values = options.Concat(new[] { "parser:" + parserMode, "lexer:" + (parserMode == "antlr" ? "antlr" : "native") });
            if (dialect != "Core")
            {
                values = values.Concat(new[] { "r:XSharp.Core.dll", "r:XSharp.RT.dll" });
            }
            var tree = SyntaxFactory.ParseSyntaxTree(source, LexParity.OptionsFor(dialect, values.ToList(), noStdDef: true), "parity.prg");
            return tree.GetRoot().NormalizeWhitespace().ToFullString() + "\n" + string.Join("\n", tree.GetDiagnostics().Select(d => d.ToString()));
        }

        // ---------------------------------------------------------------- TYPE(x)

        /// <summary>INT(x) in FoxPro, run: the call of the runtime's Int(), not a cast, which loses the upper digits.</summary>
        [Theory]
        [InlineData("/parser:xs")]
        [InlineData("/parser:antlr")]
        public void FoxTypeKeywordCall_LargeNumber_KeepsItsValue(string parser)
        {
            var errors = TestCompiler.Compile("FUNCTION F() AS STRING\r\nLOCAL x := 12345678901.5 AS USUAL\r\nLOCAL y := INT(x) AS USUAL\r\nRETURN y:ToString()\r\n", "FoxPro", out var assembly, parser);
            Assert.Empty(errors);
            Assert.Equal("12345678901", TestCompiler.Run(assembly!, "F"));
        }

        /// <summary>
        /// XSharp.g4 1220 identifier: a type keyword is a name in the dialects without AllowTypeAsNumber, so TYPE(x) is a call there
        /// (#nameExpression comes before #voConversionExpression in the primary rule). TYPE(_CAST, x) and __CASTCLASS(TYPE, x) stay casts:
        /// _CAST and __CASTCLASS are no names.
        /// </summary>
        [Theory]
        [InlineData("x := INT(x)")]
        [InlineData("x := INT(NULL)")]
        [InlineData("x := INT(\"3\")")]
        [InlineData("x := INT(12345678901.5) + 1")]
        [InlineData("x := INT(x + 1):ToString()")]
        [InlineData("x := INT(INT(x))")]
        [InlineData("INT(x)")]
        [InlineData("x := LONG(x) + LONGINT(x) + SHORT(x) + SHORTINT(x)")]
        [InlineData("x := WORD(x) + DWORD(x) + BYTE(x) + INT64(x) + UINT64(x)")]
        [InlineData("x := STRING(x) + LOGIC(x) + OBJECT(x) + REAL4(x) + REAL8(x)")]
        [InlineData("x := FLOAT(x) + SYMBOL(x) + PSZ(x) + USUAL(x) + CODEBLOCK(x)")]
        [InlineData("x := ARRAY(x) + DATE(x) + DATETIME(x)")]
        [InlineData("x := INT(_CAST, x) + DATE(_CAST, x) + FLOAT(_CAST, INT(x))")]
        [InlineData("x := __CASTCLASS(INT, x) + __CASTCLASS(USUAL, INT(x))")]
        [InlineData("x := PTR(_CAST, x)")]
        [InlineData("x := PTR(x)")]
        [InlineData("x := PTR(INT, x)")]
        [InlineData("x := PTR(System.Int32, x)")]
        [InlineData("x := (INT) x + (INT) INT(x)")]
        [InlineData("IF INT(x) > 1\r\nENDIF")]
        public void TypeKeywordWithArguments_SameAsAntlr(string statement)
        {
            foreach (var dialect in new[] { "VO", "Vulcan", "FoxPro", "XPP", "Harbour" })
            {
                AssertSameAsAntlr("FUNCTION F(x)\r\n" + statement + "\r\nRETURN x\r\n", dialect);
            }
        }

        /// <summary>More calls of a type keyword in the dialects where it is a name.</summary>
        [Theory]
        [InlineData("x := INT()")]
        [InlineData("x := INT(x, 1)")]
        [InlineData("x := INT(,1)")]
        [InlineData("x := INT(REF x)")]
        [InlineData("x := PTR(x, 1, 2)")]
        [InlineData("x := CHAR(x) + DECIMAL(x) + DYNAMIC(x) + BINARY(x) + CURRENCY(x)")]
        [InlineData("x := PTR(global::System.Int32, x)")]
        [InlineData("x := PTR(REF x, x)")]
        [InlineData("x := INT")]
        public void TypeKeywordAsFunction_SameAsAntlr(string statement)
        {
            foreach (var dialect in new[] { "FoxPro", "XPP", "Harbour" })
            {
                AssertSameAsAntlr("FUNCTION F(x)\r\n" + statement + "\r\nRETURN x\r\n", dialect);
            }
        }

        [Theory]
        [InlineData("Core", true)]
        [InlineData("VO", true)]
        [InlineData("Vulcan", true)]
        [InlineData("FoxPro", false)]
        [InlineData("XPP", false)]
        [InlineData("Harbour", false)]
        public void TypeKeywordWithArgument_ConversionOnlyWhereTypeIsNoName(string dialect, bool conversion)
        {
            var bridged = AssertSameAsAntlr("FUNCTION F() AS VOID\r\nLOCAL x := 1 AS INT\r\nx := INT(x)\r\nRETURN\r\n", dialect);
            Assert.Equal(conversion ? 1 : 0, Count<XSharpParser.VoConversionExpressionContext>(bridged));
            Assert.Equal(conversion ? 0 : 1, Count<XSharpParser.MethodCallContext>(bridged));
        }

        /// <summary>A function of the source with the name of a type, called by it.</summary>
        [Theory]
        [InlineData("LONG")]
        [InlineData("WORD")]
        [InlineData("INT")]
        [InlineData("STRING")]
        [InlineData("USUAL")]
        public void OwnFunctionWithTypeName_IsCalled(string name)
        {
            foreach (var dialect in new[] { "FoxPro", "XPP", "Harbour" })
            {
                var bridged = AssertSameAsAntlr($"FUNCTION {name}(a)\r\nRETURN a\r\nFUNCTION F(x)\r\nRETURN {name}(x)\r\n", dialect);
                Assert.Equal(1, Count<XSharpParser.MethodCallContext>(bridged));
                Assert.Equal(0, Count<XSharpParser.VoConversionExpressionContext>(bridged));
            }
        }

        private static int Count<T>(LanguageService.SyntaxTree.Tree.IParseTree tree)
        {
            int count = tree is T ? 1 : 0;
            for (int i = 0; i < tree.ChildCount; i++)
            {
                count += Count<T>(tree.GetChild(i));
            }
            return count;
        }
    }
}
