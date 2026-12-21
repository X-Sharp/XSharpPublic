//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Macro scripts (XSharp.g4 macroScript: ( CbExpr=codeblock | Code=codeblockCode ) EOS EOF), the input of the full macro
    /// compiler: the compilation unit of a macro holds one MacroScriptSyntax.
    /// </summary>
    public class ParserMacroScriptTests
    {
        internal static XSharpParseOptions MacroOptions(XSharpDialect dialect = XSharpDialect.VO)
            => (XSharpParseOptions)XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = dialect, NoStdDef = true })
                .WithKind(SourceCodeKind.Script).WithMacroScript(true);

        private static XsSyntaxTree Parse(string text)
        {
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), MacroOptions(), XsParseMode.Compiler);
            Assert.Equal(text, tree.Root.ToFullString());
            return tree;
        }

        private static MacroScriptSyntax Macro(string text, bool errors = false)
        {
            var tree = Parse(text);
            var diagnostics = string.Join("; ", tree.GetParseDiagnostics().Select(d => d.Code + "@" + d.Location.SourceSpan.Start));
            Assert.True(errors == (diagnostics.Length > 0), "'" + text + "': " + diagnostics);
            return Assert.IsType<MacroScriptSyntax>(tree.Root.Members.Single());
        }

        [Fact]
        public void Codeblock_IsCodeblock()
        {
            var macro = Macro("{|a, b| a + b}");
            Assert.Equal(XsSyntaxKind.MacroScript, macro.Kind());
            Assert.IsType<CodeblockExpressionSyntax>(macro.Codeblock);
            Assert.Empty(macro.Expressions);
        }

        [Fact]
        public void Lambda_IsCodeblock()
        {
            Assert.IsType<LambdaExpressionSyntax>(Macro("{ x => x * 2 }").Codeblock);
        }

        [Fact]
        public void Expression_IsBody()
        {
            var macro = Macro("1 + 2");
            Assert.Null(macro.Codeblock);
            Assert.IsType<BinaryExpressionSyntax>(macro.Expressions.Single());
        }

        [Fact]
        public void ExpressionList_IsBody()
        {
            var macro = Macro("a := 1, b := 2, a + b");
            Assert.Null(macro.Codeblock);
            Assert.Equal(3, macro.Expressions.Count);
        }

        [Fact]
        public void CodeblockFollowedByOperator_IsExpressionBody()
        {
            // the codeblock alternative only when the codeblock is the whole macro, as in ANTLR's macroScript
            var macro = Macro("{|| 1} + 2");
            Assert.Null(macro.Codeblock);
            Assert.IsType<BinaryExpressionSyntax>(macro.Expressions.Single());
        }

        [Theory]
        [InlineData("")]
        [InlineData("  ")]
        public void Empty_IsError(string text)
        {
            // ANTLR's macroScript needs an EOS, which an input without tokens does not have
            var macro = Macro(text, errors: true);
            Assert.Null(macro.Codeblock);
        }

        [Theory]
        [InlineData("\r\nLOCAL x := 1\r\nRETURN x")]
        [InlineData(";LOCAL x := 1;RETURN x")]
        public void StatementBody_IsError(string text)
        {
            // a leading line break or ';' is no EOS token in a macro, so codeblockCode's 'eos statementBlock' never matches (ANTLR
            // reports an error at LOCAL as well)
            Macro(text, errors: true);
        }

        [Fact]
        public void TrailingComment_IsNoError()
        {
            Assert.IsType<LiteralExpressionSyntax>(Macro("1 // note").Expressions.Single());
        }

        [Fact]
        public void SyntaxError_IsReported()
        {
            Macro("1 +", errors: true);
        }
    }
}
