//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The compiler's parse of a macro of the full macro compiler (Kind Script, MacroScript) with the options of the macro compiler
    /// (XSharpMacroCompiler): with the parser mode xs the new parser and the bridge build the contexts, with antlr ANTLR does.
    /// </summary>
    public class MacroParserModeTests
    {
        /// <summary>The parse options of the full macro compiler (XSharpMacroCompiler constructor) with the given parser mode.</summary>
        internal static XSharpParseOptions MacroCompilerOptions(XSharpDialect dialect, string parserMode, bool macroScript = true)
        {
            var vo = dialect == XSharpDialect.VO;
            var x = new XSharpSpecificCompilationOptions
            {
                Dialect = vo ? XSharpDialect.VO : XSharpDialect.Vulcan,
                LateBinding = true,
                NoStdDef = true,
                UndeclaredMemVars = vo,
                RuntimeAssemblies = RuntimeAssemblies.XSharpCore | RuntimeAssemblies.XSharpRT,
                ParserMode = parserMode,
                LexerMode = parserMode == "antlr" ? "antlr" : "native",
            };
            return (XSharpParseOptions)XSharpParseOptions.Default.WithKind(SourceCodeKind.Script).WithMacroScript(macroScript)
                .WithXSharpSpecificOptions(x);
        }

        private static SyntaxTree Parse(string macro, XSharpDialect dialect, string parserMode, bool macroScript = true)
            => SyntaxFactory.ParseSyntaxTree(macro, MacroCompilerOptions(dialect, parserMode, macroScript));

        /// <summary>The transformed tree of the macro (normalized text) and the sorted diagnostic codes.</summary>
        internal static string Transformed(string macro, XSharpDialect dialect, string parserMode)
        {
            var tree = Parse(macro, dialect, parserMode);
            var codes = tree.GetDiagnostics().Select(d => d.Id).OrderBy(c => c, System.StringComparer.Ordinal);
            return tree.GetRoot().NormalizeWhitespace().ToFullString() + "\n" + string.Join(",", codes);
        }

        internal static bool HasErrors(string macro, XSharpDialect dialect, string parserMode)
            => Parse(macro, dialect, parserMode).GetDiagnostics().Any(d => d.Severity == DiagnosticSeverity.Error);

        private static bool HasErrors(string macro, string parserMode) => HasErrors(macro, XSharpDialect.VO, parserMode);

        /// <summary>Do the transformed nodes come from bridged contexts (contexts with a link to the new tree)?</summary>
        private static bool FromBridge(SyntaxTree tree)
            => tree.GetRoot().DescendantNodesAndSelf().Any(n => n.XNode.ContextOf() is { XsOrigin: not null });

        [Theory]
        [InlineData("1 + 2")]
        [InlineData("{|a, b| a + b}")]
        [InlineData("{ x => x * 2 }")]
        [InlineData("{|| 1} + 2")]
        [InlineData("a := 1, b := 2, a + b")]
        [InlineData("CUSTOMER->NAME")]
        [InlineData("&cVar")]
        [InlineData("M->x := 1")]
        [InlineData("'abc' + [def]")]
        [InlineData("1 // note")]
        public void ValidMacro_SameTransformedTree(string macro)
        {
            Assert.Equal(Transformed(macro, XSharpDialect.VO, "antlr"), Transformed(macro, XSharpDialect.VO, "xs"));
            Assert.Equal(Transformed(macro, XSharpDialect.Vulcan, "antlr"), Transformed(macro, XSharpDialect.Vulcan, "xs"));
        }

        /// <summary>A codeblock whose body is a statement block over several lines: the macro lexer has no statement keywords, so
        /// both parsers report an error (each its own syntax error).</summary>
        [Theory]
        [InlineData("{||\r\nLOCAL x := 1 AS INT\r\nRETURN x\r\n}")]
        [InlineData("{|a| \r\n ? a\r\n RETURN a + 1\r\n}")]
        [InlineData("{|a| \r\n QOut(a)\r\n RETURN a + 1\r\n}")]
        public void MultiLineCodeblock_ErrorWithBothParsers(string macro)
        {
            foreach (var dialect in new[] { XSharpDialect.VO, XSharpDialect.Vulcan })
            {
                Assert.True(HasErrors(macro, dialect, "antlr"));
                Assert.True(HasErrors(macro, dialect, "xs"));
            }
        }

        [Theory]
        [InlineData("")]
        [InlineData("  ")]
        [InlineData("1 +")]
        [InlineData("\r\nLOCAL x := 1\r\nRETURN x")]
        public void InvalidMacro_ErrorWithBothParsers(string macro)
        {
            Assert.True(HasErrors(macro, "antlr"));
            Assert.True(HasErrors(macro, "xs"));
        }

        /// <summary>
        /// The FoxPro CAST in a macro: the full macro compiler compiles the macros of a FoxPro program as Vulcan, where CAST is no
        /// keyword, so only the call Cast(a, b) compiles, with both parsers.
        /// </summary>
        [Fact]
        public void FoxCast_InMacro_SameWithBothParsers()
        {
            foreach (var dialect in new[] { XSharpDialect.VO, XSharpDialect.Vulcan })
            {
                foreach (var macro in new[] { "CAST(x AS C(10))", "CAST(x AS (cType))", "{|x| CAST(x AS I NOT NULL)}" })
                {
                    Assert.True(HasErrors(macro, dialect, "antlr"), macro);
                    Assert.True(HasErrors(macro, dialect, "xs"), macro);
                }
                foreach (var macro in new[] { "Cast(1, 2)", "Cast(1)", "{|cast| cast}" })
                {
                    Assert.False(HasErrors(macro, dialect, "xs"), macro);
                    Assert.Equal(Transformed(macro, dialect, "antlr"), Transformed(macro, dialect, "xs"));
                }
            }
        }

        [Fact]
        public void NewParserPath_IsTaken()
        {
            Assert.True(FromBridge(Parse("1 + 2", XSharpDialect.VO, "xs")));
            Assert.False(FromBridge(Parse("1 + 2", XSharpDialect.VO, "antlr")));
        }

        [Fact]
        public void Script_StaysOnAntlr()
        {
            // a script (the script rule) is not bridged: the new parser has no script entry
            Assert.False(FromBridge(Parse("? 1 + 2", XSharpDialect.VO, "xs", macroScript: false)));
        }
    }
}
