//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The FoxPro main program (XSharp.g4 foxsource: file-wide PUBLIC lines, then a statement block, then the
    /// entities). In the FoxPro dialect the statements in front of the first entity are one FoxMainProgramSyntax member; in every
    /// other dialect they stay a skipped entity with XS9002, as the compiler rejects them there.
    /// </summary>
    public class ParserFoxMainProgramTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        private static string Lines(params string[] lines) => string.Concat(lines.Select(l => l + "\r\n"));

        private static XsSyntaxTree Parse(string source, XsParseMode mode, XSharpParseOptions? options = null)
        {
            var tree = XsSyntaxTree.ParseText(SourceText.From(source), options ?? ParserFoxClassTests.FoxOptions, mode);
            Assert.Equal(source, tree.Root.ToFullString());
            return tree;
        }

        private static readonly string Leading = Lines("LOCAL x", "x = 1", "? x", "FUNCTION F() AS VOID", "    RETURN");

        [Fact]
        public void MainProgram_LeadingStatements_OneNodeNoDiagnostics()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse(Leading, mode);
                var main = Assert.IsType<FoxMainProgramSyntax>(tree.Root.Members[0]);
                Assert.Equal(3, main.Body.Statements.Count);
                Assert.Equal("F", Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]).Identifier.Text);
                Assert.Equal(2, tree.Root.Members.Count);
                Assert.Empty(tree.GetParseDiagnostics());
            }
        }

        [Fact]
        public void MainProgram_SameTextInCore_StaysSkippedEntity()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse(Leading, mode, XSharpParseOptions.Default);
                Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[0]);
                Assert.Contains(tree.GetParseDiagnostics(), d => d.GetMessage().Contains("unexpected or unsupported entity 'LOCAL x'"));
                Assert.DoesNotContain(tree.Root.Members, m => m is FoxMainProgramSyntax);
            }
        }

        [Fact]
        public void MainProgram_FileWidePublicInFront_StaysFileWide()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse(Lines("PUBLIC gOne", "x = 1", "FUNCTION F() AS VOID", "    RETURN"), mode);
                Assert.Equal(new[] { XsSyntaxKind.FoxFileWideVariableDeclaration, XsSyntaxKind.FoxMainProgram, XsSyntaxKind.FunctionDeclaration },
                    tree.Root.Members.Select(m => m.Kind()));
                Assert.Single(((FoxMainProgramSyntax)tree.Root.Members[1]).Body.Statements);
                Assert.Empty(tree.GetParseDiagnostics());
            }
        }

        [Fact]
        public void MainProgram_OnlyStatements_WholeFile()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse(Lines("x = 1", "? x"), mode);
                var main = Assert.IsType<FoxMainProgramSyntax>(Assert.Single(tree.Root.Members));
                Assert.Equal(2, main.Body.Statements.Count);
                Assert.Empty(tree.GetParseDiagnostics());
            }
        }

        [Fact]
        public void MainProgram_PrivateBeforeFunction_C687Shape()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse(Lines("PRIVATE i1", "FUNCTION Test1( ) AS VOID", "\tRETURN"), mode);
                Assert.Single(Assert.IsType<FoxMainProgramSyntax>(tree.Root.Members[0]).Body.Statements);
                Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
                Assert.Empty(tree.GetParseDiagnostics());
            }
        }

        /// <summary>
        /// An attribute line in front of the first entity belongs to the entity, not to the main program; its diagnostic is the one the same
        /// line gets behind a function body (XS1073 for an attribute on a line of its own), as the main program is read as a body.
        /// </summary>
        [Fact]
        public void MainProgram_AttributeLineBeforeFirstEntity_BelongsToEntity()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse(Lines("x = 1", "[Obsolete]", "FUNCTION F() AS VOID", "    RETURN"), mode);
                var main = Assert.IsType<FoxMainProgramSyntax>(tree.Root.Members[0]);
                Assert.Single(main.Body.Statements);
                Assert.DoesNotContain("Obsolete", main.ToFullString(), StringComparison.Ordinal);
                Assert.Contains("Obsolete", tree.Root.Members[1].ToFullString(), StringComparison.Ordinal);
                var inBody = Parse(Lines("FUNCTION M() AS VOID", "x = 1", "[Obsolete]", "FUNCTION F() AS VOID", "    RETURN"), mode);
                Assert.Equal(inBody.GetParseDiagnostics().Select(d => d.Id + " " + d.GetMessage()),
                    tree.GetParseDiagnostics().Select(d => d.Id + " " + d.GetMessage()));
            }
        }

        [Fact]
        public void MainProgram_RegionAcrossFirstEntity_Lossless()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse(Lines("#region R", "x = 1", "FUNCTION F() AS VOID", "#endregion", "    RETURN"), mode);
                Assert.IsType<FoxMainProgramSyntax>(tree.Root.Members[0]);
                Assert.Empty(tree.GetParseDiagnostics());
            }
        }

        /// <summary>The main program counts nesting levels as a function body: beyond the budget one XS9002, the function behind it intact.</summary>
        [Fact]
        public void MainProgram_NestingBeyondBudget_OneDiagnostic()
        {
            var sb = new System.Text.StringBuilder("LOCAL x\r\n");
            for (int i = 0; i < 150; i++)
            {
                sb.Append("IF x\r\n");
            }
            sb.Append("? 1\r\n");
            for (int i = 0; i < 150; i++)
            {
                sb.Append("ENDIF\r\n");
            }
            sb.Append("FUNCTION g() AS INT\r\n    RETURN 1\r\n");
            var source = sb.ToString();
            // on an ordinary 1 MB stack, as the VS threads that parse
            Exception? failure = null;
            var thread = new System.Threading.Thread(() =>
            {
                try
                {
                    foreach (var mode in Modes)
                    {
                        var tree = Parse(source, mode);
                        Assert.Single(tree.GetParseDiagnostics(), d => d.Id == "XS9002" && d.GetMessage().Contains("nesting deeper than 100 levels"));
                        Assert.Equal("g", Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Last()).Identifier.Text);
                    }
                }
                catch (Exception e)
                {
                    failure = e;
                }
            }, 1024 * 1024);
            thread.Start();
            thread.Join();
            if (failure != null)
            {
                System.Runtime.ExceptionServices.ExceptionDispatchInfo.Capture(failure).Throw();
            }
        }

        /// <summary>A statement of the main program that a file-own #command matches is a UDC statement, as in a body.</summary>
        [Fact]
        public void MainProgram_UdcStatement_IsClaimed()
        {
            var tree = Parse(Lines("#command FOXCMD <x> => QOut(<x>)", "FOXCMD 1", "FUNCTION F() AS VOID", "    RETURN"), XsParseMode.Ide);
            var main = Assert.IsType<FoxMainProgramSyntax>(tree.Root.Members[0]);
            var udc = Assert.IsType<UdcStatementSyntax>(Assert.Single(main.Body.Statements));
            Assert.Empty(tree.GetParseDiagnostics().Where(d => udc.Span.Contains(d.Location.SourceSpan.Start)));
        }
    }
}
