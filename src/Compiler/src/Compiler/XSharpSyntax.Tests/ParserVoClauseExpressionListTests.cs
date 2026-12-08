//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The two node-shape changes that close the last in-scope V lines:
    /// <list type="bullet">
    /// <item>C373: the VO clauses EXPORT LOCAL and DLLEXPORT "name" (XSharp.g4 103 vodummyclauses) behind the funcproc
    /// signature and its INIT/EXIT clause (g4 84) and behind the method's CLASS clause (g4 195), tokens of FunctionDeclarationSyntax and
    /// MethodDeclarationSyntax.</item>
    /// <item>R902: an expression statement holds a comma-separated list of expressions (g4 699 expressionStmt).</item>
    /// </list>
    /// Every form is parsed in the Core and VO dialects and in both modes.
    /// </summary>
    public class ParserVoClauseExpressionListTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        private static readonly XSharpParseOptions[] Dialects = { XSharpParseOptions.Default, TestParser.VO };

        private static string Diagnostics(XsSyntaxTree tree)
            => string.Join("; ", tree.GetParseDiagnostics().Select(d => $"{d.Code}@{d.Location.SourceSpan.Start}+{d.Location.SourceSpan.Length}"));

        /// <summary>The trees of <paramref name="src"/> in every dialect and mode; each round-trips and has no diagnostics.</summary>
        private static List<XsSyntaxTree> ParseAll(string src, XSharpParseOptions[]? dialects = null)
        {
            var trees = new List<XsSyntaxTree>();
            foreach (var options in dialects ?? Dialects)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Equal(src, tree.Root.ToFullString());
                    Assert.True(!tree.GetParseDiagnostics().Any(), options.Dialect + " " + mode + " '" + src + "': " + Diagnostics(tree));
                    trees.Add(tree);
                }
            }
            return trees;
        }

        /// <summary>The shape of the first member of <paramref name="src"/>, equal in every dialect and mode.</summary>
        private static string MemberShape(string src, XSharpParseOptions[]? dialects = null)
        {
            var shapes = ParseAll(src, dialects).Select(t => TreeDump.Shape(t.Root.Members[0])).ToList();
            Assert.All(shapes, s => Assert.Equal(shapes[0], s));
            return shapes[0];
        }

        [Fact]
        public void FunctionDummyClauses()
        {
            Assert.Equal("FunctionDeclaration[EXPORT LOCAL]", MemberShape("FUNCTION F() AS VOID EXPORT LOCAL\r\n    RETURN\r\n"));
            Assert.Equal("FunctionDeclaration[DLLEXPORT \"F\"]", MemberShape("FUNCTION F() AS VOID DLLEXPORT \"F\"\r\n    RETURN\r\n"));
            Assert.Equal("ProcedureDeclaration[DLLEXPORT \"P\"]", MemberShape("PROCEDURE P() DLLEXPORT \"P\"\r\n    RETURN\r\n"));
            // behind the VO INIT clause (g4 84: InitExit=(INIT1|INIT2|INIT3|EXIT)? vodummyclauses)
            Assert.Equal("ProcedureDeclaration[clause=INIT1 EXPORT LOCAL]", MemberShape("PROCEDURE P() _INIT1 EXPORT LOCAL\r\n    RETURN\r\n", new[] { TestParser.VO }));

            var f = Assert.IsType<FunctionDeclarationSyntax>(ParseAll("FUNCTION F() AS VOID EXPORT LOCAL\r\n    RETURN\r\n")[0].Root.Members[0]);
            Assert.Equal(XsSyntaxKind.EXPORT, f.ExportKeyword.Kind());
            Assert.Equal(XsSyntaxKind.LOCAL, f.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, f.DllExportKeyword.Kind());
            Assert.Equal(XsSyntaxKind.EOS, f.Eos.Kind());
            var d = Assert.IsType<FunctionDeclarationSyntax>(ParseAll("FUNCTION F() AS VOID DLLEXPORT \"F\"\r\n    RETURN\r\n")[0].Root.Members[0]);
            Assert.Equal(XsSyntaxKind.DLLEXPORT, d.DllExportKeyword.Kind());
            Assert.Equal("\"F\"", d.DllExportName.Text);
        }

        /// <summary>
        /// Both clauses on one line: the lexer reads the word behind LOCAL as a name (a positional keyword), so DLLEXPORT is no keyword
        /// there and the line is an error for ANTLR as well (OracleTests.VoDummyClausesAndExpressionLists_AgreeWithAntlr).
        /// </summary>
        [Fact]
        public void BothDummyClauses_AreAnErrorAsInAntlr()
        {
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse("PROCEDURE P() EXPORT LOCAL DLLEXPORT \"P\"\r\n    RETURN\r\n", options, mode);
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                    Assert.Equal(XsSyntaxKind.LOCAL, Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]).LocalKeyword.Kind());
                }
            }
        }

        [Fact]
        public void MethodDummyClauses()
        {
            // C373: METHOD GoBottom( ) CLASS DbServer EXPORT LOCAL
            var c373 = "CLASS DBServer\r\nMETHOD GoBottom( ) CLASS DbServer EXPORT LOCAL\r\nRETURN NIL\r\nEND CLASS\r\n";
            foreach (var tree in ParseAll(c373))
            {
                var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                var method = Assert.IsType<MethodDeclarationSyntax>(type.Members.Single());
                Assert.Equal("MethodDeclaration[CLASS DbServer EXPORT LOCAL]", TreeDump.Shape(method));
            }
            // a VO method outside its class, and the DLLEXPORT clause behind it
            Assert.Equal("MethodDeclaration[CLASS C DLLEXPORT \"M\"]", MemberShape("METHOD M() CLASS C DLLEXPORT \"M\"\r\n    RETURN NIL\r\n", new[] { TestParser.VO }));
            Assert.Equal("AccessDeclaration[EXPORT LOCAL]", TreeDump.Shape(Assert.IsType<TypeDeclarationSyntax>(
                ParseAll("CLASS C\r\nACCESS A AS INT EXPORT LOCAL\r\nRETURN 1\r\nEND CLASS\r\n")[0].Root.Members.Single()).Members.Single()));
        }

        [Fact]
        public void DummyClauses_Incomplete_AreDiagnosed()
        {
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    // EXPORT without LOCAL is no clause: the rest of the header line is skipped with a diagnostic
                    var export = Parse("FUNCTION F() AS VOID EXPORT\r\n    RETURN\r\n", options, mode);
                    Assert.NotEmpty(export.GetParseDiagnostics());
                    Assert.Equal(XsSyntaxKind.None, Assert.IsType<FunctionDeclarationSyntax>(export.Root.Members[0]).ExportKeyword.Kind());
                    // DLLEXPORT without its name: a missing string
                    var dll = Parse("FUNCTION F() AS VOID DLLEXPORT\r\n    RETURN\r\n", options, mode);
                    Assert.NotEmpty(dll.GetParseDiagnostics());
                    Assert.True(Assert.IsType<FunctionDeclarationSyntax>(dll.Root.Members[0]).DllExportName.IsMissing);
                }
            }
        }

        /// <summary>The body statement shapes of FUNCTION F() with <paramref name="lines"/>, equal in every dialect and mode.</summary>
        private static string[] BodyShapes(string lines)
        {
            var all = ParseAll("FUNCTION F() AS VOID\r\n" + lines + "    RETURN\r\n")
                .Select(t => Assert.IsType<FunctionDeclarationSyntax>(t.Root.Members.Single()).Body.Statements.Select(s => TreeDump.Shape(s)).ToArray())
                .ToList();
            Assert.All(all, s => Assert.Equal(all[0], s));
            return all[0];
        }

        [Fact]
        public void ExpressionStatement_CommaList()
        {
            Assert.Equal(new[] { "ExpressionStatement[Invocation[Name, Args(0)], Invocation[Name, Args(1)], Invocation[Name, Args(0)]]", "ReturnStatement" },
                BodyShapes("    a(), b(1), c()\r\n"));
            Assert.Equal(new[] { "ExpressionStatement[Assignment[Name, Literal], Assignment[Name, Literal]]", "ReturnStatement" }, BodyShapes("    x := 1, y := 2\r\n"));
            // one expression: a one-element list, the shape keeps the bare kind name
            Assert.Equal(new[] { "ExpressionStatement", "ReturnStatement" }, BodyShapes("    a()\r\n"));
            var statement = Assert.IsType<ExpressionStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(
                ParseAll("FUNCTION F() AS VOID\r\n    a(), b()\r\n")[0].Root.Members.Single()).Body.Statements.Single());
            Assert.Equal(2, statement.Expressions.Count);
            Assert.Equal(XsSyntaxKind.COMMA, statement.Expressions.GetSeparator(0).Kind());
        }

        [Fact]
        public void ExpressionStatement_CommaList_Incomplete_AndUdcLines()
        {
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    // a trailing comma: a missing expression with a diagnostic
                    var tree = Parse("FUNCTION F() AS VOID\r\n    a(),\r\n    RETURN\r\n", options, mode);
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                    var statement = Assert.IsType<ExpressionStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements[0]);
                    Assert.Equal(2, statement.Expressions.Count);
                    Assert.True(statement.Expressions[1].IsMissing);
                }
                // Ide mode: a command-shaped line with commas stays a UDC line (USE a, b), as before
                var ide = Parse("FUNCTION F() AS VOID\r\n    USE a, b\r\n", options, XsParseMode.Ide);
                Assert.IsType<UdcStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(ide.Root.Members.Single()).Body.Statements.Single());
            }
        }
    }
}
