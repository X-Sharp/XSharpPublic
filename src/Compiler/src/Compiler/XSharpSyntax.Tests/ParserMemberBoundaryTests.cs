//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Where the body of a member ends at a class-variable line (IsAtMemberBoundary inside a body).
    /// Inside a type member's body (method, constructor, accessor, operator, destructor) a line that cannot be a statement
    /// ends the body: EXPORT/PROTECT/HIDDEN/INSTANCE, CONST, INTERNAL, STATIC with another modifier, PRIVATE/PUBLIC with an
    /// AS or IS clause, and every PRIVATE/PUBLIC name line when the memvar option is off. Inside a
    /// top-level FUNCTION/PROCEDURE or a VO METHOD ... CLASS outside a type only EXPORT/PROTECT/HIDDEN/INSTANCE lines do
    /// (XsParser: no type parent there, IsGlobalType).
    /// </summary>
    public class ParserMemberBoundaryTests
    {
        private static TypeDeclarationSyntax ParseClass(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options);
            Assert.Empty(tree.GetParseDiagnostics());
            return Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
        }

        /// <summary>Each class-variable line behind a method is a field of the class; the method body keeps its one statement.</summary>
        [Theory]
        [InlineData("PRIVATE STATIC x AS INT")]
        [InlineData("STATIC PRIVATE x AS INT")]
        [InlineData("STATIC PUBLIC x AS INT")]
        [InlineData("INTERNAL x := 0 AS LONG")]
        [InlineData("INTERNAL CONST c := \"a\" AS STRING")]
        [InlineData("PRIVATE CONST c := 1 AS INT64")]
        [InlineData("PUBLIC CONST c := 1 AS INT")]
        [InlineData("CONST c := \"x\" AS STRING")]
        [InlineData("PRIVATE _t := BYTE[]{1} AS BYTE[]")]
        [InlineData("PRIVATE x := 1 AS INT")]
        [InlineData("STATIC PRIVATE INITONLY a, b AS LONG")]
        [InlineData("private _DataSource := NULL as Object")]
        [InlineData("PRIVATE INITONLY x AS INT")]
        [InlineData("PUBLIC VOLATILE x AS INT")]
        [InlineData("INITONLY x AS INT")]
        [InlineData("PRIVATE NEW x AS INT")]
        [InlineData("PRIVATE s IS MyStruct")]
        [InlineData("PRIVATE a[2] IS MyStruct")]
        [InlineData("PRIVATE a := 1, b IS Foo")]       // an IS clause on the second declarator counts
        public void TypeMemberBody_EndsAtFieldLines(string fieldLine)
        {
            // with memvars too: a type clause or a second modifier is no memvar statement
            foreach (var options in new[] { XSharpParseOptions.Default, TestParser.VO, TestParser.VOMemvars })
            {
                var cls = ParseClass("CLASS C\r\nMETHOD M()\r\nRETURN\r\n" + fieldLine + "\r\nEND CLASS\r\n", options);
                Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration }, cls.Members.Select(m => m.Kind()));
                Assert.Single(Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]).Body.Statements);
                Assert.Equal(fieldLine + "\r\n", cls.Members[1].ToString());
            }
        }

        /// <summary>The same lines end a constructor, an accessor, an operator and a destructor body.</summary>
        [Fact]
        public void TypeMemberBody_OtherMembers_EndAtFieldLines()
        {
            var cls = ParseClass(
                "CLASS C\r\n" +
                "CONSTRUCTOR()\r\n" +
                "RETURN\r\n" +
                "PRIVATE STATIC a AS INT\r\n" +
                "PROPERTY P AS INT\r\n" +
                "GET\r\n" +
                "RETURN 1\r\n" +
                "INTERNAL CONST b := 1 AS INT\r\n" +
                "OPERATOR +(x AS C, y AS C) AS C\r\n" +
                "RETURN x\r\n" +
                "PUBLIC c := 1 AS INT\r\n" +
                "DESTRUCTOR()\r\n" +
                "RETURN\r\n" +
                "STATIC PUBLIC d AS INT\r\n" +
                "EVENT E AS EventHandler\r\n" +
                "ADD\r\n" +
                "_e += value\r\n" +
                "PRIVATE INITONLY e AS INT\r\n" +
                "END CLASS\r\n");
            Assert.Equal(new[]
            {
                XsSyntaxKind.ConstructorDeclaration, XsSyntaxKind.FieldDeclaration,
                XsSyntaxKind.PropertyDeclaration, XsSyntaxKind.FieldDeclaration,
                XsSyntaxKind.OperatorDeclaration, XsSyntaxKind.FieldDeclaration,
                XsSyntaxKind.DestructorDeclaration, XsSyntaxKind.FieldDeclaration,
                XsSyntaxKind.EventDeclaration, XsSyntaxKind.FieldDeclaration,
            }, cls.Members.Select(m => m.Kind()));
        }

        private const string MemvarLinesInMethod =
            "CLASS C\r\n" +
            "METHOD M()\r\n" +
            "STATIC z := 1\r\n" +
            "PRIVATE x := 1\r\n" +
            "PUBLIC y\r\n" +
            "PRIVATE a[2], b := (1 AS INT)\r\n" +
            "PRIVATE lOk := oObj IS Foo\r\n" +
            "PUBLIC c[2], d := o IS Bar\r\n" +
            "END CLASS\r\n";

        /// <summary>
        /// With memvars, memvar statements (PRIVATE/PUBLIC without a type clause) and a static local (STATIC name)
        /// stay statements of the method.
        /// </summary>
        [Fact]
        public void TypeMemberBody_KeepsStatements_WithMemvars()
        {
            var tree = Parse(MemvarLinesInMethod, TestParser.VOMemvars);
            Assert.Empty(tree.Root.DescendantNodes().OfType<SkippedEntitySyntax>());     // (1 AS INT) is no expression: diagnostics there only
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            var method = Assert.IsType<MethodDeclarationSyntax>(cls.Members.Single());
            Assert.Equal(6, method.Body.Statements.Count);
            Assert.IsType<LocalDeclarationStatementSyntax>(method.Body.Statements[0]);
            Assert.All(method.Body.Statements.Skip(1), s => Assert.IsType<MemvarDeclarationStatementSyntax>(s));
        }

        /// <summary>
        /// Without memvars a PRIVATE/PUBLIC name line in a type member's
        /// body is a class variable that ends the body, as for ANTLR (classvars) and XsParser (a Field); a static local stays a
        /// statement.
        /// </summary>
        [Fact]
        public void TypeMemberBody_EndsAtMemvarLines_WithoutMemvars()
        {
            foreach (var options in new[] { XSharpParseOptions.Default, TestParser.VO })
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = Parse(MemvarLinesInMethod, options, mode);
                    Assert.Empty(tree.Root.DescendantNodes().OfType<SkippedEntitySyntax>());     // (1 AS INT) is no expression: diagnostics there only
                    var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                    Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration }.Concat(Enumerable.Repeat(XsSyntaxKind.FieldDeclaration, 5)), cls.Members.Select(m => m.Kind()));
                    Assert.IsType<LocalDeclarationStatementSyntax>(Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]).Body.Statements.Single());
                    Assert.Equal(new[] { "x", "y", "a", "b", "lOk", "c", "d" },
                        cls.Members.OfType<FieldDeclarationSyntax>().SelectMany(f => f.Declarators).Select(d => d.Identifier.Text));
                }
            }
        }

        /// <summary>
        /// STATIC x AS INT (the modifier set is exactly {STATIC}) stays a statement, a static local, in a type
        /// method body, with and without memvars and in both modes: it does not end the body.
        /// </summary>
        [Fact]
        public void TypeMemberBody_StaticWithAs_StaysStatement()
        {
            foreach (var options in new[] { XSharpParseOptions.Default, TestParser.VO, TestParser.VOMemvars })
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = Parse("CLASS C\r\nMETHOD M()\r\nSTATIC x AS INT\r\nRETURN\r\nEND CLASS\r\n", options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                    var method = Assert.IsType<MethodDeclarationSyntax>(Assert.Single(cls.Members));
                    Assert.Equal(new[] { XsSyntaxKind.LocalDeclarationStatement, XsSyntaxKind.ReturnStatement }, method.Body.Statements.Select(s => s.Kind()));
                }
            }
        }

        /// <summary>R873 and R864: PRIVATE/PUBLIC name AS type inside a top-level function are statements (memvars), not the end of the body.</summary>
        [Theory]
        [InlineData("private oTest as TestClass")]
        [InlineData("public MyPublic as string")]
        [InlineData("PRIVATE STATIC x AS INT")]
        [InlineData("INTERNAL CONST c := 1 AS INT")]
        [InlineData("CONST c := 1 AS INT")]
        [InlineData("PRIVATE INITONLY x AS INT")]
        public void FunctionBody_KeepsMemvarsWithAs(string line)
        {
            foreach (var options in new[] { XSharpParseOptions.Default, TestParser.VO })
            {
                var tree = Parse("FUNCTION Start() AS VOID\r\n" + line + "\r\notest := TestClass{}\r\nRETURN\r\n", options);
                var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(3, function.Body.Statements.Count);
                Assert.Empty(tree.Root.DescendantNodes().OfType<SkippedEntitySyntax>());
            }
        }

        /// <summary>EXPORT, PROTECT, HIDDEN and INSTANCE lines end a function body too (they cannot be a statement anywhere).</summary>
        [Fact]
        public void FunctionBody_EndsAtFieldOnlyModifiers()
        {
            var tree = Parse("FUNCTION F() AS VOID\r\nRETURN\r\nEXPORT x AS INT\r\n", TestParser.VO);
            Assert.Equal(2, tree.Root.Members.Count);
            Assert.Single(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]).Body.Statements);
        }

        /// <summary>A VO METHOD ... CLASS outside a type has no type parent in XsParser either: PRIVATE name AS type is a statement of it.</summary>
        [Fact]
        public void VoMethodOutsideType_KeepsMemvarsWithAs()
        {
            var tree = Parse("METHOD M() AS VOID CLASS C\r\nPRIVATE STATIC x AS INT\r\nprivate o as Object\r\nRETURN\r\n", TestParser.VO);
            var method = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(3, method.Body.Statements.Count);
        }

        /// <summary>Win32.prg: an EXTERN method (no body) followed by PUBLIC CONST field lines; each line is a field.</summary>
        [Fact]
        public void ExternMethod_EndsAtConstFields()
        {
            var cls = ParseClass(
                "INTERNAL STATIC CLASS Win32\r\n" +
                "    [DllImport(\"kernel32.dll\")];\r\n" +
                "    EXTERN STATIC METHOD OutputDebugString(s AS STRING) AS VOID\r\n" +
                "    PUBLIC CONST x := 1 AS INT\r\n" +
                "    PUBLIC CONST y := 2 AS INT\r\n" +
                "END CLASS\r\n");
            Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration, XsSyntaxKind.FieldDeclaration },
                cls.Members.Select(m => m.Kind()));
            Assert.Empty(Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]).Body.Statements);
        }
    }
}
