//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>BEGIN NAMESPACE, file-wide NAMESPACE and USING (XSharp.g4 namespace_, using_): <c>ParseNamespace</c>, <c>ParseUsingDirective</c>.</summary>
    public class ParserNamespaceTests
    {
        private static XsSyntaxTree ParseClean(string src)
        {
            var tree = Parse(src);
            Assert.Empty(tree.GetParseDiagnostics());
            return tree;
        }

        [Fact]
        public void BeginNamespace_WithClass()
        {
            var tree = ParseClean("BEGIN NAMESPACE Fixture.Entities\r\nCLASS Person\r\nEND CLASS\r\nEND NAMESPACE\r\n");
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.NamespaceDeclaration, ns.Kind());
            Assert.Equal(XsSyntaxKind.BEGIN, ns.BeginKeyword.Kind());
            Assert.Equal(XsSyntaxKind.NAMESPACE, ns.NamespaceKeyword.Kind());
            Assert.Equal("Qualified(Id(Fixture).Id(Entities))", TreeDump.Shape(ns.Name));
            var cls = Assert.IsType<TypeDeclarationSyntax>(ns.Members.Single());
            Assert.Equal("Person", cls.Identifier.Text);
            Assert.False(cls.End!.EndKeyword.IsMissing);
            Assert.NotNull(ns.End);
            Assert.Equal(XsSyntaxKind.END, ns.End!.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.NAMESPACE, ns.End.TrailingToken.Kind());
        }

        [Fact]
        public void BeginNamespace_Nested()
        {
            var tree = ParseClean("BEGIN NAMESPACE A\r\nBEGIN NAMESPACE B.C\r\nFUNCTION F() AS VOID\r\nRETURN\r\nEND NAMESPACE\r\nCLASS X\r\nEND CLASS\r\nEND NAMESPACE\r\nFUNCTION G() AS VOID\r\n");
            Assert.Equal(2, tree.Root.Members.Count);
            var outer = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal("Id(A)", TreeDump.Shape(outer.Name));
            Assert.Equal(2, outer.Members.Count);
            var inner = Assert.IsType<NamespaceDeclarationSyntax>(outer.Members[0]);
            Assert.Equal("Qualified(Id(B).Id(C))", TreeDump.Shape(inner.Name));
            Assert.IsType<FunctionDeclarationSyntax>(inner.Members.Single());
            Assert.NotNull(inner.End);
            Assert.IsType<TypeDeclarationSyntax>(outer.Members[1]);
            Assert.NotNull(outer.End);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        [Fact]
        public void BeginNamespace_NoEnd_AtEof()
        {
            var src = "BEGIN NAMESPACE A\r\nCLASS X\r\nEND CLASS\r\nFUNCTION F() AS VOID\r\nRETURN\r\n";
            var tree = ParseClean(src);
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.NamespaceDeclaration, ns.Kind());
            Assert.Null(ns.End);
            Assert.Equal(2, ns.Members.Count);
            Assert.Equal(src, tree.Root.ToFullString());
        }

        [Fact]
        public void BeginNamespace_ClassWithoutEnd_EndsAtEndNamespace()
        {
            // a VO class without END CLASS inside a namespace ends at END NAMESPACE (missing END CLASS reported)
            var tree = Parse("BEGIN NAMESPACE A\r\nCLASS X\r\nEXPORT n AS INT\r\nEND NAMESPACE\r\n");
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single());
            var cls = Assert.IsType<TypeDeclarationSyntax>(ns.Members.Single());
            Assert.True(cls.End!.EndKeyword.IsMissing);
            Assert.NotNull(ns.End);
        }

        [Fact]
        public void EndNamespace_Stray_IsSkippedEntity()
        {
            var src = "FUNCTION F()\r\nRETURN 1\r\nEND NAMESPACE\r\nFUNCTION G()\r\n";
            var tree = Parse(src);
            Assert.Equal(3, tree.Root.Members.Count);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[1]);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[2]);
            Assert.Single(tree.GetParseDiagnostics());
        }

        [Fact]
        public void FileScopedNamespace_ToEof()
        {
            var tree = ParseClean("USING System\r\nNAMESPACE Fixture.Wide\r\nCLASS X\r\nEND CLASS\r\nFUNCTION F() AS VOID\r\nRETURN\r\n");
            Assert.Equal(2, tree.Root.Members.Count);
            Assert.IsType<UsingDirectiveSyntax>(tree.Root.Members[0]);
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal(XsSyntaxKind.FileScopedNamespaceDeclaration, ns.Kind());
            Assert.Equal(0, ns.BeginKeyword.RawKind);
            Assert.Equal("Qualified(Id(Fixture).Id(Wide))", TreeDump.Shape(ns.Name));
            Assert.Null(ns.End);
            Assert.Equal(2, ns.Members.Count);
            Assert.IsType<TypeDeclarationSyntax>(ns.Members[0]);
            Assert.IsType<FunctionDeclarationSyntax>(ns.Members[1]);
        }

        [Fact]
        public void Using_Forms()
        {
            var tree = ParseClean("USING System\r\nUSING STATIC System.Math\r\nUSING Foo := System.Collections.Generic\r\nGLOBAL USING System.Text\r\n#using System.IO\r\n");
            var usings = tree.Root.Members.Select(m => Assert.IsType<UsingDirectiveSyntax>(m)).ToList();
            Assert.Equal(5, usings.Count);
            Assert.All(usings, u => Assert.Equal(XsSyntaxKind.UsingDirective, u.Kind()));
            Assert.All(usings, u => Assert.Equal(XsSyntaxKind.USING, u.UsingKeyword.Kind()));
            Assert.All(usings, u => Assert.Equal(XsSyntaxKind.EOS, u.Eos.Kind()));
            Assert.All(usings, u => Assert.Equal(0, u.UnsafeKeyword.RawKind));

            Assert.Equal("Id(System)", TreeDump.Shape(usings[0].Name));
            Assert.Equal(0, usings[0].GlobalKeyword.RawKind);
            Assert.Equal(0, usings[0].StaticKeyword.RawKind);
            Assert.Null(usings[0].Alias);
            Assert.Equal(0, usings[0].AliasAssignToken.RawKind);

            Assert.Equal(XsSyntaxKind.STATIC, usings[1].StaticKeyword.Kind());
            Assert.Equal("Qualified(Id(System).Id(Math))", TreeDump.Shape(usings[1].Name));

            Assert.Equal("Id(Foo)", TreeDump.Shape(usings[2].Alias));
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, usings[2].AliasAssignToken.Kind());
            Assert.Equal("Qualified(Qualified(Id(System).Id(Collections)).Id(Generic))", TreeDump.Shape(usings[2].Name));

            Assert.Equal(XsSyntaxKind.GLOBAL, usings[3].GlobalKeyword.Kind());
            Assert.Equal("Qualified(Id(System).Id(Text))", TreeDump.Shape(usings[3].Name));

            Assert.Equal("#using", usings[4].UsingKeyword.Text);
            Assert.Equal("Qualified(Id(System).Id(IO))", TreeDump.Shape(usings[4].Name));
        }

        [Fact]
        public void Using_Unsafe()
        {
            var tree = ParseClean("USING STATIC UNSAFE System.Runtime\r\n");
            var u = Assert.IsType<UsingDirectiveSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.STATIC, u.StaticKeyword.Kind());
            Assert.Equal(XsSyntaxKind.UNSAFE, u.UnsafeKeyword.Kind());
        }

        [Fact]
        public void UsingVar_InBody_DoesNotEndFunction()
        {
            foreach (var line in new[] { "USING VAR x := Foo{}", "USING IMPLIED x := Foo{}", "USING LOCAL IMPLIED x := Foo{}" })
            {
                var tree = Parse("FUNCTION F()\n" + line + "\nRETURN\n");
                var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(2, function.Body.Statements.Count);
                Assert.IsType<ReturnStatementSyntax>(function.Body.Statements[1]);
            }
        }

        [Fact]
        public void Using_EndsVoClassBody()
        {
            var tree = Parse("CLASS X\r\nEXPORT n AS INT\r\nUSING System\r\n");
            Assert.Equal(2, tree.Root.Members.Count);
            Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.IsType<UsingDirectiveSyntax>(tree.Root.Members[1]);
        }

        [Fact]
        public void Using_TrailingGarbage_IsSkippedTokens()
        {
            var tree = Parse("USING System garbage\r\nFUNCTION F()\r\n");
            Assert.Equal(2, tree.Root.Members.Count);
            Assert.IsType<UsingDirectiveSyntax>(tree.Root.Members[0]);
            Assert.Single(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Recovery_TruncatedNamespaceAndUsing_Terminate()
        {
            string[] samples =
            {
                "BEGIN NAMESPACE", "BEGIN NAMESPACE A.B", "BEGIN NAMESPACE A.", "NAMESPACE", "NAMESPACE A", "USING", "USING x :=",
                "USING STATIC", "GLOBAL USING", "USING System.", "BEGIN NAMESPACE A\r\nCLASS", "BEGIN NAMESPACE A\r\nEND",
            };
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                foreach (var sample in samples)
                {
                    var tree = Parse(sample, mode: mode);
                    Assert.True(tree.Root.DescendantTokens().Select(t => t.SpanStart).IsMonotonic());
                    tree.GetParseDiagnostics();
                }
            }
        }
    }
}
