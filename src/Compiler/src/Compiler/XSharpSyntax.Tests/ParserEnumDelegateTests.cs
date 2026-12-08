//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>ENUM with its members and DELEGATE (XSharp.g4 enum_, enummember, delegate_): <c>ParseEnum</c>, <c>ParseDelegate</c>.</summary>
    public class ParserEnumDelegateTests
    {
        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options);
            Assert.Empty(tree.GetParseDiagnostics());
            return tree;
        }

        private static bool HasEnd(EnumDeclarationSyntax node) => node.End != null && !node.End.EndKeyword.IsMissing;

        [Fact]
        public void Enum_WithMembersAndValues()
        {
            var tree = ParseClean("ENUM Color AS BYTE\r\nMEMBER Red := 1\r\nGreen\r\n\r\nBlue := Red + 2\r\nEND ENUM\r\n");
            var node = Assert.IsType<EnumDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.EnumDeclaration, node.Kind());
            Assert.Equal(XsSyntaxKind.ENUM, node.EnumKeyword.Kind());
            Assert.Equal("Color", node.Identifier.Text);
            Assert.Null(node.NamePrefix);
            Assert.Equal(XsSyntaxKind.AS, node.BaseKeyword.Kind());
            Assert.Equal("BYTE", TreeDump.Shape(node.BaseType));
            Assert.Equal(3, node.Members.Count);
            var red = node.Members[0];
            Assert.Equal(XsSyntaxKind.EnumMemberDeclaration, red.Kind());
            Assert.Equal(XsSyntaxKind.MEMBER, red.MemberKeyword.Kind());
            Assert.Equal("Red", red.Identifier.Text);
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, red.AssignToken.Kind());
            Assert.Equal("1", red.Value!.ToString().Trim());
            var green = node.Members[1];
            Assert.Equal(XsSyntaxKind.None, green.MemberKeyword.Kind());
            Assert.Equal("Green", green.Identifier.Text);
            Assert.Null(green.Value);
            var blue = node.Members[2];
            Assert.Equal("Blue", blue.Identifier.Text);
            Assert.Equal("Red + 2", blue.Value!.ToString().Trim());
            Assert.True(HasEnd(node));
            Assert.Equal(XsSyntaxKind.ENUM, node.End!.TrailingToken.Kind());
        }

        [Fact]
        public void Enum_EndWithoutKeyword()
        {
            var tree = ParseClean("ENUM E\r\nA\r\nB\r\nEND\r\nFUNCTION F() AS VOID\r\n");
            Assert.Equal(2, tree.Root.Members.Count);
            var node = Assert.IsType<EnumDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(2, node.Members.Count);
            Assert.True(HasEnd(node));
            Assert.Equal(XsSyntaxKind.END, node.End!.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, node.End.TrailingToken.Kind());
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        [Fact]
        public void Enum_MissingEnd_RecoversAtNextEntity()
        {
            var src = "ENUM E\r\nA\r\nB := 2\r\nFUNCTION F() AS VOID\r\nRETURN\r\n";
            var tree = Parse(src);
            Assert.Equal(2, tree.Root.Members.Count);
            var node = Assert.IsType<EnumDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(new[] { "A", "B" }, node.Members.Select(m => m.Identifier.Text));
            Assert.False(HasEnd(node));
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            var diagnostic = Assert.Single(tree.GetParseDiagnostics());
            Assert.Equal(src.IndexOf("FUNCTION", System.StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        }

        [Fact]
        public void Enum_InheritAndDottedName()
        {
            var node = Assert.IsType<EnumDeclarationSyntax>(ParseClean("PUBLIC ENUM Ns.Sub.Kind INHERIT DWORD\r\nOne\r\nEND ENUM\r\n").Root.Members.Single());
            Assert.Equal(XsSyntaxKind.PUBLIC, node.Modifiers.Single().Kind());
            Assert.Equal("Ns.Sub", node.NamePrefix!.ToString());
            Assert.Equal(XsSyntaxKind.DOT, node.NamePrefixDot.Kind());
            Assert.Equal("Kind", node.Identifier.Text);
            Assert.Equal(XsSyntaxKind.INHERIT, node.BaseKeyword.Kind());
            Assert.Equal("DWORD", TreeDump.Shape(node.BaseType));
        }

        /// <summary>A member line that does not parse becomes skipped tokens on its EOS; the enum goes on.</summary>
        [Fact]
        public void Enum_BadMemberLine_IsSkippedAndTheEnumContinues()
        {
            var src = "ENUM E\r\nA\r\n1 + 2\r\nB C\r\nD\r\nEND ENUM\r\n";
            var tree = Parse(src);
            var node = Assert.IsType<EnumDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(4, node.Members.Count);
            Assert.True(node.Members[1].Identifier.IsMissing);
            Assert.Equal("B", node.Members[2].Identifier.Text);
            Assert.Equal("D", node.Members[3].Identifier.Text);
            Assert.True(HasEnd(node));
            Assert.NotEmpty(tree.GetParseDiagnostics());
            Assert.Equal("C", node.Members[2].Eos.LeadingTrivia.ToString().Trim());
        }

        /// <summary>Attributes are not modelled: in front of a member (also on a line of their own) they are skipped tokens.</summary>
        [Fact]
        public void Enum_AttributedMembers()
        {
            var tree = Parse("[Flags] ENUM E\r\n[Description(\"a\")] A := 1\r\n[Obsolete]\r\nB\r\nEND ENUM\r\n");
            var node = Assert.IsType<EnumDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "A", "B" }, node.Members.Select(m => m.Identifier.Text));
            Assert.True(HasEnd(node));
        }

        [Fact]
        public void Delegate_Generic()
        {
            var node = Assert.IsType<DelegateDeclarationSyntax>(ParseClean("DELEGATE Fn<T>(x AS T) AS LOGIC WHERE T IS CLASS\r\n").Root.Members.Single());
            Assert.Equal(XsSyntaxKind.DelegateDeclaration, node.Kind());
            Assert.Equal(XsSyntaxKind.DELEGATE, node.DelegateKeyword.Kind());
            Assert.Equal("Fn", node.Identifier.Text);
            Assert.Equal("T", node.TypeParameterList!.Parameters.Single().Identifier.Text);
            var parameter = node.ParameterList!.Parameters.Single();
            Assert.Equal("x", parameter.Identifier.Text);
            Assert.Equal("Id(T)", TreeDump.Shape(parameter.Type));
            Assert.Equal(XsSyntaxKind.AS, node.AsKeyword.Kind());
            Assert.Equal("LOGIC", TreeDump.Shape(node.ReturnType));
            var clause = node.ConstraintClauses.Single();
            Assert.Equal("T", clause.Name.Identifier.Text);
            Assert.Equal(XsSyntaxKind.ClassOrStructConstraint, clause.Constraints.Single().Kind());
            Assert.Equal(XsSyntaxKind.EOS, node.Eos.Kind());
        }

        [Fact]
        public void Delegate_NoParens()
        {
            var node = Assert.IsType<DelegateDeclarationSyntax>(ParseClean("DELEGATE D AS VOID\r\n").Root.Members.Single());
            Assert.Equal("D", node.Identifier.Text);
            Assert.Null(node.ParameterList);
            Assert.Null(node.TypeParameterList);
            Assert.Equal("VOID", TreeDump.Shape(node.ReturnType));
            Assert.Empty(node.ConstraintClauses);
        }

        [Fact]
        public void Delegate_VO_CallingConvention()
        {
            var node = Assert.IsType<DelegateDeclarationSyntax>(ParseClean("DELEGATE D(a AS INT) AS INT STRICT\r\n", TestParser.VO).Root.Members.Single());
            Assert.Equal("a", node.ParameterList!.Parameters.Single().Identifier.Text);
            Assert.Equal("INT", TreeDump.Shape(node.ReturnType));
            Assert.Equal(XsSyntaxKind.STRICT, node.CallingConvention.Kind());
        }

        [Fact]
        public void Delegate_DottedName_Modifiers()
        {
            var node = Assert.IsType<DelegateDeclarationSyntax>(ParseClean("INTERNAL DELEGATE Ns.Handler(o AS OBJECT) AS VOID\r\n").Root.Members.Single());
            Assert.Equal(XsSyntaxKind.INTERNAL, node.Modifiers.Single().Kind());
            Assert.Equal("Ns", node.NamePrefix!.ToString());
            Assert.Equal("Handler", node.Identifier.Text);
        }

        [Fact]
        public void NestedEnum_InClass()
        {
            var tree = ParseClean("CLASS Outer\r\nENUM Kind\r\nOne\r\nTwo := 5\r\nEND ENUM\r\nEXPORT k AS Kind\r\nEND CLASS\r\n");
            var outer = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(2, outer.Members.Count);
            var node = Assert.IsType<EnumDeclarationSyntax>(outer.Members[0]);
            Assert.Equal("Kind", node.Identifier.Text);
            Assert.Equal(2, node.Members.Count);
            Assert.True(HasEnd(node));
            Assert.IsType<FieldDeclarationSyntax>(outer.Members[1]);
            Assert.False(outer.End!.EndKeyword.IsMissing);
        }

        /// <summary>A nested enum without END line ends at the END CLASS of the outer class (which keeps it).</summary>
        [Fact]
        public void NestedEnum_MissingEnd_EndsAtEndClass()
        {
            var tree = Parse("CLASS Outer\r\nENUM Kind\r\nOne\r\nEND CLASS\r\nFUNCTION F() AS VOID\r\n");
            Assert.Equal(2, tree.Root.Members.Count);
            var outer = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            var node = Assert.IsType<EnumDeclarationSyntax>(outer.Members.Single());
            Assert.Equal("One", node.Members.Single().Identifier.Text);
            Assert.False(HasEnd(node));
            Assert.False(outer.End!.EndKeyword.IsMissing);
            Assert.Single(tree.GetParseDiagnostics());
        }

        [Fact]
        public void NestedDelegate_InClass()
        {
            var tree = ParseClean("CLASS Outer\r\nDELEGATE Callback(x AS INT) AS VOID\r\nEXPORT last AS INT\r\nEND CLASS\r\n");
            var outer = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(2, outer.Members.Count);
            Assert.Equal("Callback", Assert.IsType<DelegateDeclarationSyntax>(outer.Members[0]).Identifier.Text);
            Assert.IsType<FieldDeclarationSyntax>(outer.Members[1]);
        }

        /// <summary>A single-line DELEGATE does not end a VO class without END CLASS; the fields after it stay in the class.</summary>
        [Fact]
        public void VoClass_DelegateDoesNotEndIt()
        {
            var tree = Parse("CLASS Customer\r\nEXPORT a AS INT\r\nDELEGATE Notify(c AS Customer) AS VOID\r\nEXPORT b AS INT\r\n\r\nFUNCTION F()\r\nRETURN NIL\r\n", TestParser.VO);
            Assert.Single(tree.GetParseDiagnostics());      // the missing END CLASS of the VO class only
            Assert.Equal(2, tree.Root.Members.Count);
            var customer = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(3, customer.Members.Count);
            Assert.IsType<FieldDeclarationSyntax>(customer.Members[0]);
            Assert.Equal("Notify", Assert.IsType<DelegateDeclarationSyntax>(customer.Members[1]).Identifier.Text);
            Assert.Equal("b", Assert.IsType<FieldDeclarationSyntax>(customer.Members[2]).Declarators.Single().Identifier.Text);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        /// <summary>An ENUM (a multi-line type) ends a VO class without END CLASS; the members after it are its own.</summary>
        [Fact]
        public void VoClass_EnumEndsIt()
        {
            var tree = Parse("CLASS Customer\r\nEXPORT a AS INT\r\nENUM Kind\r\nOne\r\nEND ENUM\r\nCLASS Order\r\nEXPORT b AS INT\r\n", TestParser.VO);
            Assert.Equal(3, tree.Root.Members.Count);
            Assert.IsType<FieldDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members.Single());
            Assert.True(HasEnd(Assert.IsType<EnumDeclarationSyntax>(tree.Root.Members[1])));
            Assert.IsType<FieldDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[2]).Members.Single());
        }

        /// <summary>The nested-type scan treats an enum as the parse does: its END line, or the line that ends it without one.</summary>
        [Fact]
        public void EnumWithoutEnd_InsideClass_DoesNotHideTheEndClass()
        {
            // END STRUCTURE of the outer structure after an END-less enum: the structure has its END, the enum is nested
            var tree = Parse("STRUCTURE S\r\nENUM E\r\nA\r\nCLASS C\r\nEND CLASS\r\nEND STRUCTURE\r\n");
            var s = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.False(s.End!.EndKeyword.IsMissing);
            Assert.Equal(2, s.Members.Count);
            Assert.False(HasEnd(Assert.IsType<EnumDeclarationSyntax>(s.Members[0])));
            Assert.IsType<TypeDeclarationSyntax>(s.Members[1]);
        }

        [Fact]
        public void Recovery_TruncatedEnumsAndDelegates_Terminate()
        {
            string[] samples =
            {
                "ENUM", "ENUM E AS", "ENUM E\nMEMBER", "ENUM E\nA :=", "DELEGATE", "DELEGATE D(", "DELEGATE D<T",
                "ENUM E INHERIT", "ENUM E\n[", "ENUM E\n[A]\n", "ENUM E\nA\nEND", "ENUM E\nEND ENUM", "DELEGATE D AS",
                "DELEGATE D<T> WHERE", "DELEGATE D() AS INT STRICT", "CLASS A\nENUM E\n", "CLASS A\nDELEGATE D(",
                "ENUM E\nA\nEND CLASS", "ENUM Ns.", "DELEGATE Ns.",
            };
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                foreach (var options in new[] { XSharpParseOptions.Default, TestParser.VO })
                {
                    foreach (var sample in samples)
                    {
                        var tree = Parse(sample, options, mode);
                        Assert.True(tree.Root.DescendantTokens().Select(t => t.SpanStart).IsMonotonic());
                        tree.GetParseDiagnostics();
                    }
                }
            }
        }
    }
}
