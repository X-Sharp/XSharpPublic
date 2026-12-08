//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using XSharp.Syntax.InternalSyntax;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Nested types (XSharp.g4 classmember #nestedClass, #nestedStructure, #nestedInterface, #nestedEnum, #nestedDelegate):
    /// a type keyword inside a type body starts a nested member when the enclosing type has its END line
    /// (<c>XsLanguageParser.OuterTypeHasEnd</c>); otherwise it ends the enclosing type (VO classes without END CLASS).
    /// </summary>
    public class ParserNestedTypeTests
    {
        private static TypeDeclarationSyntax Type(MemberDeclarationSyntax member, string name)
        {
            var type = Assert.IsType<TypeDeclarationSyntax>(member);
            Assert.Equal(name, type.Identifier.Text);
            return type;
        }

        private static bool HasEnd(TypeDeclarationSyntax type) => type.End != null && !type.End.EndKeyword.IsMissing;

        [Fact]
        public void NestedClass_InClassWithEnd()
        {
            var tree = Parse("CLASS Outer\r\nEXPORT a AS INT\r\nCLASS Inner\r\nEXPORT b AS INT\r\nEND CLASS\r\nEND CLASS\r\n");
            Assert.Empty(tree.GetParseDiagnostics());
            var outer = Type(tree.Root.Members.Single(), "Outer");
            Assert.Equal(2, outer.Members.Count);
            Assert.IsType<FieldDeclarationSyntax>(outer.Members[0]);
            var inner = Type(outer.Members[1], "Inner");
            Assert.Equal(XsSyntaxKind.ClassDeclaration, inner.Kind());
            Assert.IsType<FieldDeclarationSyntax>(inner.Members.Single());
            Assert.True(HasEnd(inner));
            Assert.True(HasEnd(outer));
        }

        [Fact]
        public void NestedEnumStructInterfaceDelegate()
        {
            var src = "CLASS Outer\r\n" +
                "STRUCTURE S\r\nEXPORT x AS INT\r\nEND STRUCTURE\r\n" +
                "INTERFACE I\r\nMETHOD M() AS VOID\r\nEND INTERFACE\r\n" +
                "ENUM E\r\nOne\r\nTwo\r\nEND ENUM\r\n" +
                "DELEGATE D() AS VOID\r\n" +
                "EXPORT last AS INT\r\n" +
                "END CLASS\r\n" +
                "FUNCTION F() AS VOID\r\n";
            var tree = Parse(src);
            Assert.Equal(2, tree.Root.Members.Count);
            var outer = Type(tree.Root.Members[0], "Outer");
            Assert.True(HasEnd(outer));
            Assert.Equal(5, outer.Members.Count);
            var structure = Type(outer.Members[0], "S");
            Assert.Equal(XsSyntaxKind.StructureDeclaration, structure.Kind());
            Assert.IsType<FieldDeclarationSyntax>(structure.Members.Single());
            Assert.True(HasEnd(structure));
            var iface = Type(outer.Members[1], "I");
            Assert.Equal(XsSyntaxKind.InterfaceDeclaration, iface.Kind());
            Assert.IsType<MethodDeclarationSyntax>(iface.Members.Single());
            Assert.True(HasEnd(iface));
            var nestedEnum = Assert.IsType<EnumDeclarationSyntax>(outer.Members[2]);
            Assert.Equal("E", nestedEnum.Identifier.Text);
            Assert.Equal(2, nestedEnum.Members.Count);
            Assert.False(nestedEnum.End!.EndKeyword.IsMissing);
            Assert.Equal("D", Assert.IsType<DelegateDeclarationSyntax>(outer.Members[3]).Identifier.Text);
            Assert.IsType<FieldDeclarationSyntax>(outer.Members[4]);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        /// <summary>
        /// VO classes without END CLASS stay top level, with the tree and spans of the earlier parse: A, B, F at
        /// top level; the METHOD line after B is a member of B's body (as before; its CLASS A clause is the adapter's business).
        /// </summary>
        [Fact]
        public void VoClasses_WithoutEnd_StayTopLevel()
        {
            var src = "CLASS A\nEXPORT x\nCLASS B\nEXPORT y\nMETHOD M() CLASS A\nFUNCTION F()\n";
            var tree = Parse(src, TestParser.VO);
            var members = tree.Root.Members;
            Assert.Equal(3, members.Count);
            var a = Type(members[0], "A");
            var b = Type(members[1], "B");
            Assert.False(HasEnd(a));
            Assert.False(HasEnd(b));
            Assert.IsType<FieldDeclarationSyntax>(a.Members.Single());
            Assert.Equal(2, b.Members.Count);
            Assert.IsType<FieldDeclarationSyntax>(b.Members[0]);
            Assert.Equal("M", Assert.IsType<MethodDeclarationSyntax>(b.Members[1]).Identifier.Text);
            Assert.Equal("F", Assert.IsType<FunctionDeclarationSyntax>(members[2]).Identifier.Text);
            int b0 = src.IndexOf("CLASS B", System.StringComparison.Ordinal);
            int m0 = src.IndexOf("METHOD", System.StringComparison.Ordinal);
            int f0 = src.IndexOf("FUNCTION", System.StringComparison.Ordinal);
            Assert.Equal(new TextSpan(0, b0), members[0].FullSpan);
            Assert.Equal(TextSpan.FromBounds(b0, f0), members[1].FullSpan);
            Assert.Equal(TextSpan.FromBounds(m0, f0), b.Members[1].FullSpan);
            Assert.Equal(TextSpan.FromBounds(f0, src.Length), members[2].FullSpan);
        }

        /// <summary>The outer class has no END CLASS: the nested class (with its END CLASS) is top level, the outer one reports its missing END.</summary>
        [Fact]
        public void NestedClass_OuterMissingEnd()
        {
            var src = "CLASS Outer\r\nEXPORT a AS INT\r\nCLASS Inner\r\nEXPORT b AS INT\r\nEND CLASS\r\nFUNCTION F() AS VOID\r\n";
            var tree = Parse(src);
            var members = tree.Root.Members;
            Assert.Equal(3, members.Count);
            var outer = Type(members[0], "Outer");
            Assert.IsType<FieldDeclarationSyntax>(outer.Members.Single());
            Assert.False(HasEnd(outer));
            var inner = Type(members[1], "Inner");
            Assert.IsType<FieldDeclarationSyntax>(inner.Members.Single());
            Assert.True(HasEnd(inner));
            Assert.IsType<FunctionDeclarationSyntax>(members[2]);
            // the END CLASS is the inner class's: no skipped line, one diagnostic (the outer class's missing END CLASS)
            Assert.DoesNotContain(tree.Root.DescendantNodes(), n => n is SkippedEntitySyntax);
            var diagnostic = Assert.Single(tree.GetParseDiagnostics());
            Assert.Equal(src.IndexOf("CLASS Inner", System.StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        }

        /// <summary>A STRUCTURE or INTERFACE ends a VO class without END CLASS (it was swallowed as a skipped member).</summary>
        [Fact]
        public void VoClass_FollowedByStructureAndInterface_EndsTheClass()
        {
            var src = "CLASS A\r\nEXPORT x\r\nSTRUCTURE S\r\nEXPORT y AS INT\r\nEND STRUCTURE\r\nINTERFACE I\r\nMETHOD M() AS VOID\r\nEND INTERFACE\r\nENUM E\r\nOne\r\nEND ENUM\r\n";
            var tree = Parse(src, TestParser.VO);
            var members = tree.Root.Members;
            Assert.Equal(4, members.Count);
            var a = Type(members[0], "A");
            Assert.IsType<FieldDeclarationSyntax>(a.Members.Single());
            Assert.False(HasEnd(a));
            var s = Type(members[1], "S");
            Assert.IsType<FieldDeclarationSyntax>(s.Members.Single());
            Assert.True(HasEnd(s));
            var i = Type(members[2], "I");
            Assert.IsType<MethodDeclarationSyntax>(i.Members.Single());
            Assert.True(HasEnd(i));
            Assert.Equal("E", Assert.IsType<EnumDeclarationSyntax>(members[3]).Identifier.Text);
        }

        /// <summary>A STRUCTURE nested in a STRUCTURE does not close the outer one early.</summary>
        [Fact]
        public void StructureInStructure_DoesNotCloseTheOuterOne()
        {
            var tree = Parse("STRUCTURE Outer\r\nEXPORT a AS INT\r\nSTRUCTURE Inner\r\nEXPORT b AS INT\r\nEND STRUCTURE\r\nEXPORT c AS INT\r\nEND STRUCTURE\r\n");
            Assert.Empty(tree.GetParseDiagnostics());
            var outer = Type(tree.Root.Members.Single(), "Outer");
            Assert.Equal(3, outer.Members.Count);
            var inner = Type(outer.Members[1], "Inner");
            Assert.Equal(XsSyntaxKind.StructureDeclaration, inner.Kind());
            Assert.IsType<FieldDeclarationSyntax>(inner.Members.Single());
            Assert.Equal("c", Assert.IsType<FieldDeclarationSyntax>(outer.Members[2]).Declarators.Single().Identifier.Text);
            Assert.True(HasEnd(outer));
        }

        /// <summary>The C461 shape: an interface whose END line is broken does not swallow the next interfaces.</summary>
        [Fact]
        public void InterfaceWithBrokenEnd_DoesNotSwallowTheNextOne()
        {
            var src = "INTERFACE I1\r\nMETHOD A() AS VOID\r\nEND mybad\r\nINTERFACE I2\r\nMETHOD B() AS VOID\r\nEND INTERFACE\r\nINTERFACE I3\r\nEND INTERFACE\r\n";
            var tree = Parse(src);
            var members = tree.Root.Members;
            Assert.Equal(3, members.Count);
            Assert.False(HasEnd(Type(members[0], "I1")));
            Assert.Equal("B", Assert.IsType<MethodDeclarationSyntax>(Type(members[1], "I2").Members.Single()).Identifier.Text);
            Assert.True(HasEnd(Type(members[2], "I3")));
        }

        [Fact]
        public void NestedTypes_DeepAndAttributed()
        {
            var src = "CLASS A\r\n" +
                "[Serializable]\r\n" +
                "PUBLIC CLASS B\r\n" +
                "[Flags] STRUCTURE C\r\n" +
                "EXPORT n AS INT\r\n" +
                "END STRUCTURE\r\n" +
                "END CLASS\r\n" +
                "RECORD CLASS R\r\n" +
                "END RECORD\r\n" +
                "END CLASS\r\n";
            var tree = Parse(src);
            var a = Type(tree.Root.Members.Single(), "A");
            Assert.True(HasEnd(a));
            Assert.Equal(2, a.Members.Count);
            var b = Type(a.Members[0], "B");
            Assert.True(HasEnd(b));
            var c = Type(b.Members.Single(), "C");
            Assert.True(HasEnd(c));
            var r = Type(a.Members[1], "R");
            Assert.Equal(XsSyntaxKind.RecordDeclaration, r.Kind());
            Assert.True(HasEnd(r));
        }

        /// <summary>An END line of another type kind does not close the type (as in the parse: it is a skipped member).</summary>
        [Fact]
        public void MismatchedEndLine_DoesNotCloseTheEnclosingType()
        {
            var src = "STRUCTURE S\r\nCLASS C\r\nEND STRUCTURE\r\n";
            var tree = Parse(src);
            // S has no END STRUCTURE of its own once C is open: C (no END CLASS) ends S; END STRUCTURE is a skipped member of C
            var members = tree.Root.Members;
            Assert.Equal(2, members.Count);
            Assert.False(HasEnd(Type(members[0], "S")));
            var c = Type(members[1], "C");
            Assert.False(HasEnd(c));
            Assert.IsType<SkippedEntitySyntax>(c.Members.Single());
        }

        /// <summary>A FUNCTION (top-level-only entity) between a class and an END CLASS stops the scan: the class does not have that END.</summary>
        [Fact]
        public void TopLevelEntity_StopsTheScan()
        {
            var src = "CLASS A\r\nCLASS B\r\nEND CLASS\r\nFUNCTION F() AS VOID\r\nEND CLASS\r\n";
            var tree = Parse(src);
            var members = tree.Root.Members;
            Assert.Equal(4, members.Count);
            Assert.False(HasEnd(Type(members[0], "A")));
            Assert.True(HasEnd(Type(members[1], "B")));
            Assert.IsType<FunctionDeclarationSyntax>(members[2]);
            Assert.IsType<SkippedEntitySyntax>(members[3]);
        }

        /// <summary>
        /// An attribute line right above a type's END line belongs to no member; the type keeps its END line (the
        /// attributes are skipped tokens on END), in the parse and in the nested-type scan alike.
        /// </summary>
        [Fact]
        public void AttributeLineAboveEndLine_TypeKeepsItsEnd()
        {
            var src = "CLASS A\r\nEXPORT x AS INT\r\n[Attr]\r\nEND CLASS\r\nCLASS B\r\nEND CLASS\r\n";
            var tree = Parse(src);
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.Equal(2, tree.Root.Members.Count);
            var a = Type(tree.Root.Members[0], "A");
            Assert.True(HasEnd(a));
            Assert.IsType<FieldDeclarationSyntax>(a.Members.Single());
            Assert.True(HasEnd(Type(tree.Root.Members[1], "B")));
            var diagnostic = tree.GetParseDiagnostics().Single();
            Assert.Equal(1073, diagnostic.Code);
            Assert.Equal(src.IndexOf("[Attr]", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);

            // the scan (OuterTypeHasEnd of A, run at CLASS N) sees both END lines behind their attribute lines: N is nested in A
            src = "CLASS A\r\nCLASS N\r\nEXPORT y AS INT\r\n[Attr]\r\nEND CLASS\r\nMETHOD M() AS VOID\r\nRETURN\r\n[Attr]\r\nEND CLASS\r\nFUNCTION F() AS VOID\r\n";
            tree = Parse(src);
            Assert.Equal(2, tree.Root.Members.Count);
            a = Type(tree.Root.Members[0], "A");
            Assert.True(HasEnd(a));
            Assert.Equal(2, a.Members.Count);
            var n = Type(a.Members[0], "N");
            Assert.True(HasEnd(n));
            Assert.IsType<FieldDeclarationSyntax>(n.Members.Single());
            Assert.IsType<MethodDeclarationSyntax>(a.Members[1]);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal(2, tree.GetParseDiagnostics().Count(d => d.Code == 1073));

            // a structure and an interface; an END line of another kind behind an attribute line closes nothing (skipped)
            src = "STRUCTURE S\r\nEXPORT x AS INT\r\n[Attr]\r\nEND STRUCTURE\r\nINTERFACE I\r\n[Attr]\r\nEND INTERFACE\r\n";
            tree = Parse(src);
            Assert.True(HasEnd(Type(tree.Root.Members[0], "S")));
            Assert.True(HasEnd(Type(tree.Root.Members[1], "I")));
            src = "CLASS C\r\n[Attr]\r\nEND STRUCTURE\r\nEND CLASS\r\n";
            tree = Parse(src);
            var c = Type(tree.Root.Members.Single(), "C");
            Assert.True(HasEnd(c));
            Assert.IsType<SkippedEntitySyntax>(c.Members.Single());
        }

        /// <summary>Memoized: one scan for many END-less VO classes, one for an outer class with many nested types.</summary>
        [Fact]
        public void OuterTypeHasEnd_ScansOncePerChain()
        {
            var vo = string.Concat(Enumerable.Range(0, 50).Select(i => "CLASS C" + i + "\r\nEXPORT x\r\nMETHOD M() CLASS C" + i + "\r\n"));
            var parser = Parser(vo, TestParser.VO);
            var unit = parser.ParseCompilationUnit();
            Assert.Equal(50, unit.Members.Count);
            Assert.Equal(1, parser.TypeEndScans);

            var core = "CLASS Outer\r\n" + string.Concat(Enumerable.Range(0, 50).Select(i => "CLASS N" + i + "\r\nEXPORT x AS INT\r\nEND CLASS\r\n")) + "END CLASS\r\n";
            parser = Parser(core, null);
            unit = parser.ParseCompilationUnit();
            Assert.Equal(1, unit.Members.Count);
            Assert.Equal(50, ((XSharp.Syntax.InternalSyntax.TypeDeclarationSyntax)unit.Members[0]!).Members.Count);
            Assert.Equal(1, parser.TypeEndScans);
        }

        private static XsLanguageParser Parser(string text, LanguageService.CodeAnalysis.XSharp.XSharpParseOptions? options)
        {
            options ??= LanguageService.CodeAnalysis.XSharp.XSharpParseOptions.Default;
            return new XsLanguageParser(XsTokenAdapter.Lex(SourceText.From(text), options), options);
        }

        [Fact]
        public void Recovery_TruncatedNestedTypes_Terminate()
        {
            string[] samples =
            {
                "CLASS A\r\nCLASS", "CLASS A\r\nCLASS B\r\n", "CLASS A\r\nSTRUCTURE S\r\nEND", "STRUCTURE S\r\nSTRUCTURE T", "CLASS A\r\nEND CLASS\r\nEND CLASS",
                "INTERFACE I\r\nENUM E\r\n", "CLASS A\r\nDELEGATE", "CLASS A\r\n[Attr]\r\n", "CLASS A\r\n[Attr] CLASS", "CLASS A\r\nRECORD STRUCTURE",
                "END CLASS\r\nCLASS A\r\nINTERFACE I\r\nEND CLASS", "CLASS A\r\nCLASS B\r\nEND INTERFACE\r\nEND CLASS\r\nEND CLASS",
            };
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                foreach (var options in new[] { LanguageService.CodeAnalysis.XSharp.XSharpParseOptions.Default, TestParser.VO })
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
