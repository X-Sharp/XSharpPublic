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
    /// <summary>
    /// CLASS, RECORD, STRUCTURE and INTERFACE (XSharp.g4 class_, structure_, interface_, typeparameters,
    /// typeparameterconstraintsclause): <c>ParseTypeDeclaration</c>.
    /// </summary>
    public class ParserTypeDeclarationTests
    {
        private static XsSyntaxTree ParseClean(string src)
        {
            var tree = Parse(src);
            Assert.Empty(tree.GetParseDiagnostics());
            return tree;
        }

        private static TypeDeclarationSyntax SingleType(XsSyntaxTree tree) => Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());

        [Fact]
        public void Class_ImplementsList()
        {
            var type = SingleType(ParseClean("CLASS C INHERIT B IMPLEMENTS I1, I2<INT>\r\nEND CLASS\r\n"));
            Assert.Equal(XsSyntaxKind.ClassDeclaration, type.Kind());
            Assert.Equal(XsSyntaxKind.CLASS, type.Keyword.Kind());
            Assert.Equal(XsSyntaxKind.None, type.RecordKeyword.Kind());
            Assert.Equal(XsSyntaxKind.INHERIT, type.InheritKeyword.Kind());
            Assert.Equal("Id(B)", TreeDump.Shape(type.BaseTypes.Single()));
            Assert.Equal(XsSyntaxKind.IMPLEMENTS, type.ImplementsKeyword.Kind());
            Assert.Equal(2, type.Interfaces.Count);
            Assert.Equal("Id(I1)", TreeDump.Shape(type.Interfaces[0]));
            Assert.Equal("Generic(I2)<INT>", TreeDump.Shape(type.Interfaces[1]));
            Assert.Null(type.TypeParameterList);
            Assert.Null(type.NamePrefix);
            Assert.False(type.End!.EndKeyword.IsMissing);
        }

        [Fact]
        public void Class_Generic_WithConstraints()
        {
            var type = SingleType(ParseClean("CLASS C<T, U> WHERE T IS CLASS, NEW() WHERE U IS IDisposable\r\nEND CLASS\r\n"));
            Assert.Equal("C", type.Identifier.Text);
            var parameters = type.TypeParameterList!.Parameters;
            Assert.Equal(2, parameters.Count);
            Assert.Equal("T", parameters[0].Identifier.Text);
            Assert.Equal("U", parameters[1].Identifier.Text);
            Assert.Equal(2, type.ConstraintClauses.Count);
            var first = type.ConstraintClauses[0];
            Assert.Equal(XsSyntaxKind.WHERE, first.WhereKeyword.Kind());
            Assert.Equal("T", first.Name.Identifier.Text);
            Assert.Equal(XsSyntaxKind.IS, first.IsKeyword.Kind());
            Assert.Equal(2, first.Constraints.Count);
            var classConstraint = Assert.IsType<ClassOrStructConstraintSyntax>(first.Constraints[0]);
            Assert.Equal(XsSyntaxKind.CLASS, classConstraint.Keyword.Kind());
            Assert.Equal(XsSyntaxKind.ClassOrStructConstraint, classConstraint.Kind());
            var ctor = Assert.IsType<ConstructorConstraintSyntax>(first.Constraints[1]);
            Assert.Equal(XsSyntaxKind.NEW, ctor.NewKeyword.Kind());
            Assert.Equal(XsSyntaxKind.ConstructorConstraint, ctor.Kind());
            var second = type.ConstraintClauses[1];
            Assert.Equal("U", second.Name.Identifier.Text);
            var typeConstraint = Assert.IsType<TypeConstraintSyntax>(second.Constraints.Single());
            Assert.Equal(XsSyntaxKind.TypeConstraint, typeConstraint.Kind());
            Assert.Equal("Id(IDisposable)", TreeDump.Shape(typeConstraint.Type));
        }

        [Fact]
        public void Class_DottedName()
        {
            var type = SingleType(ParseClean("CLASS Ns.Sub.C\r\nEND CLASS\r\n"));
            Assert.Equal("Qualified(Id(Ns).Id(Sub))", TreeDump.Shape(type.NamePrefix!));
            Assert.Equal(XsSyntaxKind.DOT, type.NamePrefixDot.Kind());
            Assert.Equal("C", type.Identifier.Text);
        }

        [Fact]
        public void Class_DottedGenericName()
        {
            var type = SingleType(ParseClean("CLASS Ns.C<T>\r\nEND CLASS\r\n"));
            Assert.Equal("Id(Ns)", TreeDump.Shape(type.NamePrefix!));
            Assert.Equal("C", type.Identifier.Text);
            Assert.Single(type.TypeParameterList!.Parameters);
        }

        [Fact]
        public void Class_PrimaryConstructor()
        {
            var type = SingleType(ParseClean("CLASS P(x AS INT)\r\nEND CLASS\r\n"));
            Assert.Equal("P", type.Identifier.Text);
            var parameter = type.ParameterList!.Parameters.Single();
            Assert.Equal("x", parameter.Identifier.Text);
            Assert.Empty(type.Members);
        }

        [Fact]
        public void Interface_MultipleParents()
        {
            var type = SingleType(ParseClean("INTERFACE I INHERIT A, B\r\nMETHOD M() AS VOID\r\nEND INTERFACE\r\n"));
            Assert.Equal(XsSyntaxKind.InterfaceDeclaration, type.Kind());
            Assert.Equal(XsSyntaxKind.INTERFACE, type.Keyword.Kind());
            Assert.Equal(2, type.BaseTypes.Count);
            Assert.Equal("Id(A)", TreeDump.Shape(type.BaseTypes[0]));
            Assert.Equal("Id(B)", TreeDump.Shape(type.BaseTypes[1]));
            Assert.Empty(type.Interfaces);
            Assert.IsType<MethodDeclarationSyntax>(type.Members.Single());
            Assert.Equal(XsSyntaxKind.INTERFACE, type.End!.TrailingToken.Kind());
        }

        [Fact]
        public void Interface_ColonParent()
        {
            var type = SingleType(ParseClean("INTERFACE I : A\r\nEND INTERFACE\r\n"));
            Assert.Equal(XsSyntaxKind.COLON, type.InheritKeyword.Kind());
            Assert.Single(type.BaseTypes);
        }

        [Fact]
        public void Interface_Variance()
        {
            var type = SingleType(ParseClean("INTERFACE I<IN T, OUT U>\r\nEND INTERFACE\r\n"));
            var parameters = type.TypeParameterList!.Parameters;
            Assert.Equal(2, parameters.Count);
            Assert.Equal(XsSyntaxKind.IN, parameters[0].VarianceKeyword.Kind());
            Assert.Equal("T", parameters[0].Identifier.Text);
            Assert.Equal(XsSyntaxKind.OUT, parameters[1].VarianceKeyword.Kind());
            Assert.Equal("U", parameters[1].Identifier.Text);
        }

        [Fact]
        public void Interface_MissingEnd()
        {
            var src = "INTERFACE I\r\nMETHOD M() AS VOID\r\nFUNCTION F() AS VOID\r\n";
            var tree = Parse(src);
            Assert.Equal(2, tree.Root.Members.Count);
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(XsSyntaxKind.InterfaceDeclaration, type.Kind());
            Assert.True(type.End!.EndKeyword.IsMissing);
            Assert.IsType<MethodDeclarationSyntax>(type.Members.Single());
            Assert.Equal(1003, tree.GetParseDiagnostics().Single().Code);
            Assert.Equal(src, tree.Root.ToFullString());
        }

        [Fact]
        public void Interface_EndClassDoesNotCloseIt()
        {
            // END CLASS does not close an interface: it is a stray (skipped) line inside it, END INTERFACE closes it
            var tree = Parse("INTERFACE I\r\nEND CLASS\r\nEND INTERFACE\r\n");
            var type = SingleType(tree);
            Assert.IsType<SkippedEntitySyntax>(type.Members.Single());
            Assert.False(type.End!.EndKeyword.IsMissing);
        }

        [Fact]
        public void Structure_Implements()
        {
            var type = SingleType(ParseClean("STRUCTURE S IMPLEMENTS IEquatable<S>\r\nEXPORT a AS INT\r\nEND STRUCTURE\r\n"));
            Assert.Equal(XsSyntaxKind.StructureDeclaration, type.Kind());
            Assert.Equal(XsSyntaxKind.STRUCTURE, type.Keyword.Kind());
            Assert.Empty(type.BaseTypes);
            Assert.Equal("Generic(IEquatable)<Id(S)>", TreeDump.Shape(type.Interfaces.Single()));
            Assert.IsType<FieldDeclarationSyntax>(type.Members.Single());
            Assert.Equal(XsSyntaxKind.STRUCTURE, type.End!.TrailingToken.Kind());
        }

        [Fact]
        public void RecordClass()
        {
            var type = SingleType(ParseClean("RECORD CLASS R(a AS INT)\r\nEND RECORD\r\n"));
            Assert.Equal(XsSyntaxKind.RecordDeclaration, type.Kind());
            Assert.Equal(XsSyntaxKind.RECORD, type.RecordKeyword.Kind());
            Assert.Equal(XsSyntaxKind.CLASS, type.Keyword.Kind());
            Assert.Single(type.ParameterList!.Parameters);
            Assert.Equal(XsSyntaxKind.RECORD, type.End!.TrailingToken.Kind());
        }

        [Fact]
        public void Record_WithoutClassKeyword()
        {
            var type = SingleType(ParseClean("RECORD R(a AS INT)\r\nEND RECORD\r\n"));
            Assert.Equal(XsSyntaxKind.RecordDeclaration, type.Kind());
            Assert.Equal(XsSyntaxKind.None, type.Keyword.Kind());
            Assert.Equal("R", type.Identifier.Text);
        }

        [Fact]
        public void RecordStructure()
        {
            var type = SingleType(ParseClean("RECORD STRUCTURE R(a AS INT)\r\nEND STRUCTURE\r\n"));
            Assert.Equal(XsSyntaxKind.StructureDeclaration, type.Kind());
            Assert.Equal(XsSyntaxKind.RECORD, type.RecordKeyword.Kind());
            Assert.Equal(XsSyntaxKind.STRUCTURE, type.Keyword.Kind());
        }

        [Fact]
        public void Record_AsIdentifier_IsNoEntity()
        {
            // record := 1 in a body stays a statement (RECORD is an entity keyword only before a name, CLASS or STRUCTURE)
            var tree = ParseClean("FUNCTION F() AS VOID\r\nLOCAL record AS INT\r\nrecord := 1\r\nRETURN\r\n");
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
        }

        [Fact]
        public void Class_Modifiers_KeepKind()
        {
            var type = SingleType(ParseClean("PUBLIC SEALED PARTIAL CLASS C\r\nEND CLASS\r\n"));
            Assert.Equal(3, type.Modifiers.Count);
            Assert.Equal(XsSyntaxKind.ClassDeclaration, type.Kind());
        }

        [Fact]
        public void Class_GarbageAfterHeader_IsSkippedTokens()
        {
            var tree = Parse("CLASS C INHERIT B garbage\r\nEND CLASS\r\n");
            SingleType(tree);
            Assert.Equal(1073, tree.GetParseDiagnostics().Single().Code);
        }

        [Fact]
        public void Recovery_TruncatedTypeDeclarations_Terminate()
        {
            string[] samples =
            {
                "CLASS Foo<", "CLASS Foo<T> WHERE T IS", "CLASS Foo IMPLEMENTS", "CLASS Foo IMPLEMENTS I,", "INTERFACE",
                "STRUCTURE S IMPLEMENTS", "RECORD CLASS R(", "CLASS Ns.", "CLASS Foo<T> WHERE", "CLASS Foo<T> WHERE T IS NEW(",
                "INTERFACE I INHERIT A,", "INTERFACE I<IN", "RECORD", "RECORD STRUCTURE", "CLASS Foo<[Attr] T>",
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
