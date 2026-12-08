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
    /// <summary>Type references (XSharp.g4 datatype) in every type position: <c>XsLanguageParser.ParseType</c>.</summary>
    public class ParserTypeTests
    {
        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options);
            Assert.Empty(tree.GetParseDiagnostics());
            return tree;
        }

        private static VariableDeclaratorSyntax LocalDeclarator(string localLine, XSharpParseOptions? options = null)
        {
            var tree = ParseClean("FUNCTION F() AS VOID\r\n" + localLine + "\r\nRETURN\r\n", options);
            return tree.Root.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single();
        }

        [Fact]
        public void Local_GenericType()
        {
            var declarator = LocalDeclarator("LOCAL x AS List<STRING>");
            var generic = Assert.IsType<GenericNameSyntax>(declarator.Type);
            Assert.Equal(XsSyntaxKind.GenericName, generic.Kind());
            Assert.Equal("List", generic.Identifier.Text);
            var argument = Assert.IsType<PredefinedTypeSyntax>(generic.TypeArgumentList.Arguments.Single());
            Assert.Equal(XsSyntaxKind.STRING, argument.Keyword.Kind());
            Assert.Equal("Generic(List)<STRING>", TreeDump.Shape(declarator.Type));
        }

        [Fact]
        public void Local_NestedGeneric_TwoGreaterThan()
        {
            var declarator = LocalDeclarator("LOCAL d AS Dictionary<STRING, List<INT>>");
            var outer = Assert.IsType<GenericNameSyntax>(declarator.Type);
            Assert.Equal(new[] { "STRING", "Generic(List)<INT>" }, outer.TypeArgumentList.Arguments.Select(a => TreeDump.Shape(a)));
            var inner = Assert.IsType<GenericNameSyntax>(outer.TypeArgumentList.Arguments[1]);
            Assert.Equal(XsSyntaxKind.GT, inner.TypeArgumentList.GreaterThanToken.Kind());
            Assert.Equal(XsSyntaxKind.GT, outer.TypeArgumentList.GreaterThanToken.Kind());
            Assert.False(outer.TypeArgumentList.GreaterThanToken.IsMissing);
        }

        [Fact]
        public void Local_QualifiedGenericArray()
        {
            var declarator = LocalDeclarator("LOCAL a AS System.Collections.Generic.List<INT>[]");
            var array = Assert.IsType<ArrayTypeSyntax>(declarator.Type);
            Assert.Equal(XsSyntaxKind.ArrayType, array.Kind());
            Assert.Single(array.RankSpecifiers);
            var qualified = Assert.IsType<QualifiedNameSyntax>(array.ElementType);
            Assert.IsType<GenericNameSyntax>(qualified.Right);
            Assert.Equal("ArrayType(Qualified(Qualified(Qualified(Id(System).Id(Collections)).Id(Generic)).Generic(List)<INT>))[]",
                TreeDump.Shape(declarator.Type));
        }

        [Fact]
        public void Local_ArrayOf_Vo()
        {
            var declarator = LocalDeclarator("LOCAL a AS ARRAY OF STRING", TestParser.VO);
            var arrayOf = Assert.IsType<ArrayOfTypeSyntax>(declarator.Type);
            Assert.Equal(XsSyntaxKind.ArrayOfType, arrayOf.Kind());
            Assert.Equal(XsSyntaxKind.ARRAY, arrayOf.ArrayKeyword.Kind());
            Assert.Equal(XsSyntaxKind.OF, arrayOf.OfKeyword.Kind());
            Assert.Equal("ArrayOf(STRING)", TreeDump.Shape(declarator.Type));
        }

        [Fact]
        public void Param_Nullable_Ptr()
        {
            var tree = ParseClean("FUNCTION F(a AS INT?, b AS BYTE PTR) AS VOID\r\nRETURN\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            var parameters = function.ParameterList!.Parameters;
            var nullable = Assert.IsType<NullableTypeSyntax>(parameters[0].Type);
            Assert.Equal(XsSyntaxKind.QMARK, nullable.QuestionToken.Kind());
            var pointer = Assert.IsType<PointerTypeSyntax>(parameters[1].Type);
            Assert.Equal(XsSyntaxKind.PTR, pointer.PtrKeyword.Kind());
            Assert.Equal("Nullable(INT)", TreeDump.Shape(parameters[0].Type));
            Assert.Equal("Pointer(BYTE)", TreeDump.Shape(parameters[1].Type));
        }

        [Fact]
        public void Return_MultiRank()
        {
            var tree = ParseClean("METHOD M() AS INT[,] CLASS C\r\nRETURN NULL\r\n", TestParser.VO);
            var method = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members.Single());
            var array = Assert.IsType<ArrayTypeSyntax>(method.ReturnType);
            var rank = array.RankSpecifiers.Single();
            Assert.Single(rank.Commas);
            Assert.Equal("ArrayType(INT)[,]", TreeDump.Shape(method.ReturnType));
        }

        [Fact]
        public void Property_NullableType()
        {
            // PROPERTY P AS DateTime? AUTO is the same type position; the single-line GET form is used here.
            var tree = ParseClean("CLASS C\r\nPROPERTY P AS DateTime? GET _p\r\nEND CLASS\r\n");
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            var property = Assert.IsType<PropertyDeclarationSyntax>(cls.Members.Single());
            Assert.IsType<NullableTypeSyntax>(property.Type);
        }

        [Fact]
        public void Inherit_GenericBase()
        {
            var tree = ParseClean("CLASS C INHERIT List<INT>\r\nEND CLASS\r\n");
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.IsType<GenericNameSyntax>(cls.BaseTypes.Single());
            Assert.Equal("Generic(List)<INT>", TreeDump.Shape(cls.BaseTypes.Single()));
        }

        [Fact]
        public void Expr_GenericCreation()
        {
            var declarator = LocalDeclarator("LOCAL l := List<INT>{} AS List<INT>");
            var creation = Assert.IsType<ObjectCreationExpressionSyntax>(declarator.Initializer);
            Assert.IsType<GenericNameSyntax>(creation.Type);
            Assert.Equal("ObjectCreation[Generic(List)<INT>, Args(0)]", TreeDump.Shape(declarator.Initializer));
            Assert.IsType<GenericNameSyntax>(declarator.Type);
        }

        [Fact]
        public void Expr_LessThanStaysComparison()
        {
            var tree = ParseClean("FUNCTION F() AS LOGIC\r\nRETURN a < b .AND. c > d\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            var ret = Assert.IsType<ReturnStatementSyntax>(function.Body.Statements.Single());
            Assert.Equal("Binary(.AND.)[Binary(<)[Name, Name], Binary(>)[Name, Name]]", TreeDump.Shape(ret.Expression));
            Assert.Equal(2, ret.Expression!.DescendantNodes().OfType<BinaryExpressionSyntax>().Count());
            Assert.Empty(ret.DescendantNodes().OfType<GenericNameSyntax>());
        }

        [Fact]
        public void AliasQualified_Global()
        {
            var declarator = LocalDeclarator("LOCAL x AS GLOBAL::System.String");
            // XSharp.g4 name: name '.' simpleName | aliasedName, so the alias is the leftmost part (Roslyn's shape too)
            var qualified = Assert.IsType<QualifiedNameSyntax>(declarator.Type);
            var alias = Assert.IsType<AliasQualifiedNameSyntax>(qualified.Left);
            Assert.Equal(XsSyntaxKind.AliasQualifiedName, alias.Kind());
            Assert.Equal(XsSyntaxKind.GLOBAL, alias.Alias.Kind());
            Assert.Equal(XsSyntaxKind.COLONCOLON, alias.ColonColonToken.Kind());
            Assert.IsType<IdentifierNameSyntax>(alias.Name);
            Assert.Equal("Qualified(AliasQualified(GLOBAL::Id(System)).Id(String))", TreeDump.Shape(declarator.Type));
        }

        [Fact]
        public void Property_AccessorAttributes_AreAttributeListsOfTheAccessor()
        {
            // The accessor's attribute lists (XSharp.g4 propertyLineAccessor: attributes? ...), not an array rank of the type
            var tree = Parse("CLASS C\r\nPROPERTY X AS LOGIC [NODEBUG] [INLINE] GET x\r\nEND CLASS\r\n");
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            var property = Assert.IsType<PropertyDeclarationSyntax>(cls.Members.Single());
            var type = Assert.IsType<PredefinedTypeSyntax>(property.Type);
            Assert.Equal(XsSyntaxKind.LOGIC, type.Keyword.Kind());
            Assert.Equal(new[] { "[NODEBUG]", "[INLINE]" }, property.LineAccessors.Single().AttributeLists.Select(l => TreeDump.Shape(l)));
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Expr_CallArguments_StayComparisons()
        {
            var ret = ReturnExpression("RETURN F(a < b, c > d)");
            var invocation = Assert.IsType<InvocationExpressionSyntax>(ret);
            Assert.Equal(new[] { "Binary(<)[Name, Name]", "Binary(>)[Name, Name]" }, invocation.Arguments.Select(a => TreeDump.Shape(a.Expression)));
            Assert.Empty(ret.DescendantNodes().OfType<GenericNameSyntax>());
        }

        [Fact]
        public void Expr_ShiftRight_StaysComparison()
        {
            var ret = ReturnExpression("RETURN a < b >> c");
            Assert.Equal("Binary(<)[Name, Binary(>>)[Name, Name]]", TreeDump.Shape(ret));
            Assert.Empty(ret.DescendantNodes().OfType<GenericNameSyntax>());
        }

        [Fact]
        public void Expr_NestedGenericCreation_TwoGreaterThan()
        {
            var declarator = LocalDeclarator("LOCAL d := Dictionary<STRING, List<INT>>{}");
            Assert.Equal("ObjectCreation[Generic(Dictionary)<STRING, Generic(List)<INT>>, Args(0)]", TreeDump.Shape(declarator.Initializer));
        }

        [Fact]
        public void Expr_GenericMemberAccess()
        {
            Assert.Equal("MemberAccess(.)[Generic(List)<INT>, Name]", TreeDump.Shape(ReturnExpression("RETURN List<INT>.Empty")));
        }

        [Fact]
        public void Expr_GenericInvocation()
        {
            Assert.Equal("Invocation[Generic(Foo)<INT>, Args(1)]", TreeDump.Shape(ReturnExpression("RETURN Foo<INT>(x)")));
        }

        private static ExpressionSyntax ReturnExpression(string returnLine)
        {
            var tree = ParseClean("FUNCTION F() AS OBJECT\r\n" + returnLine + "\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            return Assert.IsType<ReturnStatementSyntax>(function.Body.Statements.Single()).Expression!;
        }

        [Fact]
        public void Expr_QualifiedGenericCreation()
        {
            var declarator = LocalDeclarator("LOCAL l := System.Collections.Generic.List<INT>{}");
            var creation = Assert.IsType<ObjectCreationExpressionSyntax>(declarator.Initializer);
            var qualified = Assert.IsType<QualifiedNameSyntax>(creation.Type);
            Assert.IsType<GenericNameSyntax>(qualified.Right);
        }

        [Fact]
        public void Expr_TypeCheckAndCast_UseTypes()
        {
            var tree = ParseClean("FUNCTION F(o AS OBJECT) AS LOGIC\r\nLOCAL n := (INT) o AS INT\r\nRETURN o IS List<INT>\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            var cast = Assert.IsType<CastExpressionSyntax>(function.Body.DescendantNodes().OfType<VariableDeclaratorSyntax>().Single().Initializer);
            Assert.IsType<PredefinedTypeSyntax>(cast.Type);
            var ret = Assert.IsType<ReturnStatementSyntax>(function.Body.Statements[1]);
            var pattern = Assert.IsType<IsPatternExpressionSyntax>(ret.Expression);    // IS is a pattern, no longer a BinaryExpression
            Assert.IsType<GenericNameSyntax>(pattern.Type);
        }

        [Fact]
        public void Foreach_GenericType()
        {
            var tree = ParseClean("FUNCTION F(l AS List<List<INT>>) AS VOID\r\nFOREACH x AS List<INT> IN l\r\nNEXT\r\nRETURN\r\n");
            var foreachStatement = tree.Root.DescendantNodes().OfType<ForeachStatementSyntax>().Single();
            Assert.Equal("Generic(List)<INT>", TreeDump.Shape(foreachStatement.Type));
        }

        [Fact]
        public void Recovery_TruncatedTypes_InFunction_Terminate()
        {
            string[] samples =
            {
                "LOCAL x AS List<", "LOCAL x AS List<INT", "LOCAL x AS INT[", "LOCAL x AS INT[,", "LOCAL x AS ARRAY OF",
                "LOCAL x AS GLOBAL::", "LOCAL x AS Foo.", "LOCAL x AS Dictionary<STRING,", "LOCAL x := List<INT>{",
                "LOCAL x := List<", "RETURN a < b", "RETURN o IS List<",
            };
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                foreach (var sample in samples)
                {
                    var tree = Parse("FUNCTION F()\r\n" + sample, mode: mode);
                    Assert.True(tree.Root.DescendantTokens().Select(t => t.SpanStart).IsMonotonic());
                    tree.GetParseDiagnostics();
                }
            }
        }
    }
}
