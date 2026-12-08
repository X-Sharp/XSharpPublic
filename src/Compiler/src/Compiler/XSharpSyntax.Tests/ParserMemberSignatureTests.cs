//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Member signatures (XSharp.g4 signature, method, constructor, parameter, parameterDeclMods, nameDot): type parameters and
    /// WHERE clauses of methods and functions, explicit interface names, SELF / CONST / '...' parameters, '=&gt;' expression
    /// bodies and CONSTRUCTOR ... AS VOID, and what the IDE adapter makes of them.
    /// </summary>
    public class ParserMemberSignatureTests
    {
        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options);
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.DoesNotContain(tree.Root.DescendantTrivia(), t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
            return tree;
        }

        private static SyntaxList<MemberDeclarationSyntax> ClassMembers(XsSyntaxTree tree)
            => Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members;

        private static T InClass<T>(string member) where T : MemberDeclarationSyntax
            => Assert.IsType<T>(ClassMembers(ParseClean("CLASS C\r\n" + member + "\r\nEND CLASS\r\n")).Single());

        [Fact]
        public void GenericMethod_WithConstraints()
        {
            var method = InClass<MethodDeclarationSyntax>("METHOD GetValue<T>(key AS STRING) AS T WHERE T IS NEW()\r\nRETURN a < b");
            Assert.Equal("GetValue", method.Identifier.Text);
            Assert.Null(method.ExplicitInterface);
            var typeParameter = method.TypeParameterList!.Parameters.Single();
            Assert.Equal("T", typeParameter.Identifier.Text);
            Assert.Equal("key", method.ParameterList!.Parameters.Single().Identifier.Text);
            Assert.Equal("Id(T)", TreeDump.Shape(method.ReturnType));
            var clause = method.ConstraintClauses.Single();
            Assert.Equal("T", clause.Name.Identifier.Text);
            Assert.IsType<ConstructorConstraintSyntax>(clause.Constraints.Single());
            Assert.Null(method.ExpressionBody);
            // Review Focus 5: '<' in the body stays a comparison
            var ret = Assert.IsType<ReturnStatementSyntax>(method.Body.Statements.Single());
            Assert.Equal("Binary(<)[Name, Name]", TreeDump.Shape(ret.Expression));
        }

        [Fact]
        public void GenericMethod_NextToComparison_ReviewFocus5()
        {
            var tree = ParseClean("CLASS C\r\nMETHOD Foo<T>(x AS T) AS T WHERE T IS NEW()\r\nIF a < b .AND. c > d\r\nRETURN x\r\nENDIF\r\nRETURN x\r\n"
                + "METHOD Bar(a AS INT, b AS INT) AS LOGIC\r\nRETURN a < b\r\nEND CLASS\r\n");
            var members = ClassMembers(tree);
            var foo = Assert.IsType<MethodDeclarationSyntax>(members[0]);
            Assert.Equal("T", foo.TypeParameterList!.Parameters.Single().Identifier.Text);
            Assert.Equal("Id(T)", TreeDump.Shape(foo.ParameterList!.Parameters.Single().Type));
            var ifStatement = Assert.IsType<IfStatementSyntax>(foo.Body.Statements[0]);
            Assert.Equal("Binary(.AND.)[Binary(<)[Name, Name], Binary(>)[Name, Name]]", TreeDump.Shape(ifStatement.Condition));
            var bar = Assert.IsType<MethodDeclarationSyntax>(members[1]);
            Assert.Null(bar.TypeParameterList);
            Assert.Equal("Binary(<)[Name, Name]", TreeDump.Shape(Assert.IsType<ReturnStatementSyntax>(bar.Body.Statements.Single()).Expression));
        }

        [Fact]
        public void GenericFunction()
        {
            var tree = ParseClean("FUNCTION AEval<T>(a AS T[], b AS Action<T>) AS VOID WHERE T IS CLASS\r\nRETURN\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal("AEval", function.Identifier.Text);
            Assert.Equal("T", function.TypeParameterList!.Parameters.Single().Identifier.Text);
            var parameters = function.ParameterList!.Parameters;
            Assert.Equal(2, parameters.Count);
            Assert.Equal("ArrayType(Id(T))[]", TreeDump.Shape(parameters[0].Type));
            Assert.Equal("Generic(Action)<Id(T)>", TreeDump.Shape(parameters[1].Type));
            Assert.Equal("VOID", TreeDump.Shape(function.ReturnType));
            var constraint = Assert.IsType<ClassOrStructConstraintSyntax>(function.ConstraintClauses.Single().Constraints.Single());
            Assert.Equal(XsSyntaxKind.CLASS, constraint.Keyword.Kind());
        }

        [Fact]
        public void GenericFunction_ConstraintsBeforeCallingConvention()
        {
            var tree = ParseClean("FUNCTION F<T, U>(a AS T) AS U WHERE T IS NEW() WHERE U IS STRUCTURE, IFoo STRICT\r\nRETURN NULL\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(2, function.TypeParameterList!.Parameters.Count);
            Assert.Equal(2, function.ConstraintClauses.Count);
            Assert.Equal(2, function.ConstraintClauses[1].Constraints.Count);
            Assert.Equal(XsSyntaxKind.STRICT, function.CallingConvention.Kind());
        }

        [Fact]
        public void ExplicitInterface_Method()
        {
            var method = InClass<MethodDeclarationSyntax>("METHOD IEnumerable.GetEnumerator() AS IEnumerator\r\nRETURN NULL");
            Assert.Equal(XsSyntaxKind.ExplicitInterfaceSpecifier, method.ExplicitInterface!.Kind());
            Assert.Equal("Id(IEnumerable)", TreeDump.Shape(method.ExplicitInterface.Name));
            Assert.Equal(XsSyntaxKind.DOT, method.ExplicitInterface.DotToken.Kind());
            Assert.Equal("GetEnumerator", method.Identifier.Text);
            Assert.Empty(method.ParameterList!.Parameters);
            Assert.Equal("Id(IEnumerator)", TreeDump.Shape(method.ReturnType));
        }

        [Fact]
        public void ExplicitInterface_Generic()
        {
            var method = InClass<MethodDeclarationSyntax>("METHOD IEnumerable<T>.GetEnumerator() AS IEnumerator<T>\r\nRETURN NULL");
            Assert.Equal("Generic(IEnumerable)<Id(T)>", TreeDump.Shape(method.ExplicitInterface!.Name));
            Assert.Equal("GetEnumerator", method.Identifier.Text);
            Assert.Null(method.TypeParameterList);
            Assert.Equal("Generic(IEnumerator)<Id(T)>", TreeDump.Shape(method.ReturnType));
        }

        [Fact]
        public void ExplicitInterface_QualifiedAndGenericMethod()
        {
            var method = InClass<MethodDeclarationSyntax>("METHOD System.Collections.Generic.IComparer<T>.Compare<U>(a AS T, b AS T) AS INT\r\nRETURN 0");
            Assert.Equal("Qualified(Qualified(Qualified(Id(System).Id(Collections)).Id(Generic)).Generic(IComparer)<Id(T)>)",
                TreeDump.Shape(method.ExplicitInterface!.Name));
            Assert.Equal("Compare", method.Identifier.Text);
            Assert.Equal("U", method.TypeParameterList!.Parameters.Single().Identifier.Text);
        }

        [Fact]
        public void ExplicitInterface_Access()
        {
            var access = InClass<MethodDeclarationSyntax>("ACCESS IFoo.Bar AS INT\r\nRETURN 1");
            Assert.Equal(XsSyntaxKind.AccessDeclaration, access.Kind());
            Assert.Equal("Id(IFoo)", TreeDump.Shape(access.ExplicitInterface!.Name));
            Assert.Equal("Bar", access.Identifier.Text);
            Assert.Null(access.ParameterList);
            Assert.Equal("INT", TreeDump.Shape(access.ReturnType));
        }

        [Fact]
        public void Extension_SelfParameter()
        {
            var method = InClass<MethodDeclarationSyntax>("STATIC METHOD Ext(SELF s AS STRING, n AS INT) AS INT\r\nRETURN n");
            var parameters = method.ParameterList!.Parameters;
            Assert.Equal(XsSyntaxKind.SELF, parameters[0].SelfKeyword.Kind());
            Assert.Equal("s", parameters[0].Identifier.Text);
            Assert.Equal("STRING", TreeDump.Shape(parameters[0].Type));
            Assert.Equal(0, parameters[1].SelfKeyword.RawKind);
            Assert.Equal("n", parameters[1].Identifier.Text);
        }

        [Fact]
        public void Param_ConstAndParams()
        {
            var method = InClass<MethodDeclarationSyntax>("METHOD M(an PARAMS CONST INT[], b AS CONST LOGIC) AS VOID");
            var parameters = method.ParameterList!.Parameters;
            Assert.Equal(XsSyntaxKind.PARAMS, parameters[0].AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.CONST, parameters[0].ConstKeyword.Kind());
            Assert.Equal("ArrayType(INT)[]", TreeDump.Shape(parameters[0].Type));
            Assert.Equal(XsSyntaxKind.AS, parameters[1].AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.CONST, parameters[1].ConstKeyword.Kind());
            Assert.Equal("LOGIC", TreeDump.Shape(parameters[1].Type));
        }

        [Fact]
        public void Param_ConstAsTypeName_IsTheType()
        {
            // CONST is a soft keyword: without a type behind it, it is the type name (XSharp.g4 parameterDeclMods CONST? datatype)
            var method = InClass<MethodDeclarationSyntax>("METHOD M(a AS Const) AS VOID");
            var parameter = method.ParameterList!.Parameters.Single();
            Assert.Equal(0, parameter.ConstKeyword.RawKind);
            Assert.Equal("Id(Const)", TreeDump.Shape(parameter.Type));
        }

        [Fact]
        public void Param_Ellipsis()
        {
            var tree = ParseClean("FUNCTION F(n AS INT, ...) AS INT\r\nRETURN n\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            var parameters = function.ParameterList!.Parameters;
            Assert.Equal(2, parameters.Count);
            var ellipsis = parameters[1];
            Assert.Equal(XsSyntaxKind.ELLIPSIS, ellipsis.Identifier.Kind());
            Assert.Empty(ellipsis.AttributeLists);
            Assert.Equal(0, ellipsis.SelfKeyword.RawKind);
            Assert.Equal(0, ellipsis.AssignToken.RawKind);
            Assert.Null(ellipsis.DefaultValue);
            Assert.Equal(0, ellipsis.AsKeyword.RawKind);
            Assert.Equal(0, ellipsis.ConstKeyword.RawKind);
            Assert.Null(ellipsis.Type);
            Assert.Equal("INT", TreeDump.Shape(function.ReturnType));
        }

        [Fact]
        public void Constructor_AsVoid()
        {
            var constructor = InClass<ConstructorDeclarationSyntax>("CONSTRUCTOR(a AS INT) AS VOID");
            Assert.Equal("a", constructor.ParameterList!.Parameters.Single().Identifier.Text);
            Assert.Equal(XsSyntaxKind.AS, constructor.AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.VOID, constructor.VoidKeyword.Kind());
        }

        [Fact]
        public void Constructor_AsOtherType_IsSkipped()
        {
            // XSharp.g4 498 constructor allows AS VOID only: another type is a missing VOID and skipped tokens
            var tree = Parse("CLASS C\r\nCONSTRUCTOR() AS INT\r\nEND CLASS\r\n");
            var constructor = Assert.IsType<ConstructorDeclarationSyntax>(ClassMembers(tree).Single());
            Assert.True(constructor.VoidKeyword.IsMissing);
            Assert.Equal(new[] { "XS1003", "XS1073" }, tree.GetParseDiagnostics().Select(d => d.Id));
            Assert.Contains(constructor.Eos.LeadingTrivia, t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia && t.ToString() == "INT");
        }

        [Fact]
        public void ExpressionBodies()
        {
            var tree = ParseClean("CLASS C\r\nMETHOD FindForm() AS OBJECT => SELF\r\nMETHOD FindForm AS OBJECT => SELF\r\nCONSTRUCTOR() => Init()\r\nEND CLASS\r\n"
                + "FUNCTION F(a AS WORD) AS DWORD STRICT => (DWORD) a\r\n");
            var members = ClassMembers(tree);
            var first = Assert.IsType<MethodDeclarationSyntax>(members[0]);
            Assert.NotNull(first.ParameterList);
            AssertArrow(first.ExpressionBody, first.Body, "Name");
            var second = Assert.IsType<MethodDeclarationSyntax>(members[1]);
            Assert.Null(second.ParameterList);
            Assert.Equal("OBJECT", TreeDump.Shape(second.ReturnType));
            AssertArrow(second.ExpressionBody, second.Body, "Name");
            var constructor = Assert.IsType<ConstructorDeclarationSyntax>(members[2]);
            AssertArrow(constructor.ExpressionBody, constructor.Body, "Invocation[Name, Args(0)]");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal(XsSyntaxKind.STRICT, function.CallingConvention.Kind());
            AssertArrow(function.ExpressionBody, function.Body, "Cast[DWORD, Name]");
        }

        private static void AssertArrow(ArrowExpressionClauseSyntax? clause, StatementBlockSyntax body, string shape)
        {
            Assert.NotNull(clause);
            Assert.Equal(XsSyntaxKind.ArrowExpressionClause, clause!.Kind());
            Assert.Equal(XsSyntaxKind.UDCSEP, clause.ArrowToken.Kind());
            Assert.Equal(shape, TreeDump.Shape(clause.Expression));
            Assert.Empty(body.Statements);
        }

        [Fact]
        public void ExpressionBody_VoClassClause_FollowsTheBody()
        {
            // XSharp.g4 192 method: signature (ending with '=> expr') then CLASS id; 498 constructor: CLASS id then '=> expr'
            var tree = ParseClean("METHOD M() AS INT => 1 CLASS C\r\nCONSTRUCTOR() CLASS C => Init()\r\n", TestParser.VO);
            var method = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal("Literal", TreeDump.Shape(method.ExpressionBody!.Expression));
            Assert.Equal("C", method.ClassName.Text);
            Assert.True(method.ExpressionBody.Span.End <= method.ClassKeyword.SpanStart);
            var constructor = Assert.IsType<ConstructorDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal("C", constructor.ClassName.Text);
            Assert.True(constructor.ClassName.Span.End <= constructor.ExpressionBody!.SpanStart);
        }

        [Theory]
        [InlineData("METHOD IFoo.Bar() CLASS C")]
        [InlineData("METHOD M<T>() CLASS C")]
        [InlineData("ACCESS IFoo.Bar CLASS C")]
        [InlineData("ASSIGN IFoo<T>.Bar(v) CLASS C")]
        public void MemberWithDottedOrGenericName_EndsTheFunctionBody(string member)
        {
            var tree = ParseClean("FUNCTION F() AS INT\r\nRETURN 1\r\n" + member + "\r\nRETURN\r\n", TestParser.VO);
            Assert.Equal(2, tree.Root.Members.Count);
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Single(function.Body.Statements);
            Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members[1]);
        }

        [Theory]
        [InlineData("METHOD M<")]
        [InlineData("METHOD M<T")]
        [InlineData("METHOD M<T>() WHERE")]
        [InlineData("METHOD IFoo.")]
        [InlineData("METHOD IFoo.Bar(")]
        [InlineData("METHOD M(SELF")]
        [InlineData("METHOD M() =>")]
        [InlineData("CONSTRUCTOR() AS")]
        [InlineData("FUNCTION F(...,")]
        public void Truncated_RoundTripAndReportErrors(string src)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, mode: mode);
                Assert.NotEmpty(tree.GetParseDiagnostics());
            }
        }

        // ---- IDE adapter ----

        private static IdeEntity Entity(string src, string name, string dialect = "Core")
            => XsIdeAdapter.Build(src, "f.prg", new IdeOptions { Dialect = dialect }).Entities.Single(e => e.Name == name);

        [Fact]
        public void Adapter_GenericMethod_TypeParametersAndConstraints()
        {
            var e = Entity("CLASS C\r\nMETHOD GetValue<T, IN U>(key AS STRING) AS T WHERE T IS CLASS, NEW()\r\nRETURN NULL\r\nEND CLASS\r\n", "GetValue");
            Assert.Equal(new[] { "T", "IN U" }, e.TypeParameters);
            Assert.Equal(new[] { "WHERE T IS CLASS , NEW()" }, e.Constraints);
            Assert.Equal("T", e.TypeName);
        }

        [Fact]
        public void Adapter_ExplicitInterface_NameIsQualified()
        {
            var src = "CLASS C\r\nMETHOD IEnumerable.GetEnumerator() AS IEnumerator\r\nRETURN NULL\r\nACCESS IFoo.Bar AS INT\r\nRETURN 1\r\nEND CLASS\r\n";
            Assert.Equal("Method", Entity(src, "IEnumerable.GetEnumerator").Kind);
            Assert.Equal("Access", Entity(src, "IFoo.Bar").Kind);
        }

        [Fact]
        public void Adapter_Extension_SelfParameter()
        {
            var src = "CLASS C\r\nSTATIC METHOD Ext(SELF s AS STRING, n AS INT) AS INT\r\nRETURN n\r\nSTATIC METHOD Plain(s AS STRING) AS INT\r\nRETURN 1\r\nEND CLASS\r\n";
            var ext = Entity(src, "Ext");
            Assert.True(ext.IsExtension);
            Assert.Equal(new[] { "s", "n" }, ext.Parameters.Select(p => p.Name));
            Assert.False(Entity(src, "Plain").IsExtension);
        }

        [Fact]
        public void Adapter_SourceCode_KeepsExpressionBodyAndAsVoid()
        {
            var src = "CLASS C\r\nMETHOD FindForm() AS OBJECT => SELF\r\nCONSTRUCTOR(a AS INT) AS VOID\r\nEND CLASS\r\n";
            Assert.Equal("METHOD FindForm() AS OBJECT => SELF", Entity(src, "FindForm").SourceCode);
            Assert.Equal("CONSTRUCTOR(a AS INT) AS VOID", Entity(src, ".ctor").SourceCode);
        }
    }
}
