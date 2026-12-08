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
using static XSharp.Syntax.Tests.TestParser;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The trees of the four constructs that a one-off oracle run over an external VO code base found unparsed
    /// (the verdicts are in OracleTests.ExternalCodeBaseSplits_AgreeWithAntlr): DECLARE ACCESS / ASSIGN / METHOD, anonymous methods,
    /// a named tuple type in default(...) and a class variable named like a modifier keyword. Both parse modes.
    /// </summary>
    public class ParserExternalCodeBaseTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        private static XsSyntaxTree ParseClean(string src, XsParseMode mode, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options ?? VO, mode);
            Assert.True(!tree.GetParseDiagnostics().Any(), mode + ": " + string.Join("; ", tree.GetParseDiagnostics().Select(d => d.Id + " " + d.GetMessage())));
            return tree;
        }

        private static TypeDeclarationSyntax SingleType(XsSyntaxTree tree) => Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());

        private static AnonymousMethodExpressionSyntax SingleAnonymousMethod(XsSyntaxTree tree)
            => tree.Root.DescendantNodes().OfType<AnonymousMethodExpressionSyntax>().Single();

        // ---- DECLARE ACCESS | ASSIGN | METHOD ----

        [Fact]
        public void Declare_IsAMemberOfTheClass()
        {
            foreach (var mode in Modes)
            {
                var type = SingleType(ParseClean("CLASS Foo\r\n    EXPORT n AS DWORD\r\nDECLARE ACCESS cA, cB\r\nDECLARE ASSIGN cA\r\nDECLARE METHOD DoIt\r\nEND CLASS\r\n", mode));
                Assert.IsType<FieldDeclarationSyntax>(type.Members[0]);
                var declares = type.Members.Skip(1).Select(m => Assert.IsType<VoDeclareDeclarationSyntax>(m)).ToList();
                Assert.Equal(new[] { XsSyntaxKind.ACCESS, XsSyntaxKind.ASSIGN, XsSyntaxKind.METHOD }, declares.Select(d => d.Keyword.Kind()));
                Assert.Equal(new[] { "cA", ",", "cB" }, declares[0].Tokens.Select(t => t.Text));
                Assert.Equal(XsSyntaxKind.VoDeclareDeclaration, declares[0].Kind());
                Assert.False(type.End!.EndKeyword.IsMissing);
            }
        }

        [Fact]
        public void Declare_AbbreviatedKeyword_BeforeClassVariables()
        {
            // the VO abbreviation of ACCESS, a trailing comment, and class variables behind the DECLARE line
            foreach (var mode in Modes)
            {
                var type = SingleType(ParseClean("CLASS Foo\r\ndeclare acces cA // comment\r\n    EXPORT n AS DWORD\r\nEND CLASS\r\n", mode));
                var declare = Assert.IsType<VoDeclareDeclarationSyntax>(type.Members[0]);
                Assert.Equal(XsSyntaxKind.ACCESS, declare.Keyword.Kind());
                Assert.Equal("acces", declare.Keyword.Text);
                Assert.Equal("cA", declare.Tokens.Single().Text);
                Assert.IsType<FieldDeclarationSyntax>(type.Members[1]);
            }
        }

        [Fact]
        public void Declare_OutsideAClass_StaysSkipped()
        {
            // XSharp.g4 vodeclare is a classmember only: at file level ANTLR rejects the line, so it stays a skipped entity
            var tree = Parse("DECLARE ACCESS cA\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n", VO, XsParseMode.Compiler);
            Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[0]);
            Assert.NotEmpty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Declare_WithoutName_ReportsTheMissingName()
        {
            var tree = Parse("CLASS Foo\r\nDECLARE METHOD\r\nEND CLASS\r\n", VO, XsParseMode.Compiler);
            var declare = Assert.IsType<VoDeclareDeclarationSyntax>(SingleType(tree).Members.Single());
            Assert.True(declare.Tokens.Single().IsMissing);
            Assert.NotEmpty(tree.GetParseDiagnostics());
        }

        // ---- anonymous methods ----

        [Fact]
        public void AnonymousMethod_TypedParameters_OneExpression()
        {
            foreach (var mode in Modes)
            {
                var anonymous = SingleAnonymousMethod(ParseClean("FUNCTION F() AS VOID\r\n    h := delegate (s AS OBJECT, e AS System.EventArgs) { Foo(s) }\r\n    RETURN\r\n", mode));
                Assert.Equal(XsSyntaxKind.AnonymousMethodExpression, anonymous.Kind());
                Assert.Equal(XsSyntaxKind.None, anonymous.AsyncKeyword.Kind());
                Assert.Equal(XsSyntaxKind.DELEGATE, anonymous.DelegateKeyword.Kind());
                Assert.Equal(XsSyntaxKind.LPAREN, anonymous.OpenParenToken.Kind());
                Assert.Equal(new[] { "s", "e" }, anonymous.Parameters.Select(p => p.Identifier.Text));
                Assert.All(anonymous.Parameters, p => Assert.Equal(XsSyntaxKind.AS, p.AsKeyword.Kind()));
                Assert.Equal("Qualified(Id(System).Id(EventArgs))", TreeDump.Shape(anonymous.Parameters[1].Type!));
                Assert.Equal(XsSyntaxKind.RPAREN, anonymous.CloseParenToken.Kind());
                Assert.Null(anonymous.Block);
                Assert.Equal("AnonymousMethod[Params(2), Invocation[Name, Args(1)]]", TreeDump.Shape(anonymous));
            }
        }

        [Theory]
        [InlineData("delegate { Foo() }", 0, false)]
        [InlineData("delegate () { Foo() }", 0, true)]
        [InlineData("delegate (_ AS OBJECT) { Foo(1) }", 1, true)]
        [InlineData("delegate (x REF INT) { x }", 1, true)]
        public void AnonymousMethod_Heads(string expression, int parameters, bool parens)
        {
            foreach (var mode in Modes)
            {
                var anonymous = SingleAnonymousMethod(ParseClean("FUNCTION F() AS VOID\r\n    VAR h := " + expression + "\r\n    RETURN\r\n", mode));
                Assert.Equal(parameters, anonymous.Parameters.Count);
                Assert.Equal(parens ? XsSyntaxKind.LPAREN : XsSyntaxKind.None, anonymous.OpenParenToken.Kind());
            }
        }

        [Fact]
        public void AnonymousMethod_Async()
        {
            var anonymous = SingleAnonymousMethod(ParseClean("FUNCTION F() AS VOID\r\n    VAR h := async delegate (s AS OBJECT) { Foo(s) }\r\n    RETURN\r\n", XsParseMode.Compiler));
            Assert.Equal(XsSyntaxKind.ASYNC, anonymous.AsyncKeyword.Kind());
        }

        [Fact]
        public void AnonymousMethod_BlockBody_AsArgument()
        {
            // the line ends behind the '{': a statement block up to the '}' at the start of a line, then the ')' of the call
            foreach (var mode in Modes)
            {
                var tree = ParseClean("FUNCTION F(o AS OBJECT) AS VOID\r\n    o:ContinueWith(delegate (t AS OBJECT) {\r\n        ? t\r\n        RETURN\r\n    })\r\n    ? 2\r\nRETURN\r\n", mode);
                var anonymous = SingleAnonymousMethod(tree);
                Assert.Equal("AnonymousMethod[Params(1), Block(QoutStatement | ReturnStatement)]", TreeDump.Shape(anonymous));
                var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(3, function.Body.Statements.Count);
            }
        }

        [Fact]
        public void DelegateAsName_StaysAName()
        {
            // keywordsoft: delegate(x) calls a function named delegate, delegate:Foo() is a member access on a variable
            Assert.IsType<InvocationExpressionSyntax>(ParseExpr("delegate(x)"));
            Assert.IsType<InvocationExpressionSyntax>(ParseExpr("delegate:Foo()"));
            Assert.IsType<InvocationExpressionSyntax>(ParseExpr("delegate()"));
        }

        [Fact]
        public void AnonymousMethod_UntypedParameterBehindTyped_IsReported()
        {
            // explicitAnonymousFunctionParameter needs a type: b gets a missing AS, as ANTLR reports there
            var tree = Parse("FUNCTION F() AS VOID\r\n    VAR h := delegate (a AS INT, b) { a }\r\n    RETURN\r\n", VO, XsParseMode.Compiler);
            Assert.True(SingleAnonymousMethod(tree).Parameters[1].AsKeyword.IsMissing);
            Assert.NotEmpty(tree.GetParseDiagnostics());
        }

        // ---- a named tuple type in default(...) ----

        [Fact]
        public void Default_NamedTupleType()
        {
            foreach (var mode in Modes)
            {
                var tree = ParseClean("FUNCTION F() AS VOID\r\n    t := default(tuple(A AS INT, B AS STRING))\r\n    RETURN\r\n", mode);
                var invocation = tree.Root.DescendantNodes().OfType<InvocationExpressionSyntax>().Single();
                var tuple = Assert.IsType<TupleTypeSyntax>(invocation.Arguments.Single().Expression);
                Assert.Equal("TupleType(A AS INT, B AS STRING)", TreeDump.Shape(tuple));
            }
        }

        // ---- a class variable named like a modifier keyword ----

        [Theory]
        [InlineData("PUBLIC STATIC INITONLY abstract := 1 AS INT", 3, "abstract")]
        [InlineData("EXPORT sealed AS INT", 1, "sealed")]
        [InlineData("PROTECT virtual, partial AS LOGIC", 1, "virtual")]
        public void Field_NamedLikeAModifier(string member, int modifiers, string name)
        {
            foreach (var mode in Modes)
            {
                var field = Assert.IsType<FieldDeclarationSyntax>(SingleType(ParseClean("CLASS Foo\r\n    " + member + "\r\nEND CLASS\r\n", mode)).Members.Single());
                Assert.Equal(modifiers, field.Modifiers.Count);
                Assert.Equal(name, field.Declarators[0].Identifier.Text);
            }
        }

        [Fact]
        public void ModifierKeywords_StillModifiers()
        {
            // the modifier before a member keyword or a name is still a modifier
            var type = SingleType(ParseClean("CLASS Foo\r\n    ABSTRACT METHOD M() AS VOID\r\n    PUBLIC VIRTUAL PROPERTY P AS INT AUTO\r\n    EXPORT STATIC n AS INT\r\nEND CLASS\r\n", XsParseMode.Compiler));
            Assert.Equal(XsSyntaxKind.ABSTRACT, Assert.IsType<MethodDeclarationSyntax>(type.Members[0]).Modifiers.Single().Kind());
            Assert.Equal(2, Assert.IsType<PropertyDeclarationSyntax>(type.Members[1]).Modifiers.Count);
            var field = Assert.IsType<FieldDeclarationSyntax>(type.Members[2]);
            Assert.Equal(2, field.Modifiers.Count);
            Assert.Equal("n", field.Declarators[0].Identifier.Text);
        }
    }
}
