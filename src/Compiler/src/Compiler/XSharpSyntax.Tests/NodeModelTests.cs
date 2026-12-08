//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using G = XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Tests
{
    public class NodeModelTests
    {
        [Fact]
        public void Factory_Binary_ToFullString_AndParents()
        {
            var tree = TestTrees.FromGreen("1 + 2", g => g.BinaryExpression(g.Literal("1"), g.Token(XsSyntaxKind.PLUS, "+"), g.Literal("2")));
            var bin = (BinaryExpressionSyntax)tree.Root.DescendantNodes().OfType<BinaryExpressionSyntax>().Single();
            Assert.Equal("1 + 2", bin.ToFullString());
            Assert.Same(bin, bin.Right.Parent);
            Assert.Equal(4, bin.Right.SpanStart);
        }

        [Fact]
        public void Binary_TokenAndKinds()
        {
            var tree = TestTrees.FromGreen("1 + 2", g => g.BinaryExpression(g.Literal("1"), g.Token(XsSyntaxKind.PLUS, "+"), g.Literal("2")));
            var bin = tree.Root.DescendantNodes().OfType<BinaryExpressionSyntax>().Single();
            Assert.Equal(XsSyntaxKind.BinaryExpression, bin.Kind());
            Assert.Equal(XsSyntaxKind.PLUS, bin.OperatorToken.Kind());
            Assert.Equal("+", bin.OperatorToken.Text);
            Assert.Equal(2, bin.OperatorToken.SpanStart);
            Assert.Equal(XsSyntaxKind.LiteralExpression, bin.Left.Kind());
            Assert.Equal("1", ((LiteralExpressionSyntax)bin.Left).Token.Text);
            Assert.Equal("XSharp", bin.Language);
            Assert.Same(tree, bin.SyntaxTree);
        }

        [Fact]
        public void CompilationUnit_Members_Function()
        {
            const string text = "FUNCTION Foo()\r\nRETURN 1\r\n";
            var tree = TestTrees.FromGreen(text, g =>
            {
                var keyword = g.Token(XsSyntaxKind.FUNCTION, "FUNCTION");
                var name = g.Token(XsSyntaxKind.ID, "Foo");
                var parameters = G.XsSyntaxFactory.ParameterList(g.Token(XsSyntaxKind.LPAREN, "("), default, g.Token(XsSyntaxKind.RPAREN, ")"));
                var eos = g.Eos();
                var ret = G.XsSyntaxFactory.ReturnStatement(g.Token(XsSyntaxKind.RETURN, "RETURN"), g.Literal("1"), g.Eos());
                var body = G.XsSyntaxFactory.StatementBlock(GreenBuilder.List<G.StatementSyntax>(ret));
                return G.XsSyntaxFactory.FunctionDeclaration(XsSyntaxKind.FunctionDeclaration, default, default, null, keyword, name, null, parameters, null, null, default, null, null, null, null, null, null, null, eos, body, null);
            });
            Assert.Equal(text, tree.Root.ToFullString());
            Assert.Equal(text.Length, tree.Length);
            Assert.Same(tree.Root, tree.GetRoot());
            Assert.Single(tree.Root.Members);
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(XsSyntaxKind.FunctionDeclaration, function.Kind());
            Assert.Equal("Foo", function.Identifier.Text);
            Assert.NotNull(function.ParameterList);
            Assert.Empty(function.ParameterList!.Parameters);
            Assert.Null(function.ReturnType);
            Assert.Null(function.End);
            var ret = Assert.IsType<ReturnStatementSyntax>(function.Body.Statements.Single());
            Assert.Equal("1", ret.Expression!.ToString());
            Assert.Equal(text.IndexOf("RETURN", StringComparison.Ordinal), ret.SpanStart);
            Assert.Equal(XsSyntaxKind.EndOfFileToken, tree.Root.EndOfFileToken.Kind());
            Assert.Same(tree, function.SyntaxTree);
        }

        [Fact]
        public void DetachedRoot_GetsTreeOnDemand()
        {
            var g = new GreenBuilder("1");
            var green = g.CompilationUnit(g.WrapInFunction(G.XsSyntaxFactory.ExpressionStatement(GreenBuilder.SeparatedList<G.ExpressionSyntax>(g.Literal("1")),
                TestTrees.Missing(XsSyntaxKind.EOS))));
            var root = (CompilationUnitSyntax)green.CreateRed();
            var literal = root.DescendantNodes().OfType<LiteralExpressionSyntax>().Single();
            var tree = Assert.IsType<XsSyntaxTree>(literal.SyntaxTree);
            Assert.Same(root, tree.Root);
            Assert.Same(tree, root.SyntaxTree);
            Assert.Equal("1", tree.GetText().ToString());
        }

        [Fact]
        public void SeparatedList_Parameters()
        {
            const string text = "(a, b)";
            var tree = TestTrees.FromGreen(text, g =>
            {
                var open = g.Token(XsSyntaxKind.LPAREN, "(");
                var a = G.XsSyntaxFactory.Parameter(default, null, g.Token(XsSyntaxKind.ID, "a"), null, null, null, null, null);
                var comma = g.Token(XsSyntaxKind.COMMA, ",");
                var b = G.XsSyntaxFactory.Parameter(default, null, g.Token(XsSyntaxKind.ID, "b"), null, null, null, null, null);
                var list = G.XsSyntaxFactory.ParameterList(open, GreenBuilder.SeparatedList<G.ParameterSyntax>(a, comma, b), g.Token(XsSyntaxKind.RPAREN, ")"));
                var function = G.XsSyntaxFactory.FunctionDeclaration(XsSyntaxKind.ProcedureDeclaration, default, default, null,
                    TestTrees.Missing(XsSyntaxKind.PROCEDURE), TestTrees.Missing(XsSyntaxKind.ID), null, list, null, null, default, null, null, null,
                    null, null, null, null, TestTrees.Missing(XsSyntaxKind.EOS), G.XsSyntaxFactory.StatementBlock(default), null);
                return function;
            });
            var parameters = tree.Root.DescendantNodes().OfType<ParameterListSyntax>().Single().Parameters;
            Assert.Equal(2, parameters.Count);
            Assert.Equal(new[] { "a", "b" }, parameters.Select(p => p.Identifier.Text));
            Assert.Equal(XsSyntaxKind.COMMA, parameters.GetSeparator(0).Kind());
            Assert.Equal(4, parameters[1].SpanStart);
        }

        [Fact]
        public void TokenList_SkippedEntity()
        {
            const string text = "foo bar\r\n";
            var tree = TestTrees.FromGreen(text, g =>
                G.XsSyntaxFactory.SkippedEntity(GreenBuilder.List(g.Token(XsSyntaxKind.ID, "foo"), g.Token(XsSyntaxKind.ID, "bar"), g.Eos())));
            var skipped = Assert.IsType<SkippedEntitySyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "foo", "bar", "\r\n" }, skipped.Tokens.Select(t => t.Text));
            Assert.Equal(text, skipped.ToFullString());
        }

        [Fact]
        public void NodeModel_UnparsedStatements_RoundTrips()
        {
            const string text = "? x // note\r\n";
            // the tokens carry their trivia by hand: the GreenBuilder does not build comment trivia
            var question = new G.XsGreenToken(XsSyntaxKind.QMARK, "?", null, new G.XsGreenTrivia(XsSyntaxKind.WhitespaceTrivia, " "));
            var x = new G.XsGreenToken(XsSyntaxKind.ID, "x", null, new G.XsGreenTrivia(XsSyntaxKind.WhitespaceTrivia, " "));
            var eos = new G.XsGreenToken(XsSyntaxKind.EOS, "\r\n", new G.XsGreenTrivia(XsSyntaxKind.SingleLineCommentTrivia, "// note"), null);
            var unparsed = G.XsSyntaxFactory.UnparsedStatements(GreenBuilder.List(question, x, eos));
            var function = new GreenBuilder(string.Empty).WrapInFunction(unparsed);
            var eof = new G.XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, null, null);
            var root = G.XsSyntaxFactory.CompilationUnit(GreenBuilder.List<G.MemberDeclarationSyntax>(function), eof);
            Assert.Equal(text, root.ToFullString());
            var tree = XsSyntaxTree.Create(root, SourceText.From(text), XSharpParseOptions.Default);

            var node = tree.Root.DescendantNodes().OfType<UnparsedStatementsSyntax>().Single();
            Assert.IsAssignableFrom<StatementSyntax>(node);
            Assert.Equal(XsSyntaxKind.UnparsedStatements, node.Kind());
            Assert.Equal(3, node.Tokens.Count);
            Assert.Equal(new[] { "?", "x", "\r\n" }, node.Tokens.Select(t => t.Text));
            Assert.Equal(text, node.ToFullString());
            Assert.Equal(text, tree.Root.ToFullString());
        }

        [Fact]
        public void MultiKindNode_RejectsWrongKind()
        {
            Assert.Throws<ArgumentException>(() => G.XsSyntaxFactory.MethodDeclaration(XsSyntaxKind.ClassDeclaration, default, default,
                TestTrees.Missing(XsSyntaxKind.METHOD), null, TestTrees.Missing(XsSyntaxKind.ID), null, null, null, null, default, null, null, null, null,
                null, null, null, null, TestTrees.Missing(XsSyntaxKind.EOS), G.XsSyntaxFactory.StatementBlock(default), null));
            var access = G.XsSyntaxFactory.MethodDeclaration(XsSyntaxKind.AccessDeclaration, default, default,
                TestTrees.Missing(XsSyntaxKind.ACCESS), null, TestTrees.Missing(XsSyntaxKind.ID), null, null, null, null, default, null, null, null, null,
                null, null, null, null, TestTrees.Missing(XsSyntaxKind.EOS), G.XsSyntaxFactory.StatementBlock(default), null);
            Assert.Equal(XsSyntaxKind.AccessDeclaration, access.Kind);
            Assert.Equal("AccessDeclaration", access.KindText);
        }

        [Fact]
        public void NodeKinds_StartAt1000_AndDoNotOverlapTokens()
        {
            var nodeTypes = typeof(XsSyntaxNode).Assembly.GetTypes()
                .Where(t => t.Namespace == "XSharp.Syntax" && !t.IsAbstract && typeof(XsSyntaxNode).IsAssignableFrom(t))
                .ToList();
            Assert.True(nodeTypes.Count >= 30, "expected the generated red node classes");
            foreach (var name in new[] { "CompilationUnit", "FunctionDeclaration", "ProcedureDeclaration", "ClassDeclaration",
                "MethodDeclaration", "AccessDeclaration", "AssignDeclaration", "ConstructorDeclaration", "PropertyDeclaration",
                "ParameterList", "Parameter", "StatementBlock", "LocalDeclarationStatement", "ExpressionStatement", "ReturnStatement",
                "IfStatement", "DoWhileStatement", "ForStatement", "ForeachStatement", "DoCaseStatement", "LiteralExpression",
                "NameExpression", "BinaryExpression", "UnaryExpression", "AssignmentExpression", "InvocationExpression",
                "DotMemberAccessExpression", "ColonMemberAccessExpression", "ElementAccessExpression", "ParenthesizedExpression",
                "CodeblockExpression", "UdcStatement", "SkippedEntity" })
            {
                var kind = (XsSyntaxKind)Enum.Parse(typeof(XsSyntaxKind), name);
                Assert.True((int)kind > (int)XsSyntaxKind.FirstNodeKind, name);
            }
        }
    }
}
