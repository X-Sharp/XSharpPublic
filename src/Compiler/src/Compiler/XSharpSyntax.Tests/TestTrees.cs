//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using CoreSyntax = LanguageService.CodeAnalysis.Syntax.InternalSyntax;
using G = XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Builds syntax trees from green nodes without a parser. The <see cref="GreenBuilder"/> walks the source text:
    /// every token it creates must be the next text in the source; whitespace before the token becomes leading trivia
    /// and whitespace after it (up to the next line break) becomes trailing trivia. Arguments are evaluated left to right,
    /// so nested factory calls consume the text in source order.
    /// </summary>
    internal static class TestTrees
    {
        /// <summary>
        /// Builds a tree for <paramref name="text"/>. When <paramref name="build"/> returns an expression or statement
        /// it is wrapped in a FUNCTION whose tokens are all missing (zero width), so the text of the tree is still
        /// exactly <paramref name="text"/>.
        /// </summary>
        public static XsSyntaxTree FromGreen(string text, Func<GreenBuilder, GreenNode> build)
        {
            var g = new GreenBuilder(text);
            var node = build(g);
            var root = node switch
            {
                G.CompilationUnitSyntax cu => cu,
                G.MemberDeclarationSyntax member => g.CompilationUnit(member),
                G.StatementSyntax statement => g.CompilationUnit(g.WrapInFunction(statement)),
                G.ExpressionSyntax expression => g.CompilationUnit(g.WrapInFunction(G.XsSyntaxFactory.ExpressionStatement(
                    GreenBuilder.SeparatedList<G.ExpressionSyntax>(expression), Missing(XsSyntaxKind.EOS)))),
                _ => throw new ArgumentException("Unsupported node " + node.GetType().Name),
            };
            Assert.Equal(text, root.ToFullString());
            return XsSyntaxTree.Create(root, SourceText.From(text), XSharpParseOptions.Default);
        }

        public static G.XsGreenToken Missing(XsSyntaxKind kind) => G.XsGreenToken.Missing(kind);
    }

    internal sealed class GreenBuilder
    {
        private readonly string _text;
        private int _pos;

        public GreenBuilder(string text)
        {
            _text = text;
        }

        public G.XsGreenToken Token(XsSyntaxKind kind, string text)
        {
            // the line break of an EOS token is its own text, not leading trivia
            var leading = Whitespace(stopAtNewLine: kind == XsSyntaxKind.EOS);
            if (string.CompareOrdinal(_text, _pos, text, 0, text.Length) != 0)
            {
                throw new InvalidOperationException($"Expected '{text}' at position {_pos} of '{_text}'");
            }
            _pos += text.Length;
            var trailing = kind == XsSyntaxKind.EOS ? null : Whitespace(stopAtNewLine: true);
            return new G.XsGreenToken(kind, text, leading, trailing);
        }

        public G.LiteralExpressionSyntax Literal(string text)
        {
            var kind = text.StartsWith("\"", StringComparison.Ordinal) ? XsSyntaxKind.STRING_CONST : XsSyntaxKind.INT_CONST;
            return G.XsSyntaxFactory.LiteralExpression(Token(kind, text));
        }

        public G.NameExpressionSyntax Name(string text) => G.XsSyntaxFactory.NameExpression(Token(XsSyntaxKind.ID, text));

        public G.BinaryExpressionSyntax BinaryExpression(G.ExpressionSyntax left, G.XsGreenToken operatorToken, G.ExpressionSyntax right)
            => G.XsSyntaxFactory.BinaryExpression(left, operatorToken, right);

        public G.XsGreenToken Eos() => Token(XsSyntaxKind.EOS, "\r\n");

        public static CoreSyntax.SyntaxList<T> List<T>(params T[] items) where T : GreenNode
        {
            var builder = CoreSyntax.SyntaxListBuilder<T>.Create();
            foreach (var item in items)
            {
                builder.Add(item);
            }
            return builder.ToList();
        }

        /// <summary>Items and separators alternate: node, separator, node, ...</summary>
        public static CoreSyntax.SeparatedSyntaxList<T> SeparatedList<T>(params GreenNode[] nodesAndSeparators) where T : GreenNode
        {
            var builder = CoreSyntax.SeparatedSyntaxListBuilder<T>.Create();
            for (int i = 0; i < nodesAndSeparators.Length; i++)
            {
                if (i % 2 == 0)
                {
                    builder.Add((T)nodesAndSeparators[i]);
                }
                else
                {
                    builder.AddSeparator(nodesAndSeparators[i]);
                }
            }
            return builder.ToList();
        }

        public G.FunctionDeclarationSyntax WrapInFunction(G.StatementSyntax statement)
            => G.XsSyntaxFactory.FunctionDeclaration(
                XsSyntaxKind.FunctionDeclaration,
                default,
                default,
                null,
                TestTrees.Missing(XsSyntaxKind.FUNCTION),
                TestTrees.Missing(XsSyntaxKind.ID),
                null, null, null, null, default, null, null, null,
                null, null, null, null,
                TestTrees.Missing(XsSyntaxKind.EOS),
                G.XsSyntaxFactory.StatementBlock(List(statement)),
                null);

        /// <summary>Creates the compilation unit; the rest of the source text becomes leading trivia of the end-of-file token.</summary>
        public G.CompilationUnitSyntax CompilationUnit(params G.MemberDeclarationSyntax[] members)
        {
            var leading = Whitespace(stopAtNewLine: false);
            if (_pos != _text.Length)
            {
                throw new InvalidOperationException($"Unconsumed text at position {_pos} of '{_text}'");
            }
            var eof = new G.XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, leading, null);
            return G.XsSyntaxFactory.CompilationUnit(List(members), eof);
        }

        private GreenNode? Whitespace(bool stopAtNewLine)
        {
            var trivia = new List<GreenNode>();
            while (_pos < _text.Length)
            {
                int start = _pos;
                if (_text[_pos] == '\r' || _text[_pos] == '\n')
                {
                    if (stopAtNewLine)
                    {
                        break;
                    }
                    while (_pos < _text.Length && (_text[_pos] == '\r' || _text[_pos] == '\n'))
                    {
                        _pos++;
                    }
                    trivia.Add(new G.XsGreenTrivia(XsSyntaxKind.EndOfLineTrivia, _text.Substring(start, _pos - start)));
                }
                else if (_text[_pos] == ' ' || _text[_pos] == '\t')
                {
                    while (_pos < _text.Length && (_text[_pos] == ' ' || _text[_pos] == '\t'))
                    {
                        _pos++;
                    }
                    trivia.Add(new G.XsGreenTrivia(XsSyntaxKind.WhitespaceTrivia, _text.Substring(start, _pos - start)));
                }
                else
                {
                    break;
                }
            }
            return trivia.Count switch
            {
                0 => null,
                1 => trivia[0],
                _ => List(trivia.ToArray()).Node,
            };
        }
    }
}
