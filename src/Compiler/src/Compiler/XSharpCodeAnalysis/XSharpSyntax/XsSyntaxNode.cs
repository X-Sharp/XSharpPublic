//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Threading;
using Microsoft.CodeAnalysis;

namespace XSharp.Syntax
{
    /// <summary>
    /// Base class of the generated red (position aware, parent linked) X# nodes.
    /// Core members that the parser does not need throw <see cref="NotSupportedException"/>
    /// (listed in src/Compiler/src/Tools/XsSyntaxGenerator/FORK-NOTES.md).
    /// </summary>
    internal abstract class XsSyntaxNode : SyntaxNode
    {
        internal XsSyntaxNode(GreenNode green, SyntaxNode? parent, int position)
            : base(green, parent, position)
        {
        }

        public override string Language => "XSharp";

        public XsSyntaxKind Kind() => (XsSyntaxKind)RawKind;

        /// <summary>
        /// The tree that owns the node. A root that was created without a tree (for example from a green node in a test)
        /// gets a tree on first use, like Roslyn does; this needs the root to be a <see cref="CompilationUnitSyntax"/>.
        /// </summary>
        protected override SyntaxTree SyntaxTreeCore
        {
            get
            {
                SyntaxNode root = this;
                while (root.Parent != null)
                {
                    root = root.Parent;
                }
                if (root._syntaxTree != null)
                {
                    return root._syntaxTree;
                }
                if (root is CompilationUnitSyntax unit)
                {
                    var tree = XsSyntaxTree.CreateForDetachedRoot(unit);
                    Interlocked.CompareExchange(ref root._syntaxTree, tree, null);
                    return root._syntaxTree;
                }
                throw new InvalidOperationException("The node does not belong to an XsSyntaxTree and its root is not a CompilationUnitSyntax.");
            }
        }

        // ---- Not supported (tree mutation, normalization, equivalence) ----

        protected internal override SyntaxNode ReplaceCore<TNode>(
            IEnumerable<TNode>? nodes = null,
            Func<TNode, TNode, SyntaxNode>? computeReplacementNode = null,
            IEnumerable<SyntaxToken>? tokens = null,
            Func<SyntaxToken, SyntaxToken, SyntaxToken>? computeReplacementToken = null,
            IEnumerable<SyntaxTrivia>? trivia = null,
            Func<SyntaxTrivia, SyntaxTrivia, SyntaxTrivia>? computeReplacementTrivia = null)
            => throw new NotSupportedException();

        protected internal override SyntaxNode ReplaceNodeInListCore(SyntaxNode originalNode, IEnumerable<SyntaxNode> replacementNodes)
            => throw new NotSupportedException();

        protected internal override SyntaxNode InsertNodesInListCore(SyntaxNode nodeInList, IEnumerable<SyntaxNode> nodesToInsert, bool insertBefore)
            => throw new NotSupportedException();

        protected internal override SyntaxNode ReplaceTokenInListCore(SyntaxToken originalToken, IEnumerable<SyntaxToken> newTokens)
            => throw new NotSupportedException();

        protected internal override SyntaxNode InsertTokensInListCore(SyntaxToken originalToken, IEnumerable<SyntaxToken> newTokens, bool insertBefore)
            => throw new NotSupportedException();

        protected internal override SyntaxNode ReplaceTriviaInListCore(SyntaxTrivia originalTrivia, IEnumerable<SyntaxTrivia> newTrivia)
            => throw new NotSupportedException();

        protected internal override SyntaxNode InsertTriviaInListCore(SyntaxTrivia originalTrivia, IEnumerable<SyntaxTrivia> newTrivia, bool insertBefore)
            => throw new NotSupportedException();

        protected internal override SyntaxNode? RemoveNodesCore(IEnumerable<SyntaxNode> nodes, SyntaxRemoveOptions options)
            => throw new NotSupportedException();

        protected internal override SyntaxNode NormalizeWhitespaceCore(string indentation, string eol, bool elasticTrivia)
            => throw new NotSupportedException();

        protected override bool IsEquivalentToCore(SyntaxNode node, bool topLevel = false)
            => throw new NotSupportedException();
    }

    /// <summary>X# helpers for Core syntax types.</summary>
    internal static class XsSyntaxExtensions
    {
        public static XsSyntaxKind Kind(this SyntaxToken token) => (XsSyntaxKind)token.RawKind;

        public static XsSyntaxKind Kind(this SyntaxTrivia trivia) => (XsSyntaxKind)trivia.RawKind;
    }
}
