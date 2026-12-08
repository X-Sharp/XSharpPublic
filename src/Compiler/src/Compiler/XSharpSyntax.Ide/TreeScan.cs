//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;

namespace XSharp.Syntax.Ide
{
    /// <summary>A trivia the adapter reads: its kind and its full span (the text is <c>tree.Text</c> over that span).</summary>
    internal readonly struct ScannedTrivia
    {
        public ScannedTrivia(XsSyntaxKind kind, int start, int end)
        {
            Kind = kind;
            Start = start;
            End = end;
        }

        public XsSyntaxKind Kind { get; }

        /// <summary><c>FullSpan.Start</c>: SpanStart throws for the new tree's trivia, and a trivia has no trivia of its own.</summary>
        public int Start { get; }

        /// <summary><c>FullSpan.End</c>.</summary>
        public int End { get; }
    }

    /// <summary>
    /// One pass over the trivia of a tree: the preprocessor lines, skipped tokens, command text, disabled text and comments
    /// that the pseudo-entity, block and comment builders read, in document order. The tokens of an item are lexed on first use
    /// (<see cref="SourceLexer"/>) and cached, so the builders share one lexer run per trivia.
    /// </summary>
    internal sealed class TreeScan
    {
        private readonly XsSyntaxTree _tree;
        private readonly List<ScannedTrivia> _items;
        private readonly List<LexedToken>[] _tokens;

        private TreeScan(XsSyntaxTree tree, List<ScannedTrivia> items)
        {
            _tree = tree;
            _items = items;
            _tokens = new List<LexedToken>[items.Count];
        }

        /// <summary>Scans the trivia of <c>tree.Root.DescendantTrivia()</c> once.</summary>
        public static TreeScan Of(XsSyntaxTree tree)
            => new TreeScan(tree, Collect(tree.Root.Green, tree.Root.Position, excludeMembers: false));

        /// <summary>
        /// Scans the trivia of one member: <c>node.DescendantTrivia()</c>, without the members of a container
        /// when <paramref name="excludeMembers"/> is set (they have fragments of their own).
        /// </summary>
        public static TreeScan Of(XsSyntaxTree tree, SyntaxNode node, bool excludeMembers)
            => new TreeScan(tree, Collect(node.Green, node.Position, excludeMembers));

        /// <summary>
        /// The trivia of <paramref name="root"/> in document order, read from the green nodes: a walk of the red tree
        /// (DescendantTrivia) creates a red node for every node of the file, member bodies included, only to find the few
        /// comments and preprocessor lines (40% of the adapter). The walk keeps its own stack, as an operator chain
        /// nests one node per operand. With <paramref name="excludeMembers"/> the member declarations below the root
        /// are not entered.
        /// </summary>
        private static List<ScannedTrivia> Collect(GreenNode root, int position, bool excludeMembers)
        {
            var items = new List<ScannedTrivia>();
            var stack = new Stack<(GreenNode Node, int Position)>();
            stack.Push((root, position));
            while (stack.Count > 0)
            {
                var (node, start) = stack.Pop();
                if (node.IsToken)
                {
                    int afterLeading = AddTrivia(items, node.GetLeadingTriviaCore(), start);
                    AddTrivia(items, node.GetTrailingTriviaCore(), afterLeading + node.Width);
                    continue;
                }
                if (excludeMembers && node != root && node is InternalSyntax.MemberDeclarationSyntax)
                {
                    continue;
                }
                // the children go on the stack last to first, so the first child comes off first
                int count = node.SlotCount;
                int end = start + node.FullWidth;
                for (int i = count - 1; i >= 0; i--)
                {
                    var child = node.GetSlot(i);
                    if (child != null)
                    {
                        end -= child.FullWidth;
                        stack.Push((child, end));
                    }
                }
            }
            return items;
        }

        /// <summary>Adds the scanned kinds of a trivia list (or of a single trivia) at <paramref name="position"/>; returns its end.</summary>
        private static int AddTrivia(List<ScannedTrivia> items, GreenNode trivia, int position)
        {
            if (trivia == null)
            {
                return position;
            }
            if (!trivia.IsList)
            {
                Add(items, trivia, position);
                return position + trivia.FullWidth;
            }
            for (int i = 0; i < trivia.SlotCount; i++)
            {
                var item = trivia.GetSlot(i);
                if (item != null)
                {
                    Add(items, item, position);
                    position += item.FullWidth;
                }
            }
            return position;
        }

        private static void Add(List<ScannedTrivia> items, GreenNode trivia, int position)
        {
            var kind = (XsSyntaxKind)trivia.RawKind;
            switch (kind)
            {
                case XsSyntaxKind.PreprocessorLineTrivia:
                case XsSyntaxKind.SkippedTokensTrivia:
                case XsSyntaxKind.NestingTooDeepTrivia:     // skipped text, as SkippedTokensTrivia
                case XsSyntaxKind.CommandTextTrivia:
                case XsSyntaxKind.DisabledTextTrivia:
                case XsSyntaxKind.SingleLineCommentTrivia:
                case XsSyntaxKind.MultiLineCommentTrivia:
                    items.Add(new ScannedTrivia(kind, position, position + trivia.FullWidth));
                    break;
            }
        }

        /// <summary>The scanned trivia in document order.</summary>
        public IReadOnlyList<ScannedTrivia> Items => _items;

        /// <summary><see cref="SourceLexer.Lex(XsSyntaxTree, SyntaxTrivia)"/> of item <paramref name="index"/>, lexed on first use. Callers must not change the list.</summary>
        public List<LexedToken> TokensOf(int index)
            => _tokens[index] ?? (_tokens[index] = SourceLexer.Lex(_tree, _items[index].Start, _items[index].End));

        /// <summary>The text of item <paramref name="index"/>.</summary>
        public string TextOf(int index)
            => _tree.Text.ToString(TextSpan.FromBounds(_items[index].Start, _items[index].End));
    }
}
