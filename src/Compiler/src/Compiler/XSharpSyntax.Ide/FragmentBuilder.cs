//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;

namespace XSharp.Syntax.Ide
{
    /// <summary>The outline model and the comments of one build (<see cref="FragmentBuilder.Build"/>).</summary>
    internal readonly struct IdeParseResultParts
    {
        public IdeParseResultParts(IdeFile file, IReadOnlyList<IdeComment> comments, IReadOnlyList<int> directiveStarts)
        {
            File = file;
            Comments = comments;
            DirectiveStarts = directiveStarts;
        }

        public IdeFile File { get; }
        public IReadOnlyList<IdeComment> Comments { get; }

        /// <summary>The directive starts of the blocks (<see cref="IdeParseResult.DirectiveStarts"/>); null without blocks.</summary>
        public IReadOnlyList<int> DirectiveStarts { get; }
    }

    /// <summary>
    /// The second build path of the outline model: the model joined from one
    /// fragment per member, each taken from the previous build when its green node and context are unchanged, otherwise built
    /// with the per-member entry points of the builders. The file-level passes (the entity rules, the preprocessor block
    /// pairing, the de-duplication of attribute lines, the diagnostic regions, the ordering) run on shifted copies of the
    /// fragments. With an empty cache the result equals <see cref="XsIdeAdapter.Build(XsSyntaxTree, IdeOptions, TreeScan)"/>
    /// plus <see cref="XsIdeDocument.CommentsOf"/>.
    /// </summary>
    internal static class FragmentBuilder
    {
        /// <summary>
        /// Tests only: applied to the result built from fragments before <see cref="Verify"/> compares it with the full build, to plant
        /// a difference. Null outside tests.
        /// </summary>
        internal static Action<IdeFile> TestPlantDifference;

        /// <param name="comments">Collect the comments (<see cref="IdeParseOptions.Comments"/>); otherwise they are empty.</param>
        /// <param name="previous">
        /// The fragments of the previous build; may be empty. Built under another <see cref="FragmentCache.Validity"/> (other options or
        /// command words), it counts as empty.
        /// </param>
        /// <param name="next">Receives every fragment this build uses (the end-of-file fragment is not cached) and the validity.</param>
        public static IdeParseResultParts Build(XsSyntaxTree tree, IdeOptions options, bool comments, FragmentCache previous, FragmentCache next,
            IdeUpdateStats stats)
        {
            if (options == null)
            {
                throw new ArgumentNullException(nameof(options));
            }
            var validity = FragmentCacheValidity.Of(tree, options, comments);
            if (!validity.Equals(previous.Validity))
            {
                previous = new FragmentCache();
            }
            next.Validity = validity;
            // the parts of the build are timed into stats
            long t = Stopwatch.GetTimestamp();
            _ = tree.Text.Lines;
            stats.LinesMs = IdeUpdateStats.Since(ref t);
            var walk = new Walk(tree, options, comments, previous, next);
            walk.Members(tree.Root.Members, MemberContext.Root);
            stats.WalkMs = IdeUpdateStats.Since(ref t);
            stats.BuildMs = walk.BuildMs;
            stats.ShiftMs = walk.ShiftMs;
            // the leading trivia of the end-of-file token: the root's own fragment, always rebuilt
            var eof = BuildFragment(tree, tree.Root, new MemberFragment(), true, options, comments);
            walk.Joined.Add(eof);
            walk.Built++;
            stats.FragmentsReused = walk.Reused;
            stats.FragmentsBuilt = walk.Built;
            stats.EofMs = IdeUpdateStats.Since(ref t);

            var joined = walk.Joined;
            var pseudo = PseudoEntityBuilder.Join(joined.SelectMany(f => f.Pseudo));
            stats.PseudoJoinMs = IdeUpdateStats.Since(ref t);
            var entities = EntityBuilder.Join(tree, joined, pseudo, stats);
            stats.EntityJoinMs = IdeUpdateStats.Since(ref t);
            // a container's fragment has the directives of its header and of its END line: pair them in document order
            var directives = options.Blocks ? joined.SelectMany(f => f.Directives).OrderBy(d => d.Start).ToList() : null;
            var blocks = options.Blocks
                ? BlockBuilder.Join(joined.SelectMany(f => f.Blocks), BlockBuilder.PreprocessorBlocks(tree.Text, directives))
                : new List<IdeBlock>();
            stats.BlockJoinMs = IdeUpdateStats.Since(ref t);
            var file = new IdeFile
            {
                Path = string.IsNullOrEmpty(tree.FilePath) ? null : tree.FilePath,
                Dialect = options.Dialect,
                Entities = entities,
                Blocks = blocks,
                LocalsByEntity = options.Locals ? LocalBuilder.Build(tree, entities, options.Dialect) : new Dictionary<string, List<IdeLocal>>(),
            };
            t = Stopwatch.GetTimestamp();
            file.Unsupported = options.Unsupported ? XsIdeAdapter.UnsupportedOf(tree, joined.SelectMany(f => f.Opaque)) : new List<IdeUnsupported>();
            stats.UnsupportedMs = IdeUpdateStats.Since(ref t);
            IReadOnlyList<IdeComment> commentList = comments
                ? joined.SelectMany(f => f.Comments).OrderBy(c => c.Line).ThenBy(c => c.Column).ToList()
                : (IReadOnlyList<IdeComment>)Array.Empty<IdeComment>();
            stats.CommentSortMs = IdeUpdateStats.Since(ref t);
            return new IdeParseResultParts(file, commentList, directives?.ConvertAll(d => d.Start));
        }

        /// <summary>
        /// <see cref="IdeParseOptions.VerifyReuse"/>: builds <paramref name="tree"/> in full (the full build, <see cref="XsIdeAdapter.Build(XsSyntaxTree, IdeOptions, TreeScan)"/>
        /// and the comments) and throws <see cref="ReuseVerificationException"/> when <paramref name="parts"/> differ from it.
        /// <see cref="TestPlantDifference"/> is applied to <paramref name="parts"/> first.
        /// </summary>
        public static void Verify(XsSyntaxTree tree, IdeOptions options, bool comments, IdeParseResultParts parts)
        {
            TestPlantDifference?.Invoke(parts.File);
            var scan = TreeScan.Of(tree);
            var full = XsIdeAdapter.Build(tree, options, scan);
            var expected = Canonical(full, comments ? XsIdeDocument.CommentsOf(tree, scan) : (IReadOnlyList<IdeComment>)Array.Empty<IdeComment>());
            var actual = Canonical(parts.File, parts.Comments);
            if (expected != actual)
            {
                int i = 0;
                while (i < expected.Length && i < actual.Length && expected[i] == actual[i])
                {
                    i++;
                }
                int from = Math.Max(0, i - 60);
                string Around(string s) => from >= s.Length ? "" : s.Substring(from, Math.Min(160, s.Length - from)).Replace("\r", "\\r").Replace("\n", "\\n");
                throw new ReuseVerificationException("the model built from reused fragments differs from the full build at " + i
                    + ": full ..." + Around(expected) + "... reused ..." + Around(actual) + "...");
            }
        }

        /// <summary>The IdeFile JSON and the comments, as text; an empty string reads differently from null (review M-7).</summary>
        internal static string Canonical(IdeFile file, IReadOnlyList<IdeComment> comments)
        {
            var w = new System.IO.StringWriter();
            IdeJson.Write(file, w, true);
            foreach (var c in comments)
            {
                w.Write("\n" + c.Line + "|" + c.Column + "|" + c.MultiLine + "|" + c.Inactive + "|" + (c.Text == null ? "null" : "\"" + c.Text + "\""));
            }
            return w.ToString();
        }

        /// <summary>
        /// Fills <paramref name="fragment"/> (its entity part already built) with the parts read from the member's own scan and
        /// nodes; <paramref name="excludeMembers"/> for a container, whose members have fragments of their own.
        /// </summary>
        private static MemberFragment BuildFragment(XsSyntaxTree tree, SyntaxNode node, MemberFragment fragment, bool excludeMembers, IdeOptions options,
            bool comments)
        {
            var scan = TreeScan.Of(tree, node, excludeMembers);
            fragment.Pseudo = PseudoEntityBuilder.BuildMember(tree, node, scan, excludeMembers);
            // as XsIdeAdapter.Build: the block walk collects the UDC statements; without blocks the member's nodes are walked
            IEnumerable<UdcStatementSyntax> udcStatements = null;
            if (options.Blocks)
            {
                var collected = options.Unsupported ? new List<UdcStatementSyntax>() : null;
                fragment.Blocks = BlockBuilder.BuildMember(tree, node, excludeMembers, collected);
                fragment.Directives = BlockBuilder.Directives(scan);
                udcStatements = collected;
            }
            else if (options.Unsupported)
            {
                bool Own(SyntaxNode n) => n == node || !(excludeMembers && n is MemberDeclarationSyntax);
                udcStatements = node.DescendantNodesAndSelf(Own).OfType<UdcStatementSyntax>();
            }
            if (udcStatements != null)
            {
                fragment.Opaque = XsIdeAdapter.OpaqueRegions(udcStatements);
            }
            if (comments)
            {
                fragment.Comments = XsIdeDocument.CommentsOf(tree, scan);
            }
            int start = node.FullSpan.Start;
            var line = tree.Text.Lines.GetLineFromPosition(start);
            fragment.Start = start;
            fragment.Line = line.LineNumber;
            fragment.Column = start - line.Start;
            fragment.BlankLineStart = BlankBefore(tree.Text, line.Start, start);
            fragment.AtTextEnd = node.FullSpan.End == tree.Text.Length;
            return fragment;
        }

        /// <summary>Only white space in <paramref name="text"/> from <paramref name="lineStart"/> up to <paramref name="position"/> (as PseudoEntityBuilder.StartsLine).</summary>
        private static bool BlankBefore(SourceText text, int lineStart, int position)
        {
            for (int i = lineStart; i < position; i++)
            {
                if (!char.IsWhiteSpace(text[i]))
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>The walk over the member lists in the order EntityBuilder visits them (containers first, then their members).</summary>
        private sealed class Walk
        {
            private readonly XsSyntaxTree _tree;
            private readonly TextLineCollection _lines;
            private readonly int _textLength;
            private readonly IdeOptions _options;
            private readonly bool _comments;
            private readonly FragmentCache _previous;
            private readonly FragmentCache _next;

            public Walk(XsSyntaxTree tree, IdeOptions options, bool comments, FragmentCache previous, FragmentCache next)
            {
                _tree = tree;
                _lines = tree.Text.Lines;
                _textLength = tree.Text.Length;
                _options = options;
                _comments = comments;
                _previous = previous;
                _next = next;
            }

            /// <summary>The shifted copies of the fragments, in visit order.</summary>
            public List<MemberFragment> Joined { get; } = new List<MemberFragment>();

            public int Reused { get; set; }
            public int Built { get; set; }

            /// <summary>Building the fragments not taken over, and the shifted copies.</summary>
            public double BuildMs { get; private set; }
            public double ShiftMs { get; private set; }

            public void Members(SyntaxList<MemberDeclarationSyntax> members, MemberContext scope)
            {
                // one level per nested namespace or type; the stack guard instead of an overflow (the caller's reuse fallback,
                // whose full build throws again: IdeFile.Crash)
                System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
                for (int i = 0; i < members.Count; i++)
                {
                    var member = members[i];
                    var context = scope.ForMember(EntityBuilder.BeforeEndLine(members, i, scope.ClosedByEndLine));
                    int start = member.FullSpan.Start;
                    var line = _lines.GetLineFromPosition(start);
                    var green = member.Green;
                    // the same column (columns are not shifted) with only white space in front of the member in both texts
                    // (MemberFragment.BlankLineStart); a fragment built on line 0 only on line 0 (IdePositions.Line); at the end of the
                    // text only there (MemberFragment.AtTextEnd)
                    if (_previous.TryGet(green, context.Key, out var fragment) && fragment.Column == start - line.Start
                        && fragment.BlankLineStart && BlankBefore(_tree.Text, line.Start, start)
                        && (fragment.Line != 0 || line.LineNumber == 0) && fragment.AtTextEnd == (member.FullSpan.End == _textLength))
                    {
                        Reused++;
                    }
                    else
                    {
                        long b = Stopwatch.GetTimestamp();
                        var entityPart = EntityBuilder.BuildMember(_tree, member, context);
                        fragment = BuildFragment(_tree, member, entityPart, entityPart.Inner != null, _options, _comments);
                        BuildMs += IdeUpdateStats.Since(ref b);
                        Built++;
                    }
                    _next.Set(green, context.Key, fragment);
                    long s = Stopwatch.GetTimestamp();
                    Joined.Add(fragment.Shifted(start, line.LineNumber));
                    ShiftMs += IdeUpdateStats.Since(ref s);
                    if (fragment.Inner != null)
                    {
                        Members(EntityBuilder.MembersOf(member), fragment.Inner);
                    }
                }
            }
        }
    }
}
