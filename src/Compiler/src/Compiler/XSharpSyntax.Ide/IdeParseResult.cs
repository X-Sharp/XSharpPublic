//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// One text change for <see cref="XsIdeDocument.Update"/>: replace <see cref="OldLength"/> characters at
    /// <see cref="Start"/> with <see cref="NewText"/>. In a list, each change is relative to the text after the previous one.
    /// </summary>
    public readonly struct IdeTextChange : IEquatable<IdeTextChange>
    {
        public IdeTextChange(int start, int oldLength, string newText)
        {
            Start = start;
            OldLength = oldLength;
            NewText = newText ?? "";
        }

        public int Start { get; }
        public int OldLength { get; }
        public string NewText { get; }

        /// <summary>
        /// The changes of one editor version in sequential form. <paramref name="versionChanges"/> are non-overlapping and
        /// sorted by position against the version's old text (VS INormalizedTextChangeCollection); each later change is
        /// moved by the length differences of the changes before it.
        /// </summary>
        public static IReadOnlyList<IdeTextChange> FromNormalized(IReadOnlyList<(int OldPosition, int OldLength, string NewText)> versionChanges)
        {
            var result = new List<IdeTextChange>(versionChanges.Count);
            int delta = 0;
            foreach (var (oldPosition, oldLength, newText) in versionChanges)
            {
                var change = new IdeTextChange(oldPosition + delta, oldLength, newText);
                result.Add(change);
                delta += change.NewText.Length - oldLength;
            }
            return result;
        }

        public bool Equals(IdeTextChange other) => Start == other.Start && OldLength == other.OldLength && NewText == other.NewText;
        public override bool Equals(object obj) => obj is IdeTextChange other && Equals(other);
        public override int GetHashCode() => (Start * 397) ^ OldLength ^ NewText.GetHashCode();
        public override string ToString() => "(" + Start + "," + OldLength + ",\"" + NewText + "\")";
    }

    /// <summary>
    /// A broken directive line of a parsed text (<see cref="IdeTokenView.DirectiveDiagnostics"/>): its span in the text and the
    /// message of its parse diagnostic.
    /// </summary>
    public readonly struct IdeDirectiveDiagnostic
    {
        public IdeDirectiveDiagnostic(int start, int length, string message)
        {
            Start = start;
            Length = length;
            Message = message ?? "";
        }

        public int Start { get; }
        public int Length { get; }
        public string Message { get; }
    }

    /// <summary>What one <see cref="XsIdeDocument.Parse"/> or <see cref="XsIdeDocument.Update"/> cost (Gate 1 criterion 2).</summary>
    public sealed class IdeUpdateStats
    {
        /// <summary>The parse or the incremental reparse, without the adapter.</summary>
        public double ReparseMs { get; internal set; }

        /// <summary>Building the <see cref="IdeFile"/> (and the comments) from the tree.</summary>
        public double AdapterMs { get; internal set; }

        /// <summary>The reparse reused the old tree (XsSyntaxTree.LastParseWasIncremental).</summary>
        public bool Incremental { get; internal set; }

        /// <summary>
        /// After an incremental reparse: the start, in the new text, of the range whose green nodes were not reused from the
        /// previous tree (the re-parsed entity or member: the classifier repaints it); -1 after a full parse.
        /// </summary>
        public int ReparsedStart { get; internal set; } = -1;

        /// <summary>The length of the range of <see cref="ReparsedStart"/> (0 when nothing changed).</summary>
        public int ReparsedLength { get; internal set; }

        /// <summary>Collections of each generation during the reparse only.</summary>
        public int Gen0 { get; internal set; }
        public int Gen1 { get; internal set; }
        public int Gen2 { get; internal set; }

        /// <summary>Collections of each generation during the adapter build, the <see cref="IdeParseOptions.VerifyReuse"/> comparison included.</summary>
        public int AdapterGen0 { get; internal set; }
        public int AdapterGen1 { get; internal set; }
        public int AdapterGen2 { get; internal set; }

        /// <summary>Member fragments taken over from the previous update (0 on the full build path).</summary>
        public int FragmentsReused { get; internal set; }

        /// <summary>Member fragments built for this update, the end-of-file fragment included (0 on the full build path).</summary>
        public int FragmentsBuilt { get; internal set; }

        /// <summary>
        /// 1 when reusing or joining the fragments threw and the update built the same tree in full instead;
        /// 0 otherwise.
        /// </summary>
        public int ReuseFallbacks { get; internal set; }

        /// <summary>Entity bodies the parser skimmed (<see cref="IdeParseOptions.SkipBodies"/>; 0 without it).</summary>
        public int SkippedBodies { get; internal set; }

        /// <summary>Entity bodies a skimming parse parsed in full because they hold a local function (0 without <see cref="IdeParseOptions.SkipBodies"/>).</summary>
        public int FullBodies { get; internal set; }

        // The parts of the fragment build (FragmentBuilder.Build); all 0 on the full build path.

        /// <summary>The line table of the new text, on its first use.</summary>
        public double LinesMs { get; internal set; }

        /// <summary>The walk over the members: the cache lookups, the fragments built (<see cref="BuildMs"/>) and the shifted copies (<see cref="ShiftMs"/>).</summary>
        public double WalkMs { get; internal set; }

        /// <summary>Of <see cref="WalkMs"/>: building the fragments not taken over.</summary>
        public double BuildMs { get; internal set; }

        /// <summary>Of <see cref="WalkMs"/>: the shifted copies of all fragments (MemberFragment.Shifted).</summary>
        public double ShiftMs { get; internal set; }

        /// <summary>The fragment of the root without its members (the leading trivia of the end-of-file token).</summary>
        public double EofMs { get; internal set; }

        /// <summary>PseudoEntityBuilder.Join.</summary>
        public double PseudoJoinMs { get; internal set; }

        /// <summary>EntityBuilder.Join with its file rules.</summary>
        public double EntityJoinMs { get; internal set; }

        /// <summary>Of <see cref="EntityJoinMs"/>: the following-entity rule (EntityBuilder.ApplyFollowingEntityRule).</summary>
        public double FollowingRuleMs { get; internal set; }

        /// <summary>The blocks: BlockBuilder.Join with the preprocessor blocks and the sort of the directives.</summary>
        public double BlockJoinMs { get; internal set; }

        /// <summary>XsIdeAdapter.UnsupportedOf.</summary>
        public double UnsupportedMs { get; internal set; }

        /// <summary>The sort of the comments.</summary>
        public double CommentSortMs { get; internal set; }

        /// <summary>The milliseconds since the <see cref="System.Diagnostics.Stopwatch.GetTimestamp"/> value <paramref name="since"/>, which moves on to now.</summary>
        internal static double Since(ref long since)
        {
            long now = System.Diagnostics.Stopwatch.GetTimestamp();
            double ms = (now - since) * 1000.0 / System.Diagnostics.Stopwatch.Frequency;
            since = now;
            return ms;
        }
    }

    /// <summary>A comment of the source, for the code model's comment tasks (filled when <see cref="IdeParseOptions.Comments"/>).</summary>
    public sealed class IdeComment
    {
        /// <summary>The comment as the lexer reports it, including its delimiters.</summary>
        public string Text { get; internal set; }

        /// <summary>1-based line (XSharpToken.Line).</summary>
        public int Line { get; internal set; }

        /// <summary>0-based column (XSharpToken.Column).</summary>
        public int Column { get; internal set; }

        /// <summary>A block comment (ML_COMMENT).</summary>
        public bool MultiLine { get; internal set; }

        /// <summary>Inside code that an #ifdef excludes.</summary>
        public bool Inactive { get; internal set; }
    }

    /// <summary>The result of <see cref="XsIdeDocument.Parse"/> / <see cref="XsIdeDocument.Update"/>.</summary>
    public sealed class IdeParseResult
    {
        private readonly XsSyntaxTree _tree;
        private IdeTokenView _tokens;

        /// <param name="tree">The tree of the result (immutable); null after a failed parse.</param>
        /// <param name="directiveStarts">The starts of the directives the blocks were paired from (<see cref="DirectiveStarts"/>); null without blocks.</param>
        internal IdeParseResult(IdeFile file, IReadOnlyList<string> includeFiles, IReadOnlyList<IdeComment> comments, IdeUpdateStats stats, XsSyntaxTree tree = null,
            IReadOnlyList<int> directiveStarts = null)
        {
            File = file;
            IncludeFiles = includeFiles;
            Comments = comments;
            Stats = stats;
            _tree = tree;
            DirectiveStarts = directiveStarts;
            LexRoute = tree == null ? null : InternalSyntax.XsLexRoutes.Display(tree.LexRoute, tree.LexReason);
        }

        /// <summary>
        /// The route of the tree's last full lex (an incremental reparse keeps it): "native", "native:cond", the
        /// native lexer with today's preprocessor and the reason ("native:pp(udc)", "native:pp(ifexpr)", ...), or "antlr:off"
        /// with <see cref="IdeParseOptions.NativeLexer"/> off. One word (the VS log's <c>lex=</c>). Null without a tree.
        /// </summary>
        public string LexRoute { get; internal set; }

        /// <summary>
        /// The start of each directive line (its first parsed token, BlockBuilder.Directives), in document order, as the block
        /// pairing read them (built incrementally with the fragments): the directive list of the UDC rule set
        /// (XsUdcDirectives.Of). Null when the result has no <see cref="IdeParseOptions.Blocks"/>; then XsUdcDirectives.Walk
        /// gives the same list from the tree.
        /// </summary>
        internal IReadOnlyList<int> DirectiveStarts { get; }

        /// <summary>
        /// The document's UDC rule set was not cached and this parse ran cached-only
        /// (<see cref="XsIdeDocument.CachedUdcRulesOnly"/>, the UI thread), so it did not build it: no line is claimed as UDC and
        /// no XS9002 is raised. A parse off the UI thread (after <see cref="UdcDocumentRules.EnsureBuilt"/>) claims them. Also true
        /// for a key whose build failed and is latched (that build is not repeated). False without a tree.
        /// </summary>
        public bool UdcRulesPending => _tree?.UdcRulesPending ?? false;

        /// <summary>
        /// The message of the exception of the document's UDC rule-set build (latched per key); the parse is
        /// lenient then (nothing claimed, no XS9002). Null when the build did not fail, the rules are pending, or without a tree.
        /// </summary>
        public string UdcRulesFailure => _tree?.UdcRulesFailure?.Message;

        /// <summary>
        /// The tokens of the result's tree: one view per result, created on first use; null after a failed parse
        /// (<see cref="IdeFile.Crash"/> set), when there is no tree.
        /// </summary>
        public IdeTokenView Tokens
        {
            get
            {
                if (_tokens == null && _tree != null)
                {
                    System.Threading.Interlocked.CompareExchange(ref _tokens, new IdeTokenView(_tree), null);
                }
                return _tokens;
            }
        }

        /// <summary>Entities, blocks, locals and unsupported regions; <see cref="IdeFile.Crash"/> is set when the parse failed.</summary>
        public IdeFile File { get; }

        /// <summary>The files the preprocessor included (full paths), in its order.</summary>
        public IReadOnlyList<string> IncludeFiles { get; }

        /// <summary>The comments in document order; empty unless <see cref="IdeParseOptions.Comments"/>.</summary>
        public IReadOnlyList<IdeComment> Comments { get; }

        public IdeUpdateStats Stats { get; }
    }
}
