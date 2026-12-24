//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Syntax.InternalSyntax;
using Microsoft.CodeAnalysis.Text;
using MemberList = Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList<XSharp.Syntax.InternalSyntax.MemberDeclarationSyntax>;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>How the last parse of a tree was done: incrementally, or which reason forced a full parse.</summary>
    internal enum XsReparseOutcome
    {
        /// <summary>The tree was created by a full parse (ParseText).</summary>
        FullParse,
        /// <summary>One top-level entity was re-parsed, all other entities were reused.</summary>
        Incremental,
        /// <summary>
        /// One member of a container (namespace, class, record, structure, interface or enum, at any nesting depth) was
        /// re-parsed; the other members, the containers around it and all other top-level entities were reused.
        /// </summary>
        IncrementalMember,
        /// <summary>
        /// The edit changed the first line of a top-level entity (EntityStartChanged): that entity and the one before it were
        /// re-parsed, all other entities were reused.
        /// </summary>
        IncrementalRange,
        /// <summary>As <see cref="IncrementalRange"/> for a container member: that member and the one before it were re-parsed.</summary>
        IncrementalMemberRange,
        /// <summary>The text did not change; the old root was reused.</summary>
        NoChange,
        /// <summary>Fallback: the new text differs from the old one in more than one range.</summary>
        MultipleChanges,
        /// <summary>Fallback: no top-level entity contains the change (end-of-file trivia, change spans two entities).</summary>
        NoContainingEntity,
        /// <summary>Fallback: the entity does not start at the beginning of a line, right after an EOS with a line break.</summary>
        NotAtLineStart,
        /// <summary>
        /// Fallback: the change touches a preprocessor line or disabled text, or it is not in active code (blank lines of an
        /// excluded branch, the line break behind its last line). "Not in active code" is decided conservatively: every
        /// preprocessor line counts as an activity boundary, although only the #if family changes the activity, so this
        /// fallback can also be taken next to a #define, #include or other directive line (extra fallbacks only).
        /// </summary>
        PreprocessorTrivia,
        /// <summary>
        /// Fallback: the disabled text of the old range (or of the lookahead behind it) cannot be re-applied to the relexed
        /// slice: the edit overlaps an old disabled span, or a span does not start and end at token boundaries of the slice.
        /// </summary>
        RangeContainsPreprocessor,
        /// <summary>
        /// Fallback: the preprocessor lines of the relexed range differ from those of the old range outside the changed span
        /// (a comment edit hid or revealed a directive), so the preprocessor could exclude different code.
        /// </summary>
        DirectiveLinesChanged,
        /// <summary>
        /// Fallback: the lexer state at the end of the re-parsed range is not fresh (the token before it is not an EOS that
        /// ends a line), in the old or the new text: a block comment or a line continuation crosses the range end.
        /// </summary>
        LexerStateChange,
        /// <summary>Fallback: no token boundary of the new text lies at the old entity end plus the delta.</summary>
        TokenBoundaryMismatch,
        /// <summary>Fallback: the lookahead window behind the entity (or at its start) was too short.</summary>
        LookaheadIncomplete,
        /// <summary>Fallback: the first lines of the entity changed the tokens the previous entity used to find its end.</summary>
        EntityStartChanged,
        /// <summary>Fallback: the re-parsed entity does not end at the old entity end plus the delta.</summary>
        EntityEndMismatch,
        /// <summary>
        /// Fallback: the edit changes the lines that the nested-type scan reads (type keywords, END lines of types, entities
        /// that end every type) where a scan from a type in front of the range crosses them, so the END line of a type outside
        /// the range may move (XsLanguageParser.OuterTypeHasEnd). In XPP also: the edit changes the tokens that decide whether a
        /// CLASS in front of the range is an XBase++ class (XsLanguageParser.IsXppClassAt, XppClassScanEvents) where that
        /// class's scan may reach the range. In FoxPro also: the edit changes the lines that the nested-type scan from a FoxPro class
        /// in front of the range reads (XsLanguageParser.FoxClassScanEvents: its end line, method lines, type keyword and END lines)
        /// where that class has no end line or contains the range.
        /// </summary>
        TypeScanChanged,
        /// <summary>
        /// Fallback (XsSyntaxTree.ParseIncremental): a Compiler mode tree whose file has
        /// <c>#pragma options("memvar", ...)</c> lines; the parser of a slice cannot see them, so the memvar decision could differ.
        /// </summary>
        MemvarPragmas,
        /// <summary>
        /// Fallback (XsSyntaxTree.ParseIncremental): the rule set of the new text is not the old tree's (a changed
        /// header or include file, found by the rule-set cache's revalidation; the file-layer table cleared; the rules were pending or
        /// failed and are not now), so the UDC decisions of the reused nodes could be stale.
        /// </summary>
        UdcRulesChanged,
        /// <summary>
        /// Fallback: in the FoxPro dialect the change starts at or in front of the end of the first member that is no file-wide
        /// variable (the main program, or the first entity), where it can create, remove or move the end of the main program
        /// (FoxMainProgramSyntax), which only the compilation unit's own loop reads.
        /// </summary>
        FoxMainProgram,
    }

    internal static class XsReparseOutcomeExtensions
    {
        /// <summary>True when the tree was built without a full parse.</summary>
        internal static bool IsIncremental(this XsReparseOutcome outcome)
            => outcome is XsReparseOutcome.Incremental or XsReparseOutcome.IncrementalMember or XsReparseOutcome.IncrementalRange
                or XsReparseOutcome.IncrementalMemberRange or XsReparseOutcome.NoChange;
    }

    /// <summary>
    /// Entity-level incremental reparse (simplified blender). For a single text change inside one entity it
    /// lexes and parses only that entity (plus a few lines of lookahead) and splices the new green entity into its
    /// parent; every other green entity is reused as is. Entities are the members of the compilation unit and of the
    /// container nodes in it: namespaces (BEGIN NAMESPACE, file-wide NAMESPACE), types (CLASS, RECORD, STRUCTURE, INTERFACE)
    /// and enums, at any nesting depth. A change inside a member of a container re-parses that member only and rebuilds the
    /// chain of containers around it (all other members reused); when that is not possible, the member one level up that
    /// contains the change (the innermost container itself) is re-parsed, and so on up to the top-level entity. Whenever
    /// the result could differ from a full parse it gives up and the caller does a full parse.
    /// </summary>
    /// <remarks>
    /// Why a single entity can be re-parsed on its own:
    /// <list type="bullet">
    /// <item>Lexing: the entity starts at a line start right after an EOS token; the XSharpLexer state there equals the
    /// state of a new lexer, so lexing the text from the entity start gives the tokens of a full lex. The same holds at
    /// the end of the re-parsed range: the token before it must be an EOS that ends a line in the old and in the new
    /// text, so a block comment or line continuation that crosses the range end forces a fallback. (TEXT/ENDTEXT is a
    /// preprocessor command, not lexer state.)</item>
    /// <item>Preprocessor: a full parse runs it (XsTokenAdapter.LexFile, excluded code is disabled text), the slice is lexed
    /// without it and the disabled regions of the old tree are re-applied (XsTokenAdapter.LexSlice). The adapter discards the
    /// preprocessor output, so the two differ only in disabled text. A change that touches a preprocessor line or disabled
    /// text, a change outside active code, and a relexed range whose preprocessor lines differ from the old ones (a comment
    /// edit hid or revealed one) force a fallback; otherwise every region keeps its activity and the old disabled spans,
    /// shifted by the delta behind the change, are the new ones. An incremental reparse therefore never changes directive
    /// text, and the include files of the old tree stay valid.</item>
    /// <item>When the edit changes the first line of an entity, the end of the previous entity may move: the previous
    /// and the edited entity are re-parsed together (the result can be one, two or more entities).</item>
    /// <item>Where the entity ends: the parser decides that from the token kinds of the first lines of what follows (the
    /// next entity, or the END line of the enclosing container: IsAtMemberBoundary, IsAtTypeEnd, IsAtTopLevelOnlyEntity,
    /// END NAMESPACE, EnumBodyLineAtCursor, END ...). The lexed slice therefore includes those lines (all attribute lines in
    /// front of an entity line, see LookaheadEnd), and the parsed entity must stop exactly at the old entity end plus the
    /// delta. The range is parsed with the loop step of its container (ParseMemberDeclaration, ParseNamespaceMemberInLoop,
    /// ParseTypeMemberInLoop, ParseEnumMemberInLoop), so a container body that ends inside the range falls back. The loop
    /// step also tells the bodies whether they belong to a type member (class-variable lines end those, IsAtMemberBoundary),
    /// so a member re-parsed on its own ends where the full parse ends it.</item>
    /// <item>Where the previous entity ends, and (in a container) whether the container loop goes on with this member: that
    /// was decided from the token kinds of the first lines of this entity. When the change can affect them, the kinds of
    /// the old and new first lines are compared.</item>
    /// <item>Containers: the header and END line of every container around the range are outside the change and reused; only
    /// the member list on the path to the range is rebuilt (XsIncrementalParser.WithMembers). The decisions of a container
    /// loop behind the range read unchanged tokens with a fresh lexer state, so they do not change.</item>
    /// <item>Nested types: whether a type keyword inside a type body starts a nested type or ends the type depends on a forward
    /// scan from the type's start for its END line (XsLanguageParser.OuterTypeHasEnd), which can run far beyond the range.
    /// The scan reads only the type keyword, END and top-level-only entity lines; when those lines of the range are unchanged
    /// (XsLanguageParser.TypeScanEvents), every scan has the old result: the innermost type around the range and the types
    /// that are members of the range get it from the old tree (HasEnd), the others are scanned inside the slice. When they
    /// changed and a scan from in front of the range may cross it (any range inside a type, also inside an enum in a type; in
    /// the member list of the compilation unit, a namespace or an enum there an END-less type before the range with no
    /// FUNCTION or other top-level-only entity in between; a namespace line stops every scan), the reparse falls back
    /// (TypeScanChanged). A scan inside a truncated slice that runs into the slice end falls back too (LookaheadIncomplete).</item>
    /// <item>Nothing else carries over from one entity to the next (the member loops of ParseCompilationUnit, ParseNamespace,
    /// ParseTypeDeclaration and ParseEnum are plain loops over one loop step), and diagnostics are derived from the tree.</item>
    /// </list>
    /// </remarks>
    internal static class XsIncrementalParser
    {
        /// <summary>Lines lexed behind the line of the first token of the next entity (lookahead of the boundary checks).</summary>
        private const int LookaheadLines = 3;

        /// <summary>
        /// Largest lookahead tried before the window runs to the end of the text: when the lines behind the range are
        /// longer than <see cref="LookaheadLines"/> (line continuations, attribute lines), the window grows 4x per try.
        /// </summary>
        private const int MaxLookaheadLines = 192;

        /// <summary>
        /// The member loop that parses a list of members (<see cref="ReparseMembers"/> runs the same loop step over the range):
        /// the kind of the container whose members they are (CompilationUnit, NamespaceDeclaration,
        /// FileScopedNamespaceDeclaration, a type declaration kind, EnumDeclaration).
        /// </summary>
        private readonly struct MemberLoop
        {
            public MemberLoop(XsSyntaxKind containerKind, bool? typeHasEnd, bool scanCrosses, int depth)
            {
                ContainerKind = containerKind;
                TypeHasEnd = typeHasEnd;
                ScanCrosses = scanCrosses;
                Depth = depth;
            }

            public XsSyntaxKind ContainerKind { get; }

            /// <summary>
            /// The nesting levels around the members (XsLanguageParser.MaxNestingDepth): 0 for the compilation unit, MemberLevels
            /// more per container, as the full parse counts them per member (ParseMember) of a namespace or type. The parser of a slice starts there.
            /// </summary>
            public int Depth { get; }

            /// <summary>
            /// For the members of a type: whether that type has its END line (the answer of OuterTypeHasEnd for a nested type
            /// keyword in the range, valid while the scan events of the range do not change); null for other containers.
            /// </summary>
            public bool? TypeHasEnd { get; }

            /// <summary>
            /// A nested-type scan (OuterTypeHasEnd) from a type in front of the container crosses every member of it: the
            /// container is a type (its own scan runs over its members), lies inside one, or is an enum that such a scan crosses.
            /// Members of the same list in front of the range are checked by <see cref="ScanMayCrossRange"/>.
            /// </summary>
            public bool ScanCrosses { get; }
        }

        /// <summary>The texts, the single change between them and the parse settings of one reparse.</summary>
        private sealed class Edit
        {
            /// <summary>The green root of the old text (its disabled regions are re-applied to the relexed slices).</summary>
            public CompilationUnitSyntax OldRoot = null!;
            public SourceText OldText = null!;
            public SourceText NewText = null!;
            public CSharpParseOptions Options = null!;
            public XsParseMode Mode;
            /// <summary>The UDC oracle over the new text (Ide mode), for the parser of the slice; null: nothing claimed, none checked.</summary>
            public IXsUdcOracle? Udc;
            /// <summary>The lexer of the slice lexes: the tree's; native for every file when the switch is on.</summary>
            public XsLexerKind Lexer;
            /// <summary>Start of the change (same in old and new text).</summary>
            public int Start;
            /// <summary>End of the changed range in the old text.</summary>
            public int OldEnd;
            /// <summary>End of the changed range in the new text.</summary>
            public int NewEnd;
            /// <summary>New length minus old length.</summary>
            public int Delta;
        }

        /// <summary>
        /// Re-parses the entity that contains the change from <paramref name="oldText"/> to <paramref name="newText"/>.
        /// Returns the new green root, or null when a full parse is needed (<paramref name="outcome"/> says why).
        /// </summary>
        internal static CompilationUnitSyntax? TryReparse(CompilationUnitSyntax oldRoot, SourceText oldText, SourceText newText,
            CSharpParseOptions options, XsParseMode mode, out XsReparseOutcome outcome)
            => TryReparse(oldRoot, oldText, newText, options, mode, out outcome, out _);

        /// <summary>
        /// As <see cref="TryReparse(CompilationUnitSyntax, SourceText, SourceText, CSharpParseOptions, XsParseMode, out XsReparseOutcome)"/>;
        /// <paramref name="memberOutcome"/> is, when the change lies in a container (namespace, type, enum), the outcome of the
        /// member attempt in the innermost one (why that container had to be re-parsed as a whole when it is not
        /// IncrementalMember or IncrementalMemberRange), null otherwise.
        /// </summary>
        /// <param name="udc">Ide mode: the UDC oracle over <paramref name="newText"/> with the old tree's rule set, which
        /// the parser of a slice asks as the full parse does (with the slice's absolute start). The caller makes sure the rule set is the
        /// old tree's: a directive-line edit falls back to a full parse here, a changed rule set (a changed header or include) is a full
        /// parse of the caller (<see cref="XsReparseOutcome.UdcRulesChanged"/>).</param>
        /// <param name="lexer">The lexer of the slice lexes (<see cref="XsLex.Slice"/>), the tree's.</param>
        internal static CompilationUnitSyntax? TryReparse(CompilationUnitSyntax oldRoot, SourceText oldText, SourceText newText,
            CSharpParseOptions options, XsParseMode mode, out XsReparseOutcome outcome, out XsReparseOutcome? memberOutcome,
            IXsUdcOracle? udc = null, XsLexerKind lexer = XsLexerKind.Antlr)
        {
            memberOutcome = null;
            var changes = newText.GetChangeRanges(oldText);
            if (changes.Count == 0)
            {
                outcome = XsReparseOutcome.NoChange;
                return oldRoot;
            }
            if (changes.Count > 1)
            {
                outcome = XsReparseOutcome.MultipleChanges;
                return null;
            }
            var change = changes[0];
            if (options.Dialect == XSharpDialect.FoxPro && change.Span.Start <= FoxMainProgramReach(oldRoot))
            {
                outcome = XsReparseOutcome.FoxMainProgram;
                return null;
            }
            var edit = new Edit
            {
                OldRoot = oldRoot,
                OldText = oldText,
                NewText = newText,
                Options = options,
                Mode = mode,
                Udc = udc,
                Lexer = lexer,
                Start = change.Span.Start,
                OldEnd = change.Span.End,
                NewEnd = change.Span.Start + change.NewLength,
                Delta = change.NewLength - change.Span.Length,
            };

            var root = ReparseInContainer(oldRoot, 0, null, new MemberLoop(XsSyntaxKind.CompilationUnit, null, false, 0), edit, ref memberOutcome, out outcome);
            return (CompilationUnitSyntax?)root;
        }

        /// <summary>
        /// The last position (in the old text) at which an edit can create, remove or move the end of the FoxPro main program: the end
        /// of the first logical line (its EOS) of the first entity behind the file-wide variables and the main program (that line decides whether a main
        /// program starts there, <c>XsLanguageParser.IsAtFoxMainProgramStart</c>, or whether the main program in front of it ends there);
        /// the end of the members when there is no such entity. An edit behind it, also in the body of that entity, cannot change it.
        /// </summary>
        private static int FoxMainProgramReach(CompilationUnitSyntax root)
        {
            int position = 0;
            foreach (var member in root.Members)
            {
                if (member!.Kind is XsSyntaxKind.FoxFileWideVariableDeclaration or XsSyntaxKind.FileWideVariableDeclaration or XsSyntaxKind.FoxMainProgram)
                {
                    position += member.FullWidth;
                    continue;
                }
                // the end of the member's first logical line: its first EOS (a ';' continuation spans physical lines);
                // an explicit stack in text order, stopped at that token
                var stack = new Stack<GreenNode>();
                stack.Push(member);
                while (stack.Count > 0)
                {
                    var node = stack.Pop();
                    if (node is XsGreenToken token)
                    {
                        position += token.FullWidth;
                        if (token.Kind == XsSyntaxKind.EOS)
                        {
                            return position;
                        }
                        continue;
                    }
                    for (int i = node.SlotCount - 1; i >= 0; i--)
                    {
                        var child = node.GetSlot(i);
                        if (child != null)
                        {
                            stack.Push(child);
                        }
                    }
                }
                return position;
            }
            return position;
        }

        /// <summary>
        /// Re-parses the member of <paramref name="container"/> (which starts at <paramref name="containerStart"/>) that contains
        /// the change: inside it when it is a container itself (recursively), otherwise that member as a whole (or, when its first
        /// line changed, it and the previous member). Returns the new container (all other members reused), or null when the
        /// container must be re-parsed as a whole (by the caller one level up; a full parse for the compilation unit).
        /// <paramref name="outcome"/> is Incremental or IncrementalRange for a top-level entity, IncrementalMember or
        /// IncrementalMemberRange for a member of a container, or the reason of the failure.
        /// </summary>
        /// <param name="headAfterContainer">Position of the first token behind the container in the old text, null when only end-of-file trivia follows.</param>
        /// <param name="loop">The member loop of <paramref name="container"/> (<see cref="ContainerLoop"/>).</param>
        /// <param name="memberOutcome">Set to the outcome of the innermost container's member attempt (see TryReparse).</param>
        private static GreenNode? ReparseInContainer(GreenNode container, int containerStart, int? headAfterContainer, MemberLoop loop, Edit edit,
            ref XsReparseOutcome? memberOutcome, out XsReparseOutcome outcome)
        {
            // one level per nested container; the stack guard instead of an overflow (the exception leaves WithChangedText)
            System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
            bool isRoot = loop.ContainerKind == XsSyntaxKind.CompilationUnit;
            // the parts of the container, read through the typed nodes (the same switch as WithMembers): the header (up to
            // its EOS), the members and what follows them (END line, end-of-file token)
            MembersOf(container, out var members, out var headerEos, out var end);
            int membersEnd = containerStart + container.FullWidth - (end?.FullWidth ?? 0);
            int listStart = membersEnd - (members.Node?.FullWidth ?? 0);
            // the last token before the first member: the EOS of the header (null at the start of the file)
            var tokenBeforeFirst = headerEos;
            // behind the last member: the END line, or (no END line: VO class, namespace without END NAMESPACE, enum ended by
            // another line) what follows the container; the compilation unit is followed by end-of-file trivia only
            int? headAfterMembers = isRoot ? null : end is { FullWidth: > 0 } ? membersEnd + end.GetLeadingTriviaWidth() : headAfterContainer;

            // the member whose full span contains the change (an insert at a member start belongs to that member)
            int index = FindMember(members, listStart, edit, out int memberStart);
            if (index < 0)
            {
                outcome = XsReparseOutcome.NoContainingEntity;      // header or END line of the container, end-of-file trivia
                if (!isRoot)
                {
                    memberOutcome ??= outcome;
                }
                return null;
            }
            int? headAfter = index + 1 < members.Count ? memberStart + members[index]!.FullWidth + members[index + 1]!.GetLeadingTriviaWidth() : headAfterMembers;

            // a change inside a member of a nested container: re-parse that member and rebuild the container around it
            var member = members[index]!;
            if (ContainerLoop(member, loop, members, index) is MemberLoop innerLoop)
            {
                var newMember = ReparseInContainer(member, memberStart, headAfter, innerLoop, edit, ref memberOutcome, out var innerOutcome);
                if (newMember != null)
                {
                    outcome = innerOutcome;
                    return WithMembers(container, Replace(members, index, (MemberDeclarationSyntax)newMember));
                }
            }

            // otherwise re-parse that member as a whole (or, when its first line changed, it and the previous one)
            var result = ReparseWithPrevious(members, index, memberStart, tokenBeforeFirst, headAfter, loop, edit, out outcome, out int first);
            if (result != null)
            {
                outcome = isRoot ? (first < index ? XsReparseOutcome.IncrementalRange : XsReparseOutcome.Incremental)
                    : first < index ? XsReparseOutcome.IncrementalMemberRange : XsReparseOutcome.IncrementalMember;
            }
            if (!isRoot)
            {
                memberOutcome ??= outcome;
            }
            return result == null ? null : WithMembers(container, Replace(members, first, index, result));
        }

        /// <summary>
        /// The member loop of <paramref name="node"/> when it is a container (a namespace, type or enum declaration) that is
        /// element <paramref name="index"/> of <paramref name="members"/>, parsed with <paramref name="outer"/>; null otherwise.
        /// </summary>
        private static MemberLoop? ContainerLoop(GreenNode node, MemberLoop outer, MemberList members, int index)
        {
            switch (node)
            {
                case NamespaceDeclarationSyntax:
                    // every scan stops at the namespace line (IsAtTopLevelOnlyEntity), and a namespace is never inside a type
                    return new MemberLoop((XsSyntaxKind)node.RawKind, null, false, outer.Depth + XsLanguageParser.MemberLevels);
                case TypeDeclarationSyntax type:
                    return new MemberLoop(type.Kind, HasEnd(type), true, outer.Depth + XsLanguageParser.MemberLevels);
                case EnumDeclarationSyntax:
                    return new MemberLoop(XsSyntaxKind.EnumDeclaration, null, outer.ScanCrosses || ScanMayCrossRange(members, index), outer.Depth + XsLanguageParser.MemberLevels);
                default:
                    return null;
            }
        }

        /// <summary>
        /// The members of <paramref name="container"/>, the EOS that ends its header (null for the compilation unit) and the
        /// node behind the members (the END line, null when there is none; the end-of-file token of the compilation unit).
        /// Read through the typed nodes, as <see cref="WithMembers"/> rebuilds them (no slot index arithmetic).
        /// </summary>
        private static void MembersOf(GreenNode container, out MemberList members, out XsGreenToken? headerEos, out GreenNode? end)
        {
            switch (container)
            {
                case CompilationUnitSyntax unit:
                    members = unit.Members;
                    headerEos = null;
                    end = unit.EndOfFileToken;
                    return;
                case NamespaceDeclarationSyntax ns:
                    members = ns.Members;
                    headerEos = ns.Eos;
                    end = ns.End;
                    return;
                case TypeDeclarationSyntax type:
                    members = type.Members;
                    headerEos = type.Eos;
                    end = type.End;
                    return;
                case EnumDeclarationSyntax enumDeclaration:
                    members = new MemberList(enumDeclaration.Members.Node);
                    headerEos = enumDeclaration.Eos;
                    end = enumDeclaration.End;
                    return;
                default:
                    throw new InvalidOperationException("not a container: " + (XsSyntaxKind)container.RawKind);
            }
        }

        /// <summary>
        /// <paramref name="container"/> with <paramref name="members"/> in place of its members (all other slots are the
        /// identical green nodes). The one place where container nodes are rebuilt.
        /// </summary>
        private static GreenNode WithMembers(GreenNode container, MemberList members)
        {
            switch (container)
            {
                case CompilationUnitSyntax unit:
                    return XsSyntaxFactory.CompilationUnit(members, unit.EndOfFileToken);
                case NamespaceDeclarationSyntax ns:
                    return XsSyntaxFactory.NamespaceDeclaration(ns.Kind, ns.BeginKeyword, ns.NamespaceKeyword, ns.Name, ns.Eos, members, ns.End);
                case TypeDeclarationSyntax type:
                    return XsSyntaxFactory.TypeDeclaration(type.Kind, type.AttributeLists, type.Modifiers, type.RecordKeyword, type.Keyword, type.NamePrefix,
                        type.NamePrefixDot, type.Identifier, type.TypeParameterList, type.ParameterList, type.InheritKeyword, type.BaseTypes,
                        type.ImplementsKeyword, type.Interfaces, type.ConstraintClauses, type.Eos, members, type.End);
                case EnumDeclarationSyntax enumDeclaration:
                    return XsSyntaxFactory.EnumDeclaration(enumDeclaration.AttributeLists, enumDeclaration.Modifiers, enumDeclaration.EnumKeyword, enumDeclaration.NamePrefix,
                        enumDeclaration.NamePrefixDot, enumDeclaration.Identifier, enumDeclaration.BaseKeyword, enumDeclaration.BaseType,
                        enumDeclaration.Eos, new Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList<EnumMemberDeclarationSyntax>(members.Node), enumDeclaration.End);
                default:
                    throw new InvalidOperationException("not a container: " + (XsSyntaxKind)container.RawKind);
            }
        }

        /// <summary>
        /// Re-parses element <paramref name="index"/> of <paramref name="members"/>; when that fails because the edit changed
        /// its first line (EntityStartChanged), re-parses the previous and the edited element together. Returns the new
        /// members that replace elements <paramref name="first"/>..<paramref name="index"/>, or null.
        /// </summary>
        /// <param name="tokenBeforeFirst">The last token before element 0 (the EOS of the container header), null at top level.</param>
        /// <param name="loop">The member loop of the container (see ReparseMembers).</param>
        private static List<MemberDeclarationSyntax>? ReparseWithPrevious(MemberList members, int index, int memberStart,
            XsGreenToken? tokenBeforeFirst, int? headAfter, MemberLoop loop, Edit edit, out XsReparseOutcome outcome, out int first)
        {
            first = index;
            var result = ReparseMembers(members, index, index, memberStart, TokenBefore(members, index, tokenBeforeFirst), headAfter, loop, edit, out outcome);
            if (result == null && outcome == XsReparseOutcome.EntityStartChanged && index > 0)
            {
                int previousStart = memberStart - members[index - 1]!.FullWidth;
                result = ReparseMembers(members, index - 1, index, previousStart, TokenBefore(members, index - 1, tokenBeforeFirst), headAfter, loop, edit, out var rangeOutcome);
                if (result != null)
                {
                    first = index - 1;
                    outcome = rangeOutcome;
                }
            }
            return result;
        }

        private static XsGreenToken? TokenBefore(MemberList members, int index, XsGreenToken? tokenBeforeFirst)
            => index > 0 ? LastToken(members[index - 1]!) : tokenBeforeFirst;

        /// <summary>The index of the member whose full span contains the whole change (and its start), or -1.</summary>
        private static int FindMember(MemberList members, int listStart, Edit edit, out int memberStart)
        {
            int position = listStart;
            for (int i = 0; i < members.Count; i++)
            {
                int width = members[i]!.FullWidth;
                if (edit.Start >= position && edit.Start < position + width)
                {
                    memberStart = position;
                    return edit.OldEnd <= position + width ? i : -1;
                }
                position += width;
            }
            memberStart = 0;
            return -1;
        }

        /// <summary>A copy of <paramref name="members"/> with element <paramref name="index"/> replaced; all other elements are the identical green nodes.</summary>
        private static MemberList Replace(MemberList members, int index, MemberDeclarationSyntax member)
        {
            var builder = new SyntaxListBuilder<MemberDeclarationSyntax>(members.Count);
            for (int i = 0; i < members.Count; i++)
            {
                builder.Add(i == index ? member : members[i]);
            }
            return builder.ToList();
        }

        /// <summary>A copy of <paramref name="members"/> with elements <paramref name="first"/>..<paramref name="last"/> replaced by <paramref name="replacement"/>.</summary>
        private static MemberList Replace(MemberList members, int first, int last, List<MemberDeclarationSyntax> replacement)
        {
            var builder = new SyntaxListBuilder<MemberDeclarationSyntax>(members.Count - (last - first + 1) + replacement.Count);
            for (int i = 0; i < first; i++)
            {
                builder.Add(members[i]);
            }
            foreach (var member in replacement)
            {
                builder.Add(member);
            }
            for (int i = last + 1; i < members.Count; i++)
            {
                builder.Add(members[i]);
            }
            return builder.ToList();
        }

        /// <summary>
        /// Re-parses elements <paramref name="first"/>..<paramref name="last"/> of <paramref name="members"/> (starting at
        /// <paramref name="start"/>) for the new text, exactly as the member loop of the container
        /// would. Returns the new green members that replace them (one, or more when the edit split or merged entities), or
        /// null (<paramref name="outcome"/> says why).
        /// </summary>
        /// <param name="tokenBefore">The last token before the range; null only at the start of the file.</param>
        /// <param name="headAfter">Position of the first token behind the range in the old text; null when only end-of-file trivia follows.</param>
        /// <param name="loop">The member loop of the container whose members these are (<see cref="ParseInLoop"/>).</param>
        private static List<MemberDeclarationSyntax>? ReparseMembers(MemberList members, int first, int last, int start,
            XsGreenToken? tokenBefore, int? headAfter, MemberLoop loop, Edit edit, out XsReparseOutcome outcome)
        {
            var oldText = edit.OldText;
            var newText = edit.NewText;
            int oldEnd = start;
            for (int i = first; i <= last; i++)
            {
                oldEnd += members[i]!.FullWidth;
            }
            int newEnd = oldEnd + edit.Delta;

            // 1. the lexer must start fresh at the range start: start of file, or a line start right after an EOS that ends a line
            bool atFileStart = tokenBefore == null && start == 0;
            if (!atFileStart && !(IsLineEndingEos(tokenBefore) && start > 0 && IsLineBreak(oldText[start - 1])))
            {
                outcome = XsReparseOutcome.NotAtLineStart;
                return null;
            }
            // ... also in the new text: a '\n' typed right behind a lone '\r' joins it into one line break (the EOS before the range)
            if (!atFileStart && oldText[start - 1] == '\r' && start < newText.Length && newText[start] == '\n')
            {
                outcome = XsReparseOutcome.NotAtLineStart;
                return null;
            }
            // ... and at the range end: the last old token is an EOS that ends a line (otherwise the old lexer state there is not fresh)
            if (headAfter != null && !IsLineEndingEos(LastToken(members[last]!)))
            {
                outcome = XsReparseOutcome.LexerStateChange;
                return null;
            }
            int lastStart = oldEnd - members[last]!.FullWidth;
            if (TouchesPreprocessorTrivia(members[last]!, lastStart, edit.Start, edit.OldEnd))
            {
                outcome = XsReparseOutcome.PreprocessorTrivia;
                return null;
            }
            // code typed into an excluded branch is excluded too, also where the branch has no disabled text (blank lines, the
            // line break of its last line): the edit must be in active code
            if (!IsInActiveCode(members[last]!, lastStart, edit.Start))
            {
                outcome = XsReparseOutcome.PreprocessorTrivia;
                return null;
            }

            // 2. relex from the range start to its end (shifted by the delta) plus the first lines of what follows; the window
            //    grows when those lines are longer (line continuations, attribute lines). The slice is lexed without the
            //    preprocessor; the disabled regions of the old text are re-applied (XsTokenAdapter.LexSlice). That is exact:
            //    the edit is in active code and touches neither a directive line nor disabled text, and the directive lines of
            //    the range are checked to be unchanged below, so every region keeps its activity and the old disabled spans
            //    (shifted by the delta behind the edit) are the new ones.
            ImmutableArray<XsGreenToken> tokens;
            int boundary;
            bool truncated;
            int windowEnd;
            int lookaheadLines = LookaheadLines;
            var disabledSpans = new List<TextSpan>();
            while (true)
            {
                windowEnd = headAfter is int head && lookaheadLines <= MaxLookaheadLines ? LookaheadEnd(oldText, head, lookaheadLines) + edit.Delta : newText.Length;
                truncated = windowEnd < newText.Length;
                // RangeContainsPreprocessor remains only for disabled text that cannot be mapped: an old disabled span that the
                // edit overlaps, or a span whose bounds are no token boundaries of the relexed slice
                if (!MapDisabledSpans(edit, start, windowEnd, disabledSpans))
                {
                    outcome = XsReparseOutcome.RangeContainsPreprocessor;
                    return null;
                }
                tokens = XsLex.Slice(newText.ToString(TextSpan.FromBounds(start, windowEnd)), edit.Options, disabledSpans, edit.Lexer);
                if (tokens.IsDefault)
                {
                    outcome = XsReparseOutcome.RangeContainsPreprocessor;
                    return null;
                }
                boundary = TokenIndexAt(tokens, newEnd - start);
                if (boundary < 0)
                {
                    outcome = XsReparseOutcome.TokenBoundaryMismatch;
                    return null;
                }
                if (!truncated || LookaheadEnd(tokens, boundary) >= 0)
                {
                    break;
                }
                lookaheadLines *= 4;
            }
            if (TouchesPreprocessorTrivia(tokens, start, edit.Start, edit.NewEnd))
            {
                outcome = XsReparseOutcome.PreprocessorTrivia;
                return null;
            }
            // the directive lines of the range must be those of the old range: a comment edit can hide or reveal one outside
            // the changed span, and the preprocessor would then exclude different code (here or anywhere behind the range)
            if (!SameDirectiveLines(members, first, last, tokens, boundary))
            {
                outcome = XsReparseOutcome.DirectiveLinesChanged;
                return null;
            }
            // the new lexer state at the range end must be fresh too: a block comment or line continuation must not cross it
            if (boundary < tokens.Length && tokens[boundary].Kind != XsSyntaxKind.EndOfFileToken && (boundary == 0 || !IsLineEndingEos(tokens[boundary - 1])))
            {
                outcome = XsReparseOutcome.LexerStateChange;
                return null;
            }

            // 3. the entity before the range (or the container loop) used the first lines of the range: same token kinds
            if (!atFileStart)
            {
                var result = CompareEntityStart(tokens, truncated, edit, start, start + members[first]!.GetLeadingTriviaWidth());
                if (result != XsReparseOutcome.Incremental)
                {
                    outcome = result;
                    return null;
                }
            }

            // 4. nested types: the scans of OuterTypeHasEnd read the type keyword, END and top-level-only entity lines of the
            //    range. Unchanged: every scan keeps its old result, so the enclosing type and the types of the range get theirs
            //    from the old tree. Changed: a scan from in front of the range that crosses it may change, fall back then.
            //    Not compared when no scan crosses the range and no type of the range lacks its END line (the scans of the
            //    range's types then end inside the range, at their END lines).
            bool crossing = loop.ScanCrosses || ScanMayCrossRange(members, first);
            bool sameScanEvents = (crossing || HasTypeWithoutEnd(members, first, last))
                && XsLanguageParser.TypeScanEvents(OldTokens(members, first, last), int.MaxValue, edit.Options)
                    .SequenceEqual(XsLanguageParser.TypeScanEvents(tokens, boundary, edit.Options));
            if (crossing && !sameScanEvents)
            {
                outcome = XsReparseOutcome.TypeScanChanged;
                return null;
            }
            // 4b. dialect classes whose scan does not stop where the scans of step 4 stop (DialectClassScanMayReach):
            //     XPP: whether a CLASS is an XBase++ class is decided by a forward scan over all tokens
            //     (XsLanguageParser.IsXppClassAt) that does not stop at FUNCTION or any other entity. FoxPro: the
            //     nested-type scan from a FoxPro class (ScanTypeEnds) does not stop at FUNCTION, PROCEDURE or their END lines (methods
            //     of the class) and decides whether a type keyword line ends the class. A class in front of the range whose scan may
            //     reach it (no end line, or the range lies inside it) changes when the deciding lines of the range change: fall back
            //     then. The old range is relexed for that (its skipped tokens are trivia in the old tree).
            if (DialectClassScanMayReach(edit.OldRoot, 0, start, edit.Options.Dialect))
            {
                var oldSpans = new List<TextSpan>();
                CollectDisabledSpans(edit.OldRoot, 0, start, oldEnd, oldSpans);
                var oldTokens = ToSliceSpans(oldSpans, start, oldEnd)
                    ? XsLex.Slice(oldText.ToString(TextSpan.FromBounds(start, oldEnd)), edit.Options, oldSpans, edit.Lexer)
                    : default;
                if (oldTokens.IsDefault)
                {
                    outcome = XsReparseOutcome.RangeContainsPreprocessor;
                    return null;
                }
                if (!DialectClassScanEvents(oldTokens, int.MaxValue, edit.Options).SequenceEqual(DialectClassScanEvents(tokens, boundary, edit.Options)))
                {
                    outcome = XsReparseOutcome.TypeScanChanged;
                    return null;
                }
            }
            // the slice parser starts at the nesting depth of the container, as the full parse reaches its members
            var parser = new XsLanguageParser(tokens, edit.Options, edit.Mode, null, edit.Udc, sliceStart: start, initialDepth: loop.Depth)
            {
                EnclosingTypeHasEnd = loop.TypeHasEnd,
            };
            if (sameScanEvents)
            {
                PresetTypeEnds(parser, members, first, last, start, tokens, edit);
            }

            // 5. parse members up to the range end; the last one must end exactly at the old range end plus the delta
            var parsed = new List<MemberDeclarationSyntax>(last - first + 1);
            while (parser.Position < boundary)
            {
                MemberDeclarationSyntax? member;
                try
                {
                    member = ParseInLoop(parser, loop);
                }
                catch (XsLanguageParser.NestingTooDeepException)
                {
                    // an enum member beyond the nesting budget (enum members are no ParseMember, which catches it): the full parse makes
                    // the whole enum one run of tokens there, so the enum is re-parsed as a whole by the caller
                    outcome = XsReparseOutcome.EntityEndMismatch;
                    return null;
                }
                if (member == null)
                {
                    outcome = XsReparseOutcome.EntityEndMismatch;     // the container body ends inside the range
                    return null;
                }
                parsed.Add(member);
            }
            if (parser.Position != boundary || parsed.Count == 0)
            {
                outcome = XsReparseOutcome.EntityEndMismatch;
                return null;
            }
            // reaching the boundary token is not enough: the loop can fold the last tokens of the range into the leading
            // trivia of that token (FoldIntoCurrentToken: stray EOS, attribute lines without an entity behind them), which
            // the splice discards (an end-of-file token of the slice) or does not own (the next entity). The members must
            // cover the whole range, otherwise text would get lost.
            int parsedWidth = 0;
            foreach (var member in parsed)
            {
                parsedWidth += member.FullWidth;
            }
            if (parsedWidth != newEnd - start)
            {
                outcome = XsReparseOutcome.EntityEndMismatch;
                return null;
            }
            if (truncated && parser.TypeEndScanReachedEnd)
            {
                outcome = XsReparseOutcome.LookaheadIncomplete;     // a nested-type scan ran into the end of the slice
                return null;
            }
            outcome = XsReparseOutcome.Incremental;
            return parsed;
        }

        /// <summary>One step of the member loop <paramref name="loop"/>, as the parse of the container runs it (null: the container body ends here).</summary>
        private static MemberDeclarationSyntax? ParseInLoop(XsLanguageParser parser, MemberLoop loop)
        {
            switch (loop.ContainerKind)
            {
                case XsSyntaxKind.CompilationUnit:
                    return parser.ParseMemberDeclaration();
                case XsSyntaxKind.NamespaceDeclaration:
                case XsSyntaxKind.FileScopedNamespaceDeclaration:
                    return parser.ParseNamespaceMemberInLoop();
                case XsSyntaxKind.EnumDeclaration:
                    return parser.ParseEnumMemberInLoop();
                default:
                    return parser.ParseTypeMemberInLoop(loop.ContainerKind);
            }
        }

        private static bool HasEnd(TypeDeclarationSyntax type) => type.End is { } end && !end.EndKeyword.IsMissing;

        /// <summary>An XBase++ class has its ENDCLASS line (Compiler mode gives a missing ENDCLASS token, Ide mode none).</summary>
        private static bool HasEnd(XppClassDeclarationSyntax type) => type.EndKeyword is { IsMissing: false };

        /// <summary>A FoxPro class has its ENDDEFINE or END DEFINE line (Compiler mode gives a missing ENDDEFINE token, Ide mode none).</summary>
        private static bool HasEnd(FoxClassDeclarationSyntax type) => type.EndKeyword is { IsMissing: false };

        /// <summary>
        /// The forward scan that decides a dialect class from a class line in front of <paramref name="position"/> may reach it: a
        /// class of the scan (<see cref="IsDialectScanClass"/>) that starts in front of it and has no end line (its scan went beyond
        /// the class) or contains it (the scan stops at the class's own end line at the latest). Containers (namespaces, types) in
        /// front of the position or containing it are searched as well (the XPP scan does not stop at
        /// END NAMESPACE, so an END-less class inside an earlier namespace can reach the position; the FoxPro scan stops there, the
        /// search is the same, extra fallbacks only). A class with its end line in front of the position decided inside itself.
        /// False outside XPP and FoxPro. <paramref name="container"/> starts at <paramref name="containerStart"/>.
        /// </summary>
        private static bool DialectClassScanMayReach(GreenNode container, int containerStart, int position, XSharpDialect dialect)
        {
            if (dialect is not (XSharpDialect.XPP or XSharpDialect.FoxPro))
            {
                return false;
            }
            MembersOf(container, out var members, out _, out var end);
            int membersEnd = containerStart + container.FullWidth - (end?.FullWidth ?? 0);
            int memberStart = membersEnd - (members.Node?.FullWidth ?? 0);
            for (int i = 0; i < members.Count && memberStart < position; i++)
            {
                var member = members[i]!;
                int memberEnd = memberStart + member.FullWidth;
                bool contains = position < memberEnd;
                switch (member)
                {
                    case var _ when IsDialectScanClass(member, dialect, contains):
                        return true;
                    case NamespaceDeclarationSyntax or TypeDeclarationSyntax when contains:
                        return DialectClassScanMayReach(member, memberStart, position, dialect);
                    case NamespaceDeclarationSyntax or TypeDeclarationSyntax when DialectClassScanMayReach(member, memberStart, position, dialect):
                        // a container in front of the position: none of its members contains the position, so this finds an
                        // END-less class inside it (at any depth)
                        return true;
                }
                memberStart = memberEnd;
            }
            return false;
        }

        /// <summary>
        /// <paramref name="member"/> is a class whose scan (<see cref="DialectClassScanMayReach"/>) may reach a position that it
        /// contains (<paramref name="contains"/>) or that lies behind it when it has no end line. XPP (IsXppClassAt): a CLASS
        /// (TypeDeclarationSyntax with CLASS, no RECORD) or an XBase++ class. FoxPro (the nested-type scan from a FoxPro class): a
        /// FoxPro class.
        /// </summary>
        private static bool IsDialectScanClass(GreenNode member, XSharpDialect dialect, bool contains)
        {
            switch (member)
            {
                case TypeDeclarationSyntax type when dialect == XSharpDialect.XPP:
                    return type.RecordKeyword == null && type.Keyword?.Kind == XsSyntaxKind.CLASS && (contains || !HasEnd(type));
                case XppClassDeclarationSyntax xpp when dialect == XSharpDialect.XPP:
                    return contains || !HasEnd(xpp);
                case FoxClassDeclarationSyntax fox when dialect == XSharpDialect.FoxPro:
                    return contains || !HasEnd(fox);
                default:
                    return false;
            }
        }

        /// <summary>
        /// The events of tokens [0, <paramref name="end"/>) that decide the scan of <see cref="DialectClassScanMayReach"/>:
        /// XsLanguageParser.XppClassScanEvents in XPP, XsLanguageParser.FoxClassScanEvents in FoxPro, none otherwise.
        /// </summary>
        private static List<int> DialectClassScanEvents(ImmutableArray<XsGreenToken> tokens, int end, CSharpParseOptions options)
            => options.Dialect == XSharpDialect.FoxPro ? XsLanguageParser.FoxClassScanEvents(tokens, end, options)
                : XsLanguageParser.XppClassScanEvents(tokens, end, options);

        /// <summary>
        /// A nested-type scan (OuterTypeHasEnd) from a type in front of element <paramref name="first"/> of the same member list
        /// may cross it: an END-less type (VO class) comes before it with no FUNCTION, PROCEDURE, namespace, USING, DEFINE,
        /// _DLL FUNCTION, FoxPro DECLARE ... IN dll, GLOBAL, VOSTRUCT or UNION in between (they stop every scan, as IsAtTopLevelOnlyEntity; an INIT or EXIT
        /// PROCEDURE is a FunctionDeclaration; a file-wide STATIC variable and a file-wide MEMVAR, FIELD or PUBLIC declaration
        /// do not, and a skipped entity is not checked and counts as no stop). A type with its END line ends
        /// its own scan. Scans from in front of the container of the list are covered by <see cref="MemberLoop.ScanCrosses"/>.
        /// </summary>
        private static bool ScanMayCrossRange(MemberList members, int first)
        {
            for (int i = first - 1; i >= 0; i--)
            {
                switch (members[i])
                {
                    case TypeDeclarationSyntax type when !HasEnd(type):
                    case XppClassDeclarationSyntax xpp when !HasEnd(xpp):
                        // an XBase++ class without ENDCLASS: its stop rule asks the scan too (XsLanguageParser.ParseXppMember)
                        return true;
                    case FunctionDeclarationSyntax:
                    case NamespaceDeclarationSyntax:
                    case UsingDirectiveSyntax:
                    case DefineDeclarationSyntax:
                    case DllDeclarationSyntax:
                    case FoxDllDeclarationSyntax:
                    case VoStructDeclarationSyntax:
                        return false;
                    case GlobalDeclarationSyntax global when global.GlobalKeyword != null:
                        // a file-wide STATIC variable (no GLOBAL) is no top-level-only entity and does not stop a scan
                        return false;
                }
            }
            return false;
        }

        private static bool HasTypeWithoutEnd(MemberList members, int first, int last)
        {
            for (int i = first; i <= last; i++)
            {
                if (members[i] is TypeDeclarationSyntax type && !HasEnd(type))
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// Gives the parser the old OuterTypeHasEnd answer of every type among elements <paramref name="first"/>..<paramref name="last"/>
        /// whose scan start lies outside the edit (by the position of the token text; the scan events of the range are unchanged).
        /// The scan start of a type is the token behind its AttributeLists (its first modifier or keyword), the token
        /// XsLanguageParser.ScanTypeEnds records and ParseTypeDeclaration keys the answer by. An XBase++ class of the range gets no
        /// preset: its ENDCLASS in the tree and the scan's answer can differ for a stray END line (END CLASS in
        /// its body, ENDCLASS behind the file-level methods that ended it), so the parser of the slice scans for itself, and a
        /// scan that runs into the end of a truncated slice falls back (LookaheadIncomplete).
        /// </summary>
        private static void PresetTypeEnds(XsLanguageParser parser, MemberList members, int first, int last, int start,
            ImmutableArray<XsGreenToken> tokens, Edit edit)
        {
            int position = start;
            for (int i = first; i <= last; i++)
            {
                var member = members[i]!;
                if (member is TypeDeclarationSyntax type)
                {
                    int textStart = position + ScanStartOffset(type);
                    int mapped = textStart < edit.Start ? textStart : textStart >= edit.OldEnd ? textStart + edit.Delta : -1;
                    int index = mapped < 0 ? -1 : TokenIndexAtTextStart(tokens, mapped - start);
                    if (index >= 0)
                    {
                        parser.PresetTypeHasEnd(index, HasEnd(type));
                    }
                }
                position += member.FullWidth;
            }
        }

        /// <summary>
        /// The offset (from the start of <paramref name="type"/>) of the text of its first token behind the AttributeLists: the
        /// full width of the lists plus the leading trivia of the next token (also attribute lines folded into it).
        /// </summary>
        private static int ScanStartOffset(TypeDeclarationSyntax type)
        {
            int offset = type.AttributeLists.Node?.FullWidth ?? 0;
            for (int slot = 1; slot < type.SlotCount; slot++)
            {
                var node = type.GetSlot(slot);
                if (node != null && node.FullWidth > 0)
                {
                    return offset + node.GetLeadingTriviaWidth();
                }
            }
            return offset;
        }

        /// <summary>The index of the token whose text (behind its leading trivia) starts at <paramref name="offset"/>, or -1.</summary>
        private static int TokenIndexAtTextStart(ImmutableArray<XsGreenToken> tokens, int offset)
        {
            int position = 0;
            for (int i = 0; i < tokens.Length; i++)
            {
                int textStart = position + tokens[i].GetLeadingTriviaWidth();
                if (textStart == offset)
                {
                    return i;
                }
                if (textStart > offset)
                {
                    return -1;
                }
                position += tokens[i].FullWidth;
            }
            return -1;
        }

        /// <summary>
        /// The tokens of the old elements <paramref name="first"/>..<paramref name="last"/> that have text (missing tokens are
        /// left out; tokens the parser folded into trivia are not there: skipped tokens, attributes, blank lines, none of which
        /// can start a line that TypeScanEvents reacts to).
        /// </summary>
        private static ImmutableArray<XsGreenToken> OldTokens(MemberList members, int first, int last)
        {
            var builder = ImmutableArray.CreateBuilder<XsGreenToken>();
            for (int i = first; i <= last; i++)
            {
                CollectTokens(members[i]!, builder);
            }
            return builder.ToImmutable();
        }

        /// <summary>
        /// The tokens of <paramref name="root"/> that are not missing, in order. An explicit stack instead of recursion: a long
        /// operator chain nests one node per operand.
        /// </summary>
        private static void CollectTokens(GreenNode root, ImmutableArray<XsGreenToken>.Builder tokens)
        {
            var stack = new Stack<GreenNode>();
            stack.Push(root);
            while (stack.Count > 0)
            {
                var node = stack.Pop();
                if (node is XsGreenToken token)
                {
                    if (!token.IsMissing)
                    {
                        tokens.Add(token);
                    }
                    continue;
                }
                for (int i = node.SlotCount - 1; i >= 0; i--)
                {
                    var child = node.GetSlot(i);
                    if (child != null)
                    {
                        stack.Push(child);      // the first child on top: text order
                    }
                }
            }
        }

        private static bool IsLineEndingEos(XsGreenToken? token)
            => token is { Kind: XsSyntaxKind.EOS } eos && EndsWithLineBreak(eos.Text) && eos.TrailingTrivia == null;

        /// <summary>
        /// Compares the token kinds of the first lines of the entity (see <see cref="LookaheadEnd(ImmutableArray{XsGreenToken}, int)"/>)
        /// in the new tokens with those of the old text (lexed with the disabled regions of the old tree). Returns Incremental
        /// when they are equal.
        /// </summary>
        private static XsReparseOutcome CompareEntityStart(ImmutableArray<XsGreenToken> tokens, bool truncated, Edit edit,
            int memberStart, int oldFirstToken)
        {
            var oldText = edit.OldText;
            int newEnd = LookaheadEnd(tokens, 0);
            if (newEnd < 0 && truncated)
            {
                return XsReparseOutcome.LookaheadIncomplete;
            }
            // the change is behind those lines, so their tokens did not change, provided they end with a line break: the text up
            // to it is the old text, and the lexer decides nothing in it from what follows the line break. A ';' that ends them
            // is no such end: whether ';' is an EOS or a line continuation (trivia) depends on the rest of its physical line, so
            // text typed behind it can turn the old continued line "GET ;⏎..." into the new first line "GET ;" (an accessor
            // line that ends the previous PROPERTY or EVENT differently); compare the old tokens then.
            if (newEnd >= 0 && IsLineEndingEos(tokens[newEnd - 1]) && memberStart + FullWidth(tokens, 0, newEnd) <= edit.Start)
            {
                return XsReparseOutcome.Incremental;
            }
            ImmutableArray<XsGreenToken> oldTokens;
            int oldEnd;
            int lookaheadLines = LookaheadLines;
            var disabledSpans = new List<TextSpan>();
            while (true)
            {
                int oldWindowEnd = lookaheadLines <= MaxLookaheadLines ? LookaheadEnd(oldText, oldFirstToken, lookaheadLines) : oldText.Length;
                disabledSpans.Clear();
                CollectDisabledSpans(edit.OldRoot, 0, memberStart, oldWindowEnd, disabledSpans);
                if (!ToSliceSpans(disabledSpans, memberStart, oldWindowEnd))
                {
                    return XsReparseOutcome.RangeContainsPreprocessor;
                }
                oldTokens = XsLex.Slice(oldText.ToString(TextSpan.FromBounds(memberStart, oldWindowEnd)), edit.Options, disabledSpans, edit.Lexer);
                if (oldTokens.IsDefault)
                {
                    return XsReparseOutcome.RangeContainsPreprocessor;
                }
                oldEnd = LookaheadEnd(oldTokens, 0);
                if (oldEnd >= 0 || oldWindowEnd >= oldText.Length)
                {
                    break;
                }
                lookaheadLines *= 4;
            }
            if (newEnd < 0)
            {
                newEnd = tokens.Length;
            }
            if (oldEnd < 0)
            {
                oldEnd = oldTokens.Length;
            }
            if (newEnd != oldEnd)
            {
                return XsReparseOutcome.EntityStartChanged;
            }
            for (int i = 0; i < newEnd; i++)
            {
                if (tokens[i].Kind != oldTokens[i].Kind)
                {
                    return XsReparseOutcome.EntityStartChanged;
                }
            }
            return XsReparseOutcome.Incremental;
        }

        /// <summary>
        /// End (exclusive token index) of the tokens that the boundary checks of the parser can look at when they start at
        /// <paramref name="from"/>: stray EOS tokens, then the lines that start with an attribute group (attributes on lines of
        /// their own) and the line behind them (the entity line or an END line). AttributesLength, IsAtTopLevelOnlyEntity,
        /// IsAtTypeEndLine, IsAtNamespaceEndLine and the enum loop (EnumBodyLineAtCursor) all read any number of attribute lines.
        /// Returns -1 when the tokens end (or reach the end-of-file token) before that.
        /// </summary>
        private static int LookaheadEnd(ImmutableArray<XsGreenToken> tokens, int from)
        {
            int i = from;
            while (i < tokens.Length && tokens[i].Kind == XsSyntaxKind.EOS)
            {
                i++;
            }
            bool lineStart = true;
            bool attributeLine = false;
            for (; i < tokens.Length; i++)
            {
                var kind = tokens[i].Kind;
                if (kind == XsSyntaxKind.EndOfFileToken)
                {
                    return -1;
                }
                if (lineStart)
                {
                    attributeLine = kind == XsSyntaxKind.LBRKT;
                    lineStart = false;
                }
                if (kind == XsSyntaxKind.EOS)
                {
                    if (!attributeLine)
                    {
                        return i + 1;
                    }
                    lineStart = true;
                }
            }
            return -1;
        }

        /// <summary>The position behind the line of <paramref name="position"/> and the <paramref name="lookaheadLines"/> lines after it.</summary>
        private static int LookaheadEnd(SourceText text, int position, int lookaheadLines)
        {
            int length = text.Length;
            int lines = 0;
            int i = position;
            while (i < length)
            {
                char ch = text[i++];
                if (ch == '\n' || (ch == '\r' && (i >= length || text[i] != '\n')))
                {
                    if (++lines > lookaheadLines)
                    {
                        break;
                    }
                }
            }
            return i;
        }

        private static int FullWidth(ImmutableArray<XsGreenToken> tokens, int from, int to)
        {
            int width = 0;
            for (int i = from; i < to; i++)
            {
                width += tokens[i].FullWidth;
            }
            return width;
        }

        /// <summary>The index of the token that starts (with its leading trivia) at <paramref name="offset"/>, or -1 when a token spans it.</summary>
        private static int TokenIndexAt(ImmutableArray<XsGreenToken> tokens, int offset)
        {
            int position = 0;
            for (int i = 0; i < tokens.Length; i++)
            {
                if (position == offset)
                {
                    return i;
                }
                if (position > offset)
                {
                    return -1;
                }
                position += tokens[i].FullWidth;
            }
            return position == offset ? tokens.Length : -1;
        }

        /// <summary>The last token of a node that has text (missing tokens are skipped).</summary>
        private static XsGreenToken? LastToken(GreenNode node)
        {
            // a loop, not recursion: a right-nested chain can be as deep as it is long
            while (true)
            {
                if (node is XsGreenToken token)
                {
                    return token;
                }
                GreenNode? last = null;
                for (int i = node.SlotCount - 1; i >= 0; i--)
                {
                    var child = node.GetSlot(i);
                    if (child != null && child.FullWidth > 0)
                    {
                        last = child;
                        break;
                    }
                }
                if (last == null)
                {
                    return null;
                }
                node = last;
            }
        }

        private static bool IsLineBreak(char ch) => ch == '\n' || ch == '\r';

        private static bool EndsWithLineBreak(string text) => text.Length > 0 && IsLineBreak(text[text.Length - 1]);

        // ---------------------------------------------------------------------------------------------------------
        // Fallback triggers
        // ---------------------------------------------------------------------------------------------------------

        /// <summary>
        /// True when <paramref name="position"/> (inside <paramref name="node"/>, which starts at <paramref name="nodeStart"/>)
        /// is in active code. The activity of the code changes only at directive lines, so a position is active when no
        /// directive line or disabled text lies between it and an active token: the token whose text or trailing trivia holds
        /// it, otherwise (leading trivia) the previous token or the start of the file, or the token the trivia belongs to.
        /// False when the stretch between the directives around it holds trivia only: an excluded branch of blank lines, or
        /// the line break behind the last excluded line, has no disabled text, but code typed there is excluded.
        /// Every <see cref="XsSyntaxKind.PreprocessorLineTrivia"/> counts as a boundary, although only the #if family
        /// (#if, #ifdef, #ifndef, #else, #endif) changes the activity: a #define, #include, #command, #region ... line is
        /// treated as one too. That is conservative: it can only report inactive code where the code is active, which costs
        /// an extra fallback (<see cref="XsReparseOutcome.PreprocessorTrivia"/>), never a wrong incremental parse.
        /// </summary>
        private static bool IsInActiveCode(GreenNode node, int nodeStart, int position)
        {
            while (node is not XsGreenToken)
            {
                GreenNode? next = null;
                for (int i = 0; i < node.SlotCount; i++)
                {
                    var child = node.GetSlot(i);
                    if (child == null)
                    {
                        continue;
                    }
                    if (position < nodeStart + child.FullWidth)
                    {
                        next = child;
                        break;
                    }
                    nodeStart += child.FullWidth;
                }
                if (next == null)
                {
                    return false;
                }
                node = next;
            }
            var token = (XsGreenToken)node;
            if (position >= nodeStart + token.GetLeadingTriviaWidth())
            {
                return true;        // the token text or its trailing trivia: the token is on the same line
            }
            var leading = token.LeadingTrivia!;
            int count = leading.IsList ? leading.SlotCount : 1;
            int index = 0;
            int elementStart = nodeStart;
            for (; index < count; index++)
            {
                int width = (leading.IsList ? leading.GetSlot(index)! : leading).FullWidth;
                if (position < elementStart + width)
                {
                    break;
                }
                elementStart += width;
            }
            bool directiveBefore = false;
            bool directiveAfter = false;
            for (int i = 0; i < count; i++)
            {
                var kind = (XsSyntaxKind)(leading.IsList ? leading.GetSlot(i)! : leading).RawKind;
                if (kind == XsSyntaxKind.PreprocessorLineTrivia || kind == XsSyntaxKind.DisabledTextTrivia)
                {
                    if (i == index)
                    {
                        return false;       // inside a directive line or disabled text (the callers exclude that before)
                    }
                    if (i < index)
                    {
                        directiveBefore = true;
                    }
                    else
                    {
                        directiveAfter = true;
                    }
                }
            }
            return !directiveBefore || (!directiveAfter && token.Text.Length > 0);
        }

        /// <summary>
        /// The disabled spans of the old text in the window [<paramref name="start"/>, <paramref name="windowEnd"/>) of the
        /// new text, relative to <paramref name="start"/>: the DisabledTextTrivia of the old tree, shifted by the delta where they
        /// lie behind the edit, cut at the window end. False when a span cannot be mapped (the edit overlaps it).
        /// </summary>
        private static bool MapDisabledSpans(Edit edit, int start, int windowEnd, List<TextSpan> spans)
        {
            spans.Clear();
            CollectDisabledSpans(edit.OldRoot, 0, start, windowEnd - edit.Delta, spans);
            for (int i = 0; i < spans.Count; i++)
            {
                var span = spans[i];
                if (span.End <= edit.Start)
                {
                    continue;
                }
                if (span.Start < edit.OldEnd)
                {
                    return false;
                }
                spans[i] = new TextSpan(span.Start + edit.Delta, span.Length);
            }
            return ToSliceSpans(spans, start, windowEnd);
        }

        /// <summary>
        /// Makes the spans relative to <paramref name="start"/> and cuts them at <paramref name="end"/>. False when one starts
        /// before <paramref name="start"/> (cannot happen: a slice starts at an entity, trivia never cross entities).
        /// </summary>
        private static bool ToSliceSpans(List<TextSpan> spans, int start, int end)
        {
            for (int i = 0; i < spans.Count; i++)
            {
                var span = spans[i];
                if (span.Start < start)
                {
                    return false;
                }
                spans[i] = TextSpan.FromBounds(span.Start - start, Math.Min(span.End, end) - start);
            }
            return true;
        }

        /// <summary>
        /// Adds the spans of the DisabledTextTrivia of <paramref name="root"/> that overlap [start, end) to <paramref name="spans"/>, in
        /// text order. An explicit stack instead of recursion: a long operator chain nests one node per operand.
        /// </summary>
        private static void CollectDisabledSpans(GreenNode root, int rootStart, int start, int end, List<TextSpan> spans)
        {
            var stack = new Stack<(GreenNode Node, int Start)>();
            var children = new List<(GreenNode Node, int Start)>();
            stack.Push((root, rootStart));
            while (stack.Count > 0)
            {
                var (node, nodeStart) = stack.Pop();
                if (node is XsGreenToken token)
                {
                    int position = nodeStart;
                    CollectDisabledSpans(token.LeadingTrivia, ref position, start, end, spans);
                    position += token.Text.Length;
                    CollectDisabledSpans(token.TrailingTrivia, ref position, start, end, spans);
                    continue;
                }
                children.Clear();
                int childStart = nodeStart;
                for (int i = 0; i < node.SlotCount; i++)
                {
                    var child = node.GetSlot(i);
                    if (child == null)
                    {
                        continue;
                    }
                    if (childStart >= end)
                    {
                        break;
                    }
                    int childEnd = childStart + child.FullWidth;
                    if (childEnd > start)
                    {
                        children.Add((child, childStart));
                    }
                    childStart = childEnd;
                }
                for (int i = children.Count - 1; i >= 0; i--)
                {
                    stack.Push(children[i]);     // the first child on top: text order
                }
            }
        }

        private static void CollectDisabledSpans(GreenNode? trivia, ref int position, int start, int end, List<TextSpan> spans)
        {
            if (trivia == null)
            {
                return;
            }
            if (trivia.IsList)
            {
                for (int i = 0; i < trivia.SlotCount; i++)
                {
                    CollectDisabledSpans(trivia.GetSlot(i), ref position, start, end, spans);
                }
                return;
            }
            int triviaStart = position;
            position += trivia.FullWidth;
            if ((XsSyntaxKind)trivia.RawKind == XsSyntaxKind.DisabledTextTrivia && triviaStart < end && position > start)
            {
                spans.Add(TextSpan.FromBounds(triviaStart, position));
            }
        }

        /// <summary>
        /// The preprocessor lines (in order, by text) of the old elements <paramref name="first"/>..<paramref name="last"/>
        /// equal those of the new tokens before <paramref name="boundary"/>.
        /// </summary>
        private static bool SameDirectiveLines(MemberList members, int first, int last, ImmutableArray<XsGreenToken> tokens, int boundary)
        {
            List<string>? oldLines = null;
            for (int i = first; i <= last; i++)
            {
                CollectDirectiveLines(members[i]!, ref oldLines);
            }
            List<string>? newLines = null;
            for (int i = 0; i < boundary; i++)
            {
                CollectDirectiveLines(tokens[i], ref newLines);
            }
            if (oldLines == null || newLines == null)
            {
                return oldLines == null && newLines == null;
            }
            if (oldLines.Count != newLines.Count)
            {
                return false;
            }
            for (int i = 0; i < oldLines.Count; i++)
            {
                if (!string.Equals(oldLines[i], newLines[i], StringComparison.Ordinal))
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>
        /// Adds the text of every <see cref="XsSyntaxKind.PreprocessorLineTrivia"/> of <paramref name="root"/> to <paramref name="lines"/>
        /// (created on the first one), in order. An explicit stack instead of recursion: a long operator chain nests one node per
        /// operand.
        /// </summary>
        private static void CollectDirectiveLines(GreenNode? root, ref List<string>? lines)
        {
            var stack = new Stack<GreenNode>();
            if (root != null)
            {
                stack.Push(root);
            }
            while (stack.Count > 0)
            {
                var node = stack.Pop();
                if (node is XsGreenToken token)
                {
                    // the trailing trivia first: the leading trivia on top comes out first
                    if (token.TrailingTrivia != null)
                    {
                        stack.Push(token.TrailingTrivia);
                    }
                    if (token.LeadingTrivia != null)
                    {
                        stack.Push(token.LeadingTrivia);
                    }
                    continue;
                }
                if ((XsSyntaxKind)node.RawKind == XsSyntaxKind.PreprocessorLineTrivia)
                {
                    (lines ??= new List<string>()).Add(node.ToFullString());
                    continue;
                }
                for (int i = node.SlotCount - 1; i >= 0; i--)
                {
                    var child = node.GetSlot(i);
                    if (child != null)
                    {
                        stack.Push(child);
                    }
                }
            }
        }

        /// <summary>
        /// A preprocessor line or disabled text of the old node overlaps the range [start, end).
        /// </summary>
        private static bool TouchesPreprocessorTrivia(GreenNode root, int rootStart, int start, int end)
        {
            // an explicit stack instead of recursion: a long operator chain nests one node per operand
            var stack = new Stack<(GreenNode Node, int Start)>();
            var children = new List<(GreenNode Node, int Start)>();
            stack.Push((root, rootStart));
            while (stack.Count > 0)
            {
                var (node, nodeStart) = stack.Pop();
                if (node is XsGreenToken token)
                {
                    if (TouchesPreprocessorTrivia(token, nodeStart, start, end))
                    {
                        return true;
                    }
                    continue;
                }
                children.Clear();
                int childStart = nodeStart;
                for (int i = 0; i < node.SlotCount; i++)
                {
                    var child = node.GetSlot(i);
                    if (child == null)
                    {
                        continue;
                    }
                    int childEnd = childStart + child.FullWidth;
                    if (childStart > end)
                    {
                        break;
                    }
                    if (childEnd >= start)
                    {
                        children.Add((child, childStart));
                    }
                    childStart = childEnd;
                }
                for (int i = children.Count - 1; i >= 0; i--)
                {
                    stack.Push(children[i]);
                }
            }
            return false;
        }

        /// <summary>A preprocessor line or disabled text of the new tokens (which start at <paramref name="tokensStart"/>) overlaps [start, end).</summary>
        private static bool TouchesPreprocessorTrivia(ImmutableArray<XsGreenToken> tokens, int tokensStart, int start, int end)
        {
            int position = tokensStart;
            foreach (var token in tokens)
            {
                if (position > end)
                {
                    break;
                }
                int tokenEnd = position + token.FullWidth;
                if (tokenEnd >= start && TouchesPreprocessorTrivia(token, position, start, end))
                {
                    return true;
                }
                position = tokenEnd;
            }
            return false;
        }

        private static bool TouchesPreprocessorTrivia(XsGreenToken token, int tokenStart, int start, int end)
        {
            int position = tokenStart;
            if (TouchesPreprocessorTrivia(token.LeadingTrivia, ref position, start, end))
            {
                return true;
            }
            position += token.Text.Length;
            return TouchesPreprocessorTrivia(token.TrailingTrivia, ref position, start, end);
        }

        private static bool TouchesPreprocessorTrivia(GreenNode? trivia, ref int position, int start, int end)
        {
            if (trivia == null)
            {
                return false;
            }
            if (trivia.IsList)
            {
                for (int i = 0; i < trivia.SlotCount; i++)
                {
                    if (TouchesPreprocessorTrivia(trivia.GetSlot(i), ref position, start, end))
                    {
                        return true;
                    }
                }
                return false;
            }
            int triviaStart = position;
            position += trivia.FullWidth;
            var kind = (XsSyntaxKind)trivia.RawKind;
            // [start, end) overlaps [triviaStart, position); an insert (start == end) overlaps when it is inside the trivia
            return (kind == XsSyntaxKind.DisabledTextTrivia || kind == XsSyntaxKind.PreprocessorLineTrivia)
                && triviaStart < Math.Max(end, start + 1) && start < position;
        }
    }
}
