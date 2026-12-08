//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using static XSharp.Syntax.Ide.XsParserConventions;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// Builds <see cref="IdeFile.Entities"/> from a new-parser tree, following the conventions of XsParser that consumers
    /// depend on: entities in document order with partial class parts kept apart, the code model's
    /// Kind and Modifiers names, USUAL for a missing type, XsParser's SourceCode, BlockTokens and XmlComments formats and its
    /// span rules. The known XsParser bugs are not reproduced.
    /// </summary>
    /// <remarks>
    /// Span rules:
    /// <list type="bullet">
    /// <item>Start: the first token of the entity (the first '[' of its AttributeLists, else its first modifier or keyword);
    /// for a field, the declarator's name.</item>
    /// <item>End: the token that closes it (END CLASS: CLASS; a one-token end keyword: the EOS after it), otherwise the last
    /// token before the next entity, that is the last (non-missing) token of the entity's node. A FUNCTION or PROCEDURE that
    /// is the last entity of the file ends at the end-of-file token (stop = length - 1), as in XsParser.</item>
    /// <item>Q11 (mirrored): a multi-line entity closed by an END line of an enclosing entity (END CLASS, END NAMESPACE) ends
    /// at the token before its final EOS. It does not apply to single-line entities (fields, single-line properties):
    /// XsParser pushes only entities with SingleLine = FALSE on its entity stack (Parse: IF ! entity:SingleLine
    /// _EntityStack:Push), and only the entities it pops at an END line get WithEnd(tokenBefore). A single-line entity gets
    /// its end only from the next entity (WithEnd of the last entity), see Q3/Q4.</item>
    /// <item>An entity with its own END line (END METHOD, END FUNCTION, END CLASS of a class without members, ...) that another
    /// entity follows directly ends at the EOS of that END line (mirrored): XsParser ends it at the END line's second token
    /// (Parse, IsEndOfEntity branch: WithEnd(Lt2)), but when the next entity starts, the last entity of the EntityList gets
    /// WithEnd(tokenBefore), the EOS before the next entity (Parse :250-268), the same rule as for entities without END line.
    /// It does not apply when an END line of an enclosing entity or a pseudo-entity comes first (ParsePPLine and USING add
    /// to the EntityList without WithEnd), see Q4/Q14.</item>
    /// <item>The end column is exclusive (TextRange.WithEnd); parameter spans have an inclusive end column (TextRange constructor).</item>
    /// </list>
    /// The pseudo-entities (preprocessor directives, standalone attributes) come from <see cref="PseudoEntityBuilder"/> and
    /// are merged in document order. A real entity followed by a pseudo-entity keeps its own end here; XsParser leaves it
    /// at its header (Q13/Q14, not reproduced). Not built: the entities the new parser does not parse (they are
    /// SkippedEntity nodes and reported as unsupported).
    /// USING lines are built here but merged like pseudo-entities: XsParser.ParseUsing adds them to the EntityList without
    /// ending the last entity (Q14), and a real entity that follows one directly ends it at its EOS (WithEnd).
    /// The Namespace of a type is the names of all enclosing NamespaceDeclaration nodes joined with "." (XsParser keeps only
    /// the innermost one, Q13); that of a nested type is the FullName of the enclosing type.
    /// </remarks>
    internal sealed class EntityBuilder
    {

        private readonly XsSyntaxTree _tree;
        private readonly SourceText _text;
        private readonly List<IdeEntity> _entities = new List<IdeEntity>();
        private readonly List<string> _namespaces = new List<string>();

        // the FullName (XsParser: XTypeExtensions.GetFullName) of the enclosing types, the innermost last: the Namespace of a nested type
        private readonly List<string> _typeFullNames = new List<string>();

        // the last FUNCTION, PROCEDURE or _DLL FUNCTION/PROCEDURE added, when nothing was added after it (candidate for the end-of-file rule)
        private IdeEntity _lastFunction;

        // entities ended at the keyword of their own END line, with the span up to that line's EOS (see ApplyFollowingEntityRule)
        private readonly List<(IdeEntity Entity, IdeSpan EosSpan, int EosEnd)> _endLineEntities = new List<(IdeEntity, IdeSpan, int)>();

        // start offsets of the skipped declarations that XsParser parses as entities (not END lines, not USING)
        private readonly List<int> _skippedEntityStarts = new List<int>();

        // USING directives: XsParser adds them to the EntityList without ending the last entity, like a pseudo-entity
        private readonly List<PseudoEntity> _usings = new List<PseudoEntity>();

        // the first token of the declaration of entities whose span starts at a declarator (fields, globals): the line start
        // XsParser's _start and tokenBefore refer to (see DeclarationStart)
        private readonly Dictionary<IdeEntity, int> _declarationStarts = new Dictionary<IdeEntity, int>();

        // the LocalFunc / LocalProc entities: XsParser never ends another entity at them, nor them at another entity (see AddLocalFunctions)
        private readonly HashSet<IdeEntity> _localEntities = new HashSet<IdeEntity>();

        // the file-level XBase++ method implementations, attached to their class after the walk (ApplyXppAttachRule): the entity,
        // the ClassName prefix (null without one) and the parent path of the scope it stands in (the fallback); null until the
        // first one (outside XPP there is none: no list per builder on the Core keystroke path)
        private List<(IdeEntity Entity, string ClassName, string Fallback)> _xppImplementations;

        private void AddXppImplementation(IdeEntity entity, string className, string fallback)
            => (_xppImplementations ??= new List<(IdeEntity, string, string)>()).Add((entity, className, fallback));

        // BuildMember: the member left _lastFunction as it was (MemberFragment.LastFunctionUnchanged)
        private static readonly IdeEntity s_unchanged = new IdeEntity();

        private EntityBuilder(XsSyntaxTree tree)
        {
            _tree = tree;
            _text = tree.Text;
        }

        /// <param name="pseudoEntities">The pseudo-entities of the tree (<see cref="PseudoEntityBuilder"/>), in document order.</param>
        public static List<IdeEntity> Build(XsSyntaxTree tree, List<PseudoEntity> pseudoEntities)
        {
            var builder = new EntityBuilder(tree);
            builder.Visit(tree.Root.Members, new List<string>(), false);
            return builder.ApplyFileRules(pseudoEntities, null);
        }

        /// <summary>
        /// The entity part of the fragment of one member: what <see cref="Build"/> adds to its state
        /// for <paramref name="member"/>, with <paramref name="context"/> as the state <see cref="Visit"/> passes in from
        /// outside. A container (namespace, class, structure, interface) adds its own entity and does not descend; its
        /// <see cref="MemberFragment.Inner"/> is the context of its member list.
        /// </summary>
        public static MemberFragment BuildMember(XsSyntaxTree tree, MemberDeclarationSyntax member, MemberContext context)
        {
            var builder = new EntityBuilder(tree);
            builder._namespaces.AddRange(context.Namespaces);
            builder._typeFullNames.AddRange(context.TypeFullNames);
            builder._lastFunction = s_unchanged;
            var fragment = new MemberFragment();
            if (builder.VisitMember(member, context.Parents, context.BeforeEndLine, out var scope))
            {
                var namespaces = context.Namespaces;
                if (scope.Namespace != null)
                {
                    namespaces = new List<string>(namespaces) { scope.Namespace };
                }
                var typeFullNames = context.TypeFullNames;
                if (scope.TypeFullName != null)
                {
                    typeFullNames = new List<string>(typeFullNames) { scope.TypeFullName };
                }
                fragment.Inner = MemberContext.Scope(scope.Parents, namespaces, typeFullNames, scope.ClosedByEndLine);
            }
            var entities = fragment.Entities;
            entities.AddRange(builder._entities);
            foreach (var u in builder._usings)
            {
                fragment.UsingIndices.Add(entities.Count);
                entities.Add(u.Entity);
            }
            var index = new Dictionary<IdeEntity, int>(entities.Count);
            for (int i = 0; i < entities.Count; i++)
            {
                index[entities[i]] = i;
            }
            foreach (var (entity, eosSpan, eosEnd) in builder._endLineEntities)
            {
                fragment.EndLineEntities.Add((index[entity], eosSpan, eosEnd));
            }
            fragment.SkippedEntityStarts.AddRange(builder._skippedEntityStarts);
            foreach (var pair in builder._declarationStarts)
            {
                fragment.DeclarationStarts[index[pair.Key]] = pair.Value;
            }
            foreach (var entity in builder._entities)
            {
                if (builder._localEntities.Contains(entity))
                {
                    fragment.LocalEntityIndices.Add(index[entity]);
                }
            }
            if (builder._xppImplementations != null)
            {
                foreach (var (entity, className, fallback) in builder._xppImplementations)
                {
                    fragment.AddXppImplementation(index[entity], className, fallback);
                }
            }
            fragment.LastFunction = builder._lastFunction == s_unchanged ? MemberFragment.LastFunctionUnchanged
                : builder._lastFunction == null ? MemberFragment.LastFunctionReset
                : index[builder._lastFunction];
            return fragment;
        }

        /// <summary>
        /// The entities of a tree joined from the fragments of its members: the state of
        /// <paramref name="fragments"/>, in the order <see cref="Visit"/> visits the members, then the file-level rules of
        /// <see cref="Build"/> (<see cref="ApplyUsingEndRule"/> on the new tree, <see cref="ApplyFollowingEntityRule"/>,
        /// <see cref="ApplyEndOfFileRule"/>, <see cref="Merge"/>). The rules change the entities in place, so
        /// <paramref name="fragments"/> must be copies (<see cref="MemberFragment.Shifted"/>), never cached fragments.
        /// </summary>
        /// <param name="pseudo">The pseudo-entities of the tree, in document order (<see cref="PseudoEntityBuilder.Join"/>).</param>
        /// <param name="stats">Receives <see cref="IdeUpdateStats.FollowingRuleMs"/>.</param>
        public static List<IdeEntity> Join(XsSyntaxTree tree, IReadOnlyList<MemberFragment> fragments, List<PseudoEntity> pseudo, IdeUpdateStats stats)
        {
            var builder = new EntityBuilder(tree);
            foreach (var fragment in fragments)
            {
                var entities = fragment.Entities;
                for (int i = 0; i < entities.Count; i++)
                {
                    if (fragment.UsingIndices.Contains(i))
                    {
                        builder._usings.Add(new PseudoEntity { Entity = entities[i] });
                    }
                    else
                    {
                        builder._entities.Add(entities[i]);
                    }
                }
                foreach (var (entity, eosSpan, eosEnd) in fragment.EndLineEntities)
                {
                    builder._endLineEntities.Add((entities[entity], eosSpan, eosEnd));
                }
                builder._skippedEntityStarts.AddRange(fragment.SkippedEntityStarts);
                foreach (var pair in fragment.DeclarationStarts)
                {
                    builder._declarationStarts[entities[pair.Key]] = pair.Value;
                }
                foreach (var i in fragment.LocalEntityIndices)
                {
                    builder._localEntities.Add(entities[i]);
                }
                var xppImplementations = fragment.XppImplementations;
                for (int x = 0; x < xppImplementations.Count; x++)
                {
                    var (i, className, fallback) = xppImplementations[x];
                    builder.AddXppImplementation(entities[i], className, fallback);
                }
                if (fragment.LastFunction == MemberFragment.LastFunctionReset)
                {
                    builder._lastFunction = null;
                }
                else if (fragment.LastFunction >= 0)
                {
                    builder._lastFunction = entities[fragment.LastFunction];
                }
            }
            return builder.ApplyFileRules(pseudo, stats);
        }

        /// <summary>The rules that need the whole file, then the merge with the pseudo-entities (the end of <see cref="Build"/> and <see cref="Join"/>).</summary>
        /// <param name="stats">Receives <see cref="IdeUpdateStats.FollowingRuleMs"/>; null from <see cref="Build"/>.</param>
        private List<IdeEntity> ApplyFileRules(List<PseudoEntity> pseudoEntities, IdeUpdateStats stats)
        {
            if (_xppImplementations != null)
            {
                ApplyXppAttachRule();
            }
            if (_usings.Count > 0)
            {
                ApplyUsingEndRule(pseudoEntities);
                pseudoEntities = pseudoEntities.Concat(_usings).OrderBy(p => p.Entity.Span.Start).ToList();
            }
            long t = System.Diagnostics.Stopwatch.GetTimestamp();
            ApplyFollowingEntityRule(pseudoEntities);
            if (stats != null)
            {
                stats.FollowingRuleMs = IdeUpdateStats.Since(ref t);
            }
            ApplyEndOfFileRule(pseudoEntities);
            return Merge(_entities, pseudoEntities);
        }

        /// <summary>
        /// The entities and the pseudo-entities in document order (XsParser's EntityList). A standalone attribute that a real
        /// entity follows directly ends at the EOS of its line (<see cref="PseudoEntity.SpanBeforeEntity"/>).
        /// </summary>
        private static List<IdeEntity> Merge(List<IdeEntity> entities, List<PseudoEntity> pseudoEntities)
        {
            var result = new List<IdeEntity>(entities.Count + pseudoEntities.Count);
            int e = 0;
            for (int p = 0; p < pseudoEntities.Count; p++)
            {
                var pseudo = pseudoEntities[p];
                while (e < entities.Count && entities[e].Span.Start < pseudo.Entity.Span.Start)
                {
                    result.Add(entities[e++]);
                }
                bool entityFollows = e < entities.Count
                    && (p + 1 == pseudoEntities.Count || entities[e].Span.Start < pseudoEntities[p + 1].Entity.Span.Start);
                if (entityFollows && pseudo.SpanBeforeEntity != null)
                {
                    pseudo.Entity.Span = pseudo.SpanBeforeEntity;
                }
                result.Add(pseudo.Entity);
            }
            while (e < entities.Count)
            {
                result.Add(entities[e++]);
            }
            return result;
        }

        // ---- walk ----

        /// <summary>The state the members of a container (<see cref="MembersOf"/>) are built with (see <see cref="VisitMember"/>).</summary>
        private readonly struct MemberScope
        {
            public MemberScope(List<string> parents, string ns, string typeFullName, bool closedByEndLine)
            {
                Parents = parents;
                Namespace = ns;
                TypeFullName = typeFullName;
                ClosedByEndLine = closedByEndLine;
            }

            public List<string> Parents { get; }

            /// <summary>The name pushed on the namespace stack for the members; null when none is.</summary>
            public string Namespace { get; }

            /// <summary>The FullName pushed on the type stack for the members; null when none is.</summary>
            public string TypeFullName { get; }

            public bool ClosedByEndLine { get; }
        }

        private void Visit(SyntaxList<MemberDeclarationSyntax> members, List<string> parents, bool closedByEndLine)
        {
            // one level per nested namespace or type; the stack guard instead of an overflow (IdeFile.Crash, the XsParser fallback)
            System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
            for (int i = 0; i < members.Count; i++)
            {
                VisitWithMembers(members[i], parents, BeforeEndLine(members, i, closedByEndLine));
            }
        }

        /// <summary>One member of <see cref="Visit"/>: what it contributes and, for a container, its member list.</summary>
        private void VisitWithMembers(MemberDeclarationSyntax member, List<string> parents, bool beforeEndLine)
        {
            if (!VisitMember(member, parents, beforeEndLine, out var scope))
            {
                return;
            }
            if (scope.Namespace != null)
            {
                _namespaces.Add(scope.Namespace);
            }
            if (scope.TypeFullName != null)
            {
                _typeFullNames.Add(scope.TypeFullName);
            }
            Visit(MembersOf(member), scope.Parents, scope.ClosedByEndLine);
            if (scope.TypeFullName != null)
            {
                _typeFullNames.RemoveAt(_typeFullNames.Count - 1);
            }
            if (scope.Namespace != null)
            {
                _namespaces.RemoveAt(_namespaces.Count - 1);
            }
        }

        /// <summary>
        /// XsParser ends the entities that an END line closes at the last token it read before that line: member
        /// <paramref name="i"/> is followed by an END line, its own sibling or (for the last member) that of the container.
        /// </summary>
        internal static bool BeforeEndLine(SyntaxList<MemberDeclarationSyntax> members, int i, bool closedByEndLine)
            => i + 1 < members.Count ? IsEndLine(members[i + 1]) : closedByEndLine;

        /// <summary>The member list of a container (<see cref="VisitMember"/> returns true for it).</summary>
        internal static SyntaxList<MemberDeclarationSyntax> MembersOf(MemberDeclarationSyntax container)
            => container switch
            {
                NamespaceDeclarationSyntax ns => ns.Members,
                TypeDeclarationSyntax type => type.Members,
                _ => default,
            };

        /// <summary>
        /// Adds what <paramref name="member"/> itself contributes. A container (namespace, class, structure, interface) adds its
        /// own entity and returns true with the scope of its members, which the caller visits (<see cref="Visit"/>) or builds
        /// as fragments of their own (<see cref="BuildMember"/>).
        /// </summary>
        private bool VisitMember(MemberDeclarationSyntax member, List<string> parents, bool beforeEndLine, out MemberScope scope)
        {
            scope = default;
            switch (member)
            {
                case SkippedEntitySyntax skipped:
                    if (IsSkippedEntity(skipped))
                    {
                        _skippedEntityStarts.Add(skipped.SpanStart);
                    }
                    _lastFunction = null;
                    break;
                case NamespaceDeclarationSyntax ns:
                    {
                        var name = AddNamespace(ns, parents, beforeEndLine);
                        scope = new MemberScope(parents, name.Length > 0 ? name : null, null, HasEnd(ns.End) || beforeEndLine);
                        return true;
                    }
                case UsingDirectiveSyntax u:
                    AddUsing(u, parents);
                    break;
                case FunctionDeclarationSyntax function:
                    AddLocalFunctions(function, AddFunction(function, parents, beforeEndLine));
                    break;
                case FoxMainProgramSyntax mainProgram:
                    AddLocalFunctions(mainProgram, AddFoxMainProgram(mainProgram, parents, beforeEndLine));
                    break;
                case TypeDeclarationSyntax type:
                    {
                        var name = AddType(type, parents, beforeEndLine, out var fullName);
                        var inner = new List<string>(parents) { name };
                        scope = new MemberScope(inner, null, fullName, HasEnd(type.End) || beforeEndLine);
                        return true;
                    }
                case EnumDeclarationSyntax enumNode:
                    {
                        var name = AddEnum(enumNode, parents, beforeEndLine, out var typeName);
                        var inner = new List<string>(parents) { name };
                        foreach (var enumMember in enumNode.Members)
                        {
                            AddEnumMember(enumMember, inner, typeName);
                        }
                        break;
                    }
                case DelegateDeclarationSyntax delegateNode:
                    AddDelegate(delegateNode, parents);
                    break;
                case MethodDeclarationSyntax method:
                    AddLocalFunctions(method, AddMethod(method, parents, beforeEndLine));
                    break;
                case ConstructorDeclarationSyntax constructor:
                    AddLocalFunctions(constructor, AddConstructor(constructor, parents, beforeEndLine));
                    break;
                case PropertyDeclarationSyntax property:
                    AddLocalFunctions(property, AddProperty(property, parents, beforeEndLine));
                    break;
                case EventDeclarationSyntax eventNode:
                    AddLocalFunctions(eventNode, AddEvent(eventNode, parents, beforeEndLine));
                    break;
                case OperatorDeclarationSyntax operatorNode:
                    AddLocalFunctions(operatorNode, AddOperator(operatorNode, parents, beforeEndLine));
                    break;
                case DestructorDeclarationSyntax destructor:
                    AddLocalFunctions(destructor, AddDestructor(destructor, parents, beforeEndLine));
                    break;
                case FieldDeclarationSyntax field:
                    AddFields(field, parents);
                    break;
                case DefineDeclarationSyntax define:
                    AddDefine(define, parents);
                    break;
                case GlobalDeclarationSyntax global:
                    AddGlobals(global, parents);
                    break;
                case DllDeclarationSyntax dll:
                    AddDll(dll, parents, beforeEndLine);
                    break;
                case FoxDllDeclarationSyntax foxDll:
                    AddFoxDll(foxDll, parents, beforeEndLine);
                    break;
                case VoStructDeclarationSyntax voStruct:
                    AddVoStruct(voStruct, parents, beforeEndLine);
                    break;
                case XppClassDeclarationSyntax xppClass:
                    // not a container: the class and its members are one fragment, as a member's end depends on its neighbours
                    AddXppClass(xppClass, parents, beforeEndLine);
                    break;
                case XppMethodSyntax xppMethod:
                    AddLocalFunctions(xppMethod, AddXppMethod(xppMethod, parents, beforeEndLine));
                    break;
                case FoxClassDeclarationSyntax foxClass:
                    // not a container (decision F5): the class and its members are one fragment, as for XPP
                    AddFoxClass(foxClass, parents, beforeEndLine);
                    break;
            }
            return false;
        }

        private static bool HasEnd(EndClauseSyntax end) => end != null && !end.EndKeyword.IsMissing;

        /// <summary>
        /// The END clause closes the entity itself: END followed by the entity's keyword, or a lone END (Q42: XSharp.g4 allows
        /// END PROPERTY? and END EVENT?; XsParser.IsEndOfEntity ignores a lone END, the adapter does not reproduce that).
        /// </summary>
        private static bool IsOwnEnd(EndClauseSyntax end, XsSyntaxKind keyword)
        {
            if (end == null || end.EndKeyword.IsMissing)
            {
                return false;
            }
            var trailing = end.TrailingToken;
            return trailing.Kind() == keyword || !Present(trailing) || trailing.Kind() == XsSyntaxKind.EOS;
        }

        /// <summary>A skipped line that XsParser.IsEndOfEntity takes as the end of an entity (END NAMESPACE, END CLASS, ENDFUNC, ...).</summary>
        private static bool IsEndLine(MemberDeclarationSyntax member)
        {
            if (!(member is SkippedEntitySyntax skipped) || skipped.Tokens.Count == 0)
            {
                return false;
            }
            switch (skipped.Tokens[0].Kind())
            {
                case XsSyntaxKind.ENDCLASS:
                case XsSyntaxKind.ENDDEFINE:
                case XsSyntaxKind.ENDFUNC:
                case XsSyntaxKind.ENDPROC:
                    return true;
                case XsSyntaxKind.END:
                    if (skipped.Tokens.Count < 2)
                    {
                        return false;
                    }
                    switch (skipped.Tokens[1].Kind())
                    {
                        case XsSyntaxKind.NAMESPACE:
                        case XsSyntaxKind.CLASS:
                        case XsSyntaxKind.RECORD:
                        case XsSyntaxKind.DEFINE:
                        case XsSyntaxKind.STRUCTURE:
                        case XsSyntaxKind.ENUM:
                        case XsSyntaxKind.INTERFACE:
                        case XsSyntaxKind.PROPERTY:
                        case XsSyntaxKind.EVENT:
                        case XsSyntaxKind.METHOD:
                        case XsSyntaxKind.ACCESS:
                        case XsSyntaxKind.ASSIGN:
                        case XsSyntaxKind.OPERATOR:
                        case XsSyntaxKind.CONSTRUCTOR:
                        case XsSyntaxKind.DESTRUCTOR:
                        case XsSyntaxKind.FUNCTION:
                        case XsSyntaxKind.PROCEDURE:
                        case XsSyntaxKind.VOSTRUCT:
                        case XsSyntaxKind.UNION:
                            return true;
                    }
                    return false;
                default:
                    return false;
            }
        }

        /// <summary>
        /// A skipped declaration that XsParser parses as an entity (BEGIN NAMESPACE, INTERFACE, DEFINE, ...): not an END line
        /// and not USING (ParseUsing adds to the EntityList without ending the last entity).
        /// </summary>
        private static bool IsSkippedEntity(SkippedEntitySyntax skipped)
        {
            return skipped.Tokens.Count > 0 && !IsEndLine(skipped) && skipped.Tokens[0].Kind() != XsSyntaxKind.USING;
        }

        /// <summary>
        /// The Namespace entity of BEGIN NAMESPACE name / NAMESPACE name (XsParser.ParseNamespace): the dotted name, the
        /// header as SourceCode, BEGIN NAMESPACE (or NAMESPACE) and the END line as BlockTokens. Returns the name ("" when it
        /// is missing: XsParser does not take such a line as a namespace, so no entity is built).
        /// </summary>
        private string AddNamespace(NamespaceDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var name = TypeText(_text, node.Name);
            if (name.Length == 0)
            {
                return name;
            }
            var e = NewEntity("Namespace", name, parents, Enumerable.Empty<SyntaxToken>());
            e.TypeName = UsualType;
            e.ClassType = "Core";
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            if (Present(node.BeginKeyword))
            {
                e.BlockTokens.Add(Token(node.BeginKeyword));
            }
            e.BlockTokens.Add(Token(node.NamespaceKeyword));
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            Add(e);
            return name;
        }

        /// <summary>
        /// A Using entity (XsParser.ParseUsing): Name = the dotted name, TypeName = the alias or the name, Modifiers Global,
        /// Static and Unsafe (XsParser sets Static for UNSAFE, Q25), SourceCode and span up to and including the EOS (TextRange
        /// constructor: inclusive end column; <see cref="ApplyUsingEndRule"/> changes the end). It is merged with the
        /// pseudo-entities (see the class remarks).
        /// </summary>
        private void AddUsing(UsingDirectiveSyntax node, List<string> parents)
        {
            var name = TypeText(_text, node.Name);
            var first = node.GetFirstToken();
            var end = node.Eos.IsMissing ? node.Eos.GetPreviousToken() : node.Eos;
            var modifiers = new List<string>();
            if (node.GlobalKeyword.RawKind != 0)
            {
                modifiers.Add("Global");
            }
            if (node.StaticKeyword.RawKind != 0)
            {
                modifiers.Add("Static");
            }
            if (node.UnsafeKeyword.RawKind != 0)
            {
                modifiers.Add("Unsafe");
            }
            var e = new IdeEntity
            {
                Kind = "Using",
                Name = name,
                ParentPath = parents.Count == 0 ? null : string.Join("/", parents),
                Modifiers = modifiers,
                TypeName = node.Alias == null ? name : Clean(node.Alias.Identifier),
                SingleLine = true,
                SourceCode = Text(first.SpanStart, end.Span.End),
            };
            var span = Span(first.SpanStart, end);
            span.EndColumn = Math.Max(span.EndColumn - 1, 0);
            e.Span = span;
            _usings.Add(new PseudoEntity { Entity = e });
        }

        /// <summary>
        /// The end of a USING line as XsParser sets it after the whole file is read. ParseUsing ends it at its EOS (TextRange
        /// constructor, inclusive end column). When the next element of the EntityList is an entity (a real one or a skipped
        /// declaration XsParser parses as an entity, not a pseudo-entity or another USING), that entity ends it with
        /// WithEnd(tokenBefore): the token before the entity's first token (its first '[' when it has attribute lists, as
        /// XsParser's _start is the first token of the line; for a GLOBAL the first token of its line, not the declarator,
        /// <see cref="DeclarationStart"/>; exclusive end column), or, when a doc comment
        /// starts on the line right after it (XsParser.Parse: no trivia token in front of the doc comment's line), the last
        /// token XsParser read, the token before that EOS. A USING that is the last element of the file ends at the end of the
        /// file (the post loop: WithEnd(lasttoken) for an entity without END keyword).
        /// </summary>
        private void ApplyUsingEndRule(List<PseudoEntity> pseudoEntities)
        {
            var entityStarts = _entities.Select(DeclarationStart).Concat(_skippedEntityStarts).ToList();
            var otherStarts = pseudoEntities.Select(p => p.Entity.Span.Start).Concat(_usings.Select(u => u.Entity.Span.Start)).ToList();
            foreach (var pseudo in _usings)
            {
                var entity = pseudo.Entity;
                int start = entity.Span.Start;
                int nextEntity = entityStarts.Where(s => s > start).DefaultIfEmpty(-1).Min();
                int nextOther = otherStarts.Where(s => s > start).DefaultIfEmpty(-1).Min();
                if (nextEntity < 0 && nextOther < 0)
                {
                    int length = _text.Length;
                    var position = _text.Lines.GetLinePosition(length);
                    entity.Span.EndLine = position.Line;
                    entity.Span.EndColumn = position.Character;
                    entity.Span.Stop = Math.Max(length - 1, 0);
                    continue;
                }
                if (nextEntity < 0 || (nextOther >= 0 && nextOther < nextEntity))
                {
                    continue;
                }
                var next = _tree.Root.FindToken(nextEntity);
                var before = next.GetPreviousToken();
                if (StartsWithDocComment(next) && before.Kind() == XsSyntaxKind.EOS)
                {
                    before = before.GetPreviousToken();
                }
                if (before.RawKind != 0 && before.SpanStart >= start)
                {
                    entity.Span = Span(start, before);
                }
            }
        }

        /// <summary>
        /// The start of the declaration <paramref name="entity"/> belongs to: the first token of its line (attribute lists,
        /// modifiers, GLOBAL) for a field or global, whose span starts at its declarator; otherwise its span start.
        /// </summary>
        private int DeclarationStart(IdeEntity entity) => _declarationStarts.TryGetValue(entity, out int start) ? start : entity.Span.Start;

        /// <summary>The leading trivia of <paramref name="token"/> starts with a doc comment (only white space in front of it).</summary>
        private static bool StartsWithDocComment(SyntaxToken token)
        {
            foreach (var trivia in token.LeadingTrivia)
            {
                if (trivia.Kind() != XsSyntaxKind.WhitespaceTrivia)
                {
                    return trivia.Kind() == XsSyntaxKind.DocCommentTrivia;
                }
            }
            return false;
        }

        private void Add(IdeEntity entity)
        {
            _entities.Add(entity);
            bool isFunction = entity.Kind == "Function" || entity.Kind == "Procedure" || entity.Kind == "VODLL";
            _lastFunction = isFunction ? entity : null;
        }

        // ---- entities ----

        /// <summary>
        /// The FoxPro main program (FoxMainProgramSyntax) as the compiler compiles it (XSharpTreeTransformationFox.CreateDefaultEntity):
        /// a Function named after the file without its extension ("main" without a file name), TypeName USUAL (the compiler's AS VOID for the
        /// entry point is not known here), no parameters and no modifiers, SourceCode its first statement line, no XML comments, the span
        /// over its statements. XsParser builds no entity there (cause Q116 of the Diff runner).
        /// </summary>
        private IdeEntity AddFoxMainProgram(FoxMainProgramSyntax node, List<string> parents, bool beforeEndLine)
        {
            var name = System.IO.Path.GetFileNameWithoutExtension(_tree.FilePath ?? "");
            var e = NewEntity("Function", name.Length > 0 ? name : "main", parents, Array.Empty<SyntaxToken>());
            e.TypeName = UsualType;
            var first = node.GetFirstToken();
            e.SourceCode = _text.Lines.GetLineFromPosition(first.SpanStart).ToString().Trim();
            Finish(e, node, first, null, beforeEndLine);
            e.XmlComments = null;
            e.StartOfXmlComments = 0;
            Add(e);
            return e;
        }

        /// <summary>
        /// A Function or Procedure entity (XsParser.ParseFuncProc / ParseSignature): TypeParameters and Constraints as for types,
        /// IsExtension when the first parameter has SELF, SourceCode the whole header including an '=&gt;' expression body.
        /// </summary>
        private IdeEntity AddFunction(FunctionDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var e = NewEntity(node.Kind() == XsSyntaxKind.ProcedureDeclaration ? "Procedure" : "Function", Clean(node.Identifier), parents, node.Modifiers);
            e.TypeName = TypeOrUsual(_text, node.ReturnType);
            e.CallingConvention = CallingConventionName(node.CallingConvention);
            AddSignature(e, node.TypeParameterList, node.ParameterList, node.ConstraintClauses, node.CallingConvention);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), HeaderEnd(node.ExportKeyword, node.DllExportKeyword, node.Eos));
            AddBlockTokens(e, node.Modifiers, node.Keyword);
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            bool closed = HasEnd(node.End);
            Add(e);
            if (closed)
            {
                _lastFunction = null;
            }
            return e;
        }

        /// <summary>
        /// The LocalFunc / LocalProc entities of the LOCAL FUNCTION / LOCAL PROCEDURE statements in the bodies of
        /// <paramref name="member"/>, the entity added last (XsParser.ParseLocalFuncProc), each followed by those nested in it, in
        /// document order:
        /// <list type="bullet">
        /// <item>ParentPath that of the member; Namespace the FullName of the entity around it (XsParser: CurrentEntity:FullName),
        /// the member's (a FUNCTION's or PROCEDURE's name, else the enclosing type's FullName, "(Global Scope)" outside a type, "."
        /// and the member's name) or that of the
        /// enclosing local function (its Namespace, "." and its name).</item>
        /// <item>Modifiers: those in front of LOCAL with Private and without Public (XsParser: _attributes |= Private, &amp;= ~Export);
        /// TypeName, parameters, type parameters, constraints, calling convention and SourceCode (the header) as for a FUNCTION.</item>
        /// <item>BlockTokens: the modifiers, LOCAL, FUNCTION or PROCEDURE and the END line's tokens; the span from the first token to
        /// the END line's second token (the EOS behind ENDFUNC / ENDPROC); without END line it ends at the body's last token.</item>
        /// </list>
        /// XsParser takes the parent of a local entity when it ends the last entity at the next one (Parse :250-268): a local
        /// entity never gets the end of the entity that follows, the member around it does (also when it has its END line, see
        /// <see cref="ApplyFollowingEntityRule"/>), and it does not count for the end-of-file rule of the function around it.
        /// Not reproduced: Q60, XsParser leaves a FUNCTION, PROCEDURE or METHOD at its header line when a local function is the
        /// last entity of the file (its end-of-file rule looks only at the last entity of the EntityList); Q62, XsParser takes the
        /// member's FullName while its main loop runs, before its post loop gives the types their namespace, so the namespaces
        /// around the type are missing (Holder.Run for METHOD Run of CLASS Holder in BEGIN NAMESPACE Fixture.Locals; the adapter
        /// writes Fixture.Locals.Holder.Run).
        /// <para>
        /// Also not reproduced (goldens in <c>local_functions_q76_q77.prg</c>): Q76, XsParser's FullName writes the
        /// member's name through XLiterals.EscapeName, so the Namespace of a local function in a member whose name is a keyword of the
        /// dialect has "@@" in front of it (<c>METHOD @@Exit</c> and <c>PROPERTY Value</c>: Holder.@@Exit, Holder.@@Value; the source's
        /// own "@@" is removed by ParseIdentifier and put back by EscapeName), the adapter writes the plain name; Q77, XsParser takes
        /// the parent of a local last entity at most twice, so with three nested local functions (a local function in a local function
        /// in a member) the entity before the next one ends at the first local function, not at the member; the adapter ends the
        /// member, as for two levels. A LOCAL FUNCTION that follows a ';' line continuation is no statement start for either parser
        /// (the line is one logical line, the new parser reports the tokens: ParserLocalFunctionTests.LocalFunction_AfterContinuation),
        /// so it gives no entity.
        /// </para>
        /// </summary>
        /// <param name="member">The member whose bodies are searched.</param>
        /// <param name="owner">The entity of <paramref name="member"/> (the value of its Add method): its ParentPath, FullName and name
        /// are those of the local functions' surroundings.</param>
        private void AddLocalFunctions(SyntaxNode member, IdeEntity owner)
        {
            // XTypeMemberExtensions.GetFullName gives a global type member (FUNCTION, PROCEDURE) its plain name (upstream
            // 2d6a8d4885), before that "(Global Scope)." and the name
            if (owner.Kind == "Function" || owner.Kind == "Procedure")
            {
                AddLocalFunctions(member, owner.ParentPath, owner.Name);
                return;
            }
            var parentFullName = _typeFullNames.Count > 0 ? _typeFullNames[_typeFullNames.Count - 1] : GlobalTypeName;
            AddLocalFunctions(member, owner.ParentPath, parentFullName + "." + owner.Name);
        }

        private void AddLocalFunctions(SyntaxNode container, string parentPath, string ownerFullName)
        {
            // one level per nested local function; the stack guard instead of an overflow
            System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
            var locals = container.DescendantNodes(n => n == container || !(n is LocalFunctionStatementSyntax)).OfType<LocalFunctionStatementSyntax>();
            foreach (var node in locals)
            {
                var e = new IdeEntity
                {
                    Kind = node.Keyword.Kind() == XsSyntaxKind.PROCEDURE ? "LocalProc" : "LocalFunc",
                    Name = Clean(node.Identifier),
                    ParentPath = parentPath,
                    Namespace = ownerFullName,
                    Modifiers = LocalFunctionModifierNames(node.Modifiers),
                };
                e.TypeName = TypeOrUsual(_text, node.ReturnType);
                e.CallingConvention = CallingConventionName(node.CallingConvention);
                AddSignature(e, node.TypeParameterList, node.ParameterList, node.ConstraintClauses, node.CallingConvention);
                e.SourceCode = Header(node.GetFirstToken(), node.Eos);
                AddBlockTokens(e, node.Modifiers, node.LocalKeyword);
                if (!node.Keyword.IsMissing)
                {
                    e.BlockTokens.Add(Token(node.Keyword));
                }
                // beforeEndLine: no end-of-line rule for a local entity; without END line its span ends before the body's final EOS
                Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine: true);
                _entities.Add(e);
                _localEntities.Add(e);
                AddLocalFunctions(node, parentPath, ownerFullName + "." + e.Name);
            }
        }

        /// <summary>
        /// A Class (CLASS, RECORD [CLASS]), Structure ([RECORD] STRUCTURE) or Interface entity (XsParser.ParseTypeDef). Returns
        /// its name, which is also the parent name of its members. A generic type is named Name`N (N type parameters); the
        /// prefix of a dotted name (CLASS Ns.Sub.C) is appended to the enclosing namespace. BaseTypeName is the first base
        /// type; the further parents of an interface (INHERIT A, B) go to Interfaces (XsParser reads only the first one and
        /// stops its header there, Q27). TypeParameters and Constraints in XsParser's text format (TypeParameterText,
        /// ConstraintText). The BlockTokens have the type keyword (CLASS, STRUCTURE, INTERFACE), RECORD only for a plain
        /// RECORD, as XsParser, which consumes RECORD before it takes the keyword. The span starts at the first token (the
        /// first '[' of its AttributeLists, else a modifier, RECORD or the keyword; XsParser's _start is the first token of
        /// the line), which ApplyUsingEndRule relies on (FindToken of the span start is the entity's first token).
        /// A nested type (a type in a type body) has the enclosing type's FullName as Namespace, as XsParser sets it for the
        /// children of a type (XsParser.prg, post loop: type:Namespace := type:Parent:FullName), plus the prefix of a dotted
        /// name. <paramref name="fullName"/> is this type's FullName in XsParser's format (XTypeExtensions.GetFullName):
        /// Namespace.Name, for a generic type Namespace.Name&lt;T, U&gt; with the TypeParameters texts.
        /// </summary>
        private string AddType(TypeDeclarationSyntax node, List<string> parents, bool beforeEndLine, out string fullName)
        {
            string kind = node.Kind() switch
            {
                XsSyntaxKind.InterfaceDeclaration => "Interface",
                XsSyntaxKind.StructureDeclaration => "Structure",
                _ => "Class",
            };
            var name = Clean(node.Identifier);
            var typeParameters = node.TypeParameterList?.Parameters;
            if (typeParameters?.Count > 0)
            {
                name += "`" + typeParameters.Value.Count.ToString(System.Globalization.CultureInfo.InvariantCulture);
            }
            var e = NewEntity(kind, name, parents, node.Modifiers);
            e.Namespace = TypeNamespace(node.NamePrefix);
            e.TypeName = UsualType;
            e.BaseTypeName = node.BaseTypes.Count == 0 ? null : NullIfEmpty(TypeText(_text, node.BaseTypes[0]));
            var interfaces = node.Kind() == XsSyntaxKind.InterfaceDeclaration ? node.BaseTypes.Skip(1) : node.Interfaces;
            e.Interfaces = interfaces.Select(t => TypeText(_text, t)).Where(t => t.Length > 0).ToList();
            if (typeParameters != null)
            {
                e.TypeParameters = typeParameters.Value.Select(p => TypeParameterText(_text, p)).ToList();
            }
            var genericName = typeParameters?.Count > 0 ? Clean(node.Identifier) + "<" + string.Join(", ", e.TypeParameters) + ">" : name;
            fullName = string.IsNullOrEmpty(e.Namespace) ? genericName : e.Namespace + "." + genericName;
            e.Constraints = node.ConstraintClauses.Select(c => ConstraintText(_text, c)).ToList();
            e.IsPartial = node.Modifiers.Any(t => t.Kind() == XsSyntaxKind.PARTIAL);
            e.ClassType = "Core";
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddBlockTokens(e, node.Modifiers, node.Keyword.RawKind != 0 ? node.Keyword : node.RecordKeyword);
            e.PrimaryConstructor = PrimaryConstructor(node, e, parents);
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            Add(e);
            return name;
        }

        /// <summary>
        /// The constructor member XsParser.ParseTypeDef adds to a type with primary-constructor parameters (at least one;
        /// outside the entity list, as a delegate's Invoke): named .ctor, the type's modifiers, its header source and its BlockTokens
        /// of the header (modifiers and keyword, no END tokens), the parameters. The span runs from the '(' to the source token
        /// XsParser finds in front of the token after the ')' (_tokens[Lt1.OriginalTokenIndex - 1], any channel): the ')' when the
        /// next token follows directly, else the last trivia piece in between (blanks before INHERIT, a comment before the EOS),
        /// with TextRange's inclusive end column (column + text length - 1).
        /// </summary>
        private IdeEntity PrimaryConstructor(TypeDeclarationSyntax node, IdeEntity type, List<string> parents)
        {
            var list = node.ParameterList;
            if (list == null || list.Parameters.Count == 0)
            {
                return null;
            }
            var ctor = NewEntity("Constructor", ".ctor", parents, node.Modifiers);
            ctor.TypeName = "";
            ctor.SourceCode = type.SourceCode;
            ctor.BlockTokens = new List<IdeToken>(type.BlockTokens);
            ctor.Parameters = Parameters(list, default);
            var close = list.CloseParenToken;
            int endStart = close.SpanStart;
            int endLength = close.Span.Length;
            SyntaxTrivia? lastTrivia = null;
            foreach (var trivia in close.TrailingTrivia)
            {
                lastTrivia = trivia;
            }
            foreach (var trivia in close.GetNextToken().LeadingTrivia)
            {
                lastTrivia = trivia;
            }
            // FullSpan: a trivia's Span asks its green node for a leading trivia width it does not have (stack overflow)
            if (lastTrivia != null && lastTrivia.Value.FullSpan.Length > 0)
            {
                endStart = lastTrivia.Value.FullSpan.Start;
                endLength = lastTrivia.Value.FullSpan.Length;
            }
            var s = _text.Lines.GetLinePosition(list.OpenParenToken.SpanStart);
            var end = _text.Lines.GetLinePosition(endStart);
            ctor.Span = new IdeSpan
            {
                StartLine = s.Line,
                StartColumn = s.Character,
                EndLine = end.Line,
                EndColumn = Math.Max(end.Character + endLength - 1, 0),
                Start = list.OpenParenToken.SpanStart,
                Stop = endStart + endLength - 1,
            };
            return ctor;
        }

        /// <summary>
        /// The Namespace of a type: the enclosing namespaces joined with ".", for a nested type the FullName of the enclosing
        /// type, plus the prefix of a dotted name (<paramref name="namePrefix"/>); null when there is none.
        /// </summary>
        private string TypeNamespace(NameSyntax namePrefix)
        {
            var namespaces = _typeFullNames.Count > 0 ? new List<string> { _typeFullNames[_typeFullNames.Count - 1] } : new List<string>(_namespaces);
            if (namePrefix != null)
            {
                namespaces.Add(TypeText(_text, namePrefix));
            }
            return namespaces.Count > 0 ? string.Join(".", namespaces) : null;
        }

        /// <summary>
        /// An Enum entity (XsParser.ParseEnum): the type entity of an enum, named and placed like a class (Namespace, prefix of a
        /// dotted name), BaseTypeName the AS or INHERIT type, BlockTokens the modifiers, ENUM and the END line. Returns its name
        /// (the parent name of its members); <paramref name="typeName"/> is the name as written (prefix.name), the TypeName of
        /// its members.
        /// </summary>
        private string AddEnum(EnumDeclarationSyntax node, List<string> parents, bool beforeEndLine, out string typeName)
        {
            var name = Clean(node.Identifier);
            typeName = node.NamePrefix == null ? name : TypeText(_text, node.NamePrefix) + "." + name;
            var e = NewEntity("Enum", name, parents, node.Modifiers);
            e.Namespace = TypeNamespace(node.NamePrefix);
            e.TypeName = UsualType;
            e.BaseTypeName = node.BaseType == null ? null : NullIfEmpty(TypeText(_text, node.BaseType));
            e.ClassType = "Core";
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddBlockTokens(e, node.Modifiers, node.EnumKeyword);
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            Add(e);
            return name;
        }

        /// <summary>
        /// An EnumMember entity (XsParser.ParseEnumMember): TypeName the enum's name as written (<paramref name="enumTypeName"/>),
        /// Value the expression text, a single-line entity (it ends at its EOS, see the class remarks). A member line without a
        /// name (a line that does not parse) is no entity, as XsParser takes only a line that starts with a name as a member.
        /// </summary>
        private void AddEnumMember(EnumMemberDeclarationSyntax node, List<string> parents, string enumTypeName)
        {
            if (node.Identifier.IsMissing)
            {
                return;
            }
            var e = NewEntity("EnumMember", Clean(node.Identifier), parents, Enumerable.Empty<SyntaxToken>());
            e.TypeName = enumTypeName;
            e.Value = node.Value == null ? null : NullIfEmpty(TokensText(_text, node.Value.DescendantTokens()));
            e.SingleLine = true;
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            Finish(e, node, node.GetFirstToken(), null, false);
            Add(e);
        }

        /// <summary>
        /// A Delegate entity (XsParser.ParseDelegate): TypeName the return type, a single-line type placed like a class
        /// (Namespace, prefix of a dotted name), BlockTokens the modifiers only. As in XsParser the signature (type parameters,
        /// parameters, constraints) belongs to its Invoke member, which XsParser does not put in the entity list: the delegate
        /// entity has none of them and its name has no `N suffix.
        /// </summary>
        private void AddDelegate(DelegateDeclarationSyntax node, List<string> parents)
        {
            var e = NewEntity("Delegate", Clean(node.Identifier), parents, node.Modifiers);
            e.Namespace = TypeNamespace(node.NamePrefix);
            e.TypeName = TypeOrUsual(_text, node.ReturnType);
            e.ClassType = "Core";
            e.SingleLine = true;
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddModifierTokens(e, node.Modifiers);
            Finish(e, node, node.GetFirstToken(), null, false);
            // the Invoke member (XsParser.ParseDelegate): the signature, the delegate's span, source and modifiers
            var invoke = NewEntity("Delegate", "Invoke", parents, node.Modifiers);
            invoke.TypeName = e.TypeName;
            invoke.SingleLine = true;
            invoke.SourceCode = e.SourceCode;
            // XsParser.ParseDelegate: the header's range before the EOS (GetSourceInfo(_start, LastToken), inclusive end column);
            // the delegate entity's own span ends at the EOS (found by the seam check's member comparison)
            var lastBeforeEos = node.Eos.IsMissing ? node.GetLastToken() : node.Eos.GetPreviousToken();
            invoke.Span = lastBeforeEos.RawKind != 0 ? TokenRangeSpan(_text, node.GetFirstToken(), lastBeforeEos) : e.Span;
            invoke.BlockTokens = e.BlockTokens;
            AddSignature(invoke, node.TypeParameterList, node.ParameterList, node.ConstraintClauses, default);
            e.Invoke = invoke;
            Add(e);
        }

        /// <summary>
        /// A Method, Access or Assign entity (XsParser.ParseMethod / ParseSignature). An explicit interface member is named
        /// interface.name, as XsParser.ParseQualifiedName reads the dotted name (IEnumerable.GetEnumerator); a generic interface
        /// name keeps its arguments (IEnumerable&lt;T&gt;.GetEnumerator), where XsParser stops the name at the '&lt;' (Q38).
        /// TypeParameters, Constraints, IsExtension and SourceCode as for functions (<see cref="AddFunction"/>).
        /// </summary>
        private IdeEntity AddMethod(MethodDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            string kind = node.Kind() == XsSyntaxKind.AccessDeclaration ? "Access" : node.Kind() == XsSyntaxKind.AssignDeclaration ? "Assign" : "Method";
            var e = NewEntity(kind, ExplicitName(node.ExplicitInterface, node.Identifier), parents, node.Modifiers);
            e.TypeName = TypeOrUsual(_text, node.ReturnType);
            e.CallingConvention = CallingConventionName(node.CallingConvention);
            AddSignature(e, node.TypeParameterList, node.ParameterList, node.ConstraintClauses, node.CallingConvention);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), HeaderEnd(node.ExportKeyword, node.DllExportKeyword, node.Eos));
            AddBlockTokens(e, node.Modifiers, node.Keyword);
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            Add(e);
            return e;
        }

        /// <summary>
        /// The token the SourceCode of a FUNCTION/PROCEDURE or METHOD/ACCESS/ASSIGN header ends in front of: the first VO dummy clause
        /// (EXPORT LOCAL, DLLEXPORT "name"; XSharp.g4 103 vodummyclauses) when there is one, else the EOS. XsParser's
        /// header text ends in front of them ("FUNCTION F() AS VOID", "METHOD M() CLASS C", "PROCEDURE P() _INIT1"; corpus C373).
        /// </summary>
        private static SyntaxToken HeaderEnd(SyntaxToken export, SyntaxToken dllExport, SyntaxToken eos)
            => export.Kind() != XsSyntaxKind.None ? export : dllExport.Kind() != XsSyntaxKind.None ? dllExport : eos;

        /// <summary>
        /// A Constructor entity (XsParser.ParseConstructor) named .ctor; SourceCode is the whole header, with AS VOID and an
        /// '=&gt;' expression body.
        /// </summary>
        private IdeEntity AddConstructor(ConstructorDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var e = NewEntity("Constructor", ".ctor", parents, node.Modifiers);
            e.TypeName = UsualType;
            e.CallingConvention = CallingConventionName(node.CallingConvention);
            e.Parameters = Parameters(node.ParameterList, node.CallingConvention);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddBlockTokens(e, node.Modifiers, node.ConstructorKeyword);
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            Add(e);
            return e;
        }

        /// <summary>
        /// A Property entity (XsParser.ParseProperty): named interface.name for an explicit interface property (ParseQualifiedName)
        /// or SELF for an indexed property, Parameters from its bracketed (or parenthesized) parameter list, TypeName the AS
        /// type, SingleLine when the header line has AUTO or line accessors (GET, SET, INIT, '=&gt;'; XsParser looks for those
        /// tokens on the header line), SourceCode the header. END PROPERTY and a lone END are the END line of the entity
        /// (BlockTokens, span; Q42: XsParser.IsEndOfEntity does not take a lone END as one, the adapter does as XSharp.g4
        /// allows, see IsOwnEnd). A single-line property is not on XsParser's entity stack, so Q11 does not
        /// apply to it (see the class remarks).
        /// </summary>
        private IdeEntity AddProperty(PropertyDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var e = NewEntity("Property", ExplicitName(node.ExplicitInterface, node.Identifier), parents, node.Modifiers);
            e.TypeName = TypeOrUsual(_text, node.Type);
            e.Parameters = Parameters(node.ParameterList, default);
            e.SingleLine = node.AutoKeyword.RawKind != 0 || node.LineAccessors.Count > 0;
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddBlockTokens(e, node.Modifiers, node.PropertyKeyword);
            var end = IsOwnEnd(node.End, XsSyntaxKind.PROPERTY) ? node.End : null;
            Finish(e, node, node.GetFirstToken(), end, !e.SingleLine && beforeEndLine);
            Add(e);
            return e;
        }

        /// <summary>
        /// The name of a member that may implement an interface member explicitly: interface.name, as XsParser.ParseQualifiedName
        /// reads the dotted name (ITest.MyProp; a generic interface name keeps its arguments, Q38), otherwise the name.
        /// </summary>
        private string ExplicitName(ExplicitInterfaceSpecifierSyntax explicitInterface, SyntaxToken identifier)
        {
            var name = Clean(identifier);
            return explicitInterface == null ? name : TypeText(_text, explicitInterface.Name) + "." + name;
        }

        /// <summary>
        /// An Event entity (XsParser.ParseEvent): named interface.name for an explicit interface event, TypeName the AS type,
        /// SingleLine when the header line has line accessors (XsParser looks for ADD or REMOVE on the header line; an event
        /// without accessors is not single-line for it), SourceCode the header. As for properties END EVENT and a lone END (Q42)
        /// are the END line of the entity, and Q11 applies only to an event that is not single-line.
        /// </summary>
        private IdeEntity AddEvent(EventDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var e = NewEntity("Event", ExplicitName(node.ExplicitInterface, node.Identifier), parents, node.Modifiers);
            e.TypeName = TypeOrUsual(_text, node.Type);
            e.SingleLine = node.LineAccessors.Count > 0;
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddBlockTokens(e, node.Modifiers, node.EventKeyword);
            var end = IsOwnEnd(node.End, XsSyntaxKind.EVENT) ? node.End : null;
            Finish(e, node, node.GetFirstToken(), end, !e.SingleLine && beforeEndLine);
            Add(e);
            return e;
        }

        /// <summary>
        /// An Operator entity (XsParser.ParseOperator): named by the operator token's text plus the second '&gt;' of '&gt;&gt;'
        /// (+, &gt;&gt;, IMPLICIT; empty when the operator is missing), TypeName the return type, the parameters, SourceCode the whole
        /// header with an '=&gt;' expression body.
        /// </summary>
        private IdeEntity AddOperator(OperatorDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var name = node.OperatorToken.IsMissing ? "" : node.OperatorToken.Text;
            if (Present(node.SecondGreaterThanToken))
            {
                name += node.SecondGreaterThanToken.Text;
            }
            var e = NewEntity("Operator", name, parents, node.Modifiers);
            e.TypeName = TypeOrUsual(_text, node.ReturnType);
            e.Parameters = Parameters(node.ParameterList, default);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddBlockTokens(e, node.Modifiers, node.OperatorKeyword);
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            Add(e);
            return e;
        }

        /// <summary>A Destructor entity (XsParser.ParseDestructor) named .dtor with TypeName VOID; SourceCode the whole header.</summary>
        private IdeEntity AddDestructor(DestructorDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var e = NewEntity("Destructor", ".dtor", parents, node.Modifiers);
            e.TypeName = "VOID";
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddBlockTokens(e, node.Modifiers, node.DestructorKeyword);
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            Add(e);
            return e;
        }

        /// <summary>
        /// One Field per declarator (XsParser.ParseClassVars). SourceCode is ModVis + " " + the declarator text; see
        /// <see cref="AddVariables"/>. Fields are single-line entities, so Q11 does not apply to them (see the class remarks).
        /// </summary>
        private void AddFields(FieldDeclarationSyntax node, List<string> parents)
            => AddVariables("Field", " ", node, node.AttributeLists, node.Modifiers, node.Declarators, parents, constKeyword: false);

        /// <summary>
        /// One VOGlobal per declarator of a GLOBAL line (XsParser.ParseVOGlobals): as fields (<see cref="AddVariables"/>), with
        /// SourceCode ModVis + " GLOBAL " + the declarator text. GLOBAL CONST gives every declarator the Const modifier (Q43:
        /// XsParser sets it only on the second and later declarators, lConst inside its COMMA loop) but not ModVis, as XsParser
        /// reads CONST behind GLOBAL, not as a modifier. A file-wide STATIC variable (no GLOBAL keyword, XSharp.g4 voglobal
        /// alternative 2) is no entity: XsParser's entity loop finds no kind for a modifier and a name at file or namespace
        /// level (IsStartOfEntity: a Field only inside a type), so the line is no entity as in XsParser.
        /// </summary>
        private void AddGlobals(GlobalDeclarationSyntax node, List<string> parents)
        {
            if (node.GlobalKeyword.RawKind == 0)
            {
                return;
            }
            AddVariables("VOGlobal", " GLOBAL ", node, node.AttributeLists, node.Modifiers, node.Declarators, parents,
                constKeyword: node.ConstKeyword.RawKind != 0);
        }

        /// <summary>
        /// One entity of kind <paramref name="kind"/> per declarator (XsParser.ParseClassVar): Modifiers from the declaration's
        /// modifiers and a CONST of the declarator (plus Const for <paramref name="constKeyword"/>), BlockTokens the modifier
        /// tokens, SourceCode ModVis + <paramref name="keywordText"/> + the declarator text; when there are several declarators,
        /// an untyped one takes the type of the next typed one and gets " AS type" appended (CopyClassVarTypes). A declarator
        /// starts at its DIM or name and ends at its own last token, the last one at the EOS of the line.
        /// </summary>
        private void AddVariables(string kind, string keywordText, SyntaxNode node, SyntaxList<AttributeListSyntax> attributeLists, SyntaxTokenList declarationModifiers,
            SeparatedSyntaxList<VariableDeclaratorSyntax> declarators, List<string> parents, bool constKeyword)
        {
            var variables = new List<(IdeEntity Entity, bool Typed)>();
            for (int i = 0; i < declarators.Count; i++)
            {
                var d = declarators[i];
                var modifiers = declarationModifiers.Concat(d.Modifiers.Where(t => t.Kind() == XsSyntaxKind.CONST)).ToList();
                var e = NewEntity(kind, Clean(d.Identifier), parents, modifiers);
                var start = d.Modifiers.FirstOrDefault(t => t.Kind() != XsSyntaxKind.CONST);
                var first = start.RawKind != 0 ? start : d.Identifier;
                var type = d.Type == null ? "" : TypeText(_text, d.Type);
                e.TypeName = type.Length == 0 ? UsualType : type;
                // a block lambda in the initializer: the value and the source code end on the declaration's line (LineTokens);
                // Q64, not reproduced: XsParser loses the AS type behind the lambda's closing '}', the entity keeps it
                e.Value = LineText(_text, d.Initializer);
                e.SingleLine = true;
                e.CustomAttributes = CustomAttributes(attributeLists);
                e.SourceCode = ModVis(e) + keywordText + Text(first.SpanStart, LastOnLine(d.Initializer, d.GetLastToken()).Span.End);
                if (constKeyword && !e.Modifiers.Contains("Const"))
                {
                    e.Modifiers.Add("Const");
                    e.Modifiers.Sort(StringComparer.Ordinal);
                }
                foreach (var t in modifiers)
                {
                    e.BlockTokens.Add(Token(t));
                }
                e.XmlComments = XmlComments(node.GetFirstToken(), out int line);
                e.StartOfXmlComments = line;
                var end = i == declarators.Count - 1 ? node.GetLastToken() : d.GetLastToken();
                e.Span = Span(first.SpanStart, end);
                _declarationStarts[e] = node.GetFirstToken().SpanStart;
                variables.Add((e, type.Length > 0));
            }
            if (variables.Count > 1)
            {
                var last = "";
                for (int i = variables.Count - 1; i >= 0; i--)
                {
                    if (!variables[i].Typed)
                    {
                        variables[i].Entity.TypeName = last.Length == 0 ? UsualType : last;
                        variables[i].Entity.SourceCode += " AS " + last;
                    }
                    else
                    {
                        last = variables[i].Entity.TypeName;
                    }
                }
            }
            foreach (var v in variables)
            {
                Add(v.Entity);
            }
        }

        /// <summary>
        /// A VODefine entity (XsParser.ParseVoDefine): TypeName the AS type (USUAL without one), Value the expression text,
        /// a single-line entity (it ends at its EOS, see the class remarks), SourceCode the line without its EOS, BlockTokens
        /// the modifiers. A DEFINE without a name is no entity (XsParser needs an Id behind DEFINE).
        /// </summary>
        private void AddDefine(DefineDeclarationSyntax node, List<string> parents)
        {
            if (node.Identifier.IsMissing)
            {
                return;
            }
            var e = NewEntity("VODefine", Clean(node.Identifier), parents, node.Modifiers);
            e.TypeName = TypeOrUsual(_text, node.Type);
            // a block lambda in the value: the value ends on the DEFINE's line (LineText; XsParser reads the line only: "{ =>")
            e.Value = LineText(_text, node.Value);
            e.SingleLine = true;
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddModifierTokens(e, node.Modifiers);
            Finish(e, node, node.GetFirstToken(), null, false);
            Add(e);
        }

        /// <summary>
        /// A VODLL entity (XsParser.ParseVODLL): SubType Function or Procedure, TypeName (USUAL without AS), CallingConvention and
        /// Parameters as for a function, CustomAttributes from the attribute lists. SourceCode runs through the entry point or
        /// the ordinal of the target as written (my.dll.Entry, KERNEL32.123), not through the address, number, hint or charset
        /// behind it (XsParser's text ends there for the forms it reads right, KERNEL32.Name#12 AUTO ends at Name). Q44:
        /// XsParser.ParseVODLL reads the DLL name and one '.name' only, so it cuts my.dll.Entry at "dll" and KERNEL32.123 at
        /// KERNEL32; the adapter does not reproduce that. Without a target it ends at the last token of the line. BlockTokens
        /// are the modifiers (not _DLL and FUNCTION); the span ends at the EOS of the line, and at the end of the file when it
        /// is the last entity of the file (<see cref="ApplyEndOfFileRule"/>).
        /// </summary>
        private void AddDll(DllDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var e = NewEntity("VODLL", Clean(node.Identifier), parents, node.Modifiers);
            e.SubType = node.Keyword.Kind() == XsSyntaxKind.PROCEDURE ? "Procedure" : "Function";
            e.TypeName = TypeOrUsual(_text, node.ReturnType);
            e.CallingConvention = CallingConventionName(node.CallingConvention);
            AddSignature(e, null, node.ParameterList, default, node.CallingConvention);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            var first = node.GetFirstToken();
            var last = DllSourceEnd(node);
            e.SourceCode = Text(first.SpanStart, Math.Max(first.Span.End, last.Span.End));
            AddModifierTokens(e, node.Modifiers);
            Finish(e, node, first, null, beforeEndLine);
            Add(e);
        }

        /// <summary>
        /// Q110: a FoxPro DLL declaration (DECLARE [type] name IN dll [AS alias] params) as the VODLL entity a
        /// <c>_DLL FUNCTION</c> line gives (<see cref="AddDll"/>): SubType Function, named by the alias when there is one (the compiler declares
        /// the function under it, the name is then the entry point), TypeName the written type or VOID without one (the compiler's foxdll), no
        /// calling convention, one parameter per foxdllparam (TypeName the written type, ParamKind Ref for '@', a nameless parameter named
        /// $param1, $param2, ... by its position, as the compiler names it), SourceCode the line through its last token. XsParser builds no
        /// entity for the line (its DECLARE branch only ignores DECLARE ACCESS / ASSIGN / METHOD), so the member before runs over it there.
        /// </summary>
        private void AddFoxDll(FoxDllDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var name = Present(node.Alias) ? node.Alias : node.Identifier;
            var e = NewEntity("VODLL", Clean(name), parents, node.Modifiers);
            e.SubType = "Function";
            e.TypeName = node.ReturnType != null ? TypeText(_text, node.ReturnType) : "VOID";
            e.Parameters = new List<IdeParameter>();
            int position = 0;
            foreach (var p in node.Parameters)
            {
                position++;
                e.Parameters.Add(new IdeParameter
                {
                    Name = Present(p.Identifier) ? Clean(p.Identifier) : "$param" + position.ToString(System.Globalization.CultureInfo.InvariantCulture),
                    TypeName = TypeText(_text, p.Type),
                    ParamKind = Present(p.AddressToken) ? "Ref" : "As",
                    Span = TokenRangeSpan(_text, p.GetFirstToken(), p.GetLastToken()),
                });
            }
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            var first = node.GetFirstToken();
            e.SourceCode = Text(first.SpanStart, node.Eos.GetPreviousToken().Span.End);
            AddModifierTokens(e, node.Modifiers);
            Finish(e, node, first, null, beforeEndLine);
            Add(e);
        }

        /// <summary>The last token of the SourceCode of a VODLL, see <see cref="AddDll"/>.</summary>
        private static SyntaxToken DllSourceEnd(DllDeclarationSyntax node)
        {
            var target = node.Target;
            if (target == null || target.DllName.IsMissing)
            {
                return node.ColonToken.IsMissing ? node.Eos.GetPreviousToken() : node.ColonToken;
            }
            if (target.Ordinal.RawKind != 0)
            {
                return target.Ordinal;
            }
            if (Present(target.EntryDot))
            {
                return target.EntryPoint.IsMissing ? target.EntryDot : target.EntryPoint;
            }
            return target.DllName;
        }

        /// <summary>
        /// A VOStruct or Union entity (XsParser.ParseVoStruct, ParseVOUnion) and one Field per member (ParseVoStructMember). The
        /// struct is placed like a class (Namespace, prefix of a dotted name; Q46: XsParser leaves the Namespace empty for a
        /// VOSTRUCT or UNION that directly follows one without END line in a namespace, as its AddAsChild runs before the entity
        /// loop pops the previous one; not reproduced), TypeName USUAL, ClassType Core, SourceCode the
        /// header line, BlockTokens the modifiers and the END line. Its span ends at the END line, without one at the last
        /// member (Q5: XsParser's types loop extends a type whose range is still its header line to the line before the next
        /// type or to the end of the file; not reproduced). Its Interfaces hold the alignment of ALIGN n, as XsParser.ParseVoStruct
        /// stores it (none without ALIGN).
        /// </summary>
        private void AddVoStruct(VoStructDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var name = Clean(node.Identifier);
            var e = NewEntity(node.Kind() == XsSyntaxKind.VoUnionDeclaration ? "Union" : "VOStruct", name, parents, node.Modifiers);
            e.Namespace = TypeNamespace(node.NamespacePrefix);
            e.TypeName = UsualType;
            e.ClassType = "Core";
            if (node.Alignment.Node != null && !node.Alignment.IsMissing && node.Alignment.Text.Length > 0)
            {
                e.Interfaces.Add(node.Alignment.Text);
            }
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            AddModifierTokens(e, node.Modifiers);
            Finish(e, node, node.GetFirstToken(), node.End, beforeEndLine);
            Add(e);
            var inner = new List<string>(parents) { name };
            foreach (var member in node.Members)
            {
                AddVoStructMember(member, inner);
            }
        }

        /// <summary>
        /// A Field entity for a MEMBER line of a VOSTRUCT or UNION (XsParser.ParseVoStructMember): TypeName the AS or IS type
        /// (USUAL without one) with "[]" appended for DIM, a single-line entity (it ends at its EOS, see the class remarks),
        /// SourceCode the line without its EOS. The placeholder member of a struct without members and a MEMBER line without a
        /// name are no entity (XsParser takes MEMBER only when a name follows it).
        /// </summary>
        private void AddVoStructMember(VoStructMemberDeclarationSyntax node, List<string> parents)
        {
            if (node.MemberKeyword.IsMissing || !Present(node.Identifier))
            {
                return;
            }
            var e = NewEntity("Field", Clean(node.Identifier), parents, Enumerable.Empty<SyntaxToken>());
            e.TypeName = TypeOrUsual(_text, node.Type) + (node.DimKeyword.RawKind != 0 ? "[]" : "");
            e.SingleLine = true;
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            Finish(e, node, node.GetFirstToken(), null, false);
            Add(e);
        }

        // ---- XBase++ classes (XPP dialect only: the parser builds these nodes nowhere else) ----

        /// <summary>
        /// An XBase++ class and its members (XsParser.ParseXppClass and the member methods it reaches, XsParser.prg #region XPP classes).
        /// The class: Kind Class, ClassType XPP, Modifiers from its modifiers (also FINAL, FREEZE: <see cref="XppModifiers"/>),
        /// BaseTypeName the first FROM/SHARING type, Interfaces the IMPLEMENTS types, SourceCode the header line, BlockTokens the
        /// modifiers, the token behind CLASS (XsParser adds Lt1 after CLASS, the name: an ID token, reproduced) and ENDCLASS; the
        /// span runs to the EOS of the ENDCLASS line, without one as a type without END line.
        /// <para>
        /// The members get the visibility of the last visibility section above them (Public at the start, ParseXppClass:
        /// _xppVisibility := Public), and only that as Modifiers. A member that XsParser reads as a single-line entity (VAR, METHOD and
        /// property declaration lines) ends at the last token before the next member line with an entity: the visibility section
        /// lines between are no entities for XsParser (ParseXppVisibility returns none, EXPORTED: is no entity start at all), so the
        /// next entity's WithEnd(tokenBefore) moves the end over them. An inline method ends there too (its body as XsParser reads
        /// it runs to the next entity), with the END-line rule of <see cref="Finish"/> when ENDCLASS follows.
        /// </para>
        /// <para>
        /// Not reproduced: XsParser keeps the previous visibility after EXPORTED: (EXPORTED is no modifier for ParseVisibilityAndModifiers,
        /// so the line is a statement); the adapter gives Public. XsParser builds no entity for XBase++ property lines and
        /// INLINE ACCESS|ASSIGN METHOD (IsStartOfEntity takes ACCESS/ASSIGN only before an identifier; ParseXppMethodInLine
        /// expects METHOD behind INLINE [CLASS|STATIC]) and reads INLINE NEW METHOD x as the declaration x_declaration; the adapter
        /// builds the property declaration (<see cref="AddXppProperty"/>) and the inline method. With several names on one VAR or
        /// METHOD line XsParser ends all but the last before they start (Q13 (1) as for fields); here they end at their name.
        /// </para>
        /// The class is no container of the incremental fragments: a member's end depends on the lines after it.
        /// </summary>
        private void AddXppClass(XppClassDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var name = Clean(node.Identifier);
            var e = new IdeEntity
            {
                Kind = "Class",
                Name = name,
                ParentPath = parents.Count == 0 ? null : string.Join("/", parents),
                Modifiers = ModifierNames(XppModifiers(node.Modifiers)),
            };
            e.Namespace = TypeNamespace(node.NamePrefix);
            var fullName = string.IsNullOrEmpty(e.Namespace) ? name : e.Namespace + "." + name;
            e.TypeName = UsualType;
            e.BaseTypeName = node.BaseTypes.Count == 0 ? null : NullIfEmpty(TypeText(_text, node.BaseTypes[0]));
            e.Interfaces = node.Interfaces.Select(t => TypeText(_text, t)).Where(t => t.Length > 0).ToList();
            e.IsPartial = node.Modifiers.Any(t => t.Kind() == XsSyntaxKind.PARTIAL);
            e.ClassType = "XPP";
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            var first = node.GetFirstToken();
            e.SourceCode = Header(first, node.Eos);
            AddModifierTokens(e, node.Modifiers);
            var afterKeyword = node.Keyword.GetNextToken();
            if (Present(afterKeyword) && afterKeyword.SpanStart < node.Eos.SpanStart)
            {
                e.BlockTokens.Add(Token(afterKeyword));
            }
            e.XmlComments = XmlComments(first, out int line);
            e.StartOfXmlComments = line;
            bool closed = Present(node.EndKeyword);
            SyntaxToken last;
            if (closed)
            {
                e.BlockTokens.Add(Token(node.EndKeyword));
                last = Present(node.EndEos) ? node.EndEos : node.EndKeyword;
            }
            else
            {
                last = node.GetLastToken();
                if (beforeEndLine && last.Kind() == XsSyntaxKind.EOS && last.GetPreviousToken().SpanStart >= first.SpanStart)
                {
                    last = last.GetPreviousToken();
                }
            }
            e.Span = Span(first.SpanStart, last);
            Add(e);

            var inner = new List<string>(parents) { name };
            bool membersClosed = closed || beforeEndLine;
            var members = node.Members;
            var visibility = "Public";
            _typeFullNames.Add(fullName);
            for (int i = 0; i < members.Count; i++)
            {
                var member = members[i];
                // the members after this one up to the next one with an entity: this member's entity extends over them
                int next = i + 1;
                while (next < members.Count && !IsXppEntityLine(members[next]))
                {
                    next++;
                }
                var runEnd = members[next - 1].GetLastToken();
                bool beforeEnd = next == members.Count && membersClosed;
                switch (member)
                {
                    case XppVisibilitySectionSyntax section:
                        visibility = XppVisibilityName(section.Visibility);
                        break;
                    case XppClassVarsSyntax vars:
                        AddXppFields(vars, inner, visibility, runEnd);
                        break;
                    case XppMethodDeclarationSyntax declaration:
                        AddXppDeclarations(declaration, inner, visibility, runEnd);
                        break;
                    case XppPropertyDeclarationSyntax property:
                        AddXppProperty(property, inner, visibility, runEnd);
                        break;
                    case XppInlineMethodSyntax inline:
                        AddLocalFunctions(inline, AddXppInlineMethod(inline, inner, visibility, runEnd, beforeEnd));
                        break;
                    default:
                        VisitWithMembers(member, inner, BeforeEndLine(members, i, membersClosed));
                        break;
                }
            }
            _typeFullNames.RemoveAt(_typeFullNames.Count - 1);
        }

        /// <summary>A member of an XBase++ class that XsParser reads as an entity start: not a visibility section, not a skipped non-entity line.</summary>
        private static bool IsXppEntityLine(MemberDeclarationSyntax member)
            => !(member is XppVisibilitySectionSyntax) && !(member is SkippedEntitySyntax skipped && !IsSkippedEntity(skipped));

        /// <summary>The Modifiers name of a visibility section (XsParser.ParseVisibilityAndModifiers: HIDDEN and PRIVATE are Private).</summary>
        private static string XppVisibilityName(SyntaxToken visibility)
        {
            switch (visibility.Kind())
            {
                case XsSyntaxKind.HIDDEN:
                case XsSyntaxKind.PRIVATE:
                    return "Private";
                case XsSyntaxKind.PROTECTED:
                    return "Protected";
                case XsSyntaxKind.INTERNAL:
                    return "Internal";
                default:
                    return "Public";
            }
        }

        /// <summary>
        /// The modifier tokens XsParser.ParseVisibilityAndModifiers reads in front of an XBase++ member: those up to the first CLASS,
        /// which is no modifier for it (ParseXPPMemberModifiers reads it behind them).
        /// </summary>
        private static List<SyntaxToken> XsParserModifierTokens(SyntaxTokenList modifiers)
        {
            var result = new List<SyntaxToken>();
            foreach (var t in modifiers)
            {
                if (t.Kind() == XsSyntaxKind.CLASS)
                {
                    break;
                }
                if (!t.IsMissing)
                {
                    result.Add(t);
                }
            }
            return result;
        }

        /// <summary>The line has the XBase++ CLASS member modifier (XsParser: isStatic, the "STATIC" of the generated SourceCode).</summary>
        private static bool HasClassModifier(SyntaxTokenList modifiers) => modifiers.Any(t => t.Kind() == XsSyntaxKind.CLASS);

        /// <summary>
        /// One Field per name of a VAR line (XsParser.ParseXppClassVars): TypeName the AS type (USUAL without one or with IS/IN),
        /// Modifiers the section's visibility, single-line, SourceCode ModVis + ": \r\n" + ("STATIC" for CLASS VAR) + " VAR " + name,
        /// BlockTokens the modifiers XsParser reads in front of VAR; the span from the line's first token, the last name to
        /// <paramref name="runEnd"/>, the others to their name.
        /// </summary>
        private void AddXppFields(XppClassVarsSyntax node, List<string> parents, string visibility, SyntaxToken runEnd)
        {
            var first = node.GetFirstToken();
            var prefix = (HasClassModifier(node.Modifiers) ? "STATIC" : "") + " VAR ";
            var names = node.Identifiers;
            for (int i = 0; i < names.Count; i++)
            {
                var id = names[i].Identifier;
                if (id.IsMissing)
                {
                    continue;
                }
                var e = XppMember("Field", Clean(id), parents, visibility, node.Modifiers);
                e.TypeName = TypeOrUsual(_text, node.Type);
                e.SourceCode = ModVis(e) + ": \r\n" + prefix + e.Name;
                e.XmlComments = XmlComments(first, out int line);
                e.StartOfXmlComments = line;
                e.Span = Span(first.SpanStart, i == names.Count - 1 ? runEnd : names[i].GetLastToken());
                Add(e);
            }
        }

        /// <summary>
        /// One Method per name of a METHOD declaration line (XsParser.ParseXppMethodDeclaration), named name + "_declaration"
        /// (XLiterals.XppDeclaration): TypeName USUAL, no parameters, single-line, Modifiers the section's visibility, SourceCode
        /// ModVis + ": \r\n" + ("STATIC" for CLASS METHOD) + " METHOD " + its name, BlockTokens the modifiers XsParser reads in front
        /// of the line and METHOD; spans as for <see cref="AddXppFields"/>.
        /// </summary>
        private void AddXppDeclarations(XppMethodDeclarationSyntax node, List<string> parents, string visibility, SyntaxToken runEnd)
        {
            var first = node.GetFirstToken();
            var prefix = (HasClassModifier(node.Modifiers) ? "STATIC" : "") + " METHOD ";
            var names = node.Names;
            for (int i = 0; i < names.Count; i++)
            {
                var id = names[i].Identifier;
                if (id.IsMissing)
                {
                    continue;
                }
                var e = XppMember("Method", Clean(id) + XppDeclarationSuffix, parents, visibility, node.Modifiers);
                e.TypeName = UsualType;
                e.SourceCode = ModVis(e) + ": \r\n" + prefix + e.Name;
                if (!node.Keyword.IsMissing)
                {
                    e.BlockTokens.Add(Token(node.Keyword));
                }
                e.XmlComments = XmlComments(first, out int line);
                e.StartOfXmlComments = line;
                e.Span = Span(first.SpanStart, i == names.Count - 1 ? runEnd : names[i].GetLastToken());
                Add(e);
            }
        }

        /// <summary>
        /// A Property named name + "_declaration" for an ACCESS|ASSIGN ... METHOD declaration line (XsParser.ParseXppProperty, which
        /// XsParser never reaches, see <see cref="AddXppClass"/>): TypeName the AS type, single-line, Modifiers the section's visibility,
        /// SourceCode the line, BlockTokens the modifiers and the ACCESS/ASSIGN tokens; the span as for <see cref="AddXppFields"/>.
        /// </summary>
        private void AddXppProperty(XppPropertyDeclarationSyntax node, List<string> parents, string visibility, SyntaxToken runEnd)
        {
            if (node.Identifier.IsMissing)
            {
                return;
            }
            var first = node.GetFirstToken();
            var e = XppMember("Property", Clean(node.Identifier) + XppDeclarationSuffix, parents, visibility, node.Modifiers);
            e.TypeName = TypeOrUsual(_text, node.Type);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            e.SourceCode = Header(first, node.Eos);
            AddModifierTokens(e, node.Accessors);
            e.XmlComments = XmlComments(first, out int line);
            e.StartOfXmlComments = line;
            e.Span = Span(first.SpanStart, runEnd);
            Add(e);
        }

        /// <summary>
        /// An inline method (XsParser.ParseXppMethodInLine): Kind Method (Access or Assign by its first accessor, as
        /// XsParser.ParseXppMethodImplementation names them), TypeName the AS type, the parameters, Modifiers the section's
        /// visibility, SourceCode the header line, BlockTokens INLINE, METHOD and an END METHOD line. It is not single-line; it ends
        /// at <paramref name="runEnd"/> (see <see cref="AddXppClass"/>), at the token before that when ENDCLASS follows (Q11).
        /// </summary>
        private IdeEntity AddXppInlineMethod(XppInlineMethodSyntax node, List<string> parents, string visibility, SyntaxToken runEnd, bool beforeEndLine)
        {
            var e = new IdeEntity
            {
                Kind = XppMethodKind(node.Accessors),
                Name = Clean(node.Identifier),
                ParentPath = string.Join("/", parents),
                Modifiers = new List<string> { visibility },
            };
            e.TypeName = TypeOrUsual(_text, node.ReturnType);
            AddSignature(e, null, node.ParameterList, default, default);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            var first = node.GetFirstToken();
            e.SourceCode = Header(first, node.Eos);
            e.BlockTokens.Add(Token(node.InlineKeyword));
            if (!node.Keyword.IsMissing)
            {
                e.BlockTokens.Add(Token(node.Keyword));
            }
            Finish(e, node, first, IsOwnEnd(node.End, XsSyntaxKind.METHOD) ? node.End : null, beforeEndLine, runEnd);
            Add(e);
            return e;
        }

        /// <summary>
        /// A file-level XBase++ method implementation (XsParser.ParseXppMethodImplementation): Kind Method, Access or Assign (by its
        /// first accessor; XsParser builds no entity for the ACCESS and ASSIGN forms, nor for CLASS METHOD at file level, see
        /// <see cref="AddXppClass"/>), the signature as for a METHOD, SourceCode the header line, BlockTokens the modifiers XsParser
        /// reads in front of it and the first accessor or METHOD, span as for a METHOD. Its ParentPath and Modifiers are set after the
        /// walk (<see cref="ApplyXppAttachRule"/>).
        /// </summary>
        private IdeEntity AddXppMethod(XppMethodSyntax node, List<string> parents, bool beforeEndLine)
        {
            var e = NewEntity(XppMethodKind(node.Accessors), Clean(node.Identifier), parents, Enumerable.Empty<SyntaxToken>());
            e.Modifiers = new List<string>();
            e.TypeName = TypeOrUsual(_text, node.ReturnType);
            e.CallingConvention = CallingConventionName(node.CallingConvention);
            AddSignature(e, node.TypeParameterList, node.ParameterList, node.ConstraintClauses, node.CallingConvention);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            var first = node.GetFirstToken();
            e.SourceCode = Header(first, node.Eos);
            foreach (var t in XsParserModifierTokens(node.Modifiers))
            {
                e.BlockTokens.Add(Token(t));
            }
            var keyword = node.Accessors.Count > 0 ? node.Accessors[0] : node.Keyword;
            if (!keyword.IsMissing)
            {
                e.BlockTokens.Add(Token(keyword));
            }
            Finish(e, node, first, IsOwnEnd(node.End, XsSyntaxKind.METHOD) ? node.End : null, beforeEndLine);
            Add(e);
            AddXppImplementation(e, Present(node.ClassName) ? Clean(node.ClassName) : null, e.ParentPath);
            return e;
        }

        /// <summary>XLiterals.XppDeclaration, the suffix of the entities of XBase++ declaration lines.</summary>
        private const string XppDeclarationSuffix = "_declaration";

        private static string XppMethodKind(SyntaxTokenList accessors)
            => accessors.Count == 0 ? "Method" : accessors[0].Kind() == XsSyntaxKind.ACCESS ? "Access" : "Assign";

        /// <summary>A single-line member of an XBase++ class: the section's visibility as Modifiers, the modifiers XsParser reads as BlockTokens.</summary>
        private IdeEntity XppMember(string kind, string name, List<string> parents, string visibility, SyntaxTokenList modifiers)
        {
            var e = new IdeEntity
            {
                Kind = kind,
                Name = name,
                ParentPath = string.Join("/", parents),
                Modifiers = new List<string> { visibility },
                SingleLine = true,
            };
            foreach (var t in XsParserModifierTokens(modifiers))
            {
                e.BlockTokens.Add(Token(t));
            }
            return e;
        }

        /// <summary>
        /// The class of each file-level XBase++ method implementation, as XsParser.FindXPPClass finds it: with a ClassName prefix
        /// the last XBase++ class before it with that name (ignoring case), without one the last XBase++ class before it; none:
        /// the scope it stands in (XsParser: CurrentType), with no Modifiers. Found: the member of that class, before the method,
        /// named name + "_declaration" (ordinal, as XsParser compares) gives its Modifiers; none: no Modifiers (Modifiers.None).
        /// </summary>
        private void ApplyXppAttachRule()
        {
            var position = new Dictionary<IdeEntity, int>(_entities.Count);
            for (int i = 0; i < _entities.Count; i++)
            {
                position[_entities[i]] = i;
            }
            foreach (var (entity, className, fallback) in _xppImplementations)
            {
                int at = position[entity];
                int owner = -1;
                for (int i = at - 1; i >= 0; i--)
                {
                    var c = _entities[i];
                    if (c.Kind == "Class" && c.ClassType == "XPP" && (className == null || string.Equals(c.Name, className, StringComparison.OrdinalIgnoreCase)))
                    {
                        owner = i;
                        break;
                    }
                }
                if (owner < 0)
                {
                    entity.ParentPath = fallback;
                    entity.Modifiers = new List<string>();
                    continue;
                }
                var type = _entities[owner];
                var path = type.ParentPath == null ? type.Name : type.ParentPath + "/" + type.Name;
                entity.ParentPath = path;
                var declarationName = entity.Name + XppDeclarationSuffix;
                IdeEntity declaration = null;
                for (int i = owner + 1; i < at && declaration == null; i++)
                {
                    if (_entities[i].ParentPath == path && string.Equals(_entities[i].Name, declarationName, StringComparison.Ordinal))
                    {
                        declaration = _entities[i];
                    }
                }
                entity.Modifiers = declaration == null ? new List<string>() : new List<string>(declaration.Modifiers);
            }
        }

        // ---- FoxPro classes (FoxPro dialect only: the parser builds these nodes nowhere else) ----

        /// <summary>
        /// A FoxPro class and its members (XsParser.ParseFoxClass, ParseFoxMethod and ParseFoxFields, XsParser.prg #region FoxPro class
        /// definitions). The class: Kind Class, ClassType FoxPro, Name the identifier (no `N suffix for type parameters, as XsParser),
        /// Namespace as for a class, Modifiers from its modifiers without a default visibility (XsParser builds the type with the
        /// modifiers it reads behind DEFINE), BaseTypeName the AS type (Q103: XsParser reads it and drops it), Interfaces the types of
        /// the IMPLEMENTS lines, SourceCode the header up to OLEPUBLIC (the one header token XsParser does not read), BlockTokens the
        /// modifiers, DEFINE, CLASS and the end line (ENDDEFINE, or END DEFINE); the span runs to the EOS of ENDDEFINE, to the DEFINE of
        /// END DEFINE (the following-entity rule of <see cref="Finish"/> applies), without end line as a type without END line.
        /// <para>
        /// The members (visibility per member from its own modifiers; FoxPro has no sections): see <see cref="AddFoxClassVars"/>,
        /// <see cref="AddFoxField"/>, <see cref="AddFoxDimension"/>, <see cref="AddFoxAddObject"/>, <see cref="AddFoxMethod"/>;
        /// constructors, destructors and skipped lines as in a Core class. A member ends at the last token before the next member line
        /// XsParser builds an entity for (<see cref="IsFoxEntityLine"/>): an IMPLEMENTS line, which has none, belongs to the member in
        /// front of it (XsParser: the next entity's WithEnd(tokenBefore)).
        /// </para>
        /// The class is no container of the incremental fragments (decision F5): a member's end depends on the lines after it.
        /// </summary>
        private void AddFoxClass(FoxClassDeclarationSyntax node, List<string> parents, bool beforeEndLine)
        {
            var name = Clean(node.Identifier);
            var modifiers = ModifierNames(Modifiers(node.Modifiers));
            if (!node.Modifiers.Any(IsVisibilityModifier))
            {
                modifiers.Remove("Public");
            }
            var e = new IdeEntity
            {
                Kind = "Class",
                Name = name,
                ParentPath = parents.Count == 0 ? null : string.Join("/", parents),
                Modifiers = modifiers,
            };
            e.Namespace = TypeNamespace(node.NamePrefix);
            e.TypeName = UsualType;
            e.BaseTypeName = node.BaseType == null ? null : NullIfEmpty(TypeText(_text, node.BaseType));
            var members = node.Members;
            e.Interfaces = members.OfType<FoxImplementsSyntax>().Select(i => TypeText(_text, i.Type)).Where(t => t.Length > 0).ToList();
            var typeParameters = node.TypeParameterList?.Parameters;
            if (typeParameters != null)
            {
                e.TypeParameters = typeParameters.Value.Select(p => TypeParameterText(_text, p)).ToList();
            }
            var genericName = typeParameters?.Count > 0 ? name + "<" + string.Join(", ", e.TypeParameters) + ">" : name;
            var fullName = string.IsNullOrEmpty(e.Namespace) ? genericName : e.Namespace + "." + genericName;
            e.Constraints = node.ConstraintClauses.Select(c => ConstraintText(_text, c)).ToList();
            e.ClassType = "FoxPro";
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            var first = node.GetFirstToken();
            e.SourceCode = Header(first, Present(node.OlePublicKeyword) ? node.OlePublicKeyword : node.Eos);
            AddModifierTokens(e, node.Modifiers);
            e.BlockTokens.Add(Token(node.DefineKeyword));
            if (!node.ClassKeyword.IsMissing)
            {
                e.BlockTokens.Add(Token(node.ClassKeyword));
            }
            e.XmlComments = XmlComments(first, out int line);
            e.StartOfXmlComments = line;
            bool closed = Present(node.EndKeyword);
            SyntaxToken last;
            if (closed)
            {
                e.BlockTokens.Add(Token(node.EndKeyword));
                if (Present(node.EndDefineKeyword))
                {
                    e.BlockTokens.Add(Token(node.EndDefineKeyword));
                    last = node.EndDefineKeyword;
                }
                else
                {
                    last = Present(node.EndEos) ? node.EndEos : node.EndKeyword;
                }
                if (!beforeEndLine && Present(node.EndEos) && last != node.EndEos)
                {
                    _endLineEntities.Add((e, Span(first.SpanStart, node.EndEos), node.EndEos.Span.End));
                }
            }
            else
            {
                last = node.GetLastToken();
                if (beforeEndLine && last.Kind() == XsSyntaxKind.EOS && last.GetPreviousToken().SpanStart >= first.SpanStart)
                {
                    last = last.GetPreviousToken();
                }
            }
            e.Span = Span(first.SpanStart, last);
            Add(e);

            var inner = new List<string>(parents) { name };
            bool membersClosed = closed || beforeEndLine;
            _typeFullNames.Add(fullName);
            for (int i = 0; i < members.Count; i++)
            {
                var member = members[i];
                // the members after this one up to the next one with an entity: this member's entity extends over them
                int next = i + 1;
                while (next < members.Count && !IsFoxEntityLine(members[next]))
                {
                    next++;
                }
                var runEnd = members[next - 1].GetLastToken();
                bool beforeEnd = next == members.Count && membersClosed;
                switch (member)
                {
                    case FoxClassVarsSyntax vars:
                        AddFoxClassVars(vars, inner, runEnd);
                        break;
                    case FoxFieldSyntax field:
                        AddFoxField(field, inner, runEnd);
                        break;
                    case FoxPemComAttribSyntax dimension:
                        AddFoxDimension(dimension, inner, runEnd);
                        break;
                    case FoxAddObjectSyntax addObject:
                        AddFoxAddObject(addObject, inner, runEnd);
                        break;
                    case FoxMethodSyntax method:
                        AddLocalFunctions(method, AddFoxMethod(method, inner, runEnd, beforeEnd));
                        break;
                    case FoxImplementsSyntax _:
                        // an interface of the class (above), no entity
                        break;
                    default:
                        VisitWithMembers(member, inner, BeforeEndLine(members, i, membersClosed));
                        break;
                }
            }
            _typeFullNames.RemoveAt(_typeFullNames.Count - 1);
        }

        /// <summary>A visibility modifier for XsParser.ParseVisibilityAndModifiers (see <see cref="XsParserConventions.Modifiers"/>).</summary>
        private static bool IsVisibilityModifier(SyntaxToken t)
        {
            switch (t.Kind())
            {
                case XsSyntaxKind.EXPORT:
                case XsSyntaxKind.PUBLIC:
                case XsSyntaxKind.HIDDEN:
                case XsSyntaxKind.PRIVATE:
                case XsSyntaxKind.INTERNAL:
                case XsSyntaxKind.PROTECTED:
                case XsSyntaxKind.LOCAL:
                case XsSyntaxKind.INSTANCE:
                    return true;
                default:
                    return false;
            }
        }

        /// <summary>
        /// A member of a FoxPro class that XsParser reads as an entity start: not an IMPLEMENTS line (ParseFoxFields returns none), not a
        /// skipped non-entity line. A dotted field line and an array element line count, although the adapter builds no entity for
        /// them (<see cref="AddFoxField"/>, <see cref="AddFoxDimension"/>): XsParser builds one there, so the member before ends in front of
        /// them as in XsParser.
        /// </summary>
        private static bool IsFoxEntityLine(MemberDeclarationSyntax member)
            => !(member is FoxImplementsSyntax) && !(member is SkippedEntitySyntax skipped && !IsSkippedEntity(skipped));

        /// <summary>
        /// A single-line member of a FoxPro class: Modifiers from its own modifiers (Public without a visibility), BlockTokens those
        /// modifiers (not FIELD), CustomAttributes, XmlComments; the span from the line's first token to <paramref name="end"/>.
        /// </summary>
        private IdeEntity FoxMember(string kind, string name, List<string> parents, SyntaxNode node, SyntaxList<AttributeListSyntax> attributeLists,
            SyntaxTokenList modifiers, SyntaxToken end)
        {
            var e = new IdeEntity
            {
                Kind = kind,
                Name = name,
                ParentPath = string.Join("/", parents),
                Modifiers = ModifierNames(Modifiers(modifiers)),
                SingleLine = true,
            };
            AddModifierTokens(e, modifiers);
            e.CustomAttributes = CustomAttributes(attributeLists);
            var first = node.GetFirstToken();
            e.XmlComments = XmlComments(first, out int line);
            e.StartOfXmlComments = line;
            e.Span = Span(first.SpanStart, end);
            return e;
        }

        /// <summary>
        /// One Field per name of a class variable line (XsParser.ParseFoxFields, foxclassvars): TypeName the AS type (USUAL without one),
        /// SourceCode the line for a single name, "FIELD name" plus " AS type" for each of several names (also without FIELD in the
        /// source, as XsParser writes it); the last name ends at <paramref name="runEnd"/>, the others at their name (XsParser ends them
        /// before they start, Q13 (1) as for fields).
        /// </summary>
        private void AddFoxClassVars(FoxClassVarsSyntax node, List<string> parents, SyntaxToken runEnd)
        {
            var names = node.Identifiers;
            var type = node.Type == null ? "" : TypeText(_text, node.Type);
            for (int i = 0; i < names.Count; i++)
            {
                var id = names[i].Identifier;
                if (id.IsMissing)
                {
                    continue;
                }
                var e = FoxMember("Field", Clean(id), parents, node, node.AttributeLists, node.Modifiers, i == names.Count - 1 ? runEnd : names[i].GetLastToken());
                e.TypeName = type.Length == 0 ? UsualType : type;
                e.SourceCode = names.Count == 1 ? Header(node.GetFirstToken(), node.Eos) : "FIELD " + e.Name + (type.Length == 0 ? "" : " AS " + type);
                Add(e);
            }
        }

        /// <summary>
        /// A Field for an initialised field line (XsParser.ParseFoxFields, foxfield): Value the expression, SourceCode the line, TypeName
        /// the AS type (Q104: XsParser stops behind the expression, so it has USUAL and a SourceCode without the AS clause). A dotted
        /// name (<c>oChild.Name = "x"</c>, a property of a contained object) declares no member and gives no entity (XsParser
        /// builds a Field named by the first identifier, Q107).
        /// </summary>
        private void AddFoxField(FoxFieldSyntax node, List<string> parents, SyntaxToken runEnd)
        {
            if (!(node.Initializer.Name is IdentifierNameSyntax simple) || simple.Identifier.IsMissing)
            {
                return;
            }
            var e = FoxMember("Field", Clean(simple.Identifier), parents, node, node.AttributeLists, node.Modifiers, runEnd);
            e.TypeName = TypeOrUsual(_text, node.Type);
            e.Value = LineText(_text, node.Initializer.Value);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            Add(e);
        }

        /// <summary>
        /// An ARRAY Field for a DIMENSION line (XsParser.ParseFoxFields, foxpemcomattrib; Q106: XsParser builds no entity for these lines),
        /// SourceCode the line. An array element line (<c>aList[1] = "x"</c>) declares nothing and gives no entity (XsParser
        /// builds a Field named by the identifier, Q107).
        /// </summary>
        private void AddFoxDimension(FoxPemComAttribSyntax node, List<string> parents, SyntaxToken runEnd)
        {
            if (!Present(node.DimensionKeyword) || node.Identifier.IsMissing)
            {
                return;
            }
            var e = FoxMember("Field", Clean(node.Identifier), parents, node, default, default, runEnd);
            e.TypeName = "ARRAY";
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            Add(e);
        }

        /// <summary>
        /// A Field for an ADD OBJECT line (XsParser.ParseFoxFields): TypeName the AS type, SourceCode the line, Modifiers from the modifiers
        /// behind OBJECT (Q105: XsParser reads them but builds the member with those in front of ADD, so it has Public).
        /// </summary>
        private void AddFoxAddObject(FoxAddObjectSyntax node, List<string> parents, SyntaxToken runEnd)
        {
            if (node.Identifier.IsMissing)
            {
                return;
            }
            var e = FoxMember("Field", Clean(node.Identifier), parents, node, node.AttributeLists, node.Modifiers, runEnd);
            e.TypeName = TypeOrUsual(_text, node.Type);
            e.SourceCode = Header(node.GetFirstToken(), node.Eos);
            Add(e);
        }

        /// <summary>
        /// A method of a FoxPro class (XsParser.ParseFoxMethod): Kind Method, or Access / Assign of the stripped name when the name ends in
        /// _ACCESS / _ASSIGN (ignoring case, :3566-3574); the signature, SourceCode the header line, BlockTokens the modifiers, FUNCTION or
        /// PROCEDURE and the end line, as for a METHOD (<see cref="AddMethod"/>, <see cref="Finish"/>). Without end line it ends at
        /// <paramref name="runEnd"/>, at the token before that when ENDDEFINE follows (Q11). Q102: XsParser never consumes FUNCTION /
        /// PROCEDURE, so its methods have an empty name, no signature and the modifiers as SourceCode.
        /// </summary>
        private IdeEntity AddFoxMethod(FoxMethodSyntax node, List<string> parents, SyntaxToken runEnd, bool beforeEndLine)
        {
            var name = Clean(node.Identifier);
            var kind = "Method";
            if (name.EndsWith(FoxAccessSuffix, StringComparison.OrdinalIgnoreCase))
            {
                kind = "Access";
                name = name.Substring(0, name.Length - FoxAccessSuffix.Length);
            }
            else if (name.EndsWith(FoxAssignSuffix, StringComparison.OrdinalIgnoreCase))
            {
                kind = "Assign";
                name = name.Substring(0, name.Length - FoxAssignSuffix.Length);
            }
            var e = NewEntity(kind, name, parents, node.Modifiers);
            e.TypeName = TypeOrUsual(_text, node.ReturnType);
            e.CallingConvention = CallingConventionName(node.CallingConvention);
            AddSignature(e, node.TypeParameterList, node.ParameterList, node.ConstraintClauses, node.CallingConvention);
            e.CustomAttributes = CustomAttributes(node.AttributeLists);
            var first = node.GetFirstToken();
            e.SourceCode = Header(first, node.Eos);
            AddBlockTokens(e, node.Modifiers, node.Keyword);
            e.XmlComments = XmlComments(first, out int line);
            e.StartOfXmlComments = line;
            SyntaxToken last;
            if (Present(node.EndKeyword))
            {
                // as Finish for an END clause: ENDFUNC / ENDPROC end at their EOS, END FUNCTION / END PROCEDURE at the second keyword
                e.BlockTokens.Add(Token(node.EndKeyword));
                if (Present(node.EndKind))
                {
                    e.BlockTokens.Add(Token(node.EndKind));
                    last = node.EndKind;
                }
                else
                {
                    last = Present(node.EndEos) ? node.EndEos : node.EndKeyword;
                }
                if (!beforeEndLine && Present(node.EndEos) && last != node.EndEos)
                {
                    _endLineEntities.Add((e, Span(first.SpanStart, node.EndEos), node.EndEos.Span.End));
                }
            }
            else
            {
                last = runEnd;
                if (beforeEndLine && last.Kind() == XsSyntaxKind.EOS && last.GetPreviousToken().SpanStart >= first.SpanStart)
                {
                    last = last.GetPreviousToken();
                }
            }
            e.Span = Span(first.SpanStart, last);
            Add(e);
            return e;
        }

        private const string FoxAccessSuffix = "_access";
        private const string FoxAssignSuffix = "_assign";

        private IdeEntity NewEntity(string kind, string name, List<string> parents, IEnumerable<SyntaxToken> modifiers)
        {
            return new IdeEntity
            {
                Kind = kind,
                Name = name,
                ParentPath = parents.Count == 0 ? null : string.Join("/", parents),
                Modifiers = ModifierNames(Modifiers(modifiers)),
            };
        }

        /// <summary>
        /// XmlComments, StartOfXmlComments, the END tokens and the span (start token to end, see the class remarks).
        /// <paramref name="beforeEndLine"/>: an END line of an enclosing entity (END CLASS, END NAMESPACE) follows, which
        /// ends this entity at the last token XsParser read before that line, the token before the final EOS.
        /// </summary>
        /// <param name="lastToken">Without END clause: the last token of the entity instead of the node's last token (an XBase++
        /// member that extends over the following lines without entity, see <see cref="AddXppClass"/>); default: the node's.</param>
        private void Finish(IdeEntity e, SyntaxNode node, SyntaxToken first, EndClauseSyntax end, bool beforeEndLine, SyntaxToken lastToken = default)
        {
            e.XmlComments = XmlComments(first, out int line);
            e.StartOfXmlComments = line;
            SyntaxToken last;
            if (HasEnd(end))
            {
                e.BlockTokens.Add(Token(end.EndKeyword));
                var trailing = end.TrailingToken;
                if (Present(trailing) && trailing.Kind() != XsSyntaxKind.EOS)
                {
                    e.BlockTokens.Add(Token(trailing));
                    last = trailing;
                }
                else
                {
                    last = end.Eos.IsMissing ? end.EndKeyword : end.Eos;
                }
                if (!beforeEndLine && !end.Eos.IsMissing && last != end.Eos)
                {
                    _endLineEntities.Add((e, Span(first.SpanStart, end.Eos), end.Eos.Span.End));
                }
            }
            else
            {
                last = lastToken.RawKind != 0 ? lastToken : node.GetLastToken();
                if (beforeEndLine && last.Kind() == XsSyntaxKind.EOS && last.GetPreviousToken().SpanStart >= first.SpanStart)
                {
                    last = last.GetPreviousToken();
                }
            }
            e.Span = Span(first.SpanStart, last);
        }

        /// <summary>
        /// An entity ended at the keyword of its own END line ends at the EOS of that line when it is still the last entity
        /// of the EntityList there (no member, pseudo-entity or skipped declaration inside it) and the next thing after it
        /// is an entity (a real one or a skipped declaration XsParser parses as an entity), not a pseudo-entity (see the
        /// class remarks).
        /// </summary>
        private void ApplyFollowingEntityRule(List<PseudoEntity> pseudoEntities)
        {
            foreach (var (entity, eosSpan, eosEnd) in _endLineEntities)
            {
                int start = entity.Span.Start;
                // a local function inside is not counted: XsParser ends the parent of a local last entity (AddLocalFunctions)
                bool hasInner = _entities.Any(x => x.Span.Start > start && x.Span.Start < eosEnd && !_localEntities.Contains(x))
                    || _skippedEntityStarts.Any(s => s > start && s < eosEnd)
                    || pseudoEntities.Any(p => p.Entity.Span.Start > start && p.Entity.Span.Start < eosEnd);
                if (hasInner)
                {
                    continue;
                }
                int next = _entities.Where(x => !_localEntities.Contains(x)).Select(DeclarationStart).Where(s => s >= eosEnd)
                    .Concat(_skippedEntityStarts.Where(s => s >= eosEnd))
                    .DefaultIfEmpty(-1).Min();
                if (next < 0)
                {
                    continue;
                }
                // the pseudo-entities include the USING directives (Q14)
                bool pseudoFirst = pseudoEntities.Any(p => p.Entity.Span.Start >= eosEnd && p.Entity.Span.Start < next);
                if (!pseudoFirst)
                {
                    entity.Span = eosSpan;
                }
            }
        }

        /// <summary>
        /// A FUNCTION or PROCEDURE without END line (or a VODLL, which has none and is not single-line for XsParser) that is the
        /// last entity of the file ends at the end-of-file token. A pseudo-entity after it (also one inside its body) is the last
        /// entity then.
        /// </summary>
        private void ApplyEndOfFileRule(List<PseudoEntity> pseudoEntities)
        {
            if (_lastFunction == null || pseudoEntities.Any(p => p.Entity.Span.Start > _lastFunction.Span.Start))
            {
                return;
            }
            int length = _text.Length;
            var position = _text.Lines.GetLinePosition(length);
            var span = _lastFunction.Span;
            span.EndLine = position.Line;
            span.EndColumn = position.Character;
            span.Stop = Math.Max(length - 1, 0);
        }

        // ---- fields of an entity ----

        /// <summary>
        /// CustomAttributes as XsParser sets it (entity:CustomAttributes := TokensAsString(aAttribs)): the source text of the
        /// attribute lists from the first '[' to the last ']'; null without lists. XsParser adds the leading trivia of the
        /// first '[' (a comment line above it, Q34), which is not reproduced.
        /// </summary>
        private string CustomAttributes(SyntaxList<AttributeListSyntax> lists)
            => lists.Count == 0 ? null : NullIfEmpty(Text(lists[0].SpanStart, lists[lists.Count - 1].Span.End));

        /// <summary>The source text from the first token to the last token before the header's EOS (XsParser.GetSource).</summary>
        private string Header(SyntaxToken first, SyntaxToken eos)
        {
            // a block lambda in the header (a DEFINE value, a parameter default) has an EOS of its own: XsParser reads the header line
            // only, so the text ends in front of the first EOS ("DEFINE D := { =>", "FUNCTION F(a := { =>")
            for (var t = first; t.RawKind != 0 && t.SpanStart < eos.SpanStart; t = t.GetNextToken())
            {
                if (t.Kind() == XsSyntaxKind.EOS)
                {
                    eos = t;
                    break;
                }
            }
            var last = eos.GetPreviousToken();
            return Text(first.SpanStart, Math.Max(first.Span.End, last.Span.End));
        }

        private string Text(int start, int end) => _text.ToString(TextSpan.FromBounds(start, Math.Max(start, end)));

        /// <summary>
        /// The modifiers as BlockTokens (a delegate, VODefine, VODLL and VOStruct have no keyword in them). A missing modifier (a token
        /// of the parser's recovery that is not in the source) is skipped: XsParser reads source tokens only, so it has none. The
        /// parser creates no missing modifier today; the check keeps the adapter's output independent of that.
        /// </summary>
        private void AddModifierTokens(IdeEntity e, SyntaxTokenList modifiers)
        {
            foreach (var t in modifiers)
            {
                if (!t.IsMissing)
                {
                    e.BlockTokens.Add(Token(t));
                }
            }
        }

        private void AddBlockTokens(IdeEntity e, SyntaxTokenList modifiers, SyntaxToken keyword)
        {
            AddModifierTokens(e, modifiers);
            if (!keyword.IsMissing)
            {
                e.BlockTokens.Add(Token(keyword));
            }
        }

        private IdeToken Token(SyntaxToken t) => IdeTokenOf(_text, t);

        /// <summary>Entity span: from <paramref name="start"/> to <paramref name="end"/>, end column exclusive (TextRange.WithEnd).</summary>
        private IdeSpan Span(int start, SyntaxToken end)
        {
            var s = _text.Lines.GetLinePosition(start);
            var e = _text.Lines.GetLinePosition(end.SpanStart);
            return new IdeSpan
            {
                StartLine = s.Line,
                StartColumn = s.Character,
                EndLine = e.Line,
                EndColumn = e.Character + end.Span.Length,
                Start = start,
                Stop = end.Span.End - 1,
            };
        }

        /// <summary>
        /// XmlComments as XsParser builds them: the doc comment lines in front of the entity, each trimmed and followed by a
        /// line break, "///" removed, line breaks replaced by blanks, inside &lt;doc&gt;...&lt;/doc&gt;; null without doc comments.
        /// They are read from the leading trivia of the entity's first token (its first '[' when it has attribute lists).
        /// Doc comments in front of a standalone attribute line (no ';') belong to that attribute, not to the entity.
        /// </summary>
        private string XmlComments(SyntaxToken first, out int line)
        {
            line = 0;
            var docs = new List<SyntaxTrivia>();
            foreach (var trivia in first.LeadingTrivia)
            {
                if (trivia.Kind() == XsSyntaxKind.DocCommentTrivia)
                {
                    docs.Add(trivia);
                }
                else if (trivia.Kind() == XsSyntaxKind.SkippedTokensTrivia && !trivia.ToString().TrimEnd().EndsWith(";", StringComparison.Ordinal))
                {
                    docs.Clear();
                }
            }
            if (docs.Count == 0)
            {
                return null;
            }
            line = _text.Lines.GetLinePosition(docs[0].FullSpan.Start).Line;
            var sb = new StringBuilder();
            foreach (var doc in docs)
            {
                // a second byte order mark at the start of a file (U+FEFF in the text) leads the first doc comment; XsParser
                // drops it, and Trim does not take it (no white space since .NET 4)
                sb.Append(doc.ToString().Trim().TrimStart('﻿').TrimStart()).Append("\r\n");
            }
            var text = sb.ToString().Replace("///", "");
            return "<doc>" + text.Replace('\r', ' ').Replace('\n', ' ') + "</doc>";
        }

        /// <summary>
        /// The parts of a member signature (XsParser.ParseSignature): Parameters, TypeParameters and Constraints in XsParser's text
        /// format (<see cref="TypeParameterText"/>, <see cref="ConstraintText"/>), IsExtension when the first parameter has SELF.
        /// </summary>
        private void AddSignature(IdeEntity e, TypeParameterListSyntax typeParameters, ParameterListSyntax parameters,
            SyntaxList<TypeParameterConstraintClauseSyntax> constraints, SyntaxToken callingConvention)
        {
            e.Parameters = Parameters(parameters, callingConvention);
            if (typeParameters != null)
            {
                e.TypeParameters = typeParameters.Parameters.Select(p => TypeParameterText(_text, p)).ToList();
            }
            e.Constraints = constraints.Select(c => ConstraintText(_text, c)).ToList();
            e.IsExtension = parameters != null && parameters.Parameters.Count > 0 && parameters.Parameters[0].SelfKeyword.RawKind != 0;
        }

        private List<IdeParameter> Parameters(BaseParameterListSyntax list, SyntaxToken callingConvention)
        {
            var result = new List<IdeParameter>();
            if (list == null)
            {
                return result;
            }
            bool clipper = callingConvention.Kind() == XsSyntaxKind.CLIPPER;
            foreach (var p in list.Parameters)
            {
                var type = p.AsKeyword.RawKind != 0 && p.Type != null ? TypeText(_text, p.Type) : "";
                result.Add(new IdeParameter
                {
                    // the varargs '...' has no name (XsParser adds it with an empty name, then stops its parameter loop, Q39)
                    Name = p.Identifier.Kind() == XsSyntaxKind.ELLIPSIS ? null : Clean(p.Identifier),
                    TypeName = clipper || type.Length == 0 ? UsualType : type,
                    ParamKind = clipper ? "As" : ParamKindName(p.AsKeyword),
                    // a block lambda in the default: cut at its first line as XsParser reads it; Q72, not reproduced: XsParser's
                    // parameter list ends there too, it loses the parameter's AS type and the parameters behind it
                    DefaultValue = LineText(_text, p.DefaultValue),
                    Span = TokenRangeSpan(_text, p.GetFirstToken(), p.GetLastToken()),
                });
            }
            return result;
        }
    }
}
