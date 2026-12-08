//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using System.Runtime.CompilerServices;
using LanguageService.CodeAnalysis;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// The state the walk of <see cref="EntityBuilder"/> passes to a member from outside: the
    /// parent path, the namespace stack, the type full-name stack, whether an END line follows the member and whether its
    /// member list is closed by one. The same green node in another context is built again (<see cref="Key"/>).
    /// </summary>
    internal sealed class MemberContext
    {
        private const char PartSeparator = '\u0001';
        private const char ListSeparator = '\u0002';

        // the key of the three lists and ClosedByEndLine, shared by all members of one scope
        private readonly string _scopeKey;

        private MemberContext(List<string> parents, List<string> namespaces, List<string> typeFullNames, bool beforeEndLine, bool closedByEndLine, string scopeKey)
        {
            Parents = parents;
            Namespaces = namespaces;
            TypeFullNames = typeFullNames;
            BeforeEndLine = beforeEndLine;
            ClosedByEndLine = closedByEndLine;
            _scopeKey = scopeKey;
            Key = scopeKey + PartSeparator + (beforeEndLine ? "1" : "0");
        }

        /// <summary>The context of the top-level members.</summary>
        public static MemberContext Root { get; } = Scope(new List<string>(), new List<string>(), new List<string>(), false);

        /// <summary>The context of a member list; <see cref="BeforeEndLine"/> is false (see <see cref="ForMember"/>). The lists are not copied and must not change.</summary>
        public static MemberContext Scope(List<string> parents, List<string> namespaces, List<string> typeFullNames, bool closedByEndLine)
        {
            var key = ListKey(parents) + PartSeparator + ListKey(namespaces) + PartSeparator + ListKey(typeFullNames)
                + PartSeparator + (closedByEndLine ? "1" : "0");
            return new MemberContext(parents, namespaces, typeFullNames, false, closedByEndLine, key);
        }

        // the two contexts ForMember returns, made on first use: the walk asks for one per member on every update; a race
        // makes an equal context twice, which is harmless (the cache compares contexts by Key)
        private MemberContext _member;
        private MemberContext _memberBeforeEndLine;

        /// <summary>The context of one member of this member list.</summary>
        public MemberContext ForMember(bool beforeEndLine)
            => beforeEndLine
                ? _memberBeforeEndLine ?? (_memberBeforeEndLine = new MemberContext(Parents, Namespaces, TypeFullNames, true, ClosedByEndLine, _scopeKey))
                : _member ?? (_member = new MemberContext(Parents, Namespaces, TypeFullNames, false, ClosedByEndLine, _scopeKey));

        // every element is preceded by the separator, so an empty list and a list of one empty string differ
        private static string ListKey(List<string> list) => string.Concat(list.Select(s => ListSeparator + s));

        public List<string> Parents { get; }
        public List<string> Namespaces { get; }
        public List<string> TypeFullNames { get; }

        /// <summary>An END line of an enclosing entity follows the member (EntityBuilder.BeforeEndLine).</summary>
        public bool BeforeEndLine { get; }

        /// <summary>The member list the member belongs to is closed by an END line of its container.</summary>
        public bool ClosedByEndLine { get; }

        /// <summary>The parts joined with U+0001, the elements of a list each preceded by U+0002.</summary>
        public string Key { get; }
    }

    /// <summary>
    /// Everything one member adds to the outline model, with the positions it had when it was
    /// built. A cached fragment is never changed: the join works on <see cref="Shifted"/> copies.
    /// </summary>
    internal sealed class MemberFragment
    {
        /// <summary><see cref="LastFunction"/>: the member leaves the end-of-file candidate as it is.</summary>
        public const int LastFunctionUnchanged = -2;

        /// <summary><see cref="LastFunction"/>: the member resets the end-of-file candidate.</summary>
        public const int LastFunctionReset = -1;

        /// <summary>An empty fragment, for the builders to fill.</summary>
        public MemberFragment()
        {
            Entities = new List<IdeEntity>();
            Pseudo = new List<PseudoEntity>();
            Blocks = new List<IdeBlock>();
            Directives = new List<(int, int)>();
            Opaque = new List<IdeUnsupported>();
            Comments = new List<IdeComment>();
            EndLineEntities = new List<(int, IdeSpan, int)>();
            SkippedEntityStarts = new List<int>();
            UsingIndices = new List<int>();
            DeclarationStarts = new Dictionary<int, int>();
            LocalEntityIndices = new List<int>();
        }

        /// <summary>The entities in the order EntityBuilder adds them, local functions included, the USING entity last (<see cref="UsingIndices"/>).</summary>
        public List<IdeEntity> Entities { get; }

        /// <summary>The pseudo-entities of the member's trivia and nodes (PseudoEntityBuilder.BuildMember).</summary>
        public List<PseudoEntity> Pseudo { get; set; }

        /// <summary>The statement blocks (Blocks on), in visit order, Closed set.</summary>
        public List<IdeBlock> Blocks { get; set; }

        /// <summary>Type and start of the directive token of each preprocessor line (Blocks on), for the file-level pairing.</summary>
        public List<(int Type, int Start)> Directives { get; set; }

        /// <summary>The regions of the opaque UDC statements (Unsupported on).</summary>
        public List<IdeUnsupported> Opaque { get; set; }

        /// <summary>The comments (only when built with comments), in document order.</summary>
        public List<IdeComment> Comments { get; set; }

        /// <summary>EntityBuilder._endLineEntities: entity index, the span up to the END line's EOS, the end of that EOS.</summary>
        public List<(int Entity, IdeSpan EosSpan, int EosEnd)> EndLineEntities { get; }

        /// <summary>EntityBuilder._skippedEntityStarts.</summary>
        public List<int> SkippedEntityStarts { get; }

        /// <summary>The indices of the USING entities (EntityBuilder._usings).</summary>
        public List<int> UsingIndices { get; }

        /// <summary>EntityBuilder._declarationStarts: entity index to offset.</summary>
        public Dictionary<int, int> DeclarationStarts { get; }

        /// <summary>The indices of the LocalFunc / LocalProc entities (EntityBuilder._localEntities).</summary>
        public List<int> LocalEntityIndices { get; }

        /// <summary>
        /// EntityBuilder._xppImplementations: entity index, ClassName prefix (null without one), fallback parent path. The file-level
        /// pass gives these entities their ParentPath and Modifiers (EntityBuilder.ApplyXppAttachRule). Allocated on the first
        /// <see cref="AddXppImplementation"/> only (outside XPP every fragment has none: no list per fragment on the Core keystroke path).
        /// </summary>
        public IReadOnlyList<(int Entity, string ClassName, string Fallback)> XppImplementations
            => _xppImplementations ?? (IReadOnlyList<(int, string, string)>)s_noXppImplementations;

        private List<(int Entity, string ClassName, string Fallback)> _xppImplementations;

        private static readonly (int, string, string)[] s_noXppImplementations = new (int, string, string)[0];

        /// <summary>Adds an entry to <see cref="XppImplementations"/>.</summary>
        public void AddXppImplementation(int entity, string className, string fallback)
            => (_xppImplementations ??= new List<(int, string, string)>()).Add((entity, className, fallback));

        /// <summary>The end-of-file candidate after the member: <see cref="LastFunctionUnchanged"/>, <see cref="LastFunctionReset"/> or an entity index.</summary>
        public int LastFunction { get; set; } = LastFunctionUnchanged;

        /// <summary>For a container (namespace, class, structure, interface): the context of its member list; null otherwise.</summary>
        public MemberContext Inner { get; set; }

        /// <summary>The member's full-span start when it was built.</summary>
        public int Start { get; set; }

        /// <summary>The 0-based line of <see cref="Start"/> when it was built.</summary>
        public int Line { get; set; }

        /// <summary>
        /// The column of <see cref="Start"/> when it was built. Columns are not shifted, so a fragment is reused only at the
        /// same column.
        /// </summary>
        public int Column { get; set; }

        /// <summary>
        /// Only white space stood between the line start and <see cref="Start"/> when it was built. PseudoEntityBuilder reads that
        /// text (StartsLine), and after a <c>;</c> it belongs to the previous member, so the same column alone does not mean the same
        /// text: a fragment is reused only when this holds in the old and in the new text.
        /// </summary>
        public bool BlankLineStart { get; set; }

        /// <summary>
        /// The member's full span ended at the end of the text when it was built. PseudoEntityBuilder reads the end of the text (an
        /// attribute line without a line break ends the file), so a fragment is reused only with the same value.
        /// </summary>
        public bool AtTextEnd { get; set; }

        /// <summary>
        /// The fragment moved to <paramref name="start"/> on line <paramref name="line"/>: Δoffset = start − <see cref="Start"/>,
        /// Δline = line − <see cref="Line"/> (IdePositions). The file-level passes change only the spans of some entities and of
        /// the pseudo-entities (EntityBuilder.ApplyFileRules, Merge), so those are always copied (<see cref="ChangedByFileRules"/>,
        /// <see cref="Pseudo"/>, the spans of <see cref="EndLineEntities"/>, which the rules assign to entities). Everything else
        /// is copied only where a delta moves it, and shared otherwise (the copies of every fragment on every update made
        /// the garbage collections of the keystroke tail). Shared objects are also in the cache and in the previous result: no
        /// one may change them. The lists of the copy are never changed either.
        /// </summary>
        public MemberFragment Shifted(int start, int line) => new MemberFragment(this, start, line);

        private MemberFragment(MemberFragment source, int start, int line)
        {
            int dOffset = start - source.Start;
            int dLine = line - source.Line;
            Entities = new List<IdeEntity>(source.Entities.Count);
            for (int i = 0; i < source.Entities.Count; i++)
            {
                var e = source.Entities[i];
                Entities.Add(dOffset == 0 && dLine == 0 && !source.ChangedByFileRules(i) ? e : IdePositions.Shifted(e, dOffset, dLine));
            }
            Pseudo = source.Pseudo.Count == 0 ? source.Pseudo : Copy(source.Pseudo, p => IdePositions.Shifted(p, dOffset, dLine));
            Blocks = source.Blocks.Count == 0 || (dOffset == 0 && dLine == 0) ? source.Blocks : Copy(source.Blocks, b => IdePositions.Shifted(b, dOffset, dLine));
            Directives = source.Directives.Count == 0 || dOffset == 0 ? source.Directives : Copy(source.Directives, d => (d.Type, IdePositions.Offset(d.Start, dOffset)));
            Opaque = source.Opaque.Count == 0 || dOffset == 0 ? source.Opaque : Copy(source.Opaque, u => IdePositions.Shifted(u, dOffset));
            Comments = source.Comments.Count == 0 || dLine == 0 ? source.Comments : Copy(source.Comments, c => IdePositions.Shifted(c, dLine));
            EndLineEntities = source.EndLineEntities.Count == 0
                ? source.EndLineEntities
                : Copy(source.EndLineEntities, e => (e.Entity, IdePositions.Shifted(e.EosSpan, dOffset, dLine), IdePositions.Offset(e.EosEnd, dOffset)));
            SkippedEntityStarts = source.SkippedEntityStarts.Count == 0 || dOffset == 0 ? source.SkippedEntityStarts : Copy(source.SkippedEntityStarts, s => IdePositions.Offset(s, dOffset));
            if (source.DeclarationStarts.Count == 0 || dOffset == 0)
            {
                DeclarationStarts = source.DeclarationStarts;
            }
            else
            {
                DeclarationStarts = new Dictionary<int, int>(source.DeclarationStarts.Count);
                foreach (var pair in source.DeclarationStarts)
                {
                    DeclarationStarts.Add(pair.Key, IdePositions.Offset(pair.Value, dOffset));
                }
            }
            UsingIndices = source.UsingIndices;
            LocalEntityIndices = source.LocalEntityIndices;
            _xppImplementations = source._xppImplementations;
            LastFunction = source.LastFunction;
            Inner = source.Inner;
            Start = start;
            Line = line;
            Column = source.Column;
            BlankLineStart = source.BlankLineStart;
            AtTextEnd = source.AtTextEnd;
        }

        private static List<T> Copy<T>(List<T> source, System.Func<T, T> shifted)
        {
            var result = new List<T>(source.Count);
            foreach (var item in source)
            {
                result.Add(shifted(item));
            }
            return result;
        }

        /// <summary>
        /// The entity at <paramref name="index"/> may get another span in the file-level passes: a USING entity
        /// (ApplyUsingEndRule), an entity ended at its END line (ApplyFollowingEntityRule), the end-of-file candidate
        /// (ApplyEndOfFileRule, which changes the span in place) and a file-level XBase++ method implementation (ApplyXppAttachRule,
        /// ParentPath and Modifiers).
        /// </summary>
        private bool ChangedByFileRules(int index)
        {
            if (index == LastFunction || UsingIndices.Contains(index))
            {
                return true;
            }
            if (_xppImplementations != null)
            {
                foreach (var x in _xppImplementations)
                {
                    if (x.Entity == index)
                    {
                        return true;
                    }
                }
            }
            foreach (var e in EndLineEntities)
            {
                if (e.Entity == index)
                {
                    return true;
                }
            }
            return false;
        }
    }

    /// <summary>
    /// The file-level inputs a fragment depends on beyond its green node and its context: the build options that
    /// change what a fragment holds, and the tree's UDC rule set (the parser's UDC statements and BlockBuilder's text blocks come
    /// from it) with whether it was pending. A cache built under another validity is not used. The rule set is
    /// compared by reference (null allowed: Compiler mode, pending, failed): an incremental reparse keeps the object (another set
    /// is a full reparse), and a full reparse empties the cache anyway.
    /// </summary>
    internal sealed class FragmentCacheValidity : System.IEquatable<FragmentCacheValidity>
    {
        private readonly string _dialect;
        private readonly bool _blocks;
        private readonly bool _locals;
        private readonly bool _unsupported;
        private readonly bool _comments;
        private readonly object _udcRuleSet;
        private readonly bool _udcRulesPending;

        private FragmentCacheValidity(string dialect, bool blocks, bool locals, bool unsupported, bool comments, object udcRuleSet, bool udcRulesPending)
        {
            _dialect = dialect;
            _blocks = blocks;
            _locals = locals;
            _unsupported = unsupported;
            _comments = comments;
            _udcRuleSet = udcRuleSet;
            _udcRulesPending = udcRulesPending;
        }

        public static FragmentCacheValidity Of(XsSyntaxTree tree, IdeOptions options, bool comments)
            => new FragmentCacheValidity(options.Dialect, options.Blocks, options.Locals, options.Unsupported, comments, tree.UdcRuleSet, tree.UdcRulesPending);

        public bool Equals(FragmentCacheValidity other)
            => other != null && string.Equals(_dialect, other._dialect, System.StringComparison.Ordinal) && _blocks == other._blocks
                && _locals == other._locals && _unsupported == other._unsupported && _comments == other._comments
                && ReferenceEquals(_udcRuleSet, other._udcRuleSet) && _udcRulesPending == other._udcRulesPending;

        public override bool Equals(object obj) => Equals(obj as FragmentCacheValidity);

        public override int GetHashCode() => (_udcRuleSet == null ? 0 : RuntimeHelpers.GetHashCode(_udcRuleSet)) ^ (_dialect?.GetHashCode() ?? 0);
    }

    /// <summary>
    /// The fragments of one tree, keyed by the member's green node (reference equality) and its context key
    /// (<see cref="MemberContext.Key"/>). A cache belongs to one <see cref="Validity"/>: build options and command words.
    /// </summary>
    internal sealed class FragmentCache
    {
        /// <summary>What the fragments were built under (set by FragmentBuilder.Build on its next cache); null for an empty cache.</summary>
        public FragmentCacheValidity Validity { get; set; }

        private readonly Dictionary<(GreenNode Green, string Context), MemberFragment> _fragments
            = new Dictionary<(GreenNode, string), MemberFragment>(KeyComparer.Instance);

        public bool TryGet(GreenNode green, string contextKey, out MemberFragment fragment)
            => _fragments.TryGetValue((green, contextKey), out fragment);

        public void Set(GreenNode green, string contextKey, MemberFragment fragment)
            => _fragments[(green, contextKey)] = fragment;

        private sealed class KeyComparer : IEqualityComparer<(GreenNode Green, string Context)>
        {
            public static readonly KeyComparer Instance = new KeyComparer();

            public bool Equals((GreenNode Green, string Context) x, (GreenNode Green, string Context) y)
                => ReferenceEquals(x.Green, y.Green) && string.Equals(x.Context, y.Context, System.StringComparison.Ordinal);

            public int GetHashCode((GreenNode Green, string Context) key)
                => (RuntimeHelpers.GetHashCode(key.Green) * 397) ^ (key.Context?.GetHashCode() ?? 0);
        }
    }
}
