//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections;
using System.Collections.Generic;
using System.IO;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// One layer of a file's UDC rule set, immutable after its build and shared across documents and threads: the
    /// header layer (the standard header, <see cref="Header"/> null) or a file layer (the header layer's state plus the file's own
    /// directive lines, one per directive ordinal). Built and cached by <see cref="XsUdcRuleSets"/>.
    /// </summary>
    /// <remarks>
    /// Every rule carries the directive ordinal it was built at (PPRule.Ordinal: 0 for the header and for the rules of the start
    /// state, k for the k-th directive line of the file and for the rules of a file it includes), so a match at ordinal k sees the
    /// rules up to k; <see cref="DefinesAt"/> gives the #define symbols after the k-th directive line.
    /// </remarks>
    internal sealed class XsUdcRuleSet
    {
        /// <summary>Per define name its values in ordinal order: (ordinal, value), a null value for a removed define.</summary>
        private readonly Dictionary<string, List<(int Ordinal, IList<XSharpToken>? Value)>> _defineHistory;

        /// <summary>The ordinal of each line (1-based) of the synthetic source the file layer was built from; index 0 unused.</summary>
        private readonly int[] _lineOrdinals;

        /// <summary>The first line (1-based) of each ordinal's directive in the synthetic source; index 0 unused.</summary>
        private readonly int[] _ordinalFirstLines;

        /// <summary>The rules the file layer built from the file's own directive lines.</summary>
        private readonly HashSet<PPRule> _ownRules;

        internal XsUdcRuleSet(XsUdcRuleSet? header, PPState endState, int directiveCount,
            IReadOnlyList<(string Path, DateTime Written, int Length)> includes,
            Dictionary<string, List<(int Ordinal, IList<XSharpToken>? Value)>> defineHistory,
            int[] lineOrdinals, int[] ordinalFirstLines, HashSet<PPRule> ownRules,
            IReadOnlyList<XsUdcRuleSets.Probe> probes, string probeSignature)
        {
            Probes = probes;
            ProbeSignature = probeSignature;
            Header = header;
            EndState = endState;
            DirectiveCount = directiveCount;
            Includes = includes;
            _defineHistory = defineHistory;
            _lineOrdinals = lineOrdinals;
            _ordinalFirstLines = ordinalFirstLines;
            _ownRules = ownRules;
        }

        /// <summary>The header layer this file layer was built on; null for a header layer.</summary>
        internal XsUdcRuleSet? Header { get; }

        /// <summary>The define history (per name its values in ordinal order, null for a removed define); the parity checks.</summary>
        internal IReadOnlyDictionary<string, List<(int Ordinal, IList<XSharpToken>? Value)>> DefineHistory => _defineHistory;

        /// <summary>The #command rules (the header's and the file's), each with its ordinal.</summary>
        internal PPRuleDictionary Commands => EndState.Commands;

        /// <summary>The #translate rules and pseudo function #defines (the header's and the file's), each with its ordinal.</summary>
        internal PPRuleDictionary Translates => EndState.Translates;

        /// <summary>A #command-type rule may match a statement whose first token is <paramref name="word"/> (its key lookup; the prefilter).</summary>
        internal bool MayStartCommand(string word) => Commands.HasKeyFor(word);

        /// <summary>A #translate rule or pseudo function define may match a token <paramref name="word"/> (its key lookup).</summary>
        internal bool MayStartTranslate(string word) => Translates.HasKeyFor(word);

        /// <summary>
        /// <paramref name="word"/> is the first match word of a #command-type rule with an ordinal up to <paramref name="maxOrdinal"/>
        /// (the rules a statement below that directive line sees), as the preprocessor compares it (<see cref="PPRule.FirstWordMatches"/>):
        /// the word itself (#ycommand case-sensitive, the others ignoring case) or, for a #command, an abbreviation of at least four
        /// characters, never a longer word. Narrower than the <see cref="MayStartCommand"/> key lookup, which also passes a longer word
        /// with the same first four characters. The parser's END-line rule and the runner's Q100 rule
        /// (XsIdeAdapter.IsStandardHeaderCommandWord).
        /// </summary>
        internal bool IsCommandWord(string word, int maxOrdinal = int.MaxValue) => HasFirstWord(CommandIndex, word, maxOrdinal, textOnly: false);

        /// <summary><see cref="IsCommandWord"/> for the #translate-type rules (#translate abbreviates); the runner's Q80 rule.</summary>
        internal bool IsTranslateWord(string word, int maxOrdinal = int.MaxValue) => HasFirstWord(TranslateIndex, word, maxOrdinal, textOnly: false);

        /// <summary>
        /// <paramref name="word"/> is the first match word (<see cref="IsCommandWord"/>) of a #command-type rule with an ordinal up to
        /// <paramref name="maxOrdinal"/> whose result starts a #text block (<see cref="PPRule.ResultStartsText"/>): a word that may start a
        /// text block (<c>TextMode</c> is no abbreviation of <c>#xcommand TEXT</c>).
        /// </summary>
        internal bool IsTextWord(string word, int maxOrdinal = int.MaxValue) => HasFirstWord(CommandIndex, word, maxOrdinal, textOnly: true);

        private static bool HasFirstWord(Dictionary<string, PPRule[]> index, string word, int maxOrdinal, bool textOnly)
        {
            if (string.IsNullOrEmpty(word))
            {
                return false;
            }
            // the rule lists the preprocessor looks in for this first token (PPRuleDictionary.FindMatchingRule): the word, then its
            // first four characters
            if (index.TryGetValue(word, out var rules) && AnyFirstWord(rules, word, maxOrdinal, textOnly))
            {
                return true;
            }
            return word.Length > 4 && index.TryGetValue(word.Substring(0, 4), out rules) && AnyFirstWord(rules, word, maxOrdinal, textOnly);
        }

        private static bool AnyFirstWord(PPRule[] rules, string word, int maxOrdinal, bool textOnly)
        {
            foreach (var rule in rules)
            {
                if (rule.Ordinal <= maxOrdinal && (!textOnly || (rule.isCommand && rule.ResultStartsText)) && rule.FirstWordMatches(word))
                {
                    return true;
                }
            }
            return false;
        }

        private Dictionary<string, PPRule[]>? _commandIndex;
        private Dictionary<string, PPRule[]>? _translateIndex;

        /// <summary>The #command-type rules by their keys (as <see cref="PPRuleDictionary"/> files them), built once (the set is immutable).</summary>
        private Dictionary<string, PPRule[]> CommandIndex => IndexOf(ref _commandIndex, Commands);

        /// <summary>The #translate-type rules by their keys, built once.</summary>
        private Dictionary<string, PPRule[]> TranslateIndex => IndexOf(ref _translateIndex, Translates);

        private static Dictionary<string, PPRule[]> IndexOf(ref Dictionary<string, PPRule[]>? field, PPRuleDictionary rules)
        {
            var index = System.Threading.Volatile.Read(ref field);
            if (index == null)
            {
                var lists = new Dictionary<string, List<PPRule>>(StringComparer.OrdinalIgnoreCase);
                foreach (var rule in rules.Rules)
                {
                    foreach (var key in rule.hasMultiKeys ? rule.Keys : new[] { rule.LookupKey })
                    {
                        if (!lists.TryGetValue(key, out var list))
                        {
                            list = new List<PPRule>();
                            lists.Add(key, list);
                        }
                        list.Add(rule);
                    }
                }
                index = new Dictionary<string, PPRule[]>(StringComparer.OrdinalIgnoreCase);
                foreach (var pair in lists)
                {
                    index.Add(pair.Key, pair.Value.ToArray());
                }
                System.Threading.Volatile.Write(ref field, index);
            }
            return index;
        }

        /// <summary>
        /// A rule of this set may mark a token of <paramref name="statementText"/> (<see cref="XsUdcMatcher.Match"/>
        /// at any ordinal); false only where the matcher marks nothing, so a statement this rejects needs no matcher run.
        /// </summary>
        /// <remarks>
        /// The matcher marks a token only when a rule matches (its MatchObserver), and the preprocessor tries a rule only for a token
        /// whose text fits a rule key (<see cref="PPRuleDictionary.HasKeyFor"/>: the text, or its first four characters). That token
        /// is one of the statement's own tokens, or one a define or a macro produced (a rule's result needs a match before it). So a
        /// statement may match only when:
        /// <list type="bullet">
        /// <item>a word of its text fits a command or translate key (<see cref="MayStartCommand"/>, <see cref="MayStartTranslate"/>,
        /// the oracle's questions); a word starts at a letter or '_' that does not follow one, and runs over letters, digits and '_',
        /// as the lexer's identifiers (a letter after a digit starts a word too, for a number lexed next to a name);</item>
        /// <item>it contains a key that is not such a word (an operator, a bracket) anywhere in its text;</item>
        /// <item>a word is the name of a define whose value (also through other defines) holds such a token; or</item>
        /// <item>there are keys that are not words and it contains "__" (a macro such as __LINE__ gives a number or a string).</item>
        /// </list>
        /// Words in comments and strings count too (a superset); the ordinals of the rules and defines are not checked. A set without
        /// command and translate rules matches nothing (the preprocessor's _hasCommandrules / _hasTransrules).
        /// </remarks>
        internal bool MayMatch(string statementText)
        {
            if (string.IsNullOrEmpty(statementText))
            {
                return false;
            }
            var filter = Filter;
            if (filter.NoRules)
            {
                return false;
            }
            var text = statementText;
            int length = text.Length;
            for (int i = 0; i < length; i++)
            {
                if (!IsWordStart(text[i]) || (i > 0 && IsWordStart(text[i - 1])))
                {
                    continue;
                }
                int end = i + 1;
                while (end < length && IsWordPart(text[end]))
                {
                    end++;
                }
                var word = text.Substring(i, end - i);
                if (MayStartCommand(word) || MayStartTranslate(word) || filter.DefineWords.Contains(word))
                {
                    return true;
                }
            }
            if (ContainsAny(text, filter.OtherKeys) || ContainsAny(text, filter.OtherDefines))
            {
                return true;
            }
            return filter.OtherKeys.Length > 0 && text.IndexOf("__", StringComparison.Ordinal) >= 0;
        }

        private static bool ContainsAny(string text, string[] values)
        {
            foreach (var value in values)
            {
                if (text.IndexOf(value, StringComparison.OrdinalIgnoreCase) >= 0)
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>A word of <see cref="MayMatch"/> starts with an ASCII letter, '_' or another letter.</summary>
        private static bool IsWordStart(char c)
            => c < 128 ? (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || c == '_' : char.IsLetter(c);

        /// <summary>A word of <see cref="MayMatch"/> goes on over letters, digits and '_' (a subset of the lexer's identifier characters).</summary>
        private static bool IsWordPart(char c)
            => c < 128 ? (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z') || (c >= '0' && c <= '9') || c == '_' : char.IsLetterOrDigit(c);

        private static bool IsWord(string text)
        {
            if (string.IsNullOrEmpty(text) || !IsWordStart(text[0]))
            {
                return false;
            }
            foreach (var c in text)
            {
                if (!IsWordPart(c))
                {
                    return false;
                }
            }
            return true;
        }

        private MatchFilter? _filter;

        /// <summary>The data of <see cref="MayMatch"/>, built once (the set is immutable).</summary>
        private MatchFilter Filter
        {
            get
            {
                var filter = System.Threading.Volatile.Read(ref _filter);
                if (filter == null)
                {
                    filter = new MatchFilter(this);
                    System.Threading.Volatile.Write(ref _filter, filter);
                }
                return filter;
            }
        }

        /// <summary>
        /// The keys that are not words, and the defines that can produce a token that fits a key (<see cref="MayMatch"/>): a define
        /// whose value (any of its entries) holds a token whose text fits a command or translate key, the name of such a define, or
        /// (when there are keys that are not words) a "__" macro; split into words and other names. Names and keys ignore case.
        /// </summary>
        private sealed class MatchFilter
        {
            internal MatchFilter(XsUdcRuleSet set)
            {
                NoRules = set.Commands.Count == 0 && set.Translates.Count == 0;
                var otherKeys = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
                foreach (var key in set.Commands.Keys)
                {
                    if (!IsWord(key))
                    {
                        otherKeys.Add(key);
                    }
                }
                foreach (var key in set.Translates.Keys)
                {
                    if (!IsWord(key))
                    {
                        otherKeys.Add(key);
                    }
                }
                OtherKeys = new string[otherKeys.Count];
                otherKeys.CopyTo(OtherKeys);
                var relevant = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
                if (!NoRules)
                {
                    bool macros = OtherKeys.Length > 0;
                    bool changed = true;
                    while (changed)
                    {
                        changed = false;
                        foreach (var pair in set._defineHistory)
                        {
                            if (!relevant.Contains(pair.Key) && MayProduceKey(set, pair.Value, relevant, macros))
                            {
                                relevant.Add(pair.Key);
                                changed = true;
                            }
                        }
                    }
                }
                DefineWords = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
                var otherDefines = new List<string>();
                foreach (var name in relevant)
                {
                    if (IsWord(name))
                    {
                        DefineWords.Add(name);
                    }
                    else
                    {
                        otherDefines.Add(name);
                    }
                }
                OtherDefines = otherDefines.ToArray();
            }

            private static bool MayProduceKey(XsUdcRuleSet set, List<(int Ordinal, IList<XSharpToken>? Value)> entries, HashSet<string> relevant, bool macros)
            {
                foreach (var entry in entries)
                {
                    if (entry.Value == null)
                    {
                        continue;
                    }
                    foreach (var token in entry.Value)
                    {
                        var text = token?.Text;
                        if (string.IsNullOrEmpty(text))
                        {
                            continue;
                        }
                        if (set.MayStartCommand(text) || set.MayStartTranslate(text) || relevant.Contains(text)
                            || (macros && text.IndexOf("__", StringComparison.Ordinal) >= 0))
                        {
                            return true;
                        }
                    }
                }
                return false;
            }

            /// <summary>The set has no command and no translate rule: nothing matches.</summary>
            internal bool NoRules { get; }

            /// <summary>The command and translate keys that are not words.</summary>
            internal string[] OtherKeys { get; }

            /// <summary>The names of the defines that may produce a key token, the words.</summary>
            internal HashSet<string> DefineWords { get; }

            /// <summary>The names of the defines that may produce a key token, the others.</summary>
            internal string[] OtherDefines { get; }
        }

        /// <summary>The number of directive lines of the file (the highest ordinal); 0 for a header layer.</summary>
        internal int DirectiveCount { get; }

        /// <summary>
        /// The files the build included (a file layer: those of its own directives; the header layer: the standard header and its
        /// includes): full path, last write time (UTC) and length of a file on disk, or the name, <see cref="DateTime.MinValue"/>
        /// and the text length of an embedded header.
        /// </summary>
        internal IReadOnlyList<(string Path, DateTime Written, int Length)> Includes { get; }

        /// <summary>The includes the build looked for (found or not), each once (XsUdcRuleSets.Probe).</summary>
        internal IReadOnlyList<XsUdcRuleSets.Probe> Probes { get; }

        /// <summary>How <see cref="Probes"/> resolved from the folder of the document the layer was built for (XsUdcRuleSets.ProbeSignature).</summary>
        internal string ProbeSignature { get; }

        /// <summary>
        /// The rules and the defines at the end of the build: the start state of a file layer built on this header layer (cloned
        /// by the rules-only run, never changed).
        /// </summary>
        internal PPState EndState { get; }

        /// <summary>
        /// The #define symbols after the directive line <paramref name="ordinal"/> (0: those of the header): a read-only view over
        /// the define history; the mutators throw <see cref="NotSupportedException"/>.
        /// </summary>
        internal IDictionary<string, IList<XSharpToken>> DefinesAt(int ordinal) => new DefinesView(_defineHistory, ordinal);

        /// <summary>
        /// The directive ordinal of one of this file layer's own rules and the line of its first match token relative to the
        /// directive's first line (0 unless the token is on a ';' continuation line); (-1, -1) for any other rule.
        /// </summary>
        internal (int Ordinal, int LineOffset) OwnRuleLine(PPRule rule)
        {
            if (rule == null || !_ownRules.Contains(rule))
            {
                return (-1, -1);
            }
            var token = rule.FirstMatchToken;
            int line = token?.Line ?? 0;
            if (line < 1 || line >= _lineOrdinals.Length)
            {
                return (-1, -1);
            }
            int ordinal = _lineOrdinals[line];
            return (ordinal, line - _ordinalFirstLines[ordinal]);
        }

        /// <summary>The files of <see cref="Includes"/> on disk still have their write time and length.</summary>
        internal bool IncludesUnchanged()
        {
            foreach (var include in Includes)
            {
                if (include.Written == DateTime.MinValue)
                {
                    continue;   // an embedded header
                }
                try
                {
                    var info = new FileInfo(include.Path);
                    if (!info.Exists || info.LastWriteTimeUtc != include.Written || info.Length != include.Length)
                    {
                        return false;
                    }
                }
                catch (Exception)
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>The defines of <see cref="DefinesAt"/>: for each name the last history entry at or below the ordinal.</summary>
        private sealed class DefinesView : IDictionary<string, IList<XSharpToken>>
        {
            private readonly Dictionary<string, List<(int Ordinal, IList<XSharpToken>? Value)>> _history;
            private readonly int _ordinal;

            internal DefinesView(Dictionary<string, List<(int Ordinal, IList<XSharpToken>? Value)>> history, int ordinal)
            {
                _history = history;
                _ordinal = ordinal;
            }

            private static IList<XSharpToken>? ValueAt(List<(int Ordinal, IList<XSharpToken>? Value)> entries, int ordinal)
            {
                for (int i = entries.Count - 1; i >= 0; i--)
                {
                    if (entries[i].Ordinal <= ordinal)
                    {
                        return entries[i].Value;
                    }
                }
                return null;
            }

            public bool TryGetValue(string key, [System.Diagnostics.CodeAnalysis.MaybeNullWhen(false)] out IList<XSharpToken> value)
            {
                if (key != null && _history.TryGetValue(key, out var entries))
                {
                    var found = ValueAt(entries, _ordinal);
                    if (found != null)
                    {
                        value = found;
                        return true;
                    }
                }
                value = null!;
                return false;
            }

            public bool ContainsKey(string key) => TryGetValue(key, out _);

            public IList<XSharpToken> this[string key]
            {
                get => TryGetValue(key, out var value) ? value : throw new KeyNotFoundException(key);
                set => throw new NotSupportedException();
            }

            public IEnumerator<KeyValuePair<string, IList<XSharpToken>>> GetEnumerator()
            {
                foreach (var pair in _history)
                {
                    var value = ValueAt(pair.Value, _ordinal);
                    if (value != null)
                    {
                        yield return new KeyValuePair<string, IList<XSharpToken>>(pair.Key, value);
                    }
                }
            }

            IEnumerator IEnumerable.GetEnumerator() => GetEnumerator();

            public ICollection<string> Keys
            {
                get
                {
                    var keys = new List<string>();
                    foreach (var pair in this)
                    {
                        keys.Add(pair.Key);
                    }
                    return keys;
                }
            }

            public ICollection<IList<XSharpToken>> Values
            {
                get
                {
                    var values = new List<IList<XSharpToken>>();
                    foreach (var pair in this)
                    {
                        values.Add(pair.Value);
                    }
                    return values;
                }
            }

            public int Count
            {
                get
                {
                    int count = 0;
                    foreach (var entries in _history.Values)
                    {
                        if (ValueAt(entries, _ordinal) != null)
                        {
                            count++;
                        }
                    }
                    return count;
                }
            }

            public bool IsReadOnly => true;

            public bool Contains(KeyValuePair<string, IList<XSharpToken>> item)
                => TryGetValue(item.Key, out var value) && ReferenceEquals(value, item.Value);

            public void CopyTo(KeyValuePair<string, IList<XSharpToken>>[] array, int arrayIndex)
            {
                foreach (var pair in this)
                {
                    array[arrayIndex++] = pair;
                }
            }

            public void Add(string key, IList<XSharpToken> value) => throw new NotSupportedException();
            public void Add(KeyValuePair<string, IList<XSharpToken>> item) => throw new NotSupportedException();
            public bool Remove(string key) => throw new NotSupportedException();
            public bool Remove(KeyValuePair<string, IList<XSharpToken>> item) => throw new NotSupportedException();
            public void Clear() => throw new NotSupportedException();
        }
    }
}
