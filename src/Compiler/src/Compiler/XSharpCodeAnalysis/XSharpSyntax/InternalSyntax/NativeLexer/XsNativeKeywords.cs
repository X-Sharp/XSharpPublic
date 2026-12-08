//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System.Collections.Generic;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The keyword and directive tables of the native lexer, copied from the tables <c>XSharpLexer.KwIds</c> and
    /// <c>XSharpLexer.SymPPIds</c> of a lexer created with the same options return (read through the static
    /// <c>XSharpLexer.KeywordTables</c>, without a lexer object), cached per (dialect, macro script).
    /// Lookups compare like <see cref="XSharpKeywords"/> (<see cref="CaseInsensitiveComparison"/>) and take a span of the
    /// source, so the lexer does not allocate a string per identifier.
    /// </summary>
    internal sealed class XsNativeKeywords
    {
        private static readonly object s_lock = new object();
        private static readonly Dictionary<(XSharpDialect, bool), XsNativeKeywords> s_cache = new Dictionary<(XSharpDialect, bool), XsNativeKeywords>();

        private readonly Table _keywords;
        private readonly Table _directives;

        private XsNativeKeywords(Dictionary<string, int> keywords, Dictionary<string, int> directives)
        {
            _keywords = new Table(keywords);
            _directives = new Table(directives);
        }

        /// <summary>The tables of the lexer that <c>XSharpLexer.Create("", "", options)</c> returns.</summary>
        internal static XsNativeKeywords For(CSharpParseOptions options)
        {
            // Deliberate: XSharpLexer caches KwIds per dialect only (whichever lexer of the dialect came first, macro or not,
            // fixes the table), and this copies what KwIds returns. The key mirrors that and SymPPIds' key; do not "fix" it.
            var key = (options.Dialect, options.MacroScript);
            lock (s_lock)
            {
                if (s_cache.TryGetValue(key, out var cached))
                    return cached;
            }
            // The lexer's static tables (the same shared caches its KwIds / SymPPIds read), no lexer object
            var tables = XSharpLexer.KeywordTables(options);
            var result = new XsNativeKeywords(tables.KwIds, tables.SymPPIds);
            lock (s_lock)
            {
                if (s_cache.TryGetValue(key, out var cached))
                    return cached;
                s_cache[key] = result;
            }
            return result;
        }

        /// <summary>The keyword type of <c>s[start..start+length)</c>.</summary>
        internal bool TryKeyword(string s, int start, int length, out int type) => _keywords.TryGet(s, start, length, out type);

        /// <summary>The directive type of <c>s[start..start+length)</c> (with the leading '#').</summary>
        internal bool TryDirective(string s, int start, int length, out int type) => _directives.TryGet(s, start, length, out type);

        /// <summary>An open-addressing hash table over the lower-cased keys (linear probing, power-of-two size).</summary>
        private sealed class Table
        {
            private readonly string?[] _keys;
            private readonly int[] _values;
            private readonly int[] _hashes;
            private readonly int _mask;

            internal Table(Dictionary<string, int> source)
            {
                int size = 16;
                while (size < source.Count * 2)
                    size <<= 1;
                _keys = new string?[size];
                _values = new int[size];
                _hashes = new int[size];
                _mask = size - 1;
                foreach (var entry in source)
                {
                    var key = entry.Key;
                    int hash = Hash(key, 0, key.Length);
                    int i = hash & _mask;
                    while (_keys[i] != null)
                        i = (i + 1) & _mask;
                    _keys[i] = key;
                    _values[i] = entry.Value;
                    _hashes[i] = hash;
                }
            }

            private static int Hash(string s, int start, int length)
            {
                // FNV-1a over the lower-cased characters
                uint h = 2166136261;
                for (int i = 0; i < length; i++)
                {
                    h ^= CaseInsensitiveComparison.ToLower(s[start + i]);
                    h *= 16777619;
                }
                return (int)h;
            }

            internal bool TryGet(string s, int start, int length, out int value)
            {
                int hash = Hash(s, start, length);
                int i = hash & _mask;
                string? key;
                while ((key = _keys[i]) != null)
                {
                    if (_hashes[i] == hash && key.Length == length && Matches(key, s, start))
                    {
                        value = _values[i];
                        return true;
                    }
                    i = (i + 1) & _mask;
                }
                value = 0;
                return false;
            }

            private static bool Matches(string key, string s, int start)
            {
                for (int i = 0; i < key.Length; i++)
                {
                    char a = key[i];
                    char b = s[start + i];
                    if (a != b && CaseInsensitiveComparison.ToLower(a) != CaseInsensitiveComparison.ToLower(b))
                        return false;
                }
                return true;
            }
        }
    }
}
