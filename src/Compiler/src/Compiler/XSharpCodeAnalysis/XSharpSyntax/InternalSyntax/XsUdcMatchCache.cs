//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Concurrent;
using System.Runtime.CompilerServices;
using System.Threading;
using Microsoft.CodeAnalysis.CSharp;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The matches of statements against one rule set (<see cref="XsUdcMatcher.Match"/>), shared by every version of a document
    /// with the same directives, by the documents that share the set, and by the parser's UDC oracle (<see cref="XsUdcOracle"/>)
    /// and the colors (XSharp.Syntax.Ide UdcDocumentRules.Match), so a statement is matched once per rule set (moved from
    /// XSharp.Syntax.Ide, where it was UdcMatchCache: the classifier installs a new matcher view per version, and
    /// without the cache each version lexed and matched the statements again; concat-vo: 1.3 ms per incremental region walk, 231 ms
    /// per whole-file walk). Keyed by options (reference), path, ordinal and statement text;
    /// positions relative to the statement. Bounded: two generations of <see cref="GenerationSize"/> entries; a full current
    /// generation becomes the old one (the old one is dropped), and a hit in the old generation is carried into the current one.
    /// Lives as long as its rule set. Thread safe.
    /// </summary>
    internal sealed class XsUdcMatchCache
    {
        /// <summary>The entries of one generation.</summary>
        internal const int GenerationSize = 16384;

        private static readonly ConditionalWeakTable<XsUdcRuleSet, XsUdcMatchCache> s_caches = new ConditionalWeakTable<XsUdcRuleSet, XsUdcMatchCache>();

        private readonly object _gate = new object();
        private ConcurrentDictionary<Key, XsUdcMatch[]> _current = new ConcurrentDictionary<Key, XsUdcMatch[]>();
        private ConcurrentDictionary<Key, XsUdcMatch[]> _old = new ConcurrentDictionary<Key, XsUdcMatch[]>();
        private int _count;         // the entries of _current (ConcurrentDictionary.Count takes every lock)

        /// <summary>The cache of <paramref name="set"/>.</summary>
        internal static XsUdcMatchCache Of(XsUdcRuleSet set) => s_caches.GetValue(set, _ => new XsUdcMatchCache());

        private static int s_skipped;
        private static int s_skipViolations;

        /// <summary>
        /// Diagnostics: the statements <see cref="Match"/> answered without the matcher and without the cache so far,
        /// process wide, because no rule of the set can match them (<see cref="XsUdcRuleSet.MayMatch"/>).
        /// </summary>
        internal static int Skipped => Volatile.Read(ref s_skipped);

        /// <summary>
        /// Tests and corpus checks: the skipped statements for which the matcher, run anyway because of
        /// <see cref="VerifySkipsForTests"/>, marked a token (the prefilter would have been wrong); 0 is the exactness proof.
        /// </summary>
        internal static int SkipViolations => Volatile.Read(ref s_skipViolations);

        /// <summary>Tests: no prefilter, every statement goes to the cache and the matcher.</summary>
        internal static bool PrefilterOffForTests;

        /// <summary>
        /// Tests and corpus checks: a statement the prefilter skips is matched anyway (not cached, not counted as a run); a non-empty
        /// result counts in <see cref="SkipViolations"/> and is returned.
        /// </summary>
        internal static bool VerifySkipsForTests;

        /// <summary>
        /// The matches of <paramref name="statementText"/> at <paramref name="ordinal"/> (relative to the statement start) from the
        /// cache of <paramref name="set"/>; on a miss the matcher runs (<paramref name="ran"/>) and its result is added. Prefilter:
        /// a statement no rule of the set can match (<see cref="XsUdcRuleSet.MayMatch"/>) gets no match without the cache or the
        /// matcher. The key has no lexer kind: both kinds give the same matches.
        /// </summary>
        /// <param name="lexer">The lexer of the statement's tokens on a miss (<see cref="XsUdcMatcher.Match"/>).</param>
        internal static XsUdcMatch[] Match(XsUdcRuleSet set, int ordinal, string statementText, CSharpParseOptions options, string? path, out bool ran,
            XsLexerKind lexer = XsLexerKind.Antlr)
        {
            ran = false;
            if (string.IsNullOrEmpty(statementText))
            {
                return Array.Empty<XsUdcMatch>();
            }
            if (!PrefilterOffForTests && !set.MayMatch(statementText))
            {
                Interlocked.Increment(ref s_skipped);
                if (VerifySkipsForTests)
                {
                    var check = XsUdcMatcher.Match(set, ordinal, statementText, 0, options, path, lexer);
                    if (check.Count > 0)
                    {
                        Interlocked.Increment(ref s_skipViolations);
                        var marked = new XsUdcMatch[check.Count];
                        for (int i = 0; i < marked.Length; i++)
                        {
                            marked[i] = check[i];
                        }
                        return marked;
                    }
                }
                return Array.Empty<XsUdcMatch>();
            }
            var cache = Of(set);
            var key = new Key(options, path, ordinal, statementText);
            if (!cache.TryGet(key, out var matches))
            {
                ran = true;
                var found = XsUdcMatcher.Match(set, ordinal, statementText, 0, options, path, lexer);
                matches = found.Count == 0 ? Array.Empty<XsUdcMatch>() : new XsUdcMatch[found.Count];
                for (int i = 0; i < matches.Length; i++)
                {
                    matches[i] = found[i];
                }
                cache.Add(key, matches);
            }
            return matches;
        }

        /// <summary>The entries of both generations (tests).</summary>
        internal int Count
        {
            get
            {
                lock (_gate)
                {
                    return _count + _old.Count;
                }
            }
        }

        /// <summary>The matches of <paramref name="key"/>, relative to the statement start; a hit in the old generation is carried over.</summary>
        internal bool TryGet(Key key, out XsUdcMatch[] matches)
        {
            if (Volatile.Read(ref _current).TryGetValue(key, out matches!))
            {
                return true;
            }
            if (Volatile.Read(ref _old).TryGetValue(key, out matches!))
            {
                Add(key, matches);
                return true;
            }
            return false;
        }

        /// <summary>Adds the matches of <paramref name="key"/> (relative to the statement start); a race adds equal results.</summary>
        internal void Add(Key key, XsUdcMatch[] matches)
        {
            lock (_gate)
            {
                if (_count >= GenerationSize)
                {
                    Volatile.Write(ref _old, _current);
                    Volatile.Write(ref _current, new ConcurrentDictionary<Key, XsUdcMatch[]>());
                    _count = 0;
                }
                if (_current.TryAdd(key, matches))
                {
                    _count++;
                }
            }
        }

        /// <summary>A statement as the matcher sees it: the document's options (by reference) and path, the ordinal, the text.</summary>
        internal readonly struct Key : IEquatable<Key>
        {
            private readonly object _options;
            private readonly string _path;
            private readonly int _ordinal;
            private readonly string _text;

            internal Key(object options, string? path, int ordinal, string text)
            {
                _options = options;
                _path = path ?? string.Empty;
                _ordinal = ordinal;
                _text = text;
            }

            public bool Equals(Key other)
                => _ordinal == other._ordinal && ReferenceEquals(_options, other._options) && string.Equals(_text, other._text, StringComparison.Ordinal)
                    && string.Equals(_path, other._path, StringComparison.Ordinal);

            public override bool Equals(object? obj) => obj is Key other && Equals(other);

            public override int GetHashCode() => StringComparer.Ordinal.GetHashCode(_text) * 397 ^ _ordinal;
        }
    }
}
