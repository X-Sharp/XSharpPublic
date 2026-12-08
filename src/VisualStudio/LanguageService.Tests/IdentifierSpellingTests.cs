//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The identifier case of the formatter (XDocument.IdentifierSpelling) on the new path. A lazy version has no
    /// identifier index from PrepareTreeVersion until its source is installed; a format in that window (format-on-type after
    /// a ClassificationChanged that comes before the install) found no spelling and skipped the fix, which the old path, keeping
    /// the index of the version before, does not. The spelling now falls back to the version before; the index itself
    /// (Identifiers, read by the identifier highlight with positions) stays empty in that window.
    /// </summary>
    public class IdentifierSpellingTests
    {
        private static IDictionary<string, IList<IToken>> Index(params string[] names)
        {
            var ids = new Dictionary<string, IList<IToken>>(StringComparer.OrdinalIgnoreCase);
            foreach (var name in names)
            {
                if (!ids.TryGetValue(name, out var list))
                {
                    list = new List<IToken>();
                    ids.Add(name, list);
                }
                list.Add(new CommonToken(XSharpLexer.ID, name));
            }
            return ids;
        }

        private static NewPathFallbackTests.TextSnapshot Snapshot(int version) => new NewPathFallbackTests.TextSnapshot("", version);

        private static void Lazy(XDocument document, NewPathFallbackTests.TextSnapshot snapshot)
            => document.SetLazy(snapshot, new XSharpLineState(), (d, s) => { });

        [Fact]
        public void LazyVersionWithoutIndex_SpellingFromVersionBefore()
        {
            var v1 = Snapshot(1);
            var document = new XDocument(null, new List<IToken>(), v1);
            Lazy(document, v1);
            int builds = 0;
            document.SetIdentifierSource(v1, () => { builds++; return Index("nCount", "ncount"); });
            Assert.Equal("nCount", document.IdentifierSpelling("ncount"));
            Assert.Equal(1, builds);

            // the next version before its install: no index of its own, the spelling of version 1 (built once)
            var v2 = Snapshot(2);
            Lazy(document, v2);
            Assert.Empty(document.Identifiers);
            Assert.Equal("nCount", document.IdentifierSpelling("ncount"));
            Assert.Equal("other", document.IdentifierSpelling("other"));
            Assert.Equal(1, builds);

            // a version that never got a source keeps the index before it
            var v3 = Snapshot(3);
            Lazy(document, v3);
            Assert.Equal("nCount", document.IdentifierSpelling("NCOUNT"));

            // installed: its own index only, no fallback for a name it lacks
            document.SetIdentifierSource(v3, () => Index("NCount"));
            Assert.Equal("NCount", document.IdentifierSpelling("ncount"));
            Assert.Equal("other", document.IdentifierSpelling("other"));
        }

        [Fact]
        public void LazyVersionBuiltIndex_IsTheNextFallback()
        {
            var v1 = Snapshot(1);
            var document = new XDocument(null, new List<IToken>(), v1);
            Lazy(document, v1);
            document.SetIdentifierSource(v1, () => Index("First"));
            var v2 = Snapshot(2);
            Lazy(document, v2);
            int builds = 0;
            document.SetIdentifierSource(v2, () => { builds++; return Index("Second"); });
            Assert.Equal("Second", document.IdentifierSpelling("SECOND"));
            // version 3 falls back to version 2's built index, not to version 1's, and does not build it again
            Lazy(document, Snapshot(3));
            Assert.Equal("Second", document.IdentifierSpelling("second"));
            Assert.Equal("first", document.IdentifierSpelling("first"));
            Assert.Equal(1, builds);
        }

        [Fact]
        public void Clear_DropsTheFallback()
        {
            var v1 = Snapshot(1);
            var document = new XDocument(null, new List<IToken>(), v1);
            Lazy(document, v1);
            document.SetIdentifierSource(v1, () => Index("nCount"));
            var v2 = Snapshot(2);
            Lazy(document, v2);
            Assert.Equal("nCount", document.IdentifierSpelling("ncount"));
            document.Clear();
            Lazy(document, Snapshot(3));
            Assert.Equal("ncount", document.IdentifierSpelling("ncount"));
        }
    }
}
