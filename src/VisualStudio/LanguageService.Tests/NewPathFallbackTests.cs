//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.SyntaxTree;
using Microsoft.VisualStudio.Text;
using XSharp.LanguageService.Colorizer;
using XSharp.Syntax.Ide;
using Xunit;
using static XSharp.LanguageService.Tests.SnapshotTokenSourceTests;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// No old-lexer fallback: the sources the classifier builds on the new path when it has no tree
    /// of a version (NewPathSources), their counting (lexonly, linelex, never oldlex), and the end of the stay on XsParser
    /// (IdeDocumentState). In the bridge-lex collection: they read the process-wide lexonly counter.
    /// </summary>
    [Collection(nameof(BridgeLexCounterCollection))]
    public class NewPathFallbackTests
    {
        private static readonly string[] Lines =
        {
            "FUNCTION Start() AS VOID",     // 0
            "    LOCAL x AS INT",           // 1
            "    x := 1",                   // 2
            "    // a comment",             // 3
            "    RETURN",                   // 4
        };

        private static readonly string Text = string.Join("\r\n", Lines);

        private static readonly string[] NoValues = Array.Empty<string>();

        private static void NoLog(Exception e) => throw new InvalidOperationException("no log expected", e);

        private static IXsTokenSource FailedVersion(string text, int version, TokenSeamCounters counters)
            => NewPathSources.LexOnlyVersion(text, SeamFixtures.DocumentPath, "Core", NoValues, version, counters, NoLog);

        private static void AssertSameLines(IXsTokenSource expected, IXsTokenSource actual, int lines)
        {
            for (int line = 0; line < lines; line++)
                SeamFixtures.AssertSameTokens(expected.LineTokens(line, false), actual.LineTokens(line, false), "line " + line);
        }

        /// <summary>A version the new parser failed on, with no install before it (the first parse at open
        /// crashed), gets the lexer-only source of the new lexer: counted once as lexonly, no old lexer.</summary>
        [Fact]
        public void Fallback_FirstVersion_InstallsLexOnly()
        {
            var counters = new TokenSeamCounters();
            int before = TokenSeamCounters.LexOnly;
            var source = FailedVersion(Text, 1, counters);
            Assert.True(Assert.IsType<TreeTokenSource>(source).IsLexOnly);
            Assert.Equal(1, source.Version);
            Assert.Equal(1, TokenSeamCounters.LexOnly - before);
            // the new lexer's tokens of the version, colors from them
            AssertSameLines(SeamFixtures.LexOnly(Text, "Core"), source, Lines.Length);
            Assert.NotEmpty(ColorCore.ColorsOnLines(source, 0, source.LineCount - 1));
            Assert.Equal(0, counters.OldLex);
            Assert.Equal(0, counters.LineLex);
        }

        /// <summary>The replacement of a tree source that threw is the lexer-only source of the same
        /// version; a changed line of a newer snapshot read through it is lexed alone by the new lexer: linelex, never oldlex.</summary>
        [Fact]
        public void SwitchToLexer_LineLexIsNewLexer()
        {
            var counters = new TokenSeamCounters();
            var replacement = FailedVersion(Text, 2, counters);
            Assert.True(((TreeTokenSource)replacement).IsLexOnly);
            var edited = (string[])Lines.Clone();
            edited[2] = "    x := 10";
            var lines = new FakeSnapshotLines(edited, 3, l => new LineOrigin(l, 0, l == 2));
            var seam = NewPathSources.Seam(replacement, lines, null, l => false, counters, NoLog);
            var tokens = seam.LineTokens(2, false);
            Assert.Contains(tokens, t => t.Text == "10");
            Assert.Equal(1, counters.LineLex);
            Assert.Equal(0, counters.OldLex);
            // an unchanged line: no lex
            seam.LineTokens(1, false);
            Assert.Equal(1, counters.LineLex);
            seam.LexLine(2);
            Assert.Equal(2, counters.LineLex);
            Assert.Equal(0, counters.OldLex);
        }

        /// <summary>A tree source whose reads throw: the seam's fallback is the new lexer's one-line lex of the version (built
        /// lazily, once), counted as linelex, not oldlex; the build is not counted as lexonly.</summary>
        [Fact]
        public void SeamSource_TreeThrows_FallbackIsNewLexer()
        {
            var counters = new TokenSeamCounters();
            int before = TokenSeamCounters.LexOnly;
            int builds = 0;
            var fallback = NewPathSources.LazyLineLexer(() =>
            {
                builds++;
                return NewPathSources.LexOnlyLines(Text, SeamFixtures.DocumentPath, "Core", NoValues, 1, counters, NoLog);
            });
            Assert.Equal(0, builds);
            var tree = new Throwing(SeamFixtures.New(Text, "Core"));
            var lines = new FakeSnapshotLines(Lines, 1, l => new LineOrigin(l, 0, false));
            var logged = new List<Exception>();
            var seam = NewPathSources.Seam(tree, lines, fallback, l => false, counters, logged.Add);
            var tokens = seam.LineTokens(2, false);
            AssertSameTokensIgnoringEof(SeamFixtures.LexOnly(Text, "Core").LexText(Lines[2], lines.LineStart(2), 2), tokens);
            seam.LineTokens(4, false);
            Assert.Equal(1, builds);
            Assert.Equal(2, counters.LineLex);
            Assert.Equal(0, counters.OldLex);
            Assert.Equal(0, TokenSeamCounters.LexOnly - before);
            Assert.Single(logged);
        }

        private static void AssertSameTokensIgnoringEof(IList<IToken> expected, IList<IToken> actual)
        {
            Assert.Equal(expected.Select(t => t.Type + ":" + t.Text + "@" + t.StartIndex), actual.Select(t => t.Type + ":" + t.Text + "@" + t.StartIndex));
        }

        /// <summary>Before the first install (document open) on the new path the token source of a snapshot is its
        /// lexer-only source, built and counted once per version, the old lexer never reached.</summary>
        [Fact]
        public void GetTokenSource_BeforeInstall_NewPath_IsLexOnly()
        {
            var counters = new TokenSeamCounters();
            var cache = new VersionCache();
            var buffer = new object();
            int before = TokenSeamCounters.LexOnly;
            int reads = 0;
            var lines = new FakeSnapshotLines(Lines, 4, l => new LineOrigin(l, 0, false));
            Func<string> text = () => { reads++; return lines.Text; };
            var first = NewPathSources.BeforeInstall(cache, buffer, lines, text, SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            Assert.Equal(4, first.Version);
            Assert.Equal(Lines.Length, first.LineCount);
            AssertSameLines(SeamFixtures.LexOnly(Text, "Core"), first, Lines.Length);
            Assert.True(((TreeTokenSource)cache.Get(buffer, 4, () => throw new InvalidOperationException("cached"))).IsLexOnly);
            Assert.Equal(1, TokenSeamCounters.LexOnly - before);
            // the same version again: the cached source, nothing built or counted
            var second = NewPathSources.BeforeInstall(cache, buffer, lines, text, SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            AssertSameLines(first, second, Lines.Length);
            Assert.Equal(1, reads);
            Assert.Equal(1, TokenSeamCounters.LexOnly - before);
            // a newer version: its own source, counted
            var newer = new FakeSnapshotLines(Lines, 5, l => new LineOrigin(l, 0, false));
            NewPathSources.BeforeInstall(cache, buffer, newer, () => newer.Text, SeamFixtures.DocumentPath, "Core", NoValues, counters, NoLog);
            Assert.Equal(2, TokenSeamCounters.LexOnly - before);
            Assert.Equal(0, counters.OldLex);
            Assert.Equal(0, counters.LineLex);
        }

        /// <summary>No stay on XsParser on the new path: after two crashed updates in a row the third update parses again
        /// (a full parse) and gives a result; the failures are only counted (for the log).</summary>
        [Fact]
        public void IdeDocumentState_RepeatedFailures_KeepTrying()
        {
            Assert.Null(typeof(IdeDocumentState).GetProperty("StayOnOldParser"));
            var state = new IdeDocumentState(new ParseOptionsKey(null, "Core"));
            int parses = 0;
            bool crash = true;
            Func<string, XsIdeDocument> parse = text =>
            {
                parses++;
                if (crash)
                    throw new InvalidOperationException("crash " + parses);
                return XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = "Core", SourcePath = SeamFixtures.DocumentPath });
            };
            Assert.Null(state.UpdateTo(new TextSnapshot(Text, 1), parse));
            Assert.Equal(1, state.Failures);
            Assert.Null(state.UpdateTo(new TextSnapshot(Text, 2), parse));
            Assert.Equal(2, state.Failures);
            Assert.Contains("crash 2", state.LastFailure);
            crash = false;
            var snapshot = new TextSnapshot(Text, 3);
            var result = state.UpdateTo(snapshot, parse);
            Assert.NotNull(result);
            Assert.NotNull(result.Tokens);
            Assert.Equal(3, parses);
            Assert.Equal(0, state.Failures);
            Assert.Same(snapshot, state.Snapshot);
        }

        /// <summary>A source whose reads throw (a bug in the tree source), its one-line lex too.</summary>
        private sealed class Throwing : IXsTokenSource
        {
            private readonly IXsTokenSource _inner;

            internal Throwing(IXsTokenSource inner) => _inner = inner;

            public int Version => _inner.Version;
            public int LineCount => _inner.LineCount;
            public string GetText(int start, int length) => _inner.GetText(start, length);
            public XsToken TokenAt(int position) => throw new InvalidOperationException("TokenAt");
            public IReadOnlyList<XsToken> TokensOnLine(int line, bool withContinuation) => throw new InvalidOperationException("TokensOnLine");
            public int LineOf(int position) => _inner.LineOf(position);
            public int LineStart(int line) => _inner.LineStart(line);
            public IList<IToken> LineTokens(int line, bool withContinuation) => throw new InvalidOperationException("LineTokens");
            public IList<IToken> LexText(string lineText, int lineStart, int line) => throw new InvalidOperationException("LexText");
            public bool IsNonCodeLine(int line) => throw new InvalidOperationException("IsNonCodeLine");
            public IList<IToken> LexLine(int line) => throw new InvalidOperationException("LexLine");
            public bool CopiesTokens => true;
        }

        /// <summary>A snapshot with a text and a version number only (IdeDocumentState.UpdateTo of a full parse reads GetText).</summary>
        internal sealed class TextSnapshot : ITextSnapshot
        {
            private readonly string _text;
            private readonly Version _version;

            internal TextSnapshot(string text, int version)
            {
                _text = text;
                _version = new Version(version);
            }

            public string GetText() => _text;
            public ITextVersion Version => _version;
            public int Length => _text.Length;
            public ITextBuffer TextBuffer => null;
            public Microsoft.VisualStudio.Utilities.IContentType ContentType => throw new NotSupportedException();
            public int LineCount => throw new NotSupportedException();
            public IEnumerable<ITextSnapshotLine> Lines => throw new NotSupportedException();
            public char this[int position] => _text[position];
            public string GetText(Span span) => _text.Substring(span.Start, span.Length);
            public string GetText(int startIndex, int length) => _text.Substring(startIndex, length);
            public char[] ToCharArray(int startIndex, int length) => _text.ToCharArray(startIndex, length);
            public void CopyTo(int sourceIndex, char[] destination, int destinationIndex, int count) => _text.CopyTo(sourceIndex, destination, destinationIndex, count);
            public ITrackingPoint CreateTrackingPoint(int position, PointTrackingMode trackingMode) => throw new NotSupportedException();
            public ITrackingPoint CreateTrackingPoint(int position, PointTrackingMode trackingMode, TrackingFidelityMode trackingFidelity) => throw new NotSupportedException();
            public ITrackingSpan CreateTrackingSpan(Span span, SpanTrackingMode trackingMode) => throw new NotSupportedException();
            public ITrackingSpan CreateTrackingSpan(Span span, SpanTrackingMode trackingMode, TrackingFidelityMode trackingFidelity) => throw new NotSupportedException();
            public ITrackingSpan CreateTrackingSpan(int start, int length, SpanTrackingMode trackingMode) => throw new NotSupportedException();
            public ITrackingSpan CreateTrackingSpan(int start, int length, SpanTrackingMode trackingMode, TrackingFidelityMode trackingFidelity) => throw new NotSupportedException();
            public ITextSnapshotLine GetLineFromLineNumber(int lineNumber) => throw new NotSupportedException();
            public ITextSnapshotLine GetLineFromPosition(int position) => throw new NotSupportedException();
            public int GetLineNumberFromPosition(int position) => throw new NotSupportedException();
            public void Write(System.IO.TextWriter writer, Span span) => writer.Write(GetText(span));
            public void Write(System.IO.TextWriter writer) => writer.Write(_text);
        }

        private sealed class Version : ITextVersion
        {
            internal Version(int number) => VersionNumber = number;

            public int VersionNumber { get; }
            public int ReiteratedVersionNumber => VersionNumber;
            public ITextVersion Next => null;
            public INormalizedTextChangeCollection Changes => null;
            public ITextBuffer TextBuffer => null;
            public int Length => throw new NotSupportedException();
            public ITrackingPoint CreateTrackingPoint(int position, PointTrackingMode trackingMode) => throw new NotSupportedException();
            public ITrackingPoint CreateTrackingPoint(int position, PointTrackingMode trackingMode, TrackingFidelityMode trackingFidelity) => throw new NotSupportedException();
            public ITrackingSpan CreateTrackingSpan(Span span, SpanTrackingMode trackingMode) => throw new NotSupportedException();
            public ITrackingSpan CreateTrackingSpan(Span span, SpanTrackingMode trackingMode, TrackingFidelityMode trackingFidelity) => throw new NotSupportedException();
            public ITrackingSpan CreateTrackingSpan(int start, int length, SpanTrackingMode trackingMode) => throw new NotSupportedException();
            public ITrackingSpan CreateTrackingSpan(int start, int length, SpanTrackingMode trackingMode, TrackingFidelityMode trackingFidelity) => throw new NotSupportedException();
            public ITrackingSpan CreateCustomTrackingSpan(Span span, TrackingFidelityMode trackingFidelity, object customState, CustomTrackToVersion behavior) => throw new NotSupportedException();
        }
    }
}
