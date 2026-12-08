//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Runtime.CompilerServices;
using System.Threading;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;

namespace XSharp.LanguageService
{
    /// <summary>
    /// No old-lexer fallback: what kind of token source the classifier installed for a version of the new path. A
    /// parse result's tree source, or the lexer-only source of the new lexer (TreeTokenSource.LexOnly) for a version the new
    /// parser failed on or whose tree source threw. The old lexer is never installed on the new path.
    /// </summary>
    internal enum SourceKind
    {
        Tree,
        LexOnly,
    }

    /// <summary>
    /// The classifier's mode, read per call (the check boxes can change while a file is open). Tree: the
    /// new-parser option on for a supported dialect, entity parsing and syntax highlighting on (colors from the parse). Brake:
    /// the option on, a supported dialect and Disable Entity Parsing or Disable Syntax Colorization ticked (no parse; colors, if
    /// any, from the new lexer's lexer-only view). Old: the option off or an unsupported dialect (ClassifyBuffer, XsParser).
    /// </summary>
    internal enum ClassifierMode
    {
        Tree,
        Brake,
        Old,
    }

    /// <summary>What LexAsync does for a version in a mode (<see cref="NewPathSources.LexStepOf"/>).</summary>
    internal enum LexStep
    {
        /// <summary>The old path: ClassifyBuffer (the old lexer), then ParseAsync when it lexed.</summary>
        Old,
        /// <summary>The tree path: the lazy version (PrepareTreeVersion), then ParseAsync, which installs the tree source.</summary>
        TreeParse,
        /// <summary>Brake mode, highlighting on: the lazy version and the lexer-only install of a new version; no parse.</summary>
        BrakeInstall,
        /// <summary>Brake mode, highlighting off: no colors, no parse, no document; an existing document's new version
        /// is prepared lazily (<see cref="NewPathSources.PreparesVersion"/>).</summary>
        Nothing,
    }

    /// <summary>The token source GetTokenSource serves the consumers (<see cref="NewPathSources.ConsumerSourceOf"/>).</summary>
    internal enum ConsumerSource
    {
        /// <summary>The installed source of the buffer through the seam (SeamSource), in every mode as before.</summary>
        Installed,
        /// <summary>The lexer-only source of the version (BeforeInstallSource), cached and counted once per version.</summary>
        BeforeInstall,
        /// <summary>The old path: the document's XDocument.OldPathTokenSource.</summary>
        OldPath,
        /// <summary>No document: every line lexed alone into nothing (<see cref="NewPathSources.EmptySource"/>).</summary>
        Empty,
    }

    /// <summary>
    /// No old-lexer fallback: the token sources the classifier builds on the new path when it
    /// has no tree of a version, as static helpers so that the choice and the counting are testable without Visual Studio. Every
    /// method that names TreeTokenSource is NoInlining: with the new-parser option off none of them runs, so XSharp.Syntax.Ide
    /// stays unloaded.
    /// </summary>
    internal static class NewPathSources
    {
        /// <summary>
        /// The lexer-only source of one version (<see cref="TreeTokenSource.LexOnly"/>) for a version the classifier
        /// installs or serves without a tree; counted once as lexonly (<see cref="TokenSeamCounters.CountLexOnly"/>), never the
        /// old lexer. A native-lexer failure gives a source without code tokens (TreeTokenSource.LexOnly), no exception.
        /// </summary>
        /// <param name="text">The text of the version.</param>
        /// <param name="path">The document's path (SourceWalker.SourcePath).</param>
        /// <param name="dialect">The dialect name (SourceWalker.ActiveParseOptions).</param>
        /// <param name="vsValues">The project's option values.</param>
        /// <param name="version">The version number of the snapshot.</param>
        /// <param name="counters">The classifier's counters (udcfallback of the rule match).</param>
        /// <param name="log">Logs the first exception of the rule match.</param>
        [MethodImpl(MethodImplOptions.NoInlining)]
        internal static IXsTokenSource LexOnlyVersion(string text, string path, string dialect, IReadOnlyList<string> vsValues, int version,
            TokenSeamCounters counters, Action<Exception> log)
        {
            var source = TreeTokenSource.LexOnly(text, path, dialect, vsValues, version, counters, log);
            TokenSeamCounters.CountLexOnly();
            return source;
        }

        /// <summary>
        /// The new lexer's one-line lex of a version (the LexText of its lexer-only source), the source built on the
        /// first call and kept (a race may build it twice; an exception is not kept, the next call tries again). Not counted as
        /// lexonly (no version is served by it): the seam counts each line it lexes as linelex.
        /// </summary>
        /// <param name="build">Builds the lexer-only source of the version (<see cref="LexOnlyLines"/>).</param>
        internal static LineLexer LazyLineLexer(Func<IXsTokenSource> build)
        {
            if (build == null)
                throw new ArgumentNullException(nameof(build));
            var source = new Lazy<IXsTokenSource>(build, LazyThreadSafetyMode.PublicationOnly);
            return (lineText, lineStart, line) => source.Value.LexText(lineText, lineStart, line);
        }

        /// <summary>The lexer-only source of a version for its one-line lex only (<see cref="LazyLineLexer"/>): not counted.</summary>
        [MethodImpl(MethodImplOptions.NoInlining)]
        internal static IXsTokenSource LexOnlyLines(string text, string path, string dialect, IReadOnlyList<string> vsValues, int version,
            TokenSeamCounters counters, Action<Exception> log)
            => TreeTokenSource.LexOnly(text, path, dialect, vsValues, version, counters, log);

        /// <summary>
        /// The token source of a snapshot over a new-path source (a tree or a lexer-only source): a changed line lexed
        /// alone with the source's own one-line lex, and after an exception of the source with <paramref name="fallback"/>
        /// (null: the source's one-line lex), both the new lexer and so both counted as linelex, never as oldlex.
        /// </summary>
        internal static SnapshotTokenSource Seam(IXsTokenSource source, ISnapshotLines lines, LineLexer fallback, Func<int, bool> isContinued,
            TokenSeamCounters counters, Action<Exception> log)
        {
            if (source == null)
                throw new ArgumentNullException(nameof(source));
            return new SnapshotTokenSource(source, lines, source.LexText, fallback ?? source.LexText, isContinued, counters, log,
                lineLexIsOld: false, fallbackIsOld: false);
        }

        /// <summary>
        /// The token source of <paramref name="lines"/> before the first install of the buffer (document open) on the new
        /// path: the lexer-only source of that version (cached in <paramref name="cache"/> per version, built and counted once,
        /// <see cref="LexOnlyVersion"/>), read through <see cref="Seam"/>; the line continuation rule from its own line flags.
        /// </summary>
        /// <param name="cache">The classifier's cache of the last version served this way.</param>
        /// <param name="buffer">The buffer the version belongs to (a version number is unique per buffer only).</param>
        /// <param name="lines">The requested snapshot's lines (its version).</param>
        /// <param name="text">The text of the requested snapshot, read when the source is built.</param>
        internal static SnapshotTokenSource BeforeInstall(VersionCache cache, object buffer, ISnapshotLines lines, Func<string> text,
            string path, string dialect, IReadOnlyList<string> vsValues, TokenSeamCounters counters, Action<Exception> log)
        {
            if (cache == null)
                throw new ArgumentNullException(nameof(cache));
            if (lines == null)
                throw new ArgumentNullException(nameof(lines));
            int version = lines.Version;
            var source = cache.Get(buffer, version, () => LexOnlyVersion(text(), path, dialect, vsValues, version, counters, log));
            return Seam(source, lines, null, line => ColorCore.FlagsOf(source, line).HasFlag(LineFlags.IsContinued), counters, log);
        }

        /// <summary>The name of <paramref name="kind"/> in the classifier's log lines (source=tree|lexonly).</summary>
        internal static string NameOf(SourceKind kind) => kind == SourceKind.Tree ? "tree" : "lexonly";

        /// <summary>
        /// The classifier's mode from the new path being on for the buffer (SourceWalker.UsesNewParser: the
        /// option on and a supported dialect) and the two check boxes (XSettings.DisableEntityParsing,
        /// XEditorSettings.DisableSyntaxHighlighting). Names no XSharp.Syntax.Ide type.
        /// </summary>
        internal static ClassifierMode ModeOf(bool usesNewParser, bool disableEntityParsing, bool disableHighlighting)
        {
            if (!usesNewParser)
                return ClassifierMode.Old;
            return BrakeSet(disableEntityParsing, disableHighlighting) ? ClassifierMode.Brake : ClassifierMode.Tree;
        }

        /// <summary>The one definition of "a parser brake is set": Disable Entity Parsing or Disable Syntax Colorization
        /// ticked. The classifier's mode, its colors-from-parse test and the token bridge's consumers all use it.</summary>
        internal static bool BrakeSet(bool disableEntityParsing, bool disableHighlighting) => disableEntityParsing || disableHighlighting;

        /// <summary>What LexAsync does in <paramref name="mode"/>; ClassifyBuffer only in the old
        /// mode.</summary>
        internal static LexStep LexStepOf(ClassifierMode mode, bool disableHighlighting)
        {
            switch (mode)
            {
                case ClassifierMode.Tree:
                    return LexStep.TreeParse;
                case ClassifierMode.Brake:
                    return disableHighlighting ? LexStep.Nothing : LexStep.BrakeInstall;
                default:
                    return LexStep.Old;
            }
        }

        /// <summary>The lex of <paramref name="step"/> hands over to ParseAsync when it succeeded (the old path: when
        /// ClassifyBuffer lexed); a brake step never does.</summary>
        internal static bool LexParses(LexStep step) => step == LexStep.TreeParse || step == LexStep.Old;

        /// <summary>
        /// ParseAsync may parse in <paramref name="mode"/>; false in brake mode, where it returns
        /// at once without ParseCompleted (Parse() from CompletionXmlDoc too). The old mode keeps its own guard
        /// (DisableEntityParsing).
        /// </summary>
        internal static bool MayParse(ClassifierMode mode) => mode != ClassifierMode.Brake;

        /// <summary>
        /// LexAsync makes the buffer's current snapshot the document's lazy version (PrepareTreeVersion, no
        /// lex): on the tree path and in brake mode with highlighting on (which create the document), in brake mode with
        /// highlighting off only when a document exists already (the box ticked while the file was open: its whole-file accessors
        /// then read the lexer-only list and oldlex stays attached; no document is created). Never on the old path.
        /// </summary>
        internal static bool PreparesVersion(LexStep step, bool hasDocument)
        {
            switch (step)
            {
                case LexStep.TreeParse:
                case LexStep.BrakeInstall:
                    return true;
                case LexStep.Nothing:
                    return hasDocument;
                default:
                    return false;
            }
        }

        /// <summary>
        /// The consumers' token source (GetTokenSource): an installed source of the buffer first (every
        /// mode, as before; in brake mode it is not dropped); without one the before-install lexer-only source on the tree path and in brake
        /// mode, with highlighting off only when a document exists (without one the empty source, as before: features that need a
        /// document stay off); the old path unchanged (OldPathTokenSource, the empty source without a document). Brake mode never
        /// gives the old path's source.
        /// </summary>
        internal static ConsumerSource ConsumerSourceOf(LexStep step, bool hasInstalled, bool hasDocument)
        {
            if (hasInstalled)
                return ConsumerSource.Installed;
            switch (step)
            {
                case LexStep.TreeParse:
                case LexStep.BrakeInstall:
                    return ConsumerSource.BeforeInstall;
                case LexStep.Nothing:
                    return hasDocument ? ConsumerSource.BeforeInstall : ConsumerSource.Empty;
                default:
                    return hasDocument ? ConsumerSource.OldPath : ConsumerSource.Empty;
            }
        }

        /// <summary>The token source of a buffer without a document (GetTokenSource, <see cref="ConsumerSource.Empty"/>): an empty
        /// base, every line lexed alone into nothing; nothing counted.</summary>
        internal static SnapshotTokenSource EmptySource(ISnapshotLines lines)
            => new SnapshotTokenSource(new LexerTokenSource(null, null, -1), lines, NoLex, NoLex, null, null, null);

        private static IList<IToken> NoLex(string lineText, int lineStart, int line) => new List<IToken>();

        /// <summary>
        /// A brake lex of <paramref name="version"/> of <paramref name="buffer"/> installs its lexer-only
        /// source: nothing is installed, or another buffer's source, or an older version. The installed version itself keeps its
        /// source (a tree source of the version the box was ticked on keeps its colors; a forced repaint repaints it); a newer
        /// one is never replaced (Install refuses it).
        /// </summary>
        internal static bool NeedsBrakeInstall(bool hasInstalled, object installedBuffer, int installedVersion, object buffer, int version)
            => !hasInstalled || !ReferenceEquals(installedBuffer, buffer) || installedVersion < version;

        /// <summary>
        /// The lexer-only source of <paramref name="version"/> for the brake install or the brake mode's
        /// whole-file list: from <paramref name="cache"/> when a consumer built it first (<see cref="BeforeInstall"/>), else
        /// built (<see cref="LexOnlyVersion"/>) and kept there, so the version is counted once as lexonly. Not a failure: no
        /// fallback is noted.
        /// </summary>
        /// <param name="text">The text of the version, read when the source is built.</param>
        internal static IXsTokenSource BrakeInstallSource(VersionCache cache, object buffer, int version, Func<string> text,
            string path, string dialect, IReadOnlyList<string> vsValues, TokenSeamCounters counters, Action<Exception> log)
        {
            if (cache == null)
                throw new ArgumentNullException(nameof(cache));
            if (text == null)
                throw new ArgumentNullException(nameof(text));
            return cache.Get(buffer, version, () => LexOnlyVersion(text(), path, dialect, vsValues, version, counters, log));
        }

        /// <summary>
        /// The whole-file token list of a lexer-only source (<see cref="TreeTokenSource.WholeFileTokens"/>: the
        /// shape of the token bridge's list, the end of file token last), for MaterializeTokens in brake mode in place of
        /// TokenBridge.Lex, which parses. New tokens per call; nothing counted.
        /// </summary>
        [MethodImpl(MethodImplOptions.NoInlining)]
        internal static IList<IToken> LexOnlyTokens(IXsTokenSource source)
        {
            if (!(source is TreeTokenSource tree) || !tree.IsLexOnly)
                throw new ArgumentException("a lexer-only source is expected", nameof(source));
            return tree.WholeFileTokens();
        }
    }

    /// <summary>
    /// The token source of the last version (buffer and version number) served before the first install; a request for
    /// another version replaces it. Thread safe: a race builds a version twice, one result is kept.
    /// </summary>
    internal sealed class VersionCache
    {
        private sealed class Entry
        {
            internal Entry(object buffer, int version, IXsTokenSource source)
            {
                Buffer = buffer;
                Version = version;
                Source = source;
            }
            internal readonly object Buffer;
            internal readonly int Version;
            internal readonly IXsTokenSource Source;
        }

        private Entry _last;

        /// <summary>The cached source of <paramref name="buffer"/> and <paramref name="version"/>, else <paramref name="build"/>'s
        /// (kept as the last one).</summary>
        internal IXsTokenSource Get(object buffer, int version, Func<IXsTokenSource> build)
        {
            var last = Volatile.Read(ref _last);
            if (last != null && ReferenceEquals(last.Buffer, buffer) && last.Version == version)
                return last.Source;
            var source = build();
            Volatile.Write(ref _last, new Entry(buffer, version, source));
            return source;
        }

        /// <summary>Forgets the cached source (after the first install: the installed source serves every version).</summary>
        internal void Clear() => Volatile.Write(ref _last, null);
    }
}
