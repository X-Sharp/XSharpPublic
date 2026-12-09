//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Text;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The native lexing path of the new parser: the native lexer (<see cref="XsNativeLexer"/>) and the green builder
    /// (<see cref="XsGreenBuilder"/>) in place of <see cref="XsTokenAdapter"/>, with the same green tokens.
    /// </summary>
    internal static class XsLex
    {
        /// <summary>
        /// Test hook: called with the path just before the native lex of <see cref="File"/>; a test makes it throw to force an
        /// internal failure (counted and rethrown). Thread-static; the test resets it in a finally.
        /// </summary>
        [ThreadStatic]
        internal static Action<string>? NativeFailureHook;

        /// <summary>
        /// Test seam: replaces <see cref="XsHeaderCache.PathUsable"/> for the <c>NoStdDef</c> path check of <see cref="File"/> (no path
        /// is unusable on .NET Core). Thread-static; the test resets it in a finally.
        /// </summary>
        [ThreadStatic]
        internal static Func<string, bool>? PathUsableForTests;

        private static bool PathUsable(string path)
        {
            var name = XsTokenAdapter.PreprocessorFileName(path);
            return PathUsableForTests?.Invoke(name) ?? XsHeaderCache.PathUsable(name);
        }

        // the paths an internal failure was traced for (once per path)
        private static readonly ConcurrentDictionary<string, byte> s_failedPaths = new ConcurrentDictionary<string, byte>(StringComparer.Ordinal);

        /// <summary>
        /// The route of a file with the native lexer's <paramref name="flags"/>, first match: a UDC
        /// directive, <c>#text</c>, a failed standard header, a header with <c>#pragma options</c> whose list was not collected
        /// (<see cref="XsHeaderInfo.Pragmas"/>), a header that leaves <c>#if</c> blocks open; native for a file without <c>#if</c>
        /// family, <c>#undef</c>, <c>#include</c>, <c>#line</c> or <c>#pragma</c> (<c>#define</c>, <c>#region</c>, <c>#error</c> /
        /// <c>#warning</c> / <c>#stdout</c> / <c>#nullable</c> and macro words do not change the tokens in ConditionalsOnly mode, in
        /// any shape); for a file with them (the pass drops the shapes that make the preprocessor throw: an active
        /// <c>#line</c> without operand, malformed <c>#pragma x (</c> lines, an include name with invalid characters, and
        /// <c>#line n "file"</c>), the route of the header's own pass when it stopped (<see cref="XsHeaderInfo.PassRoute"/>), else
        /// <see cref="XsLexRoute.NativeConditionals"/>: <see cref="File"/> runs the conditionals pass, which may still name a reason
        /// for the preprocessor. A file's own <c>#pragma options</c> are collected natively (<see cref="XsNativePragmas"/>).
        /// Every <c>Antlr*</c> result is a reason: <see cref="File"/> takes <see cref="XsLexRoute.NativePreprocessor"/> for it.
        /// </summary>
        /// <param name="header">The standard header's outputs; null without one (<c>NoStdDef</c>).</param>
        internal static XsLexRoute RouteOf(XsPpFlags flags, XsHeaderInfo? header)
        {
            if ((flags & XsPpFlags.Udc) != 0)
                return XsLexRoute.AntlrUdc;
            if ((flags & XsPpFlags.Text) != 0)
                return XsLexRoute.AntlrText;
            if (header != null)
            {
                if (header.Failed)
                    return XsLexRoute.AntlrHeaderFailed;
                if (header.HasPragmaOptions && header.Pragmas.IsDefault)
                    return XsLexRoute.AntlrHeaderPragma;
                if (header.LeavesBlocksOpen)
                    return header.PassRoute;
            }
            if ((flags & (XsPpFlags.Conditional | XsPpFlags.Undef | XsPpFlags.Include | XsPpFlags.Line | XsPpFlags.PragmaOther | XsPpFlags.PragmaOptions)) == 0)
                return XsLexRoute.Native;
            if (header != null && header.PassRoute != XsLexRoute.Native)
                return header.PassRoute;
            return XsLexRoute.NativeConditionals;
        }

        /// <summary>
        /// Lexes a whole file: <see cref="XsTokenAdapter.LexFile(string, CSharpParseOptions, string, out ImmutableArray{string}, out bool, out bool[], out IReadOnlyList{int}, bool)"/>
        /// for <see cref="XsLexerKind.Antlr"/> (route <see cref="XsLexRoute.AntlrOff"/>). For <see cref="XsLexerKind.Native"/> the
        /// native lexer runs and <see cref="RouteOf"/> decides: a file that needs the preprocessor takes route
        /// <see cref="XsLexRoute.NativePreprocessor"/> with that reason (<see cref="XsFileLex.Reason"/>): its native tokens as
        /// <c>XSharpToken</c>s (<see cref="XsAntlrTokens"/>) with today's preprocessor run
        /// (<see cref="XsTokenAdapter.LexFile(XsAntlrInput, string, CSharpParseOptions, string, bool, out XsFileLex, XsPpBrokenLines)"/>);
        /// a native file is built from the native tokens and takes the include files of the cached standard header run
        /// (<see cref="XsHeaderCache"/>; none without a header); a file with <c>#if</c> family, <c>#undef</c> or <c>#include</c> first
        /// runs the native conditionals pass (route <see cref="XsLexRoute.NativeConditionals"/>, or the pass's reason for
        /// <see cref="XsLexRoute.NativePreprocessor"/>). With <c>NoStdDef</c>, a file with directives or macros whose path
        /// the preprocessor cannot use (<see cref="XsHeaderCache.PathUsable"/>) takes the reason <see cref="XsLexRoute.AntlrHeaderFailed"/>,
        /// as the header cache's failure does without it. An exception of the native path is traced once per path, counted as
        /// <see cref="XsLexRoute.AntlrInternalFailure"/> and rethrown: there is no fallback to today's lexer (the callers'
        /// handling keeps the last good model). Every call counts its route (<see cref="XsLexCounters"/>). Uses the lexer and
        /// builder buffers of the current thread. A broken directive line is dropped on the native routes (the
        /// conditionals pass, the header evaluation, and before the preprocessor run of <see cref="XsLexRoute.NativePreprocessor"/>,
        /// <see cref="XsPpBrokenLines"/>); <see cref="XsFileLex.DirectiveErrors"/> and <see cref="XsFileLex.DroppedDirectives"/> say which.
        /// </summary>
        /// <param name="path">The file name; empty when there is none.</param>
        /// <param name="collectDirectives">Collect the directive starts (an Ide mode parse), as the adapter's parameter.</param>
        internal static ImmutableArray<XsGreenToken> File(string source, CSharpParseOptions options, string path, XsLexerKind lexer, bool collectDirectives,
            out XsFileLex lex)
        {
            if (lexer == XsLexerKind.Antlr)
            {
                return Antlr(source, options, path, collectDirectives, XsLexRoute.AntlrOff, out lex);
            }
            try
            {
                NativeFailureHook?.Invoke(path);
                XsHeaderInfo? header = null;
                ImmutableArray<string> includeFiles = default;
                var tokens = XsNativeLexer.LexThread(source, options);
                var route = RouteOf(tokens.Flags, null);
                bool runs = IsNativeRoute(route);
                // today's path runs the preprocessor when the file has directives or macros, or the standard header is on; the
                // preprocessor includes the header without NoStdDef, or with NoStdDef when StdDefs names one (initStdDefines)
                bool preprocessor = !options.NoStdDef || (tokens.Flags & XsPpFlags.Any) != 0;
                if (runs && preprocessor && XsHeaderCache.HasHeader(options))
                {
                    header = XsHeaderCache.Get(options, XsTokenAdapter.PreprocessorFileName(path));
                    route = RouteOf(tokens.Flags, header);
                }
                else if (runs && (tokens.Flags & XsPpFlags.Any) != 0 && !PathUsable(path))
                {
                    // NoStdDef: today's path runs the preprocessor for a file with directives or macros, and it fails on a path it
                    // cannot use (.NET Framework); its result (failed, no directive starts) is today's path's (with the standard
                    // header the header cache reports the same failure)
                    route = XsLexRoute.AntlrHeaderFailed;
                }
                bool passRan = false;
                XsDirectiveSink? directives = null;
                if (route == XsLexRoute.NativeConditionals)
                {
                    route = Conditionals(source, tokens, options, path, header, out includeFiles, out directives);
                    passRan = true;
                }
                if (!IsNativeRoute(route))
                {
                    // The reason's file is lexed natively and today's preprocessor runs over its tokens; a pass that
                    // stopped may have moved tokens to the DEFOUT channel, so the file is lexed again for clean tokens. Its broken
                    // directive lines are neutralized before the preprocessor sees them (it cannot throw on them)
                    if (passRan)
                    {
                        tokens = XsNativeLexer.LexThread(source, options);
                    }
                    var broken = XsPpBrokenLines.Find(source, tokens);
                    var input = XsAntlrTokens.Produce(source, tokens, XsTokenAdapter.PreprocessorFileName(path), options);
                    var pp = XsTokenAdapter.LexFile(input, source, options, path, collectDirectives, out lex, broken);
                    lex.Route = XsLexRoute.NativePreprocessor;
                    lex.Reason = route;
                    XsLexCounters.Count(XsLexRoute.NativePreprocessor);
                    return pp;
                }
                List<int>? starts = collectDirectives ? new List<int>() : null;
                var pragmas = MemvarPragmas(source, tokens, options, header);
                var sourceIndex = pragmas != null ? new List<int>() : null;
                var green = XsGreenBuilder.ForThread().Build(source, tokens, directiveStarts: starts, sourceIndex: sourceIndex);
                var memvarsAt = pragmas != null ? XsNativeMemvars.States(source, tokens, sourceIndex!, options, pragmas) : null;
                XsLexCounters.Count(route);
                lex = new XsFileLex
                {
                    IncludeFiles = !includeFiles.IsDefault ? includeFiles : header?.IncludeFiles ?? ImmutableArray<string>.Empty,
                    PreprocessorFailed = false,
                    MemvarsAt = memvarsAt,
                    DirectiveStarts = starts,
                    Route = route,
                    Reason = route,
                    DirectiveErrors = directives?.Errors ?? ImmutableArray<XsDirectiveError>.Empty,
                    DroppedDirectives = (directives?.Dropped ?? 0) + (header?.DroppedDirectives ?? 0),
                    DroppedLines = directives?.DroppedLines ?? ImmutableArray<TextSpan>.Empty,
                    HeaderDroppedDirectives = header?.DroppedDirectives ?? 0,
                };
                return green;
            }
            catch (Exception e)
            {
                // no fallback to today's lexer; traced once per path, counted, and the caller's failure handling
                // takes over (the last good model, lexer-only colors)
                if (s_failedPaths.TryAdd(path, 0))
                {
                    System.Diagnostics.Trace.TraceWarning("XsLex: the native lexer failed for '{0}': {1}", path, e);
                }
                XsLexCounters.Count(XsLexRoute.AntlrInternalFailure);
                throw;
            }
        }

        /// <summary>The routes whose green tokens the green builder makes from the native arrays (not <see cref="XsLexRoute.NativePreprocessor"/>, which goes through the adapter).</summary>
        private static bool IsNativeRoute(XsLexRoute route) => route == XsLexRoute.Native || route == XsLexRoute.NativeConditionals;

        /// <summary>
        /// The pragma options today's path collects for a native file, in its order: the standard header's (when the file takes
        /// it: <paramref name="header"/>), then the file's own (<see cref="XsNativePragmas.Collect"/>; an include with
        /// <c>#pragma options</c> routes the file to today's path). Null when none switches memvars: then there is no memvar table,
        /// as on today's path.
        /// </summary>
        private static List<XsPragmaOption>? MemvarPragmas(string source, XsNativeTokens tokens, CSharpParseOptions options, XsHeaderInfo? header)
        {
            bool fromHeader = header != null && !header.Pragmas.IsDefault && header.Pragmas.Length > 0;
            bool fromFile = (tokens.Flags & XsPpFlags.PragmaOptions) != 0;
            if (!fromHeader && !fromFile)
            {
                return null;
            }
            var pragmas = new List<XsPragmaOption>();
            if (fromHeader)
            {
                pragmas.AddRange(header!.Pragmas);
            }
            if (fromFile)
            {
                pragmas.AddRange(XsNativePragmas.Collect(source, tokens, options));
            }
            return XsNativePragmas.SwitchesMemvars(pragmas) ? pragmas : null;
        }

        /// <summary>
        /// The native conditionals pass over the file's <paramref name="tokens"/> (<see cref="XsNativeConditionals"/> with
        /// <see cref="XsNativeIncludes"/>): from the define state after the header (cloned) or the initial state without one; the
        /// excluded lines end on the DEFOUT channel, which the green builder turns into <see cref="XsSyntaxKind.DisabledTextTrivia"/>.
        /// Returns <see cref="XsLexRoute.NativeConditionals"/> with the include files (the header's, then the file's, as the
        /// preprocessor lists them), or the reason for today's path: the pass's, or <see cref="XsLexRoute.AntlrPragmaOptions"/>
        /// when a processed include has <c>#pragma options</c> (the preprocessor's include cache drops an include's pragmas, so
        /// today's result depends on its state there: such files keep today's path). <paramref name="directives"/> holds the broken
        /// directive lines the pass dropped; meaningful for <see cref="XsLexRoute.NativeConditionals"/> only.
        /// </summary>
        private static XsLexRoute Conditionals(string source, XsNativeTokens tokens, CSharpParseOptions options, string path, XsHeaderInfo? header,
            out ImmutableArray<string> includeFiles, out XsDirectiveSink directives)
        {
            includeFiles = default;
            var fileName = XsTokenAdapter.PreprocessorFileName(path);
            var state = header?.CloneDefinesAfter() ?? XsDefineState.Initial(options, fileName);
            var includes = new XsNativeIncludes(options, fileName, XsNativeIncludes.HasIfdefs(tokens));
            directives = includes.Directives;
            if (header != null)
            {
                includes.AddHeaderFiles(header.IncludeFiles);
            }
            var route = XsNativeConditionals.Run(source, tokens, state, includes);
            if (route != XsLexRoute.Native)
            {
                return route;
            }
            if (includes.PragmaOptions)
            {
                return XsLexRoute.AntlrPragmaOptions;
            }
            includeFiles = includes.SortedFiles();
            return XsLexRoute.NativeConditionals;
        }

        private static ImmutableArray<XsGreenToken> Antlr(string source, CSharpParseOptions options, string path, bool collectDirectives, XsLexRoute route,
            out XsFileLex lex)
        {
            XsLexCounters.Count(route);
            var green = XsTokenAdapter.LexFile(source, options, path, out var includeFiles, out var failed, out var memvarsAt, out var directiveStarts,
                collectDirectives);
            lex = new XsFileLex
            {
                IncludeFiles = includeFiles,
                PreprocessorFailed = failed,
                MemvarsAt = memvarsAt,
                DirectiveStarts = directiveStarts,
                Route = route,
                Reason = route,
                DirectiveErrors = ImmutableArray<XsDirectiveError>.Empty,
            };
            return green;
        }

        /// <summary>
        /// Lexes a string without the preprocessor: the native <see cref="XsTokenAdapter.Lex(string, CSharpParseOptions)"/>.
        /// Uses the lexer and builder buffers of the current thread.
        /// </summary>
        internal static ImmutableArray<XsGreenToken> Plain(string source, CSharpParseOptions options)
        {
            var tokens = XsNativeLexer.LexThread(source, options);
            return XsGreenBuilder.ForThread().Build(source, tokens);
        }

        /// <summary>
        /// The incremental parser's slice lex with the disabled spans of the old tree re-applied: <see cref="XsTokenAdapter.LexSlice"/>
        /// for <see cref="XsLexerKind.Antlr"/>; for <see cref="XsLexerKind.Native"/> its algorithm over the native token arrays (the tokens
        /// inside each span move to the DEFOUT channel, the last one of each span is flagged, each span becomes one
        /// <see cref="XsSyntaxKind.DisabledTextTrivia"/>). An exception of the native path does not fall back to ANTLR: it returns a default array
        /// (counted in <see cref="XsLexCounters.SliceFallbacks"/>, not as a whole-file route; traced once per process). Uses the lexer and builder buffers of the current thread.
        /// </summary>
        /// <param name="disabledSpans">Slice-relative, sorted, non-overlapping spans.</param>
        /// <returns>The tokens, or a default array when a span does not start and end at token boundaries of the slice, or the native lex failed
        /// (the incremental parser then reparses in full).</returns>
        internal static ImmutableArray<XsGreenToken> Slice(string source, CSharpParseOptions options, IReadOnlyList<TextSpan> disabledSpans, XsLexerKind lexer)
        {
            if (lexer == XsLexerKind.Antlr)
            {
                return XsTokenAdapter.LexSlice(source, options, disabledSpans);
            }
            try
            {
                NativeSliceFailureHook?.Invoke();
                return NativeSlice(source, options, disabledSpans);
            }
            catch (Exception e)
            {
                // No ANTLR fallback. An internal failure of the native path is counted, traced once per process, and
                // gives the default array, the incremental parser's signal for a full reparse (which lexes the file natively)
                if (Interlocked.Exchange(ref s_sliceFailureTraced, 1) == 0)
                {
                    System.Diagnostics.Trace.TraceWarning("XsLex: the native slice lex failed, the incremental parser reparses in full: {0}", e);
                }
                XsLexCounters.CountSliceFallback();
                t_sliceFailures++;
                return default;
            }
        }

        /// <summary>
        /// Test hook: called just before the native lex of <see cref="Slice"/>; a test makes it throw to force the internal-failure
        /// fallback. Thread-static; the test resets it in a finally.
        /// </summary>
        [ThreadStatic]
        internal static Action? NativeSliceFailureHook;

        private static int s_sliceFailureTraced;

        [ThreadStatic]
        private static int t_sliceFailures;

        /// <summary>
        /// The native slice lexes of <see cref="Slice"/> on the current thread that fell back to today's lexer, since the thread
        /// started: the parity gate (LexParity) reads it before and after a file, so a fallback cannot pass as parity.
        /// </summary>
        internal static int SliceFailuresOnThread => t_sliceFailures;

        private static ImmutableArray<XsGreenToken> NativeSlice(string source, CSharpParseOptions options, IReadOnlyList<TextSpan> disabledSpans)
        {
            var tokens = XsNativeLexer.LexThread(source, options);
            if (disabledSpans.Count == 0)
            {
                return XsGreenBuilder.ForThread().Build(source, tokens);
            }
            int n = tokens.Count;
            var start = tokens.Start;
            var spanEnds = new bool[n];
            int i = 0;
            foreach (var span in disabledSpans)
            {
                if (span.IsEmpty)
                {
                    continue;
                }
                while (i < n && start[i] < span.Start)
                {
                    i++;
                }
                if (i >= n || start[i] != span.Start)
                {
                    return default;     // a token crosses the span start
                }
                int last = i;
                for (; i < n && start[i] < span.End; i++)
                {
                    tokens.Channel[i] = XSharpLexer.DEFOUTCHANNEL;
                    last = i;
                }
                if (tokens.Stop[last] + 1 != span.End)
                {
                    return default;     // a token crosses the span end
                }
                spanEnds[last] = true;
            }
            return XsGreenBuilder.ForThread().Build(source, tokens, spanEnds);
        }
    }

    /// <summary>The outputs of <see cref="XsLex.File"/> besides the tokens, as <c>XsTokenAdapter.LexFile</c>'s out parameters.</summary>
    internal struct XsFileLex
    {
        /// <summary>The files the preprocessor (or the cached standard header run) included, ordinal order.</summary>
        internal ImmutableArray<string> IncludeFiles;

        /// <summary>True when the preprocessor ran (today's path or <see cref="XsLexRoute.NativePreprocessor"/>) and threw; always false on
        /// <see cref="XsLexRoute.Native"/> and <see cref="XsLexRoute.NativeConditionals"/>.</summary>
        internal bool PreprocessorFailed;

        /// <summary>The compiler's HasMemVars per green token; null when no <c>#pragma options</c> switches it (on the native path: those
        /// of the standard header and the file).</summary>
        internal bool[]? MemvarsAt;

        /// <summary>The directive starts with <c>collectDirectives</c> (empty when there are none); null without it, or when the
        /// preprocessor failed.</summary>
        internal IReadOnlyList<int>? DirectiveStarts;

        /// <summary>The path the file took.</summary>
        internal XsLexRoute Route;

        /// <summary>
        /// Why the file took <see cref="Route"/>: for <see cref="XsLexRoute.NativePreprocessor"/> the former today's-path route
        /// (<see cref="XsLexRoute.AntlrUdc"/>, <see cref="XsLexRoute.AntlrIfExpression"/>, ...), so logs and the bench can count per
        /// reason; for every other route the route itself.
        /// </summary>
        internal XsLexRoute Reason;

        /// <summary>
        /// The broken directive lines of the document the native path reports, in document order; a
        /// default array means none (today's path never reports them).
        /// </summary>
        internal ImmutableArray<XsDirectiveError> DirectiveErrors;

        /// <summary>
        /// The directive lines the native path dropped that change the result against today's path (on which the preprocessor throws,
        /// or <c>#line n "file"</c>): those of <see cref="DirectiveErrors"/> and the silent ones (inactive, in an include, in the
        /// standard header). The parity gate's cause <c>brokendirective</c>; 0 on today's path.
        /// </summary>
        internal int DroppedDirectives;

        /// <summary>
        /// The spans of the directive tokens of the dropped lines of <see cref="DroppedDirectives"/> that are lines of the document itself
        /// (active or not), in document order; a default array means none. The parity gate blanks them in today's lex.
        /// </summary>
        internal ImmutableArray<TextSpan> DroppedLines;

        /// <summary>The part of <see cref="DroppedDirectives"/> that lies in the standard header (no document line, traced only).</summary>
        internal int HeaderDroppedDirectives;
    }
}
