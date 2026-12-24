//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using Antlr4.Runtime;
using Antlr4.Runtime.Misc;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Text;
using InternalSyntaxList = Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList;
using IPPLexerServices = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax.IPPLexerServices;
using XSharpPreprocessor = Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax.XSharpPreprocessor;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// Converts the token stream of the (ANTLR based) <see cref="XSharpLexer"/> into green tokens with trivia.
    /// The preprocessor output is never used: <see cref="Lex(string, CSharpParseOptions)"/> does not run it at all,
    /// <see cref="LexFile(string, CSharpParseOptions, string, out ImmutableArray{string})"/> runs it only to mark the inactive code. Every character of the source ends up either in the text of a
    /// token or in a trivia node, so the concatenation of <c>ToFullString()</c> of all tokens is the source text.
    /// </summary>
    /// <remarks>
    /// Trivia rules:
    /// <list type="bullet">
    /// <item>Trailing trivia of a token are the hidden-channel tokens (whitespace, comments, line continuations)
    /// that follow it on the same line, up to but not including the next default-channel token (or the
    /// end of the line). A token that ends the line itself (an EOS token with a line break) has no trailing trivia.
    /// A line continuation (';' before the line break) keeps the line going: the line break that belongs to it is
    /// part of the trailing trivia.</item>
    /// <item>Everything else is leading trivia of the next token.</item>
    /// <item>Preprocessor lines (#define, #ifdef, ... including their line break) are collapsed into one
    /// <see cref="XsSyntaxKind.PreprocessorLineTrivia"/>, inactive text (DEFOUT channel, only present when
    /// a preprocessor ran) becomes <see cref="XsSyntaxKind.DisabledTextTrivia"/>, XML doc comments become
    /// <see cref="XsSyntaxKind.DocCommentTrivia"/>.</item>
    /// <item>Trivia left over at the end of the file is attached as leading trivia to a zero width
    /// <see cref="XsSyntaxKind.EndOfFileToken"/>. That token is only added when there is such trivia.</item>
    /// </list>
    /// </remarks>
    internal static class XsTokenAdapter
    {
        private const int HiddenChannel = TokenConstants.HiddenChannel;
        private const int DefaultChannel = TokenConstants.DefaultChannel;

        public static ImmutableArray<XsGreenToken> Lex(SourceText text, CSharpParseOptions options)
            => Lex(text.ToString(), options);

        /// <summary>Lexes a string; the incremental parser uses it for a slice of the text that starts at the beginning of a line.</summary>
        public static ImmutableArray<XsGreenToken> Lex(string source, CSharpParseOptions options)
        {
            var lexer = XsAntlrLexCounters.Create(XsAntlrLexSite.PlainLex, source, "", options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            return Convert(stream.GetTokens(), source);
        }

        /// <summary>
        /// Lexes a slice like <see cref="Lex(string, CSharpParseOptions)"/> and re-applies the disabled text a full parse has
        /// there: every token inside one of <paramref name="disabledSpans"/> is moved to the DEFOUT channel, and each span becomes
        /// exactly one <see cref="XsSyntaxKind.DisabledTextTrivia"/> (the text of a DisabledTextTrivia of <see cref="LexFile(string, CSharpParseOptions, string, out ImmutableArray{string})"/> is
        /// fixed by its span, so this reproduces its merging of excluded lines and their EOS). The incremental parser passes the
        /// disabled regions of the old tree.
        /// </summary>
        /// <param name="disabledSpans">Slice-relative, sorted, non-overlapping spans.</param>
        /// <returns>The tokens, or a default array when a span does not start and end at token boundaries of the slice.</returns>
        internal static ImmutableArray<XsGreenToken> LexSlice(string source, CSharpParseOptions options, IReadOnlyList<TextSpan> disabledSpans)
        {
            var lexer = XsAntlrLexCounters.Create(XsAntlrLexSite.SliceLex, source, "", options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var tokens = stream.GetTokens();
            if (disabledSpans.Count == 0)
            {
                return Convert(tokens, source);
            }
            var spanEnds = new bool[tokens.Count];
            int n = tokens.Count;
            int i = 0;
            foreach (var span in disabledSpans)
            {
                if (span.IsEmpty)
                {
                    continue;
                }
                while (i < n && tokens[i].Type != TokenConstants.Eof && tokens[i].StartIndex < span.Start)
                {
                    i++;
                }
                if (i >= n || tokens[i].Type == TokenConstants.Eof || tokens[i].StartIndex != span.Start)
                {
                    return default;     // a token crosses the span start
                }
                int last = i;
                for (; i < n && tokens[i].Type != TokenConstants.Eof && tokens[i].StartIndex < span.End; i++)
                {
                    if (tokens[i] is not IWritableToken t)
                    {
                        return default;
                    }
                    t.Channel = XSharpLexer.DEFOUTCHANNEL;
                    last = i;
                }
                if (tokens[last].StopIndex + 1 != span.End)
                {
                    return default;     // a token crosses the span end
                }
                spanEnds[last] = true;
            }
            return Convert(tokens, source, spanEnds);
        }

        /// <summary>
        /// Lexes a whole file the way XsParser does (VsParser.LexerHelper): when the file has preprocessor tokens or the
        /// standard header applies (<c>!NoStdDef</c>), the <see cref="XSharpPreprocessor"/> runs over the lexer tokens with
        /// <see cref="XSharpPreprocessor.MarkInactiveCode"/> in its <see cref="XSharpPreprocessor.ConditionalsOnly"/> mode, so the
        /// code it excludes (#if/#ifdef regions, with the defines of the file, its includes and the standard header) is on the
        /// DEFOUT channel and becomes <see cref="XsSyntaxKind.DisabledTextTrivia"/>. The preprocessor errors are discarded.
        /// </summary>
        /// <param name="path">The file name the preprocessor resolves relative includes against; empty when there is none.</param>
        /// <param name="includeFiles">The files the preprocessor included (its IncludedFiles keys, ordinal order); empty when it did not run.</param>
        internal static ImmutableArray<XsGreenToken> LexFile(string source, CSharpParseOptions options, string path, out ImmutableArray<string> includeFiles)
            => LexFile(source, options, path, out includeFiles, out _);

        /// <param name="preprocessorFailed">True when the preprocessor threw (the tokens were restored, nothing is marked); tests.</param>
        internal static ImmutableArray<XsGreenToken> LexFile(string source, CSharpParseOptions options, string path, out ImmutableArray<string> includeFiles, out bool preprocessorFailed)
            => LexFile(source, options, path, out includeFiles, out preprocessorFailed, out _);

        /// <param name="memvarsAt">The compiler's HasMemVars per green token (<see cref="MemvarStates"/>, the file's
        /// <c>#pragma options("memvar", ...)</c> lines); null when no such pragma switches it.</param>
        internal static ImmutableArray<XsGreenToken> LexFile(string source, CSharpParseOptions options, string path, out ImmutableArray<string> includeFiles, out bool preprocessorFailed,
            out bool[]? memvarsAt)
            => LexFile(source, options, path, out includeFiles, out preprocessorFailed, out memvarsAt, out _, collectDirectives: false);

        /// <param name="directiveStarts">With <paramref name="collectDirectives"/> (an Ide mode parse): the directive lines of the
        /// file for its UDC rule set (XsUdcDirectives.Of), in document order: for each directive line that becomes a
        /// <see cref="XsSyntaxKind.PreprocessorLineTrivia"/>, the start of its first token (on the preprocessor channel), as
        /// XsUdcDirectives.Walk defines it over the tree. Null without <paramref name="collectDirectives"/> and when the preprocessor
        /// failed.</param>
        internal static ImmutableArray<XsGreenToken> LexFile(string source, CSharpParseOptions options, string path, out ImmutableArray<string> includeFiles, out bool preprocessorFailed,
            out bool[]? memvarsAt, out IReadOnlyList<int>? directiveStarts, bool collectDirectives = true)
        {
            var tokens = LexFileTokens(source, options, path, conditionalsOnly: true, out includeFiles, out preprocessorFailed, out _, out var pragmaOptions);
            // the sources list is only read by MemvarStates, and only for a memvar pragma
            var sources = HasMemvarPragma(pragmaOptions) ? new List<IToken?>(tokens.Count / 2 + 1) : null;
            var starts = collectDirectives && !preprocessorFailed ? new List<int>() : null;
            var green = Convert(tokens, source, null, sources, starts);
            memvarsAt = MemvarStates(sources, options, pragmaOptions);
            directiveStarts = starts;
            return green;
        }

        /// <summary>
        /// <see cref="LexFile(string, CSharpParseOptions, string, out ImmutableArray{string}, out bool, out bool[], out IReadOnlyList{int}, bool)"/>
        /// over the tokens of the native lexer (route <see cref="XsLexRoute.NativePreprocessor"/>):
        /// <paramref name="input"/> holds <paramref name="source"/>'s <c>XSharpToken</c>s as <c>XSharpLexer</c> would produce them
        /// (<see cref="XsAntlrTokens"/>), and the same preprocessor run marks the inactive code; no lexer lexes the file. The
        /// preprocessor takes the native lexer services (<see cref="XsNativeLexerServices"/>): its include files are lexed
        /// natively too, and no <see cref="XSharpLexer"/> is constructed. <paramref name="input"/>'s tokens are changed and restored as
        /// on today's path. The route of <paramref name="lex"/> is left to the caller. <paramref name="broken"/> are the
        /// broken directive lines of the file; they are neutralized before the preprocessor runs (it cannot throw on them) and restored
        /// before the green tokens are built, and give <see cref="XsFileLex.DirectiveErrors"/> and <see cref="XsFileLex.DroppedDirectives"/>.
        /// A broken line of an include file is neutralized by the services and reported on the document's <c>#include</c> line
        /// (<see cref="XsDirectiveErrorKind.InIncludeFile"/>); one of the standard header is counted in
        /// <see cref="XsFileLex.HeaderDroppedDirectives"/> and traced. When the preprocessor's conditionals-only include cache gave the
        /// result of an include with broken lines (they were not seen), the file is run once more without that cache
        /// (<see cref="XSharpPreprocessor.ConditionalsOnly"/> off, which marks the same tokens), so the lines are reported on every parse.
        /// </summary>
        /// <param name="path">The file name; empty when there is none (<see cref="PreprocessorFileName"/>, as <paramref name="input"/> was produced with).</param>
        internal static ImmutableArray<XsGreenToken> LexFile(XsAntlrInput input, string source, CSharpParseOptions options, string path, bool collectDirectives,
            out XsFileLex lex, XsPpBrokenLines? broken = null)
        {
            IList<IToken> tokens;
            ImmutableArray<string> includeFiles;
            bool preprocessorFailed;
            IList<PragmaOption> pragmaOptions;
            ImmutableArray<XsDirectiveError> directiveErrors;
            int dropped;
            int headerDropped;
            ImmutableArray<TextSpan> droppedLines;
            bool conditionalsOnly = true;
            while (true)
            {
                broken?.Neutralize(input.Tokens);
                var errors = new List<ParseErrorData>();
                var services = new XsNativeLexerServices(input, options, errors);
                XsNativeLexerServices.Report? report = null;
                preprocessorFailed = true;     // until the run returns: an exception restores the token types and reports nothing
                directiveErrors = ImmutableArray<XsDirectiveError>.Empty;
                dropped = 0;
                droppedLines = ImmutableArray<TextSpan>.Empty;
                try
                {
                    tokens = LexFileTokens(input, options, path, conditionalsOnly, out includeFiles, out preprocessorFailed, out _, out pragmaOptions, errors, services);
                    if (!preprocessorFailed)
                    {
                        report = IncludeErrors(services, input.Tokens, path);
                    }
                }
                finally
                {
                    if (broken != null)
                    {
                        directiveErrors = broken.Restore(input.Tokens, errors, preprocessorFailed, out dropped, out droppedLines, report?.InIncludes);
                    }
                }
                if (conditionalsOnly && !preprocessorFailed && services.MissedBrokenIncludes(includeFiles))
                {
                    // the conditionals-only include cache hid an include's broken lines: run again without it, on the tokens as produced
                    // (the run left the excluded ones on the DEFOUT channel)
                    foreach (var token in input.Tokens)
                    {
                        if (token is XSharpToken t)
                        {
                            t.Channel = t.OriginalChannel;
                        }
                    }
                    conditionalsOnly = false;
                    continue;
                }
                headerDropped = report?.HeaderDropped ?? 0;
                dropped += (report?.Dropped ?? 0) + headerDropped;
                if (report != null)
                {
                    TraceHeader(services, report, path);
                }
                break;
            }
            var sources = HasMemvarPragma(pragmaOptions) ? new List<IToken?>(tokens.Count / 2 + 1) : null;
            var starts = collectDirectives && !preprocessorFailed ? new List<int>() : null;
            var green = Convert(tokens, source, null, sources, starts);
            lex = new XsFileLex
            {
                IncludeFiles = includeFiles,
                PreprocessorFailed = preprocessorFailed,
                MemvarsAt = MemvarStates(sources, options, pragmaOptions),
                DirectiveStarts = starts,
                DirectiveErrors = directiveErrors,
                DroppedDirectives = dropped,
                DroppedLines = droppedLines,
                HeaderDroppedDirectives = headerDropped,
            };
            return green;
        }

        /// <summary>
        /// <see cref="XsNativeLexerServices.IncludeErrors"/> of the run; null when it throws. It is diagnostics only: the
        /// exception is traced and the file goes on without the errors of its includes (no <see cref="XsNativeLexerServices.Report.InIncludes"/>).
        /// </summary>
        private static XsNativeLexerServices.Report? IncludeErrors(XsNativeLexerServices services, IList<IToken> document, string path)
        {
            try
            {
                return services.IncludeErrors(document);
            }
            catch (Exception e)
            {
                System.Diagnostics.Trace.TraceWarning("XsTokenAdapter: the include diagnostics failed for '{0}', the file goes on without them: {1}", path, e);
                return null;
            }
        }

        /// <summary><see cref="XsNativeLexerServices.TraceHeader"/>; an exception of it is traced, the file goes on.</summary>
        private static void TraceHeader(XsNativeLexerServices services, XsNativeLexerServices.Report report, string path)
        {
            try
            {
                services.TraceHeader(report, PreprocessorFileName(path));
            }
            catch (Exception e)
            {
                System.Diagnostics.Trace.TraceWarning("XsTokenAdapter: the standard header trace failed for '{0}': {1}", path, e);
            }
        }

        /// <summary>
        /// <see cref="Convert(IList{IToken})"/> with the memvar table of <see cref="MemvarStates"/> for the result (one entry per green
        /// token, built from the lexer token each green token came from); the oracle path (XsSyntaxTree.ParseTokens).
        /// </summary>
        internal static ImmutableArray<XsGreenToken> Convert(IList<IToken> tokens, CSharpParseOptions options, IList<PragmaOption>? pragmaOptions, out bool[]? memvarsAt)
        {
            var sources = HasMemvarPragma(pragmaOptions) ? new List<IToken?>(tokens.Count / 2 + 1) : null;
            var green = Convert(tokens, null, null, sources, endOfLineAtEndOfInput: true);
            memvarsAt = MemvarStates(sources, options, pragmaOptions);
            return green;
        }

        /// <summary>
        /// The green tokens of <see cref="Convert(IList{IToken}, CSharpParseOptions, IList{PragmaOption}, out bool[])"/> and, per green
        /// token index, the lexer token it was made from (null for the zero-width end-of-file token). The compiler maps the new
        /// parser's syntax errors back to its own tokens with it; the conversion is deterministic, so the green tokens are the ones
        /// the parse read.
        /// </summary>
        internal static ImmutableArray<XsGreenToken> ConvertWithSources(IList<IToken> tokens, out List<IToken?> sources)
        {
            sources = new List<IToken?>(tokens.Count / 2 + 1);
            return Convert(tokens, null, null, sources, endOfLineAtEndOfInput: true);
        }

        /// <summary>
        /// The compiler's HasMemVars (XSharpParser.HasMemVars: <c>Options.HasOption(CompilerOption.MemVars, context, PragmaOptions)</c>)
        /// for a statement that starts at each green token: <paramref name="sources"/> holds, per green token index, the lexer token
        /// that <see cref="Convert(IList{IToken}, string, bool[], List{IToken}, List{int}, bool)"/> made it from (null for a synthesized end-of-file
        /// token), so the table is in step with the green tokens whatever the conversion folds into trivia (the EOS of an excluded
        /// line, preprocessor lines, ...). Each entry is <see cref="CSharpParseOptions.HasOption2"/> with that lexer token and the
        /// preprocessor's pragma options, so a <c>#pragma options("memvar", on | off | default)</c> line (or an options pop) above the
        /// token decides as for ANTLR. Null when no pragma option names MemVars (or All): then the option value alone decides.
        /// The callers collect <paramref name="sources"/> only when one does; a null list gives null.
        /// </summary>
        internal static bool[]? MemvarStates(IReadOnlyList<IToken?>? sources, CSharpParseOptions options, IList<PragmaOption>? pragmaOptions)
        {
            if (sources == null || !HasMemvarPragma(pragmaOptions))
            {
                return null;
            }
            var result = new bool[sources.Count];
            for (int i = 0; i < result.Length; i++)
            {
                result[i] = options.HasOption2(CompilerOption.MemVars, (sources[i] as XSharpToken)!, pragmaOptions!); // not null: HasMemvarPragma
            }
            return result;
        }

        internal static bool HasMemvarPragma(IList<PragmaOption>? pragmaOptions)
        {
            if (pragmaOptions == null)
            {
                return false;
            }
            foreach (var p in pragmaOptions)
            {
                if (p.Option is CompilerOption.MemVars or CompilerOption.All)
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>
        /// The lexer tokens (all channels) of <see cref="LexFile(string, CSharpParseOptions, string, out ImmutableArray{string}, out bool)"/>
        /// after the marking. <paramref name="conditionalsOnly"/> selects <see cref="XSharpPreprocessor.ConditionalsOnly"/>, which
        /// LexFile uses; false runs the full preprocessor, which marks the same tokens (tests compare the two).
        /// </summary>
        internal static IList<IToken> LexFileTokens(string source, CSharpParseOptions options, string path, bool conditionalsOnly, out ImmutableArray<string> includeFiles, out bool preprocessorFailed)
            => LexFileTokens(source, options, path, conditionalsOnly, out includeFiles, out preprocessorFailed, out _);

        /// <param name="includeCacheHits">The includes the preprocessor took from its conditionals-only include cache; tests.</param>
        internal static IList<IToken> LexFileTokens(string source, CSharpParseOptions options, string path, bool conditionalsOnly, out ImmutableArray<string> includeFiles, out bool preprocessorFailed, out int includeCacheHits)
            => LexFileTokens(source, options, path, conditionalsOnly, out includeFiles, out preprocessorFailed, out includeCacheHits, out _);

        /// <param name="pragmaOptions">The <c>#pragma options</c> the preprocessor collected (empty when it did not run or failed).</param>
        internal static IList<IToken> LexFileTokens(string source, CSharpParseOptions options, string path, bool conditionalsOnly, out ImmutableArray<string> includeFiles, out bool preprocessorFailed, out int includeCacheHits,
            out IList<PragmaOption> pragmaOptions)
        {
            var fileName = PreprocessorFileName(path);
            var lexer = XsAntlrLexCounters.Create(XsAntlrLexSite.FileLex, source, fileName, options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            return MarkFile(stream.GetTokens(), stream, lexer.HasPreprocessorTokens, lexer, null, options, fileName, conditionalsOnly, out includeFiles, out preprocessorFailed,
                out includeCacheHits, out pragmaOptions, null);
        }

        /// <summary>
        /// <see cref="LexFileTokens(string, CSharpParseOptions, string, bool, out ImmutableArray{string}, out bool, out int, out IList{PragmaOption})"/>
        /// over the native lexer's tokens of <paramref name="input"/>: the same preprocessor run marks them, with the native lexer
        /// services (<see cref="XsNativeLexerServices"/>) in place of a lexer; no lexer lexes the text or its include files.
        /// Returns <paramref name="input"/>'s tokens.
        /// </summary>
        /// <param name="path">The file name; empty when there is none (<see cref="PreprocessorFileName"/>, as <paramref name="input"/> was produced with).</param>
        /// <param name="errors">When not null: receives the errors the preprocessor reported (the broken directive lines of
        /// <see cref="XsPpBrokenLines"/>); left as it is when the preprocessor did not run.</param>
        /// <param name="services">The services of the run, created with <paramref name="errors"/> (the caller reads their include errors);
        /// null: services of this run.</param>
        internal static IList<IToken> LexFileTokens(XsAntlrInput input, CSharpParseOptions options, string path, bool conditionalsOnly, out ImmutableArray<string> includeFiles,
            out bool preprocessorFailed, out int includeCacheHits, out IList<PragmaOption> pragmaOptions, List<ParseErrorData>? errors = null,
            XsNativeLexerServices? services = null)
        {
            errors ??= new List<ParseErrorData>();
            return MarkFile(input.Tokens, input.Stream, input.HasPreprocessorTokens, null, services ?? new XsNativeLexerServices(input, options, errors), options,
                PreprocessorFileName(path), conditionalsOnly, out includeFiles, out preprocessorFailed, out includeCacheHits, out pragmaOptions, errors);
        }

        /// <summary>
        /// The core of both <c>LexFileTokens</c>: runs the preprocessor over <paramref name="tokens"/> (<see cref="MarkInactiveTokens"/>) when
        /// today's path runs it (the file has preprocessor tokens, or the standard header is on). The preprocessor gets
        /// <paramref name="lexer"/> (today's path) or <paramref name="services"/> (the native path). Returns <paramref name="tokens"/>.
        /// </summary>
        private static IList<IToken> MarkFile(IList<IToken> tokens, BufferedTokenStream stream, bool hasPreprocessorTokens, XSharpLexer? lexer, IPPLexerServices? services,
            CSharpParseOptions options, string fileName, bool conditionalsOnly, out ImmutableArray<string> includeFiles, out bool preprocessorFailed, out int includeCacheHits,
            out IList<PragmaOption> pragmaOptions, List<ParseErrorData>? errors)
        {
            includeFiles = ImmutableArray<string>.Empty;
            preprocessorFailed = false;
            includeCacheHits = 0;
            pragmaOptions = Array.Empty<PragmaOption>();
            if (hasPreprocessorTokens || !options.NoStdDef)
            {
                includeFiles = MarkInactiveTokens(lexer, services, stream, tokens, options, fileName, conditionalsOnly, out preprocessorFailed, out includeCacheHits, out pragmaOptions, errors);
            }
            return tokens;
        }

        /// <summary>The name a path-less parse hands to the lexer and the preprocessor: a bare file name without a folder.</summary>
        internal const string NoFileName = "xs-no-file.prg";

        /// <summary>
        /// The file name for the lexer and the preprocessor. The preprocessor calls Path.GetDirectoryName on it (and on the token
        /// source names) to find #include files; on .NET Framework that throws for "", so a parse without a path uses
        /// <see cref="NoFileName"/>. Its folder is "", which resolves includes exactly like the null folder of "" on .NET Core:
        /// relative to the current directory.
        /// </summary>
        internal static string PreprocessorFileName(string? path)
            => string.IsNullOrEmpty(path) ? NoFileName : path!;

        /// <summary>
        /// Test hook: called with the file name just before the preprocessor runs; a test makes it throw to force the failure
        /// path. Thread-static, so parallel tests do not see each other's hook; the test resets it in a finally.
        /// </summary>
        [ThreadStatic]
        internal static Action<string>? TestFailureHook;

        /// <summary>
        /// Runs the preprocessor for its effect on the lexer tokens only. The preprocessor also changes token types and channels
        /// for UDC and TEXT handling (e.g. XSharpPPTokenExtensions.GetRange); every token gets its type and channel back, except
        /// that a token the preprocessor moved to the DEFOUT channel stays there. If the preprocessor throws, every token is
        /// restored and no file counts as included. <paramref name="pragmaOptions"/> are the <c>#pragma options</c> it collected (none
        /// when it failed). The preprocessor is constructed with <paramref name="services"/> when given (the native lexer services of
        /// <see cref="XsLexRoute.NativePreprocessor"/>), else with <paramref name="lexer"/> (the file's lexer, today's path); the tokens come
        /// from <paramref name="stream"/>.
        /// </summary>
        private static ImmutableArray<string> MarkInactiveTokens(XSharpLexer? lexer, IPPLexerServices? services, BufferedTokenStream stream, IList<IToken> tokens, CSharpParseOptions options, string path,
            bool conditionalsOnly, out bool failed, out int includeCacheHits, out IList<PragmaOption> pragmaOptions, List<ParseErrorData>? errors = null)
        {
            includeCacheHits = 0;
            var pragmas = new List<PragmaOption>();
            var saved = new (int Type, int Channel)[tokens.Count];
            for (int i = 0; i < saved.Length; i++)
            {
                saved[i] = (tokens[i].Type, tokens[i].Channel);
            }
            ImmutableArray<string> includeFiles;
            failed = false;
            try
            {
                TestFailureHook?.Invoke(path);
                var parseErrors = errors ?? new List<ParseErrorData>();
                var pp = services != null
                    ? new XSharpPreprocessor(services, stream, options, path, null, SourceHashAlgorithm.Sha1, parseErrors, markInactiveCode: true, conditionalsOnly: conditionalsOnly)
                    : new XSharpPreprocessor(lexer!, stream, options, path, null, SourceHashAlgorithm.Sha1, parseErrors, markInactiveCode: true, conditionalsOnly: conditionalsOnly);
                pp.PreProcess();
                includeCacheHits = pp.IncludeCacheHits;
                foreach (var pragma in pp.Pragmas)
                {
                    if (pragma is PragmaOption option)
                    {
                        pragmas.Add(option);
                    }
                }
                var names = new List<string>(pp.IncludedFiles.Keys);
                names.Sort(StringComparer.Ordinal);
                includeFiles = names.ToImmutableArray();
            }
            catch (Exception e)
            {
                // IDE mode never fails on the preprocessor (a path with invalid characters, an unreadable include, ...); the
                // exception is traced so that a failure is not invisible. (Debug.Fail would end a test host: .NET fails fast.)
                System.Diagnostics.Trace.TraceWarning("XsTokenAdapter: the preprocessor failed for '{0}', no code is marked inactive: {1}", path, e);
                failed = true;
                includeFiles = ImmutableArray<string>.Empty;
                pragmas.Clear();
            }
            pragmaOptions = pragmas;
            for (int i = 0; i < saved.Length; i++)
            {
                if (tokens[i] is IWritableToken t)
                {
                    t.Type = saved[i].Type;
                    if (failed || tokens[i].Channel != XSharpLexer.DEFOUTCHANNEL)
                    {
                        t.Channel = saved[i].Channel;
                    }
                }
            }
            return includeFiles;
        }

        public static ImmutableArray<XsGreenToken> Convert(IList<IToken> tokens)
        {
            return Convert(tokens, null);
        }

        /// <param name="tokens">All tokens of the token stream (all channels).</param>
        /// <param name="source">
        /// The text that was lexed, or null when it is not known. The XSharpLexer stops at a DOS end-of-file marker
        /// (Ctrl-Z, 0x1A) and ignores everything behind it. When the source is known, such an unlexed tail is
        /// kept as <see cref="XsSyntaxKind.SkippedTokensTrivia"/> on the end-of-file token so the tree stays lossless.
        /// </param>
        /// <param name="disabledEnds">
        /// <see cref="LexSlice"/>: true for the last token of each re-applied disabled span; a DisabledTextTrivia then runs
        /// exactly to it. Null: excluded lines are merged as the preprocessor marked them (<see cref="ReadDisabledText"/>).
        /// </param>
        /// <param name="sources">
        /// When not null: receives, for every green token of the result (same index), the lexer token it was made from, and null
        /// for the zero-width end-of-file token added for trailing trivia (<see cref="MemvarStates"/>).
        /// </param>
        /// <param name="directiveStarts">
        /// When not null: receives the start of each preprocessor line that becomes a <see cref="XsSyntaxKind.PreprocessorLineTrivia"/>
        /// (the start of its first token, which is on the preprocessor channel), in document order.
        /// </param>
        /// <param name="endOfLineAtEndOfInput">
        /// The end of statement at the end of an input without a final line break has no text; true gives it a line break. In a
        /// compiler's token stream an include file can end like that in the middle of the tokens, and the bridge finds a child of a node
        /// by its position (<c>XsOrigin.OrdinalAt</c>): two tokens must not start at the same one. The text of that tree is not
        /// the source text anyway (the preprocessor's tokens come from several files).
        /// </param>
        private static ImmutableArray<XsGreenToken> Convert(IList<IToken> tokens, string? source, bool[]? disabledEnds = null, List<IToken?>? sources = null,
            List<int>? directiveStarts = null, bool endOfLineAtEndOfInput = false)
        {
            // one green token per default-channel lexer token, plus an end-of-file token for trailing trivia: with that
            // capacity the builder never grows and usually hands its array over without a copy
            int n = tokens.Count;
            int capacity = 1;
            for (int j = 0; j < n; j++)
            {
                if (tokens[j].Channel == DefaultChannel && tokens[j].Type != TokenConstants.Eof)
                {
                    capacity++;
                }
            }
            var result = ImmutableArray.CreateBuilder<XsGreenToken>(capacity);
            var leading = new List<XsGreenTrivia>();
            var trailing = new List<XsGreenTrivia>();
            int covered = 0;
            int i = 0;
            while (i < n)
            {
                var t = tokens[i];
                if (t.Type == TokenConstants.Eof)
                {
                    i++;
                }
                else if (t.Channel != DefaultChannel)
                {
                    int lineFirst = i;
                    i = ReadLeadingTrivia(tokens, i, leading, disabledEnds);
                    if (directiveStarts != null && t.Channel == XSharpLexer.PREPROCESSORCHANNEL)
                    {
                        // ReadLeadingTrivia made the line one PreprocessorLineTrivia; its first token that is no blank and
                        // no comment, as XsUdcDirectives.Walk finds it. None: the rest of a line whose block comment ended on this line
                        // (its line break) is no directive of its own
                        int first = FirstDirectiveToken(tokens, lineFirst, i);
                        if (first >= 0)
                        {
                            directiveStarts.Add(tokens[first].StartIndex);
                        }
                    }
                }
                else
                {
                    i++;
                    trailing.Clear();
                    var text = TextOf(t);
                    if (endOfLineAtEndOfInput && text.Length == 0 && t.Type == XSharpLexer.EOS)
                    {
                        text = "\r\n";
                    }
                    if (!ContainsLineBreak(text))
                    {
                        i = ReadTrailingTrivia(tokens, i, trailing);
                    }
                    var token = new XsGreenToken((XsSyntaxKind)t.Type, text, MakeList(leading), MakeList(trailing));
                    covered += token.FullWidth;
                    result.Add(token);
                    sources?.Add(t);
                    leading.Clear();
                }
            }
            if (source != null)
            {
                foreach (var trivia in leading)
                {
                    covered += trivia.FullWidth;
                }
                if (covered < source.Length)
                {
                    leading.Add(new XsGreenTrivia(XsSyntaxKind.SkippedTokensTrivia, source.Substring(covered)));
                }
            }
            if (leading.Count > 0)
            {
                result.Add(new XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, MakeList(leading), null));
                sources?.Add(null);
            }
            return result.Count == result.Capacity ? result.MoveToImmutable() : result.ToImmutable();
        }

        /// <summary>
        /// The text of a token as it appears in the source. The XSharpLexer normalizes the text of some tokens
        /// (it removes the '_' from numeric literals and collapses doubled quotes in strings), so for a token whose
        /// text is shorter than the span it covers the text is read from the character stream again. That keeps the
        /// tree lossless.
        /// </summary>
        private static string TextOf(IToken t)
        {
            var text = t.Text ?? string.Empty;
            int start = t.StartIndex;
            int stop = t.StopIndex;
            if (stop >= start && start >= 0 && text.Length != stop - start + 1)
            {
                var input = t.InputStream;
                if (input != null && stop < input.Size)
                {
                    return input.GetText(Interval.Of(start, stop));
                }
            }
            return text;
        }

        private static bool ContainsLineBreak(string? text)
        {
            return text != null && text.IndexOfAny(s_lineBreaks) >= 0;
        }

        private static readonly char[] s_lineBreaks = { '\r', '\n' };

        /// <summary>A default-channel token that contains a line break (EOS) ends the line.</summary>
        private static bool EndsLine(IToken t) => ContainsLineBreak(TextOf(t));

        private static bool IsLineBreakOnly(string? text)
        {
            if (string.IsNullOrEmpty(text))
            {
                return false;
            }
            foreach (var ch in text)
            {
                if (ch != '\r' && ch != '\n')
                {
                    return false;
                }
            }
            return true;
        }

        private static bool IsLineContinuation(IToken t) => t.Type == XSharpLexer.LINE_CONT || t.Type == XSharpLexer.LINE_CONT_OLD;

        /// <summary>
        /// Reads the hidden tokens that follow a token on its line. Returns the index of the first token that
        /// is not part of the trailing trivia.
        /// </summary>
        private static int ReadTrailingTrivia(IList<IToken> tokens, int i, List<XsGreenTrivia> trivia)
        {
            int n = tokens.Count;
            bool continued = false;
            while (i < n)
            {
                var t = tokens[i];
                if (t.Channel != HiddenChannel || t.Type == TokenConstants.Eof)
                {
                    break;
                }
                var kind = HiddenKind(t);
                if (kind == XsSyntaxKind.EndOfLineTrivia)
                {
                    if (!continued)
                    {
                        break;      // the line break belongs to the next token
                    }
                    trivia.Add(new XsGreenTrivia(kind, TextOf(t)));
                    i++;
                    break;          // the line continued: the line break is part of this trivia, the next line starts fresh
                }
                if (kind == XsSyntaxKind.LineContinuationTrivia)
                {
                    continued = true;
                }
                trivia.Add(new XsGreenTrivia(kind, TextOf(t)));
                i++;
            }
            return i;
        }

        /// <summary>Reads one trivia element (a preprocessor line counts as one) and returns the next index.</summary>
        private static int ReadLeadingTrivia(IList<IToken> tokens, int i, List<XsGreenTrivia> trivia, bool[]? disabledEnds)
        {
            var t = tokens[i];
            switch (t.Channel)
            {
                case XSharpLexer.PREPROCESSORCHANNEL:
                    return ReadPreprocessorLine(tokens, i, trivia);
                case XSharpLexer.DEFOUTCHANNEL:
                    return disabledEnds != null ? ReadDisabledSpan(tokens, i, trivia, disabledEnds) : ReadDisabledText(tokens, i, trivia);
                case XSharpLexer.XMLDOCCHANNEL:
                    trivia.Add(new XsGreenTrivia(XsSyntaxKind.DocCommentTrivia, TextOf(t)));
                    return i + 1;
                default:
                    trivia.Add(new XsGreenTrivia(HiddenKind(t), TextOf(t)));
                    return i + 1;
            }
        }

        /// <summary>
        /// Excluded lines (tokens the preprocessor moved to the DEFOUT channel) become one <see cref="XsSyntaxKind.DisabledTextTrivia"/>
        /// that runs to the end of the last excluded line, line break included. The preprocessor leaves the EOS token that ends
        /// an excluded line on the default channel (it is not part of the preprocessor's line, in the VSParser build too); when
        /// no active token precedes the excluded tokens on the line, that EOS belongs to the excluded line, so it is disabled text
        /// and not a statement end the parser sees. Hidden tokens (whitespace, comments, empty lines) between two excluded lines
        /// are part of the same trivia.
        /// </summary>
        private static int ReadDisabledText(IList<IToken> tokens, int i, List<XsGreenTrivia> trivia)
        {
            int n = tokens.Count;
            var sb = new System.Text.StringBuilder();
            while (true)
            {
                // the rest of the excluded line; its EOS only when no active token precedes the excluded tokens on the line
                bool wholeLine = StartsLine(tokens, i);
                while (i < n && tokens[i].Type != TokenConstants.Eof)
                {
                    var t = tokens[i];
                    if (t.Channel == XSharpLexer.DEFOUTCHANNEL || (t.Channel == HiddenChannel && !ContainsLineBreak(TextOf(t))))
                    {
                        sb.Append(TextOf(t));
                        i++;
                    }
                    else if (wholeLine && t.Channel == DefaultChannel && t.Type == XSharpLexer.EOS)
                    {
                        sb.Append(TextOf(t));
                        i++;
                        if (EndsLine(t))
                        {
                            break;
                        }
                    }
                    else
                    {
                        break;
                    }
                }
                // does another excluded line follow after hidden tokens only?
                int k = i;
                while (k < n && tokens[k].Channel == HiddenChannel && tokens[k].Type != TokenConstants.Eof)
                {
                    k++;
                }
                if (k >= n || tokens[k].Channel != XSharpLexer.DEFOUTCHANNEL)
                {
                    break;
                }
                for (; i < k; i++)
                {
                    sb.Append(TextOf(tokens[i]));
                }
            }
            trivia.Add(new XsGreenTrivia(XsSyntaxKind.DisabledTextTrivia, sb.ToString()));
            return i;
        }

        /// <summary>
        /// A disabled span of <see cref="LexSlice"/>: its tokens (all on the DEFOUT channel) up to the one flagged in
        /// <paramref name="disabledEnds"/> become one <see cref="XsSyntaxKind.DisabledTextTrivia"/>.
        /// </summary>
        private static int ReadDisabledSpan(IList<IToken> tokens, int i, List<XsGreenTrivia> trivia, bool[] disabledEnds)
        {
            var sb = new System.Text.StringBuilder();
            while (true)
            {
                sb.Append(TextOf(tokens[i]));
                if (disabledEnds[i++])
                {
                    break;
                }
            }
            trivia.Add(new XsGreenTrivia(XsSyntaxKind.DisabledTextTrivia, sb.ToString()));
            return i;
        }

        /// <summary>True when only hidden or excluded tokens precede token <paramref name="i"/> on its line.</summary>
        private static bool StartsLine(IList<IToken> tokens, int i)
        {
            for (int j = i - 1; j >= 0; j--)
            {
                var t = tokens[j];
                if (ContainsLineBreak(TextOf(t)))
                {
                    return true;
                }
                if (t.Channel == DefaultChannel)
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>
        /// The index of the first token in [<paramref name="from"/>, <paramref name="to"/>) on the preprocessor or default channel whose
        /// text is no blank and that is no comment (the token XsUdcDirectives.Walk finds when it lexes the trivia again); -1 when none.
        /// </summary>
        private static int FirstDirectiveToken(IList<IToken> tokens, int from, int to)
        {
            for (int k = from; k < to; k++)
            {
                var t = tokens[k];
                if ((t.Channel == XSharpLexer.PREPROCESSORCHANNEL || t.Channel == DefaultChannel) && !XSharpLexer.IsComment(t.Type)
                    && !string.IsNullOrWhiteSpace(TextOf(t)))
                {
                    return k;
                }
            }
            return -1;
        }

        /// <summary>
        /// A preprocessor line starts with a preprocessor channel token (#define, #ifdef, ...) and ends with the
        /// token that contains the line break (an EOS token on the preprocessor channel). Line continuations (';' at
        /// the end of the line, used by #command and #translate) continue the line.
        /// </summary>
        private static int ReadPreprocessorLine(IList<IToken> tokens, int i, List<XsGreenTrivia> trivia)
        {
            int n = tokens.Count;
            var sb = new System.Text.StringBuilder();
            bool continued = false;
            while (i < n)
            {
                var t = tokens[i];
                if (t.Type == TokenConstants.Eof)
                {
                    break;
                }
                sb.Append(TextOf(t));
                i++;
                if (IsLineContinuation(t))
                {
                    continued = true;
                }
                else if (ContainsLineBreak(TextOf(t)))
                {
                    if (continued && t.Channel == HiddenChannel && IsLineBreakOnly(TextOf(t)))
                    {
                        continued = false;      // the line break that belongs to the line continuation
                    }
                    else
                    {
                        break;                  // end of the preprocessor line
                    }
                }
            }
            trivia.Add(new XsGreenTrivia(XsSyntaxKind.PreprocessorLineTrivia, sb.ToString()));
            return i;
        }

        /// <summary>Kind of the trivia for a hidden channel token.</summary>
        private static XsSyntaxKind HiddenKind(IToken t)
        {
            switch (t.Type)
            {
                case XSharpLexer.SL_COMMENT:
                    return XsSyntaxKind.SingleLineCommentTrivia;
                case XSharpLexer.ML_COMMENT:
                    return XsSyntaxKind.MultiLineCommentTrivia;
                case XSharpLexer.DOC_COMMENT:
                    return XsSyntaxKind.DocCommentTrivia;
                case XSharpLexer.LINE_CONT:
                case XSharpLexer.LINE_CONT_OLD:
                    return XsSyntaxKind.LineContinuationTrivia;
                case XSharpLexer.WS:
                case XSharpLexer.NL:
                    return IsLineBreakOnly(TextOf(t)) ? XsSyntaxKind.EndOfLineTrivia : XsSyntaxKind.WhitespaceTrivia;
                case XSharpLexer.SEMI:
                    // a ';' statement delimiter at the start of a statement ends nothing: '; a := 1', ';;'
                    return XsSyntaxKind.CommandTextTrivia;
                default:
                    return XsSyntaxKind.SkippedTokensTrivia;
            }
        }

        private static GreenNode? MakeList(List<XsGreenTrivia> trivia)
        {
            switch (trivia.Count)
            {
                case 0:
                    return null;
                case 1:
                    return trivia[0];
                case 2:
                    return InternalSyntaxList.List(trivia[0], trivia[1]);
                case 3:
                    return InternalSyntaxList.List(trivia[0], trivia[1], trivia[2]);
                default:
                    var array = new GreenNode?[trivia.Count];
                    for (int k = 0; k < array.Length; k++)
                    {
                        array[k] = trivia[k];
                    }
                    return InternalSyntaxList.List(array);
            }
        }
    }
}
