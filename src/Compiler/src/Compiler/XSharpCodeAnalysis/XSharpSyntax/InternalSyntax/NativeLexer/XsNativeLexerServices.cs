//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.IO;
using System.Runtime.CompilerServices;
using System.Threading;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The lexer services of a preprocessor run of the new path with the native lexer: what
    /// <see cref="XSharpPreprocessor"/> took from the <c>XSharpLexer</c> of its input, without one. Created per run from the run's
    /// <see cref="XsAntlrInput"/> (<see cref="XsAntlrTokens.Preprocessor"/>, <see cref="XsTokenAdapter"/> on route <c>native:pp</c>):
    /// <list type="bullet">
    /// <item><see cref="LexInclude"/> lexes an include file natively (<see cref="XsAntlrTokens.Produce(string, XsNativeTokens, string, CSharpParseOptions)"/>),
    /// token for token as <c>XSharpLexer</c> with its token factory lexes it, with <c>MustBeProcessed</c> from the native flags and the
    /// lexer's open-comment errors. Spec G4: a broken directive line of the include (one today's preprocessor throws on, or
    /// <c>#line n "file"</c>, <see cref="XsPpBrokenLines"/>) gets its directive token retyped as <c>#error</c>: the preprocessor cannot
    /// throw on it, it has no effect, and the preprocessor reports it where it is active (<see cref="IncludeErrors"/>).</item>
    /// <item><see cref="IncludeCachePartition"/> keeps these include tokens apart from the lexer's own (<see cref="PartitionOf"/>).</item>
    /// <item><see cref="ReclassifyTokens"/> uses the lexer's static keyword tables (<c>XSharpLexer.KeywordTables</c>), <see cref="HasPPIfdefs"/>
    /// the native flags of the input.</item>
    /// </list>
    /// No <c>XSharpLexer</c> is constructed.
    /// </summary>
    internal sealed class XsNativeLexerServices : IPPLexerServices
    {
        // the lexer and arrays of LexInclude, per thread: an include is lexed while the input's own tokens (produced from other arrays) are in use
        [ThreadStatic] private static XsNativeLexer? t_lexer;
        [ThreadStatic] private static XsNativeTokens? t_tokens;

        /// <summary>
        /// Test hook: called with the method's name at the start of <see cref="IncludeErrors"/> and <see cref="TraceHeader"/>;
        /// a test makes it throw to force a failure of the include diagnostics. Thread-static; the test resets it in a finally.
        /// </summary>
        [ThreadStatic]
        internal static Action<string>? DiagnosticsFaultForTests;

        private static int s_includeLexes;
        private static readonly ConditionalWeakTable<CSharpParseOptions, string> s_partitions = new ConditionalWeakTable<CSharpParseOptions, string>();

        /// <summary>The include files (partition and resolved name) whose current native tokens have broken directive lines.</summary>
        private static readonly ConcurrentDictionary<string, byte> s_brokenIncludes = new ConcurrentDictionary<string, byte>(StringComparer.OrdinalIgnoreCase);

        /// <summary>The standard headers whose broken lines were traced (partition and name), once each.</summary>
        private static readonly ConcurrentDictionary<string, byte> s_tracedHeaders = new ConcurrentDictionary<string, byte>(StringComparer.OrdinalIgnoreCase);

        private readonly XsAntlrInput _input;
        private readonly CSharpParseOptions _options;
        private readonly IList<ParseErrorData>? _errors;
        private XSharpKeywordTables? _tables;
        private List<Insertion>? _insertions;

        /// <summary>An include stream the preprocessor read in this run (<see cref="IncludeTokenSource"/>), in order.</summary>
        private sealed class Insertion
        {
            internal Insertion(XsNativeTokenSource? source, IList<IToken> tokens, string name, int lastRead, int errorsBefore)
            {
                Source = source;
                Tokens = tokens;
                Name = name;
                LastRead = lastRead;
                ErrorsBefore = errorsBefore;
            }

            /// <summary>The source of the include's tokens (<see cref="LexInclude"/>); null for an empty token list.</summary>
            internal readonly XsNativeTokenSource? Source;
            internal readonly IList<IToken> Tokens;
            internal readonly string Name;
            /// <summary>The highest token index of the run's input read so far (<see cref="XsTrackedTokenStream.LastRead"/>).</summary>
            internal readonly int LastRead;
            /// <summary>The errors of the run before the include.</summary>
            internal readonly int ErrorsBefore;
        }

        /// <param name="input">The run's input: its stream is the preprocessor's input stream.</param>
        /// <param name="errors">The run's error list (the preprocessor's); null when nobody reads the include errors.</param>
        internal XsNativeLexerServices(XsAntlrInput input, CSharpParseOptions options, IList<ParseErrorData>? errors)
        {
            _input = input;
            _options = options;
            _errors = errors;
            IncludeCachePartition = PartitionOf(options);
            input.Stream.ResetLastRead();
        }

        /// <summary>Tests: the include files lexed by <see cref="LexInclude"/> so far, process wide.</summary>
        internal static int IncludeLexes => Volatile.Read(ref s_includeLexes);

        private static long s_includeLexTicks;

        /// <summary>
        /// Diagnostics: the milliseconds <see cref="LexInclude"/> took so far, process wide. An include file is lexed once per
        /// include cache partition, by the first preprocessor run that reads it: the file's own lex on route <c>native:pp</c>, or a
        /// UDC rule-set build (for a file on the native routes, which reads its includes from the native arrays).
        /// </summary>
        internal static double IncludeLexMilliseconds => Volatile.Read(ref s_includeLexTicks) * 1000.0 / System.Diagnostics.Stopwatch.Frequency;

        /// <summary>
        /// The include cache partition of the native services for <paramref name="options"/>: <c>native</c> and every option the native
        /// lexer and the producer read (<see cref="XsNativeLexer.Lex(string, CSharpParseOptions, XsNativeTokens)"/>: the dialect, modern syntax, <c>SupportsMemvars</c>, macro script,
        /// the source kind; the keyword tables depend on the dialect and macro script). Options that lex alike share include tokens;
        /// the lexer's own path (null partition) never sees them.
        /// </summary>
        internal static string PartitionOf(CSharpParseOptions options)
            => s_partitions.GetValue(options, o => "native:" + o.Dialect + ":" + (o.ModernSyntax ? "modern" : "-") + ":" + (o.SupportsMemvars ? "memvars" : "-")
                + ":" + (o.MacroScript ? "macro" : "-") + ":" + o.Kind);

        public bool HasPPIfdefs => _input.HasPPIfdefs;

        public string IncludeCachePartition { get; }

        public ITokenSource IncludeTokenSource(IList<IToken> tokens, string sourceName)
        {
            (_insertions ??= new List<Insertion>()).Add(new Insertion(tokens.Count > 0 ? tokens[0].TokenSource as XsNativeTokenSource : null, tokens, sourceName,
                _input.Stream.LastRead, _errors?.Count ?? 0));
            return new ListTokenSource(tokens, sourceName) { TokenFactory = XSharpTokenFactory.Instance };
        }

        public IList<XSharpToken> ReclassifyTokens(IList<XSharpToken> tokens)
            => XSharpLexer.ReclassifyTokens(tokens, _tables ??= XSharpLexer.KeywordTables(_options));

        public PPIncludeLex LexInclude(string text, string resolvedFileName, CSharpParseOptions options)
        {
            long start = System.Diagnostics.Stopwatch.GetTimestamp();
            try
            {
                return LexIncludeCore(text, resolvedFileName, options);
            }
            finally
            {
                Interlocked.Add(ref s_includeLexTicks, System.Diagnostics.Stopwatch.GetTimestamp() - start);
            }
        }

        private static PPIncludeLex LexIncludeCore(string text, string resolvedFileName, CSharpParseOptions options)
        {
            Interlocked.Increment(ref s_includeLexes);
            var lexer = t_lexer ??= new XsNativeLexer();
            var native = t_tokens ??= new XsNativeTokens();
            lexer.Lex(text, options, native);
            var broken = XsPpBrokenLines.Find(text, native);
            var input = XsAntlrTokens.Produce(text, native, resolvedFileName, options);
            var key = PartitionOf(options) + "\u0001" + resolvedFileName;
            if (broken != null && broken.HasBrokenLines)
            {
                broken.Neutralize(input.Tokens);
                input.Source.Broken = broken;
                s_brokenIncludes[key] = 0;
            }
            else
            {
                s_brokenIncludes.TryRemove(key, out _);
            }
            // XSharpLexer.LexErrors: a block comment without its end
            List<ParseErrorData>? errors = null;
            foreach (var token in input.Tokens)
            {
                if (token.Type == XSharpLexer.ML_COMMENT && !token.Text.EndsWith("*/", StringComparison.Ordinal))
                {
                    (errors ??= new List<ParseErrorData>()).Add(new ParseErrorData(token, ErrorCode.ERR_OpenEndedComment));
                }
            }
            return new PPIncludeLex(input.Tokens, input.MustBeProcessed, (IList<ParseErrorData>?)errors ?? Array.Empty<ParseErrorData>());
        }

        /// <summary>
        /// Whether one of <paramref name="includeFiles"/> (the run's included files) has broken directive lines in its native tokens but
        /// did not reach the preprocessor's input in this run: the conditionals-only include cache gave its result (the cache key holds
        /// the define state, so the result is right), but the broken lines were not seen and cannot be reported. The caller then runs the
        /// file again without that cache (<see cref="XsTokenAdapter"/>).
        /// </summary>
        internal bool MissedBrokenIncludes(IReadOnlyList<string> includeFiles)
        {
            if (s_brokenIncludes.IsEmpty)
            {
                return false;
            }
            foreach (var file in includeFiles)
            {
                if (s_brokenIncludes.ContainsKey(IncludeCachePartition + "\u0001" + file) && !Inserted(file))
                {
                    return true;
                }
            }
            return false;
        }

        private bool Inserted(string file)
        {
            if (_insertions != null)
            {
                foreach (var insertion in _insertions)
                {
                    if (string.Equals(insertion.Name, file, StringComparison.OrdinalIgnoreCase))
                    {
                        return true;
                    }
                }
            }
            return false;
        }

        /// <summary>The broken directive lines of the include files of a run (<see cref="IncludeErrors"/>).</summary>
        internal sealed class Report
        {
            /// <summary>The document's <c>#include</c> lines (directive token index) whose include had an active broken line, with the line in
            /// the directly included file (its broken line, or its <c>#include</c> that leads to it; 0 when that is not known), in order.</summary>
            internal readonly List<(int Directive, int IncludeLine)> InIncludes = new List<(int, int)>();

            /// <summary>The dropped lines of the includes of the document: the active broken lines, and every malformed <c>#pragma</c>.</summary>
            internal int Dropped;

            /// <summary>The same for the standard header and its includes (no document line).</summary>
            internal int HeaderDropped;

            /// <summary>The standard header files with dropped lines.</summary>
            internal readonly List<string> HeaderFiles = new List<string>();
        }

        /// <summary>
        /// The broken lines of the include files the run read: every <c>#error</c> the preprocessor reported
        /// on a neutralized line (it is active) belongs to the include stream it was read from; its document line is the <c>#include</c> line
        /// the preprocessor was processing in <paramref name="document"/> (the run's input tokens) when it inserted the outermost include of
        /// that stream (<see cref="XsTrackedTokenStream.LastRead"/>: the end of that line). An include inserted with no document
        /// <c>#include</c> line before it on its line (the standard header, inserted before the input is read) belongs to the header.
        /// For a nested include the line in the directly included file is the line of its <c>#include</c> whose file name is that of the
        /// last include inserted below it (the preprocessor's include stack is not visible). Call after the run.
        /// </summary>
        internal Report IncludeErrors(IList<IToken> document)
        {
            DiagnosticsFaultForTests?.Invoke(nameof(IncludeErrors));
            var report = new Report();
            if (_insertions == null)
            {
                return report;
            }
            int n = _insertions.Count;
            var directive = new int[n];
            var group = new int[n];
            for (int i = 0; i < n; i++)
            {
                directive[i] = DocumentInclude(document, _insertions[i].LastRead);
                group[i] = i > 0 && directive[i] == directive[i - 1] ? group[i - 1] : i;
                if (_insertions[i].Source?.Broken is { } broken)
                {
                    // a malformed #pragma makes today's preprocessor throw active or not: dropped once per read of the include
                    int pragmas = broken.MalformedPragmas;
                    if (directive[i] < 0)
                    {
                        report.HeaderDropped += pragmas;
                        if (pragmas > 0)
                        {
                            report.HeaderFiles.Add(_insertions[i].Name);
                        }
                    }
                    else
                    {
                        report.Dropped += pragmas;
                    }
                }
            }
            if (_errors == null)
            {
                return report;
            }
            for (int k = 0; k < _errors.Count; k++)
            {
                var error = _errors[k];
                if (error.Code != ErrorCode.ERR_ErrorDirective || !(error.Node is XTerminalNodeImpl node) || !(node.Symbol is IToken token)
                    || !(token.TokenSource is XsNativeTokenSource source) || source.Broken == null || !source.Broken.IsBrokenLineAt(token.StartIndex, out var kind))
                {
                    continue;
                }
                int r = -1;
                for (int i = n - 1; i >= 0; i--)
                {
                    if (ReferenceEquals(_insertions[i].Source, source) && _insertions[i].ErrorsBefore <= k)
                    {
                        r = i;
                        break;
                    }
                }
                if (r < 0)
                {
                    continue;
                }
                bool pragma = kind == XsDirectiveErrorKind.PragmaWarningsMalformed;     // counted above
                if (directive[r] < 0)
                {
                    if (!pragma)
                    {
                        report.HeaderDropped++;
                        report.HeaderFiles.Add(_insertions[r].Name);
                    }
                    continue;
                }
                if (!pragma)
                {
                    report.Dropped++;
                }
                int d = group[r];
                report.InIncludes.Add((directive[r], d == r ? token.Line : NestedLine(d, r)));
            }
            return report;
        }

        /// <summary>
        /// Traces the dropped lines of the standard header of <paramref name="report"/> once per header file (there is no
        /// document line for them; the header applies).
        /// </summary>
        internal void TraceHeader(Report report, string fileName)
        {
            DiagnosticsFaultForTests?.Invoke(nameof(TraceHeader));
            foreach (var header in report.HeaderFiles)
            {
                if (s_tracedHeaders.TryAdd(IncludeCachePartition + "\u0001" + header, 0))
                {
                    System.Diagnostics.Trace.TraceWarning("XsNativeLexerServices: the standard header '{0}' for '{1}' has {2} invalid directive line(s), ignored",
                        header, fileName, report.HeaderDropped);
                }
            }
        }

        /// <summary>
        /// The <c>#include</c> line of <paramref name="document"/> whose line ends at <paramref name="lastRead"/>: the last
        /// <c>#include</c> directive token at or before it on the same line; -1 when there is none (nothing read yet, or not an
        /// <c>#include</c> line, e.g. an include a UDC result produced).
        /// </summary>
        private static int DocumentInclude(IList<IToken> document, int lastRead)
        {
            int last = Math.Min(lastRead, document.Count - 1);
            for (int j = last; j >= 0; j--)
            {
                var token = document[j];
                if (token.Type == XSharpLexer.PP_INCLUDE)
                {
                    return j;
                }
                if (j < last && (token.Type == XSharpLexer.EOS || token.Type == XSharpLexer.NL) && token.Text != null
                    && (token.Text.IndexOf('\n') >= 0 || token.Text.IndexOf('\r') >= 0))
                {
                    return -1;
                }
            }
            return -1;
        }

        /// <summary>
        /// The line of the <c>#include</c> in the directly included file of insertion <paramref name="direct"/> that leads to the nested
        /// include of insertion <paramref name="nested"/>: the first <c>#include</c> line whose file name is that of the last insertion
        /// after <paramref name="direct"/> (up to <paramref name="nested"/>) that the direct include names; 0 when none matches.
        /// </summary>
        private int NestedLine(int direct, int nested)
        {
            var includes = IncludeLines(_insertions![direct].Tokens);
            for (int x = nested; x > direct; x--)
            {
                var name = FileNameOf(_insertions[x].Name);
                foreach (var (line, include) in includes)
                {
                    if (string.Equals(FileNameOf(include), name, StringComparison.OrdinalIgnoreCase))
                    {
                        return line;
                    }
                }
            }
            return 0;
        }

        private static string FileNameOf(string path)
        {
            try
            {
                return Path.GetFileName(path);
            }
            catch (ArgumentException)
            {
                return path;
            }
        }

        /// <summary>The <c>#include "name"</c> lines of an include's tokens: the 1-based line and the name without quotes.</summary>
        private static List<(int Line, string Name)> IncludeLines(IList<IToken> tokens)
        {
            var result = new List<(int, string)>();
            for (int i = 0; i < tokens.Count; i++)
            {
                if (tokens[i].Type != XSharpLexer.PP_INCLUDE)
                {
                    continue;
                }
                for (int j = i + 1; j < tokens.Count; j++)
                {
                    var next = tokens[j];
                    if (next.Channel == TokenConstants.HiddenChannel)
                    {
                        continue;
                    }
                    if (next.Type == XSharpLexer.STRING_CONST && next.Text != null && next.Text.Length >= 2)
                    {
                        result.Add((tokens[i].Line, next.Text.Substring(1, next.Text.Length - 2)));
                    }
                    break;
                }
            }
            return result;
        }
    }
}
