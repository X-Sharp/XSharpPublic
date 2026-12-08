//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Linq;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Shared
{
    /// <summary>
    /// Compares two green token arrays field by field: the parity check between today's token adapter and the native
    /// lexing path, and the parity gate over whole files (<see cref="CheckFile"/>). Compiled into XSharp.Syntax.Tests and
    /// XSharp.Syntax.Bench (linked file).
    /// </summary>
    internal static class LexParity
    {
        /// <summary>The dialect name for "each file in its own dialect and with its own options".</summary>
        internal const string Own = "own";

        /// <summary>The dialects the gate runs in: <see cref="Own"/>, then every dialect for all files.</summary>
        internal static readonly IReadOnlyList<string> Dialects = new[] { Own, "Core", "VO", "Vulcan", "Harbour", "XPP", "FoxPro" };

        /// <summary>The distance in lines between two slice starts of the bench and of the corpus tests.</summary>
        internal const int DefaultSliceEveryLines = 50;

        /// <summary>The length of a slice in lines (shorter at the end of the file).</summary>
        internal const int SliceLines = 200;

        /// <summary>
        /// The parse options of <paramref name="dialect"/> (an <see cref="XSharpDialect"/> name, ignoring case) with the project's option
        /// values (<paramref name="values"/>, as XParseOptions.FromVsValues takes them; their <c>dialect:</c> values are dropped).
        /// <paramref name="noStdDef"/> adds the values of a project that compiles without the standard header (<c>nostddefs+</c>,
        /// <c>d:DEBUG;TRACE</c>). Without values exactly the options of <c>XsIdeAdapter.ParseOptionsFor(dialect)</c>, with values
        /// those of <c>XsIdeAdapter.ParseOptionsFor(dialect, values)</c>; unlike those, every dialect (Vulcan too).
        /// </summary>
        internal static XSharpParseOptions OptionsFor(string dialect, IReadOnlyList<string>? values, bool noStdDef)
        {
            var d = (XSharpDialect)Enum.Parse(typeof(XSharpDialect), dialect, ignoreCase: true);
            var all = (values ?? Array.Empty<string>()).Where(v => v != null && !v.StartsWith("dialect:", StringComparison.OrdinalIgnoreCase)).ToList();
            if (noStdDef)
            {
                all.Add("nostddefs+");
                all.Add("d:DEBUG;TRACE");
            }
            if (all.Count == 0)
            {
                return XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = d });
            }
            all.Insert(0, "dialect:" + d);
            return XsIdeDocument.MapOptions(new IdeParseOptions { Dialect = d.ToString(), VsValues = all });
        }

        /// <summary>The outcome of <see cref="CheckFile"/> for one file.</summary>
        internal sealed class FileResult
        {
            /// <summary>The route of the native whole-file lex.</summary>
            internal XsLexRoute? Route;

            /// <summary>The reason of the native whole-file lex (<see cref="XsFileLex.Reason"/>).</summary>
            internal XsLexRoute? Reason;

            /// <summary><c>XsTokenAdapter.Lex</c> against <see cref="XsLex.Plain"/>: the lexers without the preprocessor.</summary>
            internal Difference? Core;

            /// <summary><see cref="CompareFile"/>: the whole-file lex with its outputs.</summary>
            internal Difference? File;

            /// <summary>The slices compared token by token (not counting <see cref="SlicesBothDefault"/>).</summary>
            internal int Slices;

            /// <summary>
            /// The slices for which both lexers returned a default array (a span not on a token boundary): nothing was compared. The
            /// spans come from today's own whole-file lex, so the gate expects none.
            /// </summary>
            internal int SlicesBothDefault;

            /// <summary>
            /// The native lexes that failed: 1 for a whole-file lex that threw (route <see cref="XsLexRoute.AntlrInternalFailure"/>,
            /// no fallback, nothing compared), plus each native slice lex that fell back (<see cref="XsLex.SliceFailuresOnThread"/>,
            /// which compares today's lexer with itself). The gate fails on them.
            /// </summary>
            internal int NativeFailures;

            /// <summary>The compared slices with at least one disabled span.</summary>
            internal int SlicesWithSpans;

            /// <summary>The slices left out because a disabled span crosses their bounds.</summary>
            internal int SlicesSkipped;

            /// <summary>The slices that differ.</summary>
            internal int SliceDifferences;

            /// <summary>The difference of the first slice that differs.</summary>
            internal Difference? FirstSlice;

            /// <summary>
            /// <see cref="CheckFiles"/>: the type name of the exception the check threw, null when it did not. A crashed file has no
            /// route (<see cref="Route"/> null) and no other result.
            /// </summary>
            internal string? Crash;

            /// <summary>
            /// Why the whole-file lex differs from today's on purpose (<see cref="File"/> is then null): see
            /// <see cref="BrokenDirectiveCause"/>.
            /// </summary>
            internal BrokenDirectiveCause BrokenDirective;
        }

        /// <summary>The expected difference of a file whose native lex dropped broken directive lines.</summary>
        internal enum BrokenDirectiveCause
        {
            /// <summary>No expected difference: the file lexes the same both ways, or its difference is reported.</summary>
            None,

            /// <summary>
            /// <c>brokendirective</c>: the file's own lines were dropped, and the native lex equals today's lex of the text with exactly those
            /// lines blanked (same length), the dropped lines themselves left out of the comparison (<see cref="CompareBlanked"/>).
            /// </summary>
            Verified,

            /// <summary>
            /// <c>brokendirective-include</c>: a line in an include of the file was dropped (no document text to blank) and today's lex
            /// failed as a whole, so there is nothing to compare; not verified line by line.
            /// </summary>
            InInclude,
        }

        /// <summary>
        /// The parity gate of one file:<see cref="FileResult.Core"/> compares <c>XsTokenAdapter.Lex</c> with
        /// <see cref="XsLex.Plain"/> (every file, whatever its route); <see cref="FileResult.File"/> is <see cref="CompareFile"/>. The
        /// slices are the windows from every <paramref name="sliceEveryLines"/>-th line start to the line start <see cref="SliceLines"/>
        /// lines later (or the end of the text), with the <see cref="XsSyntaxKind.DisabledTextTrivia"/> spans of today's whole-file lex
        /// that lie wholly inside; a window that such a span crosses is skipped. Each slice compares <see cref="XsLex.Slice"/> on
        /// <see cref="XsLexerKind.Antlr"/> with <see cref="XsLexerKind.Native"/>: the same tokens, or both default arrays (counted in
        /// <see cref="FileResult.SlicesBothDefault"/>, not as compared). A native lex that falls back to today's lexer is counted in
        /// <see cref="FileResult.NativeFailures"/>. Runs on the calling thread (the slice fallbacks are counted per thread).
        /// </summary>
        internal static FileResult CheckFile(string text, XSharpParseOptions options, string path, int sliceEveryLines)
        {
            if (sliceEveryLines < 1)
            {
                throw new ArgumentOutOfRangeException(nameof(sliceEveryLines));
            }
            int sliceFailures0 = XsLex.SliceFailuresOnThread;
            var result = new FileResult
            {
                Core = CompareTokens(XsTokenAdapter.Lex(text, options), XsLex.Plain(text, options)),
                File = CompareFile(text, options, path, out var route, out var reason, out var antlr, out var brokenDirective),
                BrokenDirective = brokenDirective,
            };
            result.Route = route;
            result.Reason = reason;
            if (route == XsLexRoute.AntlrInternalFailure)
                result.NativeFailures++;
            var spans = DisabledSpans(antlr);
            var starts = LineStarts(text);
            var inside = new List<TextSpan>();
            for (int k = 0; k < starts.Count; k += sliceEveryLines)
            {
                int start = starts[k];
                int end = k + SliceLines < starts.Count ? starts[k + SliceLines] : text.Length;
                inside.Clear();
                bool crossed = false;
                foreach (var span in spans)
                {
                    if (span.End <= start || span.Start >= end)
                        continue;
                    if (span.Start < start || span.End > end)
                    {
                        crossed = true;
                        break;
                    }
                    inside.Add(new TextSpan(span.Start - start, span.Length));
                }
                if (crossed)
                {
                    result.SlicesSkipped++;
                    continue;
                }
                var difference = CompareSlice(text.Substring(start, end - start), options, inside, out bool bothDefault);
                if (bothDefault)
                {
                    result.SlicesBothDefault++;
                    continue;
                }
                result.Slices++;
                if (inside.Count > 0)
                    result.SlicesWithSpans++;
                if (difference != null)
                {
                    result.SliceDifferences++;
                    result.FirstSlice ??= difference;
                }
            }
            result.NativeFailures += XsLex.SliceFailuresOnThread - sliceFailures0;
            return result;
        }

        /// <summary>
        /// <see cref="CheckFile"/> for every file (read from its path), in parallel; the results in the order of <paramref name="files"/>.
        /// A file whose check throws gets a result with only <see cref="FileResult.Crash"/> set.
        /// </summary>
        internal static FileResult[] CheckFiles(IReadOnlyList<(string Path, XSharpParseOptions Options)> files, int sliceEveryLines)
        {
            var results = new FileResult[files.Count];
            Parallel.For(0, files.Count, i =>
            {
                try
                {
                    results[i] = CheckFile(System.IO.File.ReadAllText(files[i].Path), files[i].Options, files[i].Path, sliceEveryLines);
                }
                catch (Exception e)
                {
                    results[i] = new FileResult { Route = null, Crash = e.GetType().Name };
                }
            });
            return results;
        }

        /// <summary>The slice lex of both lexers: null when both give the same tokens or both a default array (<paramref name="bothDefault"/>).</summary>
        private static Difference? CompareSlice(string slice, XSharpParseOptions options, IReadOnlyList<TextSpan> spans, out bool bothDefault)
        {
            var antlr = XsLex.Slice(slice, options, spans, XsLexerKind.Antlr);
            var native = XsLex.Slice(slice, options, spans, XsLexerKind.Native);
            bothDefault = antlr.IsDefault && native.IsDefault;
            if (antlr.IsDefault || native.IsDefault)
            {
                return bothDefault ? null : new Difference(0, "default", antlr.IsDefault.ToString(), native.IsDefault.ToString());
            }
            return CompareTokens(antlr, native);
        }

        /// <summary>The start of every line of <paramref name="text"/> (after each LF that is not the last character).</summary>
        private static List<int> LineStarts(string text)
        {
            var starts = new List<int> { 0 };
            for (int i = 0; i < text.Length; i++)
            {
                if (text[i] == '\n' && i + 1 < text.Length)
                    starts.Add(i + 1);
            }
            return starts;
        }

        /// <summary>The full spans of the <see cref="XsSyntaxKind.DisabledTextTrivia"/> of a token array, in source order.</summary>
        private static List<TextSpan> DisabledSpans(ImmutableArray<XsGreenToken> tokens)
        {
            var spans = new List<TextSpan>();
            int position = 0;
            foreach (var token in tokens)
            {
                position = AddDisabled(token.LeadingTrivia, position, spans);
                position += token.Text.Length;
                position = AddDisabled(token.TrailingTrivia, position, spans);
            }
            return spans;
        }

        private static int AddDisabled(LanguageService.CodeAnalysis.GreenNode? trivia, int position, List<TextSpan> spans)
        {
            if (trivia == null)
                return position;
            int count = trivia.IsList ? trivia.SlotCount : 1;
            for (int k = 0; k < count; k++)
            {
                var element = trivia.IsList ? trivia.GetSlot(k)! : trivia;
                if (element.RawKind == (int)XsSyntaxKind.DisabledTextTrivia)
                    spans.Add(new TextSpan(position, element.FullWidth));
                position += element.FullWidth;
            }
            return position;
        }
        /// <summary>The first difference of two token arrays.</summary>
        internal sealed class Difference
        {
            internal Difference(int tokenIndex, string field, string expected, string actual)
            {
                TokenIndex = tokenIndex;
                Field = field;
                Expected = expected;
                Actual = actual;
            }

            /// <summary>The index of the token that differs (for <c>"count"</c>: the first index where the arrays differ).</summary>
            internal int TokenIndex { get; }

            /// <summary>What differs: <c>"count"</c>, <c>"kind"</c>, <c>"text"</c>, <c>"isMissing"</c>, <c>"isUnexpected"</c>,
            /// <c>"leading.count"</c>, <c>"leading[2].kind"</c>, <c>"trailing[0].text"</c>, ..., <c>"fullWidth"</c>.</summary>
            internal string Field { get; }

            internal string Expected { get; }

            internal string Actual { get; }

            public override string ToString() => "token " + TokenIndex + " " + Field + ": expected " + Expected + ", actual " + Actual;
        }

        /// <summary>
        /// Null when both arrays hold the same tokens: the same count and, per token, the same kind, text, missing and unexpected
        /// flags, the same leading and trailing trivia (count, and per element kind and text) and the same full width. Otherwise the
        /// first difference; a count difference is reported first, at the first token where the arrays differ.
        /// </summary>
        internal static Difference? CompareTokens(ImmutableArray<XsGreenToken> expected, ImmutableArray<XsGreenToken> actual)
        {
            int common = expected.Length < actual.Length ? expected.Length : actual.Length;
            if (expected.Length != actual.Length)
            {
                int first = 0;
                while (first < common && CompareToken(first, expected[first], actual[first]) == null)
                    first++;
                return new Difference(first, "count", expected.Length.ToString(), actual.Length.ToString());
            }
            for (int i = 0; i < common; i++)
            {
                var difference = CompareToken(i, expected[i], actual[i]);
                if (difference != null)
                    return difference;
            }
            return null;
        }

        /// <summary>
        /// Lexes <paramref name="text"/> with <see cref="XsLex.File"/> on <see cref="XsLexerKind.Antlr"/> (expected) and on
        /// <see cref="XsLexerKind.Native"/> (actual), both collecting directives, and returns the first difference: the disabled
        /// spans (<see cref="CompareDisabled"/>, <c>"disabled"</c>), the tokens (<see cref="CompareTokens"/>), then <c>"includes"</c> (the include files as a sequence), <c>"failed"</c> (preprocessor
        /// failed), <c>"memvars"</c> (the memvar table) and <c>"directives"</c> (the directive starts). Null when all are equal.
        /// For the outputs other than the tokens, <see cref="Difference.TokenIndex"/> is the first index where the sequences differ.
        /// </summary>
        /// <param name="route">The route of the native lex.</param>
        internal static Difference? CompareFile(string text, XSharpParseOptions options, string path, out XsLexRoute route)
            => CompareFile(text, options, path, out route, out _, out _, out _);

        /// <summary>
        /// <see cref="CompareFile(string, XSharpParseOptions, string, out XsLexRoute)"/> with the reason of the native lex
        /// (<see cref="XsFileLex.Reason"/>: for <see cref="XsLexRoute.NativePreprocessor"/> the former today's-path route).
        /// </summary>
        internal static Difference? CompareFile(string text, XSharpParseOptions options, string path, out XsLexRoute route, out XsLexRoute reason)
            => CompareFile(text, options, path, out route, out reason, out _, out _);

        /// <summary>
        /// <see cref="CompareFile(string, XSharpParseOptions, string, out XsLexRoute, out XsLexRoute)"/>, also returning the expected cause
        /// of a difference (<see cref="FileResult.BrokenDirective"/>): when it is not <see cref="BrokenDirectiveCause.None"/>
        /// the result is null; any other difference is returned.
        /// </summary>
        internal static Difference? CompareFile(string text, XSharpParseOptions options, string path, out XsLexRoute route, out XsLexRoute reason,
            out BrokenDirectiveCause brokenDirective)
            => CompareFile(text, options, path, out route, out reason, out _, out brokenDirective);

        /// <summary>
        /// <see cref="CompareFile(string, XSharpParseOptions, string, out XsLexRoute, out XsLexRoute, out BrokenDirectiveCause)"/>, also
        /// returning today's tokens. A native lex that throws (no fallback to today's lexer) gives <see cref="XsLexRoute.AntlrInternalFailure"/>
        /// as route and reason and no difference: <see cref="CheckFile"/> counts it in <see cref="FileResult.NativeFailures"/>.
        /// A difference of a file whose native lex dropped broken directive lines is expected only where it
        /// comes from those lines. Lines of the document: the native lex must equal today's lex of the text with exactly those lines
        /// blanked (<see cref="CompareBlanked"/>), else that difference is returned. Lines in an include (no document text): only when today's
        /// lex failed as a whole (<see cref="BrokenDirectiveCause.InInclude"/>). Lines in the standard header excuse nothing.
        /// </summary>
        private static Difference? CompareFile(string text, XSharpParseOptions options, string path, out XsLexRoute route, out XsLexRoute reason,
            out ImmutableArray<XsGreenToken> expected, out BrokenDirectiveCause brokenDirective)
        {
            expected = XsLex.File(text, options, path, XsLexerKind.Antlr, collectDirectives: true, out var antlr);
            ImmutableArray<XsGreenToken> actual;
            XsFileLex native;
            brokenDirective = BrokenDirectiveCause.None;
            try
            {
                actual = XsLex.File(text, options, path, XsLexerKind.Native, collectDirectives: true, out native);
            }
            catch (Exception)
            {
                route = XsLexRoute.AntlrInternalFailure;
                reason = XsLexRoute.AntlrInternalFailure;
                return null;
            }
            route = native.Route;
            reason = native.Reason;
            var difference = CompareOutputs(expected, antlr, actual, native, Array.Empty<TextSpan>());
            if (difference == null || native.DroppedDirectives == 0 || native.HeaderDroppedDirectives > 0)
            {
                return difference;
            }
            var lines = native.DroppedLines.IsDefault ? ImmutableArray<TextSpan>.Empty : native.DroppedLines;
            if (native.DroppedDirectives > lines.Length)
            {
                // a line of an include was dropped: nothing in the document to blank
                if (antlr.PreprocessorFailed && !native.PreprocessorFailed)
                {
                    brokenDirective = BrokenDirectiveCause.InInclude;
                    return null;
                }
                return difference;
            }
            var blanked = CompareBlanked(text, text, options, path, actual, native);
            if (blanked == null)
            {
                brokenDirective = BrokenDirectiveCause.Verified;
            }
            return blanked;
        }

        /// <summary>
        /// Today's lex of <paramref name="expectedText"/> with the dropped document lines of <paramref name="native"/>
        /// blanked (<see cref="Blank"/>) against the native lex (<paramref name="actual"/>, <paramref name="native"/>) of <paramref name="text"/>,
        /// leaving out of the comparison what lies wholly inside each blanked line (the line, its line break). <paramref name="expectedText"/>
        /// is <paramref name="text"/> in the gate; a test passes another text to prove that a difference outside the lines is reported.
        /// </summary>
        internal static Difference? CompareBlanked(string text, string expectedText, XSharpParseOptions options, string path,
            ImmutableArray<XsGreenToken> actual, XsFileLex native)
        {
            var lines = native.DroppedLines.IsDefault ? ImmutableArray<TextSpan>.Empty : native.DroppedLines;
            var expected = XsLex.File(Blank(expectedText, lines), options, path, XsLexerKind.Antlr, collectDirectives: true, out var antlr);
            var masks = new List<TextSpan>(lines.Length);
            foreach (var line in lines)
            {
                masks.Add(WholeLine(text, line));
            }
            return CompareOutputs(expected, antlr, actual, native, masks);
        }

        /// <summary>
        /// <paramref name="text"/> with each span of <paramref name="lines"/> (a dropped directive) replaced by a text of the same length today's
        /// preprocessor ignores: a <c>#pragma</c> line by <c>#region</c> (it stays a directive line, which a false block never marks, as the
        /// dropped line; only an active <c>#line</c> or <c>#include</c> is dropped) and every other line by a <c>//</c> comment.
        /// </summary>
        internal static string Blank(string text, IReadOnlyList<TextSpan> lines)
        {
            var chars = text.ToCharArray();
            foreach (var line in lines)
            {
                var fill = string.CompareOrdinal(text, line.Start, "#pragma", 0, 7) == 0 ? "#region" : "//";
                for (int i = 0; i < line.Length; i++)
                {
                    chars[line.Start + i] = i < fill.Length ? fill[i] : ' ';
                }
            }
            return new string(chars);
        }

        /// <summary>The line that holds <paramref name="span"/>, from its start to the end of its line break.</summary>
        private static TextSpan WholeLine(string text, TextSpan span)
        {
            int start = span.Start;
            while (start > 0 && text[start - 1] != '\n' && text[start - 1] != '\r')
                start--;
            int end = span.End;
            while (end < text.Length && text[end] != '\n' && text[end] != '\r')
                end++;
            if (end < text.Length && text[end] == '\r')
                end++;
            if (end < text.Length && text[end] == '\n')
                end++;
            return TextSpan.FromBounds(start, end);
        }

        /// <summary>
        /// The first difference of the whole-file outputs: without <paramref name="masks"/> the disabled spans, the tokens, the includes, the
        /// failure flag, the memvar table and the directive starts; with masks the token stream as positioned elements (tokens and trivia)
        /// without those wholly inside a mask (<c>"masked"</c>), and the directive starts outside the masks.
        /// </summary>
        private static Difference? CompareOutputs(ImmutableArray<XsGreenToken> expected, XsFileLex antlr, ImmutableArray<XsGreenToken> actual, XsFileLex native,
            IReadOnlyList<TextSpan> masks)
        {
            var tokens = masks.Count == 0
                ? CompareDisabled(expected, actual) ?? CompareTokens(expected, actual)
                : CompareSequence("masked", Elements(expected, masks), Elements(actual, masks));
            return tokens
                ?? CompareSequence("includes", AsList(antlr.IncludeFiles), AsList(native.IncludeFiles))
                ?? (antlr.PreprocessorFailed != native.PreprocessorFailed
                    ? new Difference(0, "failed", antlr.PreprocessorFailed.ToString(), native.PreprocessorFailed.ToString())
                    : null)
                ?? CompareSequence("memvars", antlr.MemvarsAt, native.MemvarsAt)
                ?? CompareSequence("directives", Outside(antlr.DirectiveStarts, masks), Outside(native.DirectiveStarts, masks));
        }

        private static IReadOnlyList<int>? Outside(IReadOnlyList<int>? starts, IReadOnlyList<TextSpan> masks)
            => starts == null || masks.Count == 0 ? starts : starts.Where(s => !masks.Any(m => m.Contains(s))).ToList();

        /// <summary>
        /// The tokens and trivia of a token array as "start|kind|text|flags" in source order, without the elements wholly inside one of
        /// <paramref name="masks"/> (an empty element at a mask's end is kept).
        /// </summary>
        private static List<string> Elements(ImmutableArray<XsGreenToken> tokens, IReadOnlyList<TextSpan> masks)
        {
            var result = new List<string>();
            int position = 0;
            void Add(int start, int width, string what)
            {
                foreach (var mask in masks)
                {
                    if (start >= mask.Start && start + width <= mask.End && (width > 0 || start < mask.End))
                        return;
                }
                result.Add(start + "|" + what);
            }
            void AddTrivia(LanguageService.CodeAnalysis.GreenNode? trivia)
            {
                if (trivia == null)
                    return;
                int count = trivia.IsList ? trivia.SlotCount : 1;
                for (int k = 0; k < count; k++)
                {
                    var element = trivia.IsList ? trivia.GetSlot(k)! : trivia;
                    Add(position, element.FullWidth, ((XsSyntaxKind)element.RawKind) + "|" + element.ToFullString());
                    position += element.FullWidth;
                }
            }
            foreach (var token in tokens)
            {
                AddTrivia(token.LeadingTrivia);
                Add(position, token.Text.Length, token.Kind + "|" + token.Text + "|" + token.IsMissing + "|" + token.IsUnexpected);
                position += token.Text.Length;
                AddTrivia(token.TrailingTrivia);
            }
            return result;
        }

        /// <summary>
        /// Null when both token arrays have the same <see cref="XsSyntaxKind.DisabledTextTrivia"/> spans (start and length, in source
        /// order); otherwise the first index where the span lists differ (<see cref="Difference.Field"/> <c>"disabled"</c>).
        /// </summary>
        internal static Difference? CompareDisabled(ImmutableArray<XsGreenToken> expected, ImmutableArray<XsGreenToken> actual)
            => CompareSequence("disabled", DisabledSpans(expected), DisabledSpans(actual));

        private static IReadOnlyList<string>? AsList(ImmutableArray<string> files) => files.IsDefault ? null : files;

        /// <summary>Null when both are null or hold the same elements; otherwise the first index where they differ.</summary>
        private static Difference? CompareSequence<T>(string field, IReadOnlyList<T>? expected, IReadOnlyList<T>? actual)
        {
            if (expected == null || actual == null)
            {
                return expected == null && actual == null
                    ? null
                    : new Difference(0, field, expected == null ? "null" : "count " + expected.Count, actual == null ? "null" : "count " + actual.Count);
            }
            int common = expected.Count < actual.Count ? expected.Count : actual.Count;
            for (int i = 0; i < common; i++)
            {
                if (!EqualityComparer<T>.Default.Equals(expected[i], actual[i]))
                    return new Difference(i, field, "" + expected[i], "" + actual[i]);
            }
            if (expected.Count != actual.Count)
            {
                return new Difference(common, field, "count " + expected.Count, "count " + actual.Count);
            }
            return null;
        }

        private static Difference? CompareToken(int index, XsGreenToken expected, XsGreenToken actual)
        {
            if (expected.Kind != actual.Kind)
                return new Difference(index, "kind", expected.Kind.ToString(), actual.Kind.ToString());
            if (expected.Text != actual.Text)
                return new Difference(index, "text", Show(expected.Text), Show(actual.Text));
            if (expected.IsMissing != actual.IsMissing)
                return new Difference(index, "isMissing", expected.IsMissing.ToString(), actual.IsMissing.ToString());
            if (expected.IsUnexpected != actual.IsUnexpected)
                return new Difference(index, "isUnexpected", expected.IsUnexpected.ToString(), actual.IsUnexpected.ToString());
            var difference = CompareTrivia(index, "leading", expected, actual, leading: true)
                ?? CompareTrivia(index, "trailing", expected, actual, leading: false);
            if (difference != null)
                return difference;
            if (expected.FullWidth != actual.FullWidth)
                return new Difference(index, "fullWidth", expected.FullWidth.ToString(), actual.FullWidth.ToString());
            return null;
        }

        private static Difference? CompareTrivia(int index, string name, XsGreenToken expected, XsGreenToken actual, bool leading)
        {
            int expectedCount = TriviaCount(expected, leading);
            int actualCount = TriviaCount(actual, leading);
            if (expectedCount != actualCount)
                return new Difference(index, name + ".count", expectedCount.ToString(), actualCount.ToString());
            for (int k = 0; k < expectedCount; k++)
            {
                var (expectedKind, expectedText) = TriviaAt(expected, leading, k);
                var (actualKind, actualText) = TriviaAt(actual, leading, k);
                if (expectedKind != actualKind)
                    return new Difference(index, name + "[" + k + "].kind", expectedKind.ToString(), actualKind.ToString());
                if (expectedText != actualText)
                    return new Difference(index, name + "[" + k + "].text", Show(expectedText), Show(actualText));
            }
            return null;
        }

        private static int TriviaCount(XsGreenToken token, bool leading)
        {
            var node = leading ? token.LeadingTrivia : token.TrailingTrivia;
            return node == null ? 0 : node.IsList ? node.SlotCount : 1;
        }

        private static (XsSyntaxKind Kind, string Text) TriviaAt(XsGreenToken token, bool leading, int k)
        {
            var node = leading ? token.LeadingTrivia! : token.TrailingTrivia!;
            var element = node.IsList ? node.GetSlot(k)! : node;
            return ((XsSyntaxKind)element.RawKind, element.ToFullString());
        }

        /// <summary>A text with its line breaks, tabs and control characters escaped.</summary>
        private static string Show(string text)
        {
            var sb = new System.Text.StringBuilder(text.Length + 2);
            sb.Append('"');
            foreach (var c in text)
            {
                switch (c)
                {
                    case '\r': sb.Append("\\r"); break;
                    case '\n': sb.Append("\\n"); break;
                    case '\t': sb.Append("\\t"); break;
                    case '"': sb.Append("\\\""); break;
                    default:
                        if (c < ' ')
                            sb.Append("\\u").Append(((int)c).ToString("x4"));
                        else
                            sb.Append(c);
                        break;
                }
            }
            return sb.Append('"').ToString();
        }
    }
}
