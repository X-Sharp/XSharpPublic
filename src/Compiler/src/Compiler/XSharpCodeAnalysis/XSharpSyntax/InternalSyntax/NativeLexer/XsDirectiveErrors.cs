//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.IO;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Text;
using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The kinds of broken directive lines the new path drops or reports; the diagnostic of each kind is
    /// XsParseDiagnostics'.
    /// </summary>
    internal enum XsDirectiveErrorKind : byte
    {
        /// <summary>An active <c>#line</c> without an operand (<c>#line</c>, <c>#line // c</c>): today's preprocessor throws.</summary>
        LineWithoutNumber,
        /// <summary>An active <c>#line n "file"</c>: today's preprocessor renames the current input; the new path ignores it.</summary>
        LineWithFileName,
        /// <summary>A <c>#pragma name (</c> line with exactly 4 tokens, or 6 with a comma as the fifth: today's preprocessor throws, active or not.</summary>
        PragmaWarningsMalformed,
        /// <summary>An active <c>#include</c> whose name has characters a path cannot have (.NET Framework: today's preprocessor throws).</summary>
        IncludePathInvalid,
        /// <summary>An active <c>#include</c> that is found nowhere (today: an error the IDE discards, no other effect).</summary>
        IncludeNotFound,
        /// <summary>An active <c>#include</c> whose file exists but cannot be read (today: an error the IDE discards, no other effect).</summary>
        IncludeUnreadable,
        /// <summary>An active <c>#include</c> whose file (or a file it includes) has a broken line of the kinds above that drop a line.</summary>
        InIncludeFile,
    }

    /// <summary>
    /// A broken directive line of a document: the span of its directive tokens (from the directive keyword to its last
    /// token on the default or the preprocessor channel), the kind, and for <see cref="XsDirectiveErrorKind.InIncludeFile"/> the 1-based
    /// line in the included file (its broken line, or its <c>#include</c> of a file with one); 0 otherwise.
    /// </summary>
    internal readonly struct XsDirectiveError
    {
        internal XsDirectiveError(int position, int length, XsDirectiveErrorKind kind, int includeLine)
        {
            Position = position;
            Length = length;
            Kind = kind;
            IncludeLine = includeLine;
        }

        internal readonly int Position;
        internal readonly int Length;
        internal readonly XsDirectiveErrorKind Kind;
        internal readonly int IncludeLine;

        internal TextSpan Span => new TextSpan(Position, Length);

        /// <summary>The error moved by an edit before it; null when the edit touches its span (an incremental reparse then parses in full).</summary>
        internal XsDirectiveError? Shifted(TextChangeRange change)
        {
            if (Position + Length <= change.Span.Start && !(Length == 0 && Position == change.Span.Start))
            {
                return this;
            }
            if (Position >= change.Span.End && !(change.Span.Length == 0 && Position == change.Span.Start))
            {
                return new XsDirectiveError(Position + change.NewLength - change.Span.Length, Length, Kind, IncludeLine);
            }
            return null;
        }

        /// <summary>
        /// <paramref name="errors"/> moved by <paramref name="change"/>; a default array when the change touches one of them (it edits a
        /// directive line: the caller parses in full).
        /// </summary>
        internal static ImmutableArray<XsDirectiveError> Shift(ImmutableArray<XsDirectiveError> errors, TextChangeRange change)
        {
            if (errors.IsDefaultOrEmpty)
            {
                return errors;
            }
            var result = ImmutableArray.CreateBuilder<XsDirectiveError>(errors.Length);
            foreach (var error in errors)
            {
                var shifted = error.Shifted(change);
                if (shifted == null)
                {
                    return default;
                }
                result.Add(shifted.Value);
            }
            return result.MoveToImmutable();
        }
    }

    /// <summary>
    /// The broken directive lines of one native conditionals run (<see cref="XsNativeConditionals"/> with <see cref="XsNativeIncludes"/>):
    /// the document's errors, the count of dropped lines, and the state the passes of a file and its includes hand each
    /// other (not thread safe; one per file lex, as the include handler).
    /// </summary>
    internal sealed class XsDirectiveSink
    {
        private List<XsDirectiveError>? _errors;

        /// <summary>The errors of the document (the main file's pass), in document order.</summary>
        internal ImmutableArray<XsDirectiveError> Errors => _errors == null ? ImmutableArray<XsDirectiveError>.Empty : _errors.ToImmutableArray();

        /// <summary>The lines dropped because today's path would throw on them (or rename the input), active or not, in any file.</summary>
        internal int Dropped;

        /// <summary>
        /// While an include is processed: the 1-based line, in that include, of its first broken line (or of its <c>#include</c> of a file
        /// with one); 0 when it has none so far. The pass of the including file sets it to 0 before the include and reads it after.
        /// </summary>
        internal int Pending;

        /// <summary>Set by the include handler for the include it was just asked for when it is not found, cannot be read or has an invalid name.</summary>
        internal XsDirectiveErrorKind? Problem;

        internal void Add(XsDirectiveError error) => (_errors ??= new List<XsDirectiveError>()).Add(error);

        private List<TextSpan>? _droppedLines;

        /// <summary>The directive spans of the dropped lines of the document itself (part of <see cref="Dropped"/>), in document order.</summary>
        internal ImmutableArray<TextSpan> DroppedLines => _droppedLines == null ? ImmutableArray<TextSpan>.Empty : _droppedLines.ToImmutableArray();

        internal void AddDroppedLine(TextSpan span) => (_droppedLines ??= new List<TextSpan>()).Add(span);
    }

    /// <summary>The shapes of broken directive lines over the native token arrays.</summary>
    internal static class XsDirectiveErrors
    {
        /// <summary>
        /// The kind of the <c>#line</c> line <paramref name="line"/> (stripped token indices, the first one <c>#line</c>) when today's
        /// preprocessor would throw on it or rename the input while it is active: no operand, or a number and a string; null otherwise
        /// (every other shape only reports an error).
        /// </summary>
        internal static XsDirectiveErrorKind? LineShape(XsNativeTokens tokens, List<int> line)
        {
            if (line.Count < 2)
            {
                return XsDirectiveErrorKind.LineWithoutNumber;
            }
            if (tokens.Type[line[1]] == INT_CONST && line.Count > 2 && tokens.Type[line[2]] == STRING_CONST)
            {
                return XsDirectiveErrorKind.LineWithFileName;
            }
            return null;
        }

        /// <summary>
        /// doPragmaDirective reads past the line (it throws, active or not): after <c>#pragma name (</c> exactly 4 stripped tokens, or 6
        /// with a comma as the fifth. Only for a <c>#pragma</c> line (<paramref name="line"/>'s first token).
        /// </summary>
        internal static bool IsMalformedPragma(XsNativeTokens tokens, List<int> line)
            => line.Count > 2 && tokens.Type[line[0]] == PP_PRAGMA && tokens.Type[line[2]] == LPAREN
               && (line.Count == 4 || (line.Count == 6 && tokens.Type[line[4]] == COMMA));

        /// <summary>
        /// The include name makes the path functions throw (on .NET Framework: characters a path cannot have), as they do in today's
        /// preprocessor (<c>Path.IsPathRooted</c> in ProcessIncludeFile, <c>Path.GetFileName</c> in isObsoleteIncludeFile).
        /// </summary>
        internal static bool IsInvalidPath(string includeName)
        {
            try
            {
                Path.IsPathRooted(includeName);
                Path.GetFileName(includeName);
                return false;
            }
            catch (ArgumentException)
            {
                return true;
            }
        }

        [ThreadStatic] private static XsNativeLexer? t_lexer;
        [ThreadStatic] private static XsNativeTokens? t_tokens;

        /// <summary>
        /// <paramref name="text"/>, one directive line without a line break, is a broken line of any kind that drops a line (today's
        /// preprocessor throws on it when it is active, or renames the input): the UDC rule-set build drops it as the file's lex does.
        /// Lexed with this class's own lexer and arrays per thread.
        /// </summary>
        internal static bool IsBrokenLine(string text, CSharpParseOptions options)
        {
            if (text.IndexOf('\n') >= 0 || text.IndexOf('\r') >= 0 || text.IndexOf('#') < 0)
            {
                return false;
            }
            var lexer = t_lexer ??= new XsNativeLexer();
            var tokens = t_tokens ??= new XsNativeTokens();
            lexer.Lex(text, options, tokens);
            var line = new List<int>();
            for (int i = 0; i < tokens.Count; i++)
            {
                if (XsNativeConditionals.IsDirectiveChannel(tokens.Channel[i]) && tokens.Type[i] != NL && tokens.Type[i] != EOS)
                {
                    line.Add(i);
                }
            }
            if (line.Count == 0)
            {
                return false;
            }
            switch (tokens.Type[line[0]])
            {
                case PP_LINE:
                    return LineShape(tokens, line) != null;
                case PP_PRAGMA:
                    return IsMalformedPragma(tokens, line);
                case PP_INCLUDE:
                    if (line.Count >= 2 && tokens.Type[line[1]] == STRING_CONST)
                    {
                        var name = text.Substring(tokens.Start[line[1]], tokens.Stop[line[1]] - tokens.Start[line[1]] + 1);
                        return name.Length >= 2 && IsInvalidPath(name.Substring(1, name.Length - 2));
                    }
                    return false;
                default:
                    return false;
            }
        }

        /// <summary>The span of a stripped line: from its first token to the end of its last one.</summary>
        internal static TextSpan SpanOf(XsNativeTokens tokens, List<int> line)
        {
            int start = tokens.Start[line[0]];
            return TextSpan.FromBounds(start, Math.Max(start, tokens.Stop[line[line.Count - 1]] + 1));
        }
    }

    /// <summary>
    /// The broken directive lines of a file on route <see cref="XsLexRoute.NativePreprocessor"/>: today's
    /// preprocessor would throw on them (or rename the input), so <see cref="Neutralize"/> retypes each one's directive token as
    /// <c>#error</c> before the preprocessor runs. On that line the preprocessor only records an error when the line is active (and has
    /// no effect when inactive, as on a broken <c>#line</c>), which tells <see cref="Restore"/> whether to report it; the token types are
    /// restored before the green tokens are built. The include files of the run are lexed by
    /// <see cref="XsNativeLexerServices"/>, which neutralizes their broken lines the same way (<see cref="XsNativeTokenSource.Broken"/>, kept
    /// neutralized in the include cache); a broken line of an include is reported on the document's <c>#include</c> line
    /// (<see cref="Restore"/>'s <c>inIncludes</c>).
    /// </summary>
    internal sealed class XsPpBrokenLines
    {
        private readonly struct Line
        {
            internal Line(int token, int originalType, XsDirectiveErrorKind kind, TextSpan span)
            {
                Token = token;
                OriginalType = originalType;
                Kind = kind;
                Span = span;
            }

            /// <summary>The index of the directive token (the native tokens and the produced tokens are one to one).</summary>
            internal readonly int Token;
            internal readonly int OriginalType;
            internal readonly XsDirectiveErrorKind Kind;
            internal readonly TextSpan Span;
        }

        private readonly List<Line> _lines = new List<Line>();

        /// <summary>The span of each active-candidate <c>#include</c> line by the index of its name token (for not found / unreadable).</summary>
        private readonly Dictionary<int, TextSpan> _includes = new Dictionary<int, TextSpan>();

        /// <summary>The span of every <c>#include</c> line by the index of its directive token (for a broken line in an include file).</summary>
        private readonly Dictionary<int, TextSpan> _includeLines = new Dictionary<int, TextSpan>();

        private XsPpBrokenLines()
        {
        }

        /// <summary>Whether there are broken lines (not only <c>#include</c> lines).</summary>
        internal bool HasBrokenLines => _lines.Count > 0;

        /// <summary>The broken lines that are malformed <c>#pragma</c> lines (today's preprocessor throws on them also when inactive).</summary>
        internal int MalformedPragmas
        {
            get
            {
                int count = 0;
                foreach (var line in _lines)
                {
                    if (line.Kind == XsDirectiveErrorKind.PragmaWarningsMalformed)
                    {
                        count++;
                    }
                }
                return count;
            }
        }

        /// <summary>Whether a broken line's directive token starts at <paramref name="start"/> (a token of these lines' source, or a clone of one).</summary>
        internal bool IsBrokenLineAt(int start, out XsDirectiveErrorKind kind)
        {
            foreach (var line in _lines)
            {
                if (line.Span.Start == start)
                {
                    kind = line.Kind;
                    return true;
                }
            }
            kind = default;
            return false;
        }

        /// <summary>Whether the token at <paramref name="directive"/> is the directive token of an <c>#include</c> line.</summary>
        internal bool IsIncludeLine(int directive) => _includeLines.ContainsKey(directive);

        /// <summary>The broken lines and the <c>#include</c> lines of <paramref name="tokens"/>; null when it has neither.</summary>
        internal static XsPpBrokenLines? Find(string source, XsNativeTokens tokens)
        {
            if ((tokens.Flags & (XsPpFlags.Line | XsPpFlags.PragmaOther | XsPpFlags.PragmaOptions | XsPpFlags.Include)) == 0)
            {
                return null;
            }
            var result = new XsPpBrokenLines();
            var line = new List<int>();
            int count = tokens.Count;
            int i = 0;
            while (i < count)
            {
                int end = i;
                while (end < count && !XsNativeConditionals.IsLineEnd(source, tokens, end))
                {
                    end++;
                }
                line.Clear();
                for (int k = i; k < end; k++)
                {
                    if (XsNativeConditionals.IsDirectiveChannel(tokens.Channel[k]))
                    {
                        line.Add(k);
                    }
                }
                if (line.Count > 0)
                {
                    result.Inspect(source, tokens, line);
                }
                i = end + 1;
            }
            return result._lines.Count == 0 && result._includes.Count == 0 && result._includeLines.Count == 0 ? null : result;
        }

        private void Inspect(string source, XsNativeTokens tokens, List<int> line)
        {
            int first = line[0];
            switch (tokens.Type[first])
            {
                case PP_LINE:
                    if (XsDirectiveErrors.LineShape(tokens, line) is { } kind)
                    {
                        _lines.Add(new Line(first, PP_LINE, kind, XsDirectiveErrors.SpanOf(tokens, line)));
                    }
                    break;
                case PP_PRAGMA:
                    if (XsDirectiveErrors.IsMalformedPragma(tokens, line))
                    {
                        _lines.Add(new Line(first, PP_PRAGMA, XsDirectiveErrorKind.PragmaWarningsMalformed, XsDirectiveErrors.SpanOf(tokens, line)));
                    }
                    break;
                case PP_INCLUDE:
                    _includeLines[first] = XsDirectiveErrors.SpanOf(tokens, line);
                    if (line.Count >= 2 && tokens.Type[line[1]] == STRING_CONST)
                    {
                        int name = line[1];
                        var text = source.Substring(tokens.Start[name], tokens.Stop[name] - tokens.Start[name] + 1);
                        var span = XsDirectiveErrors.SpanOf(tokens, line);
                        if (text.Length >= 2 && XsDirectiveErrors.IsInvalidPath(text.Substring(1, text.Length - 2)))
                        {
                            _lines.Add(new Line(first, PP_INCLUDE, XsDirectiveErrorKind.IncludePathInvalid, span));
                        }
                        else
                        {
                            _includes[name] = span;
                        }
                    }
                    break;
            }
        }

        /// <summary>Retypes the directive token of every broken line of <paramref name="tokens"/> (the produced tokens) as <c>#error</c>.</summary>
        internal void Neutralize(IList<IToken> tokens)
        {
            foreach (var line in _lines)
            {
                ((IWritableToken)tokens[line.Token]).Type = PP_ERROR;
            }
        }

        /// <summary>
        /// Gives every broken line its directive token type back and returns the errors of the run in document order: an active broken line
        /// (the preprocessor reported the <c>#error</c> it saw there), and an active <c>#include</c> of this file that was not found or could
        /// not be read (its error on the name token); none when the preprocessor failed. <paramref name="dropped"/> counts the broken lines
        /// that change the result against today's path: the active ones, and a malformed <c>#pragma</c> also when inactive.
        /// <paramref name="inIncludes"/> (<see cref="XsNativeLexerServices.IncludeErrors"/>): the document's <c>#include</c> lines
        /// (directive token index) whose include had an active broken line, with the line in the directly included file; each line gets
        /// one <see cref="XsDirectiveErrorKind.InIncludeFile"/> error, the first one given (their dropped lines are the caller's count).
        /// </summary>
        internal ImmutableArray<XsDirectiveError> Restore(IList<IToken> tokens, IReadOnlyList<ParseErrorData> errors, bool failed, out int dropped,
            out ImmutableArray<TextSpan> droppedLines, IReadOnlyList<(int Directive, int IncludeLine)>? inIncludes = null)
        {
            var droppedSpans = new List<TextSpan>();
            var active = new HashSet<int>();
            var includeProblems = new Dictionary<int, XsDirectiveErrorKind>();
            foreach (var error in errors)
            {
                if (!(error.Node is XTerminalNodeImpl node) || !(node.Symbol is IToken symbol))
                {
                    continue;
                }
                int index = symbol.TokenIndex;
                if (index < 0 || index >= tokens.Count || !ReferenceEquals(tokens[index], symbol))
                {
                    continue;       // a token of an include file
                }
                if (error.Code == ErrorCode.ERR_ErrorDirective)
                {
                    active.Add(index);
                }
                else if (error.Code == ErrorCode.ERR_PreProcessorError && _includes.ContainsKey(index) && error.Args?.Length > 0 && error.Args[0] is string message)
                {
                    if (message.StartsWith("Include file not found", StringComparison.Ordinal))
                    {
                        includeProblems[index] = XsDirectiveErrorKind.IncludeNotFound;
                    }
                    else if (message.StartsWith("Error Reading include file", StringComparison.Ordinal))
                    {
                        includeProblems[index] = XsDirectiveErrorKind.IncludeUnreadable;
                    }
                }
            }
            dropped = 0;
            var result = new List<(int Position, XsDirectiveError Error)>();
            foreach (var line in _lines)
            {
                ((IWritableToken)tokens[line.Token]).Type = line.OriginalType;
                if (failed)
                {
                    continue;
                }
                bool isActive = active.Contains(line.Token);
                if (isActive || line.Kind == XsDirectiveErrorKind.PragmaWarningsMalformed)
                {
                    dropped++;
                    droppedSpans.Add(line.Span);
                }
                if (isActive)
                {
                    result.Add((line.Span.Start, new XsDirectiveError(line.Span.Start, line.Span.Length, line.Kind, 0)));
                }
            }
            if (!failed)
            {
                foreach (var problem in includeProblems)
                {
                    var span = _includes[problem.Key];
                    result.Add((span.Start, new XsDirectiveError(span.Start, span.Length, problem.Value, 0)));
                }
                if (inIncludes != null)
                {
                    var reported = new HashSet<int>();
                    foreach (var (directive, includeLine) in inIncludes)
                    {
                        if (_includeLines.TryGetValue(directive, out var span) && reported.Add(directive))
                        {
                            result.Add((span.Start, new XsDirectiveError(span.Start, span.Length, XsDirectiveErrorKind.InIncludeFile, includeLine)));
                        }
                    }
                }
            }
            droppedLines = droppedSpans.ToImmutableArray();     // _lines is in document order
            if (result.Count == 0)
            {
                return ImmutableArray<XsDirectiveError>.Empty;
            }
            result.Sort((a, b) => a.Position.CompareTo(b.Position));
            var builder = ImmutableArray.CreateBuilder<XsDirectiveError>(result.Count);
            foreach (var item in result)
            {
                builder.Add(item.Error);
            }
            return builder.MoveToImmutable();
        }
    }
}
