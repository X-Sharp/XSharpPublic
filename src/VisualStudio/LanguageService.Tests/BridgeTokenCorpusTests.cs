//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The parity harness of the token bridge. Per file of a list the bridge (TreeTokenSource.WholeFile) against
    /// the old whole-file lex (VsParser.Lex, the list XDocument.Tokens holds) for the members the consumers read (Type, Channel,
    /// Text, StartIndex, StopIndex, Line, Column). Runs only with XS_BRIDGE_LIST (a list of "XSharp.Syntax.Diff --write-lists":
    /// "&lt;dialect&gt;TAB&lt;path&gt;[TAB option values]") and XS_BRIDGE_OUT (the output directory) set; returns at once
    /// otherwise. Optional, as TokenSeamCorpusTests: XS_BRIDGE_ROOT (the directory relative list paths are resolved against,
    /// default the current directory) and XS_BRIDGE_SCOPE (the list's scope.tsv: an unexplained difference in a foreign-dialect
    /// file is out-of-scope-dialect).
    /// <para>The tokens pair up by StartIndex and StopIndex; a differing pair gets the first class of its differing members
    /// when every one is explained, else <c>other</c>: Type <c>udc-marking</c> (one side is UDC_KEYWORD whose original kind is
    /// the other side's Type: the UDC marking, which the colorseam class udc-tree-matcher explains) or <c>vsparser-keyword</c>
    /// (a VSParser-only keyword the new lexer reads as ID); and the classes the colorseam and TokenSeamCorpusTests ruled
    /// before: Column <c>old-column-quirk</c> (the bridge's is the real one, on the line where a token over several lines or a
    /// line continuation ends), Line <c>old-line-quirk</c> (the bridge's is the real one: the old Line after a string with
    /// continuations), Text <c>lexer-text</c> (the old lexer's rewritten literal). A run of tokens that does not pair up is one
    /// <c>other</c>, or <c>ctrl-z-eof</c> (the old EOF at a Ctrl-Z that only whitespace follows). Counts only, labels by list
    /// index: bridge-tokens.tsv (class, count; the lex milliseconds of both sides, sum and median), bridge-tokens-details.tsv
    /// (index, class, line, start, members, types; with XS_BRIDGE_TEXT=1 the tokens, text included: the repository's own files
    /// only) and bridge-tokens-ms.tsv (index, old ms, bridge ms, old and bridge token counts). Asserts other = 0.</para>
    /// </summary>
    public class BridgeTokenCorpusTests
    {
        private const string Other = "other";
        private const string UdcMarking = "udc-marking";
        private const string VsParserKeyword = "vsparser-keyword";
        private const string OldColumnQuirk = "old-column-quirk";
        private const string OldLineQuirk = "old-line-quirk";
        private const string LexerTextCause = "lexer-text";
        private const string CtrlZEofCause = "ctrl-z-eof";
        private const string OutOfScopeDialect = "out-of-scope-dialect";

        private static readonly HashSet<int> s_vsParserKeywords = new HashSet<int>
        {
            XSharpLexer.ENDDEFINE, XSharpLexer.ENDFUNC, XSharpLexer.ENDPROC, XSharpLexer.ENDFOR, XSharpLexer.ENDSEQUENCE,
            XSharpLexer.SCAN, XSharpLexer.ENDSCAN, XSharpLexer.ENDTRY, XSharpLexer.ENDWITH, XSharpLexer.EACH,
        };

        [Fact]
        public void BridgeEqualsOldLex_OnList()
        {
            var listFile = Environment.GetEnvironmentVariable("XS_BRIDGE_LIST");
            var outDir = Environment.GetEnvironmentVariable("XS_BRIDGE_OUT");
            if (string.IsNullOrEmpty(listFile) || string.IsNullOrEmpty(outDir))
                return;
            var root = Environment.GetEnvironmentVariable("XS_BRIDGE_ROOT");
            if (string.IsNullOrEmpty(root))
                root = Environment.CurrentDirectory;
            var scopes = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
            var scopeFile = Environment.GetEnvironmentVariable("XS_BRIDGE_SCOPE");
            if (!string.IsNullOrEmpty(scopeFile))
            {
                foreach (var line in File.ReadAllLines(scopeFile))
                {
                    var columns = line.Split('\t');
                    if (columns.Length >= 2)
                        scopes[columns[0]] = columns[1];
                }
            }
            var run = new Run();
            var lines = File.ReadAllLines(listFile);
            for (int index = 0; index < lines.Length; index++)
            {
                if (string.IsNullOrWhiteSpace(lines[index]))
                    continue;
                var parts = lines[index].Split('\t');
                var dialect = parts[0];
                var path = Path.IsPathRooted(parts[1]) ? parts[1] : Path.Combine(root, parts[1]);
                var values = parts.Length > 2 ? parts.Skip(2).ToArray() : new[] { "dialect:" + dialect };
                bool foreign = scopes.TryGetValue(parts[1], out var scope) && string.Equals(scope, "foreign-dialect", StringComparison.OrdinalIgnoreCase);
                run.File(index, File.ReadAllText(path), Path.GetFullPath(path), dialect, values, foreign);
            }
            Directory.CreateDirectory(outDir);
            var tsv = new StringBuilder("class\tcount\r\n");
            foreach (var pair in run.Counts)
                tsv.Append(pair.Key).Append('\t').Append(pair.Value.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
            tsv.Append("files\t").Append(run.Files.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
            tsv.Append("tokens old\t").Append(run.OldTokens.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
            tsv.Append("tokens bridge\t").Append(run.BridgeTokens.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
            tsv.Append("old ms sum\t").Append(Ms(run.OldMs.Sum())).Append("\r\n");
            tsv.Append("bridge ms sum\t").Append(Ms(run.BridgeMs.Sum())).Append("\r\n");
            tsv.Append("old ms median\t").Append(Ms(Median(run.OldMs))).Append("\r\n");
            tsv.Append("bridge ms median\t").Append(Ms(Median(run.BridgeMs))).Append("\r\n");
            File.WriteAllText(Path.Combine(outDir, "bridge-tokens.tsv"), tsv.ToString(), new UTF8Encoding(false));
            File.WriteAllText(Path.Combine(outDir, "bridge-tokens-details.tsv"),
                "index\tclass\tline\tstart\tmembers\told type\tbridge type\r\n" + run.Details, new UTF8Encoding(false));
            File.WriteAllText(Path.Combine(outDir, "bridge-tokens-ms.tsv"),
                "index\told ms\tbridge ms\told tokens\tbridge tokens\r\n" + run.PerFile, new UTF8Encoding(false));
            int other = run.Counts.TryGetValue(Other, out int n) ? n : 0;
            Assert.True(other == 0, other + " token differences with class other; " + Path.Combine(outDir, "bridge-tokens-details.tsv"));
        }

        private static string Ms(double ms) => ms.ToString("F3", CultureInfo.InvariantCulture);

        private static double Median(List<double> values)
        {
            if (values.Count == 0)
                return 0;
            var sorted = values.OrderBy(v => v).ToList();
            int middle = sorted.Count / 2;
            return sorted.Count % 2 == 1 ? sorted[middle] : (sorted[middle - 1] + sorted[middle]) / 2;
        }

        /// <summary>The counts of one run.</summary>
        private sealed class Run
        {
            internal SortedDictionary<string, int> Counts { get; } = new SortedDictionary<string, int>(StringComparer.Ordinal);
            internal StringBuilder Details { get; } = new StringBuilder();
            internal StringBuilder PerFile { get; } = new StringBuilder();
            internal List<double> OldMs { get; } = new List<double>();
            internal List<double> BridgeMs { get; } = new List<double>();
            internal int Files { get; private set; }
            internal long OldTokens { get; private set; }
            internal long BridgeTokens { get; private set; }

            private int _index;
            private bool _foreign;
            private List<int> _lineStarts;
            private string _text;

            // XS_BRIDGE_TEXT=1: the details show the tokens (text included; for the repository's own files only)
            private readonly bool _showText = Environment.GetEnvironmentVariable("XS_BRIDGE_TEXT") == "1";

            private void Count(string cause, int start, string members, int oldType, int bridgeType, Func<string> shown = null)
            {
                if (cause == Other && _foreign)
                    cause = OutOfScopeDialect;
                Counts[cause] = Counts.TryGetValue(cause, out int n) ? n + 1 : 1;
                Details.Append(_index.ToString(CultureInfo.InvariantCulture)).Append('\t').Append(cause).Append('\t')
                    .Append((LineOf(start) + 1).ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append(start.ToString(CultureInfo.InvariantCulture)).Append('\t').Append(members).Append('\t')
                    .Append(oldType.ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append(bridgeType.ToString(CultureInfo.InvariantCulture));
                if (_showText && shown != null)
                    Details.Append('\t').Append(shown().Replace("\t", "\\t"));
                Details.Append("\r\n");
            }

            internal void File(int index, string text, string fullPath, string dialect, string[] values, bool foreign)
            {
                _index = index;
                _foreign = foreign;
                _lineStarts = LineStarts(text);
                _text = text;
                Files++;
                var options = XSharpParseOptions.FromVsValues(values.ToList());
                var watch = Stopwatch.StartNew();
                var old = Lex(text, fullPath, options);
                double oldMs = watch.Elapsed.TotalMilliseconds;
                IList<IToken> bridge;
                watch.Restart();
                try
                {
                    bridge = TreeTokenSource.WholeFile(text, fullPath, dialect, values);
                }
                catch (Exception)
                {
                    Count(Other, 0, "throws", 0, 0);
                    return;
                }
                double bridgeMs = watch.Elapsed.TotalMilliseconds;
                OldMs.Add(oldMs);
                BridgeMs.Add(bridgeMs);
                OldTokens += old.Count;
                BridgeTokens += bridge.Count;
                PerFile.Append(index.ToString(CultureInfo.InvariantCulture)).Append('\t').Append(Ms(oldMs)).Append('\t').Append(Ms(bridgeMs))
                    .Append('\t').Append(old.Count.ToString(CultureInfo.InvariantCulture)).Append('\t')
                    .Append(bridge.Count.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
                Compare(old, bridge);
            }

            private void Compare(IList<IToken> old, IList<IToken> bridge)
            {
                int i = 0, j = 0;
                // the old tokens on the line where a token over several lines ends (old-column-quirk)
                int multiLineEnd = -1;
                // the line of the last old line continuation (";"), whose tokens behind it get the old Column one short
                int semicolonLine = -1;
                while (i < old.Count || j < bridge.Count)
                {
                    if (i < old.Count && j < bridge.Count && old[i].StartIndex == bridge[j].StartIndex && old[i].StopIndex == bridge[j].StopIndex)
                    {
                        ComparePair(old[i], bridge[j], multiLineEnd, semicolonLine);
                        multiLineEnd = EndLineIfMultiLine(old[i], multiLineEnd);
                        if (old[i].Text != null && old[i].Text.StartsWith(";", StringComparison.Ordinal))
                            semicolonLine = LineOf(old[i].StartIndex);
                        i++;
                        j++;
                        continue;
                    }
                    // a run that does not pair up: up to the next position where both sides end together
                    int start = i < old.Count ? old[i].StartIndex : bridge[j].StartIndex;
                    int firstOld = i, firstBridge = j;
                    int oldType = i < old.Count ? old[i].Type : 0;
                    int bridgeType = j < bridge.Count ? bridge[j].Type : 0;
                    int endOld = i < old.Count ? End(old[i++]) : -1;
                    int endBridge = j < bridge.Count ? End(bridge[j++]) : -1;
                    while (endOld != endBridge)
                    {
                        if (endOld < endBridge && i < old.Count)
                            endOld = Math.Max(endOld, End(old[i++]));
                        else if (endBridge < endOld && j < bridge.Count)
                            endBridge = Math.Max(endBridge, End(bridge[j++]));
                        else
                            break;
                    }
                    int lastOld = i, lastBridge = j;
                    var oldRun = old.Skip(firstOld).Take(lastOld - firstOld).ToList();
                    var bridgeRun = bridge.Skip(firstBridge).Take(lastBridge - firstBridge).ToList();
                    Count(CtrlZEof(oldRun, bridgeRun) ? CtrlZEofCause : Other, start, "unpaired", oldType, bridgeType,
                        () => SeamFixtures.Show(old.Skip(firstOld).Take(lastOld - firstOld).ToList()) + " / "
                            + SeamFixtures.Show(bridge.Skip(firstBridge).Take(lastBridge - firstBridge).ToList()));
                }
            }

            /// <summary>ColorSeam's ctrl-z-eof: the old lexer ends the file at a Ctrl-Z (its EOF there) that only whitespace
            /// follows; the bridge lexes on to the end of the text (hidden tokens and its EOF).</summary>
            private bool CtrlZEof(List<IToken> oldRun, List<IToken> bridgeRun)
            {
                if (oldRun.Count == 0 || oldRun[oldRun.Count - 1].Type != XSharpLexer.Eof)
                    return false;
                int start = oldRun[oldRun.Count - 1].StartIndex;
                return start < _text.Length && _text[start] == '\u001A' && _text.Substring(start + 1).All(char.IsWhiteSpace)
                    && oldRun.Take(oldRun.Count - 1).All(t => t.Channel == XSharpLexer.Hidden)
                    && bridgeRun.All(t => t.Type == XSharpLexer.Eof || t.Channel == XSharpLexer.Hidden);
            }

            private static int End(IToken t) => Math.Max(t.StartIndex, t.StopIndex + 1);

            private int EndLineIfMultiLine(IToken t, int current)
            {
                if (t.StopIndex <= t.StartIndex)
                    return current;
                int startLine = LineOf(t.StartIndex);
                int endLine = LineOf(t.StopIndex);
                return endLine > startLine ? endLine : current;
            }

            private void ComparePair(IToken o, IToken n, int multiLineEnd, int semicolonLine)
            {
                var members = new List<string>();
                if (o.Type != n.Type)
                    members.Add("Type");
                if (o.Channel != n.Channel)
                    members.Add("Channel");
                if (o.Text != n.Text)
                    members.Add("Text");
                if (o.Line != n.Line)
                    members.Add("Line");
                if (o.Column != n.Column)
                    members.Add("Column");
                if (members.Count == 0)
                    return;
                Count(Cause(o, n, members, multiLineEnd, semicolonLine), o.StartIndex, string.Join(",", members), o.Type, n.Type,
                    () => SeamFixtures.Show(o) + " / " + SeamFixtures.Show(n));
            }

            /// <summary>The class of a differing pair: the first class of its differing members when every one is explained
            /// (as ColorSeam.TokenCause, TokenSeamCorpusTests), else other.</summary>
            private string Cause(IToken o, IToken n, List<string> members, int multiLineEnd, int semicolonLine)
            {
                string found = null;
                foreach (var member in members)
                {
                    var cause = MemberCause(member, o, n, multiLineEnd, semicolonLine);
                    if (cause == null)
                        return Other;
                    found = found ?? cause;
                }
                return found;
            }

            private string MemberCause(string member, IToken o, IToken n, int multiLineEnd, int semicolonLine)
            {
                int line = LineOf(n.StartIndex);
                switch (member)
                {
                    case "Type":
                        bool oldUdc = o.Type == XSharpLexer.UDC_KEYWORD;
                        bool newUdc = n.Type == XSharpLexer.UDC_KEYWORD;
                        if (oldUdc != newUdc)
                            return (oldUdc ? OriginalType(o) == n.Type : OriginalType(n) == o.Type) ? UdcMarking : null;
                        return !oldUdc && s_vsParserKeywords.Contains(o.Type) && n.Type == XSharpLexer.ID ? VsParserKeyword : null;
                    case "Column":
                        // the old lexer's Column after a token over several lines or a line continuation; the bridge's is the real one
                        return (line == multiLineEnd || line == semicolonLine) && n.Column == n.StartIndex - _lineStarts[line] ? OldColumnQuirk : null;
                    case "Line":
                        // the old lexer's Line after a string with line continuations in it; the bridge's is the real one
                        return n.Line == line + 1 ? OldLineQuirk : null;
                    case "Text":
                        return o.Type == n.Type && o.Text == LexerText(n.Type, n.Text) ? LexerTextCause : null;
                    default:
                        return null;
                }
            }

            /// <summary>ColorSeam.ContinuationEnd (TokenSeamCorpusTests): the end of a FoxPro ";" continuation inside a string, else -1.</summary>
            private static int ContinuationEnd(string text, int i)
            {
                int next = i + 1;
                while (next < text.Length && (text[next] == ' ' || text[next] == '\t'))
                    next++;
                if (next + 1 < text.Length && ((text[next] == '&' && text[next + 1] == '&') || (text[next] == '/' && text[next + 1] == '/')))
                {
                    while (next < text.Length && text[next] != '\r' && text[next] != '\n')
                        next++;
                }
                if (next >= text.Length || (text[next] != '\r' && text[next] != '\n'))
                    return -1;
                if (text[next] == '\r')
                    next++;
                if (next < text.Length && text[next] == '\n')
                    next++;
                return next;
            }

            /// <summary>ColorSeam.LexerText (TokenSeamCorpusTests): the old lexer's text of a token whose source text is
            /// <paramref name="text"/>.</summary>
            private static string LexerText(int type, string text)
            {
                if (string.IsNullOrEmpty(text))
                    return text;
                switch (type)
                {
                    case XSharpLexer.REAL_CONST:
                    case XSharpLexer.INT_CONST:
                    case XSharpLexer.HEX_CONST:
                    case XSharpLexer.BIN_CONST:
                        return text.Replace("_", "");
                }
                if (!XSharpLexer.IsLiteral(type))
                    return text;
                int open = text.IndexOfAny(new[] { '"', '\'', '[' });
                if (open < 0)
                    return text;
                char q = text[open] == '[' ? ']' : text[open];
                bool allowEscape = text.Substring(0, open).IndexOf('e') >= 0 || text.Substring(0, open).IndexOf('E') >= 0;
                var sb = new StringBuilder(text.Length);
                sb.Append(text, 0, open + 1);
                bool escaped = false;
                for (int i = open + 1; i < text.Length; i++)
                {
                    char c = text[i];
                    int skip = c == ';' ? ContinuationEnd(text, i) : -1;
                    if (skip > i)
                    {
                        i = skip - 1;
                        continue;
                    }
                    bool eatTwo = c == q && !escaped && i + 1 < text.Length && text[i + 1] == q;
                    if (allowEscape)
                        escaped = !escaped && c == '\\';
                    sb.Append(c);
                    if (eatTwo)
                        i++;
                }
                return sb.ToString();
            }

            private static int OriginalType(IToken t) => t is XSharpToken xt && xt.Original != null ? xt.Original.Type : t.Type;

            private int LineOf(int position)
            {
                int index = _lineStarts.BinarySearch(position);
                return index >= 0 ? index : ~index - 1;
            }

            /// <summary>The line starts of the editor's line breaks (CR LF, CR, LF, U+0085, U+2028, U+2029).</summary>
            private static List<int> LineStarts(string text)
            {
                var starts = new List<int> { 0 };
                for (int i = 0; i < text.Length; i++)
                {
                    char c = text[i];
                    if (c == '\r')
                    {
                        if (i + 1 < text.Length && text[i + 1] == '\n')
                            i++;
                        starts.Add(i + 1);
                    }
                    else if (c == '\n' || c == '\u0085' || c == '\u2028' || c == '\u2029')
                    {
                        starts.Add(i + 1);
                    }
                }
                return starts;
            }

            private static IList<IToken> Lex(string text, string fileName, XSharpParseOptions options)
            {
                XSharp.Parser.VsParser.Lex(text, fileName, options, new NullErrorListener(), out ITokenStream stream, out _);
                return ((BufferedTokenStream)stream).GetTokens();
            }

            private sealed class NullErrorListener : XSharp.Parser.VsParser.IErrorListener
            {
                public void ReportError(string fileName, LinePositionSpan span, string errorCode, string message, object[] args) { }
                public void ReportWarning(string fileName, LinePositionSpan span, string errorCode, string message, object[] args) { }
            }
        }
    }
}
