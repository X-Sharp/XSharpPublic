//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService.Colorizer;
using XSharp.Syntax.Ide;
using XSharpModel;
using Xunit;

namespace XSharp.LanguageService.Tests
{
    /// <summary>
    /// The consumer cores on both token sources over a corpus.
    /// Runs only with XS_TOKENSEAM_LIST (a list of "XSharp.Syntax.Diff --write-lists": "&lt;dialect&gt;TAB&lt;path&gt;[TAB option
    /// values]") and XS_TOKENSEAM_OUT (the output directory) set; returns at once otherwise. Optional: XS_TOKENSEAM_ROOT (the
    /// directory relative list paths are resolved against, default the current directory) and XS_TOKENSEAM_SCOPE (the list's
    /// scope.tsv: an unexplained difference in a foreign-dialect file is out-of-scope-dialect).
    /// <para>Per file 20 positions (Random(20261105) per file, the even ones moved to their line start); at each the results of
    /// every core on the old source (the whole-file VSParser lex, LexText the lex of the line alone) and on the new source (the
    /// tree's token view): CaseEdits (of LexLine; UDC keyword case on and off, a word-list difference of the two lexes alone is
    /// udc-wordlist:lexline, counted per direction), CanChangeLine, MultiLineCommentStart, IdentifierAt, EntityImplements,
    /// AddProximityExpressions, GetTokenList, GetTokensUnderCursor, GetTokenListBeforeCaret, IsFirstTokenOfStatement and
    /// UdcSymbol; LineKeywords once per file over every line. A difference gets the cause of area lines of the colorseam
    /// (XSharp.Syntax.Color.ColorSeam, the rules re-implemented here): of the differing token pairs where the results are token
    /// lists that pair up, else of the lines the core read; a difference whose lines are equal is other. A line the new path
    /// leaves alone (LexLine null on a non-code line) is a context fix. Counts only, labels by list index:
    /// tokenseam-consumers.tsv (consumer, cause, count) and tokenseam-consumers-details.tsv (index, consumer, cause, line,
    /// position). Asserts other = 0.</para>
    /// </summary>
    [Collection("KeywordCaseStatic")]
    public class TokenSeamCorpusTests
    {
        private const int Seed = 20261105;
        private const int PositionsPerFile = 20;

        private const string Equal = "equal";
        private const string Other = "other";
        private const string UdcWordList = "udc-wordlist";
        private const string UdcWordListLexLine = "udc-wordlist:lexline";
        private const string VsParserKeyword = "vsparser-keyword";
        private const string OldColumnQuirk = "old-column-quirk";
        private const string DirectivePieces = "directive-pieces";
        private const string LexerTextCause = "lexer-text";
        private const string OldLineQuirk = "old-line-quirk";
        private const string CtrlZEof = "ctrl-z-eof";
        private const string OutOfScopeDialect = "out-of-scope-dialect";
        private const string UdcLocation = "udc-location (B5, counted)";

        private static readonly HashSet<int> s_vsParserKeywords = new HashSet<int>
        {
            XSharpLexer.ENDDEFINE, XSharpLexer.ENDFUNC, XSharpLexer.ENDPROC, XSharpLexer.ENDFOR, XSharpLexer.ENDSEQUENCE,
            XSharpLexer.SCAN, XSharpLexer.ENDSCAN, XSharpLexer.ENDTRY, XSharpLexer.ENDWITH, XSharpLexer.EACH,
        };

        [Fact]
        public void ConsumersEqual_OnList()
        {
            var listFile = Environment.GetEnvironmentVariable("XS_TOKENSEAM_LIST");
            var outDir = Environment.GetEnvironmentVariable("XS_TOKENSEAM_OUT");
            if (string.IsNullOrEmpty(listFile) || string.IsNullOrEmpty(outDir))
                return;
            var root = Environment.GetEnvironmentVariable("XS_TOKENSEAM_ROOT");
            if (string.IsNullOrEmpty(root))
                root = Environment.CurrentDirectory;
            var scopes = new Dictionary<string, string>(StringComparer.OrdinalIgnoreCase);
            var scopeFile = Environment.GetEnvironmentVariable("XS_TOKENSEAM_SCOPE");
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
            var tsv = new StringBuilder("consumer\tcause\tcount\r\n");
            foreach (var pair in run.Counts)
                tsv.Append(pair.Key.Consumer).Append('\t').Append(pair.Key.Cause).Append('\t').Append(pair.Value.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
            tsv.Append("files\t\t").Append(run.Files.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
            tsv.Append("positions\t\t").Append(run.Positions.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
            File.WriteAllText(Path.Combine(outDir, "tokenseam-consumers.tsv"), tsv.ToString(), new UTF8Encoding(false));
            File.WriteAllText(Path.Combine(outDir, "tokenseam-consumers-details.tsv"),
                "index\tconsumer\tcause\tline\tposition\r\n" + run.Details.ToString(), new UTF8Encoding(false));
            int other = run.Counts.Where(p => p.Key.Cause == Other).Sum(p => p.Value);
            Assert.True(other == 0, other + " consumer differences with cause other; " + Path.Combine(outDir, "tokenseam-consumers-details.tsv"));
        }

        /// <summary>The counts of one run.</summary>
        private sealed class Run
        {
            internal SortedDictionary<(string Consumer, string Cause), int> Counts { get; } = new SortedDictionary<(string Consumer, string Cause), int>();
            internal StringBuilder Details { get; } = new StringBuilder();
            internal int Files { get; private set; }
            internal int Positions { get; private set; }

            private int _index;
            private bool _foreign;
            private LexerTokenSource _old;
            private TreeTokenSource _tree;
            private string _text;
            private IList<IToken> _oldTokens;
            private Dictionary<int, List<IToken>> _realLines;

            private void Count(string consumer, string cause, int line, int position)
            {
                if (cause == Other && _foreign)
                    cause = OutOfScopeDialect;
                Counts[(consumer, cause)] = Counts.TryGetValue((consumer, cause), out int n) ? n + 1 : 1;
                if (cause != Equal)
                {
                    Details.Append(_index.ToString(CultureInfo.InvariantCulture)).Append('\t').Append(consumer).Append('\t').Append(cause)
                        .Append('\t').Append((line + 1).ToString(CultureInfo.InvariantCulture)).Append('\t')
                        .Append(position.ToString(CultureInfo.InvariantCulture)).Append("\r\n");
                }
            }

            internal void File(int index, string text, string fullPath, string dialect, string[] values, bool foreign)
            {
                _index = index;
                _foreign = foreign;
                _text = text;
                Files++;
                var options = XSharpParseOptions.FromVsValues(values.ToList());
                _oldTokens = Lex(text, fullPath, options);
                _realLines = null;
                _old = new LexerTokenSource(_oldTokens, text, 1,
                    (lineText, lineStart, line) => LexAlone(lineText, fullPath, options, lineStart, line));
                IdeTokenView view = null;
                UdcDocumentRules rules = null;
                try
                {
                    var result = XsIdeDocument.Parse(text, new IdeParseOptions { Dialect = dialect, VsValues = values, SourcePath = fullPath }).Current;
                    view = result.Tokens;
                    // as the classifier installs it: the document's UDC rules (its path fullPath), built here
                    rules = UdcDocumentRules.Of(result);
                    rules?.EnsureBuilt();
                }
                catch (Exception)
                {
                    view = null;
                }
                if (view == null)
                {
                    Count("parse", Other, 0, 0);
                    return;
                }
                // as the classifier installs it once the rules are built: the matcher view (colors, line tokens,
                // rule locations), and the document's UDC rules mark the UDC keywords of a line lexed alone
                _tree = new TreeTokenSource(rules != null ? view.WithUdcRules(rules) : view, text, 1, rules);
                if (_old.LineCount != _tree.LineCount)
                {
                    Count("parse", Other, 0, 0);
                    return;
                }
                LineKeywords();
                var random = new Random(Seed);
                for (int n = 0; n < PositionsPerFile; n++)
                {
                    int position = random.Next(text.Length + 1);
                    int line = _old.LineOf(position);
                    if (n % 2 == 0)
                        position = _old.LineStart(line);
                    Positions++;
                    AtPosition(line, position);
                }
            }

            // ---- the consumers --------------------------------------------------------------------------------------------

            private void LineKeywords()
            {
                var oldKeywords = LineTokenConsumers.LineKeywords(_old).ToDictionary(k => k.Line, k => k.Keyword);
                var newKeywords = LineTokenConsumers.LineKeywords(_tree).ToDictionary(k => k.Line, k => k.Keyword);
                foreach (var line in oldKeywords.Keys.Union(newKeywords.Keys).OrderBy(l => l))
                {
                    bool same = oldKeywords.TryGetValue(line, out var a) && newKeywords.TryGetValue(line, out var b) && a.Equals(b);
                    Count("LineKeywords", same ? Equal : LinesCause(line, line), line, _old.LineStart(line));
                }
            }

            private void AtPosition(int line, int position)
            {
                int last = Math.Min(line + 2, _old.LineCount - 1);
                int joinedLast = JoinedLast(line);

                // group 1a: the formatter's case edits of the line lexed alone, and CanChangeLine
                var oldAlone = _old.LexLine(line);
                var newAlone = _tree.LexLine(line);
                // keyword case and identifier case on; UDC keyword case on, and off (its default)
                foreach (bool udcCase in new[] { true, false })
                {
                    string consumer = udcCase ? "CaseEdits" : "CaseEdits (UDC keyword case off)";
                    var oldEdits = Edits(oldAlone, udcCase);
                    var newEdits = newAlone == null ? "" : Edits(newAlone, udcCase);
                    string cause;
                    if (oldEdits == newEdits)
                        cause = Equal;
                    else if (newAlone == null)
                        cause = ContextFix(line);
                    else
                        cause = PairCause(WithoutEnd(oldAlone), WithoutEnd(newAlone), false) ?? Other;
                    // the word list of the tree's lex of the line alone (LexLine), counted apart per direction
                    if (cause == UdcWordList)
                    {
                        cause = UdcWordListLexLine;
                        bool newMarks = newAlone.Any(n => n.Type == XSharpLexer.UDC_KEYWORD
                            && oldAlone.Any(o => o.StartIndex == n.StartIndex && o.Type != XSharpLexer.UDC_KEYWORD));
                        Count(consumer + (newMarks ? " (udc-wordlist:lexline, the tree's lex marks a word, the old does not)"
                            : " (udc-wordlist:lexline, the old lex marks a word, the tree's does not)"), UdcWordListLexLine, line, position);
                    }
                    Count(consumer, cause, line, position);
                }
                Compare("CanChangeLine", LineTokenConsumers.CanChangeLine(_old.LineTokens(line, false)).ToString(),
                    LineTokenConsumers.CanChangeLine(_tree.LineTokens(line, false)).ToString(), line, line, position);

                // group 1b
                Compare("MultiLineCommentStart", ShowOne(MultiLineCommentStart(_old, line)), ShowOne(MultiLineCommentStart(_tree, line)),
                    0, line, position);
                Compare("IdentifierAt", ShowOne(LineTokenConsumers.IdentifierAt(_old.LineTokens(line, true), position)),
                    ShowOne(LineTokenConsumers.IdentifierAt(_tree.LineTokens(line, true), position)), line, joinedLast, position);
                Compare("EntityImplements", LineTokenConsumers.EntityImplements(_old, line, l => ColorCore.FlagsOf(_old, l)).ToString(),
                    LineTokenConsumers.EntityImplements(_tree, line, l => ColorCore.FlagsOf(_tree, l)).ToString(), line, joinedLast, position);
                Compare("ProximityExpressions", Proximity(_old, line, last - line + 1), Proximity(_tree, line, last - line + 1),
                    line, JoinedLast(last), position);

                // group 2a: the tokenizer (the old path's shared tokens are restored after each call: the calls mutate them)
                TokenList("GetTokenList", line, position, joinedLast,
                    s => TokenListCore.GetTokenList(s, line, position, false, out var state).Concat(new[] { StateToken(state) }).ToList());
                TokenList("GetTokensUnderCursor", line, position, joinedLast,
                    s => TokenListCore.GetTokensUnderCursor(s, line, position, false, out var state).Concat(new[] { StateToken(state) }).ToList());
                TokenList("GetTokenListBeforeCaret", line, position, joinedLast,
                    s => TokenListCore.GetTokenListBeforeCaret(s, line, position, false, out var state).Concat(new[] { StateToken(state) }).ToList());

                // group 2b: the lookup's first-token test and the UDC symbol
                Compare("IsFirstTokenOfStatement", FirstTokenAnswers(_old, line), FirstTokenAnswers(_tree, line), line, joinedLast, position);
                var oldLine = _old.LineTokens(line, false);
                var newLine = _tree.LineTokens(line, false);
                // The symbol of a new UDC keyword equals the old token's at the same start (kind, file, start
                // line and column, name); a new keyword without a rule location where the old one has one stays the named udc-location cause
                foreach (var token in newLine.Where(t => t.Type == XSharpLexer.UDC_KEYWORD))
                {
                    var newToken = (XSharpToken)token;
                    var oldToken = oldLine.FirstOrDefault(t => t.StartIndex == token.StartIndex) as XSharpToken;
                    string newSymbol = ShowSymbol(XSharpLookup.UdcSymbol(newToken));
                    string oldSymbol = oldToken == null ? null : ShowSymbol(XSharpLookup.UdcSymbol(oldToken));
                    string cause = newSymbol == oldSymbol ? Equal
                        : newToken.UDCLocation == null && oldToken?.UDCLocation != null ? UdcLocation : Other;
                    Count("UdcSymbol", cause, line, token.StartIndex);
                }
            }

            /// <summary>A symbol of XSharpLookup.UdcSymbol as UdcLookupTests compares it (kind, file, start line and column, name).</summary>
            private static string ShowSymbol(IXSymbol symbol)
                => symbol is XSourceMemberSymbol s
                    ? s.Kind + "|" + s.File.FullPath + "|" + s.Range.StartLine + "|" + s.Range.StartColumn + "|" + s.Name
                    : symbol?.GetType().Name + "|" + symbol?.Kind + "|" + symbol?.Name;

            private void Compare(string consumer, string oldResult, string newResult, int firstLine, int lastLine, int position)
            {
                Count(consumer, oldResult == newResult ? Equal : LinesCause(firstLine, lastLine), Math.Max(firstLine, _old.LineOf(position)), position);
            }

            private void TokenList(string consumer, int line, int position, int joinedLast, Func<IXsTokenSource, IList<IToken>> core)
            {
                var shared = _old.LineTokens(line, true);
                var saved = shared.Select(t => (t.Type, t.Text)).ToList();
                IList<IToken> oldResult, newResult;
                try
                {
                    oldResult = Safe(() => core(_old));
                    newResult = Safe(() => core(_tree));
                    string cause;
                    if (Show(oldResult) == Show(newResult))
                        cause = Equal;
                    else
                    {
                        // the tokens without the completion state (the last item): a pair cause only for differing tokens; a
                        // difference of the state alone (or of unpaired lists) gets the cause of the lines the core read
                        var oldTokens = oldResult.Take(oldResult.Count - 1).ToList();
                        var newTokens = newResult.Take(newResult.Count - 1).ToList();
                        cause = (Show(oldTokens) == Show(newTokens) ? null : PairCause(oldTokens, newTokens, true)) ?? LinesCause(line, joinedLast);
                    }
                    Count(consumer, cause, line, position);
                }
                finally
                {
                    for (int i = 0; i < shared.Count; i++)
                    {
                        var t = (XSharpToken)shared[i];
                        t.Type = saved[i].Type;
                        t.Text = saved[i].Text;
                    }
                }
            }

            private static IList<IToken> Safe(Func<IList<IToken>> call)
            {
                try
                {
                    return call();
                }
                catch (Exception e)
                {
                    return new List<IToken> { new CommonToken(XSharpLexer.Eof, "throws " + e.GetType().Name) };
                }
            }

            /// <summary>A lex of a line alone without the zero width EOS and EOF at its end: the old lexer ends its lex of the line
            /// text with them, the tree's lex of the line (IdeTokenView.LexLine) does not (for the cause only; the edits are
            /// compared in full).</summary>
            private static IList<IToken> WithoutEnd(IList<IToken> tokens)
            {
                var result = tokens.ToList();
                while (result.Count > 0 && result[result.Count - 1].StopIndex < result[result.Count - 1].StartIndex
                    && (result[result.Count - 1].Type == XSharpLexer.EOS || result[result.Count - 1].Type == XSharpLexer.Eof))
                {
                    result.RemoveAt(result.Count - 1);
                }
                return result;
            }

            private static IToken StateToken(CompletionState state) => new CommonToken(XSharpLexer.Eof, "state " + state);

            private static string Edits(IList<IToken> lineTokens, bool udcKeywordCase)
            {
                var edits = LineTokenConsumers.CaseEdits(lineTokens, k => k.ToUpperInvariant(), true, udcKeywordCase, true, id => id.ToLowerInvariant());
                return string.Join(";", edits.Select(e => e.Start + "," + e.Length + "," + e.Text));
            }

            private static IToken MultiLineCommentStart(IXsTokenSource s, int line)
                => LineTokenConsumers.MultiLineCommentStart(s, line, l => ColorCore.FlagsOf(s, l).HasFlag(LineFlags.MultiLineComments));

            private static string Proximity(IXsTokenSource s, int line, int count)
            {
                var list = new List<string>();
                try
                {
                    LineTokenConsumers.AddProximityExpressions(s, line, count, name => name, list);
                }
                catch (Exception e)
                {
                    list.Add("throws " + e.GetType().Name);
                }
                return string.Join("\n", list);
            }

            /// <summary>IsFirstTokenOfStatement of the first and the second default channel token of the line (as the source hands
            /// them out in a separate call).</summary>
            private static string FirstTokenAnswers(IXsTokenSource s, int line)
            {
                var tokens = s.LineTokens(line, true).Where(t => t.Channel == XSharpLexer.DefaultTokenChannel).Take(2).ToList();
                return string.Join(",", tokens.Select(t => XSharpLookup.IsFirstTokenOfStatement(s, t).ToString()));
            }

            // ---- the causes (area lines of the colorseam) -----------------------------------------------------------------

            /// <summary>The cause of the lines <paramref name="first"/>..<paramref name="last"/>: other when one of them is unexplained
            /// or none differs (the consumer differs on equal lines), else the first explained cause.</summary>
            private string LinesCause(int first, int last)
            {
                string found = null;
                for (int line = Math.Max(first, 0); line <= last && line < _old.LineCount; line++)
                {
                    var cause = LineCause(line);
                    if (cause == null)
                        continue;
                    if (cause == Other)
                        return Other;
                    found = found ?? cause;
                }
                return found ?? Other;
            }

            /// <summary>Area lines of one line: null when the IToken lines are equal.</summary>
            private string LineCause(int line)
            {
                var a = _old.LineTokens(line, false);
                var b = _tree.LineTokens(line, false);
                if (Show(a) == Show(b))
                    return null;
                var whole = WholeLineCause(line, a, b);
                if (whole != null)
                    return whole;
                if (!PairUp(a, b))
                {
                    bool directive = a.Concat(b).Any(t => t.Channel == XSharpLexer.PREPROCESSORCHANNEL || t.Channel == XSharpLexer.DEFOUTCHANNEL);
                    return directive && SameCharacters(a, b) ? DirectivePieces : Other;
                }
                return PairCause(a, b, true) ?? Other;
            }

            /// <summary>ColorSeam.LineCauseOf: the whole-line cause (old-line-quirk, ctrl-z-eof) of a differing line, else null.</summary>
            private string WholeLineCause(int line, IList<IToken> a, IList<IToken> b)
            {
                var realLine = RealLine(line);
                bool misgrouped = a.Any(t => _old.LineOf(t.StartIndex) != line) || realLine.Any(t => t.Line != line + 1);
                if (misgrouped && RegroupedEqual(line, realLine, b))
                    return OldLineQuirk;
                if (a.Count == 1 && a[0].Type == XSharpLexer.Eof && a[0].StartIndex < _text.Length && _text[a[0].StartIndex] == '\u001A'
                    && _text.Substring(a[0].StartIndex + 1).All(char.IsWhiteSpace)
                    && b.All(t => t.Type == XSharpLexer.Eof || t.Channel == XSharpLexer.Hidden))
                {
                    return CtrlZEof;
                }
                return null;
            }

            /// <summary>ColorSeam.RegroupedEqual: the old tokens that really start on the line pair up with the tree's, every
            /// pair equal but Line or explained with Line not compared, and the tree's Line is the real one.</summary>
            private bool RegroupedEqual(int line, IList<IToken> regrouped, IList<IToken> b)
            {
                if (!PairUp(regrouped, b))
                    return false;
                for (int i = 0; i < regrouped.Count; i++)
                {
                    if (b[i].Line != line + 1)
                        return false;
                    if (Show(regrouped[i], false) == Show(b[i], false) && regrouped[i].Column == b[i].Column)
                        continue;
                    if (TokenCause(regrouped[i], b[i], true, false, regrouped) == null)
                        return false;
                }
                return true;
            }

            /// <summary>The old whole-file tokens that start on <paramref name="line"/>, in text order (grouped on first use).</summary>
            private IList<IToken> RealLine(int line)
            {
                if (_realLines == null)
                {
                    _realLines = new Dictionary<int, List<IToken>>();
                    foreach (var t in _oldTokens)
                    {
                        int l = _old.LineOf(t.StartIndex);
                        if (!_realLines.TryGetValue(l, out var list))
                            _realLines[l] = list = new List<IToken>();
                        list.Add(t);
                    }
                }
                return _realLines.TryGetValue(line, out var tokens) ? tokens : new List<IToken>();
            }

            /// <summary>The whole-line cause (old-line-quirk, ctrl-z-eof) of the line a token starts on, null when it has none.</summary>
            private string WholeLineCauseOf(IToken t)
            {
                int line = _old.LineOf(t.StartIndex);
                var a = _old.LineTokens(line, false);
                var b = _tree.LineTokens(line, false);
                return Show(a) == Show(b) ? null : WholeLineCause(line, a, b);
            }

            /// <summary>When the lists pair up: the first cause of the differing pairs, other when one is unexplained; null when
            /// they do not pair up. With <paramref name="lineColumn"/> (tokens of the sources' lines), a differing pair on a line
            /// with a whole-line cause gets that cause.</summary>
            private string PairCause(IList<IToken> a, IList<IToken> b, bool lineColumn)
            {
                if (!PairUp(a, b))
                    return null;
                string found = null;
                for (int i = 0; i < a.Count; i++)
                {
                    if (Show(a[i], lineColumn) == Show(b[i], lineColumn))
                        continue;
                    var cause = (lineColumn ? WholeLineCauseOf(b[i]) : null) ?? TokenCause(a[i], b[i], lineColumn) ?? Other;
                    if (cause == Other)
                        return Other;
                    found = found ?? cause;
                }
                return found;
            }

            /// <summary>ColorSeam.TokenCause: the cause of a differing pair with the same StartIndex and StopIndex, null when
            /// unexplained. Without <paramref name="lineColumn"/> (two lexes of a line alone) Line and Column are not compared.</summary>
            private string TokenCause(IToken o, IToken n, bool lineColumn, bool compareLine = true, IList<IToken> lineTokens = null)
            {
                string columnCause = null;
                // every member of R2 on every token, EOF included (as ColorSeam.TokenCause)
                if (lineColumn && o.Column != n.Column)
                {
                    int line = _old.LineOf(o.StartIndex);
                    int lineStart = _old.LineStart(line);
                    bool treeRight = n.Column == n.StartIndex - lineStart;
                    bool afterMultiLine = _old.TokenAt(lineStart).Start < lineStart;
                    if (!treeRight || !(afterMultiLine || AfterSemicolon(lineTokens ?? _old.LineTokens(line, false), o.StartIndex)))
                        return null;
                    columnCause = OldColumnQuirk;
                }
                if ((lineColumn && compareLine && o.Line != n.Line) || o.Channel != n.Channel)
                    return null;
                if (o.Text != n.Text)
                    return o.Type == n.Type && o.Text == LexerText(n.Type, n.Text) ? LexerTextCause : null;
                bool oldUdc = o.Type == XSharpLexer.UDC_KEYWORD;
                bool newUdc = n.Type == XSharpLexer.UDC_KEYWORD;
                if (oldUdc != newUdc)
                    return (oldUdc ? OriginalType(o) == n.Type : OriginalType(n) == o.Type) ? UdcWordList : null;
                if (o.Type != n.Type)
                    return !oldUdc && s_vsParserKeywords.Contains(o.Type) && n.Type == XSharpLexer.ID ? VsParserKeyword : null;
                if (oldUdc && OriginalType(o) != OriginalType(n))
                    return null;
                return columnCause;
            }

            private static bool AfterSemicolon(IList<IToken> lineTokens, int start)
            {
                foreach (var t in lineTokens)
                {
                    if (t.StartIndex >= start)
                        return false;
                    if (t.Text != null && t.Text.StartsWith(";", StringComparison.Ordinal))
                        return true;
                }
                return false;
            }

            private string ContextFix(int line)
            {
                var pieces = _tree.TokensOnLine(line, false);
                if (pieces.Any(p => p.Role == XsTokenRole.Excluded))
                    return "context-fix:excluded";
                if (pieces.Any(p => p.Kind == XSharpLexer.TEXT_STRING_CONST))
                    return "context-fix:text";
                if (pieces.Any(p => p.Role == XsTokenRole.Comment || p.Role == XsTokenRole.DocComment))
                    return "context-fix:comment";
                return "context-fix:directive";
            }

            /// <summary>The last line of the statement that starts at <paramref name="line"/> (the old line flags' IsContinued).</summary>
            private int JoinedLast(int line)
            {
                int last = line;
                while (last + 1 < _old.LineCount && ColorCore.FlagsOf(_old, last + 1).HasFlag(LineFlags.IsContinued))
                    last++;
                return last;
            }

            private static bool PairUp(IList<IToken> a, IList<IToken> b)
            {
                if (a.Count != b.Count)
                    return false;
                for (int i = 0; i < a.Count; i++)
                {
                    if (a[i].StartIndex != b[i].StartIndex || a[i].StopIndex != b[i].StopIndex)
                        return false;
                }
                return true;
            }

            private static bool SameCharacters(IList<IToken> a, IList<IToken> b)
            {
                var map = new Dictionary<int, (int Type, int Channel)>();
                foreach (var t in a)
                {
                    for (int c = t.StartIndex; c <= t.StopIndex; c++)
                        map[c] = (t.Type, t.Channel);
                }
                int covered = 0;
                foreach (var t in b)
                {
                    for (int c = t.StartIndex; c <= t.StopIndex; c++)
                    {
                        if (!map.TryGetValue(c, out var tc) || tc.Type != t.Type || tc.Channel != t.Channel)
                            return false;
                        covered++;
                    }
                }
                return covered == map.Count;
            }

            private static int OriginalType(IToken t) => t is XSharpToken xt && xt.Original != null ? xt.Original.Type : t.Type;

            /// <summary>ColorSeam.ContinuationEnd: the end of a FoxPro ";" continuation inside a string, else -1.</summary>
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

            /// <summary>ColorSeam.LexerText: the old lexer's text of a token whose source text is <paramref name="text"/>.</summary>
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

            // ---- the members (SeamFixtures.AssertSameTokens) --------------------------------------------------------------

            private static string Show(IList<IToken> tokens) => string.Join(" ", tokens.Select(t => Show(t, true)));

            private static string ShowOne(IToken t) => t == null ? "null" : Show(t, true);

            private static string Show(IToken t, bool lineColumn)
                => "[" + t.Text + "|" + t.Type + "|" + t.StartIndex + ".." + t.StopIndex + (lineColumn ? "|L" + t.Line + "C" + t.Column : "")
                    + "|ch" + t.Channel + (t.Type == XSharpLexer.UDC_KEYWORD ? "|o" + OriginalType(t) : "") + "]";

            // ---- the old lexer ----------------------------------------------------------------------------------------------

            private static IList<IToken> Lex(string text, string fileName, XSharpParseOptions options)
            {
                XSharp.Parser.VsParser.Lex(text, fileName, options, new NullErrorListener(), out ITokenStream stream, out _);
                return ((BufferedTokenStream)stream).GetTokens();
            }

            /// <summary>XDocument.LexLineAlone: indexes moved by the line start, Line the 0 based line.</summary>
            private static IList<IToken> LexAlone(string lineText, string fileName, XSharpParseOptions options, int lineStart, int line)
            {
                var tokens = new List<IToken>(Lex(lineText, fileName, options));
                foreach (var token in tokens)
                {
                    if (token is XSharpToken xt)
                    {
                        xt.StartIndex += lineStart;
                        xt.StopIndex += lineStart;
                        xt.Line = line;
                    }
                }
                return tokens;
            }

            private sealed class NullErrorListener : XSharp.Parser.VsParser.IErrorListener
            {
                public void ReportError(string fileName, LinePositionSpan span, string errorCode, string message, object[] args) { }
                public void ReportWarning(string fileName, LinePositionSpan span, string errorCode, string message, object[] args) { }
            }
        }
    }
}
