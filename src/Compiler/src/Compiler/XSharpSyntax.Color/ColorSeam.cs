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
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.LanguageService;
using XSharp.LanguageService.Colorizer;
using XSharp.Syntax.Ide;

namespace XSharp.Syntax.Color
{
    /// <summary>The comparison of one file (see <see cref="ColorSeam"/>).</summary>
    public sealed class ColorSeamFile
    {
        /// <summary>The path of the list line, or its index (counts-only mode).</summary>
        public string Label { get; internal set; }
        /// <summary>The scope class of the file (the diff runner's: in-scope, foreign-dialect, invalid-code; empty without a scope file).</summary>
        public string Scope { get; internal set; }
        public int Lines { get; internal set; }
        /// <summary>The new parse failed (no tree, so no token view): the editor colors this version from the old lexer.</summary>
        public string NewCrash { get; internal set; }
        public bool ColorsEqual { get; internal set; }
        public bool FlagsEqual { get; internal set; }
        public bool RegionsEqual { get; internal set; }
        /// <summary>The line tokens of every line are equal (area lines, context fixes not counted).</summary>
        public bool LinesEqual { get; internal set; }
        /// <summary>
        /// UDC keywords whose old token has a rule location (UDCLocation) and whose new token has none (B5, lifted:
        /// since area lines compares the rule location too, so such a pair is also a difference of area lines).
        /// </summary>
        public int UdcLocationOnlyOld { get; internal set; }
        /// <summary>
        /// <c>lexline.file-rules</c> (counted): on the code lines, the lex of
        /// the line alone by the old lexer (the standard header's rules only) against the tree's LexLine (the matcher with the
        /// rules above the line): token pairs whose UDC marking or rule differs, where the old lex agrees with the match of the
        /// line against the header's rules alone (the rule state above the first line) and the new mark's rule names a file other
        /// than the standard header layer's (or the full match leaves the token unmarked).
        /// </summary>
        public int LexLineFileRules { get; internal set; }
        /// <summary><c>lexline.other</c> (target 0): the two lexes alone of a code line differ otherwise (type, channel,
        /// spans, or a UDC marking the header's rules do not explain).</summary>
        public int LexLineOther { get; internal set; }
        /// <summary>
        /// Class <c>udc-tree-matcher</c> (counted per line): lines where the tree's UdcStatement
        /// decision (the parser's, from the rule set) and the matcher view disagree (IdeTokenView.UdcAgreement), split into
        /// <c>tree-only.invalid-code</c> (a TreeOnly line whose statement's lines hold a parse diagnostic other than XS9002),
        /// <c>matcher-only.keyword-first</c> (a MatcherOnly line whose first code piece is a hard keyword, L5) and
        /// <c>udc-tree-matcher.other</c> (every other disagreement; target 0).
        /// </summary>
        public int UdcTreeOnlyInvalidCode { get; internal set; }
        public int UdcMatcherOnlyKeywordFirst { get; internal set; }
        public int UdcTreeMatcherOther { get; internal set; }
        /// <summary>Non-code lines of the tree where the old lexer's lex of the line alone differs (the fixes, per
        /// <see cref="ColorSeam.ContextFixes"/>; not failures).</summary>
        internal Dictionary<string, int> ContextFixCounts { get; } = new Dictionary<string, int>();

        public int ContextFix(string kind) => ContextFixCounts.TryGetValue(kind, out int n) ? n : 0;

        /// <summary>The old path's fused pass (ClassifyAll, which the classifier uses) equals the per-line methods on the old source.</summary>
        public bool OldSelfCheck { get; internal set; }

        /// <summary>Area udc: the statements the matcher matched, its marks and the old UDC keywords of the file.</summary>
        public int UdcStatements { get; internal set; }
        public int UdcMatches { get; internal set; }
        public int UdcOldMarks { get; internal set; }
        /// <summary>Area udc: the time of UdcDocumentRules.EnsureBuilt for the file (-1 when it did not run).</summary>
        public double UdcBuildMs { get; internal set; } = -1;
        /// <summary>Area udc: EnsureBuilt built the file layer (false: the rule set was cached).</summary>
        public bool UdcBuilt { get; internal set; }
        /// <summary>Area udc: EnsureBuilt built the header layer too (<see cref="UdcBuildMs"/> holds both layers).</summary>
        public bool UdcHeaderBuilt { get; internal set; }
        /// <summary>The differences per area (<see cref="ColorSeam.Areas"/>) and cause (<see cref="ColorSeam.Causes"/>).</summary>
        internal Dictionary<(string Area, string Cause), int> Counts { get; } = new Dictionary<(string Area, string Cause), int>();
        internal List<string> CauseLines { get; } = new List<string>();

        public int Count(string area, string cause) => Counts.TryGetValue((area, cause), out int n) ? n : 0;

        /// <summary>The differences of <paramref name="cause"/> over all areas.</summary>
        public int Count(string cause) => ColorSeam.Areas.Sum(a => Count(a, cause));

        internal void Add(string area, string cause) => Counts[(area, cause)] = Count(area, cause) + 1;
    }

    /// <summary>
    /// The color seam: per file, old = the VSParser tokens (SourceWalker.Lex, as the
    /// classifier lexes) → LexerTokenSource → ColorCore; new = IdeParseResult.Tokens (IdeTokenView) → TreeTokenSource → ColorCore.
    /// Both sides use the SAME per-line entry points of the core (ColorsOnLines over all lines, FlagsOf for every line
    /// 0..LineCount, LexerRegions with isFoxPro and disableRegions false); that the per-line methods equal the classifier's
    /// fused old-path pass (ClassifyAll) is checked on the old source of every file (<see cref="ColorSeamFile.OldSelfCheck"/>).
    /// <para>What is compared (the two sources split directive and excluded lines into different numbers of pieces,
    /// so nothing is compared by piece or span count):</para>
    /// <list type="bullet">
    /// <item>colors: the color of every character (XsColorKind, None where no span is). A differing span is a maximal run of
    /// differing characters that lie in the same old piece and the same new piece (TokenAt of each side);</item>
    /// <item>line flags: the final lexical flags of every line 0..LineCount (FlagsOf; the line LineCount holds a flag that a
    /// continuation or TEXT block on the last line sets on the line after it);</item>
    /// <item>lexer regions: the (Start, Length, IsStart) lists; a differing region is an entry of one list that the other list
    /// lacks (as a multiset; the order is checked by <see cref="ColorSeamFile.RegionsEqual"/>).</item>
    /// </list>
    /// <para>Causes (kept tight on purpose: a loose rule would hide real defects). One rule, <see cref="CauseOf"/>, decides for a
    /// pair of pieces (old, new) with the same start, length and role Code on both sides:</para>
    /// <list type="bullet">
    /// <item><c>udc-wordlist</c>: exactly one of them is a UDC keyword (old UDC_KEYWORD where the view has none, or the reverse)
    /// and the other one has the kind of a word (identifier or keyword: the plain word the list missed or added);</item>
    /// <item><c>vsparser-keyword</c>: the old piece is one of the keywords the VSParser build of the lexer knows in
    /// every dialect (ENDDEFINE, ENDFUNC, ENDPROC, ENDFOR, ENDSEQUENCE, SCAN, ENDSCAN, ENDTRY, ENDWITH, EACH; XSharpLexerCode
    /// #if VSPARSER) and the new piece is an identifier;</item>
    /// <item>any other differing pair is unexplained.</item>
    /// </list>
    /// A color span gets the cause of its pair. A flag line gets one when the pieces of the line and of the line before it
    /// (FlagsOf reads both) pair up one to one, every pair is equal or explained, and at least one is explained (the cause of
    /// the first explained pair); a region the same over the pieces that intersect its span on either side. Everything else,
    /// and a failed new parse, is <c>other</c> — except in a foreign-dialect file (the comparison is judged on Core/VO files;
    /// in VS those files never take the new path), where it is <c>out-of-scope-dialect</c>, which counts neither as other nor
    /// for the exit code.
    /// <para>Area <c>lines</c>: per line 0..LineCount-1 the IToken lines of the
    /// consumers, LexerTokenSource.LineTokens(line, false) against TreeTokenSource.LineTokens(line, false), with the members of
    /// the test helper SeamFixtures.AssertSameTokens (Type, Text, StartIndex, StopIndex, Line, Column, Channel, and
    /// Original.Type of a UDC_KEYWORD; re-implemented here). Where both lines pair up token by token (same count,
    /// same StartIndex and StopIndex), one count per differing pair, by <see cref="TokenCause"/>: <c>udc-wordlist</c> (one of
    /// them is UDC_KEYWORD and the other has that keyword's Original type), <c>vsparser-keyword</c> (as above),
    /// <c>old-column-quirk</c> (only Column differs, the tree's is the real one, and the old token is on the line behind a
    /// token over several lines or behind a ";" of the line, a separator or continuation: the old lexer's column bookkeeping),
    /// <c>lexer-text</c> (only Text differs, and the old Text is the old lexer's rewrite of the tree's source text: '_'
    /// digit separators removed, a doubled quote in a string read as one), else other. Whole lines
    /// first: <c>old-line-quirk</c> (the old lexer's Line of a token is not the line it starts on, after a string with a
    /// FoxPro ";" continuation, and the old tokens regrouped by their real line equal the tree's in every member but Line) and
    /// <c>ctrl-z-eof</c> (the old line is its EOF at a Ctrl-Z character followed by whitespace only). Where they
    /// do not pair up, one count per line: <c>directive-pieces</c> (a line with a preprocessor or excluded token
    /// whose characters have the same type and channel on both sides) or other. Not causes, counted per file: UDC keywords whose
    /// old token has a rule location and the new one none (B5), and per non-code line of the tree (IsNonCodeLine) whose lex
    /// alone by the old lexer (today's new path without the fix) differs from the tree in type, channel or span, the context
    /// fix (<see cref="ContextFixes"/>). On the code lines, the two lexes of the line alone (the old lexer's and
    /// the tree's LexLine, the formatter's input) give the counts <c>lexline.file-rules</c> and <c>lexline.other</c>
    /// (ColorSeamFile).</para>
    /// <para>The new source is on the matcher view (IdeTokenView.WithUdcRules with the document's rules,
    /// UdcDocumentRules.Of and EnsureBuilt), so the colors and line tokens mark UDC keywords by the rules; area lines compares
    /// the UDC keyword's rule location and type (UDCLocation, UDCType) too. Area <c>udc</c>: the UDC matcher of the new path per
    /// statement against the old whole-file UDC keywords, with the causes <c>vsparser-keyword</c> and <c>skipped-statement</c>
    /// (<see cref="CompareUdc"/>). Class <c>udc-tree-matcher</c> (counted per line, not a failure): IdeTokenView.UdcAgreement.</para>
    /// </summary>
    public sealed class ColorSeam
    {
        public const string UdcWordList = "udc-wordlist";
        public const string VsParserKeyword = "vsparser-keyword";
        public const string OldColumnQuirk = "old-column-quirk";
        public const string DirectivePieces = "directive-pieces";
        /// <summary>Area lines: the old token's Text is the old lexer's rewrite of the source text (<see cref="LexerText"/>), the
        /// tree's is the source text.</summary>
        public const string LexerTextCause = "lexer-text";
        /// <summary>Area lines, a whole line: the old lexer's Line of a token is not the line it starts on (see LineCauseOf).</summary>
        public const string OldLineQuirk = "old-line-quirk";
        /// <summary>Area lines, a whole line: the old lexer's EOF at a Ctrl-Z character.</summary>
        public const string CtrlZEof = "ctrl-z-eof";
        /// <summary>Area udc: an old UDC keyword on a line whose statement the matcher skips (IdeTokenView.TryGetUdcStatement).</summary>
        public const string SkippedStatement = "skipped-statement";
        public const string OutOfScopeDialect = "out-of-scope-dialect";
        public const string Other = "other";

        public const string ContextFixComment = "context-fix:comment";
        public const string ContextFixExcluded = "context-fix:excluded";
        public const string ContextFixText = "context-fix:text";
        /// <summary>A non-code line that is none of the three (a preprocessor or empty-of-code line).</summary>
        public const string ContextFixDirective = "context-fix:directive";

        /// <summary>The context fixes of area lines in the column order of colorseam.tsv.</summary>
        public static readonly IReadOnlyList<string> ContextFixes = new[] { ContextFixComment, ContextFixExcluded, ContextFixText, ContextFixDirective };

        /// <summary>The scope class whose unexplained differences are <see cref="OutOfScopeDialect"/> (the diff runner's name).</summary>
        public const string ForeignDialectScope = "foreign-dialect";

        public const string ColorArea = "color";
        public const string FlagArea = "flags";
        public const string RegionArea = "region";
        /// <summary>The IToken lines of the consumers.</summary>
        public const string LineArea = "lines";
        /// <summary>A failed new parse (one per file).</summary>
        public const string ParseArea = "parse";
        /// <summary>The UDC matcher's marks per statement against the old whole-file lex (see <see cref="CompareUdc"/>).</summary>
        public const string UdcArea = "udc";

        /// <summary>The causes in the column order of colorseam.tsv.</summary>
        public static readonly IReadOnlyList<string> Causes = new[] { UdcWordList, VsParserKeyword, OldColumnQuirk, DirectivePieces, LexerTextCause, OldLineQuirk, CtrlZEof, SkippedStatement, OutOfScopeDialect, Other };

        /// <summary>The areas in the column order of colorseam.tsv.</summary>
        public static readonly IReadOnlyList<string> Areas = new[] { ColorArea, FlagArea, RegionArea, LineArea, ParseArea, UdcArea };

        private static readonly HashSet<int> s_vsParserKeywords = new HashSet<int>
        {
            XSharpLexer.ENDDEFINE, XSharpLexer.ENDFUNC, XSharpLexer.ENDPROC, XSharpLexer.ENDFOR, XSharpLexer.ENDSEQUENCE,
            XSharpLexer.SCAN, XSharpLexer.ENDSCAN, XSharpLexer.ENDTRY, XSharpLexer.ENDWITH, XSharpLexer.EACH,
        };

        private readonly bool _withText;
        private readonly List<ColorSeamFile> _files = new List<ColorSeamFile>();
        // area udc: the time of every statement match of the run, and the matcher's pass bound hits before the run
        private readonly List<double> _udcMatchMs = new List<double>();
        private readonly int _udcPassLimitHitsBefore;
        // the UDC rules of the file being compared (the rule source class of a UDC keyword in the cause lines); null without
        private UdcDocumentRules _currentRules;

        /// <param name="withText">Write the text of a differing piece to the causes file. Off (counts-only mode, the external
        /// code bases) the run output holds list indexes, positions and kinds only; the caller passes the index as label.</param>
        public ColorSeam(bool withText)
        {
            _withText = withText;
            _udcPassLimitHitsBefore = UdcDocumentRules.MatchPassLimitHits;
        }

        public IReadOnlyList<ColorSeamFile> Files => _files;

        /// <summary>
        /// When set, <see cref="Add"/> writes the pieces of both sources per line to &lt;PiecesDir&gt;\&lt;file number as 5 digits&gt;.txt
        /// (a diagnostic for investigating a cause; lines whose pieces differ are marked with '*'). Holds code: not for the
        /// external code bases.
        /// </summary>
        public string PiecesDir { get; set; }

        /// <summary>The differences with cause other, over all files (a failed new parse of an in-scope file counts one).</summary>
        public int OtherCount => _files.Sum(f => f.Count(Other));

        /// <summary>Compared files whose old self-check failed (they fail the run).</summary>
        public int SelfCheckFailures => _files.Count(f => f.NewCrash == null && !f.OldSelfCheck);

        /// <summary>The exit code of a run: 1 when a difference has cause other or an old self-check failed, else 0.</summary>
        public int ExitCode => OtherCount > 0 || SelfCheckFailures > 0 ? 1 : 0;

        /// <summary>
        /// An installed LexerTokenSource (the fallback of a version) must own its tokens, the editor's
        /// document clears and refills its token list for the next version while the source stays installed. Builds a source
        /// from a list, clears and refills the list with unrelated tokens, and reads the source back. Returns null when it
        /// holds, else the failure; XsParserBaseline colorseam runs it first and fails the run on a failure.
        /// </summary>
        public static string CheckSourceOwnsItsTokens()
        {
            const string text = "local x\r\nreturn x";
            var live = new List<IToken>
            {
                new CommonToken(XSharpLexer.LOCAL, "local") { StartIndex = 0, StopIndex = 4 },
                new CommonToken(XSharpLexer.ID, "x") { StartIndex = 6, StopIndex = 6 },
                new CommonToken(XSharpLexer.RETURN, "return") { StartIndex = 9, StopIndex = 14 },
                new CommonToken(XSharpLexer.ID, "x") { StartIndex = 16, StopIndex = 16 },
            };
            var starts = new[] { 0, 6, 9, 16 };
            var source = new LexerTokenSource(live, text, 1);
            var before = new List<string>();
            foreach (var t in live)
                before.Add(t.Text);
            live.Clear();                                                    // SetLazy of the next version
            live.Add(new CommonToken(XSharpLexer.ID, "other") { StartIndex = 0, StopIndex = 4 });   // its materialization
            try
            {
                for (int i = 0; i < before.Count; i++)
                {
                    if (source.GetText(starts[i], before[i].Length) != before[i])
                        return "GetText(" + starts[i] + ") changed after the token list was refilled";
                }
            }
            catch (Exception e)
            {
                return "GetText threw after the token list was cleared: " + e.GetType().Name;
            }
            return null;
        }

        /// <summary>The outcome of <see cref="CheckRegionChain"/>.</summary>
        public sealed class RegionChainResult
        {
            /// <summary>Versions compared (one per edit).</summary>
            public int Versions { get; internal set; }
            /// <summary>Versions whose regions were derived incrementally (LexerRegionsAfterEdit gave a result).</summary>
            public int Incremental { get; internal set; }
            /// <summary>Versions after an incremental reparse for which LexerRegionsAfterEdit declined (the classifier walks the whole file).</summary>
            public int Declined { get; internal set; }
            /// <summary>Versions after a full reparse (the classifier walks the whole file).</summary>
            public int FullParses { get; internal set; }
            /// <summary>Versions whose incremental regions differ from the whole-file walk.</summary>
            public int Failures { get; internal set; }
            /// <summary>Versions whose LexerRegionSetOf differs from LexerRegions (both whole-file walks).</summary>
            public int SetFailures { get; internal set; }
            /// <summary>The first failures (version, edit, first differing entry).</summary>
            public List<string> Details { get; } = new List<string>();
            /// <summary>The lines the incremental derivations re-walked, summed (LexerRegionSet.WalkedLines).</summary>
            public long WindowLines { get; internal set; }
            /// <summary>The mean of the lines re-walked per incremental version.</summary>
            public double MeanWindowLines => Incremental == 0 ? 0 : (double)WindowLines / Incremental;
            /// <summary>The changed lines whose LineTokens were compared with a full parse, summed over the versions.</summary>
            public long LinesCompared { get; internal set; }
            /// <summary>Versions in which a changed line's LineTokens differ from those of a full parse of the same text.</summary>
            public int LineFailures { get; internal set; }

            public override string ToString() => FormattableString.Invariant(
                $"versions={Versions} incremental={Incremental} declined={Declined} fullparses={FullParses} failures={Failures} setfailures={SetFailures} windowlines={MeanWindowLines:F2} linescompared={LinesCompared} linefailures={LineFailures}");
        }

        /// <summary>
        /// The texts the typing part of <see cref="CheckRegionChain"/> types and deletes character by character: the openers and
        /// closers of every kind of lexer region, and a ";", which continues a line onto the next one (at half of the
        /// positions typed at a line end instead of a line start).
        /// </summary>
        public static readonly IReadOnlyList<string> RegionTyping = new[] { "/*", "*/", "//", "///", "#region", "#endregion", "USING System\r\n", "#define X 1\r\n", ";" };

        /// <summary>
        /// The pairs of lines the typing part of <see cref="CheckRegionChain"/> types around a range of lines (an existing
        /// run of the regions at half of the positions, else a few lines from a random line start): the opener at the range's first
        /// line start and the closer at the line start behind it, each character by character, then both deleted (closer first).
        /// They change the pieces of the lines behind the edited one (excluded code, a text block).
        /// </summary>
        public static readonly IReadOnlyList<(string Open, string Close)> RegionTypingPairs = new[] { ("#ifdef X\r\n", "#endif\r\n"), ("TEXT\r\n", "ENDTEXT\r\n") };

        /// <summary>The built-in document of the region chain (Core): every kind of lexer region, also in excluded code.</summary>
        public const string RegionChainText =
            "USING System\r\nUSING System.Collections.Generic\r\n// a comment\r\n// another one\r\n/// <summary>doc</summary>\r\n/// <remarks>x</remarks>\r\n" +
            "#define A 1\r\n#define B 2\r\n\r\n#region R1\r\nFUNCTION F() AS VOID\r\n    /* a block\r\n       comment */\r\n    LOCAL x := 1 AS INT // trailing\r\n" +
            "    // inner\r\n    // inner 2\r\n    RETURN\r\n#endregion\r\n#ifdef NOT_DEFINED_X\r\n// excluded\r\n// excluded 2\r\nUSING Foo\r\n/* excluded\r\n block */\r\n#endif\r\n" +
            "CLASS C\r\n    #region Members\r\n    /// <summary>m</summary>\r\n    METHOD M() AS VOID\r\n        // a\r\n        RETURN\r\n    #endregion\r\nEND CLASS\r\n" +
            "// tail 1\r\n// tail 2\r\n";

        /// <summary>
        /// The incremental lexer regions of every version of an edit chain equal the whole-file walk. The document is
        /// parsed with <paramref name="parse"/> (the classifier's SourceWalker.NewDocument) and updated edit by edit as the classifier
        /// updates its IdeDocumentState; after each update that was incremental, ColorCore.LexerRegionsAfterEdit derives the regions
        /// from the previous version's regions (the incremental result when there was one, as the classifier chains them) over the
        /// window of the edit and the re-parsed range, and the result must equal ColorCore.LexerRegions of the new version (same
        /// order, starts, lengths, IsStart). Edits: <paramref name="keystrokes"/> (insert, then its undo, as the keystroke replay),
        /// then <paramref name="typingPositions"/> random positions per text of <see cref="RegionTyping"/> (seed
        /// <paramref name="seed"/>; half of them line starts), where the text is typed and then deleted character by character,
        /// then as many line ranges per pair of <see cref="RegionTypingPairs"/>. Per version also the
        /// LineTokens of the changed lines against a full parse of the same text (<see cref="RegionChainResult.LineFailures"/>).
        /// </summary>
        public static RegionChainResult CheckRegionChain(string label, string text, Func<string, XsIdeDocument> parse,
            IReadOnlyList<(int Position, string Text)> keystrokes, int typingPositions, int seed)
        {
            var result = new RegionChainResult();
            var document = parse(text);
            var current = document.Current;
            if (current.Tokens == null)
            {
                result.Failures++;
                result.Details.Add(label + ": the first parse has no token view");
                return result;
            }
            int version = 0;
            var source = MatcherSource(current, text, version);
            var regions = ColorCore.LexerRegionSetOf(source, false, false);
            void Apply(int position, int deleteLength, string insert)
            {
                var updated = document.Update(new[] { new IdeTextChange(position, deleteLength, insert) });
                var newText = document.Text;
                version++;
                result.Versions++;
                if (updated.Tokens == null)
                {
                    result.Failures++;
                    if (result.Details.Count < 20)
                        result.Details.Add(label + " v" + version + ": no token view");
                    source = null;
                    regions = null;
                    return;
                }
                TreeTokenSource newSource;
                try
                {
                    newSource = MatcherSource(updated, newText, version);
                }
                catch (Exception e)
                {
                    // the rules of the version: their build threw (the word list for this version)
                    result.LineFailures++;
                    if (result.Details.Count < 20)
                        result.Details.Add(label + " v" + version + ": UDC rules: " + e.GetType().Name + " " + OneLine(e.Message));
                    newSource = new TreeTokenSource(updated.Tokens, newText, version);
                }
                var full = ColorCore.LexerRegionSetOf(newSource, false, false);
                var fullList = full.Regions.ToList();
                if (!fullList.SequenceEqual(ColorCore.LexerRegions(newSource, false, false)))
                {
                    result.SetFailures++;
                    if (result.Details.Count < 20)
                        result.Details.Add(label + " v" + version + ": LexerRegionSetOf differs from LexerRegions");
                }
                LexerRegionSet next = full;
                var stats = updated.Stats;
                if (stats.Incremental && stats.ReparsedStart >= 0 && source != null && regions != null)
                {
                    int windowStart = Math.Min(position, Math.Min(stats.ReparsedStart, newText.Length));
                    int windowEnd = Math.Max(position + insert.Length, Math.Min(stats.ReparsedStart + stats.ReparsedLength, newText.Length));
                    var incremental = ColorCore.LexerRegionsAfterEdit(source, regions, newSource, windowStart, windowEnd,
                        insert.Length - deleteLength, false, false);
                    if (incremental == null)
                    {
                        result.Declined++;
                    }
                    else
                    {
                        result.Incremental++;
                        result.WindowLines += incremental.WalkedLines;
                        var incList = incremental.Regions.ToList();
                        if (!incList.SequenceEqual(fullList))
                        {
                            result.Failures++;
                            if (result.Details.Count < 20)
                                result.Details.Add(label + " v" + version + " edit (" + position + "," + deleteLength + ",\"" + OneLine(insert) + "\") window "
                                    + windowStart + "-" + windowEnd + ": " + FirstDifference(incList, fullList));
                        }
                        next = incremental;
                    }
                }
                else
                {
                    result.FullParses++;
                }
                CompareChangedLines(result, label, version, parse, newText, newSource, position, insert.Length, stats);
                source = newSource;
                regions = next;
            }
            foreach (var (editPosition, editText) in keystrokes)
            {
                // as FacadeKeystroke: never between the CR and the LF of a line break
                var now = document.Text;
                int position = Math.Min(editPosition, now.Length);
                if (position > 0 && position < now.Length && now[position - 1] == '\r' && now[position] == '\n')
                    position--;
                Apply(position, 0, editText);
                Apply(position, editText.Length, "");
            }
            var random = new Random(seed);
            foreach (var typed in RegionTyping)
            {
                // a ";" continues the line where it ends it
                bool atLineEnd = typed == ";";
                for (int n = 0; n < typingPositions; n++)
                {
                    var now = document.Text;
                    int position = random.Next(now.Length + 1);
                    if (n % 2 == 0 && atLineEnd)
                    {
                        // the end of the line that holds the position, in front of its line break
                        while (position < now.Length && now[position] != '\r' && now[position] != '\n')
                            position++;
                    }
                    else if (n % 2 == 0)
                    {
                        position = LineStartOf(now, position);
                    }
                    else if (position > 0 && position < now.Length && now[position - 1] == '\r' && now[position] == '\n')
                    {
                        position--;
                    }
                    for (int i = 0; i < typed.Length; i++)
                        Apply(position + i, 0, typed.Substring(i, 1));
                    for (int i = typed.Length - 1; i >= 0; i--)
                        Apply(position + i, 1, "");
                }
            }
            // an opener and a closer line around a range of lines
            foreach (var (open, close) in RegionTypingPairs)
            {
                for (int n = 0; n < typingPositions; n++)
                {
                    var now = document.Text;
                    int from = -1, to = -1;
                    if (n % 2 == 0 && regions != null)
                    {
                        // around an existing run: from the start of its first line to the start of the line behind its last one
                        var runEntries = regions.Entries.Where(e => e.IsRun).ToList();
                        if (runEntries.Count > 0)
                        {
                            var run = runEntries[random.Next(runEntries.Count)];
                            int behind = now.IndexOf('\n', Math.Min(run.Second.Start + run.Second.Length, now.Length));
                            if (behind >= 0)
                            {
                                from = LineStartOf(now, run.First.Start);
                                to = behind + 1;
                            }
                        }
                    }
                    if (from < 0)
                    {
                        // a random line start and the start of a line 1..10 lines behind it (or the end of the text)
                        from = LineStartOf(now, random.Next(now.Length + 1));
                        to = from;
                        for (int lines = random.Next(1, 11); lines > 0 && to < now.Length; lines--)
                        {
                            int lineBreak = now.IndexOf('\n', to);
                            to = lineBreak < 0 ? now.Length : lineBreak + 1;
                        }
                    }
                    for (int i = 0; i < open.Length; i++)
                        Apply(from + i, 0, open.Substring(i, 1));
                    int closeAt = to + open.Length;
                    for (int i = 0; i < close.Length; i++)
                        Apply(closeAt + i, 0, close.Substring(i, 1));
                    for (int i = close.Length - 1; i >= 0; i--)
                        Apply(closeAt + i, 1, "");
                    for (int i = open.Length - 1; i >= 0; i--)
                        Apply(from + i, 1, "");
                }
            }
            if (document.Text != text)
            {
                result.Failures++;
                result.Details.Add(label + ": the chain did not restore the text");
            }
            return result;
        }

        /// <summary>
        /// The source of a parse result as the classifier installs it once the document's rules are built: on the matcher
        /// view (the rules of the result, UdcDocumentRules.Of and EnsureBuilt); a result without rules on its plain view. An
        /// exception of the build reaches the caller.
        /// </summary>
        private static TreeTokenSource MatcherSource(IdeParseResult result, string text, int version)
        {
            var rules = UdcDocumentRules.Of(result);
            if (rules == null)
                return new TreeTokenSource(result.Tokens, text, version);
            rules.EnsureBuilt();
            return new TreeTokenSource(result.Tokens.WithUdcRules(rules), text, version, rules);
        }

        /// <summary>
        /// The LineTokens (alone and with the continued lines) of every changed line of a version, after the
        /// incremental update, equal those of a full parse of the same text, in every member of area lines; both sources on
        /// the matcher view of their version's rules (<see cref="MatcherSource"/>), so the UDC marks and their rule locations and
        /// types are compared too (<see cref="DifferingMembers"/>). The changed lines are those of the edit and of the re-parsed range.
        /// </summary>
        private static void CompareChangedLines(RegionChainResult result, string label, int version, Func<string, XsIdeDocument> parse,
            string text, TreeTokenSource incremental, int position, int insertLength, IdeUpdateStats stats)
        {
            int windowStart = Math.Min(position, text.Length);
            int windowEnd = Math.Min(position + insertLength, text.Length);
            if (stats.Incremental && stats.ReparsedStart >= 0)
            {
                windowStart = Math.Min(windowStart, Math.Min(stats.ReparsedStart, text.Length));
                windowEnd = Math.Max(windowEnd, Math.Min(stats.ReparsedStart + stats.ReparsedLength, text.Length));
            }
            var fullResult = parse(text).Current;
            string failure = null;
            TreeTokenSource full = null;
            if (fullResult.Tokens == null)
            {
                failure = "the full parse has no token view";
            }
            else
            {
                try
                {
                    full = MatcherSource(fullResult, text, version);
                }
                catch (Exception e)
                {
                    failure = "the full parse's UDC rules: " + e.GetType().Name + " " + OneLine(e.Message);
                }
            }
            if (full != null)
            {
                if (full.LineCount != incremental.LineCount)
                    failure = "line count " + incremental.LineCount + " / full " + full.LineCount;
                int first = incremental.LineOf(windowStart);
                int last = incremental.LineOf(windowEnd);
                for (int line = first; failure == null && line <= last; line++)
                {
                    result.LinesCompared++;
                    foreach (bool withContinuation in new[] { false, true })
                    {
                        var a = incremental.LineTokens(line, withContinuation);
                        var b = full.LineTokens(line, withContinuation);
                        if (a.Count != b.Count)
                        {
                            failure = "line " + (line + 1) + (withContinuation ? " joined" : "") + ": count " + a.Count + " / full " + b.Count;
                            break;
                        }
                        for (int i = 0; i < a.Count; i++)
                        {
                            var members = DifferingMembers(a[i], b[i]);
                            if (members == null)
                                continue;
                            failure = "line " + (line + 1) + (withContinuation ? " joined" : "") + " token " + i + ": " + members;
                            break;
                        }
                        if (failure != null)
                            break;
                    }
                }
            }
            if (failure != null)
            {
                result.LineFailures++;
                if (result.Details.Count < 20)
                    result.Details.Add(label + " v" + version + " lines " + windowStart + "-" + windowEnd + ": " + failure);
            }
        }

        /// <summary>The start of the line of <paramref name="text"/> that holds <paramref name="position"/>.</summary>
        private static int LineStartOf(string text, int position)
        {
            while (position > 0 && text[position - 1] != '\n')
                position--;
            return position;
        }

        private static string FirstDifference(List<(int Start, int Length, bool IsStart)> incremental, List<(int Start, int Length, bool IsStart)> full)
        {
            int i = 0;
            while (i < incremental.Count && i < full.Count && incremental[i].Equals(full[i]))
                i++;
            string Show(List<(int Start, int Length, bool IsStart)> list) => i < list.Count ? list[i].ToString() : "<end>";
            return "entry " + i + " incremental " + Show(incremental) + " full " + Show(full) + " (counts " + incremental.Count + " / " + full.Count + ")";
        }

        /// <summary>A file whose new parse failed (no token view).</summary>
        public ColorSeamFile AddCrash(string label, string scope, string message)
        {
            var file = new ColorSeamFile { Label = label, Scope = scope ?? "", NewCrash = message ?? "no token view" };
            var cause = Unexplained(file);
            file.Add(ParseArea, cause);
            file.CauseLines.Add(label + "\tparse\t" + cause + "\tnew parse failed" + (_withText ? ": " + OneLine(file.NewCrash) : ""));
            _files.Add(file);
            return file;
        }

        /// <summary>Compares the colors of <paramref name="text"/> from the old lexer's tokens and from the new tree's token view.</summary>
        /// <param name="label">The path of the list line, or its index in counts-only mode.</param>
        /// <param name="scope">The diff runner's scope class of the file, or null/empty when unknown (judged as in scope).</param>
        /// <param name="oldTokens">SourceWalker.Lex(text).GetTokens(), as the classifier's ClassifyBuffer gets them.</param>
        /// <param name="newView">IdeParseResult.Tokens of XsIdeDocument.Parse(text, ...); null when the parse failed.</param>
        /// <param name="lexAlone">The old lexer over a text alone (SourceWalker.Lex(text).GetTokens(), as XDocument.GetTokens);
        /// the old source's one-line lex (XDocument.LexLineAlone) for the context fixes of area lines. Null: none counted.</param>
        public ColorSeamFile Add(string label, string scope, string text, IList<IToken> oldTokens, IdeTokenView newView,
            Func<string, IList<IToken>> lexAlone = null)
        {
            if (newView == null)
                return AddCrash(label, scope, null);
            text = text ?? string.Empty;
            var lineLexer = lexAlone == null ? null : LineLexerOf(lexAlone);
            var oldSource = new LexerTokenSource(oldTokens, text, 0, lineLexer);
            // the document's UDC rules, built here; the new source on the matcher view (its colors, line tokens and one-line
            // lex mark UDC keywords by the rules). A build that throws: the word list (counted as other in area udc).
            UdcDocumentRules rules = null;
            UdcBuildInfo info = default;
            Exception buildError = null;
            try
            {
                rules = UdcDocumentRules.Of(newView) ?? throw new InvalidOperationException("no UDC rules for the view");
                info = rules.EnsureBuilt();
            }
            catch (Exception e)
            {
                buildError = e;
                rules = null;
            }
            var view = rules != null ? newView.WithUdcRules(rules) : newView;
            var newSource = new TreeTokenSource(view, text, 0, rules);
            _currentRules = rules;
            var file = Compare(label, scope ?? "", text, oldSource, newSource, lexAlone != null, oldTokens, rules);
            CompareUdc(file, label, newView, oldTokens, rules, info, buildError);
            if (rules != null)
                CompareTreeMatcher(file, label, view);
            if (PiecesDir != null)
                WritePieces(label, oldSource, newSource);
            _files.Add(file);
            return file;
        }

        /// <summary>The cause of an unexplained difference in <paramref name="file"/>: other, or out-of-scope-dialect (P10).</summary>
        private static string Unexplained(ColorSeamFile file)
            => string.Equals(file.Scope, ForeignDialectScope, StringComparison.OrdinalIgnoreCase) ? OutOfScopeDialect : Other;

        private ColorSeamFile Compare(string label, string scope, string text, LexerTokenSource oldSource, TreeTokenSource newSource, bool contextFixes,
            IList<IToken> wholeFile, UdcDocumentRules rules)
        {
            var file = new ColorSeamFile { Label = label, Scope = scope, Lines = oldSource.LineCount };
            var unexplained = Unexplained(file);
            int lineCount = oldSource.LineCount;
            bool linesDiffer = false;
            if (newSource.LineCount != lineCount)
            {
                file.CauseLines.Add(label + "\tlines\t" + unexplained + "\told " + lineCount.ToString(CultureInfo.InvariantCulture)
                    + " lines, new " + newSource.LineCount.ToString(CultureInfo.InvariantCulture));
                file.Add(FlagArea, unexplained);
                linesDiffer = true;
                lineCount = Math.Min(lineCount, newSource.LineCount);
            }

            // ---- colors, per character
            var oldColors = ColorsOf(oldSource, text.Length);
            var newColors = ColorsOf(newSource, text.Length);
            file.ColorsEqual = true;
            for (int c = 0; c < text.Length; c++)
            {
                if (oldColors[c] == newColors[c])
                    continue;
                file.ColorsEqual = false;
                var oldPiece = oldSource.TokenAt(c);
                var newPiece = newSource.TokenAt(c);
                int start = c;
                // the run of differing characters in the same pair of pieces
                while (c + 1 < text.Length && oldColors[c + 1] != newColors[c + 1]
                    && c + 1 < oldPiece.End && c + 1 < newPiece.End)
                {
                    c++;
                }
                var cause = CauseOf(oldPiece, newPiece) ?? unexplained;
                file.Add(ColorArea, cause);
                file.CauseLines.Add(label + "\tcolor\t" + cause + "\tline " + (oldSource.LineOf(start) + 1).ToString(CultureInfo.InvariantCulture)
                    + "\t" + start.ToString(CultureInfo.InvariantCulture) + "+" + (c - start + 1).ToString(CultureInfo.InvariantCulture)
                    + "\told " + oldColors[start] + " " + Describe(oldSource, oldPiece) + "\tnew " + newColors[start] + " " + Describe(newSource, newPiece));
            }

            // ---- line flags, per line 0..LineCount (the final flags, FlagsOf)
            file.FlagsEqual = !linesDiffer;
            for (int line = 0; line <= lineCount; line++)
            {
                var oldFlags = ColorCore.FlagsOf(oldSource, line);
                var newFlags = ColorCore.FlagsOf(newSource, line);
                if (oldFlags == newFlags)
                    continue;
                file.FlagsEqual = false;
                var cause = ExplainedCause(Pieces(oldSource, line - 1, line), Pieces(newSource, line - 1, line)) ?? unexplained;
                file.Add(FlagArea, cause);
                file.CauseLines.Add(label + "\tflags\t" + cause + "\tline " + (line + 1).ToString(CultureInfo.InvariantCulture)
                    + "\t\told " + oldFlags + "\tnew " + newFlags + LineDetail(oldSource, newSource, line));
            }

            // ---- lexer regions
            var oldRegions = ColorCore.LexerRegions(oldSource, false, false).ToList();
            var newRegions = ColorCore.LexerRegions(newSource, false, false).ToList();
            file.RegionsEqual = oldRegions.SequenceEqual(newRegions);
            if (!file.RegionsEqual)
            {
                int found = 0;
                foreach (var (region, side) in Unmatched(oldRegions, newRegions))
                {
                    found++;
                    int end = region.Start + Math.Max(region.Length, 1);
                    var cause = ExplainedCause(PiecesIn(oldSource, region.Start, end), PiecesIn(newSource, region.Start, end)) ?? unexplained;
                    file.Add(RegionArea, cause);
                    file.CauseLines.Add(label + "\tregion\t" + cause + "\tline " + (oldSource.LineOf(region.Start) + 1).ToString(CultureInfo.InvariantCulture)
                        + "\t" + region.Start.ToString(CultureInfo.InvariantCulture) + "+" + region.Length.ToString(CultureInfo.InvariantCulture)
                        + "\tonly " + side + (region.IsStart ? " start" : " stop") + "\t" + Describe(oldSource, oldSource.TokenAt(region.Start)));
                }
                if (found == 0)
                {
                    // the same entries in another order
                    file.Add(RegionArea, unexplained);
                    file.CauseLines.Add(label + "\tregion\t" + unexplained + "\t\t\tsame regions, different order");
                }
            }

            // ---- the IToken lines of the consumers, per line
            CompareLines(file, label, unexplained, text, oldSource, newSource, lineCount, contextFixes, wholeFile, rules);

            file.OldSelfCheck = SelfCheck(oldSource, text.Length);
            if (!file.OldSelfCheck)
                file.CauseLines.Add(label + "\tselfcheck\t-\t\t\tClassifyAll differs from the per-line methods on the old source");
            return file;
        }

        // ---- the comparisons -------------------------------------------------------------------------------------------

        private static XsColorKind[] ColorsOf(IXsTokenSource s, int length)
        {
            var colors = new XsColorKind[length];
            if (s.LineCount > 0)
            {
                foreach (var (start, len, kind) in ColorCore.ColorsOnLines(s, 0, s.LineCount - 1))
                {
                    int end = Math.Min(start + len, length);
                    for (int i = Math.Max(start, 0); i < end; i++)
                        colors[i] = kind;
                }
            }
            return colors;
        }

        /// <summary>The old path's fused pass equals the per-line methods (colors, flags of every line, regions) on the old source.</summary>
        private static bool SelfCheck(LexerTokenSource s, int length)
        {
            var result = new ColorResult();
            ColorCore.ClassifyAll(s, false, false, false, result);
            for (int line = 0; line < result.FlagCount; line++)
            {
                if (result.Flags[line] != ColorCore.FlagsOf(s, line))
                    return false;
            }
            var perLine = s.LineCount > 0 ? ColorCore.ColorsOnLines(s, 0, s.LineCount - 1).ToList() : new List<(int, int, XsColorKind)>();
            if (!perLine.SequenceEqual(result.Colors))
                return false;
            return ColorCore.LexerRegions(s, false, false).SequenceEqual(result.Regions);
        }

        // ---- area udc ------------------------------------------------------------------------------------------

        /// <summary>
        /// Area udc (counts only): per statement of the view (IdeTokenView.TryGetUdcStatement over every line, each statement
        /// once) the matches of UdcDocumentRules.Match (the rules built with EnsureBuilt) against the old whole-file tokens of type
        /// UDC_KEYWORD on the default channel that start in the statement's lines. A pair is equal when start, length,
        /// Original.Type = OriginalKind, UDCType and the UDCLocation's source name, line, column and text are equal. Causes:
        /// <c>vsparser-keyword</c> (only the original kind differs: an old VSParser-only keyword against a new ID, as in area
        /// colors), <c>skipped-statement</c> (an old mark on a line whose statement the matcher skips), else other (a mark of one
        /// side only, any other difference, an exception of the build or the match). Records the build time per file and the
        /// match time per statement (the summary's percentiles).
        /// </summary>
        /// <param name="rules">The document's rules, built by the caller (UdcDocumentRules.Of, EnsureBuilt); null when that threw.</param>
        /// <param name="info">The result of EnsureBuilt.</param>
        /// <param name="buildError">The exception of Of or EnsureBuilt, null when they succeeded.</param>
        private void CompareUdc(ColorSeamFile file, string label, IdeTokenView view, IList<IToken> oldTokens, UdcDocumentRules rules,
            UdcBuildInfo info, Exception buildError)
        {
            var unexplained = Unexplained(file);
            var old = new List<XSharpToken>();
            foreach (var t in oldTokens ?? Array.Empty<IToken>())
            {
                if (t.Type == XSharpLexer.UDC_KEYWORD && t.Channel == XSharpLexer.DefaultTokenChannel && t is XSharpToken xt)
                    old.Add(xt);
            }
            old.Sort((a, b) => a.StartIndex.CompareTo(b.StartIndex));
            file.UdcOldMarks = old.Count;
            string at = label + "\tudc\t";
            if (rules == null)
            {
                file.Add(UdcArea, unexplained);
                file.CauseLines.Add(at + unexplained + "\t\t\tbuild failed" + (_withText ? ": " + OneLine(buildError?.Message ?? "no UDC rules") : ""));
                return;
            }
            file.UdcBuildMs = info.Milliseconds;
            file.UdcBuilt = info.Built;
            file.UdcHeaderBuilt = info.HeaderBuilt;
            int o = 0;
            for (int line = 0; line < view.LineCount;)
            {
                bool matched = view.TryGetUdcStatement(line, out int firstLine, out int lastLine, out int start, out string statement);
                int next = Math.Max(line, lastLine) + 1;
                int rangeStart = view.LineStart(line);
                int rangeEnd = next < view.LineCount ? view.LineStart(next) : int.MaxValue;
                while (o < old.Count && old[o].StartIndex < rangeStart)
                {
                    // not reached: every position is on a line, and the lines are visited in order
                    ReportUdc(file, at, unexplained, old[o], null, "before the statement");
                    o++;
                }
                int oEnd = o;
                while (oEnd < old.Count && old[oEnd].StartIndex < rangeEnd)
                    oEnd++;
                if (!matched)
                {
                    for (; o < oEnd; o++)
                        ReportUdc(file, at, SkippedStatement, old[o], null, "skipped line " + (line + 1).ToString(CultureInfo.InvariantCulture));
                    line = next;
                    continue;
                }
                IReadOnlyList<UdcMatch> matches;
                try
                {
                    var watch = System.Diagnostics.Stopwatch.StartNew();
                    matches = rules.Match(statement, start, firstLine);
                    _udcMatchMs.Add(watch.Elapsed.TotalMilliseconds);
                }
                catch (Exception e)
                {
                    file.Add(UdcArea, unexplained);
                    file.CauseLines.Add(at + unexplained + "\tline " + (firstLine + 1).ToString(CultureInfo.InvariantCulture) + "\t\tmatch failed"
                        + (_withText ? ": " + OneLine(e.Message) : ""));
                    o = oEnd;
                    line = next;
                    continue;
                }
                file.UdcStatements++;
                file.UdcMatches += matches.Count;
                int n = 0;
                while (o < oEnd || n < matches.Count)
                {
                    if (n >= matches.Count || o < oEnd && old[o].StartIndex < matches[n].Start)
                    {
                        ReportUdc(file, at, unexplained, old[o++], null, "only old");
                    }
                    else if (o >= oEnd || matches[n].Start < old[o].StartIndex)
                    {
                        ReportUdc(file, at, unexplained, null, matches[n++], "only new");
                    }
                    else
                    {
                        var oldMark = old[o++];
                        var match = matches[n++];
                        if (!SameUdcMark(oldMark, match))
                            ReportUdc(file, at, UdcPairCause(oldMark, match) ?? unexplained, oldMark, match, "differs");
                    }
                }
                line = next;
            }
            for (; o < old.Count; o++)
                ReportUdc(file, at, unexplained, old[o], null, "behind the last line");
        }

        /// <summary>
        /// Class <c>udc-tree-matcher</c> (the parser decides UDC statements from the rule set): per line of
        /// the matcher view, IdeTokenView.UdcAgreement; a TreeOnly line in invalid code is <c>tree-only.invalid-code</c>, a MatcherOnly
        /// line that starts with a hard keyword is <c>matcher-only.keyword-first</c> (L5: the parser never asks), every other
        /// disagreement <c>udc-tree-matcher.other</c> (target 0). Counted per line.
        /// </summary>
        private static void CompareTreeMatcher(ColorSeamFile file, string label, IdeTokenView matcherView)
        {
            for (int line = 0; line < matcherView.LineCount; line++)
            {
                var agreement = matcherView.UdcAgreement(line);
                if (agreement == IdeUdcAgreement.Agree)
                    continue;
                string cause;
                if (agreement == IdeUdcAgreement.TreeOnly && matcherView.UdcStatementInInvalidCode(line))
                {
                    file.UdcTreeOnlyInvalidCode++;
                    cause = "tree-only.invalid-code";
                }
                else if (agreement == IdeUdcAgreement.MatcherOnly && matcherView.FirstCodePieceIsHardKeyword(line))
                {
                    file.UdcMatcherOnlyKeywordFirst++;
                    cause = "matcher-only.keyword-first";
                }
                else
                {
                    file.UdcTreeMatcherOther++;
                    cause = "udc-tree-matcher.other\t" + (agreement == IdeUdcAgreement.TreeOnly ? "tree-only" : "matcher-only");
                }
                file.CauseLines.Add(label + "\tudc-tree-matcher\t" + cause + "\tline " + (line + 1).ToString(CultureInfo.InvariantCulture));
            }
        }

        private static bool SameUdcMark(XSharpToken o, UdcMatch n)
            => o.StartIndex == n.Start && o.StopIndex - o.StartIndex + 1 == n.Length && OriginalType(o) == n.OriginalKind
                && SameUdcRule(o, n.Rule);

        private static bool SameUdcRule(XSharpToken o, UdcRuleLocation rule)
        {
            var location = o.UDCLocation;
            if (location == null || rule == null)
                return location == null && rule == null;
            return o.UDCType == rule.UdcType && location.SourceName == rule.FileName && location.Line == rule.Line
                && location.Column == rule.Column && location.Text == rule.Text;
        }

        /// <summary>The explained cause of a differing pair of area udc, null when unexplained (see <see cref="CompareUdc"/>).</summary>
        private static string UdcPairCause(XSharpToken o, UdcMatch n)
        {
            if (o.StopIndex - o.StartIndex + 1 == n.Length && SameUdcRule(o, n.Rule)
                && s_vsParserKeywords.Contains(OriginalType(o)) && n.OriginalKind == XSharpLexer.ID)
            {
                return VsParserKeyword;
            }
            return null;
        }

        private void ReportUdc(ColorSeamFile file, string at, string cause, XSharpToken o, UdcMatch? n, string what)
        {
            file.Add(UdcArea, cause);
            int position = o?.StartIndex ?? n.Value.Start;
            file.CauseLines.Add(at + cause + "\tline " + (o != null ? o.Line.ToString(CultureInfo.InvariantCulture) : "?") + "\t"
                + position.ToString(CultureInfo.InvariantCulture) + "\t" + what
                + "\told " + (o == null ? "-" : ShowUdc(o.StopIndex - o.StartIndex + 1, OriginalType(o), o.UDCType, o.UDCLocation?.SourceName,
                    o.UDCLocation?.Line ?? 0, o.UDCLocation?.Column ?? 0, o.UDCLocation?.Text))
                + "\tnew " + (n == null ? "-" : ShowUdc(n.Value.Length, n.Value.OriginalKind, n.Value.Rule?.UdcType ?? 0, n.Value.Rule?.FileName,
                    n.Value.Rule?.Line ?? 0, n.Value.Rule?.Column ?? 0, n.Value.Rule?.Text)));
        }

        /// <summary>A mark of area udc: length, original kind, rule type and line/column; the rule's file and text only with text.</summary>
        private string ShowUdc(int length, int originalKind, int udcType, string fileName, int line, int column, string text)
        {
            var sb = new StringBuilder();
            sb.Append('+').Append(length.ToString(CultureInfo.InvariantCulture)).Append(' ').Append(KindName(originalKind))
                .Append(" rule ").Append(udcType.ToString(CultureInfo.InvariantCulture))
                .Append(" L").Append(line.ToString(CultureInfo.InvariantCulture)).Append('C').Append(column.ToString(CultureInfo.InvariantCulture));
            if (_withText)
                sb.Append(' ').Append(fileName ?? "<none>").Append(" \"").Append(OneLine(text ?? "")).Append('"');
            return sb.ToString();
        }

        /// <summary>
        /// The explained cause of a differing pair of pieces (see the class comment), null when it is unexplained: the same start,
        /// length and role Code on both sides, then a UDC pair (udc-wordlist) or an old VSParser-only keyword against a new
        /// identifier (vsparser-keyword).
        /// </summary>
        internal static string CauseOf(XsToken oldPiece, XsToken newPiece)
        {
            if (oldPiece.Start != newPiece.Start || oldPiece.Length != newPiece.Length
                || oldPiece.Role != XsTokenRole.Code || newPiece.Role != XsTokenRole.Code)
            {
                return null;
            }
            if (oldPiece.IsUdcKeyword != newPiece.IsUdcKeyword)
            {
                int plain = oldPiece.IsUdcKeyword ? newPiece.Kind : oldPiece.Kind;
                return XSharpLexer.IsIdentifier(plain) || XSharpLexer.IsKeyword(plain) ? UdcWordList : null;
            }
            if (!oldPiece.IsUdcKeyword && s_vsParserKeywords.Contains(oldPiece.Kind) && newPiece.Kind == XSharpLexer.ID)
            {
                return VsParserKeyword;
            }
            return null;
        }

        private static bool SamePiece(XsToken a, XsToken b)
            => a.Start == b.Start && a.Length == b.Length && a.Role == b.Role && a.Kind == b.Kind && a.IsUdcKeyword == b.IsUdcKeyword;

        /// <summary>
        /// The lists pair up one to one, every pair is equal or has an explained cause, and at least one differs: the cause of
        /// the first differing pair. Null otherwise (unexplained).
        /// </summary>
        private static string ExplainedCause(List<XsToken> oldPieces, List<XsToken> newPieces)
        {
            if (oldPieces.Count != newPieces.Count)
                return null;
            string first = null;
            for (int i = 0; i < oldPieces.Count; i++)
            {
                if (SamePiece(oldPieces[i], newPieces[i]))
                    continue;
                var cause = CauseOf(oldPieces[i], newPieces[i]);
                if (cause == null)
                    return null;
                first = first ?? cause;
            }
            return first;
        }

        /// <summary>The pieces of lines <paramref name="first"/>..<paramref name="last"/>, each once.</summary>
        private static List<XsToken> Pieces(IXsTokenSource s, int first, int last)
        {
            var result = new List<XsToken>();
            for (int line = Math.Max(first, 0); line <= last; line++)
            {
                foreach (var piece in s.TokensOnLine(line, false))
                {
                    if (result.Count > 0 && SamePiece(result[result.Count - 1], piece))
                        continue;
                    result.Add(piece);
                }
            }
            return result;
        }

        /// <summary>The pieces that intersect [start, end), each once.</summary>
        private static List<XsToken> PiecesIn(IXsTokenSource s, int start, int end)
        {
            var result = Pieces(s, s.LineOf(start), s.LineOf(Math.Max(start, end - 1)));
            result.RemoveAll(p => p.End <= start && !(p.Length == 0 && p.Start == start) || p.Start >= end);
            return result;
        }

        /// <summary>The entries of one list that the other lacks (as a multiset), with the side that has them.</summary>
        private static IEnumerable<((int Start, int Length, bool IsStart) Region, string Side)> Unmatched(
            List<(int Start, int Length, bool IsStart)> oldRegions, List<(int Start, int Length, bool IsStart)> newRegions)
        {
            var counts = new Dictionary<(int, int, bool), int>();
            foreach (var r in newRegions)
                counts[r] = counts.TryGetValue(r, out int n) ? n + 1 : 1;
            var onlyOld = new List<(int Start, int Length, bool IsStart)>();
            foreach (var r in oldRegions)
            {
                if (counts.TryGetValue(r, out int n) && n > 0)
                    counts[r] = n - 1;
                else
                    onlyOld.Add(r);
            }
            foreach (var r in onlyOld)
                yield return (r, "old");
            foreach (var r in newRegions)
            {
                if (counts.TryGetValue(r, out int n) && n > 0)
                {
                    counts[r] = n - 1;
                    yield return (r, "new");
                }
            }
        }

        // ---- area lines ---------------------------------------------------------------------------------------

        /// <summary>XDocument.LexLineAlone over <paramref name="lexAlone"/>: indexes moved by the line start, Line the 0 based line.</summary>
        private static LineLexer LineLexerOf(Func<string, IList<IToken>> lexAlone)
        {
            return (lineText, lineStart, line) =>
            {
                var tokens = new List<IToken>();
                var lexed = lexAlone(lineText);
                if (lexed != null)
                    tokens.AddRange(lexed);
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
            };
        }

        private void CompareLines(ColorSeamFile file, string label, string unexplained, string text, LexerTokenSource oldSource,
            TreeTokenSource newSource, int lineCount, bool contextFixes, IList<IToken> wholeFile, UdcDocumentRules rules)
        {
            Dictionary<int, List<IToken>> realLines = null;
            file.LinesEqual = oldSource.LineCount == newSource.LineCount;
            for (int line = 0; line < lineCount; line++)
            {
                var oldTokens = oldSource.LineTokens(line, false);
                var newTokens = newSource.LineTokens(line, false);
                int lineStart = newSource.LineStart(line);
                string at = label + "\tlines\t";
                string where = "\tline " + (line + 1).ToString(CultureInfo.InvariantCulture);
                var lineCause = SameTokens(oldTokens, newTokens) ? null
                    : LineCauseOf(text, oldSource, line, oldTokens, newTokens, RealLine(ref realLines, wholeFile, oldSource, line));
                if (lineCause != null)
                {
                    file.LinesEqual = false;
                    file.Add(LineArea, lineCause);
                    file.CauseLines.Add(at + lineCause + where + "\tcount " + oldTokens.Count.ToString(CultureInfo.InvariantCulture) + "/"
                        + newTokens.Count.ToString(CultureInfo.InvariantCulture));
                }
                else if (PairUp(oldTokens, newTokens))
                {
                    for (int i = 0; i < oldTokens.Count; i++)
                    {
                        var o = oldTokens[i];
                        var n = newTokens[i];
                        if (o.Type == XSharpLexer.UDC_KEYWORD && o is XSharpToken ox && ox.UDCLocation != null
                            && (!(n is XSharpToken nx) || nx.UDCLocation == null))
                        {
                            file.UdcLocationOnlyOld++;
                        }
                        var members = DifferingMembers(o, n);
                        if (members == null)
                            continue;
                        var cause = TokenCause(oldSource, oldTokens, i, n, lineStart) ?? unexplained;
                        file.LinesEqual = false;
                        file.Add(LineArea, cause);
                        file.CauseLines.Add(at + cause + where + "\ttoken " + i.ToString(CultureInfo.InvariantCulture) + " " + members
                            + "\told " + ShowToken(o) + "\tnew " + ShowToken(n));
                    }
                }
                else
                {
                    var cause = HasDirectiveOrExcluded(oldTokens) || HasDirectiveOrExcluded(newTokens)
                        ? (SameCharacters(oldTokens, newTokens) ? DirectivePieces : unexplained)
                        : unexplained;
                    file.LinesEqual = false;
                    file.Add(LineArea, cause);
                    file.CauseLines.Add(at + cause + where + "\tcount " + oldTokens.Count.ToString(CultureInfo.InvariantCulture) + "/"
                        + newTokens.Count.ToString(CultureInfo.InvariantCulture) + "\told [" + string.Join(" ", oldTokens.Select(ShowToken))
                        + "]\tnew [" + string.Join(" ", newTokens.Select(ShowToken)) + "]");
                }
                if (contextFixes && newSource.IsNonCodeLine(line))
                    CompareContext(file, label, text, oldSource, newSource, line, newTokens);
                else if (contextFixes)
                    CompareLexLine(file, label, text, oldSource, newSource, line, rules);
            }
        }

        /// <summary>
        /// The old lexer's lex of a non-code line alone (what the new path's consumers read before the fix) against
        /// the tree's line, in type, channel, start and stop of the tokens before the line break (EOF left out); a difference
        /// is counted as the context fix of the line's kind.
        /// </summary>
        private void CompareContext(ColorSeamFile file, string label, string text, LexerTokenSource oldSource, TreeTokenSource newSource,
            int line, IList<IToken> newTokens)
        {
            int lineStart = newSource.LineStart(line);
            int next = line + 1 < newSource.LineCount ? newSource.LineStart(line + 1) : text.Length;
            int lineEnd = XsTokenExtensions.LineEnd(text, lineStart, next);
            var alone = oldSource.LexLine(line).Where(t => t.Type != XSharpLexer.Eof && t.StartIndex < lineEnd).ToList();
            var tree = newTokens.Where(t => t.Type != XSharpLexer.Eof && t.StartIndex < lineEnd).ToList();
            bool same = alone.Count == tree.Count;
            for (int i = 0; same && i < alone.Count; i++)
            {
                same = alone[i].Type == tree[i].Type && alone[i].Channel == tree[i].Channel
                    && alone[i].StartIndex == tree[i].StartIndex && alone[i].StopIndex == tree[i].StopIndex;
            }
            if (same)
                return;
            var kind = ContextKind(newSource, line);
            file.ContextFixCounts[kind] = file.ContextFix(kind) + 1;
            file.CauseLines.Add(label + "\tcontext\t" + kind + "\tline " + (line + 1).ToString(CultureInfo.InvariantCulture)
                + "\t\talone [" + string.Join(" ", alone.Select(ShowToken)) + "]\ttree [" + string.Join(" ", tree.Select(ShowToken)) + "]");
        }

        /// <summary>The old whole-file tokens that start on <paramref name="line"/>, in text order (grouped on first use).</summary>
        private static IList<IToken> RealLine(ref Dictionary<int, List<IToken>> realLines, IList<IToken> wholeFile, LexerTokenSource oldSource, int line)
        {
            if (realLines == null)
            {
                realLines = new Dictionary<int, List<IToken>>();
                foreach (var t in wholeFile ?? Array.Empty<IToken>())
                {
                    int l = oldSource.LineOf(t.StartIndex);
                    if (!realLines.TryGetValue(l, out var list))
                        realLines[l] = list = new List<IToken>();
                    list.Add(t);
                }
            }
            return realLines.TryGetValue(line, out var tokens) ? tokens : new List<IToken>();
        }

        /// <summary>
        /// The counts of <c>lexline.file-rules</c> and <c>lexline.other</c> on a code line: the old lexer's lex of the line
        /// alone (without its zero width EOS and EOF at the end, which the tree's lex does not have; it knows the standard header's
        /// rules only) against the tree's LexLine (the matcher with the rules above the line), per pair of the same span.
        /// A pair that differs only in its UDC marking (type, rule location, rule type; the same original kind and channel) is
        /// file-rules when the old token agrees with the match of the line against the header's rules alone
        /// (UdcDocumentRules.Match with first line 0: no directive of the file above it) and the new token is the full match of
        /// the line at its span (<see cref="NewSideFromFileRules"/>: a mark whose rule names no file of the standard header layer,
        /// or no mark), so the difference comes from a rule of the file or of an include other than the standard header; any
        /// other difference, lexes that do not pair up, and a match that throws are other. The cause lines show the rule of a UDC
        /// keyword (<see cref="ShowToken"/>).
        /// </summary>
        private void CompareLexLine(ColorSeamFile file, string label, string text, LexerTokenSource oldSource, TreeTokenSource newSource, int line,
            UdcDocumentRules rules)
        {
            var alone = WithoutEnd(oldSource.LexLine(line));
            var tree = newSource.LexLine(line);
            if (tree == null)
                return;
            string where = "\tline " + (line + 1).ToString(CultureInfo.InvariantCulture);
            if (!PairUp(alone, tree))
            {
                file.LexLineOther++;
                file.CauseLines.Add(label + "\tlexline\tother" + where + "\t\talone [" + string.Join(" ", alone.Select(ShowToken))
                    + "]\ttree [" + string.Join(" ", tree.Select(ShowToken)) + "]");
                return;
            }
            IReadOnlyList<UdcMatch> header = null, full = null;
            bool matched = false;
            for (int i = 0; i < alone.Count; i++)
            {
                var o = alone[i];
                var n = tree[i];
                if (o.Type == n.Type && o.Channel == n.Channel && OriginalType(o) == OriginalType(n) && SameUdcType(o, n) && SameUdcLocation(o, n))
                    continue;
                bool fileRules = false;
                if (o.Channel == n.Channel && OriginalType(o) == OriginalType(n) && rules != null)
                {
                    if (!matched)
                    {
                        matched = true;
                        header = LineMatches(text, newSource, line, rules, 0);
                        full = LineMatches(text, newSource, line, rules, line);
                    }
                    // the old side is what the header's rules alone give, and the new side is the full match at the span: a mark of a
                    // rule from no standard-header file, or no mark where the header's rules alone mark
                    fileRules = header != null && full != null && AgreesWithHeader(o, header) && NewSideFromFileRules(n, full, rules);
                }
                string kind;
                if (fileRules)
                {
                    file.LexLineFileRules++;
                    kind = "file-rules " + (n.Type == XSharpLexer.UDC_KEYWORD ? (o.Type == XSharpLexer.UDC_KEYWORD ? "rule" : "new") : "old");
                }
                else
                {
                    file.LexLineOther++;
                    kind = Other;
                }
                file.CauseLines.Add(label + "\tlexline\t" + kind + where + "\ttoken " + i.ToString(CultureInfo.InvariantCulture)
                    + "\talone " + ShowToken(o) + "\ttree " + ShowToken(n));
            }
        }

        /// <summary>The matches of <paramref name="line"/> alone against the rules above <paramref name="ruleLine"/> (0: the header's
        /// rules alone; the line itself: the full rule state of the line, as LexLine); null when it throws.</summary>
        private static IReadOnlyList<UdcMatch> LineMatches(string text, TreeTokenSource newSource, int line, UdcDocumentRules rules, int ruleLine)
        {
            int lineStart = newSource.LineStart(line);
            int next = line + 1 < newSource.LineCount ? newSource.LineStart(line + 1) : text.Length;
            int lineEnd = XsTokenExtensions.LineEnd(text, lineStart, next);
            try
            {
                return rules.Match(text.Substring(lineStart, lineEnd - lineStart), lineStart, ruleLine);
            }
            catch (Exception)
            {
                return null;
            }
        }

        /// <summary>
        /// The new line lex marks by a rule of the file or of an include other than the standard header: a
        /// UDC keyword of the tree's lex is the full match at its span (same original kind and rule) and its rule location names a
        /// file that is not one of the standard header layer's (UdcDocumentRules.HeaderFiles); a token without a mark has no full
        /// match at its span.
        /// </summary>
        private static bool NewSideFromFileRules(IToken n, IReadOnlyList<UdcMatch> full, UdcDocumentRules rules)
        {
            var found = MatchAt(full, n);
            if (n.Type != XSharpLexer.UDC_KEYWORD)
                return found == null;
            if (found == null || !(n is XSharpToken xt) || found.Value.OriginalKind != OriginalType(n) || !SameUdcRule(xt, found.Value.Rule))
                return false;
            var source = xt.UDCLocation?.SourceName;
            return !string.IsNullOrEmpty(source) && !IsHeaderFile(source, rules);
        }

        /// <summary>The match with the span of <paramref name="t"/>, null when there is none.</summary>
        private static UdcMatch? MatchAt(IReadOnlyList<UdcMatch> matches, IToken t)
        {
            int length = t.StopIndex - t.StartIndex + 1;
            foreach (var m in matches)
            {
                if (m.Start == t.StartIndex && m.Length == length)
                    return m;
            }
            return null;
        }

        /// <summary><paramref name="fileName"/> is a file of the standard header layer of <paramref name="rules"/> (full path, case insensitive).</summary>
        private static bool IsHeaderFile(string fileName, UdcDocumentRules rules)
        {
            foreach (var header in rules.HeaderFiles)
            {
                if (string.Equals(header, fileName, StringComparison.OrdinalIgnoreCase))
                    return true;
            }
            return false;
        }

        /// <summary>The rule source class of a UDC keyword for the cause lines: <c>header</c> (a standard-header file), <c>file</c>
        /// (any other source: the document or one of its includes), <c>none</c> (no rule location).</summary>
        private string RuleSourceClass(XSharpToken t)
        {
            var source = t.UDCLocation?.SourceName;
            if (string.IsNullOrEmpty(source))
                return "none";
            return _currentRules != null && IsHeaderFile(source, _currentRules) ? "header" : "file";
        }

        /// <summary>The old token of a lex alone is what the header's rules alone give: a UDC keyword exactly where a header match
        /// is (same span, original kind and rule), else no header match at its span.</summary>
        private static bool AgreesWithHeader(IToken o, IReadOnlyList<UdcMatch> header)
        {
            int length = o.StopIndex - o.StartIndex + 1;
            UdcMatch? found = null;
            foreach (var m in header)
            {
                if (m.Start == o.StartIndex && m.Length == length)
                {
                    found = m;
                    break;
                }
            }
            if (o.Type != XSharpLexer.UDC_KEYWORD)
                return found == null;
            return found != null && o is XSharpToken xt && found.Value.OriginalKind == OriginalType(o) && SameUdcRule(xt, found.Value.Rule);
        }

        /// <summary>The rule types of two UDC keywords are equal (true when one of them is no UDC keyword).</summary>
        private static bool SameUdcType(IToken o, IToken n)
        {
            if (o.Type != XSharpLexer.UDC_KEYWORD || n.Type != XSharpLexer.UDC_KEYWORD)
                return true;
            return !(o is XSharpToken a && n is XSharpToken b) || a.UDCType == b.UDCType;
        }

        /// <summary>The rule locations (UDCLocation: source name, line, column, text) of two UDC keywords are equal, none on both
        /// sides included (true when one of them is no UDC keyword).</summary>
        private static bool SameUdcLocation(IToken o, IToken n)
        {
            if (o.Type != XSharpLexer.UDC_KEYWORD || n.Type != XSharpLexer.UDC_KEYWORD || !(o is XSharpToken a && n is XSharpToken b))
                return true;
            var la = a.UDCLocation;
            var lb = b.UDCLocation;
            if (la == null || lb == null)
                return la == null && lb == null;
            return la.SourceName == lb.SourceName && la.Line == lb.Line && la.Column == lb.Column && la.Text == lb.Text;
        }

        /// <summary>A lex of a line alone without the zero width EOS and EOF at its end.</summary>
        private static List<IToken> WithoutEnd(IList<IToken> tokens)
        {
            var result = tokens.ToList();
            while (result.Count > 0 && result[result.Count - 1].StopIndex < result[result.Count - 1].StartIndex
                && (result[result.Count - 1].Type == XSharpLexer.EOS || result[result.Count - 1].Type == XSharpLexer.Eof))
            {
                result.RemoveAt(result.Count - 1);
            }
            return result;
        }

        /// <summary>The kind of a non-code line of the tree: excluded code, a text block, a comment, else a directive line.</summary>
        private static string ContextKind(IXsTokenSource s, int line)
        {
            var pieces = s.TokensOnLine(line, false);
            if (pieces.Any(p => p.Role == XsTokenRole.Excluded))
                return ContextFixExcluded;
            if (pieces.Any(p => p.Kind == XSharpLexer.TEXT_STRING_CONST))
                return ContextFixText;
            if (pieces.Any(p => p.Role == XsTokenRole.Comment || p.Role == XsTokenRole.DocComment))
                return ContextFixComment;
            return ContextFixDirective;
        }

        private static bool SameTokens(IList<IToken> a, IList<IToken> b)
        {
            if (a.Count != b.Count)
                return false;
            for (int i = 0; i < a.Count; i++)
            {
                if (DifferingMembers(a[i], b[i]) != null)
                    return false;
            }
            return true;
        }

        /// <summary>
        /// A cause of a whole differing line, null when the line is judged by its tokens: <c>old-line-quirk</c> when the old
        /// lexer's Line of a token is not the line the token starts on (its list holds a token of another line, or the tree's
        /// first token of the line is in the old list of the line before: after a string with a FoxPro ";" continuation the old
        /// lexer does not count the skipped line break) and the old tokens that really start on the line, regrouped, equal the
        /// tree's line in every member but Line (Column by the old-column-quirk rule, the other causes of a pair as on any line);
        /// <c>ctrl-z-eof</c> when the old line is the old lexer's EOF at a Ctrl-Z character (U+001A, where the old lexer ends
        /// the file) and only whitespace follows it in the text and on the tree's line.
        /// </summary>
        /// <param name="realLine">The old whole-file tokens that start on the line, in text order.</param>
        private static string LineCauseOf(string text, LexerTokenSource oldSource, int line, IList<IToken> oldTokens, IList<IToken> newTokens,
            IList<IToken> realLine)
        {
            // the old list holds a token of another line, or a token of this line has another Line (it is in another old list)
            bool misgrouped = oldTokens.Any(t => oldSource.LineOf(t.StartIndex) != line) || realLine.Any(t => t.Line != line + 1);
            if (misgrouped && RegroupedEqual(oldSource, line, realLine, newTokens))
                return OldLineQuirk;
            if (oldTokens.Count == 1 && oldTokens[0].Type == XSharpLexer.Eof && oldTokens[0].StartIndex < text.Length
                && text[oldTokens[0].StartIndex] == '\u001A'
                && text.Substring(oldTokens[0].StartIndex + 1).All(char.IsWhiteSpace)
                && newTokens.All(t => t.Type == XSharpLexer.Eof || t.Channel == XSharpLexer.Hidden))
            {
                return CtrlZEof;
            }
            return null;
        }

        /// <summary>
        /// The old tokens that start on <paramref name="line"/> (the whole-file list regrouped by start, in text order) pair
        /// up with the tree's tokens of the line, and every pair is equal or explained by <see cref="TokenCause"/> with Line not
        /// compared (the old Line is the wrong one here; the tree's must be the real one).
        /// </summary>
        private static bool RegroupedEqual(LexerTokenSource oldSource, int line, IList<IToken> realLine, IList<IToken> newTokens)
        {
            var regrouped = realLine;
            if (!PairUp(regrouped, newTokens))
                return false;
            int lineStart = oldSource.LineStart(line);
            for (int i = 0; i < regrouped.Count; i++)
            {
                if (newTokens[i].Line != line + 1)
                    return false;
                var members = DifferingMembers(regrouped[i], newTokens[i]);
                if (members == null || members == "Line")
                    continue;
                if (TokenCause(oldSource, regrouped, i, newTokens[i], lineStart, compareLine: false) == null)
                    return false;
            }
            return true;
        }

        /// <summary>Same count, and every pair has the same StartIndex and StopIndex.</summary>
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

        private static int OriginalType(IToken t) => t is XSharpToken xt && xt.Original != null ? xt.Original.Type : t.Type;

        /// <summary>The members of SeamFixtures.AssertSameTokens that differ (comma separated), null when none does; of two UDC
        /// keywords also the rule type and location (UDCType, UDCLocation).</summary>
        internal static string DifferingMembers(IToken o, IToken n)
        {
            var members = new List<string>();
            if (o.Type != n.Type)
                members.Add("Type");
            if (o.Text != n.Text)
                members.Add("Text");
            if (o.StartIndex != n.StartIndex)
                members.Add("StartIndex");
            if (o.StopIndex != n.StopIndex)
                members.Add("StopIndex");
            if (o.Line != n.Line)
                members.Add("Line");
            if (o.Column != n.Column)
                members.Add("Column");
            if (o.Channel != n.Channel)
                members.Add("Channel");
            if (o.Type == XSharpLexer.UDC_KEYWORD && n.Type == XSharpLexer.UDC_KEYWORD && OriginalType(o) != OriginalType(n))
                members.Add("Original.Type");
            // the rule of a UDC keyword (Goto Definition and quick info)
            if (!SameUdcType(o, n))
                members.Add("UDCType");
            if (!SameUdcLocation(o, n))
                members.Add("UDCLocation");
            return members.Count == 0 ? null : string.Join(",", members);
        }

        /// <summary>
        /// The cause of a differing pair (same StartIndex and StopIndex) of area lines, null when unexplained: a differing Column
        /// must be the old lexer's quirk (the tree's column is the real one; the old token is on the line behind a token over
        /// several lines, or right behind a line continuation); Text, Line and Channel must be equal; then a UDC pair whose plain
        /// side has the UDC side's Original type (udc-wordlist), an old VSParser-only keyword against a new ID
        /// (vsparser-keyword), or the same type (and Original type) with only the Column quirk (old-column-quirk).
        /// </summary>
        private static string TokenCause(LexerTokenSource oldSource, IList<IToken> oldTokens, int index, IToken n, int lineStart,
            bool compareLine = true)
        {
            var o = oldTokens[index];
            string columnCause = null;
            // every member of R2 on every token, EOF included (the corpus test does the same)
            if (o.Column != n.Column)
            {
                bool treeRight = n.Column == n.StartIndex - lineStart;
                bool afterMultiLine = oldSource.TokenAt(lineStart).Start < lineStart;
                if (!treeRight || !(afterMultiLine || AfterSemicolon(oldTokens, index)))
                    return null;
                columnCause = OldColumnQuirk;
            }
            if ((compareLine && o.Line != n.Line) || o.Channel != n.Channel)
                return null;
            if (o.Text != n.Text)
            {
                if (o.Type != n.Type || o.Text != LexerText(n.Type, n.Text))
                    return null;
                return LexerTextCause;
            }
            bool oldUdc = o.Type == XSharpLexer.UDC_KEYWORD;
            bool newUdc = n.Type == XSharpLexer.UDC_KEYWORD;
            if (oldUdc != newUdc)
                return (oldUdc ? OriginalType(o) == n.Type : OriginalType(n) == o.Type) ? UdcWordList : null;
            if (o.Type != n.Type)
                return !oldUdc && s_vsParserKeywords.Contains(o.Type) && n.Type == XSharpLexer.ID ? VsParserKeyword : null;
            if (oldUdc && (OriginalType(o) != OriginalType(n) || !SameUdcType(o, n) || !SameUdcLocation(o, n)))
                return null;
            return columnCause;
        }

        /// <summary>An earlier token of the line is a ";" (statement separator, line continuation, or a ";" in a directive or excluded
        /// line): behind it the old lexer's columns run one short per ";".</summary>
        private static bool AfterSemicolon(IList<IToken> tokens, int index)
        {
            for (int i = 0; i < index; i++)
            {
                var text = tokens[i].Text;
                if (text != null && text.StartsWith(";", StringComparison.Ordinal))
                    return true;
            }
            return false;
        }

        /// <summary>
        /// The text the old lexer gives a token of <paramref name="type"/> whose source text is <paramref name="text"/> (its text
        /// builder, XSharpLexerCode): the '_' digit separators of a number removed, and in a
        /// string literal a doubled closing quote read as one quote and a FoxPro ";" continuation skipped.
        /// </summary>
        internal static string LexerText(int type, string text)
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
                    // a FoxPro ";" continuation inside a string: the lexer skips it up to and with the line break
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

        /// <summary>
        /// For a ";" at <paramref name="i"/> inside a string: the position behind the line break when only blanks, optionally
        /// followed by a "&amp;&amp;" or "//" comment, lie between them (XSharpLexerCode's FoxPro string continuation); else -1.
        /// A string can only hold a line break in that case.
        /// </summary>
        internal static int ContinuationEnd(string text, int i)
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

        private static bool HasDirectiveOrExcluded(IList<IToken> tokens)
            => tokens.Any(t => t.Channel == XSharpLexer.PREPROCESSORCHANNEL || t.Channel == XSharpLexer.DEFOUTCHANNEL);

        /// <summary>Every character the tokens of one side cover is covered by the other side with the same type and
        /// channel.</summary>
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

        /// <summary>A token of area lines: kind, channel, span, line and column; the text only with text.</summary>
        private string ShowToken(IToken t)
        {
            var sb = new StringBuilder();
            sb.Append(KindName(t.Type));
            if (t.Type == XSharpLexer.UDC_KEYWORD)
                sb.Append('(').Append(KindName(OriginalType(t))).Append(')');
            sb.Append("/ch").Append(t.Channel.ToString(CultureInfo.InvariantCulture))
                .Append(' ').Append(t.StartIndex.ToString(CultureInfo.InvariantCulture)).Append("..").Append(t.StopIndex.ToString(CultureInfo.InvariantCulture))
                .Append(" L").Append(t.Line.ToString(CultureInfo.InvariantCulture)).Append('C').Append(t.Column.ToString(CultureInfo.InvariantCulture));
            if (_withText && t.Text != null)
                sb.Append(" \"").Append(OneLine(t.Text.Length > 40 ? t.Text.Substring(0, 40) : t.Text)).Append('"');
            if (t.Type == XSharpLexer.UDC_KEYWORD && t is XSharpToken xt && xt.UDCLocation != null)
            {
                // the rule of a UDC keyword (type, line, column, source class; the file name only with text)
                var location = xt.UDCLocation;
                sb.Append(" rule ").Append(xt.UDCType.ToString(CultureInfo.InvariantCulture))
                    .Append(" L").Append(location.Line.ToString(CultureInfo.InvariantCulture)).Append('C').Append(location.Column.ToString(CultureInfo.InvariantCulture))
                    .Append(' ').Append(RuleSourceClass(xt));
                if (_withText)
                    sb.Append(' ').Append(location.SourceName ?? "<none>");
            }
            return sb.ToString();
        }

        // ---- the output --------------------------------------------------------------------------------------------------

        private string Describe(IXsTokenSource s, XsToken piece)
        {
            var sb = new StringBuilder();
            sb.Append(KindName(piece.Kind)).Append('/').Append(piece.Role);
            if (piece.IsUdcKeyword)
                sb.Append("/udc");
            sb.Append(' ').Append(piece.Start.ToString(CultureInfo.InvariantCulture)).Append('+').Append(piece.Length.ToString(CultureInfo.InvariantCulture));
            if (_withText && piece.Length > 0)
            {
                var text = s.GetText(piece.Start, Math.Min(piece.Length, 40));
                sb.Append(" \"").Append(OneLine(text)).Append('"');
            }
            return sb.ToString();
        }

        /// <summary>The pieces of the line on both sides (for a flags difference).</summary>
        private string LineDetail(IXsTokenSource oldSource, IXsTokenSource newSource, int line)
        {
            return "\told [" + string.Join(" ", oldSource.TokensOnLine(line, false).Select(p => Describe(oldSource, p))) + "]"
                + "\tnew [" + string.Join(" ", newSource.TokensOnLine(line, false).Select(p => Describe(newSource, p))) + "]";
        }

        private void WritePieces(string label, IXsTokenSource oldSource, IXsTokenSource newSource)
        {
            var sb = new StringBuilder();
            sb.Append(label).Append("\r\n");
            int lines = Math.Max(oldSource.LineCount, newSource.LineCount);
            for (int line = 0; line < lines; line++)
            {
                var o = oldSource.TokensOnLine(line, false);
                var n = newSource.TokensOnLine(line, false);
                bool same = o.Count == n.Count && o.Zip(n, SamePiece).All(b => b);
                sb.Append(same ? "  " : "* ").Append((line + 1).ToString(CultureInfo.InvariantCulture)).Append("\r\n");
                sb.Append("    old ").Append(string.Join(" ", o.Select(p => Describe(oldSource, p)))).Append("\r\n");
                if (!same)
                    sb.Append("    new ").Append(string.Join(" ", n.Select(p => Describe(newSource, p)))).Append("\r\n");
            }
            Directory.CreateDirectory(PiecesDir);
            File.WriteAllText(System.IO.Path.Combine(PiecesDir, _files.Count.ToString("D5", CultureInfo.InvariantCulture) + ".txt"), sb.ToString(), new UTF8Encoding(false));
        }

        private static string KindName(int kind)
        {
            if (kind < 0)
                return "EOF";
            var name = XSharpLexer.DefaultVocabulary.GetSymbolicName(kind);
            return string.IsNullOrEmpty(name) ? kind.ToString(CultureInfo.InvariantCulture) : name;
        }

        private static string OneLine(string text)
            => text.Replace("\\", "\\\\").Replace("\r", "\\r").Replace("\n", "\\n").Replace("\t", "\\t");

        /// <summary>The header of colorseam.tsv: the file columns, then one count column per area and cause (area.cause).</summary>
        public static string TsvHeader
            => "file\tscope\tlines\tnewCrash\tcolorsEqual\tflagsEqual\tregionsEqual\tlinesEqual\toldSelfCheck\t"
                + string.Join("\t", Areas.SelectMany(a => Causes.Select(c => a + "." + c)))
                + "\t" + string.Join("\t", ContextFixes) + "\tudcLocationOnlyOld\tlexline.file-rules\tlexline.other"
                + "\tudc.statements\tudc.matches\tudc.oldMarks\tudc.buildMs\tudc.built\tudc.headerBuilt"
                + "\ttree-only.invalid-code\tmatcher-only.keyword-first\tudc-tree-matcher.other";

        /// <summary>Writes colorseam.tsv (one line per file), colorseam-causes.txt (one line per difference) and
        /// colorseam-summary.txt (the summary per scope) to <paramref name="outDir"/>.</summary>
        /// <returns>The summary.</returns>
        public string Write(string outDir)
        {
            Directory.CreateDirectory(outDir);
            var utf8 = new UTF8Encoding(false);
            var tsv = new StringBuilder();
            tsv.Append(TsvHeader).Append("\r\n");
            var causes = new StringBuilder();
            foreach (var f in _files)
            {
                tsv.Append(f.Label).Append('\t').Append(f.Scope).Append('\t').Append(f.Lines).Append('\t').Append(Bool(f.NewCrash != null))
                    .Append('\t').Append(Bool(f.ColorsEqual)).Append('\t').Append(Bool(f.FlagsEqual)).Append('\t').Append(Bool(f.RegionsEqual))
                    .Append('\t').Append(Bool(f.LinesEqual)).Append('\t').Append(Bool(f.OldSelfCheck || f.NewCrash != null));
                foreach (var area in Areas)
                {
                    foreach (var cause in Causes)
                        tsv.Append('\t').Append(f.Count(area, cause).ToString(CultureInfo.InvariantCulture));
                }
                foreach (var kind in ContextFixes)
                    tsv.Append('\t').Append(f.ContextFix(kind).ToString(CultureInfo.InvariantCulture));
                tsv.Append('\t').Append(f.UdcLocationOnlyOld.ToString(CultureInfo.InvariantCulture))
                    .Append('\t').Append(f.LexLineFileRules.ToString(CultureInfo.InvariantCulture))
                    .Append('\t').Append(f.LexLineOther.ToString(CultureInfo.InvariantCulture));
                tsv.Append('\t').Append(f.UdcStatements.ToString(CultureInfo.InvariantCulture))
                    .Append('\t').Append(f.UdcMatches.ToString(CultureInfo.InvariantCulture))
                    .Append('\t').Append(f.UdcOldMarks.ToString(CultureInfo.InvariantCulture))
                    .Append('\t').Append(f.UdcBuildMs.ToString("0.###", CultureInfo.InvariantCulture))
                    .Append('\t').Append(Bool(f.UdcBuilt)).Append('\t').Append(Bool(f.UdcHeaderBuilt))
                    .Append('\t').Append(f.UdcTreeOnlyInvalidCode.ToString(CultureInfo.InvariantCulture))
                    .Append('\t').Append(f.UdcMatcherOnlyKeywordFirst.ToString(CultureInfo.InvariantCulture))
                    .Append('\t').Append(f.UdcTreeMatcherOther.ToString(CultureInfo.InvariantCulture));
                tsv.Append("\r\n");
                foreach (var line in f.CauseLines)
                    causes.Append(line).Append("\r\n");
            }
            File.WriteAllText(Path.Combine(outDir, "colorseam.tsv"), tsv.ToString(), utf8);
            File.WriteAllText(Path.Combine(outDir, "colorseam-causes.txt"), causes.ToString(), utf8);
            var summary = Summary();
            File.WriteAllText(Path.Combine(outDir, "colorseam-summary.txt"), summary, utf8);
            return summary;
        }

        /// <summary>One line for all files and one per scope class: files, equal colors / flags / regions, the counts per cause.</summary>
        public string Summary()
        {
            var sb = new StringBuilder();
            sb.Append(SummaryLine("all", _files)).Append("\r\n");
            foreach (var group in _files.GroupBy(f => f.Scope).OrderBy(g => g.Key, StringComparer.Ordinal))
            {
                if (group.Key.Length > 0)
                    sb.Append(SummaryLine(group.Key, group.ToList())).Append("\r\n");
            }
            sb.Append(UdcTimingSummary()).Append("\r\n");
            sb.Append(string.Format(CultureInfo.InvariantCulture, "other {0}, old self-check failures {1}: exit {2}", OtherCount, SelfCheckFailures, ExitCode));
            return sb.ToString();
        }

        /// <summary>
        /// Area udc over the run: the statement matches (count, p50 / p95 / max ms), the rule-set builds that built the header layer
        /// (its time includes the file layer) and those that built the file layer only, and the matcher's pass bound hits.
        /// </summary>
        public string UdcTimingSummary()
        {
            var headerBuilds = _files.Where(f => f.UdcBuilt && f.UdcHeaderBuilt).Select(f => f.UdcBuildMs).ToList();
            var fileBuilds = _files.Where(f => f.UdcBuilt && !f.UdcHeaderBuilt).Select(f => f.UdcBuildMs).ToList();
            return string.Format(CultureInfo.InvariantCulture,
                "udc: statements {0}, matches {1}, old marks {2}; match ms {3}; build header+file ms {4}; build file layer ms {5}; cached {6}; pass limit hits {7}",
                _files.Sum(f => f.UdcStatements), _files.Sum(f => f.UdcMatches), _files.Sum(f => f.UdcOldMarks), Percentiles(_udcMatchMs),
                Percentiles(headerBuilds), Percentiles(fileBuilds), _files.Count(f => f.UdcBuildMs >= 0 && !f.UdcBuilt),
                UdcDocumentRules.MatchPassLimitHits - _udcPassLimitHitsBefore);
        }

        /// <summary>"n N p50 x p95 y max z" (nearest rank), "n 0" for none.</summary>
        private static string Percentiles(List<double> values)
        {
            if (values.Count == 0)
                return "n 0";
            var sorted = values.OrderBy(v => v).ToList();
            double At(double q) => sorted[Math.Max(0, (int)Math.Ceiling(q * sorted.Count) - 1)];
            return string.Format(CultureInfo.InvariantCulture, "n {0} p50 {1:0.000} p95 {2:0.000} max {3:0.000}", sorted.Count, At(0.5), At(0.95), sorted[sorted.Count - 1]);
        }

        private static string SummaryLine(string name, IReadOnlyCollection<ColorSeamFile> files)
        {
            var compared = files.Where(f => f.NewCrash == null).ToList();
            var sb = new StringBuilder();
            sb.Append(string.Format(CultureInfo.InvariantCulture, "{0}: {1} files ({2} new parse failed); equal colors {3}, flags {4}, regions {5}, lines {6}",
                name, files.Count, files.Count - compared.Count,
                compared.Count(f => f.ColorsEqual), compared.Count(f => f.FlagsEqual), compared.Count(f => f.RegionsEqual), compared.Count(f => f.LinesEqual)));
            foreach (var cause in Causes)
            {
                sb.Append(string.Format(CultureInfo.InvariantCulture, "; {0} {1} (colors {2}, flags {3}, regions {4}, lines {5}, parse {6}; files {7})",
                    cause, files.Sum(f => f.Count(cause)), files.Sum(f => f.Count(ColorArea, cause)),
                    files.Sum(f => f.Count(FlagArea, cause)), files.Sum(f => f.Count(RegionArea, cause)), files.Sum(f => f.Count(LineArea, cause)),
                    files.Sum(f => f.Count(ParseArea, cause)), files.Count(f => f.Count(cause) > 0)));
            }
            foreach (var kind in ContextFixes)
            {
                sb.Append(string.Format(CultureInfo.InvariantCulture, "; {0} {1} (files {2})", kind, files.Sum(f => f.ContextFix(kind)),
                    files.Count(f => f.ContextFix(kind) > 0)));
            }
            sb.Append(string.Format(CultureInfo.InvariantCulture, "; udc location only old {0}", files.Sum(f => f.UdcLocationOnlyOld)));
            sb.Append(string.Format(CultureInfo.InvariantCulture, "; lexline file-rules {0} (files {1}), other {2} (files {3})",
                files.Sum(f => f.LexLineFileRules), files.Count(f => f.LexLineFileRules > 0),
                files.Sum(f => f.LexLineOther), files.Count(f => f.LexLineOther > 0)));
            sb.Append(string.Format(CultureInfo.InvariantCulture,
                "; tree-only.invalid-code {0} (files {1}), matcher-only.keyword-first {2} (files {3}), udc-tree-matcher.other {4} (files {5})",
                files.Sum(f => f.UdcTreeOnlyInvalidCode), files.Count(f => f.UdcTreeOnlyInvalidCode > 0),
                files.Sum(f => f.UdcMatcherOnlyKeywordFirst), files.Count(f => f.UdcMatcherOnlyKeywordFirst > 0),
                files.Sum(f => f.UdcTreeMatcherOther), files.Count(f => f.UdcTreeMatcherOther > 0)));
            sb.Append(string.Format(CultureInfo.InvariantCulture, "; old self-check failures {0}", compared.Count(f => !f.OldSelfCheck)));
            return sb.ToString();
        }

        private static string Bool(bool value) => value ? "true" : "false";
    }
}
