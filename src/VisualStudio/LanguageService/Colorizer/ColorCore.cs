//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using System.Collections.Generic;

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>The colors the classifier distinguishes (one classification type each, mapped in XSharpClassifier).</summary>
    internal enum XsColorKind
    {
        None,
        Keyword,
        Identifier,
        Comment,
        String,
        Number,
        Literal,
        Operator,
        Preprocessor,
        Excluded,
        TextBlock,
    }

    /// <summary>The result of <see cref="ColorCore.ClassifyAll"/>; reusable (Reset keeps the capacity).</summary>
    internal sealed class ColorResult
    {
        /// <summary>Lexical flags per line 0..LineCount (the entry LineCount exists for a flag on the line after the last
        /// one). An entry holding StartsWithAttribute is assigned, any other non-empty entry OR-ed (see FlagsOf).</summary>
        internal LineFlags[] Flags = new LineFlags[0];
        internal int FlagCount;
        internal readonly List<(int Start, int Length, XsColorKind Kind)> Colors = new List<(int Start, int Length, XsColorKind Kind)>();
        internal readonly List<(int Start, int Length, bool IsStart)> Regions = new List<(int Start, int Length, bool IsStart)>();
        /// <summary>Indexes of the identifier pieces (for LexerTokenSource the index of the IToken).</summary>
        internal readonly List<int> IdentifierPieces = new List<int>();

        internal void Reset(int flagCount)
        {
            if (Flags.Length < flagCount)
                Flags = new LineFlags[flagCount];
            else
                System.Array.Clear(Flags, 0, flagCount);
            FlagCount = flagCount;
            Colors.Clear();
            Regions.Clear();
            IdentifierPieces.Clear();
        }
    }

    /// <summary>The regions one piece added to the lexer regions: one (#region, #endregion) or two (a block comment, a run).</summary>
    internal readonly struct LexerRegionEntry
    {
        internal LexerRegionEntry((int Start, int Length, bool IsStart) first, (int Start, int Length, bool IsStart) second, int count)
        {
            First = first;
            Second = second;
            Count = count;
        }

        internal readonly (int Start, int Length, bool IsStart) First;
        internal readonly (int Start, int Length, bool IsStart) Second;
        internal readonly int Count;

        /// <summary>A run of #include, #define, DEFINE, //, /// or USING lines: First is its first piece, Second the end of its last line.</summary>
        internal bool IsRun => Count == 2 && Second.Start != First.Start;

        internal LexerRegionEntry Shifted(int delta) => new LexerRegionEntry((First.Start + delta, First.Length, First.IsStart),
            (Second.Start + delta, Second.Length, Second.IsStart), Count);
    }

    /// <summary>
    /// The lexer regions of one version (<see cref="ColorCore.LexerRegionSetOf"/>, <see cref="ColorCore.LexerRegionsAfterEdit"/>):
    /// the entries in the order the pieces added them, and the options they were computed with. Immutable.
    /// </summary>
    internal sealed class LexerRegionSet
    {
        internal LexerRegionSet(LexerRegionEntry[] entries, bool isFoxPro, bool disableRegions, bool incremental, int walkedLines = 0)
        {
            Entries = entries;
            IsFoxPro = isFoxPro;
            DisableRegions = disableRegions;
            Incremental = incremental;
            WalkedLines = walkedLines;
        }

        internal readonly LexerRegionEntry[] Entries;
        internal readonly bool IsFoxPro;
        internal readonly bool DisableRegions;
        /// <summary>Derived from the previous version's regions (not a walk over the whole file).</summary>
        internal readonly bool Incremental;
        /// <summary>For an incremental set: the lines the re-walk visited (from its start line to the line where it was back in
        /// step, or to the end of the file); a diagnostic.</summary>
        internal readonly int WalkedLines;

        private int[] _runEndMax;

        /// <summary>
        /// The index of the first entry that starts before <paramref name="position"/> and is a run that ends at or behind
        /// it (the one with the earliest start), or -1. Two binary searches: the entries are in the order of their starts, and the
        /// largest run end up to each entry (computed once per set) only grows.
        /// </summary>
        internal int FirstRunReaching(int position)
        {
            var entries = Entries;
            var runEndMax = System.Threading.Volatile.Read(ref _runEndMax);
            if (runEndMax == null)
            {
                runEndMax = new int[entries.Length];
                int max = -1;
                for (int i = 0; i < entries.Length; i++)
                {
                    if (entries[i].IsRun && entries[i].Second.Start > max)
                        max = entries[i].Second.Start;
                    runEndMax[i] = max;
                }
                // a race computes it twice (the same content)
                System.Threading.Volatile.Write(ref _runEndMax, runEndMax);
            }
            // the entries that start before the position: 0 .. before - 1
            int low = 0, high = entries.Length;
            while (low < high)
            {
                int mid = (low + high) >> 1;
                if (entries[mid].First.Start < position)
                    low = mid + 1;
                else
                    high = mid;
            }
            int before = low;
            // the first of them whose largest run end so far reaches the position: that entry is the run
            low = 0;
            high = before;
            while (low < high)
            {
                int mid = (low + high) >> 1;
                if (runEndMax[mid] >= position)
                    high = mid;
                else
                    low = mid + 1;
            }
            return low < before ? low : -1;
        }

        /// <summary>The regions as <see cref="ColorCore.LexerRegions"/> returns them.</summary>
        internal IEnumerable<(int Start, int Length, bool IsStart)> Regions
        {
            get
            {
                foreach (var entry in Entries)
                {
                    yield return entry.First;
                    if (entry.Count > 1)
                        yield return entry.Second;
                }
            }
        }
    }

    /// <summary>
    /// The colorizer core: colors, lexical line flags, lexer regions and identifiers of a buffer version,
    /// computed from an <see cref="IXsTokenSource"/> only (no VS types). A pure move of the logic of the classifier's
    /// ClassifyToken, the line-flag part of BuildColorClassifications, ScanForRegion / ScanForLastToken and the identifier
    /// collection; the comments name the old code where a rule is not obvious.
    /// <para>"Pieces in order" means every piece once, at its start line (a multi-line piece is skipped on the later lines
    /// it touches), which is the order of the old token list.</para>
    /// </summary>
    internal static class ColorCore
    {
        /// <summary>
        /// <paramref name="lines"/> (0 based, ascending, no duplicates) as ranges of consecutive lines, in order: the
        /// spans of a repaint of exactly those lines.
        /// </summary>
        internal static IReadOnlyList<(int First, int Last)> LineRanges(IReadOnlyList<int> lines)
        {
            var ranges = new List<(int First, int Last)>();
            int i = 0;
            while (i < lines.Count)
            {
                int first = lines[i];
                int last = first;
                while (i + 1 < lines.Count && lines[i + 1] == last + 1)
                {
                    i++;
                    last = lines[i];
                }
                i++;
                ranges.Add((first, last));
            }
            return ranges;
        }

        /// <summary>
        /// The color spans of the pieces that start on <paramref name="firstLine"/>..<paramref name="lastLine"/>, plus a
        /// multi-line piece that starts before <paramref name="firstLine"/> and reaches into it, in text order.
        /// </summary>
        internal static IEnumerable<(int Start, int Length, XsColorKind Kind)> ColorsOnLines(IXsTokenSource s, int firstLine, int lastLine)
        {
            if (firstLine < 0)
                firstLine = 0;
            var cursor = new Cursor(s, firstLine, true);
            bool havePrevious = false;
            XsToken previous = default;
            while (cursor.Valid && cursor.Line <= lastLine)
            {
                var token = cursor.Token;
                if (!havePrevious && token.Kind == XSharpLexer.BRACKETED_STRING_CONST && cursor.Line > 0)
                {
                    // only a bracketed string looks at the token before it: find it before the range (lazily)
                    havePrevious = FindPreviousSignificant(s, token.Start, out previous);
                }
                var kind = Classify(token, havePrevious, previous);
                if (kind != XsColorKind.None)
                    yield return (token.Start, token.Length, kind);
                if (!token.IsHidden)
                {
                    // old code: lastToken = every token that is not on the hidden channel
                    previous = token;
                    havePrevious = true;
                }
                cursor.MoveNext();
            }
        }

        /// <summary>
        /// The lexical flags of <paramref name="line"/> (0 based) as the old classifier left them after its token loop:
        /// Preprocessor, Inactive, IsContinued, SingleLineComments, MultiLineComments, DocComments, TextBlock and
        /// StartsWithAttribute. The entity flags stay with RegisterEntityBoundaries.
        /// <para>The old code set StartsWithAttribute with an assignment (XSharpLineInfo.Set) when it met the first token
        /// of a line that is a '[': the flags that earlier tokens had set on that line (IsContinued, TextBlock, comment
        /// lines) were dropped then. When the result holds StartsWithAttribute the caller must assign it, else OR it.</para>
        /// </summary>
        internal static LineFlags FlagsOf(IXsTokenSource s, int line)
        {
            if (line < 0)
                return LineFlags.None;
            // flags from pieces that start before the line (in token order they come before the first piece of the line)
            var before = LineFlags.None;
            // flags from pieces that start on the line
            var own = LineFlags.None;
            bool startsWithAttribute = false;
            var previousLine = s.TokensOnLine(line - 1, false);
            for (int i = 0; i < previousLine.Count; i++)
            {
                var token = previousLine[i];
                // the first piece may have started on an earlier line (FlagsFor needs the exact line only for two kinds)
                int startLine = i == 0 && NeedsStartLine(token) ? s.LineOf(token.Start) : line - 1;
                before |= FlagsFor(s, token, startLine, line);
            }
            var tokens = s.TokensOnLine(line, false);
            bool first = true;
            for (int i = 0; i < tokens.Count; i++)
            {
                var token = tokens[i];
                if (i == 0 && StartsBefore(previousLine, token))
                {
                    int startLine = NeedsStartLine(token) ? s.LineOf(token.Start) : line - 1;
                    before |= FlagsFor(s, token, startLine, line);
                    continue;
                }
                if (first)
                {
                    first = false;
                    startsWithAttribute = token.Kind == XSharpLexer.LBRKT;
                }
                own |= FlagsFor(s, token, line, line);
            }
            if (startsWithAttribute)
                return LineFlags.StartsWithAttribute | own;
            return before | own;
        }

        /// <summary>
        /// The lexer regions in the order the old classifier added them: #region / #endregion, block comments (a start
        /// and a stop on the same span) and runs of #include, #define, DEFINE (FoxPro), //, /// and USING lines.
        /// IsStart tells the region start from the stop classification.
        /// </summary>
        internal static IEnumerable<(int Start, int Length, bool IsStart)> LexerRegions(IXsTokenSource s, bool isFoxPro = false, bool disableRegions = false)
        {
            var runs = RunState.Create();
            var cursor = new Cursor(s, 0, false);
            while (cursor.Valid)
            {
                var token = cursor.Token;
                int count = RegionsFor(s, token, cursor.Line, cursor.Index, isFoxPro, disableRegions, ref runs, out var first, out var second);
                if (count > 0)
                    yield return first;
                if (count > 1)
                    yield return second;
                cursor.MoveNext();
            }
        }

        /// <summary>
        /// <see cref="LexerRegions"/> of the whole source as a <see cref="LexerRegionSet"/>: the same regions in the same
        /// order, grouped by the piece that added them, so that the next version can reuse them (<see cref="LexerRegionsAfterEdit"/>).
        /// </summary>
        internal static LexerRegionSet LexerRegionSetOf(IXsTokenSource s, bool isFoxPro, bool disableRegions)
        {
            var entries = new List<LexerRegionEntry>();
            var runs = RunState.Create();
            var cursor = new Cursor(s, 0, false);
            while (cursor.Valid)
            {
                AddRegionEntry(s, cursor, isFoxPro, disableRegions, ref runs, entries);
                cursor.MoveNext();
            }
            return new LexerRegionSet(entries.ToArray(), isFoxPro, disableRegions, false);
        }

        /// <summary>
        /// The lexer regions of <paramref name="current"/> derived from those of <paramref name="previous"/>, the version
        /// the edit started from, without a walk over the whole file. Equal (same order, starts, lengths, IsStart) to
        /// <see cref="LexerRegions"/> over <paramref name="current"/>, provided that every piece outside the window is the piece of
        /// the previous version at the same place (shifted by the length delta behind it), which an incremental reparse gives when
        /// the window holds the edits and the re-parsed range.
        /// <para>The regions added by pieces in front of the re-walk start are kept, the window is walked again with a fresh run
        /// state, and the regions behind the point where the walk is back in step are shifted:</para>
        /// <list type="bullet">
        /// <item>the re-walk starts at the start of a line Ls on or before the window's first line F; F and Ls are lines whose first
        /// piece starts on them (in both versions for F), no run of the previous version starts before Ls and ends on Ls or later (so a
        /// fresh run state equals the state of a walk from the file start: every last-run position is before Ls), and the run scan of
        /// any piece before Ls reads only pieces that end at or before the window start, which are the previous version's (the scan
        /// of a run that ends before Ls stops at the first piece that is not white space on a later line and looks two pieces past
        /// it, so the first such piece from Ls on and the two behind it must end there; Ls is F itself when they do);</item>
        /// <item>the walk is back in step at the start P of a line at or behind the window end whose first piece starts on it, when no
        /// run of the re-walk reaches P, P - delta is a line start of the previous version, and no run of the previous version that
        /// started at or behind Ls reaches P - delta: from there both walks start from an empty run state over the same pieces.</item>
        /// </list>
        /// Null when the conditions of an exact window are not given (no previous regions, other options, a window outside the
        /// text, a line start that differs): the caller then walks the whole file.
        /// </summary>
        /// <param name="windowStart">Start of the window in <paramref name="current"/>: the first changed or re-parsed character.</param>
        /// <param name="windowEnd">End of the window in <paramref name="current"/> (exclusive): behind the last changed or re-parsed
        /// character; the text from here on is the previous version's text from windowEnd - delta on.</param>
        /// <param name="delta">The length of <paramref name="current"/>'s text minus the length of <paramref name="previous"/>'s.</param>
        internal static LexerRegionSet LexerRegionsAfterEdit(IXsTokenSource previous, LexerRegionSet previousRegions, IXsTokenSource current,
            int windowStart, int windowEnd, int delta, bool isFoxPro, bool disableRegions)
        {
            if (previous == null || previousRegions == null || current == null || previousRegions.IsFoxPro != isFoxPro
                || previousRegions.DisableRegions != disableRegions || windowStart < 0 || windowEnd < windowStart
                || windowEnd - delta < windowStart)
            {
                return null;
            }
            // F: the window's first line, a line whose first piece starts on it in both versions (the text in front of the window
            // is the same, so the line numbers up to F are too)
            int first = current.LineOf(windowStart);
            while (first > 0 && (StartsOnEarlierLine(current, first) || StartsOnEarlierLine(previous, first)))
                first--;
            if (!LineStart(current, first, out int firstStart) || !LineStart(previous, first, out int previousFirstStart) || firstStart != previousFirstStart)
                return null;
            var old = previousRegions.Entries;
            // Ls: the re-walk start
            int line = first;
            int lineStart;
            while (true)
            {
                while (line > 0 && StartsOnEarlierLine(current, line))
                    line--;
                if (!LineStart(current, line, out lineStart))
                    return null;
                if (line == 0)
                    break;
                // a previous run that starts before Ls and ends on Ls or later: start at the line of the earliest one
                int reaching = previousRegions.FirstRunReaching(lineStart);
                if (reaching >= 0)
                {
                    int earliest = current.LineOf(old[reaching].First.Start);
                    if (earliest < line)
                    {
                        line = earliest;
                        continue;
                    }
                }
                // the pieces in front of the window are the previous version's, so the scan may read up to the window
                // start (it holds for F itself when the window starts behind the first pieces of its line)
                if (!ScanStaysBefore(current, line, windowStart))
                {
                    line--;
                    continue;
                }
                break;
            }
            var entries = new List<LexerRegionEntry>(old.Length + 8);
            int kept = 0;
            while (kept < old.Length && old[kept].First.Start < lineStart)
                entries.Add(old[kept++]);
            var runs = RunState.Create();
            var cursor = new Cursor(current, line, false);
            int next = kept;            // the previous entries up to the candidate P - delta (dropped)
            int previousRunEnd = -1;    // the largest stop of a previous run among them
            int lastLine = -1;
            while (cursor.Valid)
            {
                if (cursor.Line != lastLine)
                {
                    lastLine = cursor.Line;
                    int p = cursor.Token.Start;
                    if (cursor.Index == 0 && p >= windowEnd && runs.AllBefore(p))
                    {
                        int pPrevious = p - delta;
                        while (next < old.Length && old[next].First.Start < pPrevious)
                        {
                            if (old[next].IsRun && old[next].Second.Start > previousRunEnd)
                                previousRunEnd = old[next].Second.Start;
                            next++;
                        }
                        if (previousRunEnd < pPrevious && IsLineStart(previous, pPrevious))
                        {
                            // back in step: the previous regions from P - delta on, shifted
                            for (; next < old.Length; next++)
                                entries.Add(old[next].Shifted(delta));
                            return new LexerRegionSet(entries.ToArray(), isFoxPro, disableRegions, true, cursor.Line - line);
                        }
                    }
                }
                AddRegionEntry(current, cursor, isFoxPro, disableRegions, ref runs, entries);
                cursor.MoveNext();
            }
            // walked to the end of the file
            return new LexerRegionSet(entries.ToArray(), isFoxPro, disableRegions, true, current.LineCount - line);
        }

        /// <summary>The regions that the piece under <paramref name="cursor"/> adds, as one entry (none when it adds none).</summary>
        private static void AddRegionEntry(IXsTokenSource s, Cursor cursor, bool isFoxPro, bool disableRegions, ref RunState runs, List<LexerRegionEntry> entries)
        {
            int count = RegionsFor(s, cursor.Token, cursor.Line, cursor.Index, isFoxPro, disableRegions, ref runs, out var first, out var second);
            if (count > 0)
                entries.Add(new LexerRegionEntry(first, second, count));
        }

        /// <summary>True when the first piece of <paramref name="line"/> started on an earlier line (or the line has no piece).</summary>
        private static bool StartsOnEarlierLine(IXsTokenSource s, int line)
        {
            var tokens = s.TokensOnLine(line, false);
            if (tokens.Count == 0)
                return true;
            return line > 0 && StartsBefore(s.TokensOnLine(line - 1, false), tokens[0]);
        }

        /// <summary>The start of <paramref name="line"/>: the start of its first piece, which must start on it.</summary>
        private static bool LineStart(IXsTokenSource s, int line, out int start)
        {
            start = -1;
            if (line < 0 || line >= s.LineCount || StartsOnEarlierLine(s, line))
                return false;
            start = s.TokensOnLine(line, false)[0].Start;
            return true;
        }

        /// <summary>True when <paramref name="position"/> is the start of a line of <paramref name="s"/> whose first piece starts there.</summary>
        private static bool IsLineStart(IXsTokenSource s, int position)
        {
            int line = s.LineOf(position);
            return LineStart(s, line, out int start) && start == position;
        }

        /// <summary>
        /// True when the run scan of any piece before <paramref name="line"/> (of a run that ends before it) reads only pieces that
        /// end at or before <paramref name="limit"/>: the first piece from the line on that is not white space and the two behind it.
        /// </summary>
        private static bool ScanStaysBefore(IXsTokenSource s, int line, int limit)
        {
            var cursor = new Cursor(s, line, true);
            while (cursor.Valid && cursor.Token.Kind == XSharpLexer.WS)
                cursor.MoveNext();
            cursor.MoveNext();
            cursor.MoveNext();
            return cursor.Valid && cursor.Token.End <= limit;
        }

        /// <summary>The identifiers (token type ID, not a UDC keyword) in text order, with their text.</summary>
        internal static IEnumerable<(string Name, int Start)> Identifiers(IXsTokenSource s)
        {
            var cursor = new Cursor(s, 0, false);
            while (cursor.Valid)
            {
                var token = cursor.Token;
                if (IsIdentifierPiece(token))
                    yield return (s.GetText(token.Start, token.Length), token.Start);
                cursor.MoveNext();
            }
        }

        /// <summary>
        /// The old path's whole-buffer classification in ONE pass over the pieces: the same results as
        /// FlagsOf for every line 0..LineCount, ColorsOnLines over all lines, LexerRegions and Identifiers, from the same
        /// per-piece helpers (Classify, TokenFlags, RegionsFor, IsIdentifierPiece). It reads the LexerTokenSource arrays
        /// directly (no interface calls, no line views); only the rare run scan of a region uses a cursor.
        /// <paramref name="result"/> is cleared and refilled (callers may reuse it to avoid allocations).
        /// </summary>
        internal static void ClassifyAll(LexerTokenSource s, bool isFoxPro, bool disableRegions, bool withIdentifiers, ColorResult result)
        {
            var pieces = s.Pieces;
            var lineStarts = s.LineStarts;
            int lineCount = lineStarts.Length;
            int textLength = s.TextLength;
            result.Reset(lineCount + 1);
            var flags = result.Flags;
            var colors = result.Colors;
            var regions = result.Regions;
            var identifiers = result.IdentifierPieces;
            var runs = RunState.Create();
            bool havePrevious = false;
            XsToken previous = default;
            int line = 0;
            int lastStartLine = -1;
            for (int i = 0; i < pieces.Length; i++)
            {
                var token = pieces[i];
                // the start line, as LexerTokenSource assigns it
                int start = token.Start < 0 ? 0 : (token.Start > textLength ? textLength : token.Start);
                while (line + 1 < lineCount && lineStarts[line + 1] <= start)
                    line++;
                while (line > 0 && lineStarts[line] > start)
                    line--;
                if (line != lastStartLine)
                {
                    lastStartLine = line;
                    // old code: Set (an assignment) for the first token of a line that is a '['
                    if (token.Kind == XSharpLexer.LBRKT)
                        flags[line] = LineFlags.StartsWithAttribute;
                }
                TokenFlags(s, token, line, out var onStart, out var onNext, out var onRange, out int rangeEnd);
                flags[line] |= onStart;
                if (onNext != LineFlags.None)
                    flags[line + 1] |= onNext;
                if (onRange != LineFlags.None)
                {
                    for (int l = line; l <= rangeEnd; l++)
                        flags[l] |= onRange;
                }
                var kind = Classify(token, havePrevious, previous);
                if (kind != XsColorKind.None)
                    colors.Add((token.Start, token.Length, kind));
                int count = RegionsFor(s, token, line, i - s.FirstPieceOfLine(line), isFoxPro, disableRegions, ref runs, out var first, out var second);
                if (count > 0)
                    regions.Add(first);
                if (count > 1)
                    regions.Add(second);
                if (withIdentifiers && IsIdentifierPiece(token))
                    identifiers.Add(i);
                if (!token.IsHidden)
                {
                    // old code: lastToken = every token that is not on the hidden channel
                    previous = token;
                    havePrevious = true;
                }
            }
        }

        private static bool IsIdentifierPiece(XsToken token) => token.Kind == XSharpLexer.ID && !token.IsUdcKeyword;

        /// <summary>The last start position of each kind of run (old iLast*), -1 before the first run.</summary>
        private struct RunState
        {
            internal int Include;
            internal int PPDefine;
            internal int Define;
            internal int SLComment;
            internal int DocComment;
            internal int Using;

            internal static RunState Create() => new RunState { Include = -1, PPDefine = -1, Define = -1, SLComment = -1, DocComment = -1, Using = -1 };

            /// <summary>True when no run reaches <paramref name="position"/> (every last start is before it), as after Create.</summary>
            internal bool AllBefore(int position) => Include < position && PPDefine < position && Define < position
                && SLComment < position && DocComment < position && Using < position;
        }

        /// <summary>
        /// The regions the old code added for one token, in its order (at most two): the ones of ClassifyToken (#region,
        /// #endregion, a block comment as start and stop), else a run of #include, #define, DEFINE (FoxPro), //, /// or
        /// USING lines (old ScanForRegion, only for a token that got a color; for these kinds the color does not depend on
        /// the token before). <paramref name="index"/> is the token's index in TokensOnLine(<paramref name="line"/>).
        /// </summary>
        private static int RegionsFor(IXsTokenSource s, XsToken token, int line, int index, bool isFoxPro, bool disableRegions,
            ref RunState runs, out (int Start, int Length, bool IsStart) first, out (int Start, int Length, bool IsStart) second)
        {
            first = default;
            second = default;
            switch (token.Role)
            {
                case XsTokenRole.Preprocessor:
                    if (!disableRegions)
                    {
                        if (token.Kind == XSharpLexer.PP_REGION)
                        {
                            first = (token.Start, token.Length, true);
                            return 1;
                        }
                        if (token.Kind == XSharpLexer.PP_ENDREGION)
                        {
                            first = (token.Start, token.Length, false);
                            return 1;
                        }
                    }
                    break;
                case XsTokenRole.Excluded:
                case XsTokenRole.Code:
                    break;
                default:
                    // old code: also with DisableRegions
                    if (token.Kind == XSharpLexer.ML_COMMENT)
                    {
                        first = (token.Start, token.Length, true);
                        second = (token.Start, token.Length, false);
                        return 2;
                    }
                    break;
            }
            if (disableRegions)
                return 0;
            bool found;
            XsToken last;
            switch (token.Kind)
            {
                case XSharpLexer.PP_INCLUDE:
                    found = ScanForRegion(s, token, line, index, ref runs.Include, out last);
                    break;
                case XSharpLexer.PP_DEFINE:
                    found = ScanForRegion(s, token, line, index, ref runs.PPDefine, out last);
                    break;
                case XSharpLexer.DEFINE when isFoxPro:
                    found = ScanForRegion(s, token, line, index, ref runs.Define, out last);
                    break;
                case XSharpLexer.SL_COMMENT:
                    found = ScanForRegion(s, token, line, index, ref runs.SLComment, out last);
                    break;
                case XSharpLexer.DOC_COMMENT:
                    found = ScanForRegion(s, token, line, index, ref runs.DocComment, out last);
                    break;
                case XSharpLexer.USING:
                    found = ScanForRegion(s, token, line, index, ref runs.Using, out last);
                    break;
                default:
                    return 0;
            }
            if (!found)
                return 0;
            // last is the last token of the run (another token than this one)
            first = (token.Start, token.Length, true);
            second = (last.Start, last.Length, false);
            return 2;
        }

        private static bool IsColored(XsToken token) => Classify(token, false, default) != XsColorKind.None;

        /// <summary>Old ClassifyToken without its side effects (line flags and regions are computed apart).</summary>
        private static XsColorKind Classify(XsToken token, bool havePrevious, XsToken previous)
        {
            switch (token.Role)
            {
                case XsTokenRole.Preprocessor:          // #define, #ifdef etc
                    return XsColorKind.Preprocessor;
                case XsTokenRole.Excluded:              // code in an inactive #ifdef
                    return XsColorKind.Excluded;
                case XsTokenRole.Code:
                    break;
                default:                                // hidden and XML doc channel
                    // a text line's comment and whitespace pieces are text (the compiler appends them to the string);
                    // the preprocessor retypes them but leaves them hidden
                    if (token.Kind == XSharpLexer.TEXT_STRING_CONST)
                        return XsColorKind.TextBlock;
                    return XSharpLexer.IsComment(token.Kind) ? XsColorKind.Comment : XsColorKind.None;
            }
            var tokenType = token.Kind;
            if (XSharpLexer.IsIdentifier(tokenType))
            {
                return XsColorKind.Identifier;
            }
            if (XSharpLexer.IsConstant(tokenType))
            {
                switch (tokenType)
                {
                    case XSharpLexer.STRING_CONST:
                    case XSharpLexer.CHAR_CONST:
                    case XSharpLexer.ESCAPED_STRING_CONST:
                    case XSharpLexer.INTERPOLATED_STRING_CONST:
                    case XSharpLexer.INCOMPLETE_STRING_CONST:
                        return XsColorKind.String;
                    case XSharpLexer.BRACKETED_STRING_CONST:
                        if (havePrevious && previous.Kind != XSharpLexer.LPAREN && previous.Kind != XSharpLexer.COMMA)
                        {
                            return XsColorKind.String;
                        }
                        return XsColorKind.None;
                    case XSharpLexer.TEXT_STRING_CONST:
                        return XsColorKind.TextBlock;
                    case XSharpLexer.FALSE_CONST:
                    case XSharpLexer.TRUE_CONST:
                        return XsColorKind.Keyword;
                    case XSharpLexer.VO_AND:
                    case XSharpLexer.VO_NOT:
                    case XSharpLexer.VO_OR:
                    case XSharpLexer.VO_XOR:
                    case XSharpLexer.SYMBOL_CONST:
                    case XSharpLexer.NIL:
                        return XsColorKind.Literal;
                    case XSharpLexer.BIN_CONST:
                    case XSharpLexer.HEX_CONST:
                    case XSharpLexer.REAL_CONST:
                    case XSharpLexer.INT_CONST:
                    case XSharpLexer.DATE_CONST:
                    case XSharpLexer.DATETIME_CONST:
                        return XsColorKind.Number;
                    default:
                        if ((tokenType >= XSharpLexer.FIRST_NULL) && (tokenType <= XSharpLexer.LAST_NULL))
                        {
                            return XsColorKind.Keyword;
                        }
                        return XsColorKind.Number;
                }
            }
            if (XSharpLexer.IsKeyword(tokenType) || XSharpLexer.IsWordOperator(tokenType))
            {
                return XsColorKind.Keyword;
            }
            if (XSharpLexer.IsOperator(tokenType))
            {
                return XsColorKind.Operator;
            }
            return XsColorKind.None;
        }

        /// <summary>
        /// True when the first piece of a line started on an earlier line: then it is also the last piece of the line
        /// before (pieces do not overlap). Cheaper than a LineOf search.
        /// </summary>
        private static bool StartsBefore(IReadOnlyList<XsToken> previousLine, XsToken first)
        {
            int count = previousLine.Count;
            return count > 0 && previousLine[count - 1].Start == first.Start;
        }

        /// <summary>The kinds for which FlagsFor depends on the exact start line of a piece that started before the line
        /// asked for (for every other kind any earlier line gives the same flags).</summary>
        private static bool NeedsStartLine(XsToken token) => token.Kind == XSharpLexer.LINE_CONT || token.Kind == XSharpLexer.TEXT_STRING_CONST;

        /// <summary>
        /// The flags the old ClassifyToken set for <paramref name="token"/> (starting on <paramref name="startLine"/>):
        /// <paramref name="onStart"/> on the start line, <paramref name="onNext"/> on the line after it (the old code used
        /// the 1 based token line there), <paramref name="onRange"/> on startLine..<paramref name="rangeEnd"/>.
        /// </summary>
        private static void TokenFlags(IXsTokenSource s, XsToken token, int startLine,
            out LineFlags onStart, out LineFlags onNext, out LineFlags onRange, out int rangeEnd)
        {
            onStart = LineFlags.None;
            onNext = LineFlags.None;
            onRange = LineFlags.None;
            rangeEnd = startLine;
            switch (token.Role)
            {
                case XsTokenRole.Preprocessor:
                    onStart = LineFlags.Preprocessor;
                    return;
                case XsTokenRole.Excluded:
                    onStart = LineFlags.Inactive;
                    return;
                case XsTokenRole.Code:
                    // old code: SetFlags(token.Line, TextBlock), the 1 based line number, so the line after the start
                    if (token.Kind == XSharpLexer.TEXT_STRING_CONST)
                        onNext = LineFlags.TextBlock;
                    return;
            }
            // hidden and XML doc channel
            if (token.Kind == XSharpLexer.LINE_CONT)
            {
                // the NEXT line is a continuation
                onNext = LineFlags.IsContinued;
            }
            if (XSharpLexer.IsComment(token.Kind))
            {
                if (token.Kind == XSharpLexer.ML_COMMENT || token.Kind == XSharpLexer.DOC_COMMENT)
                {
                    // old code: the lines of the span start and of the span end (the position after the last character)
                    onRange = token.Kind == XSharpLexer.ML_COMMENT ? LineFlags.MultiLineComments : LineFlags.DocComments;
                    rangeEnd = s.LineOf(token.Start + token.Length);
                }
                else
                {
                    onStart = LineFlags.SingleLineComments;
                }
            }
        }

        /// <summary>The flags that <paramref name="token"/> (starting on <paramref name="startLine"/>) sets on
        /// <paramref name="line"/> (TokenFlags for one line).</summary>
        private static LineFlags FlagsFor(IXsTokenSource s, XsToken token, int startLine, int line)
        {
            TokenFlags(s, token, startLine, out var onStart, out var onNext, out var onRange, out int rangeEnd);
            var flags = LineFlags.None;
            if (line == startLine)
                flags |= onStart;
            if (line == startLine + 1)
                flags |= onNext;
            if (onRange != LineFlags.None && startLine <= line && line <= rangeEnd)
                flags |= onRange;
            return flags;
        }

        /// <summary>
        /// Old ScanForRegion: when <paramref name="token"/> (index <paramref name="index"/> of TokensOnLine(line)) got a
        /// color and is past the last run found for its type, finds the end of its run. True with the run's last token when
        /// that is another token. <paramref name="lastStart"/> is the start position of the last matching token of the run
        /// (old iLast).
        /// </summary>
        private static bool ScanForRegion(IXsTokenSource s, XsToken token, int line, int index, ref int lastStart, out XsToken last)
        {
            if (token.Start > lastStart && IsColored(token))
            {
                last = ScanForLastToken(token.Kind, Cursor.At(s, line, index), out lastStart);
                return last.Start != token.Start;
            }
            last = default;
            return false;
        }

        /// <summary>Old ScanForLastToken over a cursor instead of the token list.</summary>
        private static XsToken ScanForLastToken(int type, Cursor start, out int lastStart)
        {
            var lastFound = start.Token;
            int iLine = start.Line;
            var iLast = start;
            var next = start;
            // old loop: for (i = start + 1; i < tokens.Count - 2; i++), looking at tokens[i] and tokens[i + 2]
            while (true)
            {
                next.MoveNext();
                var next2 = next;
                next2.MoveNext();
                next2.MoveNext();
                if (!next2.Valid)
                    break;
                var nextToken = next.Token;
                if (next.Line > iLine)
                {
                    if (nextToken.Kind == type || (next2.Token.Kind == type && nextToken.Kind == XSharpLexer.STATIC))
                    {
                        lastFound = nextToken;
                        iLine = next.Line;
                        iLast = next;
                    }
                    else if (nextToken.Kind != XSharpLexer.WS)
                    {
                        break;
                    }
                }
            }
            lastStart = iLast.Token.Start;
            // extend to the last token on that line that is not a line break or whitespace
            var lastLine = iLast.Line;
            for (var c = iLast; c.Valid; c.MoveNext())
            {
                var t = c.Token;
                if (c.Line == lastLine
                    && t.Kind != XSharpLexer.NL
                    && t.Kind != XSharpLexer.WS
                    && t.Kind != XSharpLexer.EOS)
                    lastFound = t;
                else
                    break;
            }
            return lastFound;
        }

        /// <summary>The last piece before <paramref name="position"/> that is not hidden (old lastToken).</summary>
        private static bool FindPreviousSignificant(IXsTokenSource s, int position, out XsToken previous)
        {
            for (int line = s.LineOf(position); line >= 0; line--)
            {
                var tokens = s.TokensOnLine(line, false);
                for (int i = tokens.Count - 1; i >= 0; i--)
                {
                    var token = tokens[i];
                    if (token.Start < position && !token.IsHidden)
                    {
                        previous = token;
                        return true;
                    }
                }
            }
            previous = default;
            return false;
        }

        /// <summary>
        /// Walks the pieces in text order, each once at its start line. A struct: copies are independent positions (the
        /// old code's token indexes).
        /// </summary>
        private struct Cursor
        {
            private readonly IXsTokenSource _source;
            private readonly int _lineCount;
            private IReadOnlyList<XsToken> _tokens;
            private int _count;
            private int _index;
            private int _line;

            /// <param name="includeContinued">also start on a piece that began before <paramref name="line"/></param>
            internal Cursor(IXsTokenSource source, int line, bool includeContinued)
            {
                _source = source;
                _lineCount = source.LineCount;
                _line = line;
                _tokens = source.TokensOnLine(line, false);
                _count = _tokens.Count;
                _index = 0;
                if (!includeContinued && _count > 0 && StartsBefore(source.TokensOnLine(line - 1, false), _tokens[0]))
                    _index = 1;
                Settle();
            }

            /// <summary>A cursor on the piece at <paramref name="index"/> of TokensOnLine(<paramref name="line"/>), a piece
            /// that starts on that line.</summary>
            internal static Cursor At(IXsTokenSource source, int line, int index)
            {
                var cursor = new Cursor(source, line, true);
                cursor._index = index;
                cursor.Settle();
                return cursor;
            }

            internal bool Valid => _line < _lineCount;

            /// <summary>The index of the current piece in TokensOnLine(Line).</summary>
            internal int Index => _index;

            /// <summary>The start line of the current piece (for a continued first piece: the line the cursor started on).</summary>
            internal int Line => _line;

            internal XsToken Token => _tokens[_index];

            internal void MoveNext()
            {
                if (!Valid)
                    return;
                _index++;
                Settle();
            }

            private void Settle()
            {
                while (_index >= _count)
                {
                    _line++;
                    if (!Valid)
                        return;
                    var previousLine = _tokens;
                    _tokens = _source.TokensOnLine(_line, false);
                    _count = _tokens.Count;
                    // skip a piece that started on an earlier line: it was visited there
                    _index = _count > 0 && StartsBefore(previousLine, _tokens[0]) ? 1 : 0;
                }
            }
        }
    }
}
