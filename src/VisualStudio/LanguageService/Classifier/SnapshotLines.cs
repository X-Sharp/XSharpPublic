//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Runtime.CompilerServices;
using Microsoft.VisualStudio.Text;
using XSharp.LanguageService.Colorizer;

namespace XSharp.LanguageService
{
    /// <summary>
    /// The lines of <c>requested</c> and their origin in <c>baseSnapshot</c>, the snapshot of the base token
    /// source (SnapshotTokenSource). The same snapshot: every line is itself. With translate false (the old path, a version the
    /// document has not lexed) or without a base snapshot every line is changed and has no base line (BaseLine -1: lexed alone
    /// and read as code, today's behavior). Otherwise the
    /// line start is translated to the base with PointTrackingMode.Negative and the line end with Positive: unchanged when both
    /// land on the start and end of one base line and the line texts (and line breaks) are equal. Computed on demand per line
    /// and cached in the instance (thread safe: a race computes a line twice, with the same result).
    /// </summary>
    internal sealed class SnapshotLines : ISnapshotLines
    {
        private readonly ITextSnapshot _requested;
        private readonly ITextSnapshot _base;
        private readonly bool _translate;
        // the cached origins, created on the first translated line (never for the same snapshot, without a
        // base or untranslated, so the old path and Format Document's per-line sources allocate nothing per line count)
        private StrongBox<LineOrigin>[] _origins;
        // a changed line without a base line (BaseLine -1)
        private static readonly LineOrigin NoOrigin = new LineOrigin(-1, 0, true);

        internal SnapshotLines(ITextSnapshot requested, ITextSnapshot baseSnapshot, bool translate)
        {
            _requested = requested ?? throw new ArgumentNullException(nameof(requested));
            _base = baseSnapshot;
            _translate = translate;
        }

        public int Version => _requested.Version.VersionNumber;

        public int LineCount => _requested.LineCount;

        public int LineStart(int line) => _requested.GetLineFromLineNumber(line).Start.Position;

        public string LineText(int line) => _requested.GetLineFromLineNumber(line).GetText();

        public int LineOf(int position)
        {
            if (position < 0)
                position = 0;
            if (position > _requested.Length)
                position = _requested.Length;
            return _requested.GetLineNumberFromPosition(position);
        }

        public string GetText(int start, int length)
        {
            start = Math.Max(0, Math.Min(start, _requested.Length));
            length = Math.Max(0, Math.Min(length, _requested.Length - start));
            return _requested.GetText(start, length);
        }

        public LineOrigin Origin(int line)
        {
            if (_base == _requested)
                return new LineOrigin(line, 0, false);
            if (line < 0 || line >= _requested.LineCount)
                return NoOrigin;
            // untranslated or no base: every line NoOrigin (Compute's answer), nothing to cache
            if (!_translate || _base == null)
                return NoOrigin;
            var origins = System.Threading.Volatile.Read(ref _origins);
            if (origins == null)
            {
                // a race creates two arrays: one wins, the other's lines are computed again (the same result)
                System.Threading.Interlocked.CompareExchange(ref _origins, new StrongBox<LineOrigin>[_requested.LineCount], null);
                origins = System.Threading.Volatile.Read(ref _origins);
            }
            var box = System.Threading.Volatile.Read(ref origins[line]);
            if (box == null)
            {
                box = new StrongBox<LineOrigin>(Compute(line));
                System.Threading.Volatile.Write(ref origins[line], box);
            }
            return box.Value;
        }

        private LineOrigin Compute(int line)
        {
            // untranslated (old path) or no base: line n has no relation to base line n, so no base line at all (the line is
            // lexed alone and IsNonCodeLine answers false, as today's lex alone)
            if (_base == null || !_translate || _base.TextBuffer != _requested.TextBuffer)
                return NoOrigin;
            var requestedLine = _requested.GetLineFromLineNumber(line);
            var start = requestedLine.Start.TranslateTo(_base, PointTrackingMode.Negative);
            var end = requestedLine.End.TranslateTo(_base, PointTrackingMode.Positive);
            var baseLine = start.GetContainingLine();
            int delta = requestedLine.Start.Position - baseLine.Start.Position;
            bool unchanged = start.Position == baseLine.Start.Position && end.Position == baseLine.End.Position
                && requestedLine.Length == baseLine.Length
                && requestedLine.LineBreakLength == baseLine.LineBreakLength
                && requestedLine.GetTextIncludingLineBreak() == baseLine.GetTextIncludingLineBreak();
            return new LineOrigin(baseLine.LineNumber, delta, !unchanged);
        }
    }
}
