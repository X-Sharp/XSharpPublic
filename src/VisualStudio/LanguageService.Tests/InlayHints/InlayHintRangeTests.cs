//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//

using System.Collections.Generic;
using System.Linq;
using XSharp.LanguageService.InlayHints;
using Xunit;

namespace XSharp.LanguageService.Tests.InlayHints
{
    public class InlayHintRangeTests
    {
        [Theory]
        // first visible, last visible, line count -> first, last computed: one screen above and below
        [InlineData(100, 130, 1000, 69, 161)]
        [InlineData(10, 40, 50, 0, 49)]
        [InlineData(0, 0, 1, 0, 0)]
        public void LinesAddOneScreenAboveAndBelow(int firstVisible, int lastVisible, int lineCount, int first, int last)
        {
            Assert.Equal((first, last), InlayHintRange.Lines(firstVisible, lastVisible, lineCount));
        }

        /// <summary>
        /// Parses of two versions can complete out of order; the older one's ParseCompleted must not replace the request of
        /// the newer one (InlayHintQueue keeps one request per document).
        /// </summary>
        [Fact]
        public void ParsedVersion_OnlyNewerOrEqualAdvances()
        {
            int newest = -1;
            Assert.True(InlayHintRange.AdvanceParsedVersion(ref newest, 2));
            Assert.True(InlayHintRange.AdvanceParsedVersion(ref newest, 5));
            Assert.False(InlayHintRange.AdvanceParsedVersion(ref newest, 3));
            Assert.Equal(5, newest);
            // the same version again (a forced parse of the current version) is requested again
            Assert.True(InlayHintRange.AdvanceParsedVersion(ref newest, 5));
            Assert.True(InlayHintRange.AdvanceParsedVersion(ref newest, 6));
            Assert.Equal(6, newest);
        }

        [Fact]
        public void RangeInsideACoveredSpanIsCovered()
        {
            Assert.True(InlayHintRange.IsCovered(new[] { (0, 100) }, 10, 50));
        }

        [Fact]
        public void RangeReachingOutOfTheCoveredSpanIsNotCovered()
        {
            Assert.False(InlayHintRange.IsCovered(new[] { (0, 100) }, 50, 150));
        }

        [Fact]
        public void NothingIsCoveredBeforeTheFirstComputation()
        {
            Assert.False(InlayHintRange.IsCovered(new (int, int)[0], 0, 1));
        }

        [Fact]
        public void AdjacentRangesJoin()
        {
            Assert.Equal(new[] { (0, 200) }, InlayHintRange.AddCovered(new[] { (0, 100) }, 100, 200));
        }

        [Fact]
        public void DistantRangesStaySeparate()
        {
            Assert.Equal(new[] { (0, 100), (300, 400) }, InlayHintRange.AddCovered(new[] { (0, 100) }, 300, 400));
        }

        [Fact]
        public void ARangeOverTwoSpansJoinsThem()
        {
            Assert.Equal(new[] { (0, 400) }, InlayHintRange.AddCovered(new[] { (300, 400), (0, 100) }, 50, 350));
        }

        [Fact]
        public void MergeKeepsOldHintsAndTakesTheFreshOnesAtTheSamePlace()
        {
            var old = new[] { Hint(InlayHintKind.Parameter, 5, "a:"), Hint(InlayHintKind.Parameter, 50, "old:") };
            var fresh = new[] { Hint(InlayHintKind.Parameter, 50, "new:"), Hint(InlayHintKind.Type, 50, " AS INT"), Hint(InlayHintKind.Type, 60, " AS STRING") };

            var merged = InlayHintRange.Merge(old, fresh, new[] { (40, 100) });

            Assert.Equal(new[] { "a:", "new:", " AS INT", " AS STRING" }, merged.Select(h => h.Text));
        }

        [Fact]
        public void MergeDropsOldHintsTheFreshRangeNoLongerHas()
        {
            // recomputed 40..100 after the walker finished: the call at 70 became ambiguous, its hint is gone
            // the range is [40, 100): a hint at 100 lies after it and stays
            var old = new[] { Hint(InlayHintKind.Parameter, 5, "a:"), Hint(InlayHintKind.Parameter, 70, "stale:"), Hint(InlayHintKind.Parameter, 100, "next:"), Hint(InlayHintKind.Type, 150, " AS INT") };
            var fresh = new[] { Hint(InlayHintKind.Parameter, 50, "new:") };

            var merged = InlayHintRange.Merge(old, fresh, new[] { (40, 100) });

            Assert.Equal(new[] { "a:", "new:", "next:", " AS INT" }, merged.Select(h => h.Text));
        }

        private static InlayHint Hint(InlayHintKind kind, int position, string text)
            => new InlayHint { Kind = kind, Position = position, Text = text };
    }
}
