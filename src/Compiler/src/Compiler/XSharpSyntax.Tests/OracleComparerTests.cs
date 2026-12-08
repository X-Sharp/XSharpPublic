using System;
using System.Collections.Generic;
using System.Linq;
using XSharp.Syntax.Diff;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class OracleComparerTests
    {
        private static Baseline Base(params (string Path, string Antlr, string New)[] verdicts)
        {
            var b = new Baseline();
            foreach (var v in verdicts)
                b.Verdicts[v.Path] = (v.Antlr, v.New);
            return b;
        }

        private static Dictionary<string, (string Antlr, string New)> Run(params (string Path, string Antlr, string New)[] d)
        {
            return d.ToDictionary(x => x.Path, x => (x.Antlr, x.New), StringComparer.Ordinal);
        }

        private static HashSet<string> Set(params string[] paths)
        {
            return new HashSet<string>(paths, StringComparer.Ordinal);
        }

        [Fact]
        public void Classify_DisagreementWithoutVLine_IsNew()
        {
            var r = OracleComparer.Classify(Base(), Run(("a.prg", "ok", "error")), Set("a.prg"), Set());
            Assert.Equal(new[] { ("a.prg", "ok", "error") }, r.New);
            Assert.Empty(r.Changed);
            Assert.Empty(r.Fixed);
            Assert.True(r.Fails);
        }

        [Fact]
        public void Classify_DifferentVLine_IsChanged()
        {
            var r = OracleComparer.Classify(Base(("a.prg", "ok", "error")), Run(("a.prg", "error", "ok")), Set("a.prg"), Set());
            Assert.Equal(new[] { ("a.prg", "error", "ok") }, r.Changed);
            Assert.Empty(r.New);
            Assert.Empty(r.Fixed);
            Assert.True(r.Fails);
        }

        [Fact]
        public void Classify_SameVLine_NothingFails()
        {
            var r = OracleComparer.Classify(Base(("a.prg", "ok", "error")), Run(("a.prg", "ok", "error")), Set("a.prg"), Set());
            Assert.Empty(r.New);
            Assert.Empty(r.Changed);
            Assert.Empty(r.Fixed);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_VLineWithoutDisagreement_IsFixed()
        {
            var r = OracleComparer.Classify(Base(("a.prg", "ok", "error")), Run(), Set("a.prg"), Set());
            Assert.Equal(new[] { ("a.prg", "ok", "error") }, r.Fixed);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_StaleFile_HasNoResult()
        {
            var r = OracleComparer.Classify(Base(("a.prg", "ok", "error"), ("b.prg", "ok", "error")),
                Run(("a.prg", "error", "ok"), ("c.prg", "ok", "error")), Set("a.prg", "b.prg", "c.prg"), Set("a.prg", "b.prg", "c.prg"));
            Assert.Empty(r.New);
            Assert.Empty(r.Changed);
            Assert.Empty(r.Fixed);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_FileNotInTheRun_HasNoResult()
        {
            var r = OracleComparer.Classify(Base(("a.prg", "ok", "error")), Run(("b.prg", "ok", "error")), Set(), Set());
            Assert.Empty(r.New);
            Assert.Empty(r.Changed);
            Assert.Empty(r.Fixed);
            Assert.False(r.Fails);
        }

        [Fact]
        public void NewPlusFixed_Fails()
        {
            var r = OracleComparer.Classify(Base(("a.prg", "ok", "error")), Run(("b.prg", "error", "ok")), Set("a.prg", "b.prg"), Set());
            Assert.Single(r.Fixed);
            Assert.Single(r.New);
            Assert.True(r.Fails);
        }

        [Fact]
        public void Update_WithoutAccept_RemovesFixedAndTakesOverStaleOnly()
        {
            var b = Base(("fixed.prg", "ok", "error"), ("changed.prg", "ok", "error"), ("stale.prg", "ok", "error"), ("untouched.prg", "ok", "error"));
            var run = Run(("changed.prg", "error", "ok"), ("stale.prg", "error", "ok"), ("new.prg", "ok", "error"));
            var compared = Set("fixed.prg", "changed.prg", "stale.prg", "new.prg");
            var stale = Set("stale.prg");
            var result = OracleComparer.Classify(b, run, compared, stale);
            OracleComparer.Update(b, run, compared, stale, Set(), result, null);
            Assert.Equal(new[] { "changed.prg", "stale.prg", "untouched.prg" }, b.Verdicts.Keys.OrderBy(k => k, StringComparer.Ordinal));
            Assert.Equal(("ok", "error"), b.Verdicts["changed.prg"]);       // changed only via accept
            Assert.Equal(("error", "ok"), b.Verdicts["stale.prg"]);         // stale files are taken over
            Assert.False(b.Verdicts.ContainsKey("new.prg"));
        }

        [Fact]
        public void Update_StaleFileWithoutDisagreement_LosesItsVLine()
        {
            var b = Base(("stale.prg", "ok", "error"));
            var result = OracleComparer.Classify(b, Run(), Set("stale.prg"), Set("stale.prg"));
            OracleComparer.Update(b, Run(), Set("stale.prg"), Set("stale.prg"), Set(), result, null);
            Assert.Empty(b.Verdicts);
        }

        [Fact]
        public void Update_RemovedFile_DropsVLine()
        {
            // removed from the corpus: stale, not in the run (so not compared); Classify gives no result for it
            var b = Base(("gone.prg", "ok", "error"), ("kept.prg", "ok", "error"));
            var run = Run(("kept.prg", "ok", "error"));
            var compared = Set("kept.prg");
            var stale = Set("gone.prg");
            var result = OracleComparer.Classify(b, run, compared, stale);
            Assert.Empty(result.Fixed);
            Assert.False(result.Fails);
            OracleComparer.Update(b, run, compared, stale, Set("gone.prg"), result, null);
            Assert.Equal(new[] { "kept.prg" }, b.Verdicts.Keys);
        }

        [Fact]
        public void Update_CrashExcludedFile_KeepsVLine()
        {
            // a crashed file is in the run but neither compared nor stale (no hash taken): its V line stays verbatim,
            // also when accept would take everything over
            var b = Base(("crash.prg", "ok", "error"));
            var run = Run(("crash.prg", "error", "ok"));
            var result = OracleComparer.Classify(b, run, Set(), Set());
            Assert.Empty(result.New);
            Assert.Empty(result.Changed);
            OracleComparer.Update(b, run, Set(), Set(), Set(), result, p => true);
            Assert.Equal(("ok", "error"), Assert.Single(b.Verdicts).Value);
        }

        [Fact]
        public void Update_WithAccept_AddsNewAndChangedForAcceptedFilesOnly()
        {
            var b = Base(("changed.prg", "ok", "error"), ("changed2.prg", "ok", "error"));
            var run = Run(("changed.prg", "error", "ok"), ("changed2.prg", "error", "ok"), ("new.prg", "ok", "error"), ("new2.prg", "ok", "error"));
            var compared = Set("changed.prg", "changed2.prg", "new.prg", "new2.prg");
            var result = OracleComparer.Classify(b, run, compared, Set());
            OracleComparer.Update(b, run, compared, Set(), Set(), result, p => p == "changed.prg" || p == "new.prg");
            Assert.Equal(("error", "ok"), b.Verdicts["changed.prg"]);
            Assert.Equal(("ok", "error"), b.Verdicts["changed2.prg"]);
            Assert.Equal(("ok", "error"), b.Verdicts["new.prg"]);
            Assert.False(b.Verdicts.ContainsKey("new2.prg"));
        }
    }
}
