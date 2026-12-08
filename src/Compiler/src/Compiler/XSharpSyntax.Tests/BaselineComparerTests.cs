using System;
using System.Collections.Generic;
using System.Linq;
using XSharp.Syntax.Diff;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class BaselineComparerTests
    {
        private static IdeDiff M(string file, string key, string oldV = "1", string newV = "2")
        {
            return new IdeDiff
            {
                File = file, Area = IdeArea.Entities, Category = DiffCategory.Mismatch, Rule = DiffRule.Value,
                Key = key, Field = "StartLine", Old = oldV, New = newV
            };
        }

        private static IdeDiff U(string file, string construct)
        {
            return new IdeDiff
            {
                File = file, Area = IdeArea.Entities, Category = DiffCategory.Unsupported, Rule = DiffRule.MissingInNew,
                Key = "k", Construct = construct
            };
        }

        private static Baseline Base(params IdeDiff[] mismatches)
        {
            var b = new Baseline();
            b.FileHashes["a.prg"] = "ha";
            b.FileHashes["b.prg"] = "hb";
            foreach (var d in mismatches)
                b.Mismatches.Add(BaselineMismatch.From(d));
            return b;
        }

        private static Dictionary<string, string> Hashes(string a = "ha", string b = "hb")
        {
            var h = new Dictionary<string, string>();
            if (a != null) h["a.prg"] = a;
            if (b != null) h["b.prg"] = b;
            return h;
        }

        private static BaselineResult Classify(Baseline b, IEnumerable<IdeDiff> diffs, Dictionary<string, string>? hashes = null, Func<string, bool>? removed = null)
        {
            return BaselineComparer.Classify(b, diffs.ToList(), hashes ?? Hashes(), removed ?? (p => false));
        }

        [Fact]
        public void Classify_SameDiffs_NothingFails()
        {
            var run = M("a.prg", "x");
            var r = Classify(Base(M("a.prg", "x")), new[] { run });
            Assert.False(r.Fails);
            Assert.Empty(r.New);
            Assert.Empty(r.Changed);
            Assert.Empty(r.Fixed);
            Assert.Empty(r.StaleFiles);
            Assert.Equal("known", run.Baseline);
        }

        [Fact]
        public void Classify_FixPlusNew_Fails()
        {
            var y = M("a.prg", "y");
            var r = Classify(Base(M("a.prg", "x")), new[] { y });
            Assert.Equal(new[] { y }, r.New);
            Assert.Single(r.Fixed);
            Assert.Equal("a.prg|Entities|Value|x|StartLine", r.Fixed[0].Identity);
            Assert.True(r.Fails);
            Assert.Equal("new", y.Baseline);
        }

        [Fact]
        public void Classify_ValueChanged_IsChanged()
        {
            var run = M("a.prg", "x", "1", "9");
            var r = Classify(Base(M("a.prg", "x", "1", "2")), new[] { run });
            Assert.Equal(new[] { run }, r.Changed);
            Assert.Empty(r.New);
            Assert.Empty(r.Fixed);
            Assert.True(r.Fails);
            Assert.Equal("changed", run.Baseline);
        }

        [Fact]
        public void Classify_DuplicateIdentities_CountsAsMultiset()
        {
            var r = Classify(Base(M("a.prg", "x"), M("a.prg", "x")), new[] { M("a.prg", "x"), M("a.prg", "x"), M("a.prg", "x") });
            Assert.Single(r.New);
            Assert.Empty(r.Fixed);

            r = Classify(Base(M("a.prg", "x"), M("a.prg", "x"), M("a.prg", "x")), new[] { M("a.prg", "x"), M("a.prg", "x") });
            Assert.Empty(r.New);
            Assert.Single(r.Fixed);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_DuplicateIdentities_EqualValuesPairFirst()
        {
            // baseline (1,2),(1,3); run (1,3),(1,5): (1,3) is known, (1,5) pairs with (1,2) -> changed
            var known = M("a.prg", "x", "1", "3");
            var changed = M("a.prg", "x", "1", "5");
            var r = Classify(Base(M("a.prg", "x", "1", "2"), M("a.prg", "x", "1", "3")), new[] { known, changed });
            Assert.Equal("known", known.Baseline);
            Assert.Equal(new[] { changed }, r.Changed);
            Assert.Empty(r.New);
            Assert.Empty(r.Fixed);
        }

        [Fact]
        public void Classify_UnsupportedUpAndDown()
        {
            var b = Base();
            b.Unsupported[("a.prg", "c2")] = 2;
            b.Unsupported[("a.prg", "c3")] = 3;
            b.Unsupported[("a.prg", "c1")] = 1;
            var run = new List<IdeDiff>
            {
                U("a.prg", "c2"), U("a.prg", "c2"), U("a.prg", "c2"),
                U("a.prg", "c3"), U("a.prg", "c3"),
                U("a.prg", "cNew")
            };
            var r = Classify(b, run);
            Assert.Equal(new[] { ("a.prg", "c2", 2, 3), ("a.prg", "cNew", 0, 1) }, r.UnsupportedUp);
            Assert.Equal(new[] { ("a.prg", "c1", 1, 0), ("a.prg", "c3", 3, 2) }, r.UnsupportedDown);
            Assert.True(r.Fails);

            b.Unsupported.Remove(("a.prg", "c2"));
            run = run.Where(d => d.Construct != "c2" && d.Construct != "cNew").ToList();
            r = Classify(b, run);
            Assert.Empty(r.UnsupportedUp);
            Assert.Equal(2, r.UnsupportedDown.Count);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_HashChanged_IsStale()
        {
            var run = M("a.prg", "other");
            var runB = M("b.prg", "x");
            var r = Classify(Base(M("a.prg", "x"), M("b.prg", "x")), new[] { run, runB }, Hashes("changed", "hb"));
            Assert.Equal(new[] { "a.prg" }, r.StaleFiles);
            Assert.Equal("stale", run.Baseline);
            Assert.Equal("known", runB.Baseline);
            Assert.Empty(r.New);
            Assert.Empty(r.Changed);
            Assert.Empty(r.Fixed);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_StaleFile_UnsupportedIsStaleAndNotCounted()
        {
            var b = Base();
            b.Unsupported[("a.prg", "c")] = 1;
            var u = U("a.prg", "c");
            var u2 = U("a.prg", "c");
            var r = Classify(b, new[] { u, u2 }, Hashes("changed", "hb"));
            Assert.Equal("stale", u.Baseline);
            Assert.Empty(r.UnsupportedUp);
            Assert.Empty(r.UnsupportedDown);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_NewFileAndRemovedFile_AreStale()
        {
            var b = Base(M("a.prg", "x"), M("b.prg", "x"));
            var run = M("a.prg", "x");
            var hashes = new Dictionary<string, string> { ["a.prg"] = "ha", ["n.prg"] = "hn" };
            var newFileDiff = M("n.prg", "y");
            var r = Classify(b, new[] { run, newFileDiff }, hashes, p => p == "b.prg");
            Assert.Equal(new[] { "b.prg", "n.prg" }, r.StaleFiles);
            Assert.Equal("stale", newFileDiff.Baseline);
            Assert.Empty(r.Fixed);
            Assert.False(r.Fails);

            // not a removal candidate (a partial run): ignored, not fixed
            r = Classify(b, new[] { run }, new Dictionary<string, string> { ["a.prg"] = "ha" }, p => false);
            Assert.Empty(r.StaleFiles);
            Assert.Empty(r.Fixed);
        }

        [Fact]
        public void Classify_BackslashPaths_AreNormalized()
        {
            var run = M("sub\\a.prg", "x");
            var b = new Baseline();
            b.FileHashes["sub/a.prg"] = "ha";
            b.Mismatches.Add(BaselineMismatch.From(M("sub/a.prg", "x")));
            var r = Classify(b, new[] { run }, new Dictionary<string, string> { ["sub\\a.prg"] = "ha" });
            Assert.Equal("known", run.Baseline);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_IgnoresCrashAndAllowlisted()
        {
            var crash = M("a.prg", "x"); crash.Category = DiffCategory.Crash;
            var allow = M("a.prg", "y"); allow.Category = DiffCategory.Allowlisted;
            var r = Classify(Base(), new[] { crash, allow });
            Assert.False(r.Fails);
            Assert.Null(crash.Baseline);
            Assert.Null(allow.Baseline);
        }

        /// <summary>A diff allowlisted by an entry with "when" (frozen in the baseline as an A line).</summary>
        private static IdeDiff A(string file, string key, string oldV = "1", string newV = "2")
        {
            var d = M(file, key, oldV, newV);
            d.Category = DiffCategory.Allowlisted;
            d.AllowlistIndex = 40;
            d.Frozen = true;
            return d;
        }

        private static Baseline BaseA(params IdeDiff[] allowlisted)
        {
            var b = Base();
            foreach (var d in allowlisted)
                b.Allowlisted.Add(BaselineMismatch.From(d));
            return b;
        }

        [Fact]
        public void Classify_FrozenAllowlisted_SameValues_IsKnown()
        {
            var run = A("a.prg", "x");
            var r = Classify(BaseA(A("a.prg", "x")), new[] { run });
            Assert.False(r.Fails);
            Assert.Equal("known", run.Baseline);
            Assert.Empty(r.NewAllowlisted);
            Assert.Empty(r.ChangedAllowlisted);
            Assert.Empty(r.FixedAllowlisted);
        }

        [Fact]
        public void Classify_FrozenAllowlisted_NewValueChanged_IsChangedAndFails()
        {
            var run = A("a.prg", "x", "1", "7");
            var r = Classify(BaseA(A("a.prg", "x", "1", "2")), new[] { run });
            Assert.Equal(new[] { run }, r.ChangedAllowlisted);
            Assert.Empty(r.Changed);
            Assert.Empty(r.NewAllowlisted);
            Assert.True(r.Fails);
            Assert.Equal("changed", run.Baseline);
        }

        [Fact]
        public void Classify_FrozenAllowlisted_MissingALine_IsNewAndFails()
        {
            var run = A("a.prg", "x");
            // the same identity as an M line does not count: A and M are separate key sets
            var r = Classify(Base(M("a.prg", "x")), new[] { run });
            Assert.Equal(new[] { run }, r.NewAllowlisted);
            Assert.Empty(r.New);
            Assert.Single(r.Fixed);
            Assert.True(r.Fails);
            Assert.Equal("new", run.Baseline);
        }

        [Fact]
        public void Classify_FrozenAllowlisted_ALineNotSeen_IsFixed()
        {
            var r = Classify(BaseA(A("a.prg", "x")), new IdeDiff[0]);
            var f = Assert.Single(r.FixedAllowlisted);
            Assert.Equal("a.prg|Entities|Value|x|StartLine", f.Identity);
            Assert.Empty(r.Fixed);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Classify_AllowlistedWithoutWhen_IsIgnored()
        {
            var allow = A("a.prg", "x"); allow.Frozen = false;
            var r = Classify(Base(), new[] { allow });
            Assert.False(r.Fails);
            Assert.Null(allow.Baseline);
            Assert.Empty(r.NewAllowlisted);
        }

        [Fact]
        public void Classify_FrozenAllowlisted_StaleFile_IsStale()
        {
            var run = A("a.prg", "y");
            var r = Classify(BaseA(A("a.prg", "x")), new[] { run }, Hashes("changed", "hb"));
            Assert.Equal("stale", run.Baseline);
            Assert.Empty(r.NewAllowlisted);
            Assert.Empty(r.FixedAllowlisted);
            Assert.False(r.Fails);
        }

        [Fact]
        public void Update_NeverAddsAllowlistedOfUnchangedFilesWithoutAccept()
        {
            var b = BaseA(A("a.prg", "x", "1", "2"));
            var run = new List<IdeDiff> { A("a.prg", "x", "1", "9"), A("a.prg", "y") };
            var u = UpdateWith(b, run, Hashes());
            var kept = Assert.Single(u.Allowlisted);
            Assert.Equal("2", kept.New);
            Assert.Empty(u.Mismatches);

            u = UpdateWith(b, run, Hashes(), accept: p => p == "a.prg");
            Assert.Equal(new[] { "x|9", "y|2" }, u.Allowlisted.Select(m => m.Key + "|" + m.New).OrderBy(s => s, StringComparer.Ordinal).ToArray());
            Assert.Empty(u.Mismatches);
        }

        [Fact]
        public void Update_RemovesFixedAndTakesOverStaleAllowlisted()
        {
            var b = BaseA(A("a.prg", "gone"), A("b.prg", "gone"));
            var hashes = Hashes("changed", "hb");
            var u = UpdateWith(b, new List<IdeDiff> { A("a.prg", "fresh") }, hashes);
            Assert.Equal(new[] { "a.prg|fresh" }, u.Allowlisted.Select(m => m.Path + "|" + m.Key).ToArray());
        }

        private static Baseline UpdateWith(Baseline b, IList<IdeDiff> run, Dictionary<string, string> hashes, Func<string, bool>? removed = null, Func<string, bool>? accept = null)
        {
            var list = run.ToList();
            var r = BaselineComparer.Classify(b, list, hashes, removed ?? (p => false));
            return BaselineComparer.Update(b, list, hashes, r, accept);
        }

        [Fact]
        public void Classify_DiffOfFileNotInRun_Throws()
        {
            var ex = Assert.Throws<InvalidOperationException>(() => Classify(Base(), new[] { M("zzz.prg", "x") }));
            Assert.Contains("zzz.prg", ex.Message);
            Assert.Throws<InvalidOperationException>(() => Classify(Base(), new[] { U("zzz.prg", "c") }));
        }

        [Fact]
        public void Update_DiffOfFileNotInRun_Throws()
        {
            var b = Base();
            var r = BaselineComparer.Classify(b, new List<IdeDiff>(), Hashes(), p => false);
            var ex = Assert.Throws<InvalidOperationException>(() =>
                BaselineComparer.Update(b, new List<IdeDiff> { M("zzz.prg", "x") }, Hashes(), r, null));
            Assert.Contains("zzz.prg", ex.Message);
        }

        [Fact]
        public void Update_NeverAddsNewOrChangedOfUnchangedFiles()
        {
            var b = Base(M("a.prg", "x", "1", "2"));
            var u = UpdateWith(b, new[] { M("a.prg", "x", "1", "9"), M("a.prg", "y") }, Hashes());
            Assert.Single(u.Mismatches);
            Assert.Equal("2", u.Mismatches[0].New);
            Assert.Single(b.Mismatches);   // input not mutated
        }

        [Fact]
        public void Update_RemovesFixedAndLowersUnsupported()
        {
            var b = Base(M("a.prg", "x"), M("a.prg", "y"));
            b.Unsupported[("a.prg", "c3")] = 3;
            b.Unsupported[("a.prg", "c1")] = 1;
            b.Unsupported[("a.prg", "c2")] = 2;
            var run = new List<IdeDiff> { M("a.prg", "x"), U("a.prg", "c3"), U("a.prg", "c3"), U("a.prg", "c2"), U("a.prg", "c2"), U("a.prg", "c2") };
            var u = UpdateWith(b, run, Hashes());
            Assert.Equal(new[] { "x" }, u.Mismatches.Select(m => m.Key).ToArray());
            Assert.Equal(2, u.Unsupported[("a.prg", "c3")]);
            Assert.False(u.Unsupported.ContainsKey(("a.prg", "c1")));
            Assert.Equal(2, u.Unsupported[("a.prg", "c2")]);   // up is not taken over
        }

        [Fact]
        public void Update_TakesOverStaleFilesCompletely()
        {
            var b = Base(M("a.prg", "old"), M("b.prg", "x"), M("c.prg", "gone"));
            b.FileHashes["c.prg"] = "hc";
            b.Unsupported[("a.prg", "c")] = 5;
            b.Unsupported[("c.prg", "c")] = 1;
            var hashes = new Dictionary<string, string> { ["a.prg"] = "changed", ["b.prg"] = "hb", ["n.prg"] = "hn" };
            var run = new List<IdeDiff> { M("a.prg", "fresh"), U("a.prg", "d"), M("b.prg", "x"), M("n.prg", "nn") };
            var u = UpdateWith(b, run, hashes, p => p == "c.prg");
            Assert.Equal("changed", u.FileHashes["a.prg"]);
            Assert.Equal("hn", u.FileHashes["n.prg"]);
            Assert.False(u.FileHashes.ContainsKey("c.prg"));
            Assert.Equal(new[] { "a.prg|fresh", "b.prg|x", "n.prg|nn" },
                u.Mismatches.Select(m => m.Path + "|" + m.Key).OrderBy(s => s, StringComparer.Ordinal).ToArray());
            Assert.Equal(1, u.Unsupported[("a.prg", "d")]);
            Assert.False(u.Unsupported.ContainsKey(("a.prg", "c")));
            Assert.False(u.Unsupported.ContainsKey(("c.prg", "c")));
        }

        [Fact]
        public void Update_KeepsFilesNotInRunUnlessRemoved()
        {
            var b = Base(M("b.prg", "x"));
            b.Unsupported[("b.prg", "c")] = 4;
            var u = UpdateWith(b, new List<IdeDiff>(), new Dictionary<string, string> { ["a.prg"] = "ha" });
            Assert.Equal("hb", u.FileHashes["b.prg"]);
            Assert.Single(u.Mismatches);
            Assert.Equal(4, u.Unsupported[("b.prg", "c")]);
        }

        [Fact]
        public void Update_AcceptAddsOnlyMatchingFiles()
        {
            var b = Base(M("a.prg", "x"), M("b.prg", "x"));
            b.Unsupported[("a.prg", "c")] = 1;
            var run = new List<IdeDiff>
            {
                M("a.prg", "x", "1", "9"), M("a.prg", "y"), U("a.prg", "c"), U("a.prg", "c"),
                M("b.prg", "x", "1", "9"), M("b.prg", "y")
            };
            var u = UpdateWith(b, run, Hashes(), accept: p => p == "a.prg");
            var a = u.Mismatches.Where(m => m.Path == "a.prg").OrderBy(m => m.Key, StringComparer.Ordinal).ToList();
            Assert.Equal(2, a.Count);
            Assert.Equal("9", a[0].New);
            Assert.Equal("y", a[1].Key);
            Assert.Equal(2, u.Unsupported[("a.prg", "c")]);
            var bb = u.Mismatches.Where(m => m.Path == "b.prg").ToList();
            Assert.Single(bb);
            Assert.Equal("2", bb[0].New);
        }

        [Fact]
        public void Update_WithoutBaseline_WritesEverythingAsStale()
        {
            var run = new List<IdeDiff> { M("a.prg", "x"), U("a.prg", "c") };
            var u = UpdateWith(new Baseline(), run, Hashes());
            Assert.Equal("ha", u.FileHashes["a.prg"]);
            Assert.Equal("hb", u.FileHashes["b.prg"]);
            Assert.Single(u.Mismatches);
            Assert.Equal(1, u.Unsupported[("a.prg", "c")]);
        }
    }
}
