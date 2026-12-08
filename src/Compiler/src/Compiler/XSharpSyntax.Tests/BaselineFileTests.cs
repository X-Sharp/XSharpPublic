using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Security.Cryptography;
using System.Text;
using XSharp.Syntax.Diff;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class BaselineFileTests
    {
        private static string Temp(string ext = ".tsv")
        {
            return Path.Combine(Path.GetTempPath(), "baseline-" + Guid.NewGuid().ToString("N") + ext);
        }

        private static Baseline Sample()
        {
            var b = new Baseline();
            b.FileHashes["Core/b.prg"] = "bb";
            b.FileHashes["Core/a.prg"] = "aa";
            b.Mismatches.Add(new BaselineMismatch { Path = "Core/a.prg", Area = IdeArea.Entities, Rule = DiffRule.MissingInNew, Key = "k1", Field = null, Old = null, New = null });
            b.Mismatches.Add(new BaselineMismatch { Path = "Core/a.prg", Area = IdeArea.Locals, Rule = DiffRule.Value, Key = "k2", Field = "StartLine", Old = "3", New = "4" });
            b.Unsupported[("Core/a.prg", "Xml")] = 2;
            b.Unsupported[("Core/b.prg", "Pragma")] = 1;
            return b;
        }

        private static void AssertSame(Baseline x, Baseline y)
        {
            Assert.Equal(x.FileHashes.OrderBy(k => k.Key), y.FileHashes.OrderBy(k => k.Key));
            Assert.Equal(x.Unsupported.OrderBy(k => k.Key), y.Unsupported.OrderBy(k => k.Key));
            AssertSameEntries(x.Mismatches, y.Mismatches);
            AssertSameEntries(x.Allowlisted, y.Allowlisted);
        }

        private static void AssertSameEntries(List<BaselineMismatch> x, List<BaselineMismatch> y)
        {
            Assert.Equal(x.Count, y.Count);
            var xs = x.OrderBy(m => m.Identity, StringComparer.Ordinal).ToList();
            var ys = y.OrderBy(m => m.Identity, StringComparer.Ordinal).ToList();
            for (int i = 0; i < xs.Count; i++)
            {
                Assert.Equal(xs[i].Identity, ys[i].Identity);
                Assert.Equal(xs[i].Old, ys[i].Old);
                Assert.Equal(xs[i].New, ys[i].New);
            }
        }

        [Fact]
        public void Baseline_SaveLoad_RoundTripsAllowlistedLines()
        {
            var p = Temp();
            try
            {
                var b = Sample();
                b.Allowlisted.Add(new BaselineMismatch { Path = "Core/a.prg", Area = IdeArea.Entities, Rule = DiffRule.Value, Key = "k1", Field = "span.stop", Old = "10", New = "9" });
                b.Allowlisted.Add(new BaselineMismatch { Path = "Core/b.prg", Area = IdeArea.Locals, Rule = DiffRule.MissingInNew, Key = "k\t3", Field = null, Old = "-", New = null });
                b.Save(p);
                var rest = File.ReadAllText(p).Split('\n').Skip(1).Where(l => l.Length > 0).ToList();
                Assert.Equal(8, rest.Count);
                Assert.Equal(rest.OrderBy(l => l, StringComparer.Ordinal), rest);
                var aLines = rest.Where(l => l.StartsWith("A\t", StringComparison.Ordinal)).ToList();
                Assert.Equal(2, aLines.Count);
                Assert.All(aLines, l => Assert.Equal(7, l.Count(c => c == '\t')));
                Assert.Contains("A\tCore/a.prg\tEntities\tValue\tk1\tspan.stop\t10\t9", aLines);
                Assert.Contains("A\tCore/b.prg\tLocals\tMissingInNew\tk\\t3\t-\t\\-\t-", aLines);
                var loaded = Baseline.Load(p);
                AssertSame(b, loaded);
                Assert.Equal(2, loaded.Mismatches.Count);   // A lines do not mix with M lines
            }
            finally { File.Delete(p); }
        }

        [Theory]
        [InlineData("F\tx.prg\tabc\nF\tx.prg\tdef\n", "line 3", "duplicate")]
        [InlineData("F\tx.prg\tabc\nU\tx.prg\tXml\t1\nU\tx.prg\tXml\t2\n", "line 4", "duplicate")]
        [InlineData("F\t-\tabc\n", "line 2", "path")]
        [InlineData("F\t\tabc\n", "line 2", "path")]
        [InlineData("U\t-\tXml\t1\n", "line 2", "path")]
        [InlineData("U\tx.prg\t-\t1\n", "line 2", "construct")]
        [InlineData("U\tx.prg\t\t1\n", "line 2", "construct")]
        [InlineData("M\t-\tEntities\tValue\tk\tf\t1\t2\n", "line 2", "path")]
        [InlineData("A\t\tEntities\tValue\tk\tf\t1\t2\n", "line 2", "path")]
        public void Baseline_Load_DuplicateOrEmptyKey_Throws(string body, string line, string what)
        {
            var p = Temp();
            try
            {
                File.WriteAllText(p, "# xsharp-syntax-diff baseline v1\n" + body, new UTF8Encoding(false));
                var ex = Assert.Throws<InvalidDataException>(() => Baseline.Load(p));
                Assert.Contains(line, ex.Message);
                Assert.Contains(what, ex.Message);
            }
            finally { File.Delete(p); }
        }

        [Fact]
        public void Baseline_SaveLoad_RoundTrips()
        {
            var p = Temp();
            try
            {
                var b = Sample();
                b.Save(p);
                var text = File.ReadAllText(p);
                var lines = text.Split('\n');
                Assert.Equal("# xsharp-syntax-diff baseline v1", lines[0]);
                var rest = lines.Skip(1).Where(l => l.Length > 0).ToList();
                Assert.Equal(6, rest.Count);
                Assert.Equal(rest.OrderBy(l => l, StringComparer.Ordinal), rest);
                Assert.Equal("", lines[lines.Length - 1]);
                Assert.DoesNotContain('\r', text);
                AssertSame(b, Baseline.Load(p));
            }
            finally { File.Delete(p); }
        }

        [Fact]
        public void Baseline_SaveLoad_RoundTripsVerdictLines()
        {
            var p = Temp();
            try
            {
                var b = Sample();
                b.Verdicts["Core/b.prg"] = ("error", "ok");
                b.Verdicts["Core/a\tx.prg"] = ("ok", "error");
                b.Save(p);
                var rest = File.ReadAllText(p).Split('\n').Skip(1).Where(l => l.Length > 0).ToList();
                Assert.Equal(8, rest.Count);
                Assert.Equal(rest.OrderBy(l => l, StringComparer.Ordinal), rest);
                Assert.Contains("V\tCore/b.prg\terror\tok", rest);
                Assert.Contains("V\tCore/a\\tx.prg\tok\terror", rest);
                var loaded = Baseline.Load(p);
                Assert.Equal(b.Verdicts.OrderBy(k => k.Key, StringComparer.Ordinal), loaded.Verdicts.OrderBy(k => k.Key, StringComparer.Ordinal));
                AssertSame(b, loaded);
            }
            finally { File.Delete(p); }
        }

        [Theory]
        [InlineData("V\tx.prg\tok\terror\nV\tx.prg\terror\tok\n", "line 3", "duplicate")]
        [InlineData("V\t-\tok\terror\n", "line 2", "path")]
        [InlineData("V\tx.prg\tok\n", "line 2", "expected 4 fields")]
        [InlineData("V\tx.prg\tok\tmaybe\n", "line 2", "verdict")]
        [InlineData("V\tx.prg\t-\terror\n", "line 2", "verdict")]
        public void Baseline_Load_InvalidVerdictLine_Throws(string body, string line, string what)
        {
            var p = Temp();
            try
            {
                File.WriteAllText(p, "# xsharp-syntax-diff baseline v1\n" + body, new UTF8Encoding(false));
                var ex = Assert.Throws<InvalidDataException>(() => Baseline.Load(p));
                Assert.Contains(line, ex.Message);
                Assert.Contains(what, ex.Message);
            }
            finally { File.Delete(p); }
        }

        [Fact]
        public void Baseline_EscapingRoundTrips()
        {
            var p = Temp();
            try
            {
                var values = new string?[] { "a\tb", "l1\r\nl2", "c:\\x", "-", null, "" };
                var b = new Baseline();
                for (int i = 0; i < values.Length; i++)
                    b.Mismatches.Add(new BaselineMismatch { Path = "p" + i, Area = IdeArea.Blocks, Rule = DiffRule.Value, Key = "k", Field = values[i], Old = values[i], New = values[values.Length - 1 - i] });
                b.Save(p);
                foreach (var l in File.ReadAllText(p).Split('\n').Where(l => l.StartsWith("M\t")))
                    Assert.Equal(7, l.Count(c => c == '\t'));
                AssertSame(b, Baseline.Load(p));
                var loaded = Baseline.Load(p).Mismatches.OrderBy(m => m.Path, StringComparer.Ordinal).ToList();
                for (int i = 0; i < values.Length; i++)
                {
                    Assert.Equal(values[i], loaded[i].Field);
                    Assert.Equal(values[i], loaded[i].Old);
                    Assert.Equal(values[values.Length - 1 - i], loaded[i].New);
                }
            }
            finally { File.Delete(p); }
        }

        [Fact]
        public void Baseline_LoadsCrlfFile()
        {
            var p = Temp();
            var q = Temp();
            try
            {
                var b = Sample();
                b.Save(p);
                File.WriteAllText(q, File.ReadAllText(p).Replace("\n", "\r\n"), new UTF8Encoding(false));
                AssertSame(b, Baseline.Load(q));
            }
            finally { File.Delete(p); File.Delete(q); }
        }

        [Fact]
        public void Baseline_HashIgnoresBomAndLineEnds()
        {
            var p = Temp(".txt");
            var q = Temp(".txt");
            try
            {
                File.WriteAllText(p, "\uFEFFa\r\nb", new UTF8Encoding(false));
                File.WriteAllText(q, "a\nb", new UTF8Encoding(false));
                Assert.Equal(Baseline.HashFile(q), Baseline.HashFile(p));
                var expected = Convert.ToHexString(SHA256.HashData(Encoding.UTF8.GetBytes("a\nb"))).ToLowerInvariant();
                Assert.Equal(expected, Baseline.HashText("a\nb"));
                Assert.Equal(expected, Baseline.HashFile(p));
            }
            finally { File.Delete(p); File.Delete(q); }
        }

        [Fact]
        public void Baseline_IgnoresCommentLinesAfterHeader()
        {
            var p = Temp();
            try
            {
                File.WriteAllText(p, "# xsharp-syntax-diff baseline v1\n# a comment\nF\tx.prg\tabc\n", new UTF8Encoding(false));
                Assert.Equal("abc", Baseline.Load(p).FileHashes["x.prg"]);
            }
            finally { File.Delete(p); }
        }

        [Fact]
        public void Baseline_Load_BadHeader_Throws()
        {
            var p = Temp();
            try
            {
                File.WriteAllText(p, "# wrong\nF\tx\ty\n");
                var ex = Assert.Throws<InvalidDataException>(() => Baseline.Load(p));
                Assert.Contains("line 1", ex.Message);
            }
            finally { File.Delete(p); }
        }

        [Fact]
        public void Baseline_Load_WrongFieldCount_Throws()
        {
            var p = Temp();
            try
            {
                File.WriteAllText(p, "# xsharp-syntax-diff baseline v1\nF\tx.prg\tabc\nU\tx.prg\tXml\n");
                var ex = Assert.Throws<InvalidDataException>(() => Baseline.Load(p));
                Assert.Contains("line 3", ex.Message);
                File.WriteAllText(p, "# xsharp-syntax-diff baseline v1\nZ\tx\n");
                ex = Assert.Throws<InvalidDataException>(() => Baseline.Load(p));
                Assert.Contains("line 2", ex.Message);
            }
            finally { File.Delete(p); }
        }
    }
}
