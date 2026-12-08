using System.Collections.Generic;
using System.Linq;
using XSharp.Syntax.Diff;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class IdeComparerTests
    {
        internal static IdeSpan Span(int start, int stop, int line = 0) =>
            new IdeSpan { StartLine = line, StartColumn = 0, EndLine = line, EndColumn = 1, Start = start, Stop = stop };

        internal static IdeEntity Entity(string kind, string name, int start, string? typeName = null, string? parent = null) =>
            new IdeEntity { Kind = kind, Name = name, ParentPath = parent, TypeName = typeName, Span = Span(start, start + 9, start / 10) };

        internal static IdeFile File(params IdeEntity[] entities)
        {
            var f = new IdeFile { Path = "a/b.prg", Dialect = "Core" };
            f.Entities.AddRange(entities);
            return f;
        }

        internal static IdeBlock Block(string keyword, int start, bool closed = true, params IdeBlockChild[] children)
        {
            var b = new IdeBlock { Keyword = keyword, Token = new IdeToken { Type = keyword, Start = start, Line = start / 10 }, Closed = closed };
            b.Children.AddRange(children);
            return b;
        }

        internal static IdeBlockChild Child(string keyword, int start) =>
            new IdeBlockChild { Keyword = keyword, Token = new IdeToken { Type = keyword, Start = start, Line = start / 10 } };

        private static IReadOnlyList<IdeDiff> Cmp(IdeFile o, IdeFile n, IdeArea areas = IdeArea.All) =>
            IdeComparer.Compare(o, n, Allowlist.Empty, areas);

        [Fact]
        public void Compare_IdenticalFiles_NoDiffs()
        {
            var o = File(Entity("Class", "C", 0), Entity("Method", "M", 20, "INT", "C"));
            var n = File(Entity("Class", "C", 0), Entity("Method", "M", 20, "INT", "C"));
            Assert.Empty(Cmp(o, n));
        }

        [Fact]
        public void Compare_NullAndEmptyStrings_AreEqual()
        {
            var o = File(Entity("Class", "C", 0));
            var n = File(Entity("Class", "C", 0));
            n.Entities[0].Namespace = "";
            Assert.Empty(Cmp(o, n));
        }

        [Fact]
        public void Compare_Overloads_MatchByOccurrence()
        {
            var o = File(Entity("Method", "Foo", 0, "INT"), Entity("Method", "Foo", 20, "INT"));
            var n = File(Entity("Method", "Foo", 0, "INT"), Entity("Method", "Foo", 20, "STRING"));
            var d = Assert.Single(Cmp(o, n));
            Assert.EndsWith("|1", d.Key);
            Assert.Equal("typeName", d.Field);
            Assert.Equal("INT", d.Old);
            Assert.Equal("STRING", d.New);
            Assert.Equal(DiffRule.Value, d.Rule);
            Assert.Equal(IdeArea.Entities, d.Area);
            Assert.Equal(DiffCategory.Mismatch, d.Category);
            Assert.Equal("a/b.prg", d.File);
            Assert.Equal(3, d.Line);   // old span StartLine 2 + 1
        }

        [Fact]
        public void Compare_MissingAndExtra()
        {
            var o = File(Entity("Method", "A", 0), Entity("Method", "B", 20));
            var n = File(Entity("Method", "A", 0), Entity("Method", "C", 40));
            var diffs = Cmp(o, n);
            Assert.Equal(2, diffs.Count);
            var missing = diffs.Single(d => d.Rule == DiffRule.MissingInNew);
            var extra = diffs.Single(d => d.Rule == DiffRule.ExtraInNew);
            Assert.Equal("|Method|B|0", missing.Key);
            Assert.Equal("|Method|C|0", extra.Key);
            Assert.Equal(3, missing.Line);
            Assert.Equal(5, extra.Line);
        }

        [Fact]
        public void Compare_ParameterField_Path()
        {
            var o = File(Entity("Method", "M", 0));
            var n = File(Entity("Method", "M", 0));
            o.Entities[0].Parameters.Add(new IdeParameter { Name = "a", TypeName = "INT" });
            o.Entities[0].Parameters.Add(new IdeParameter { Name = "b", TypeName = "INT" });
            n.Entities[0].Parameters.Add(new IdeParameter { Name = "a", TypeName = "INT" });
            n.Entities[0].Parameters.Add(new IdeParameter { Name = "b", TypeName = "LONG" });
            var d = Assert.Single(Cmp(o, n));
            Assert.Equal("parameters[1].typeName", d.Field);
            Assert.Equal("INT", d.Old);
            Assert.Equal("LONG", d.New);
        }

        [Fact]
        public void Compare_SpanAndListFields()
        {
            var o = File(Entity("Class", "C", 0));
            var n = File(Entity("Class", "C", 0));
            n.Entities[0].Span.Stop = 99;
            o.Entities[0].Modifiers.AddRange(new[] { "Public", "Static" });
            n.Entities[0].Modifiers.Add("Public");
            var diffs = Cmp(o, n);
            Assert.Equal(new[] { "modifiers", "span.stop" }, diffs.Select(d => d.Field).OrderBy(s => s).ToArray());
            var mod = diffs.Single(d => d.Field == "modifiers");
            Assert.Equal("Public, Static", mod.Old);
            Assert.Equal("Public", mod.New);
        }

        [Fact]
        public void Compare_Blocks_ByOffset()
        {
            var o = new IdeFile { Path = "x.prg" };
            var n = new IdeFile { Path = "x.prg" };
            o.Blocks.Add(Block("IF", 10, true, Child("ELSE", 30)));
            o.Blocks.Add(Block("WHILE", 50));
            n.Blocks.Add(Block("IF", 10, true, Child("ELSEIF", 30)));
            n.Blocks.Add(Block("FOR", 70));
            var diffs = Cmp(o, n);
            Assert.Equal(IdeArea.Blocks, diffs.Select(d => d.Area).Distinct().Single());
            var v = diffs.Single(d => d.Rule == DiffRule.Value && d.Field == "children[0].keyword");
            Assert.Equal("ELSE", v.Old);
            Assert.Equal("ELSEIF", v.New);
            Assert.Contains(diffs, d => d.Rule == DiffRule.MissingInNew && d.Key.Contains("50"));
            Assert.Contains(diffs, d => d.Rule == DiffRule.ExtraInNew && d.Key.Contains("70"));
        }

        [Fact]
        public void Compare_Locals_PerEntity()
        {
            var o = File(Entity("Method", "M", 0), Entity("Method", "N", 20));
            var n = File(Entity("Method", "M", 0), Entity("Method", "N", 20));
            o.LocalsByEntity["|Method|M|0"] = new List<IdeLocal> { new IdeLocal { Name = "x", TypeName = "INT", Span = Span(2, 3) }, new IdeLocal { Name = "x", TypeName = "INT", Span = Span(4, 5) } };
            n.LocalsByEntity["|Method|M|0"] = new List<IdeLocal> { new IdeLocal { Name = "x", TypeName = "INT", Span = Span(2, 3) }, new IdeLocal { Name = "x", TypeName = "LONG", Span = Span(4, 5) } };
            o.LocalsByEntity["|Method|N|0"] = new List<IdeLocal> { new IdeLocal { Name = "y", Span = Span(22, 23) } };
            n.LocalsByEntity["|Method|N|0"] = new List<IdeLocal>();
            n.LocalsByEntity["|Method|Z|0"] = new List<IdeLocal> { new IdeLocal { Name = "z", Span = Span(60, 61) } };
            var diffs = Cmp(o, n);
            Assert.All(diffs, d => Assert.Equal(IdeArea.Locals, d.Area));
            Assert.Equal(3, diffs.Count);
            var v = diffs.Single(d => d.Rule == DiffRule.Value);
            Assert.Equal("typeName", v.Field);
            Assert.StartsWith("|Method|M|0", v.Key);
            Assert.Contains("x", v.Key);
            Assert.Contains(diffs, d => d.Rule == DiffRule.MissingInNew && d.Key.StartsWith("|Method|N|0"));
            Assert.Contains(diffs, d => d.Rule == DiffRule.ExtraInNew && d.Key.StartsWith("|Method|Z|0"));
        }

        [Fact]
        public void Classify_CrashOnEitherSide_SingleCrashDiff()
        {
            var o = File(Entity("Method", "A", 0));
            var n = File();
            n.Crash = "boom";
            var d = Assert.Single(Cmp(o, n));
            Assert.Equal(DiffCategory.Crash, d.Category);
            var d2 = Assert.Single(Cmp(new IdeFile { Path = "p.prg", Crash = "x" }, File(Entity("Method", "A", 0))));
            Assert.Equal(DiffCategory.Crash, d2.Category);
            Assert.Equal("p.prg", d2.File);
        }

        [Fact]
        public void Classify_DiffInsideUnsupportedRegion_IsUnsupported()
        {
            var o = new IdeFile { Path = "x.prg" };
            var n = new IdeFile { Path = "x.prg" };
            o.Blocks.Add(Block("IF", 10, true, Child("CASE", 30)));
            n.Blocks.Add(Block("IF", 10, false));
            n.Unsupported.Add(new IdeUnsupported { Construct = "CASE", Start = 25, Stop = 35 });
            var diffs = Cmp(o, n);
            Assert.NotEmpty(diffs);
            Assert.All(diffs, d =>
            {
                Assert.Equal(DiffCategory.Unsupported, d.Category);
                Assert.Equal("CASE", d.Construct);
            });
        }

        [Fact]
        public void Classify_BlockDiffWithRegionInsideBody_IsUnsupported()
        {
            var o = new IdeFile { Path = "x.prg" };
            var n = new IdeFile { Path = "x.prg" };
            o.Blocks.Add(Block("IF", 10, true, Child("ELSE", 50)));
            n.Blocks.Add(Block("IF", 10, false, Child("ELSE", 50)));
            n.Unsupported.Add(new IdeUnsupported { Construct = "BODY", Start = 20, Stop = 30 });
            var d = Assert.Single(Cmp(o, n));
            Assert.Equal(DiffCategory.Unsupported, d.Category);
            Assert.Equal("BODY", d.Construct);
        }

        [Fact]
        public void Compare_Blocks_DuplicateOffsets_PairedByOccurrence()
        {
            var o = new IdeFile { Path = "x.prg" };
            var n = new IdeFile { Path = "x.prg" };
            o.Blocks.Add(Block("IF", 10));
            o.Blocks.Add(Block("IF", 10));
            o.Blocks.Add(Block("IF", 10));
            n.Blocks.Add(Block("IF", 10));
            n.Blocks.Add(Block("IF", 10, false));
            var diffs = Cmp(o, n);
            Assert.Equal(2, diffs.Count);
            Assert.Contains(diffs, d => d.Rule == DiffRule.Value && d.Field == "closed" && d.Key == "block|10|1");
            Assert.Contains(diffs, d => d.Rule == DiffRule.MissingInNew && d.Key == "block|10|2");
            var extra = Cmp(n, o);
            Assert.Contains(extra, d => d.Rule == DiffRule.ExtraInNew && d.Key == "block|10|2");
        }

        [Fact]
        public void Classify_HeaderDiffOutsideUnsupportedRegion_IsMismatch()
        {
            var o = File(Entity("Method", "M", 0, "INT"), Entity("Method", "N", 100, "INT"));
            var n = File(Entity("Method", "M", 0, "LONG"), Entity("Method", "N", 100, "INT"));
            n.Unsupported.Add(new IdeUnsupported { Construct = "CASE", Start = 100, Stop = 109 });
            var d = Assert.Single(Cmp(o, n));
            Assert.Equal(DiffCategory.Mismatch, d.Category);
            Assert.Null(d.Construct);
        }

        /// <summary>A region inside a member does not hide a diff of the class header; it still hides the member's own diffs.</summary>
        [Fact]
        public void Classify_ClassDiffWithRegionInsideMember_IsMismatch()
        {
            IdeFile Make(string baseType)
            {
                var c = new IdeEntity { Kind = "Class", Name = "C", BaseTypeName = baseType, Span = Span(0, 99) };
                var m = new IdeEntity { Kind = "Method", Name = "M", ParentPath = "C", TypeName = baseType, Span = Span(20, 59, 2) };
                return File(c, m);
            }
            var o = Make("A");
            var n = Make("B");
            n.Unsupported.Add(new IdeUnsupported { Construct = "INSIDE", Start = 30, Stop = 35 });
            var diffs = Cmp(o, n);
            Assert.Equal(2, diffs.Count);
            Assert.Equal(DiffCategory.Mismatch, diffs.Single(d => d.Key == "|Class|C|0").Category);
            var member = diffs.Single(d => d.Key == "C|Method|M|0");
            Assert.Equal(DiffCategory.Unsupported, member.Category);
            Assert.Equal("INSIDE", member.Construct);
        }

        /// <summary>A region in the class header line (not inside any member) hides the class's diffs.</summary>
        [Fact]
        public void Classify_ClassDiffWithRegionInHeader_IsUnsupported()
        {
            IdeFile Make(string baseType) => File(
                new IdeEntity { Kind = "Class", Name = "C", BaseTypeName = baseType, Span = Span(0, 99) },
                new IdeEntity { Kind = "Method", Name = "M", ParentPath = "C", Span = Span(20, 59, 2) });
            var o = Make("A");
            var n = Make("B");
            n.Unsupported.Add(new IdeUnsupported { Construct = "HEADER", Start = 8, Stop = 15 });
            var d = Assert.Single(Cmp(o, n));
            Assert.Equal(DiffCategory.Unsupported, d.Category);
            Assert.Equal("HEADER", d.Construct);
        }

        [Fact]
        public void Classify_EntityDiffOverlappingRegion_IsUnsupported()
        {
            var o = File(Entity("Method", "M", 0, "INT"));
            var n = File(Entity("Method", "M", 0, "LONG"));
            n.Unsupported.Add(new IdeUnsupported { Construct = "FIRST", Start = 5, Stop = 6 });
            n.Unsupported.Add(new IdeUnsupported { Construct = "SECOND", Start = 5, Stop = 6 });
            var d = Assert.Single(Cmp(o, n));
            Assert.Equal(DiffCategory.Unsupported, d.Category);
            Assert.Equal("FIRST", d.Construct);
        }

        [Fact]
        public void Compare_AreasFilter_OnlyEntities()
        {
            var o = File(Entity("Method", "M", 0, "INT"));
            var n = File(Entity("Method", "M", 0, "LONG"));
            o.Blocks.Add(Block("IF", 10));
            o.LocalsByEntity["|Method|M|0"] = new List<IdeLocal> { new IdeLocal { Name = "x" } };
            Assert.Equal(3, Cmp(o, n).Count);
            var d = Assert.Single(Cmp(o, n, IdeArea.Entities));
            Assert.Equal(IdeArea.Entities, d.Area);
        }
    }
}
