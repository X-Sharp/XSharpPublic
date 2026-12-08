using System;
using System.IO;
using System.Linq;
using XSharp.Syntax.Diff;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class AllowlistTests
    {
        private static string TempJson(string json)
        {
            var p = Path.Combine(Path.GetTempPath(), "allowlist-" + Guid.NewGuid().ToString("N") + ".json");
            File.WriteAllText(p, json);
            return p;
        }

        private static Allowlist Load(string json)
        {
            var p = TempJson(json);
            try { return Allowlist.Load(p); }
            finally { File.Delete(p); }
        }

        private static IdeDiff MethodDiff(string file = "corpus/x/a.prg") => new IdeDiff
        {
            File = file, Area = IdeArea.Entities, Category = DiffCategory.Mismatch, Rule = DiffRule.Value,
            Key = "|Method|Foo|0", Field = "typeName", Old = "INT", New = "LONG"
        };

        [Fact]
        public void Allowlist_Matches_SetsIndexAndCategory()
        {
            var al = Load("[ { \"files\": \"other/**\", \"reason\": \"r0\" }, " +
                          "{ \"files\": \"corpus/**/*.prg\", \"area\": \"Entities\", \"entityKind\": \"Method\", \"field\": \"typeName\", \"rule\": \"Value\", \"old\": \"IN.\", \"new\": \"L.*\", \"reason\": \"r1\" } ]");
            var diffs = IdeComparer.Compare(
                new IdeFile { Path = "corpus/x/a.prg", Entities = { new IdeEntity { Kind = "Method", Name = "Foo", TypeName = "INT" } } },
                new IdeFile { Path = "corpus/x/a.prg", Entities = { new IdeEntity { Kind = "Method", Name = "Foo", TypeName = "LONG" } } },
                al);
            var d = Assert.Single(diffs);
            Assert.Equal(DiffCategory.Allowlisted, d.Category);
            Assert.Equal(1, d.AllowlistIndex);
            Assert.Equal(1, al.Match(MethodDiff()));
            Assert.Equal(new[] { 0 }, al.UnusedEntries());
        }

        [Fact]
        public void Allowlist_NonMatching_ReturnsNull()
        {
            var al = Load("[ { \"files\": \"corpus/*.prg\", \"reason\": \"r\" }, { \"files\": \"**\", \"entityKind\": \"Class\", \"reason\": \"r\" }, " +
                          "{ \"files\": \"**\", \"old\": \"IN\", \"reason\": \"r\" }, { \"files\": \"**\", \"area\": \"Blocks\", \"reason\": \"r\" } ]");
            Assert.Null(al.Match(MethodDiff()));   // '*' does not cross '/'; Class; old not anchored-whole; area
        }

        private static IdeDiff SpanDiff(string oldValue, string newValue) => new IdeDiff
        {
            File = "corpus/x/a.prg", Area = IdeArea.Locals, Category = DiffCategory.Mismatch, Rule = DiffRule.Value,
            Key = "|Function|F|0|local|x|0", Field = "span.start", Old = oldValue, New = newValue
        };

        private const string DeltaEntry = "[ { \"files\": \"**\", \"area\": \"Locals\", \"field\": \"span.start\", \"rule\": \"Value\", \"delta\": 1, \"reason\": \"Q10\" } ]";

        [Fact]
        public void Allowlist_Delta_MatchesOldMinusNew()
        {
            Assert.Equal(0, Load(DeltaEntry).Match(SpanDiff("89", "88")));
        }

        [Fact]
        public void Allowlist_Delta_OtherDifference_DoesNotMatch()
        {
            var al = Load(DeltaEntry);
            Assert.Null(al.Match(SpanDiff("90", "88")));
            Assert.Null(al.Match(SpanDiff("88", "89")));
        }

        [Fact]
        public void Allowlist_Delta_NonIntegerValues_DoNotMatch()
        {
            var al = Load(DeltaEntry);
            Assert.Null(al.Match(SpanDiff("x", "88")));
            Assert.Null(al.Match(SpanDiff("89", null!)));
            Assert.Null(al.Match(SpanDiff("1.5", "0.5")));
        }

        [Fact]
        public void Allowlist_Delta_NotAnInteger_Throws()
        {
            Assert.Throws<AllowlistException>(() => Load("[ { \"files\": \"**\", \"delta\": \"1\", \"reason\": \"r\" } ]"));
        }

        [Fact]
        public void Allowlist_MissingReason_Throws()
        {
            var ex = Assert.Throws<AllowlistException>(() =>
                Load("[ { \"files\": \"**\", \"reason\": \"ok\" }, { \"files\": \"**\", \"reason\": \"ok\" }, { \"files\": \"**\", \"reason\": \"  \" } ]"));
            Assert.Contains("entry 2", ex.Message);
            ex = Assert.Throws<AllowlistException>(() => Load("[ { \"files\": \"**\" } ]"));
            Assert.Contains("entry 0", ex.Message);
        }

        [Fact]
        public void Allowlist_UnusedEntries_Listed()
        {
            var al = Load("[ { \"files\": \"**\", \"reason\": \"a\" }, { \"files\": \"nomatch/**\", \"reason\": \"b\" }, { \"files\": \"corpus/**\", \"reason\": \"c\" } ]");
            Assert.Equal(new[] { 0, 1, 2 }, al.UnusedEntries());
            Assert.Equal(0, al.Match(MethodDiff()));
            Assert.Equal(new[] { 1, 2 }, al.UnusedEntries());
        }

        [Fact]
        public void Allowlist_DoubleStarSlash_MatchesZeroDirectories()
        {
            var al = Load("[ { \"files\": \"corpus/**/*.prg\", \"reason\": \"r\" } ]");
            Assert.Equal(0, al.Match(MethodDiff("corpus/a.prg")));
            Assert.Equal(0, al.Match(MethodDiff("corpus/x/y/a.prg")));
            Assert.Null(al.Match(MethodDiff("other/a.prg")));
        }

        // ---- "when" ----

        private const string WhenPrefix = "{ \"files\": \"**\", \"area\": \"Entities\", \"field\": \"span.stop\", \"reason\": \"r\", \"when\": ";

        private static IdeFile TwoFunctions(bool lastDocumented)
        {
            var f = new IdeFile { Path = "corpus/x/a.prg" };
            f.Entities.Add(new IdeEntity { Kind = "Function", Name = "A", XmlComments = "<summary>a</summary>", Span = new IdeSpan() });
            f.Entities.Add(new IdeEntity { Kind = "Function", Name = "B", XmlComments = lastDocumented ? "<summary>b</summary>" : null, Span = new IdeSpan() });
            return f;
        }

        private static IdeDiff StopDiff(IdeFile f, int entity) => new IdeDiff
        {
            File = "corpus/x/a.prg", Area = IdeArea.Entities, Category = DiffCategory.Mismatch, Rule = DiffRule.Value,
            Key = IdeKeys.EntityKey(f.Entities[entity], 0), Field = "span.stop", Old = "10", New = "9"
        };

        [Fact]
        public void Allowlist_When_AllPredicatesMustHold()
        {
            var al = Load("[ " + WhenPrefix + "[\"oldIsLastEntity\", \"oldHasXmlDoc\"] } ]");
            Assert.True(al.UsesFacts);

            var undocumented = TwoFunctions(false);
            var f1 = new Lazy<OldFacts>(() => OldFacts.Build(undocumented, ""));
            Assert.Null(al.Match(StopDiff(undocumented, 1), f1));   // last, but no xml doc
            Assert.Null(al.Match(StopDiff(undocumented, 0), f1));   // xml doc, but not last

            var documented = TwoFunctions(true);
            var f2 = new Lazy<OldFacts>(() => OldFacts.Build(documented, ""));
            Assert.Null(al.Match(StopDiff(documented, 0), f2));
            Assert.Equal(0, al.Match(StopDiff(documented, 1), f2));
        }

        [Fact]
        public void Allowlist_When_NoFacts_DoesNotMatch()
        {
            var al = Load("[ " + WhenPrefix + "[\"oldIsLastEntity\"] } ]");
            Assert.Null(al.Match(StopDiff(TwoFunctions(false), 1)));
            Assert.Null(al.Match(StopDiff(TwoFunctions(false), 1), null));
        }

        [Fact]
        public void Allowlist_HasWhen_PerEntry()
        {
            var al = Load("[ { \"files\": \"**\", \"reason\": \"r\" }, " + WhenPrefix + "[\"oldIsLastEntity\"] } ]");
            Assert.False(al.HasWhen(0));
            Assert.True(al.HasWhen(1));
            Assert.Throws<ArgumentOutOfRangeException>(() => al.HasWhen(2));
        }

        [Fact]
        public void Allowlist_WithoutWhen_DoesNotUseFacts()
        {
            Assert.False(Load("[ { \"files\": \"**\", \"reason\": \"r\" } ]").UsesFacts);
            Assert.False(Allowlist.Empty.UsesFacts);
        }

        [Fact]
        public void Allowlist_When_UnknownPredicate_Throws()
        {
            var ex = Assert.Throws<AllowlistException>(() => Load("[ " + WhenPrefix + "[\"oldIsFirstEntity\"] } ]"));
            Assert.Contains("oldIsFirstEntity", ex.Message);
            Assert.Contains("entry 0", ex.Message);
        }

        [Fact]
        public void Allowlist_When_NotAllowlistable_Throws()
        {
            var ex = Assert.Throws<AllowlistException>(() => Load("[ " + WhenPrefix + "[\"oldIsLastEntity\", \"insideIfRegion\"] } ]"));
            Assert.Contains("insideIfRegion", ex.Message);
        }

        [Fact]
        public void Allowlist_When_NotAnArrayOfStrings_Throws()
        {
            Assert.Throws<AllowlistException>(() => Load("[ " + WhenPrefix + "\"oldIsLastEntity\" } ]"));
            Assert.Throws<AllowlistException>(() => Load("[ " + WhenPrefix + "[1] } ]"));
            Assert.Throws<AllowlistException>(() => Load("[ " + WhenPrefix + "[] } ]"));
        }

        [Fact]
        public void Allowlist_When_WithoutAreaOrField_Throws()
        {
            var noArea = Assert.Throws<AllowlistException>(() =>
                Load("[ { \"files\": \"**\", \"reason\": \"r\" }, { \"files\": \"**\", \"field\": \"span.stop\", \"reason\": \"r\", \"when\": [\"oldHasXmlDoc\"] } ]"));
            Assert.Contains("entry 1", noArea.Message);
            Assert.Throws<AllowlistException>(() => Load("[ { \"files\": \"**\", \"area\": \"Locals\", \"reason\": \"r\", \"when\": [\"oldHasXmlDoc\"] } ]"));
            // rule Value is not narrow enough, MissingInNew/ExtraInNew is
            Assert.Throws<AllowlistException>(() => Load("[ { \"files\": \"**\", \"area\": \"Locals\", \"rule\": \"Value\", \"reason\": \"r\", \"when\": [\"oldHasXmlDoc\"] } ]"));
            Assert.True(Load("[ { \"files\": \"**\", \"area\": \"Entities\", \"rule\": \"MissingInNew\", \"reason\": \"r\", \"when\": [\"oldHasXmlDoc\"] } ]").UsesFacts);
        }

        // ---- the committed allowlist.json ----

        private static string CommittedAllowlistPath
            => Path.Combine(Corpus.RepoRoot, "src", "Compiler", "src", "Compiler", "XSharpSyntax.Diff", "allowlist.json");

        /// <summary>The index of the committed entry that matches a customAttributes diff of a method whose old value is <paramref name="oldValue"/>.</summary>
        private static int? MatchCustomAttributes(Allowlist al, string oldValue, string newValue)
        {
            var f = new IdeFile { Path = "src/Runtime/a.prg" };
            f.Entities.Add(new IdeEntity { Kind = "Method", Name = "Foo", CustomAttributes = oldValue, Span = new IdeSpan() });
            f.Entities.Add(new IdeEntity { Kind = "Method", Name = "Bar", Span = new IdeSpan() });
            var d = new IdeDiff
            {
                File = f.Path, Area = IdeArea.Entities, Category = DiffCategory.Mismatch, Rule = DiffRule.Value,
                Key = IdeKeys.EntityKey(f.Entities[0], 0), Field = "customAttributes", Old = oldValue, New = newValue
            };
            return al.Match(d, new Lazy<OldFacts>(() => OldFacts.Build(f, "")));
        }

        [Fact]
        public void Entry82_MatchesOnlyCommentPrefixedOld()
        {
            // entry 82 (Q34) pins both sides: old starts with white space, a comment or a # line and ends with "]",
            // new is the attribute lists only
            var al = Allowlist.Load(CommittedAllowlistPath);
            Assert.Equal(82, MatchCustomAttributes(al, "// c\r\n[A]", "[A]"));
            Assert.Equal(82, MatchCustomAttributes(al, "/// <summary/>\r\n    [A] [B]", "[A] [B]"));
            Assert.Equal(82, MatchCustomAttributes(al, "#region x\r\n[A]", "[A]"));
            Assert.Null(MatchCustomAttributes(al, "x[A]", "[A]"));
            Assert.Null(MatchCustomAttributes(al, "// c\r\n[A]", "[A] x"));
            // both patterns end with \z, so a line break behind the last "]" does not match
            Assert.Null(MatchCustomAttributes(al, "// c\r\n[A]\n", "[A]"));
            Assert.Null(MatchCustomAttributes(al, "// c\r\n[A]", "[A]\n"));
            var entry = System.Text.Json.JsonDocument.Parse(File.ReadAllText(CommittedAllowlistPath)).RootElement[82];
            Assert.EndsWith(@"\]\z", entry.GetProperty("old").GetString());
            Assert.EndsWith(@"\]\z", entry.GetProperty("new").GetString());
        }

        [Fact]
        public void Entry89_VoStructInterfacesBothEmpty()
        {
            // Q45: XsParser's [""] and the adapter's [] of a VOSTRUCT without ALIGN both print as ""
            var al = Allowlist.Load(CommittedAllowlistPath);
            IdeDiff Interfaces(string kind, string? oldValue, string? newValue) => new IdeDiff
            {
                File = "src/Runtime/a.prg", Area = IdeArea.Entities, Category = DiffCategory.Mismatch, Rule = DiffRule.Value,
                Key = "|" + kind + "|P|0", Field = "interfaces", Old = oldValue, New = newValue
            };
            var f = new IdeFile { Path = "src/Runtime/a.prg" };
            var facts = new Lazy<OldFacts>(() => OldFacts.Build(f, ""));
            Assert.Equal(89, al.Match(Interfaces("VOStruct", "", ""), facts));
            Assert.Null(al.Match(Interfaces("VOStruct", "", "IFoo"), facts));
            Assert.Null(al.Match(Interfaces("VOStruct", "IFoo", ""), facts));
            Assert.Null(al.Match(Interfaces("Class", "", ""), facts));
        }

        [Fact]
        public void Entries90To95_LastVoDefineAndVoGlobalEnds()
        {
            // Q3/Q12 for the last DEFINE / GLOBAL of a file, the 83-88 pattern
            var al = Allowlist.Load(CommittedAllowlistPath);
            var f = new IdeFile { Path = "src/Runtime/a.prg" };
            f.Entities.Add(new IdeEntity { Kind = "VODefine", Name = "A", Span = new IdeSpan() });
            f.Entities.Add(new IdeEntity { Kind = "VOGlobal", Name = "G", Span = new IdeSpan() });
            f.Entities.Add(new IdeEntity { Kind = "VODefine", Name = "B", Span = new IdeSpan() });
            var g = new IdeFile { Path = "src/Runtime/b.prg" };
            g.Entities.Add(new IdeEntity { Kind = "VOGlobal", Name = "G", Span = new IdeSpan() });
            IdeDiff End(IdeFile file, string key, string field) => new IdeDiff
            {
                File = file.Path, Area = IdeArea.Entities, Category = DiffCategory.Mismatch, Rule = DiffRule.Value,
                Key = key, Field = field, Old = "99", New = "50"
            };
            var facts = new Lazy<OldFacts>(() => OldFacts.Build(f, ""));
            var gFacts = new Lazy<OldFacts>(() => OldFacts.Build(g, ""));
            Assert.Equal(90, al.Match(End(f, "|VODefine|B|0", "span.stop"), facts));
            Assert.Equal(91, al.Match(End(f, "|VODefine|B|0", "span.endLine"), facts));
            Assert.Equal(92, al.Match(End(f, "|VODefine|B|0", "span.endColumn"), facts));
            Assert.Equal(93, al.Match(End(g, "|VOGlobal|G|0", "span.stop"), gFacts));
            Assert.Equal(94, al.Match(End(g, "|VOGlobal|G|0", "span.endLine"), gFacts));
            Assert.Equal(95, al.Match(End(g, "|VOGlobal|G|0", "span.endColumn"), gFacts));
            // not the last entity
            Assert.Null(al.Match(End(f, "|VODefine|A|0", "span.stop"), facts));
            Assert.Null(al.Match(End(f, "|VOGlobal|G|0", "span.stop"), facts));
        }

        [Fact]
        public void NewFacts_AreAllowlistable()
        {
            // the three end quirks are allowlistable predicates
            foreach (var name in new[] { "oldStopAtEof", "oldStopPastParentEnd", "oldStopInExcludedCode" })
            {
                var al = Load("[ " + WhenPrefix + "[\"" + name + "\"] } ]");
                Assert.True(al.UsesFacts, name);
                Assert.True(al.HasWhen(0), name);
            }

            // the committed entries 97-105: Q3/Q12 (the last entity ends at the end of the file), Q4 (past the END line of its type),
            // Q20 (in code an #ifdef excludes), each for span.stop, span.endLine and span.endColumn
            var committed = Allowlist.Load(CommittedAllowlistPath);
            IdeEntity Entity(string kind, string name, string? parent, int startLine, int endLine, int start, int stop)
                => new IdeEntity { Kind = kind, Name = name, ParentPath = parent, Span = new IdeSpan { StartLine = startLine, EndLine = endLine, Start = start, Stop = stop } };
            IdeDiff End(string key, string field) => new IdeDiff
            {
                File = "src/Runtime/a.prg", Area = IdeArea.Entities, Category = DiffCategory.Mismatch, Rule = DiffRule.Value, Key = key, Field = field,
                Old = "1001", New = "1",
            };
            var fields = new[] { "span.stop", "span.endLine", "span.endColumn" };

            // CLASS C / METHOD M / RETURN / END CLASS: M is the last entity and ends at the "S" of END CLASS
            const string eofSource = "CLASS C\r\nMETHOD M()\r\n    RETURN\r\nEND CLASS\r\n";
            var eof = new IdeFile { Path = "src/Runtime/a.prg" };
            eof.Entities.Add(Entity("Class", "C", null, 0, 3, 0, 41));
            eof.Entities.Add(Entity("Method", "M", "C", 1, 3, 9, 41));
            var eofFacts = new Lazy<OldFacts>(() => OldFacts.Build(eof, eofSource));
            Assert.Equal(new int?[] { 97, 98, 99 }, fields.Select(f => committed.Match(End("C|Method|M|0", f), eofFacts)).ToArray());

            // R890: METHOD Bar / LOCAL PROCEDURE p / END PROCEDURE / RETURN / END CLASS / PROCEDURE x: Bar ends past END CLASS
            const string q4Source = "CLASS C\r\nMETHOD M()\r\n  LOCAL PROCEDURE P()\r\n  END PROCEDURE\r\n  RETURN\r\nEND CLASS\r\nPROCEDURE X()\r\n";
            int endClass = q4Source.IndexOf("END CLASS", StringComparison.Ordinal);
            var q4 = new IdeFile { Path = "src/Runtime/a.prg" };
            var c = Entity("Class", "C", null, 0, 5, 0, endClass + 8);
            c.BlockTokens.Add(new IdeToken { Type = "CLASS", Start = 0, Line = 0 });
            c.BlockTokens.Add(new IdeToken { Type = "END", Start = endClass, Line = 5 });
            q4.Entities.Add(c);
            q4.Entities.Add(Entity("Method", "M", "C", 1, 5, 9, endClass + 8));
            q4.Entities.Add(Entity("LocalProc", "P", "C", 2, 3, 23, 55));
            q4.Entities.Add(Entity("Procedure", "X", null, 6, 6, endClass + 11, q4Source.Length - 3));
            var q4Facts = new Lazy<OldFacts>(() => OldFacts.Build(q4, q4Source));
            Assert.Equal(new int?[] { 100, 101, 102 }, fields.Select(f => committed.Match(End("C|Method|M|0", f), q4Facts)).ToArray());

            // METHOD M / RETURN / #ifdef NOTDEFINED / METHOD N / RETURN / #endif / METHOD P: M ends in the excluded METHOD N
            const string q20Source = "CLASS C\r\nMETHOD M()\r\n    RETURN\r\n#ifdef NOTDEFINED\r\nMETHOD N()\r\n    RETURN\r\n#endif\r\n"
                + "METHOD P()\r\n    RETURN\r\nEND CLASS\r\n";
            var q20 = new IdeFile { Path = "src/Runtime/a.prg" };
            q20.Entities.Add(Entity("Class", "C", null, 0, 9, 0, 200));
            q20.Entities.Add(Entity("Method", "M", "C", 1, 5, 9, 90));
            q20.Entities.Add(Entity("Method", "P", "C", 7, 8, 96, 105));
            var q20Facts = new Lazy<OldFacts>(() => OldFacts.Build(q20, q20Source));
            Assert.Equal(new int?[] { 103, 104, 105 }, fields.Select(f => committed.Match(End("C|Method|M|0", f), q20Facts)).ToArray());
            // P ends in its own active code
            Assert.Null(committed.Match(End("C|Method|P|0", "span.stop"), q20Facts));
        }

        [Fact]
        public void Allowlist_Empty_MatchesNothing()
        {
            Assert.Null(Allowlist.Empty.Match(MethodDiff()));
            Assert.Empty(Allowlist.Empty.UnusedEntries());
        }
    }
}
