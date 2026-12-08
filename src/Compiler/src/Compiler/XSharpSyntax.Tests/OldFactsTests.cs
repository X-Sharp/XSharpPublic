//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using XSharp.Syntax.Diff;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class OldFactsTests
    {
        // ---- helpers -------------------------------------------------------------------------------------------

        /// <summary>An old entity; lines are 0-based as in the dump.</summary>
        private static IdeEntity E(string kind, string name, string? parent = null, int startLine = 0, int endLine = 0,
            int start = 0, int stop = 0, string? sourceCode = null, string? xmlComments = null)
        {
            return new IdeEntity
            {
                Kind = kind,
                Name = name,
                ParentPath = parent,
                SourceCode = sourceCode,
                XmlComments = xmlComments,
                Span = new IdeSpan { StartLine = startLine, EndLine = endLine, Start = start, Stop = stop },
            };
        }

        private static IdeFile F(params IdeEntity[] entities)
        {
            var f = new IdeFile { Path = "a.prg" };
            f.Entities.AddRange(entities);
            return f;
        }

        private static IdeDiff Ent(string key, DiffRule rule = DiffRule.Value, string field = "span.stop", int line = 1)
        {
            return new IdeDiff { File = "a.prg", Area = IdeArea.Entities, Key = key, Rule = rule, Field = rule == DiffRule.Value ? field : null, Line = line };
        }

        private static IdeDiff Loc(string key, DiffRule rule = DiffRule.MissingInNew, string? field = null, string? oldValue = null, string? newValue = null, int line = 1)
        {
            return new IdeDiff { File = "a.prg", Area = IdeArea.Locals, Key = key, Rule = rule, Field = field, Old = oldValue, New = newValue, Line = line };
        }

        private static IdeDiff Blk(int start, DiffRule rule = DiffRule.MissingInNew, int line = 1)
        {
            return new IdeDiff { File = "a.prg", Area = IdeArea.Blocks, Key = "block|" + start, Rule = rule, Line = line };
        }

        private static bool Has(IdeFile f, string source, Fact fact, IdeDiff d)
        {
            var facts = OldFacts.Build(f, source);
            facts.UseFileDiffs(new List<IdeDiff>());
            return facts.Has(fact, d);
        }

        // ---- names and flags -----------------------------------------------------------------------------------

        [Fact]
        public void TryParse_AllSpecNames()
        {
            var names = new (string, Fact)[]
            {
                ("oldIsLastEntity", Fact.OldIsLastEntity),
                ("oldNextIsPseudo", Fact.OldNextIsPseudo),
                ("oldNextHasOtherParent", Fact.OldNextHasOtherParent),
                ("oldStopBeforeStart", Fact.OldStopBeforeStart),
                ("oldLocalUnnamed", Fact.OldLocalUnnamed),
                ("oldSetCallBlock", Fact.OldSetCallBlock),
                ("oldSetCallValueLocal", Fact.OldSetCallValueLocal),
                ("lineShiftIsPrefixNewlines", Fact.LineShiftIsPrefixNewlines),
                ("oldHasXmlDoc", Fact.OldHasXmlDoc),
                ("oldEndsBeforeNextType", Fact.OldEndsBeforeNextType),
                ("oldNamespaceWithoutEnd", Fact.OldNamespaceWithoutEnd),
                ("lineEndBeforeNextXmlDoc", Fact.LineEndBeforeNextXmlDoc),
                ("oldCustomAttributesWithTrivia", Fact.OldCustomAttributesWithTrivia),
                ("oldStopAtEof", Fact.OldStopAtEof),
                ("oldStopPastParentEnd", Fact.OldStopPastParentEnd),
                ("oldStopInExcludedCode", Fact.OldStopInExcludedCode),
                ("parentKeyDiffers", Fact.ParentKeyDiffers),
                ("oldStartsWithAttribute", Fact.OldStartsWithAttribute),
                ("insideIfRegion", Fact.InsideIfRegion),
                ("containsIfRegion", Fact.ContainsIfRegion),
                ("enumMember", Fact.EnumMember),
                ("oldHasCustomAttributes", Fact.OldHasCustomAttributes),
                ("oldNamespacePopped", Fact.OldNamespacePopped),
                ("onlyTriviaBeforeNextXmlDoc", Fact.OnlyTriviaBeforeNextXmlDoc),
                ("oldLastTypeToEof", Fact.OldLastTypeToEof),
            };
            Assert.Equal(Enum.GetValues(typeof(Fact)).Length, names.Length);
            foreach (var (name, fact) in names)
            {
                Assert.True(OldFacts.TryParse(name, out var parsed), name);
                Assert.Equal(fact, parsed);
            }
            Assert.False(OldFacts.TryParse("OldIsLastEntity", out _));
            Assert.False(OldFacts.TryParse("unknown", out _));
            Assert.False(OldFacts.TryParse("0", out _));
            Assert.False(OldFacts.TryParse(null, out _));
        }

        [Fact]
        public void IsAllowlistable_MatchesSpecTable()
        {
            var allowlistable = new[]
            {
                Fact.OldIsLastEntity, Fact.OldNextIsPseudo, Fact.OldNextHasOtherParent, Fact.OldStopBeforeStart, Fact.OldLocalUnnamed,
                Fact.OldSetCallBlock, Fact.OldSetCallValueLocal, Fact.LineShiftIsPrefixNewlines, Fact.OldHasXmlDoc,
                Fact.OldEndsBeforeNextType, Fact.OldNamespaceWithoutEnd, Fact.LineEndBeforeNextXmlDoc, Fact.OldCustomAttributesWithTrivia,
                Fact.OldStopAtEof, Fact.OldStopPastParentEnd, Fact.OldStopInExcludedCode,
            };
            var notAllowlistable = new[]
            {
                Fact.ParentKeyDiffers, Fact.OldStartsWithAttribute, Fact.InsideIfRegion, Fact.ContainsIfRegion, Fact.EnumMember,
                Fact.OldHasCustomAttributes, Fact.OldNamespacePopped, Fact.OnlyTriviaBeforeNextXmlDoc, Fact.OldLastTypeToEof,
            };
            Assert.Equal(Enum.GetValues(typeof(Fact)).Length, allowlistable.Length + notAllowlistable.Length);
            foreach (var f in allowlistable)
            {
                Assert.True(OldFacts.IsAllowlistable(f), f.ToString());
            }
            foreach (var f in notAllowlistable)
            {
                Assert.False(OldFacts.IsAllowlistable(f), f.ToString());
            }
        }

        [Fact]
        public void Has_ParentKeyDiffers_BeforeUseFileDiffs_Throws()
        {
            var facts = OldFacts.Build(F(E("Class", "C"), E("Method", "M", "C", 1, 2)), "");
            Assert.Throws<InvalidOperationException>(() => facts.Has(Fact.ParentKeyDiffers, Ent("C|Method|M|0")));
        }

        [Fact]
        public void Has_NoAnchor_IsFalse()
        {
            // a file where every entity-based fact would be true for its only entity
            var f = F(E("EnumMember", "M", "C", 0, 2, start: 10, stop: 5, sourceCode: "[A];\nM", xmlComments: "<doc/>"));
            var source = "M\n#if X\n#endif\n";
            var facts = OldFacts.Build(f, source);
            facts.UseFileDiffs(new List<IdeDiff> { Ent("|Class|C|0", DiffRule.MissingInNew) });
            var noAnchor = new[]
            {
                Ent("C|EnumMember|Other|0", DiffRule.ExtraInNew),
                Loc("C|EnumMember|Other|0|local|x|0", DiffRule.ExtraInNew, line: 1),
                Blk(999, DiffRule.ExtraInNew),
                new IdeDiff { File = "a.prg", Area = IdeArea.Entities, Key = null, Line = 1 },
            };
            foreach (var d in noAnchor)
            {
                foreach (Fact fact in Enum.GetValues(typeof(Fact)))
                {
                    if (fact == Fact.InsideIfRegion)
                    {
                        continue; // uses the diff's line, which is the new element's line when there is no old one
                    }
                    Assert.False(facts.Has(fact, d), fact + " on " + d.Key);
                }
            }
        }

        // ---- OldIsLastEntity -----------------------------------------------------------------------------------

        private static IdeFile LastEntityFile()
        {
            return F(E("Function", "F1", startLine: 0), E("Function", "F2", startLine: 3), E("Define", "X", startLine: 6, sourceCode: "#define X 1"));
        }

        [Fact]
        public void Fact_OldIsLastEntity_True()
        {
            Assert.True(Has(LastEntityFile(), "", Fact.OldIsLastEntity, Ent("|Function|F2|0")));
            // locals: the owner entity is the anchor
            Assert.True(Has(LastEntityFile(), "", Fact.OldIsLastEntity, Loc("|Function|F2|0|local|x|0", DiffRule.ExtraInNew)));
        }

        [Fact]
        public void Fact_OldIsLastEntity_False()
        {
            Assert.False(Has(LastEntityFile(), "", Fact.OldIsLastEntity, Ent("|Function|F1|0")));
            Assert.False(Has(LastEntityFile(), "", Fact.OldIsLastEntity, Ent("|Define|X|0")));
        }

        // ---- OldNextIsPseudo -----------------------------------------------------------------------------------

        [Fact]
        public void Fact_OldNextIsPseudo_True()
        {
            foreach (var pseudo in new[] { "Include", "Define", "Undefine", "Command", "XCommand", "YCommand", "Translate", "XTranslate", "YTranslate" })
            {
                var f = F(E("Function", "F1"), E(pseudo, "P", startLine: 2), E("Function", "F2", startLine: 3));
                Assert.True(Has(f, "", Fact.OldNextIsPseudo, Ent("|Function|F1|0")), pseudo);
                // Q14(a) for locals: Locals ExtraInNew of the member that a pseudo-entity follows
                Assert.True(Has(f, "", Fact.OldNextIsPseudo, Loc("|Function|F1|0|local|x|0", DiffRule.ExtraInNew)), pseudo);
            }
        }

        [Fact]
        public void Fact_OldNextIsPseudo_False()
        {
            var f = F(E("Function", "F1"), E("Function", "F2", startLine: 3), E("Using", "System", startLine: 5), E("Attribute", "[A]", startLine: 6),
                E("Function", "F3", startLine: 7));
            Assert.False(Has(f, "", Fact.OldNextIsPseudo, Ent("|Function|F1|0")));
            Assert.False(Has(f, "", Fact.OldNextIsPseudo, Ent("|Function|F2|0")));   // Using is not a pseudo-entity
            Assert.False(Has(f, "", Fact.OldNextIsPseudo, Ent("|Function|F3|0")));   // no successor
        }

        // ---- OldNextHasOtherParent -----------------------------------------------------------------------------

        private static IdeFile ClassFile()
        {
            return F(E("Class", "C", startLine: 0), E("Method", "M1", "C", 1), E("Method", "M2", "C", 3), E("Function", "F", startLine: 6));
        }

        [Fact]
        public void Fact_OldNextHasOtherParent_True()
        {
            Assert.True(Has(ClassFile(), "", Fact.OldNextHasOtherParent, Ent("C|Method|M2|0")));
        }

        [Fact]
        public void Fact_OldNextHasOtherParent_False()
        {
            Assert.False(Has(ClassFile(), "", Fact.OldNextHasOtherParent, Ent("C|Method|M1|0")));  // same parent
            Assert.False(Has(ClassFile(), "", Fact.OldNextHasOtherParent, Ent("|Class|C|0")));     // no parent
            Assert.False(Has(ClassFile(), "", Fact.OldNextHasOtherParent, Ent("|Function|F|0")));  // no parent, no successor
            var lastMember = F(E("Class", "C"), E("Method", "M", "C", 1));
            Assert.False(Has(lastMember, "", Fact.OldNextHasOtherParent, Ent("C|Method|M|0")));    // no successor
        }

        // ---- OldStopBeforeStart --------------------------------------------------------------------------------

        [Fact]
        public void Fact_OldStopBeforeStart_True()
        {
            var f = F(E("Class", "C"), E("Field", "a", "C", 1, 1, start: 50, stop: 40), E("Field", "b", "C", 1, 1, start: 52, stop: 60));
            Assert.True(Has(f, "", Fact.OldStopBeforeStart, Ent("C|Field|a|0")));
        }

        [Fact]
        public void Fact_OldStopBeforeStart_False()
        {
            var f = F(E("Class", "C"), E("Field", "a", "C", 1, 1, start: 50, stop: 40), E("Field", "b", "C", 1, 1, start: 52, stop: 60),
                E("Field", "c", "C", 2, 2, start: 70, stop: 70));
            Assert.False(Has(f, "", Fact.OldStopBeforeStart, Ent("C|Field|b|0")));
            Assert.False(Has(f, "", Fact.OldStopBeforeStart, Ent("C|Field|c|0")));
        }

        // ---- OldLocalUnnamed -----------------------------------------------------------------------------------

        private static IdeFile LocalsFile()
        {
            var f = F(E("Function", "F", startLine: 0, endLine: 3));
            f.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { new IdeLocal { Name = "" }, new IdeLocal { Name = "x" } };
            return f;
        }

        [Fact]
        public void Fact_OldLocalUnnamed_True()
        {
            Assert.True(Has(LocalsFile(), "", Fact.OldLocalUnnamed, Loc("|Function|F|0|local||0")));
        }

        [Fact]
        public void Fact_OldLocalUnnamed_False()
        {
            Assert.False(Has(LocalsFile(), "", Fact.OldLocalUnnamed, Loc("|Function|F|0|local|x|0")));
            Assert.False(Has(LocalsFile(), "", Fact.OldLocalUnnamed, Loc("|Function|F|0|local|y|0", DiffRule.ExtraInNew)));   // no old local
            Assert.False(Has(LocalsFile(), "", Fact.OldLocalUnnamed, Ent("|Function|F|0")));         // not a Locals diff
        }

        // ---- OldSetCallBlock / OldSetCallValueLocal ------------------------------------------------------------

        // 0-based line 1 starts at offset 21; "Set" at 25 ("    Set (Set.Path, x)"), "SET" at 51 ("    SET _x := Value")
        private const string SetSource =
            "FUNCTION F() AS VOID\n" +
            "    Set (Set.Path, x)\n" +
            "    RETURN\n" +
            "    SET _x := Value\n" +
            "    SET\n" +
            "    (x)\n";

        private static IdeFile SetFile(int ownerStart, int ownerStop)
        {
            var f = F(E("Function", "F", startLine: 0, endLine: 5, start: ownerStart, stop: ownerStop));
            int callStart = SetSource.IndexOf("Set (", StringComparison.Ordinal);
            int accessorStart = SetSource.IndexOf("SET _x", StringComparison.Ordinal);
            int lineEndStart = SetSource.IndexOf("SET\n", StringComparison.Ordinal);
            f.Blocks.Add(new IdeBlock { Keyword = "Set", Token = new IdeToken { Type = "SET", Start = callStart, Line = 1 } });
            f.Blocks.Add(new IdeBlock { Keyword = "Set", Token = new IdeToken { Type = "SET", Start = accessorStart, Line = 3 } });
            f.Blocks.Add(new IdeBlock { Keyword = "Set", Token = new IdeToken { Type = "SET", Start = lineEndStart, Line = 4 } });
            f.Blocks.Add(new IdeBlock { Keyword = "If", Token = new IdeToken { Type = "IF", Start = 0, Line = 0 } });
            f.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { new IdeLocal { Name = "Value" }, new IdeLocal { Name = "x" } };
            return f;
        }

        [Fact]
        public void Fact_OldSetCallBlock_True()
        {
            Assert.True(Has(SetFile(0, SetSource.Length - 1), SetSource, Fact.OldSetCallBlock, Blk(SetSource.IndexOf("Set (", StringComparison.Ordinal))));
        }

        [Fact]
        public void Fact_OldSetCallBlock_False()
        {
            var f = SetFile(0, SetSource.Length - 1);
            Assert.False(Has(f, SetSource, Fact.OldSetCallBlock, Blk(SetSource.IndexOf("SET _x", StringComparison.Ordinal))));  // accessor
            Assert.False(Has(f, SetSource, Fact.OldSetCallBlock, Blk(SetSource.IndexOf("SET\n", StringComparison.Ordinal))));   // "(" on the next line
            Assert.False(Has(f, SetSource, Fact.OldSetCallBlock, Blk(0)));                                                      // keyword If
        }

        [Fact]
        public void Fact_OldSetCallValueLocal_True()
        {
            Assert.True(Has(SetFile(0, SetSource.Length - 1), SetSource, Fact.OldSetCallValueLocal, Loc("|Function|F|0|local|Value|0")));
        }

        [Fact]
        public void Fact_OldSetCallValueLocal_False()
        {
            var whole = SetFile(0, SetSource.Length - 1);
            Assert.False(Has(whole, SetSource, Fact.OldSetCallValueLocal, Loc("|Function|F|0|local|x|0")));       // not Value
            // the owner's span is its header only: no Set( call block lies within it (Q14(a))
            var headerOnly = SetFile(0, 19);
            Assert.False(Has(headerOnly, SetSource, Fact.OldSetCallValueLocal, Loc("|Function|F|0|local|Value|0")));
        }

        // ---- LineShiftIsPrefixNewlines / PrefixLineShift --------------------------------------------------------

        private static IdeFile PrefixFile()
        {
            return F(
                E("Command", "CMD", startLine: 0, sourceCode: "#command CMD <x> => ;\r\n   QOut(<x>)"),     // 1 newline
                E("Attribute", "[A]", startLine: 2, sourceCode: "[A]"),                                     // 0 newlines
                E("Class", "C", startLine: 3, sourceCode: "[DebuggerDisplay(\"x\")];\r\nCLASS C"),         // 1 newline
                E("Method", "M", "C", 5, 8),
                E("Define", "LATE", startLine: 9, sourceCode: "#define LATE ;\n 1\n"),                    // after M: not counted for M
                E("Method", "N", "C", 11, 12),
                E("Structure", "S", startLine: 14, sourceCode: "STRUCTURE S ;\n  IMPLEMENTS I"),
                E("Method", "SM", "S", 15, 16),
                E("Function", "G", startLine: 18));
        }

        [Fact]
        public void PrefixLineShift_MirrorsSourceWalker()
        {
            var facts = OldFacts.Build(PrefixFile(), "");
            Assert.Equal(2, facts.PrefixLineShift("C|Method|M|0"));     // CMD (1) + class header (1)
            Assert.Equal(4, facts.PrefixLineShift("C|Method|N|0"));     // + LATE (2)
            Assert.Equal(3, facts.PrefixLineShift("S|Method|SM|0"));    // PP only: the owner is not a Kind.Class
            Assert.Equal(3, facts.PrefixLineShift("|Function|G|0"));    // global owner: PP only
            Assert.Equal(0, facts.PrefixLineShift("|Function|Nope|0"));
            Assert.Equal(0, facts.PrefixLineShift(null));
        }

        [Fact]
        public void Fact_LineShiftIsPrefixNewlines_True()
        {
            var f = PrefixFile();
            Assert.True(Has(f, "", Fact.LineShiftIsPrefixNewlines, Loc("C|Method|M|0|local|x|0", DiffRule.Value, "span.startLine", "9", "7")));
            Assert.True(Has(f, "", Fact.LineShiftIsPrefixNewlines, Loc("C|Method|M|0|local|x|0", DiffRule.Value, "span.endLine", "10", "8")));
        }

        [Fact]
        public void Fact_LineShiftIsPrefixNewlines_False()
        {
            var f = PrefixFile();
            Assert.False(Has(f, "", Fact.LineShiftIsPrefixNewlines, Loc("C|Method|M|0|local|x|0", DiffRule.Value, "span.startLine", "8", "7")));   // 1 != 2
            Assert.False(Has(f, "", Fact.LineShiftIsPrefixNewlines, Loc("C|Method|M|0|local|x|0", DiffRule.Value, "span.start", "9", "7")));       // not a line field
            Assert.False(Has(f, "", Fact.LineShiftIsPrefixNewlines, Ent("C|Method|M|0", DiffRule.Value, "span.startLine")));                        // not Locals
            // a zero shift never counts
            var plain = F(E("Function", "F"));
            Assert.False(Has(plain, "", Fact.LineShiftIsPrefixNewlines, Loc("|Function|F|0|local|x|0", DiffRule.Value, "span.startLine", "3", "3")));
        }

        // ---- OldHasXmlDoc --------------------------------------------------------------------------------------

        [Fact]
        public void Fact_OldHasXmlDoc_True()
        {
            var f = F(E("Function", "F", xmlComments: "<doc> <summary>x</summary> </doc>"));
            Assert.True(Has(f, "", Fact.OldHasXmlDoc, Ent("|Function|F|0")));
        }

        [Fact]
        public void Fact_OldHasXmlDoc_False()
        {
            var f = F(E("Function", "F"), E("Function", "G", startLine: 2, xmlComments: ""));
            Assert.False(Has(f, "", Fact.OldHasXmlDoc, Ent("|Function|F|0")));
            Assert.False(Has(f, "", Fact.OldHasXmlDoc, Ent("|Function|G|0")));
        }

        // ---- ParentKeyDiffers ----------------------------------------------------------------------------------

        private static IdeFile ParentFile()
        {
            var f = F(E("Class", "C"), E("Method", "M", "C", 1, 3), E("Class", "D", startLine: 5), E("Method", "M", "D", 6, 7));
            f.LocalsByEntity["C|Method|M|0"] = new List<IdeLocal> { new IdeLocal { Name = "x" } };
            return f;
        }

        [Fact]
        public void Fact_ParentKeyDiffers_True()
        {
            var facts = OldFacts.Build(ParentFile(), "");
            facts.UseFileDiffs(new List<IdeDiff> { Ent("|Class|C|0", DiffRule.MissingInNew), Ent("C|Method|M|0", DiffRule.ExtraInNew) });
            Assert.True(facts.Has(Fact.ParentKeyDiffers, Ent("C|Method|M|0", DiffRule.MissingInNew)));
            // locals: the owner key
            Assert.True(facts.Has(Fact.ParentKeyDiffers, Loc("C|Method|M|0|local|x|0", DiffRule.MissingInNew)));
        }

        [Fact]
        public void Fact_ParentKeyDiffers_False()
        {
            var facts = OldFacts.Build(ParentFile(), "");
            facts.UseFileDiffs(new List<IdeDiff>
            {
                Ent("|Class|C|0", DiffRule.Value),                // a Value diff of the parent is not Missing/Extra
                Loc("|Class|D|0|local|x|0", DiffRule.MissingInNew), // not an Entities diff
            });
            Assert.False(facts.Has(Fact.ParentKeyDiffers, Ent("C|Method|M|0", DiffRule.MissingInNew)));
            Assert.False(facts.Has(Fact.ParentKeyDiffers, Ent("D|Method|M|0", DiffRule.MissingInNew)));
            Assert.False(facts.Has(Fact.ParentKeyDiffers, Ent("|Class|C|0")));   // no parent
            Assert.False(facts.Has(Fact.ParentKeyDiffers, Loc("C|Method|M|0|local|x|0", DiffRule.MissingInNew)));
        }

        // ---- OldStartsWithAttribute ----------------------------------------------------------------------------

        [Fact]
        public void Fact_OldStartsWithAttribute_True()
        {
            var f = F(E("Class", "C"), E("Method", "M", "C", 1, 3, sourceCode: "  [Obsolete];\r\nMETHOD M() AS VOID"));
            Assert.True(Has(f, "", Fact.OldStartsWithAttribute, Ent("C|Method|M|0", DiffRule.Value, "sourceCode")));
        }

        [Fact]
        public void Fact_OldStartsWithAttribute_False()
        {
            var f = F(E("Class", "C"), E("Method", "M", "C", 1, 3, sourceCode: "METHOD M([A] x AS INT) AS VOID"), E("Method", "N", "C", 4, 5));
            Assert.False(Has(f, "", Fact.OldStartsWithAttribute, Ent("C|Method|M|0", DiffRule.Value, "sourceCode")));
            Assert.False(Has(f, "", Fact.OldStartsWithAttribute, Ent("C|Method|N|0", DiffRule.Value, "sourceCode")));  // no SourceCode
        }

        // ---- InsideIfRegion / ContainsIfRegion -----------------------------------------------------------------

        // 1-based lines: 2 #ifdef, 4 #IF (nested), 6 #endif, 8 #endif, 10 #ifndef (never closed)
        private const string IfSource =
            "FUNCTION F() AS VOID\n" +      // 1
            "  #ifdef DEBUG\n" +            // 2
            "    LOCAL a\n" +               // 3
            "#IF X\r\n" +                   // 4
            "    LOCAL b\n" +               // 5
            "#endif\n" +                    // 6
            "    LOCAL c\n" +               // 7
            "  #ENDIF // done\n" +          // 8
            "    RETURN\n" +                // 9
            "#ifndef Y\n" +                 // 10
            "FUNCTION G() AS VOID\n";       // 11

        [Fact]
        public void Fact_InsideIfRegion_True()
        {
            var f = F(E("Function", "F", startLine: 0, endLine: 8), E("Function", "G", startLine: 10, endLine: 10));
            foreach (var line in new[] { 3, 5, 7 })
            {
                Assert.True(Has(f, IfSource, Fact.InsideIfRegion, Loc("|Function|F|0|local|a|0", DiffRule.ExtraInNew, line: line)), line.ToString());
            }
            // the new element's line counts too, also without an old element; an unclosed region runs to the end of the file
            Assert.True(Has(f, IfSource, Fact.InsideIfRegion, Ent("|Function|H|0", DiffRule.ExtraInNew, line: 11)));
        }

        [Fact]
        public void Fact_InsideIfRegion_False()
        {
            var f = F(E("Function", "F", startLine: 0, endLine: 8));
            foreach (var line in new[] { 1, 2, 8, 9, 10, 0 })
            {
                Assert.False(Has(f, IfSource, Fact.InsideIfRegion, Loc("|Function|F|0|local|a|0", DiffRule.ExtraInNew, line: line)), line.ToString());
            }
        }

        [Fact]
        public void Fact_ContainsIfRegion_True()
        {
            var f = F(E("Function", "F", startLine: 0, endLine: 8), E("Function", "G", startLine: 9, endLine: 10));
            Assert.True(Has(f, IfSource, Fact.ContainsIfRegion, Ent("|Function|F|0")));
            Assert.True(Has(f, IfSource, Fact.ContainsIfRegion, Ent("|Function|G|0")));   // the open line is the first line of the range
        }

        [Fact]
        public void Fact_ContainsIfRegion_False()
        {
            var f = F(E("Function", "F", startLine: 0, endLine: 0), E("Function", "G", startLine: 10, endLine: 10));
            Assert.False(Has(f, IfSource, Fact.ContainsIfRegion, Ent("|Function|F|0")));
            Assert.False(Has(f, IfSource, Fact.ContainsIfRegion, Ent("|Function|G|0")));
        }

        // ---- EnumMember ----------------------------------------------------------------------------------------

        [Fact]
        public void Fact_EnumMember_True()
        {
            var f = F(E("Enum", "E"), E("EnumMember", "A", "E", 1, 1));
            Assert.True(Has(f, "", Fact.EnumMember, Ent("E|EnumMember|A|0", DiffRule.MissingInNew)));
        }

        [Fact]
        public void Fact_EnumMember_False()
        {
            var f = F(E("Enum", "E"), E("Field", "A", "E", 1, 1));
            Assert.False(Has(f, "", Fact.EnumMember, Ent("E|Field|A|0", DiffRule.MissingInNew)));
            Assert.False(Has(f, "", Fact.EnumMember, Ent("|Enum|E|0")));
        }

        // ---- predicates ----------------------------------------------------------------------

        /// <summary>An old entity with a full span (0-based lines).</summary>
        private static IdeEntity S(string kind, string name, string? parent, int startLine, int endLine, int endColumn, int start, int stop,
            string? xmlComments = null, string? customAttributes = null, params string[] blockTokens)
        {
            var e = new IdeEntity
            {
                Kind = kind,
                Name = name,
                ParentPath = parent,
                XmlComments = xmlComments,
                CustomAttributes = customAttributes,
                Span = new IdeSpan { StartLine = startLine, EndLine = endLine, EndColumn = endColumn, Start = start, Stop = stop },
            };
            foreach (var t in blockTokens)
            {
                e.BlockTokens.Add(new IdeToken { Type = t });
            }
            return e;
        }

        private static IdeDiff Val(string key, string field, string oldValue, string newValue, IdeArea area = IdeArea.Entities)
        {
            return new IdeDiff { File = "a.prg", Area = area, Key = key, Rule = DiffRule.Value, Field = field, Old = oldValue, New = newValue, Line = 1 };
        }

        // "DELEGATE D() AS VOID" (0..19, LF 20), "" (LF 21), "CLASS C" from 22
        private const string Q5Source = "DELEGATE D() AS VOID\n\nCLASS C\nEND CLASS\n";

        [Fact]
        public void Fact_OldEndsBeforeNextType_True()
        {
            // XsParser.prg:372-380: the one-line delegate ends at column 0 of the line before the next type
            var f = F(S("Delegate", "D", null, 0, 1, 0, 0, 21), S("Class", "C", null, 2, 3, 9, 22, 39));
            Assert.True(Has(f, Q5Source, Fact.OldEndsBeforeNextType, Ent("|Delegate|D|0", field: "span.stop")));
            // a namespace takes part in the types loop too
            var ns = F(S("Namespace", "N", null, 0, 1, 0, 0, 21), S("Function", "F", null, 1, 1, 5, 21, 21), S("Class", "C", null, 2, 3, 9, 22, 39));
            Assert.True(Has(ns, Q5Source, Fact.OldEndsBeforeNextType, Ent("|Namespace|N|0", field: "span.endLine")));
        }

        [Fact]
        public void Fact_OldEndsBeforeNextType_False()
        {
            Assert.False(Has(F(S("Delegate", "D", null, 0, 1, 3, 0, 21), S("Class", "C", null, 2, 3, 9, 22, 39)),
                Q5Source, Fact.OldEndsBeforeNextType, Ent("|Delegate|D|0")));                                  // endColumn not 0
            Assert.False(Has(F(S("Delegate", "D", null, 0, 1, 0, 0, 20), S("Class", "C", null, 2, 3, 9, 22, 39)),
                Q5Source, Fact.OldEndsBeforeNextType, Ent("|Delegate|D|0")));                                  // stop not next start - 1
            Assert.False(Has(F(S("Function", "D", null, 0, 1, 0, 0, 21), S("Class", "C", null, 2, 3, 9, 22, 39)),
                Q5Source, Fact.OldEndsBeforeNextType, Ent("|Function|D|0")));                                  // not a type
            Assert.False(Has(F(S("Delegate", "D", null, 0, 1, 0, 0, 21)), Q5Source, Fact.OldEndsBeforeNextType, Ent("|Delegate|D|0"))); // no next type
            // only the first later type counts
            Assert.False(Has(F(S("Delegate", "D", null, 0, 1, 0, 0, 21), S("Enum", "X", null, 5, 6, 0, 50, 60), S("Class", "C", null, 2, 3, 9, 22, 39)),
                Q5Source, Fact.OldEndsBeforeNextType, Ent("|Delegate|D|0")));
        }

        [Fact]
        public void Fact_OldNamespaceWithoutEnd()
        {
            var f = F(S("Namespace", "A", null, 0, 1, 0, 0, 10, null, null, "BEGIN", "NAMESPACE"),
                S("Namespace", "B", null, 2, 3, 0, 11, 20, null, null, "BEGIN", "NAMESPACE", "END", "NAMESPACE"),
                S("Namespace", "C", null, 4, 4, 0, 21, 30, null, null, "NAMESPACE"),
                S("Class", "K", null, 5, 6, 0, 31, 40, null, null, "CLASS"));
            Assert.True(Has(f, "", Fact.OldNamespaceWithoutEnd, Ent("|Namespace|A|0", field: "blockTokens[2]")));
            Assert.False(Has(f, "", Fact.OldNamespaceWithoutEnd, Ent("|Namespace|B|0", field: "blockTokens[2]")));   // has END
            Assert.False(Has(f, "", Fact.OldNamespaceWithoutEnd, Ent("|Namespace|C|0", field: "span.stop")));        // file-wide NAMESPACE
            Assert.False(Has(f, "", Fact.OldNamespaceWithoutEnd, Ent("|Class|K|0", field: "span.stop")));
        }

        // 0 "BEGIN NAMESPACE A", 1 "FUNCTION F", 2 "END NAMESPACE", 3 "CLASS K", 4 "END CLASS"
        private const string Q26Source = "BEGIN NAMESPACE A\r\nFUNCTION F\r\n  end   namespace\r\nCLASS K\r\nEND CLASS\r\n";

        [Fact]
        public void Fact_OldNamespacePopped_True()
        {
            var f = F(S("Namespace", "A", null, 0, 0, 17, 0, 16, null, null, "BEGIN", "NAMESPACE"),
                S("Function", "F", null, 1, 2, 18, 19, 47),
                S("Class", "K", null, 3, 4, 9, 50, 70, null, null, "CLASS", "END", "CLASS"));
            Assert.True(Has(f, Q26Source, Fact.OldNamespacePopped, Val("|Namespace|A|0", "blockTokens[2]", null!, "END@40")));
            Assert.True(Has(f, Q26Source, Fact.OldNamespacePopped, Val("|Class|K|0", "namespace", null!, "A")));
            Assert.True(Has(f, Q26Source, Fact.OldNamespacePopped, Val("|Function|F|0", "span.endLine", "2", "1")));   // ends on END NAMESPACE
        }

        [Fact]
        public void Fact_OldNamespacePopped_False()
        {
            var popped = F(S("Namespace", "A", null, 0, 0, 17, 0, 16, null, null, "BEGIN", "NAMESPACE"),
                S("Function", "F", null, 1, 2, 18, 19, 47),
                S("Class", "K", null, 3, 4, 9, 50, 70, null, null, "CLASS", "END", "CLASS"));
            Assert.False(Has(popped, Q26Source, Fact.OldNamespacePopped, Val("|Function|F|0", "sourceCode", "x", "y")));   // not a span end
            Assert.False(Has(popped, Q26Source, Fact.OldNamespacePopped, Val("|Class|K|0", "span.stop", "70", "71")));     // ends on END CLASS
            Assert.False(Has(popped, Q26Source, Fact.OldNamespacePopped, Val("|Function|F|0|local|x|0", "typeName", "a", "b", IdeArea.Locals)));
            // only Value diffs, and on a Namespace only its span and block tokens
            Assert.False(Has(popped, Q26Source, Fact.OldNamespacePopped, Ent("|Namespace|A|0", DiffRule.MissingInNew)));
            Assert.False(Has(popped, Q26Source, Fact.OldNamespacePopped, Val("|Namespace|A|0", "xmlComments", "x", "y")));
            // no namespace without END in the file
            var closed = F(S("Namespace", "A", null, 0, 2, 18, 0, 47, null, null, "BEGIN", "NAMESPACE", "END", "NAMESPACE"),
                S("Function", "F", null, 1, 2, 18, 19, 47), S("Class", "K", null, 3, 4, 9, 50, 70));
            Assert.False(Has(closed, Q26Source, Fact.OldNamespacePopped, Val("|Namespace|A|0", "span.stop", "47", "48")));
            Assert.False(Has(closed, Q26Source, Fact.OldNamespacePopped, Val("|Class|K|0", "namespace", null!, "A")));
            Assert.False(Has(closed, Q26Source, Fact.OldNamespacePopped, Val("|Function|F|0", "span.endLine", "2", "1")));
            // a "namespace" diff of an entity in front of the popped namespace's BEGIN line is not caused by the pop
            var before = F(S("Delegate", "P", null, 0, 0, 10, 0, 10),
                S("Namespace", "A", null, 1, 1, 17, 12, 28, null, null, "BEGIN", "NAMESPACE"),
                S("Function", "F", null, 2, 3, 18, 30, 58),
                S("Class", "K", null, 4, 5, 9, 61, 81, null, null, "CLASS", "END", "CLASS"));
            Assert.False(Has(before, Q26Source, Fact.OldNamespacePopped, Val("|Delegate|P|0", "namespace", null!, "A")));
            Assert.True(Has(before, Q26Source, Fact.OldNamespacePopped, Val("|Class|K|0", "namespace", null!, "A")));
        }

        // line 0: "    MEMBER A := 1" (0..16, the 1 at 16), then "\t// x" (17..21), CR 22, LF 23
        // line 1: "    /// <summary/>" (24..41), CRLF 42/43; line 2: "    MEMBER B := 2 /* W*/" from 44 (2 at 60), CRLF 68/69
        // line 3: "    /// <summary/>" 70..87, CRLF; line 4: "    MEMBER C := 3 + 1" from 90
        private const string Q19Source = "    MEMBER A := 1\t// x\r\n    /// <summary/>\r\n    MEMBER B := 2 /* W*/\r\n    /// <summary/>\r\n    MEMBER C := 3 + 1\r\n";

        private static IdeFile Q19File(bool nextHasDoc = true)
        {
            return F(S("Enum", "E", null, 0, 5, 0, 0, 110),
                S("EnumMember", "A", "E", 0, 0, 17, 4, 16),
                S("EnumMember", "B", "E", 2, 2, 17, 48, 60, nextHasDoc ? "<doc/>" : null),
                S("EnumMember", "C", "E", 4, 4, 17, 94, 106, nextHasDoc ? "<doc/>" : null));
        }

        [Fact]
        public void Fact_LineEndBeforeNextXmlDoc_True()
        {
            // a trailing line comment: delta 7 (5 comment characters + CRLF)
            Assert.True(Has(Q19File(), Q19Source, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|A|0", "span.stop", "16", "23")));
            Assert.True(Has(Q19File(), Q19Source, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|A|0", "span.endColumn", "17", "24")));
            // a closed block comment: delta 9 (" /* W*/" + CRLF)
            Assert.True(Has(Q19File(), Q19Source, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|B|0", "span.stop", "60", "69")));
            // nothing after the last token: the classic Q19 delta 2
            var plain = "    MEMBER A := 1\r\n    /// <summary/>\r\n    MEMBER B := 2\r\n";
            var f = F(S("EnumMember", "A", "E", 0, 0, 17, 4, 16), S("EnumMember", "B", "E", 2, 2, 17, 39, 51, "<doc/>"));
            Assert.True(Has(f, plain, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|A|0", "span.stop", "16", "18")));
        }

        [Fact]
        public void Fact_LineEndBeforeNextXmlDoc_False()
        {
            Assert.False(Has(Q19File(), Q19Source, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|A|0", "span.stop", "16", "22")));     // not the line end
            Assert.False(Has(Q19File(false), Q19Source, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|A|0", "span.stop", "16", "23"))); // next has no doc
            Assert.False(Has(Q19File(), Q19Source, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|A|0", "span.endLine", "0", "1")));    // field
            Assert.False(Has(Q19File(), Q19Source, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|C|0", "span.stop", "106", "113")));   // last entity
            // code after the old stop: "MEMBER C := 3" ends at 106, " + 1" follows (CRLF 111/112)
            var f = F(S("EnumMember", "C", "E", 4, 4, 17, 94, 106), S("EnumMember", "D", "E", 6, 6, 17, 120, 130, "<doc/>"));
            Assert.False(Has(f, Q19Source, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|C|0", "span.stop", "106", "112")));
            // an unclosed block comment on the line
            var unclosed = "    MEMBER A := 1 /* x\r\n    /// <summary/>\r\n    MEMBER B := 2\r\n";
            var g = F(S("EnumMember", "A", "E", 0, 0, 17, 4, 16), S("EnumMember", "B", "E", 2, 2, 17, 44, 56, "<doc/>"));
            Assert.False(Has(g, unclosed, Fact.LineEndBeforeNextXmlDoc, Val("E|EnumMember|A|0", "span.stop", "16", "23")));
        }

        [Fact]
        public void Fact_OldHasCustomAttributes()
        {
            var f = F(S("Structure", "S", null, 0, 3, 0, 0, 50), S("Field", "a", "S", 1, 1, 30, 10, 30, null, "[FieldOffset(0)]"), S("Field", "b", "S", 2, 2, 30, 31, 45));
            Assert.True(Has(f, "", Fact.OldHasCustomAttributes, Val("S|Field|a|0", "customAttributes", "[FieldOffset(0)]", null!)));
            Assert.False(Has(f, "", Fact.OldHasCustomAttributes, Val("S|Field|b|0", "typeName", "INT", "LONG")));
        }

        [Fact]
        public void Fact_OldCustomAttributesWithTrivia()
        {
            var f = F(S("Class", "C", null, 0, 9, 0, 0, 200), S("Method", "a", "C", 1, 2, 30, 10, 60, null, "/// <summary/>\r\n    [Obsolete]"),
                S("Method", "b", "C", 3, 4, 30, 61, 90, null, "#region x\r\n[A]"), S("Method", "c", "C", 5, 6, 30, 91, 120, null, "  [A]"),
                S("Method", "d", "C", 7, 8, 30, 121, 150));
            Assert.True(Has(f, "", Fact.OldCustomAttributesWithTrivia, Val("C|Method|a|0", "customAttributes", "x", "[Obsolete]")));
            Assert.True(Has(f, "", Fact.OldCustomAttributesWithTrivia, Val("C|Method|b|0", "customAttributes", "x", "[A]")));
            Assert.False(Has(f, "", Fact.OldCustomAttributesWithTrivia, Val("C|Method|c|0", "customAttributes", "x", "[A]")));
            Assert.False(Has(f, "", Fact.OldCustomAttributesWithTrivia, Val("C|Method|d|0", "customAttributes", null!, "[A]")));
        }

        [Fact]
        public void Fact_OnlyTriviaBeforeNextXmlDoc()
        {
            // "PROPERTY P AS INT ;" CRLF "    GET 1 ;" CRLF CRLF "/// <summary/>" CRLF "PROPERTY Q AS INT GET 2" CRLF; "1" at 29, Q at 52
            var source = "PROPERTY P AS INT ;\r\n    GET 1 ;\r\n\r\n/// <summary/>\r\nPROPERTY Q AS INT GET 2\r\n";
            var f = F(S("Property", "P", null, 0, 1, 9, 0, 29), S("Property", "Q", null, 4, 4, 23, 52, 74, "<summary/>"));
            Assert.True(Has(f, source, Fact.OnlyTriviaBeforeNextXmlDoc, Val("|Property|P|0", "span.stop", "29", "35")));
            Assert.True(Has(f, source, Fact.OnlyTriviaBeforeNextXmlDoc, Val("|Property|P|0", "span.endLine", "1", "2")));
            Assert.False(Has(f, source, Fact.OnlyTriviaBeforeNextXmlDoc, Val("|Property|P|0", "sourceCode", "a", "b")));      // field
            Assert.False(Has(f, source, Fact.OnlyTriviaBeforeNextXmlDoc, Val("|Property|Q|0", "span.stop", "74", "75")));    // last entity
            // code between the old stop and the next entity
            var g = F(S("Property", "P", null, 0, 1, 9, 0, 25), S("Property", "Q", null, 4, 4, 23, 52, 74, "<summary/>"));
            Assert.False(Has(g, source, Fact.OnlyTriviaBeforeNextXmlDoc, Val("|Property|P|0", "span.stop", "25", "35")));
            // next entity without doc
            var h = F(S("Property", "P", null, 0, 1, 9, 0, 29), S("Property", "Q", null, 4, 4, 23, 52, 74));
            Assert.False(Has(h, source, Fact.OnlyTriviaBeforeNextXmlDoc, Val("|Property|P|0", "span.stop", "29", "35")));
        }

        [Fact]
        public void Fact_OldLastTypeToEof()
        {
            // "VOSTRUCT A" CRLF "MEMBER x AS INT" CRLF "UNION U" CRLF "MEMBER y AS INT" CRLF "FUNCTION F()" CRLF "RETURN" CRLF CRLF;
            // the last non-blank character ("N" of RETURN) is at 74
            var source = "VOSTRUCT A\r\nMEMBER x AS INT\r\nUNION U\r\nMEMBER y AS INT\r\nFUNCTION F()\r\nRETURN\r\n\r\n";
            var f = F(S("VOStruct", "A", null, 0, 1, 0, 0, 28), S("Field", "x", "A", 1, 1, 14, 19, 33),
                S("Union", "U", null, 2, 7, 0, 29, 75), S("Field", "y", "U", 3, 3, 14, 45, 59), S("Function", "F", null, 4, 5, 6, 61, 70));
            Assert.True(Has(f, source, Fact.OldLastTypeToEof, Val("|Union|U|0", "span.stop", "75", "57")));
            // a later type follows
            Assert.False(Has(f, source, Fact.OldLastTypeToEof, Val("|VOStruct|A|0", "span.stop", "28", "27")));
            // not a type
            Assert.False(Has(f, source, Fact.OldLastTypeToEof, Val("|Function|F|0", "span.stop", "70", "72")));
            // the last type, but its end is before the end of the file
            var g = F(S("VOStruct", "A", null, 0, 1, 0, 0, 28), S("Field", "x", "A", 1, 1, 14, 19, 33),
                S("Union", "U", null, 2, 3, 14, 29, 59), S("Field", "y", "U", 3, 3, 14, 45, 59), S("Function", "F", null, 4, 5, 6, 61, 70));
            Assert.False(Has(g, source, Fact.OldLastTypeToEof, Val("|Union|U|0", "span.stop", "59", "57")));
            // a type with an END block token (END CLASS as the file's last token) is not the quirk
            var classSource = "CLASS K\r\nEXPORT x AS INT\r\nEND CLASS\r\n";
            var h = F(S("Class", "K", null, 0, 2, 9, 0, 34, null, null, "CLASS", "END", "CLASS"), S("Field", "x", "K", 1, 1, 15, 9, 23));
            Assert.False(Has(h, classSource, Fact.OldLastTypeToEof, Val("|Class|K|0", "span.stop", "34", "30")));
            var noEnd = F(S("Class", "K", null, 0, 2, 9, 0, 34, null, null, "CLASS"), S("Field", "x", "K", 1, 1, 15, 9, 23));
            Assert.True(Has(noEnd, classSource, Fact.OldLastTypeToEof, Val("|Class|K|0", "span.stop", "34", "30")));
        }

        // ---- end quirks ------------------------------------------------------------------------

        /// <summary>The 0-based line of <paramref name="offset"/> in <paramref name="source"/>.</summary>
        private static int LineAt(string source, int offset) => source.Substring(0, offset).Split('\n').Length - 1;

        /// <summary>An old member whose span runs from the first <paramref name="startText"/> of the source to <paramref name="stop"/>.</summary>
        private static IdeEntity Member(string kind, string name, string? parent, string source, string startText, int stop)
        {
            int start = source.IndexOf(startText, StringComparison.Ordinal);
            return S(kind, name, parent, LineAt(source, start), LineAt(source, stop), 0, start, stop);
        }

        [Fact]
        public void Fact_OldStopAtEof()
        {
            // Q3/Q12: XsParser extends the last member to the last token of the file (here the "S" of END CLASS, or beyond it)
            var source = "CLASS C\r\nMETHOD M()\r\n    RETURN\r\nEND CLASS\r\n\r\n";
            int last = source.TrimEnd().Length - 1;
            var f = F(S("Class", "C", null, 0, 3, 9, 0, last), Member("Method", "M", "C", source, "METHOD", last));
            Assert.True(Has(f, source, Fact.OldStopAtEof, Val("C|Method|M|0", "span.stop", last.ToString(), "30")));
            var beyond = F(S("Class", "C", null, 0, 3, 9, 0, last), Member("Method", "M", "C", source, "METHOD", source.Length));
            Assert.True(Has(beyond, source, Fact.OldStopAtEof, Val("C|Method|M|0", "span.endLine", "5", "2")));

            // the member ends at the #endregion line in front of END CLASS: not at the end of the file
            var region = "CLASS C\r\n#region R\r\nMETHOD M()\r\n    RETURN\r\n#endregion\r\nEND CLASS\r\n";
            int endRegion = region.IndexOf("#endregion", StringComparison.Ordinal) + 9;
            var g = F(S("Class", "C", null, 0, 5, 9, 0, region.TrimEnd().Length - 1), Member("Method", "M", "C", region, "METHOD", endRegion));
            Assert.False(Has(g, region, Fact.OldStopAtEof, Val("C|Method|M|0", "span.stop", endRegion.ToString(), "40")));

            // at the end of the file, but the last line is an #endif (or #include): the end is the directive's, not the quirk
            foreach (var tail in new[] { "#endif", "#include \"x.vh\"" })
            {
                var directive = "FUNCTION F()\r\n    RETURN\r\n#ifdef X\r\nFUNCTION G()\r\n" + tail + "\r\n";
                int lastDirective = directive.TrimEnd().Length - 1;
                var h = F(Member("Function", "F", null, directive, "FUNCTION F", lastDirective));
                Assert.False(Has(h, directive, Fact.OldStopAtEof, Val("|Function|F|0", "span.stop", lastDirective.ToString(), "25")), tail);
            }
        }

        [Fact]
        public void Fact_OldStopPastParentEnd()
        {
            // Q4: the member's old end lies at or after the first token of its type's END line ("  END CLASS")
            var source = "CLASS C\r\nMETHOD M()\r\n    RETURN\r\n  END CLASS\r\nFUNCTION F()\r\n";
            int end = source.IndexOf("END CLASS", StringComparison.Ordinal);
            int returnEnd = source.IndexOf("RETURN", StringComparison.Ordinal) + 5;
            IdeFile File(int memberStop, bool withEnd)
            {
                var c = S("Class", "C", null, 0, 3, 11, 0, end + 8);
                c.BlockTokens.Add(new IdeToken { Type = "CLASS", Start = 0, Line = 0 });
                if (withEnd)
                {
                    c.BlockTokens.Add(new IdeToken { Type = "END", Start = end, Line = 3 });
                    c.BlockTokens.Add(new IdeToken { Type = "CLASS", Start = end + 4, Line = 3 });
                }
                return F(c, Member("Method", "M", "C", source, "METHOD", memberStop), Member("Function", "F", null, source, "FUNCTION", source.Length - 3));
            }
            Assert.True(Has(File(end + 8, true), source, Fact.OldStopPastParentEnd, Val("C|Method|M|0", "span.stop", "40", "30")));
            Assert.True(Has(File(end, true), source, Fact.OldStopPastParentEnd, Val("C|Method|M|0", "span.endLine", "3", "2")));
            // the blank in front of END, and the line before the END line, are not past it
            Assert.False(Has(File(end - 1, true), source, Fact.OldStopPastParentEnd, Val("C|Method|M|0", "span.stop", "35", "30")));
            Assert.False(Has(File(returnEnd, true), source, Fact.OldStopPastParentEnd, Val("C|Method|M|0", "span.stop", "30", "28")));
            // no END line, no parent
            Assert.False(Has(File(end + 8, false), source, Fact.OldStopPastParentEnd, Val("C|Method|M|0", "span.stop", "40", "30")));
            Assert.False(Has(File(end + 8, true), source, Fact.OldStopPastParentEnd, Val("|Function|F|0", "span.stop", "60", "58")));

            // a member declared behind END CLASS with a CLASS clause (C653 CONSTRUCTOR() CLASS WrongCASE) keeps the class
            // as its parent; its end is past the END line by nature, not Q4
            var behind = "CLASS C\r\nMETHOD M()\r\n    RETURN\r\n  END CLASS\r\nCONSTRUCTOR() CLASS C\r\n    RETURN\r\n";
            int behindEnd = behind.IndexOf("END CLASS", StringComparison.Ordinal);
            var c2 = S("Class", "C", null, 0, 3, 11, 0, behindEnd + 8);
            c2.BlockTokens.Add(new IdeToken { Type = "CLASS", Start = 0, Line = 0 });
            c2.BlockTokens.Add(new IdeToken { Type = "END", Start = behindEnd, Line = 3 });
            var g = F(c2, Member("Method", "M", "C", behind, "METHOD", behind.IndexOf("RETURN", StringComparison.Ordinal) + 5),
                Member("Constructor", ".ctor", "C", behind, "CONSTRUCTOR", behind.Length - 3));
            Assert.False(Has(g, behind, Fact.OldStopPastParentEnd, Val("C|Constructor|.ctor|0", "span.stop", "70", "68")));
        }

        // 0 CLASS C, 1 METHOD M(), 2 RETURN, 3 #ifdef NOTDEFINED, 4 METHOD N(), 5 RETURN, 6 #endif, 7 METHOD P(), 8 RETURN, 9 END CLASS
        private const string Q20Source = "CLASS C\r\nMETHOD M()\r\n    RETURN\r\n#ifdef NOTDEFINED\r\nMETHOD N()\r\n    RETURN\r\n#endif\r\n"
            + "METHOD P()\r\n    RETURN\r\nEND CLASS\r\n";

        private static IdeFile Q20File(int endLine, int lineShift = 0)
            => F(S("Class", "C", null, lineShift, 9 + lineShift, 9, 0, 200), S("Method", "M", "C", 1 + lineShift, endLine + lineShift, 10, 9, 100),
                S("Method", "P", "C", 7 + lineShift, 8 + lineShift, 10, 120, 150));

        [Fact]
        public void Fact_OldStopInExcludedCode()
        {
            // Q20: XsParser ends M at the last default-channel token in front of P, the EOS of the last excluded line or the #endif
            Assert.True(Has(Q20File(5), Q20Source, Fact.OldStopInExcludedCode, Val("C|Method|M|0", "span.endLine", "5", "2")));
            Assert.True(Has(Q20File(4), Q20Source, Fact.OldStopInExcludedCode, Val("C|Method|M|0", "span.stop", "70", "30")));
            Assert.True(Has(Q20File(6), Q20Source, Fact.OldStopInExcludedCode, Val("C|Method|M|0", "span.endLine", "6", "2")));
            // the end after the #endif, behind the active member P
            Assert.False(Has(Q20File(8), Q20Source, Fact.OldStopInExcludedCode, Val("C|Method|M|0", "span.endLine", "8", "2")));
            // the region is active (#define): its lines are code, not excluded
            var active = "#define NOTDEFINED\r\n" + Q20Source;
            Assert.False(Has(Q20File(5, 1), active, Fact.OldStopInExcludedCode, Val("C|Method|M|0", "span.endLine", "6", "3")));
            Assert.False(Has(Q20File(6, 1), active, Fact.OldStopInExcludedCode, Val("C|Method|M|0", "span.endLine", "7", "3")));

            // WinNT.prg _winRTL_CRITICAL_SECTION: the VOSTRUCT header ends in the excluded member line in front of its first active
            // member; the type goes on behind it, so it is not the fact (the cause rule takes it as the type form)
            var vostruct = "VOSTRUCT S\r\n#ifdef NOTDEFINED\r\n\tMEMBER A AS PTR\r\n#else\r\n\tMEMBER A AS INT\r\n#endif\r\n\tMEMBER B AS INT\r\n";
            var s = F(S("VOStruct", "S", null, 0, 2, 16, 0, 40), S("Field", "A", "S", 4, 4, 16, 60, 75), S("Field", "B", "S", 6, 6, 16, 85, 100));
            var header = Val("|VOStruct|S|0", "span.endLine", "2", "6");
            Assert.False(Has(s, vostruct, Fact.OldStopInExcludedCode, header));
            Assert.True(OldFacts.Build(s, vostruct).TypeHeaderEndsInExcludedCode(header));
            Assert.False(OldFacts.Build(Q20File(5), Q20Source).TypeHeaderEndsInExcludedCode(Val("C|Method|M|0", "span.endLine", "5", "2")));
        }

        [Fact]
        public void ExcludedLines_FromThePreprocessor()
        {
            var facts = OldFacts.Build(Q20File(5), Q20Source);
            Assert.Equal(new[] { false, false, false, false, true, true, false, false, false, false },
                new[] { 0, 1, 2, 3, 4, 5, 6, 7, 8, 9 }.Select(facts.IsExcludedLine).ToArray());
            Assert.False(facts.AllCodeExcluded());
            // a file entirely inside a false #ifdef, a file without code
            Assert.True(OldFacts.Build(F(), "// header\r\n#ifdef NOTDEFINED\r\nFUNCTION F()\r\n    RETURN 1\r\n#endif\r\n").AllCodeExcluded());
            Assert.False(OldFacts.Build(F(), "// header\r\n/* nothing */\r\n").AllCodeExcluded());
        }
    }
}
