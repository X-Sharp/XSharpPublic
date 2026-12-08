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
    public class CauseAttributorTests
    {
        // ---- helpers -------------------------------------------------------------------------------------------

        /// <summary>An entity; lines are 0-based as in the dump.</summary>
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

        private static IdeDiff Ent(string key, DiffRule rule = DiffRule.Value, string field = "typeName", string? oldValue = null,
            string? newValue = null, int line = 1, DiffCategory category = DiffCategory.Mismatch)
        {
            return new IdeDiff
            {
                File = "a.prg", Area = IdeArea.Entities, Category = category, Key = key, Rule = rule,
                Field = rule == DiffRule.Value ? field : null, Old = oldValue, New = newValue, Line = line,
            };
        }

        private static IdeDiff Loc(string key, DiffRule rule = DiffRule.MissingInNew, string? field = null, string? oldValue = null,
            string? newValue = null, int line = 1)
        {
            return new IdeDiff
            {
                File = "a.prg", Area = IdeArea.Locals, Category = DiffCategory.Mismatch, Key = key, Rule = rule,
                Field = rule == DiffRule.Value ? field : null, Old = oldValue, New = newValue, Line = line,
            };
        }

        private static IdeDiff Blk(int start, DiffRule rule = DiffRule.MissingInNew, int line = 1)
        {
            return new IdeDiff { File = "a.prg", Area = IdeArea.Blocks, Category = DiffCategory.Mismatch, Key = "block|" + start, Rule = rule, Line = line };
        }

        /// <summary>Attributes the diffs of one file and returns their causes, in order.</summary>
        private static string?[] Causes(IdeFile oldFile, IdeFile newFile, string source, params IdeDiff[] diffs)
        {
            CauseAttributor.Attribute(diffs, oldFile, newFile, OldFacts.Build(oldFile, source));
            return Array.ConvertAll(diffs, d => d.Cause);
        }

        private static string? Cause(IdeFile oldFile, IdeFile newFile, IdeDiff diff, string source = "")
            => Causes(oldFile, newFile, source, diff)[0];

        /// <summary>Two global functions, the second one the last entity; "F1" is not last.</summary>
        private static IdeFile TwoFunctions()
            => F(E("Function", "F1", startLine: 0, endLine: 2, start: 0, stop: 30), E("Function", "F2", startLine: 4, endLine: 6, start: 40, stop: 70));

        // ---- 1 cascade -----------------------------------------------------------------------------------------

        [Fact]
        public void Attribute_LocalsOfMissingEntity_IsCascade()
        {
            var old = TwoFunctions();
            var missing = Ent("|Function|F1|0", DiffRule.MissingInNew, category: DiffCategory.Unsupported);
            var local = Loc("|Function|F1|0|local|x|0");
            var extraLocal = Loc("|Function|F1|0|local|y|0", DiffRule.ExtraInNew);
            var other = Loc("|Function|F2|0|local|x|0");

            var causes = Causes(old, F(), "", missing, local, extraLocal, other);

            Assert.Null(causes[0]);
            Assert.Equal("cascade", causes[1]);
            Assert.Equal("cascade", causes[2]);
            Assert.Equal("unattributed", causes[3]);
        }

        [Fact]
        public void Attribute_MissingEntityWithNewPartnerAtSameStart_IsCascade()
        {
            var old = F(E("Class", "Foo", start: 0, stop: 100, endLine: 9), E("Method", "M", parent: "Foo", start: 20, stop: 50, startLine: 2, endLine: 4),
                E("Function", "G", start: 200, stop: 250, startLine: 20, endLine: 22));
            var nu = F(E("Class", "Foo", start: 0, stop: 100, endLine: 9), E("Function", "M", start: 20, stop: 50, startLine: 2, endLine: 4),
                E("Function", "H", start: 300, stop: 350, startLine: 30, endLine: 32));
            var missing = Ent("Foo|Method|M|0", DiffRule.MissingInNew);
            var partner = Ent("|Function|M|0", DiffRule.ExtraInNew);
            var missingAlone = Ent("|Function|G|0", DiffRule.MissingInNew);
            var extraAlone = Ent("|Function|H|0", DiffRule.ExtraInNew);

            var causes = Causes(old, nu, "", missing, partner, missingAlone, extraAlone);

            Assert.Equal(new[] { "cascade", "cascade", "unattributed", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_ParentKeyDiffers_IsCascade()
        {
            var old = F(E("Class", "Foo", start: 0, stop: 100, endLine: 9), E("Method", "M", parent: "Foo", start: 20, stop: 50, startLine: 2, endLine: 4));
            var nu = F(E("Method", "M", parent: "Foo", start: 20, stop: 50, startLine: 2, endLine: 4));
            var classMissing = Ent("|Class|Foo|0", DiffRule.MissingInNew, category: DiffCategory.Unsupported);
            var member = Ent("Foo|Method|M|0", field: "span.start", oldValue: "20", newValue: "21");

            var causes = Causes(old, nu, "", classMissing, member);

            Assert.Equal("cascade", causes[1]);
        }

        [Fact]
        public void Attribute_ExtraEntityUnderMissingOrExtraParent_IsCascade()
        {
            // a second CLASS A that only the new parser sees (its own key |Class|A|1 is extra); the old file has a type A, so
            // only the extra parent makes the member a cascade
            var old = F(E("Class", "A", start: 0, stop: 50, endLine: 4), E("Method", "X", parent: "A", start: 20, stop: 40, startLine: 2, endLine: 3),
                E("Function", "G", start: 300, stop: 350, startLine: 30, endLine: 32));
            var nu = F(E("Class", "A", start: 0, stop: 50, endLine: 4), E("Method", "X", parent: "A", start: 20, stop: 40, startLine: 2, endLine: 3),
                E("Class", "A", start: 100, stop: 200, startLine: 10, endLine: 19), E("Method", "N", parent: "A", start: 120, stop: 190, startLine: 12, endLine: 18),
                E("Function", "G", start: 300, stop: 350, startLine: 30, endLine: 32));
            var classExtra = Ent("|Class|A|1", DiffRule.ExtraInNew);
            var memberExtra = Ent("A|Method|N|0", DiffRule.ExtraInNew);
            var localOfExtra = Loc("A|Method|N|0|local|x|0", DiffRule.ExtraInNew);

            var causes = Causes(old, nu, "", classExtra, memberExtra, localOfExtra);

            Assert.Equal("cascade", causes[1]);
            Assert.Equal("cascade", causes[2]);
        }

        [Fact]
        public void Attribute_ExtraEntityWhoseParentPathHasNoOldType_IsCascade()
        {
            // the old file has no type "Bar" at all (e.g. a nested type the new parser closes differently)
            var old = F(E("Class", "Foo", start: 0, stop: 100, endLine: 9));
            var nu = F(E("Class", "Foo", start: 0, stop: 100, endLine: 9), E("Method", "M", parent: "Bar", start: 20, stop: 50, startLine: 2, endLine: 4),
                E("Method", "K", parent: "Foo", start: 60, stop: 80, startLine: 5, endLine: 7));
            var extra = Ent("Bar|Method|M|0", DiffRule.ExtraInNew);
            var extraUnderKnownType = Ent("Foo|Method|K|0", DiffRule.ExtraInNew);

            var causes = Causes(old, nu, "", extra, extraUnderKnownType);

            Assert.Equal(new[] { "cascade", "unattributed" }, causes);
        }

        // ---- 2–4 -----------------------------------------------------------------------------------------------

        [Fact]
        public void Attribute_InsideIfRegion_IsIfRegion()
        {
            var source = "FUNCTION F1()\r\n#ifdef X\r\nLOCAL x\r\n#endif\r\nRETURN\r\n";
            var diff = Loc("|Function|F1|0|local|x|0", DiffRule.ExtraInNew, line: 3);

            Assert.Equal("if-region", Cause(TwoFunctions(), F(), diff, source));
        }

        [Fact]
        public void Attribute_EnumMember_IsEnum()
        {
            var old = F(E("Enum", "Color", start: 0, stop: 40, endLine: 3), E("EnumMember", "Red", parent: "Color", start: 10, stop: 13, startLine: 1, endLine: 1));

            Assert.Equal("enum", Cause(old, F(), Ent("Color|EnumMember|Red|0", DiffRule.MissingInNew)));
        }

        [Fact]
        public void Attribute_EnumMemberOfMissingEnum_IsEnum()
        {
            // ENUM is a skipped entity: the Enum is Missing, so parentKeyDiffers holds for its members, yet they are "enum"
            var old = F(E("Enum", "Color", start: 0, stop: 40, endLine: 3), E("EnumMember", "Red", parent: "Color", start: 10, stop: 13, startLine: 1, endLine: 1),
                E("Function", "G", start: 200, stop: 250, startLine: 20, endLine: 22));
            var enumMissing = Ent("|Enum|Color|0", DiffRule.MissingInNew, category: DiffCategory.Unsupported);
            var member = Ent("Color|EnumMember|Red|0", DiffRule.MissingInNew);

            Assert.Equal("enum", Causes(old, F(), "", enumMissing, member)[1]);
        }

        [Fact]
        public void Attribute_AttributedEntities_ReachTheQuirkRules()
        {
            // the attributes rules are retired; an attributed entity's diffs get the quirk causes (here Q3/Q12 for the
            // last entity's end) and an Extra whose Missing twin starts with "[" is no longer "attributes"
            var old = F(E("Class", "Foo", start: 0, stop: 300, endLine: 30),
                E("Method", "M", parent: "Foo", start: 20, stop: 60, startLine: 2, endLine: 5, sourceCode: "[Fact];\r\nMETHOD M()"),
                E("Function", "G", start: 400, stop: 450, startLine: 40, endLine: 42, sourceCode: "[Obsolete];\r\nFUNCTION G()"));
            var nu = F(E("Class", "Foo", start: 0, stop: 300, endLine: 30), E("Method", "M", start: 28, stop: 60, startLine: 3, endLine: 5),
                E("Function", "G", start: 400, stop: 440, startLine: 40, endLine: 41));
            var causes = Causes(old, nu, "",
                Ent("Foo|Method|M|0", DiffRule.MissingInNew, category: DiffCategory.Unsupported),
                Ent("|Method|M|0", DiffRule.ExtraInNew),
                Ent("|Function|G|0", field: "span.stop", oldValue: "450", newValue: "440"),
                Ent("|Function|G|0", field: "span.start", oldValue: "400", newValue: "413"));

            Assert.Equal(new string?[] { null, "unattributed", "xsparser:Q3/Q12", "unattributed" }, causes);
        }

        // ---- 5 XsParser quirks -----------------------------------------------------------------------------------

        [Fact]
        public void Attribute_LastEntitySpanEnd_IsQ3Q12()
        {
            var old = TwoFunctions();
            var causes = Causes(old, F(), "",
                Ent("|Function|F2|0", field: "span.stop", oldValue: "99", newValue: "70"),
                Ent("|Function|F2|0", field: "span.endLine", oldValue: "9", newValue: "6"),
                Ent("|Function|F2|0", field: "span.endColumn", oldValue: "0", newValue: "5"),
                Ent("|Function|F2|0", field: "typeName", oldValue: "INT", newValue: "STRING"),
                Ent("|Function|F1|0", field: "span.stop", oldValue: "31", newValue: "30"));

            Assert.Equal(new[] { "xsparser:Q3/Q12", "xsparser:Q3/Q12", "xsparser:Q3/Q12", "unattributed", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_NextIsPseudo_IsQ14a()
        {
            var old = F(E("Function", "F1", start: 0, stop: 20, endLine: 0), E("Define", "X", start: 30, stop: 40, startLine: 2, endLine: 2),
                E("Function", "F2", start: 50, stop: 70, startLine: 4, endLine: 6));
            var causes = Causes(old, F(), "",
                Ent("|Function|F1|0", field: "span.endLine", oldValue: "0", newValue: "1"),
                Loc("|Function|F1|0|local|x|0", DiffRule.ExtraInNew),
                Loc("|Function|F1|0|local|y|0", DiffRule.MissingInNew));

            Assert.Equal(new[] { "xsparser:Q14a", "xsparser:Q14a", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_NextHasOtherParent_IsQ4()
        {
            var old = F(E("Class", "Foo", start: 0, stop: 100, endLine: 9), E("Method", "M", parent: "Foo", start: 20, stop: 120, startLine: 2, endLine: 10),
                E("Function", "G", start: 200, stop: 250, startLine: 20, endLine: 22));

            Assert.Equal("xsparser:Q4", Cause(old, F(), Ent("Foo|Method|M|0", field: "span.stop", oldValue: "120", newValue: "90")));
        }

        [Fact]
        public void Attribute_StopBeforeStart_IsQ13()
        {
            var old = F(E("Field", "a", start: 20, stop: 10, startLine: 2, endLine: 2), E("Function", "G", start: 200, stop: 250, startLine: 20, endLine: 22));

            Assert.Equal("xsparser:Q13", Cause(old, F(), Ent("|Field|a|0", field: "span.startColumn", oldValue: "4", newValue: "5")));
        }

        [Fact]
        public void Attribute_UnnamedLocal_IsUnnamedLocal()
        {
            var old = TwoFunctions();
            old.LocalsByEntity["|Function|F1|0"] = new List<IdeLocal> { new IdeLocal { Name = "" } };

            Assert.Equal("xsparser:unnamed-local", Cause(old, F(), Loc("|Function|F1|0|local||0")));
        }

        [Fact]
        public void Attribute_SetCall_IsSet()
        {
            var source = "FUNCTION F1()\r\nSet(Set.Path, x)\r\nRETURN\r\n";
            var old = F(E("Function", "F1", start: 0, stop: 40, endLine: 2), E("Function", "F2", start: 50, stop: 70, startLine: 4, endLine: 6));
            old.Blocks.Add(new IdeBlock { Keyword = "SET", Token = new IdeToken { Type = "SET", Start = 15, Line = 1 } });
            old.LocalsByEntity["|Function|F1|0"] = new List<IdeLocal> { new IdeLocal { Name = "Value" } };

            var causes = Causes(old, F(), source, Blk(15, line: 2), Loc("|Function|F1|0|local|Value|0"));

            Assert.Equal(new[] { "xsparser:Set(", "xsparser:Set(" }, causes);
        }

        [Fact]
        public void Attribute_PrefixLineShift_IsQ17()
        {
            // a two-line attribute before the class: the locals of its members are one line late
            var old = F(E("Attribute", "A", start: 0, stop: 20, endLine: 1, sourceCode: "[A];\r\n[B]"),
                E("Class", "Foo", start: 22, stop: 100, startLine: 2, endLine: 9, sourceCode: "CLASS Foo"),
                E("Method", "M", parent: "Foo", start: 40, stop: 90, startLine: 4, endLine: 8),
                E("Function", "G", start: 200, stop: 250, startLine: 20, endLine: 22));
            var causes = Causes(old, F(), "",
                Loc("Foo|Method|M|0|local|x|0", DiffRule.Value, "span.startLine", "6", "5"),
                Loc("Foo|Method|M|0|local|x|0", DiffRule.Value, "span.endLine", "9", "5"));

            Assert.Equal(new[] { "xsparser:Q17", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_XmlDocStopDeltaMinusTwo_IsQ19()
        {
            var old = F(E("Method", "M", start: 0, stop: 40, endLine: 3, xmlComments: "/// <summary/>"), E("Function", "G", start: 200, stop: 250, startLine: 20, endLine: 22));
            var causes = Causes(old, F(), "",
                Ent("|Method|M|0", field: "span.stop", oldValue: "38", newValue: "40"),
                Ent("|Method|M|0", field: "span.endColumn", oldValue: "10", newValue: "12"),
                Ent("|Method|M|0", field: "span.stop", oldValue: "37", newValue: "40"),
                Ent("|Method|M|0", field: "span.endLine", oldValue: "1", newValue: "3"));

            Assert.Equal(new[] { "xsparser:Q19", "xsparser:Q19", "unattributed", "unattributed" }, causes);
        }

        // ---- 6–8 -----------------------------------------------------------------------------------------------

        [Fact]
        public void Attribute_ContainsIfRegion_IsIfContains()
        {
            var source = "FUNCTION F1(a)\r\n#ifdef X\r\nLOCAL x\r\n#endif\r\nRETURN\r\n";
            var old = F(E("Function", "F1", start: 0, stop: 60, endLine: 4), E("Function", "F2", start: 70, stop: 90, startLine: 6, endLine: 7));

            Assert.Equal("if-contains", Cause(old, F(), Ent("|Function|F1|0", field: "parameters[0].name", oldValue: "a", newValue: "b"), source));
        }

        [Fact]
        public void Attribute_Rest_IsUnattributed()
        {
            Assert.Equal("unattributed", Cause(TwoFunctions(), F(), Ent("|Function|F1|0", field: "typeName", oldValue: "INT", newValue: "STRING")));
            Assert.Equal("unattributed", Cause(TwoFunctions(), F(), Blk(5)));
        }

        // ---- order and scope -----------------------------------------------------------------------------------

        [Fact]
        public void Attribute_FirstRuleWins()
        {
            // inside an #if region and the last entity's span end: the quirk comes first (S1; if-region was first before)
            var source = "FUNCTION F1()\r\nRETURN\r\n#ifdef X\r\nFUNCTION F2()\r\n#endif\r\n";
            var old = F(E("Function", "F1", start: 0, stop: 20, endLine: 1), E("Function", "F2", start: 30, stop: 45, startLine: 3, endLine: 3));

            Assert.Equal("xsparser:Q3/Q12", Cause(old, F(), Ent("|Function|F2|0", field: "span.stop", oldValue: "60", newValue: "45", line: 4), source));
        }

        [Fact]
        public void Attribute_OnlyMismatches()
        {
            var old = TwoFunctions();
            var allowlisted = Ent("|Function|F2|0", field: "span.stop", oldValue: "99", newValue: "70", category: DiffCategory.Allowlisted);
            var unsupported = Ent("|Function|F1|0", field: "typeName", category: DiffCategory.Unsupported);
            var mismatch = Ent("|Function|F1|0", field: "typeName", oldValue: "INT", newValue: "STRING");

            var causes = Causes(old, F(), "", allowlisted, unsupported, mismatch);

            Assert.Equal(new[] { null, null, "unattributed" }, causes);
        }

        // ---- rules ---------------------------------------------------------------------------

        /// <summary>An entity with endColumn, custom attributes and block tokens.</summary>
        private static IdeEntity X(string kind, string name, string? parent, int startLine, int endLine, int endColumn, int start, int stop,
            string? xmlComments = null, string? customAttributes = null, params string[] blockTokens)
        {
            var e = E(kind, name, parent, startLine, endLine, start, stop, xmlComments: xmlComments);
            e.Span.EndColumn = endColumn;
            e.CustomAttributes = customAttributes;
            foreach (var t in blockTokens)
            {
                e.BlockTokens.Add(new IdeToken { Type = t });
            }
            return e;
        }

        [Fact]
        public void Attribute_EnumMemberQuirks_BeforeEnumRule()
        {
            // "    MEMBER A := 1\t// x" + CRLF, "    /// <summary/>" + CRLF, "    MEMBER B := 2" + CRLF
            var source = "    MEMBER A := 1\t// x\r\n    /// <summary/>\r\n    MEMBER B := 2\r\n";
            var old = F(X("Enum", "E", null, 0, 3, 0, 0, 60), X("EnumMember", "A", "E", 0, 0, 17, 4, 16),
                X("EnumMember", "B", "E", 2, 2, 17, 48, 60, "<doc/>"));
            var trailingComment = Ent("E|EnumMember|A|0", field: "span.stop", oldValue: "16", newValue: "23");
            var last = Ent("E|EnumMember|B|0", field: "span.endLine", oldValue: "4", newValue: "2");
            var missing = Ent("E|EnumMember|B|0", DiffRule.MissingInNew);

            var causes = Causes(old, F(), source, trailingComment, last, missing);

            Assert.Equal(new[] { "xsparser:Q19", "xsparser:Q3/Q12", "enum" }, causes);
        }

        [Fact]
        public void Attribute_OneLineTypeEndBeforeNextType_IsQ5()
        {
            var old = F(X("Delegate", "D", null, 0, 1, 0, 0, 21), X("Class", "C", null, 2, 3, 9, 22, 39), X("Function", "G", null, 5, 6, 3, 45, 60));

            Assert.Equal("xsparser:Q5", Cause(old, F(), Ent("|Delegate|D|0", field: "span.stop", oldValue: "21", newValue: "19")));
            Assert.Equal("unattributed", Cause(old, F(), Ent("|Delegate|D|0", field: "sourceCode", oldValue: "a", newValue: "b")));
        }

        [Fact]
        public void Attribute_NamespacePopped_IsQ26()
        {
            var source = "BEGIN NAMESPACE A\r\nFUNCTION F\r\nEND NAMESPACE\r\nCLASS K\r\nEND CLASS\r\n";
            var old = F(X("Namespace", "A", null, 0, 0, 17, 0, 16, null, null, "BEGIN", "NAMESPACE"),
                X("Function", "F", null, 1, 2, 13, 19, 43), X("Class", "K", null, 3, 4, 9, 46, 63, null, null, "CLASS", "END", "CLASS"));
            var blockToken = Ent("|Namespace|A|0", field: "blockTokens[2]", oldValue: null, newValue: "END@31");
            var functionEnd = Ent("|Function|F|0", field: "span.endLine", oldValue: "2", newValue: "1");
            var typeNamespace = Ent("|Class|K|0", field: "namespace", oldValue: null, newValue: "A");

            Assert.Equal(new[] { "xsparser:Q26", "xsparser:Q26", "xsparser:Q26" }, Causes(old, F(), source, blockToken, functionEnd, typeNamespace));
        }

        [Fact]
        public void Attribute_NamespaceMissingInPoppedFile_IsNotQ26()
        {
            var source = "BEGIN NAMESPACE A\r\nFUNCTION F\r\nEND NAMESPACE\r\nCLASS K\r\nEND CLASS\r\n";
            var old = F(X("Namespace", "A", null, 0, 0, 17, 0, 16, null, null, "BEGIN", "NAMESPACE"),
                X("Function", "F", null, 1, 2, 13, 19, 43), X("Class", "K", null, 3, 4, 9, 46, 63, null, null, "CLASS", "END", "CLASS"));

            Assert.Equal("unattributed", Cause(old, F(), Ent("|Namespace|A|0", DiffRule.MissingInNew), source));
        }

        [Fact]
        public void Attribute_TypeTextQuirks()
        {
            var old = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Field", "f", parent: "C", start: 20, stop: 40, startLine: 2, endLine: 2),
                E("Method", "M", parent: "C", start: 50, stop: 90, startLine: 4, endLine: 6),
                E("Interface", "I", start: 400, stop: 500, startLine: 40, endLine: 45));
            var q22 = Ent("C|Field|f|0", field: "typeName", oldValue: "List<List<INT>", newValue: "List<List<INT>>");
            var q22Source = Ent("C|Field|f|0", field: "sourceCode", oldValue: "EXPORT f AS List<List<INT >", newValue: "EXPORT f AS List<List<INT > >");
            var q23 = Ent("C|Method|M|0", field: "parameters[0].typeName", oldValue: "List<INT>", newValue: "List<INT>[]");
            var q23Span = Ent("C|Method|M|0", field: "parameters[0].span.stop", oldValue: "70", newValue: "72");
            var otherParameter = Ent("C|Method|M|0", field: "parameters[1].span.stop", oldValue: "80", newValue: "82");
            var q24 = Ent("C|Method|M|0", field: "typeName", oldValue: "GLOBAL", newValue: "GLOBAL::System.String");
            var q27 = Ent("|Interface|I|0", field: "interfaces", oldValue: "", newValue: "IB");
            var q27Source = Ent("|Interface|I|0", field: "sourceCode", oldValue: "INTERFACE I INHERIT IA", newValue: "INTERFACE I INHERIT IA, IB");
            var q28 = Ent("|Class|C|0", field: "constraints", oldValue: "WHERE K IS NEW()", newValue: "WHERE K IS NEW(), WHERE T IS STRUCT");
            var q28Source = Ent("|Class|C|0", field: "sourceCode", oldValue: "CLASS C<K> WHERE K IS", newValue: "CLASS C<K> WHERE K IS NEW()");
            var local = Loc("C|Method|M|0|local|a|0", DiffRule.Value, "typeName", "List<INT>", "List<INT>[]");
            var localIsArray = Loc("C|Method|M|0|local|a|0", DiffRule.Value, "isArray", "false", "true");
            var notAPrefix = Ent("C|Field|f|0", field: "typeName", oldValue: "List<INT>", newValue: "IList<INT>>");

            var causes = Causes(old, F(), "", q22, q22Source, q23, q23Span, otherParameter, q24, q27, q27Source, q28, q28Source, local, localIsArray);

            Assert.Equal(new[]
            {
                "xsparser:Q22", "xsparser:Q22", "xsparser:Q23", "xsparser:Q23", "unattributed", "xsparser:Q24", "xsparser:Q27", "xsparser:Q27",
                "xsparser:Q28", "xsparser:Q28", "xsparser:Q23", "xsparser:Q23",
            }, causes);
            Assert.Equal("unattributed", Cause(old, F(), notAPrefix));
            // the base type (C514 INHERIT GLOBAL::System.Configuration.ApplicationSettingsBase)
            Assert.Equal("xsparser:Q24", Cause(old, F(), Ent("|Class|C|0", field: "baseTypeName", oldValue: "GLOBAL", newValue: "GLOBAL::System.Object")));
        }

        [Fact]
        public void Attribute_InlineCustomAttributes_NoLongerAttributes()
        {
            // an attribute the new side loses is a real deviation now (attribute lists are nodes)
            var old = F(E("Structure", "S", start: 0, stop: 100, endLine: 5), X("Field", "a", "S", 1, 1, 40, 10, 40, null, "[FieldOffset(0)]"),
                X("Field", "b", "S", 2, 2, 40, 45, 70));

            Assert.Equal("unattributed", Cause(old, F(), Ent("S|Field|a|0", field: "customAttributes", oldValue: "[FieldOffset(0)]", newValue: null)));
            Assert.Equal("unattributed", Cause(old, F(), Ent("S|Field|a|0", field: "xmlComments", oldValue: "<doc/>", newValue: null)));
        }

        // ---- more rules ----------------------------------------------------------------------------------------

        [Fact]
        public void Attribute_CustomAttributesWithLeadingTrivia_IsQ34()
        {
            var old = F(E("Class", "C", start: 0, stop: 300, endLine: 30), X("Method", "M", "C", 2, 4, 10, 20, 90, null, "/// <summary/>\r\n    [Obsolete]"),
                E("Method", "N", parent: "C", start: 100, stop: 150, startLine: 6, endLine: 9));
            var docComment = Ent("C|Method|M|0", field: "customAttributes", oldValue: "/// <summary/>\r\n    [Obsolete]", newValue: "[Obsolete]");
            var region = Ent("C|Method|M|0", field: "customAttributes", oldValue: "#region x\r\n// note\r\n/* c */ [A] [B]", newValue: "[A] [B]");
            var lostAttribute = Ent("C|Method|M|0", field: "customAttributes", oldValue: "/// x\r\n[A] [B]", newValue: "[B]");
            var code = Ent("C|Method|M|0", field: "customAttributes", oldValue: "x [A]", newValue: "[A]");

            Assert.Equal(new[] { "xsparser:Q34", "xsparser:Q34", "unattributed", "unattributed" }, Causes(old, F(), "", docComment, region, lostAttribute, code));
        }

        /// <summary>Two parts of a class spelled TestClass and TESTCLASS; <paramref name="partial"/> sets isPartial on both old parts.</summary>
        private static IdeFile PartialParts(bool partial, string memberParent)
        {
            var first = E("Class", "TestClass", start: 0, stop: 40, endLine: 3);
            var second = E("Class", "TESTCLASS", start: 50, stop: 90, startLine: 5, endLine: 8);
            first.IsPartial = partial;
            second.IsPartial = partial;
            return F(first, second, E("Destructor", ".dtor", parent: memberParent, start: 70, stop: 80, startLine: 6, endLine: 6));
        }

        [Fact]
        public void Attribute_PartialClassPartSpelledDifferently_IsQ41()
        {
            var old = PartialParts(true, "TestClass");
            var nu = PartialParts(true, "TESTCLASS");
            var causes = Causes(old, nu, "",
                Ent("TestClass|Destructor|.dtor|0", DiffRule.MissingInNew), Ent("TESTCLASS|Destructor|.dtor|0", DiffRule.ExtraInNew),
                Loc("TESTCLASS|Destructor|.dtor|0|local|x|0", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "xsparser:Q41", "xsparser:Q41", "xsparser:Q41" }, causes);

            // the old parent must be a partial type; a pair that is not Q41 falls through to the cascade rule
            // (the Missing entity has a new partner at its start)
            var notPartial = Causes(PartialParts(false, "TestClass"), PartialParts(false, "TESTCLASS"), "",
                Ent("TestClass|Destructor|.dtor|0", DiffRule.MissingInNew), Ent("TESTCLASS|Destructor|.dtor|0", DiffRule.ExtraInNew));
            Assert.Equal(new[] { "cascade", "cascade" }, notPartial);

            // names that differ only by case without a parent (global entities) are not Q41
            var globals = F(E("Method", "foo", start: 0, stop: 40, endLine: 3), E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));
            var globalsNew = F(E("Method", "FOO", start: 0, stop: 40, endLine: 3), E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));
            Assert.Equal(new[] { "cascade", "cascade" },
                Causes(globals, globalsNew, "", Ent("|Method|foo|0", DiffRule.MissingInNew), Ent("|Method|FOO|0", DiffRule.ExtraInNew)));

            // parent equal, the member name differs by case (even in a partial class) is not Q41
            var member = PartialParts(true, "TestClass");
            member.Entities.Add(E("Method", "foo", parent: "TestClass", start: 82, stop: 88, startLine: 7, endLine: 7));
            var memberNew = PartialParts(true, "TestClass");
            memberNew.Entities.Add(E("Method", "FOO", parent: "TestClass", start: 82, stop: 88, startLine: 7, endLine: 7));
            Assert.Equal(new[] { "cascade", "cascade" },
                Causes(member, memberNew, "", Ent("TestClass|Method|foo|0", DiffRule.MissingInNew), Ent("TestClass|Method|FOO|0", DiffRule.ExtraInNew)));
        }

        [Fact]
        public void Attribute_GenericExplicitInterfaceName_IsQ38()
        {
            var old = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Method", "IEnumerable", parent: "C", start: 20, stop: 60, startLine: 2, endLine: 5),
                E("Method", "Other", parent: "C", start: 70, stop: 90, startLine: 6, endLine: 8));
            var nu = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Method", "IEnumerable<T>.GetEnumerator", parent: "C", start: 20, stop: 60, startLine: 2, endLine: 5),
                E("Method", "IEnumerableX.Foo", parent: "C", start: 70, stop: 90, startLine: 6, endLine: 8));
            var causes = Causes(old, nu, "",
                Ent("C|Method|IEnumerable|0", DiffRule.MissingInNew), Ent("C|Method|IEnumerable<T>.GetEnumerator|0", DiffRule.ExtraInNew),
                Loc("C|Method|IEnumerable|0|local|e|0"), Loc("C|Method|IEnumerable<T>.GetEnumerator|0|local|e|0", DiffRule.ExtraInNew),
                Ent("C|Method|IEnumerableX.Foo|0", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "xsparser:Q38", "xsparser:Q38", "xsparser:Q38", "xsparser:Q38", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_NamelessParameter_IsQ39OrQ32()
        {
            var ellipsisFunction = E("Function", "Count", start: 0, stop: 40, endLine: 3);
            ellipsisFunction.Parameters.Add(new IdeParameter { Name = "n", Span = new IdeSpan { Start = 15, Stop = 22 } });
            ellipsisFunction.Parameters.Add(new IdeParameter { Name = null, Span = new IdeSpan { Start = 26, Stop = 24 } });
            var keywordFunction = E("Function", "WriteSorted", start: 50, stop: 90, startLine: 5, endLine: 8);
            keywordFunction.Parameters.Add(new IdeParameter { Name = "si", Span = new IdeSpan { Start = 62, Stop = 75 } });
            keywordFunction.Parameters.Add(new IdeParameter { Name = null, Span = new IdeSpan { Start = 77, Stop = 82 } });
            var old = F(ellipsisFunction, keywordFunction, E("Function", "G", start: 100, stop: 120, startLine: 10, endLine: 12));
            // the new side: the varargs parameter has no name, the keyword-named one has its name
            var newCount = E("Function", "Count", start: 0, stop: 40, endLine: 3);
            newCount.Parameters.Add(new IdeParameter { Name = "n" });
            newCount.Parameters.Add(new IdeParameter { Name = null });
            var newWriteSorted = E("Function", "WriteSorted", start: 50, stop: 90, startLine: 5, endLine: 8);
            newWriteSorted.Parameters.Add(new IdeParameter { Name = "si" });
            newWriteSorted.Parameters.Add(new IdeParameter { Name = "record" });
            var causes = Causes(old, F(newCount, newWriteSorted), "",
                Ent("|Function|Count|0", field: "typeName", oldValue: "USUAL", newValue: "INT"),
                Ent("|Function|Count|0", field: "parameters[1].span.stop", oldValue: "24", newValue: "28"),
                Ent("|Function|Count|0", field: "parameters[0].span.stop", oldValue: "22", newValue: "23"),
                Ent("|Function|WriteSorted|0", field: "parameters[1].name", oldValue: null, newValue: "record"),
                Ent("|Function|WriteSorted|0", field: "sourceCode", oldValue: "FUNCTION WriteSorted(si AS DbSortInfo ,", newValue: "FUNCTION WriteSorted(si AS DbSortInfo , record AS R)"),
                Ent("|Function|G|0", field: "typeName", oldValue: "USUAL", newValue: "INT"),
                // the calling convention behind a varargs parameter (_DLL FUNCTION wsprintf(..., ...) AS INT STRICT:...)
                Ent("|Function|Count|0", field: "callingConvention", oldValue: null, newValue: "Strict"));

            Assert.Equal(new[] { "xsparser:Q39", "xsparser:Q39", "unattributed", "xsparser:Q32", "xsparser:Q32", "unattributed", "xsparser:Q39" }, causes);
        }

        [Fact]
        public void Attribute_ConstraintTrailingBlank_IsQ40()
        {
            var old = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Method", "M", parent: "C", start: 20, stop: 60, startLine: 2, endLine: 5),
                E("Method", "N", parent: "C", start: 70, stop: 90, startLine: 6, endLine: 8));

            Assert.Equal("xsparser:Q40", Cause(old, F(), Ent("C|Method|M|0", field: "constraints", oldValue: "WHERE T IS NEW() ", newValue: "WHERE T IS NEW()")));
            Assert.Equal("unattributed", Cause(old, F(), Ent("C|Method|M|0", field: "constraints", oldValue: "WHERE T IS NEW() ", newValue: "WHERE T IS CLASS")));
        }

        [Fact]
        public void Attribute_LocalExpressionCutAtComparison_IsQ16()
        {
            var old = F(E("Function", "F", start: 0, stop: 300, endLine: 30), E("Function", "G", start: 400, stop: 450, startLine: 40, endLine: 42));
            var cut = Loc("|Function|F|0|local|a|0", DiffRule.Value, "expression", "IIF(n > 0", "IIF(n > 0, 1, 2)");
            var cutSpan = Loc("|Function|F|0|local|a|0", DiffRule.Value, "span.stop", "40", "47");
            var swallowed = Loc("|Function|F|0|local|b|0", DiffRule.Value, "expression", "iif(r < 0.0 , 1 , 0) as int", "iif(r < 0.0 , 1 , 0)");
            var swallowedType = Loc("|Function|F|0|local|b|0", DiffRule.Value, "typeName", "OBJECT", "int");
            var noComparison = Loc("|Function|F|0|local|c|0", DiffRule.Value, "expression", "Foo(x", "Foo(x, y)");

            Assert.Equal(new[] { "xsparser:Q16", "xsparser:Q16", "xsparser:Q16", "xsparser:Q16", "unattributed" },
                Causes(old, F(), "", cut, cutSpan, swallowed, swallowedType, noComparison));
        }

        [Fact]
        public void Attribute_EndBeforeContinuationAndNextXmlDoc_IsQ19()
        {
            // "PROPERTY P AS INT ;" CRLF "    GET 1 ;" CRLF CRLF "/// <summary/>" CRLF "PROPERTY Q AS INT GET 2" CRLF
            // offsets: P 0..29 ("1" at 29), ";" 31, CRLF 32/33, CRLF 34/35, "///" 36, Q at 52
            var source = "PROPERTY P AS INT ;\r\n    GET 1 ;\r\n\r\n/// <summary/>\r\nPROPERTY Q AS INT GET 2\r\n";
            var old = F(E("Property", "P", start: 0, stop: 29, startLine: 0, endLine: 1), E("Property", "Q", start: 52, stop: 74, startLine: 4, endLine: 4, xmlComments: "<summary/>"));
            var nu = F(E("Property", "P", start: 0, stop: 35, startLine: 0, endLine: 2), E("Property", "Q", start: 52, stop: 74, startLine: 4, endLine: 4));
            var stop = Ent("|Property|P|0", field: "span.stop", oldValue: "29", newValue: "35");
            var endLine = Ent("|Property|P|0", field: "span.endLine", oldValue: "1", newValue: "2");

            Assert.Equal(new[] { "xsparser:Q19", "xsparser:Q19" }, Causes(old, nu, source, stop, endLine));
            // a new end past the next entity's start is not the quirk
            var tooFar = F(E("Property", "P", start: 0, stop: 60, startLine: 0, endLine: 4), E("Property", "Q", start: 52, stop: 74, startLine: 4, endLine: 4));
            Assert.Equal("unattributed", Cause(old, tooFar, Ent("|Property|P|0", field: "span.stop", oldValue: "29", newValue: "60"), source));
            // the gap ends where the next entity's doc block starts (line 3, startOfXmlComments), not at its start; a new
            // end inside the doc block is not the quirk
            var documented = F(E("Property", "P", start: 0, stop: 29, startLine: 0, endLine: 1), E("Property", "Q", start: 52, stop: 74, startLine: 4, endLine: 4, xmlComments: "<summary/>"));
            documented.Entities[1].StartOfXmlComments = 3;
            var inDoc = F(E("Property", "P", start: 0, stop: 45, startLine: 0, endLine: 3), E("Property", "Q", start: 52, stop: 74, startLine: 4, endLine: 4));
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(documented, inDoc, source,
                Ent("|Property|P|0", field: "span.stop", oldValue: "29", newValue: "45"), Ent("|Property|P|0", field: "span.endLine", oldValue: "1", newValue: "3")));
            Assert.Equal(new[] { "xsparser:Q19", "xsparser:Q19" }, Causes(documented, nu, source,
                Ent("|Property|P|0", field: "span.stop", oldValue: "29", newValue: "35"), Ent("|Property|P|0", field: "span.endLine", oldValue: "1", newValue: "2")));
        }

        [Fact]
        public void Attribute_EndRunsOverMissingSuccessor_IsCascade()
        {
            var old = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Method", "M", parent: "C", start: 20, stop: 60, startLine: 2, endLine: 5),
                E("Field", "x", parent: "C", start: 70, stop: 90, startLine: 7, endLine: 7), E("Method", "N", parent: "C", start: 100, stop: 150, startLine: 9, endLine: 12),
                E("Method", "P", parent: "C", start: 160, stop: 200, startLine: 14, endLine: 16));
            var successorMissing = Ent("C|Field|x|0", DiffRule.MissingInNew, category: DiffCategory.Unsupported);
            var end = Ent("C|Method|M|0", field: "span.stop", oldValue: "60", newValue: "90");
            var otherEnd = Ent("C|Method|N|0", field: "span.stop", oldValue: "150", newValue: "155");
            // the END METHOD tokens the new side finds behind the missing successor
            var endTokens = Ent("C|Method|M|0", field: "blockTokens[1]", oldValue: null, newValue: "END@92");
            var otherTokens = Ent("C|Method|N|0", field: "blockTokens[1]", oldValue: null, newValue: "END@152");

            var causes = Causes(old, F(), "", successorMissing, end, otherEnd, endTokens, otherTokens);

            Assert.Equal(new[] { null, "cascade", "unattributed", "cascade", "unattributed" }, causes);
        }

        // ---- further rules -------------------------------------------------------------------------------

        private static IdeBlock Block(string keyword, int start, bool closed, params string[] children)
        {
            var b = new IdeBlock { Keyword = keyword, Token = new IdeToken { Type = keyword.ToUpperInvariant(), Start = start, Line = 1 }, Closed = closed };
            foreach (var c in children)
            {
                b.Children.Add(new IdeBlockChild { Keyword = c, Token = new IdeToken { Type = "END", Start = start + 20, Line = 3 } });
            }
            return b;
        }

        private static IdeDiff BlkValue(int start, string field, string? oldValue, string? newValue)
            => new IdeDiff { File = "a.prg", Area = IdeArea.Blocks, Category = DiffCategory.Mismatch, Key = "block|" + start, Rule = DiffRule.Value, Field = field, Old = oldValue, New = newValue, Line = 1 };

        [Fact]
        public void Attribute_AccessorLoneEnd_IsQ42()
        {
            var old = TwoFunctions();
            old.Blocks.Add(Block("Get", 10, false));
            old.Blocks.Add(Block("If", 50, false));
            var nu = F();
            nu.Blocks.Add(Block("Get", 10, true, "End"));
            nu.Blocks.Add(Block("If", 50, true, "End"));

            var causes = Causes(old, nu, "",
                BlkValue(10, "children[0]", null, "End"), BlkValue(10, "closed", "false", "true"),
                BlkValue(50, "children[0]", null, "End"), BlkValue(10, "children[0]", null, "Else"));

            // only accessor blocks (GET, SET, ADD, REMOVE, INIT) and only the lone End child
            Assert.Equal(new[] { "xsparser:Q42", "xsparser:Q42", "unattributed", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_GlobalConstFirstDeclarator_IsQ43()
        {
            var old = F(E("VOGlobal", "ggg", start: 0, stop: 20), E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));
            const string source = "GLOBAL CONST ggg := 1 AS INT\r\n";

            Assert.Equal("xsparser:Q43", Cause(old, F(), Ent("|VOGlobal|ggg|0", field: "modifiers", oldValue: "Public", newValue: "Const, Public"), source));
            Assert.Equal("unattributed", Cause(old, F(), Ent("|VOGlobal|ggg|0", field: "modifiers", oldValue: "Public", newValue: "Const, Static"), source));
            Assert.Equal("unattributed", Cause(old, F(), Ent("|VOGlobal|ggg|0", field: "modifiers", oldValue: "Const, Public", newValue: "Public"), source));
            // the old line must be a GLOBAL CONST line; a plain GLOBAL that the new side makes Const is not Q43
            Assert.Equal("unattributed", Cause(old, F(), Ent("|VOGlobal|ggg|0", field: "modifiers", oldValue: "Public", newValue: "Const, Public"),
                "GLOBAL ggg := 1 AS INT\r\n"));
        }

        [Fact]
        public void Attribute_VoDllEntryPoint_IsQ44()
        {
            var old = F(E("VODLL", "SetJob", start: 0, stop: 60), E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));

            Assert.Equal("xsparser:Q44", Cause(old, F(), Ent("|VODLL|SetJob|0", field: "sourceCode",
                oldValue: "_DLL FUNC SetJob(h AS PTR) AS LOGIC PASCAL:WINSPOOL.DRV", newValue: "_DLL FUNC SetJob(h AS PTR) AS LOGIC PASCAL:WINSPOOL.DRV.SetJobA")));
            Assert.Equal("xsparser:Q44", Cause(old, F(), Ent("|VODLL|SetJob|0", field: "sourceCode",
                oldValue: "_DLL FUNC SetJob() AS LOGIC PASCAL:KERNEL32", newValue: "_DLL FUNC SetJob() AS LOGIC PASCAL:KERNEL32.123")));
            Assert.Equal("unattributed", Cause(old, F(), Ent("|VODLL|SetJob|0", field: "sourceCode",
                oldValue: "_DLL FUNC SetJob(h", newValue: "_DLL FUNC SetJob(h IS T) AS LOGIC PASCAL:W.S")));
        }

        [Fact]
        public void Attribute_VoStructNamespaceLost_IsQ46()
        {
            // BEGIN NAMESPACE Ns / VOSTRUCT A / MEMBER x / VOSTRUCT B / MEMBER y / FUNCTION G (B follows the END-less A)
            var old = F(E("Namespace", "Ns", start: 0, stop: 300, endLine: 30), E("VOStruct", "A", start: 20, stop: 60, startLine: 1, endLine: 3),
                E("Field", "x", parent: "A", start: 40, stop: 50, startLine: 2, endLine: 2), E("VOStruct", "B", start: 70, stop: 110, startLine: 4, endLine: 6),
                E("Field", "y", parent: "B", start: 90, stop: 100, startLine: 5, endLine: 5), E("Function", "G", start: 120, stop: 150, startLine: 7, endLine: 8),
                E("VOStruct", "C", start: 160, stop: 190, startLine: 9, endLine: 10));

            Assert.Equal("xsparser:Q46", Cause(old, F(), Ent("|VOStruct|B|0", field: "namespace", oldValue: null, newValue: "Ns")));
            // a VOSTRUCT behind a function, or a namespace the file does not have
            Assert.Equal("unattributed", Cause(old, F(), Ent("|VOStruct|C|0", field: "namespace", oldValue: null, newValue: "Ns")));
            Assert.Equal("unattributed", Cause(old, F(), Ent("|VOStruct|B|0", field: "namespace", oldValue: null, newValue: "Other")));
        }

        [Fact]
        public void Attribute_MemberLineField_IsQ48()
        {
            // CLASS C / METHOD M / STATIC n AS LONG (a static local, a field for XsParser) / RETURN / METHOD N
            var old = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Method", "M", parent: "C", start: 20, stop: 30, startLine: 2, endLine: 2),
                E("Field", "n", parent: "C", start: 40, stop: 55, startLine: 3, endLine: 3), E("Method", "N", parent: "C", start: 100, stop: 150, startLine: 6, endLine: 8),
                E("Field", "z", parent: "C", start: 200, stop: 210, startLine: 10, endLine: 10));
            var nu = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Method", "M", parent: "C", start: 20, stop: 90, startLine: 2, endLine: 4),
                E("Method", "N", parent: "C", start: 100, stop: 150, startLine: 6, endLine: 8));
            // the old field's source line (0-based line 3 for n, 10 for z) is what Q48 checks
            var source = string.Concat(Enumerable.Repeat("\r\n", 3)) + "    STATIC n AS LONG\r\n" + string.Concat(Enumerable.Repeat("\r\n", 6)) + "    STATIC z AS LONG\r\n";
            var causes = Causes(old, nu, source,
                Ent("C|Field|n|0", DiffRule.MissingInNew), Ent("C|Method|M|0", field: "span.stop", oldValue: "30", newValue: "90"),
                Ent("C|Method|M|0", field: "blockTokens[1]", oldValue: null, newValue: "END@85"), Loc("C|Method|M|0|local|n|0", DiffRule.ExtraInNew),
                Ent("C|Field|z|0", DiffRule.MissingInNew), Ent("C|Method|N|0", field: "span.stop", oldValue: "150", newValue: "160"));

            // z lies inside no new member; N's end runs over the missing z, not over a Q48 field (the cascade rule)
            Assert.Equal(new[] { "xsparser:Q48", "xsparser:Q48", "xsparser:Q48", "xsparser:Q48", "unattributed", "cascade" }, causes);
        }

        [Theory]
        [InlineData("    STATIC n AS LONG", true)]
        [InlineData("    static n", true)]
        [InlineData("    STATIC z := 1 // a comment as text", true)]
        // without memvars (the runner's options) PRIVATE/PUBLIC name lines in a type member body are fields on
        // both sides, so a swallowed one is no Q48 any more
        [InlineData("    PUBLIC aDest(2,2)", false)]
        [InlineData("    PRIVATE a, b", false)]
        [InlineData("    PRIVATE x := 1 // a comment as text", false)]
        [InlineData("    public y", false)]
        [InlineData("    EXPORT n AS INT", false)]
        [InlineData("    PRIVATE STATIC n AS INT", false)]
        [InlineData("    PRIVATE n AS INT", false)]
        [InlineData("    PUBLIC x := 1 AS INT", false)]
        [InlineData("    PUBLIC x IS Foo", false)]
        [InlineData("    PUBLIC x[3] IS Foo", false)]
        [InlineData("    PRIVATE INITONLY n AS INT", false)]
        [InlineData("    LOCAL n AS INT", false)]
        public void Attribute_MemberLineField_RequiresAdapterStatementLine(string fieldLine, bool isQ48)
        {
            // CLASS C / METHOD M / <field line> / RETURN: the new method M swallows the field line XsParser took as a field
            var old = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Method", "M", parent: "C", start: 20, stop: 30, startLine: 2, endLine: 2),
                E("Field", "n", parent: "C", start: 40, stop: 55, startLine: 3, endLine: 3), E("Method", "N", parent: "C", start: 100, stop: 150, startLine: 6, endLine: 8));
            var nu = F(E("Class", "C", start: 0, stop: 300, endLine: 30), E("Method", "M", parent: "C", start: 20, stop: 90, startLine: 2, endLine: 4),
                E("Method", "N", parent: "C", start: 100, stop: 150, startLine: 6, endLine: 8));
            var source = "\r\n\r\n\r\n" + fieldLine + "\r\n";
            var causes = Causes(old, nu, source,
                Ent("C|Field|n|0", DiffRule.MissingInNew), Ent("C|Method|M|0", field: "span.stop", oldValue: "30", newValue: "90"),
                Ent("C|Method|M|0", field: "blockTokens[1]", oldValue: null, newValue: "END@85"), Loc("C|Method|M|0|local|n|0", DiffRule.ExtraInNew));

            // a field the adapter would not keep as a statement is a real class variable the body swallowed: no Q48 for the field,
            // the end of M (cascade over the missing field) or its local
            var expected = isQ48
                ? new[] { "xsparser:Q48", "xsparser:Q48", "xsparser:Q48", "xsparser:Q48" }
                : new[] { "unattributed", "cascade", "cascade", "unattributed" };
            Assert.Equal(expected, causes);
        }

        [Fact]
        public void Attribute_ParameterTypeIsClause_IsQ49()
        {
            var oldFunction = E("VODLL", "PtInRect", start: 0, stop: 60, sourceCode: "_DLL FUNCTION PtInRect( lprc AS _winRECT, pt IS _winPOINT");
            oldFunction.Parameters.Add(new IdeParameter { Name = "lprc", TypeName = "_winRECT" });
            oldFunction.Parameters.Add(new IdeParameter { Name = "pt", TypeName = "USUAL" });
            var old = F(oldFunction, E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));
            var newFunction = E("VODLL", "PtInRect", start: 0, stop: 60,
                sourceCode: "_DLL FUNCTION PtInRect( lprc AS _winRECT, pt IS _winPOINT) AS LOGIC PASCAL:USER32.PtInRect");
            newFunction.Parameters.Add(new IdeParameter { Name = "lprc", TypeName = "_winRECT" });
            newFunction.Parameters.Add(new IdeParameter { Name = "pt", TypeName = "_winPOINT" });
            newFunction.Parameters.Add(new IdeParameter { Name = "x", TypeName = "INT" });
            var nu = F(newFunction, E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));

            var causes = Causes(old, nu, "",
                Ent("|VODLL|PtInRect|0", field: "typeName", oldValue: "USUAL", newValue: "LOGIC"),
                Ent("|VODLL|PtInRect|0", field: "callingConvention", oldValue: null, newValue: "Pascal"),
                Ent("|VODLL|PtInRect|0", field: "parameters[1].typeName", oldValue: "USUAL", newValue: "_winPOINT"),
                Ent("|VODLL|PtInRect|0", field: "parameters[2]", oldValue: null, newValue: "x"),
                Ent("|VODLL|PtInRect|0", field: "parameters[0].span.stop", oldValue: "20", newValue: "21"),
                Ent("|Function|G|0", field: "typeName", oldValue: "USUAL", newValue: "INT"));

            Assert.Equal(new[] { "xsparser:Q49", "xsparser:Q49", "xsparser:Q49", "xsparser:Q49", "unattributed", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_InitializerCutAtIs_IsQ50()
        {
            // the old element's line holds "<value> IS <type>" (Attribute_InitializerCutAtIs_NeedsTheSourceLine)
            var source = Lines("GLOBAL dw2 := 512 IS DWORD", "", "", "FUNCTION F()", "    LOCAL t := SELF IS CdxTagList", "    LOCAL u := a IS b + 1");
            var old = F(E("VOGlobal", "dw2", start: 0, stop: 20), E("Function", "F", start: 30, stop: 90, startLine: 3, endLine: 6),
                E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("t", 4), L("u", 5) };
            var causes = Causes(old, F(), source,
                Ent("|VOGlobal|dw2|0", field: "value", oldValue: "512", newValue: "512 IS DWORD"),
                Ent("|VOGlobal|dw2|0", field: "typeName", oldValue: "DWORD", newValue: "USUAL"),
                Loc("|Function|F|0|local|t|0", DiffRule.Value, "expression", "SELF", "SELF IS CdxTagList"),
                Loc("|Function|F|0|local|t|0", DiffRule.Value, "span.stop", "40", "53"),
                Loc("|Function|F|0|local|u|0", DiffRule.Value, "expression", "a", "a IS b + 1"));

            Assert.Equal(new[] { "xsparser:Q50", "xsparser:Q50", "xsparser:Q50", "xsparser:Q50", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_EndColumnOfMultiLineToken_IsQ51()
        {
            // DEFINE A := 1 /* comment over two lines */ (stop and end line agree, the old column is the token's start + length,
            // beyond the end line); line 1 is 16 characters with its CRLF, line 2 31
            var source = "DEFINE A := 1 /* comment over\r\n  two lines */\r\nDEFINE B := 2 // a comment xx\r\nFUNCTION G()\r\nRETURN\r\n";
            var old = F(X("VODefine", "A", null, 0, 1, 40, 0, 44), X("VODefine", "B", null, 2, 2, 20, 45, 74), X("Function", "G", null, 3, 4, 6, 75, 96));
            var nu = F(X("VODefine", "A", null, 0, 1, 13, 0, 44), X("VODefine", "B", null, 2, 2, 15, 45, 74), X("Function", "G", null, 3, 4, 6, 75, 96));

            Assert.Equal(new[] { "xsparser:Q51", "unattributed" }, Causes(old, nu, source,
                Ent("|VODefine|A|0", field: "span.endColumn", oldValue: "40", newValue: "13"),
                // Old > New, but the old column fits the end line (no multi-line token): a new-side undershoot
                Ent("|VODefine|B|0", field: "span.endColumn", oldValue: "20", newValue: "15")));
        }

        [Fact]
        public void Attribute_LastTypeToEof_IsQ5()
        {
            // "VOSTRUCT P" CRLF "MEMBER x AS INT" CRLF CRLF "FUNCTION G()" CRLF "RETURN" CRLF: XsParser extends the last
            // type of the file (a one-line VOSTRUCT) to the end of the file, over the function behind it
            var source = "VOSTRUCT P\r\nMEMBER x AS INT\r\n\r\nFUNCTION G()\r\nRETURN\r\n";
            var old = F(X("VOStruct", "P", null, 0, 6, 0, 0, 51), X("Field", "x", "P", 1, 1, 14, 12, 26), X("Function", "G", null, 3, 4, 5, 31, 50));

            // (the new end lies at or after the start of the last old member, Attribute_LastTypeToEof_NewEndNotBeforeLastChild)
            Assert.Equal("xsparser:Q5", Cause(old, F(X("VOStruct", "P", null, 0, 1, 15, 0, 26)), Ent("|VOStruct|P|0", field: "span.endLine", oldValue: "6", newValue: "1"), source));

            // a class closed by END CLASS as the file's last token is not the quirk, whatever the new side says
            var classSource = "CLASS K\r\nEXPORT x AS INT\r\nEND CLASS\r\n";
            var classFile = F(X("Class", "K", null, 0, 2, 9, 0, 34, null, null, "CLASS", "END", "CLASS"), X("Field", "x", "K", 1, 1, 15, 9, 23));
            Assert.Equal("unattributed", Cause(classFile, F(), Ent("|Class|K|0", field: "span.endLine", oldValue: "2", newValue: "1"), classSource));
        }

        [Fact]
        public void Attribute_NextIsUsing_IsQ14a()
        {
            // a DEFINE in front of a USING keeps its header range in XsParser (USING is added without WithEnd)
            var old = F(X("VODefine", "D", null, 0, 0, 41, 0, 41), X("Using", "System.Reflection", null, 2, 2, 22, 50, 72),
                X("Function", "G", null, 4, 6, 3, 80, 120));

            Assert.Equal("xsparser:Q14a", Cause(old, F(), Ent("|VODefine|D|0", field: "span.stop", oldValue: "41", newValue: "83")));
            Assert.Equal("unattributed", Cause(old, F(), Ent("|Using|System.Reflection|0", field: "span.stop", oldValue: "72", newValue: "74")));
        }

        // ---- more rules, continued -------------------------------------------------------------------------------

        /// <summary>A block with its token type, start and 0-based line; children as (keyword, start, line).</summary>
        private static IdeBlock B(string keyword, string type, int start, int line, bool closed, params (string Keyword, int Start, int Line)[] children)
        {
            var b = new IdeBlock { Keyword = keyword, Token = new IdeToken { Type = type, Start = start, Line = line }, Closed = closed };
            foreach (var c in children)
            {
                b.Children.Add(new IdeBlockChild { Keyword = c.Keyword, Token = new IdeToken { Type = c.Keyword.ToUpperInvariant(), Start = c.Start, Line = c.Line } });
            }
            return b;
        }

        /// <summary>A local starting on the 0-based <paramref name="line"/> at <paramref name="start"/>.</summary>
        private static IdeLocal L(string name, int line, int start = 0, string? typeName = null)
            => new IdeLocal { Name = name, TypeName = typeName, Span = new IdeSpan { StartLine = line, EndLine = line, Start = start, Stop = start + 5 } };

        private static string Lines(params string[] lines) => string.Concat(lines.Select(l => l + "\r\n"));

        /// <summary>S1: a quirk inside an active #if region is the quirk; if-region only takes what no quirk explains.</summary>
        [Fact]
        public void Attribute_QuirkInsideActiveRegion_IsTheQuirk()
        {
            var source = Lines("#ifndef OI130_UNDEFINED", "CLASS C", "    PROPERTY P AS INT", "        GET", "            RETURN 1",
                "        END", "    END", "END CLASS", "#endif");
            var old = F(E("Class", "C", startLine: 1, endLine: 7, start: 24, stop: 140));
            old.Blocks.Add(B("Get", "GET", 60, 3, false));
            var nu = F(E("Class", "C", startLine: 1, endLine: 7, start: 24, stop: 140));
            nu.Blocks.Add(B("Get", "GET", 60, 3, true, ("End", 100, 5)));

            var causes = Causes(old, nu, source,
                new IdeDiff { File = "a.prg", Area = IdeArea.Blocks, Category = DiffCategory.Mismatch, Key = "block|60", Rule = DiffRule.Value, Field = "children[0]", New = "End", Line = 4 },
                new IdeDiff { File = "a.prg", Area = IdeArea.Blocks, Category = DiffCategory.Mismatch, Key = "block|60", Rule = DiffRule.Value, Field = "closed", Old = "false", New = "true", Line = 4 });

            Assert.Equal(new[] { "xsparser:Q42", "xsparser:Q42" }, causes);
        }

        /// <summary>Q42 widened: the new END block token of a property closed by a lone END, which XsParser does not see.</summary>
        [Fact]
        public void Attribute_PropertyLoneEndToken_IsQ42()
        {
            var source = Lines("CLASS C", "    PROPERTY P AS INT", "        GET", "            RETURN 1", "        END", "    END", "    PROPERTY Q AS INT",
                "        GET", "            RETURN 1", "        END", "    END PROPERTY", "END CLASS");
            IdeEntity Prop(string name, int line, params (string Type, int Line)[] tokens)
            {
                var e = E("Property", name, parent: "C", startLine: line, endLine: line + 4);
                e.BlockTokens.AddRange(tokens.Select(t => new IdeToken { Type = t.Type, Start = t.Line * 10, Line = t.Line }));
                return e;
            }
            var old = F(E("Class", "C", endLine: 11), Prop("P", 1, ("PROPERTY", 1)), Prop("Q", 6, ("PROPERTY", 6)));
            var nu = F(E("Class", "C", endLine: 11), Prop("P", 1, ("PROPERTY", 1), ("END", 5)), Prop("Q", 6, ("PROPERTY", 6), ("END", 10)));

            var causes = Causes(old, nu, source,
                Ent("C|Property|P|0", field: "blockTokens[1]", newValue: "END@50", line: 2),
                Ent("C|Property|Q|0", field: "blockTokens[1]", newValue: "END@100", line: 7));

            // Q: END PROPERTY is no lone END (XsParser would see it; the diff has another cause)
            Assert.Equal("xsparser:Q42", causes[0]);
            Assert.NotEqual("xsparser:Q42", causes[1]);
        }

        /// <summary>Three TRY/CATCH e blocks in FUNCTION F; the old blocks pass sees every CATCH.</summary>
        private static (IdeFile Old, IdeFile New, string Source) ThreeCatches(string thirdLine = "    CATCH e AS Exception")
        {
            var source = Lines("FUNCTION F()", "    TRY", "    CATCH e AS Exception", "    END TRY", "    TRY", "    CATCH e AS Exception",
                "    END TRY", "    TRY", thirdLine, "    END TRY", "    TRY", "    CATCH e AS Exception", "    END TRY");
            var old = F(E("Function", "F", startLine: 0, endLine: 12, start: 0, stop: 400));
            var nu = F(E("Function", "F", startLine: 0, endLine: 12, start: 0, stop: 400));
            old.Blocks.Add(B("Try", "TRY", 10, 1, true, ("Catch", 20, 2)));
            old.Blocks.Add(B("Try", "TRY", 50, 4, true, ("Catch", 60, 5)));
            old.Blocks.Add(B("Try", "TRY", 150, 10, true, ("Catch", 160, 11)));
            return (old, nu, source);
        }

        /// <summary>S2: the locals behind a Q53 local XsParser misses shift by one occurrence; they get Q53 too.</summary>
        [Fact]
        public void Attribute_OccurrenceShiftBehindQ53_IsQ53()
        {
            var (old, nu, source) = ThreeCatches();
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 2), L("e", 11) };
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 2), L("e", 5), L("e", 11) };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source,
                Loc(owner + "e|1", DiffRule.Value, "span.startLine", "11", "5"), Loc(owner + "e|2", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "xsparser:Q53", "xsparser:Q53" }, causes);
        }

        /// <summary>S2: the occurrence shift with the owner's Q17 prefix shift (old lines one late).</summary>
        [Fact]
        public void Attribute_OccurrenceShiftWithQ17Prefix_IsQ53()
        {
            var source = Lines("[A];", "[B]", "CLASS Foo", "    METHOD M()", "        TRY", "        CATCH e AS Exception", "        TRY",
                "        CATCH e AS Exception", "        TRY", "        CATCH e AS Exception", "END CLASS");
            IdeFile Entities() => F(E("Attribute", "A", start: 0, stop: 20, endLine: 1, sourceCode: "[A];\r\n[B]"),
                E("Class", "Foo", start: 22, stop: 300, startLine: 2, endLine: 10, sourceCode: "CLASS Foo"),
                E("Method", "M", parent: "Foo", start: 40, stop: 280, startLine: 3, endLine: 9));
            var old = Entities();
            var nu = Entities();
            old.Blocks.Add(B("Try", "TRY", 50, 4, true, ("Catch", 60, 5)));
            old.Blocks.Add(B("Try", "TRY", 90, 6, true, ("Catch", 100, 7)));
            old.Blocks.Add(B("Try", "TRY", 130, 8, true, ("Catch", 140, 9)));
            old.LocalsByEntity["Foo|Method|M|0"] = new List<IdeLocal> { L("e", 6), L("e", 10) };
            nu.LocalsByEntity["Foo|Method|M|0"] = new List<IdeLocal> { L("e", 5), L("e", 7), L("e", 9) };
            const string owner = "Foo|Method|M|0|local|";

            var causes = Causes(old, nu, source,
                Loc(owner + "e|0", DiffRule.Value, "span.startLine", "6", "5"),
                Loc(owner + "e|1", DiffRule.Value, "span.startLine", "10", "7"), Loc(owner + "e|2", DiffRule.ExtraInNew));

            // e|0 is the plain Q17 shift; e|1 and e|2 are the occurrence shift of the missed CATCH e on line 7
            Assert.Equal(new[] { "xsparser:Q17", "xsparser:Q53", "xsparser:Q53" }, causes);
        }

        /// <summary>S2: two one-sided locals of different causes; the shifted diffs get neither.</summary>
        [Fact]
        public void Attribute_OccurrenceShiftTwoRoots_IsNotAttributed()
        {
            var (old, nu, source) = ThreeCatches("    BEGIN USING VAR e := Res{}");
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 2), L("e", 11) };
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 2), L("e", 5), L("e", 8), L("e", 11) };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source,
                Loc(owner + "e|1", DiffRule.Value, "span.startLine", "11", "5"), Loc(owner + "e|2", DiffRule.ExtraInNew),
                Loc(owner + "e|3", DiffRule.ExtraInNew));

            // e|2 (line 8, BEGIN USING) is Q55 on its own; the shift has the roots Q53 (line 5) and Q55 (line 8)
            Assert.Equal(new[] { "unattributed", "xsparser:Q55", "unattributed" }, causes);
        }

        /// <summary>S2: a one-sided local no rule explains; the shifted diffs stay unattributed.</summary>
        [Fact]
        public void Attribute_OccurrenceShiftUnexplainedRoot_StaysUnattributed()
        {
            var (old, nu, source) = ThreeCatches();
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 2), L("e", 11) };
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 2), L("e", 3), L("e", 11) };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source,
                Loc(owner + "e|1", DiffRule.Value, "span.startLine", "11", "3"), Loc(owner + "e|2", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "unattributed", "unattributed" }, causes);
        }

        /// <summary>Q53 widened: a STATIC LOCAL on the line behind ELSEIF or ELSE (ParseStatement without the modifiers).</summary>
        [Fact]
        public void Attribute_StaticLocalBehindMiddleKeyword_IsQ53()
        {
            var source = Lines("FUNCTION F(n AS INT)", "    IF n > 1", "        n := 2", "    ELSEIF n > 0", "        STATIC LOCAL c AS INT",
                "    ELSE", "        STATIC LOCAL d AS INT", "        n := 3", "        STATIC LOCAL g AS INT", "    ENDIF");
            var old = F(E("Function", "F", startLine: 0, endLine: 9, start: 0, stop: 200));
            var nu = F(E("Function", "F", startLine: 0, endLine: 9, start: 0, stop: 200));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("c", 4), L("d", 6), L("g", 8) };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "c|0", DiffRule.ExtraInNew), Loc(owner + "d|0", DiffRule.ExtraInNew),
                Loc(owner + "g|0", DiffRule.ExtraInNew));

            // g: behind an ordinary statement the main loop reads the modifiers, so XsParser declares it: not this mechanism
            Assert.Equal(new[] { "xsparser:Q53", "xsparser:Q53", "unattributed" }, causes);
        }

        /// <summary>Q83: the children an IF loses behind a LOCAL FUNCTION inside it (XsParser clears its block stack).</summary>
        [Fact]
        public void Attribute_BlockAroundLocalFunction_IsQ83()
        {
            IdeFile File(params IdeBlock[] blocks)
            {
                var f = F(E("Function", "F", startLine: 0, endLine: 10, start: 0, stop: 300), E("LocalFunc", "G", startLine: 3, endLine: 5, start: 80, stop: 140));
                f.Blocks.AddRange(blocks);
                return f;
            }
            var old = File(B("If", "IF", 50, 2, false));
            var nu = File(B("If", "IF", 50, 2, true, ("Else", 160, 7), ("Endif", 200, 9)));

            var causes = Causes(old, nu, "", BlkValue(50, "children[0]", null, "Else"), BlkValue(50, "children[1]", null, "Endif"),
                BlkValue(50, "closed", "false", "true"));

            Assert.Equal(new[] { "xsparser:Q83", "xsparser:Q83", "xsparser:Q83" }, causes);
        }

        /// <summary>Q83: the CATCH local of a TRY around a LOCAL FUNCTION (the locals pass clears its block stack too).</summary>
        [Fact]
        public void Attribute_CatchLocalBehindLocalFunction_IsQ83()
        {
            var source = Lines("FUNCTION F()", "    TRY", "        LOCAL FUNCTION G() AS VOID", "        END FUNCTION", "    CATCH e AS Exception",
                "    END TRY", "    TRY", "    CATCH x AS Exception", "    END TRY");
            IdeFile File(bool oldSide)
            {
                var f = F(E("Function", "F", startLine: 0, endLine: 8, start: 0, stop: 300), E("LocalFunc", "G", startLine: 2, endLine: 3, start: 30, stop: 80));
                // the old blocks pass loses the first TRY's children at the local function as well (Q83)
                f.Blocks.Add(oldSide ? B("Try", "TRY", 20, 1, false) : B("Try", "TRY", 20, 1, true, ("Catch", 90, 4), ("End Try", 120, 5)));
                f.Blocks.Add(B("Try", "TRY", 140, 6, true, ("Catch", 150, 7), ("End Try", 180, 8)));
                return f;
            }
            var old = File(true);
            var nu = File(false);
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 4), L("x", 7) };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "e|0", DiffRule.ExtraInNew), Loc(owner + "x|0", DiffRule.ExtraInNew));

            // x: its TRY holds no local function (and the old blocks have its Catch child, so Q53 takes it)
            Assert.Equal(new[] { "xsparser:Q83", "xsparser:Q53" }, causes);
        }

        /// <summary>Q83: a local function behind the block's end does not explain the block's children.</summary>
        [Fact]
        public void Attribute_BlockWithLocalFunctionAfterItsEnd_IsNotQ83()
        {
            IdeFile File(params IdeBlock[] blocks)
            {
                var f = F(E("Function", "F", startLine: 0, endLine: 10, start: 0, stop: 300), E("LocalFunc", "G", startLine: 6, endLine: 8, start: 150, stop: 220));
                f.Blocks.AddRange(blocks);
                return f;
            }
            var old = File(B("If", "IF", 50, 2, false));
            var nu = File(B("If", "IF", 50, 2, true, ("Endif", 100, 4)));

            Assert.Equal("unattributed", Cause(old, nu, BlkValue(50, "children[0]", null, "Endif")));
        }

        /// <summary>Q14c widened: the LOOP of a FOR LOCAL (no block in XsParser) is a child of the enclosing DO WHILE.</summary>
        [Fact]
        public void Attribute_LoopOfForDeclaration_IsQ14c()
        {
            var (old, nu, source) = DoWhileAroundFor("        FOR LOCAL i := 1 AS INT UPTO n");

            var causes = Causes(old, nu, source, BlkValue(20, "children[1].keyword", "Loop", "Enddo"), BlkValue(20, "children[2]", "Enddo", null));

            Assert.Equal(new[] { "xsparser:Q14c", "xsparser:Q14c" }, causes);
        }

        /// <summary>Q14c widened: a plain FOR opens a block in XsParser, so an extra old LOOP inside it is not Q14c.</summary>
        [Fact]
        public void Attribute_LoopOfPlainFor_IsNotQ14c()
        {
            var (old, nu, source) = DoWhileAroundFor("        FOR i := 1 UPTO n");

            var causes = Causes(old, nu, source, BlkValue(20, "children[1].keyword", "Loop", "Enddo"), BlkValue(20, "children[2]", "Enddo", null));

            Assert.Equal(new[] { "unattributed", "unattributed" }, causes);
        }

        /// <summary>A DO WHILE around a FOR (line 2: <paramref name="forLine"/>) with a LOOP that the old DO WHILE has as its child.</summary>
        private static (IdeFile Old, IdeFile New, string Source) DoWhileAroundFor(string forLine)
        {
            var source = Lines("FUNCTION F(n AS INT)", "    DO WHILE n > 0", forLine, "            IF i == 2", "                LOOP", "            ENDIF",
                "        NEXT", "    ENDDO");
            var old = F(E("Function", "F", startLine: 0, endLine: 7, start: 0, stop: 300));
            old.Blocks.Add(B("Do While", "DO", 20, 1, true, ("Do While", 20, 1), ("Loop", 100, 4), ("Enddo", 260, 7)));
            var nu = F(E("Function", "F", startLine: 0, endLine: 7, start: 0, stop: 300));
            nu.Blocks.Add(B("Do While", "DO", 20, 1, true, ("Do While", 20, 1), ("Enddo", 260, 7)));
            nu.Blocks.Add(B("For", "FOR", 40, 2, true, ("Loop", 100, 4), ("Next", 150, 6)));
            return (old, nu, source);
        }

        /// <summary>Q84: an old local in code the file's preprocessor excludes (ParseLocals lexes the member alone).</summary>
        [Fact]
        public void Attribute_LocalInExcludedCode_IsQ84()
        {
            var source = Lines("#ifndef OI130_UNDEFINED", "FUNCTION A() AS INT", "    LOCAL n AS INT", "    RETURN n", "#else",
                "FUNCTION B() AS INT", "    LOCAL c AS STRING", "    RETURN 0", "#endif");
            var old = F(E("Function", "A", startLine: 1, endLine: 8, start: 25, stop: 200));
            old.LocalsByEntity["|Function|A|0"] = new List<IdeLocal> { L("n", 2), L("c", 6) };
            var nu = F(E("Function", "A", startLine: 1, endLine: 3, start: 25, stop: 80));
            nu.LocalsByEntity["|Function|A|0"] = new List<IdeLocal> { L("n", 2) };

            Assert.Equal("xsparser:Q84", Cause(old, nu, Loc("|Function|A|0|local|c|0", line: 7), source));
        }

        /// <summary>Q84: a missing old local in active code is not Q84.</summary>
        [Fact]
        public void Attribute_LocalInActiveCodeMissing_IsNotQ84()
        {
            var source = Lines("FUNCTION A() AS INT", "    LOCAL n AS INT", "    LOCAL c AS STRING", "    RETURN n");
            var old = F(E("Function", "A", startLine: 0, endLine: 3, start: 0, stop: 80));
            old.LocalsByEntity["|Function|A|0"] = new List<IdeLocal> { L("n", 1), L("c", 2) };
            var nu = F(E("Function", "A", startLine: 0, endLine: 3, start: 0, stop: 80));
            nu.LocalsByEntity["|Function|A|0"] = new List<IdeLocal> { L("n", 1) };

            Assert.Equal("unattributed", Cause(old, nu, Loc("|Function|A|0|local|c|0", line: 3), source));
        }

        /// <summary>
        /// The span end diffs of member <paramref name="name"/> (kind <paramref name="kind"/>, parent C) whose new end is the end of
        /// <paramref name="newEnd"/> and whose old end the end of <paramref name="oldEnd"/> in <paramref name="source"/>.
        /// </summary>
        private static string?[] SpanEndCauses(string source, string kind, string name, string newEnd, string oldEnd)
        {
            int newStop = source.IndexOf(newEnd, StringComparison.Ordinal) + newEnd.Length - 1;
            int oldStop = source.IndexOf(oldEnd, StringComparison.Ordinal) + oldEnd.Length - 1;
            int LineOf(int offset) => source.Substring(0, offset).Count(c => c == '\n');
            int start = source.IndexOf(name, StringComparison.Ordinal);
            // a member behind it, so that the member is not the last entity (Q3/Q12)
            int next = source.IndexOf("METHOD B", StringComparison.Ordinal);
            IdeEntity Next() => E("Method", "B", parent: "C", startLine: LineOf(next), endLine: LineOf(next), start: next, stop: next + 10);
            var old = F(E("Class", "C", endLine: 20, stop: source.Length - 1), E(kind, name, parent: "C", startLine: LineOf(start), endLine: LineOf(oldStop), start: start, stop: oldStop), Next());
            var nu = F(E("Class", "C", endLine: 20, stop: source.Length - 1), E(kind, name, parent: "C", startLine: LineOf(start), endLine: LineOf(newStop), start: start, stop: newStop), Next());
            var key = "C|" + kind + "|" + name + "|0";
            return Causes(old, nu, source,
                Ent(key, field: "span.stop", oldValue: oldStop.ToString(), newValue: newStop.ToString(), line: LineOf(start) + 1),
                Ent(key, field: "span.endLine", oldValue: LineOf(oldStop).ToString(), newValue: LineOf(newStop).ToString(), line: LineOf(start) + 1));
        }

        /// <summary>Q85: the old end runs over directive lines (here to the ';' in a #region text).</summary>
        [Fact]
        public void Attribute_SpanEndOverDirectiveLines_IsQ85()
        {
            var source = Lines("CLASS C", "    METHOD A() AS VOID", "        RETURN", "    #endregion", "", "    #region B; helpers", "    // note",
                "    METHOD B() AS VOID", "END CLASS");

            Assert.Equal(new[] { "xsparser:Q85", "xsparser:Q85" }, SpanEndCauses(source, "Method", "A", "RETURN", "#region B;"));
        }

        /// <summary>Q85: a gap with an active code line is not Q85 (the new end is earlier for another reason).</summary>
        [Fact]
        public void Attribute_SpanEndOverDirectiveAndCode_IsNotQ85()
        {
            var source = Lines("CLASS C", "    METHOD A() AS VOID", "        RETURN", "        x := 1", "    #endregion", "    METHOD B() AS VOID", "END CLASS");

            Assert.DoesNotContain("xsparser:Q85", SpanEndCauses(source, "Method", "A", "RETURN", "#endregion"));
        }

        /// <summary>Q86: the old end of a field runs over the DECLARE lines behind it.</summary>
        [Fact]
        public void Attribute_SpanEndOverDeclareLines_IsQ86()
        {
            var source = Lines("CLASS C", "    PROTECT _o AS USUAL", "    DECLARE METHOD Refresh", "    DECLARE ACCESS Owner", "    METHOD B() AS VOID", "END CLASS");

            Assert.Equal(new[] { "xsparser:Q86", "xsparser:Q86" }, SpanEndCauses(source, "Field", "_o", "USUAL", "Owner"));
        }

        /// <summary>Q86: VO abbreviates keywords to four letters (declare acces).</summary>
        [Fact]
        public void Attribute_SpanEndOverAbbreviatedDeclareLines_IsQ86()
        {
            var source = Lines("CLASS C", "    protect _o as usual", "", "    declare acces cQuery", "    declare assi cQuery", "    METHOD B() AS VOID", "END CLASS");

            Assert.Equal(new[] { "xsparser:Q86", "xsparser:Q86" }, SpanEndCauses(source, "Field", "_o", "usual", "assi cQuery"));
        }

        /// <summary>Q86: a gap with another statement besides DECLARE lines is not Q86.</summary>
        [Fact]
        public void Attribute_SpanEndOverDeclareAndCode_IsNotQ86()
        {
            var source = Lines("CLASS C", "    PROTECT _o AS USUAL", "    DECLARE METHOD Refresh", "    INSTANCE _x AS INT", "    METHOD B() AS VOID", "END CLASS");

            Assert.DoesNotContain("xsparser:Q86", SpanEndCauses(source, "Field", "_o", "USUAL", "_x AS INT"));
        }

        /// <summary>A class C with one member <paramref name="kind"/> M declared on line 1 (<paramref name="line"/>).</summary>
        private static (IdeFile Old, IdeFile New, string Source) MemberLine(string kind, string line, Action<IdeEntity>? oldSide = null, Action<IdeEntity>? newSide = null)
        {
            var source = Lines("CLASS C", line, "END CLASS");
            IdeFile File(Action<IdeEntity>? change)
            {
                var m = E(kind, "M", parent: "C", startLine: 1, endLine: 1, start: 9, stop: 9 + line.Length - 1);
                change?.Invoke(m);
                var f = F(E("Class", "C", endLine: 2, stop: source.Length - 1), m, E("Method", "Z", parent: "C", startLine: 2, endLine: 2, start: source.Length - 11, stop: source.Length - 3));
                f.Dialect = "VO";   // the missing type is USUAL
                return f;
            }
            return (File(oldSide), File(newSide), source);
        }

        /// <summary>Q22 widened: a generic type cut at the first '>' of a nested argument list.</summary>
        [Fact]
        public void Attribute_TypeCutBehindNestedGeneric_IsQ22()
        {
            var (old, nu, source) = MemberLine("Field", "    PRIVATE M := X{} AS Dictionary<ValueTuple<STRING, DWORD>, OBJECT>");

            Assert.Equal("xsparser:Q22", Cause(old, nu, Ent("C|Field|M|0", oldValue: "Dictionary<ValueTuple<STRING,DWORD>", newValue: "Dictionary<ValueTuple<STRING,DWORD>,OBJECT>", line: 2), source));
        }

        /// <summary>Q22 widened: behind '>>' the argument list runs on, so the return type and the later parameters are lost.</summary>
        [Fact]
        public void Attribute_ReturnTypeAndParameterLostBehindShiftToken_AreQ22()
        {
            var (old, nu, source) = MemberLine("Method", "    METHOD M(map AS Dictionary<STRING, List<STRING>>, c AS STRING) AS STRING");

            var causes = Causes(old, nu, source, Ent("C|Method|M|0", oldValue: "USUAL", newValue: "STRING", line: 2),
                Ent("C|Method|M|0", field: "parameters[1]", newValue: "c", line: 2),
                Ent("C|Method|M|0", field: "parameters[0].typeName", oldValue: "Dictionary<STRING,List<STRING>", newValue: "Dictionary<STRING,List<STRING>>", line: 2));

            Assert.Equal(new[] { "xsparser:Q22", "xsparser:Q22", "xsparser:Q22" }, causes);
        }

        /// <summary>Q22 widened: the nameless field XsParser makes from the rest of a cut type.</summary>
        [Fact]
        public void Attribute_NamelessFieldFromCutType_IsQ22()
        {
            var (old, nu, source) = MemberLine("Field", "    PRIVATE M := X{} AS Dictionary<ValueTuple<STRING, DWORD>, OBJECT>");
            old.Entities.Insert(2, E("Field", "", parent: "C", startLine: 1, endLine: 1, start: 60, stop: 70));

            Assert.Equal("xsparser:Q22", Cause(old, nu, Ent("C|Field||0", DiffRule.MissingInNew, line: 2), source));
        }

        /// <summary>Q22 widened: without a nested argument list the cut is not this quirk.</summary>
        [Fact]
        public void Attribute_TypeCutWithoutNestedGeneric_IsNotQ22()
        {
            var (old, nu, source) = MemberLine("Field", "    PRIVATE M AS Dictionary<STRING, OBJECT>");

            Assert.NotEqual("xsparser:Q22", Cause(old, nu, Ent("C|Field|M|0", oldValue: "Dictionary<STRING", newValue: "Dictionary<STRING,OBJECT>", line: 2), source));
        }

        /// <summary>Q16 widened (field form): a '>' operator in an initializer upsets XsParser's nesting count, so the AS clause joins the value.</summary>
        [Fact]
        public void Attribute_AsClauseInInitializerValue_IsQ16()
        {
            var (old, nu, source) = MemberLine("Field", "    PUBLIC STATIC M := List<USUAL>{}{ {|x| x > 5} } AS List<USUAL>",
                o => { o.Value = "List<USUAL>{}{ {|x| x > 5} } AS List<USUAL>"; o.TypeName = "USUAL"; },
                n => { n.Value = "List<USUAL>{}{ {|x| x > 5} }"; n.TypeName = "List<USUAL>"; });

            var causes = Causes(old, nu, source, Ent("C|Field|M|0", oldValue: "USUAL", newValue: "List<USUAL>", line: 2),
                Ent("C|Field|M|0", field: "value", oldValue: "List<USUAL>{}{ {|x| x > 5} } AS List<USUAL>", newValue: "List<USUAL>{}{ {|x| x > 5} }", line: 2));

            Assert.Equal(new[] { "xsparser:Q16", "xsparser:Q16" }, causes);
        }

        /// <summary>Q69 widened: a tuple type inside a generic argument list loses its blanks.</summary>
        [Fact]
        public void Attribute_TupleInGenericBlanks_IsQ69()
        {
            var (old, nu, source) = MemberLine("Field", "    PRIVATE M AS List<Tuple(n AS INT, c AS STRING)>");

            var causes = Causes(old, nu, source, Ent("C|Field|M|0", oldValue: "List<Tuple(nASINT,cASSTRING)>", newValue: "List<Tuple(n AS INT,c AS STRING)>", line: 2),
                Ent("C|Field|M|0", oldValue: "List<STRING>", newValue: "List< STRING >", line: 2));

            // the second diff has no tuple: the blanks alone are not this quirk
            Assert.Equal("xsparser:Q69", causes[0]);
            Assert.NotEqual("xsparser:Q69", causes[1]);
        }

        /// <summary>FUNCTION F with the given body lines (line 1 on) and the new locals; the old side has none.</summary>
        private static (IdeFile Old, IdeFile New, string Source) FunctionBody(IdeLocal[] newLocals, params string[] body)
        {
            var source = Lines(new[] { "FUNCTION F()" }.Concat(body).ToArray());
            var old = F(E("Function", "F", startLine: 0, endLine: body.Length, start: 0, stop: source.Length - 1));
            var nu = F(E("Function", "F", startLine: 0, endLine: body.Length, start: 0, stop: source.Length - 1));
            nu.LocalsByEntity["|Function|F|0"] = newLocals.ToList();
            return (old, nu, source);
        }

        /// <summary>Q89: XsParser declares no locals for a deconstruction; a tuple value is no deconstruction.</summary>
        [Fact]
        public void Attribute_DeconstructionLocals_AreQ89()
        {
            var (old, nu, source) = FunctionBody(new[] { L("a", 1), L("b", 1), L("t", 2) }, "    VAR (a, b) := Pair()", "    VAR t := (a, b)");
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "a|0", DiffRule.ExtraInNew), Loc(owner + "b|0", DiffRule.ExtraInNew), Loc(owner + "t|0", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "xsparser:Q89", "xsparser:Q89", "unattributed" }, causes);
        }

        /// <summary>Q90: a FOREACH variable named field (the FIELD keyword for XsParser); fieldName is an identifier.</summary>
        [Fact]
        public void Attribute_ForeachFieldLocal_IsQ90()
        {
            var (old, nu, source) = FunctionBody(new[] { L("field", 1), L("fieldName", 3) },
                "    FOREACH field AS STRING IN aList", "    NEXT", "    FOREACH fieldName AS STRING IN aList", "    NEXT");
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "field|0", DiffRule.ExtraInNew), Loc(owner + "fieldName|0", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "xsparser:Q90", "unattributed" }, causes);
        }

        /// <summary>Q90: an enum member named abstract (a modifier for XsParser) and the members behind it are lost.</summary>
        [Fact]
        public void Attribute_EnumMemberNamedModifier_IsQ90()
        {
            var source = Lines("ENUM K", "    A := 1", "    abstract := 2", "    B := 3", "END ENUM", "ENUM L", "    C := 1", "    D := 2", "END ENUM");
            IdeEntity M(string enumName, string name, int line) => E("EnumMember", name, parent: enumName, startLine: line, endLine: line, start: line * 20, stop: line * 20 + 10);
            var old = F(E("Enum", "K", endLine: 4), M("K", "A", 1), E("Enum", "L", startLine: 5, endLine: 8), M("L", "C", 6));
            var nu = F(E("Enum", "K", endLine: 4), M("K", "A", 1), M("K", "abstract", 2), M("K", "B", 3), E("Enum", "L", startLine: 5, endLine: 8), M("L", "C", 6), M("L", "D", 7));

            var causes = Causes(old, nu, source, Ent("K|EnumMember|abstract|0", DiffRule.ExtraInNew, line: 3),
                Ent("K|EnumMember|B|0", DiffRule.ExtraInNew, line: 4), Ent("L|EnumMember|D|0", DiffRule.ExtraInNew, line: 8));

            Assert.Equal(new[] { "xsparser:Q90", "xsparser:Q90", "unattributed" }, causes);
        }

        /// <summary>Q90: a field named abstract is lost, and the field in front of it runs over its line.</summary>
        [Fact]
        public void Attribute_FieldNamedModifier_IsQ90()
        {
            var source = Lines("CLASS C", "    PUBLIC STATIC def := C{} AS C", "    PUBLIC STATIC abstract := C{} AS C", "    METHOD M() AS VOID", "END CLASS");
            int defStop = source.IndexOf("AS C", StringComparison.Ordinal) + 3;
            int absStop = source.IndexOf("AS C", defStop, StringComparison.Ordinal) + 3;
            int m = source.IndexOf("METHOD", StringComparison.Ordinal);
            IdeEntity Def(int stop, int endLine) => E("Field", "def", parent: "C", startLine: 1, endLine: endLine, start: 9, stop: stop);
            var old = F(E("Class", "C", endLine: 4), Def(absStop, 2), E("Method", "M", parent: "C", startLine: 3, endLine: 3, start: m, stop: m + 10));
            var nu = F(E("Class", "C", endLine: 4), Def(defStop, 1), E("Field", "abstract", parent: "C", startLine: 2, endLine: 2, start: defStop + 3, stop: absStop),
                E("Method", "M", parent: "C", startLine: 3, endLine: 3, start: m, stop: m + 10));

            var causes = Causes(old, nu, source, Ent("C|Field|abstract|0", DiffRule.ExtraInNew, line: 3),
                Ent("C|Field|def|0", field: "span.stop", oldValue: absStop.ToString(), newValue: defStop.ToString(), line: 2));

            Assert.Equal(new[] { "xsparser:Q90", "xsparser:Q90" }, causes);
        }

        /// <summary>Q90: an event:... statement opens an EVENT block for XsParser, which swallows the IF's children.</summary>
        [Fact]
        public void Attribute_EventStatementBlock_IsQ90()
        {
            var source = Lines("FUNCTION F(event AS OBJECT, l AS LOGIC)", "    IF l", "        event:Handled := TRUE", "    ELSE", "        x := 1", "    ENDIF");
            var old = F(E("Function", "F", endLine: 5, stop: 200));
            old.Blocks.Add(B("If", "IF", 40, 1, false));
            old.Blocks.Add(B("Event", "EVENT", 60, 2, false));
            var nu = F(E("Function", "F", endLine: 5, stop: 200));
            nu.Blocks.Add(B("If", "IF", 40, 1, true, ("Else", 90, 3), ("Endif", 120, 5)));

            var causes = Causes(old, nu, source, Blk(60, line: 3), BlkValue(40, "children[0]", null, "Else"), BlkValue(40, "closed", "false", "true"));

            Assert.Equal(new[] { "xsparser:Q90", "xsparser:Q90", "xsparser:Q90" }, causes);
        }

        /// <summary>Q16 widened: the split form on a continued line (the comparison on a line in front of it).</summary>
        [Fact]
        public void Attribute_SplitDeclaratorOnContinuedLine_IsQ16()
        {
            var (old, nu, source) = FunctionBody(new[] { L("o", 1) },
                "    VAR o := Cond{;", "        {|n| n > 0},;", "        oWin,;", "        \"text\"}", "    VAR p := Cond{;", "        {|n| n + 1},;", "        oOther,;", "        \"text\"}");
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal>
            {
                L("o", 1), new IdeLocal { Name = "oWin", Span = new IdeSpan { StartLine = 3, EndLine = 3, StartColumn = 8 } },
                new IdeLocal { Name = "oOther", Span = new IdeSpan { StartLine = 7, EndLine = 7, StartColumn = 8 } },
            };
            nu.LocalsByEntity["|Function|F|0"].Add(L("p", 5));
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "oWin|0", line: 4), Loc(owner + "oOther|0", line: 8));

            // oOther: no '<' or '>' in the statement in front of it, so the comma did not end a cut expression
            Assert.Equal(new[] { "xsparser:Q16", "unattributed" }, causes);
        }

        /// <summary>Q16 widened: a comment or a continuation between the cut and the comma; without '&lt;'/'&gt;' it is no cut.</summary>
        [Fact]
        public void Attribute_ExpressionCutBeforeCommentOrContinuation_IsQ16()
        {
            var (old, nu, source) = FunctionBody(new[] { L("a", 1), L("b", 2) }, "    VAR a := F(1, IIF(n>0, n, 1) /*c*/, 2)", "    VAR b := F(1;", "        , 2)");
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source,
                Loc(owner + "a|0", DiffRule.Value, "expression", "F(1, IIF(n>0, n, 1)", "F(1, IIF(n>0, n, 1) /*c*/, 2)"),
                Loc(owner + "b|0", DiffRule.Value, "expression", "F(1", "F(1;\r\n        , 2)"));

            Assert.Equal(new[] { "xsparser:Q16", "unattributed" }, causes);
        }

        /// <summary>Q50 widened: IS NOT, a rest behind the type, and an expression body's sourceCode.</summary>
        [Fact]
        public void Attribute_CutAtIsForms_AreQ50()
        {
            var source = Lines("CLASS C", "    METHOD M(o AS OBJECT) AS LOGIC => o IS STRING", "    METHOD N(o AS OBJECT) AS VOID", "        VAR l := o IS NOT NULL .or. o == 1",
                "        VAR k := o + 1", "END CLASS");
            IdeFile File()
            {
                var f = F(E("Class", "C", endLine: 5), E("Method", "M", parent: "C", startLine: 1, endLine: 1, start: 9, stop: 50),
                    E("Method", "N", parent: "C", startLine: 2, endLine: 4, start: 60, stop: 160));
                f.LocalsByEntity["C|Method|N|0"] = new List<IdeLocal> { L("l", 3), L("k", 4) };
                return f;
            }
            var causes = Causes(File(), File(), source,
                Ent("C|Method|M|0", field: "sourceCode", oldValue: "METHOD M(o AS OBJECT) AS LOGIC => o", newValue: "METHOD M(o AS OBJECT) AS LOGIC => o IS STRING", line: 2),
                Loc("C|Method|N|0|local|l|0", DiffRule.Value, "expression", "o", "o IS NOT NULL .or. o == 1", line: 4),
                Loc("C|Method|N|0|local|k|0", DiffRule.Value, "expression", "o", "o + 1", line: 5));

            Assert.Equal(new[] { "xsparser:Q50", "xsparser:Q50", "unattributed" }, causes);
        }

        /// <summary>Q59 widened: a local function owner gets the locals of a local function nested in it.</summary>
        [Fact]
        public void Attribute_NestedLocalFunctionLocal_IsQ59()
        {
            IdeFile File() => F(E("Function", "F", endLine: 12, start: 0, stop: 400), E("LocalFunc", "Mid", startLine: 1, endLine: 10, start: 20, stop: 300),
                E("LocalFunc", "In", startLine: 2, endLine: 5, start: 40, stop: 150));
            var old = File();
            old.LocalsByEntity["|LocalFunc|Mid|0"] = new List<IdeLocal> { L("x", 3, 60), L("y", 7, 200) };
            var nu = File();
            nu.LocalsByEntity["|LocalFunc|Mid|0"] = new List<IdeLocal> { L("y", 7, 200) };

            Assert.Equal("xsparser:Q59", Cause(old, nu, Loc("|LocalFunc|Mid|0|local|x|0", line: 4)));
        }

        /// <summary>Q64 widened: the AS type behind an anonymous DELEGATE's closing brace.</summary>
        [Fact]
        public void Attribute_DelegateAsType_IsQ64()
        {
            var (old, nu, source) = FunctionBody(new[] { L("h", 1, typeName: "EventHandler"), L("g", 4, typeName: "EventHandler") },
                "    LOCAL h := DELEGATE (s AS OBJECT, e AS EventArgs) {", "        ? s", "    } AS EventHandler", "    LOCAL g := Make() AS EventHandler");
            old.Dialect = "VO";
            nu.Dialect = "VO";
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("h", 1, typeName: "USUAL"), L("g", 4, typeName: "USUAL") };

            var causes = Causes(old, nu, source, Loc("|Function|F|0|local|h|0", DiffRule.Value, "typeName", "USUAL", "EventHandler", line: 2),
                Loc("|Function|F|0|local|g|0", DiffRule.Value, "typeName", "USUAL", "EventHandler", line: 5));

            Assert.Equal(new[] { "xsparser:Q64", "unattributed" }, causes);
        }

        /// <summary>Q64: with the owner's Q17 prefix shift the old local's line is one late; the new local's line holds the opening.</summary>
        [Fact]
        public void Attribute_DelegateAsTypeWithPrefixShift_IsQ64()
        {
            var source = Lines("[A];", "[B]", "CLASS Foo", "    METHOD M() AS VOID", "        LOCAL h := DELEGATE (s AS OBJECT) {", "            ? s",
                "        } AS EventHandler", "END CLASS");
            IdeFile Entities() => F(E("Attribute", "A", start: 0, stop: 8, endLine: 1, sourceCode: "[A];\r\n[B]"),
                E("Class", "Foo", start: 10, stop: 200, startLine: 2, endLine: 7, sourceCode: "CLASS Foo"),
                E("Method", "M", parent: "Foo", start: 22, stop: 180, startLine: 3, endLine: 6));
            var old = Entities();
            var nu = Entities();
            old.Dialect = "VO";
            nu.Dialect = "VO";
            old.LocalsByEntity["Foo|Method|M|0"] = new List<IdeLocal> { L("h", 5, typeName: "USUAL") };
            nu.LocalsByEntity["Foo|Method|M|0"] = new List<IdeLocal> { L("h", 4, typeName: "EventHandler") };

            Assert.Equal("xsparser:Q64", Cause(old, nu, Loc("Foo|Method|M|0|local|h|0", DiffRule.Value, "typeName", "USUAL", "EventHandler", line: 5), source));
        }

        /// <summary>Q71 widened: OUT on a continued line of a VAR statement, and IS T VAR x on a VAR line.</summary>
        [Fact]
        public void Attribute_DeclarationLineDesignations_AreQ71()
        {
            var (old, nu, source) = FunctionBody(new[] { L("ok", 1), L("t", 4), L("z", 5) },
                "    VAR ok := Read(1 ;", "        , OUT c)", "    ", "    VAR f := a:Find({ q => q IS STRING VAR t })", "    VAR z := Read(1 ;", "        , 2)");
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "ok|0", DiffRule.ExtraInNew), Loc(owner + "t|0", DiffRule.ExtraInNew), Loc(owner + "z|0", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "xsparser:Q71", "xsparser:Q71", "unattributed" }, causes);
        }

        /// <summary>Q91: the last top-level function holding a local function keeps its header range in XsParser and has no locals.</summary>
        [Fact]
        public void Attribute_LastFunctionWithLocalFunction_IsQ91()
        {
            var source = Lines("FUNCTION F AS VOID", "    LOCAL c AS STRING", "    LOCAL FUNCTION G() AS INT", "        RETURN 1", "    END FUNCTION", "    RETURN");
            var old = F(E("Function", "F", startLine: 0, endLine: 0, start: 0, stop: 17), E("LocalFunc", "G", startLine: 2, endLine: 4, start: 40, stop: 90));
            var nu = F(E("Function", "F", startLine: 0, endLine: 5, start: 0, stop: 110), E("LocalFunc", "G", startLine: 2, endLine: 4, start: 40, stop: 90));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("c", 1) };

            var causes = Causes(old, nu, source, Ent("|Function|F|0", field: "span.stop", oldValue: "17", newValue: "110", line: 1),
                Loc("|Function|F|0|local|c|0", DiffRule.ExtraInNew, line: 2));

            Assert.Equal(new[] { "xsparser:Q91", "xsparser:Q91" }, causes);
        }

        /// <summary>Q91: the old range may start at an attribute line in front of the header (it ends at the header line).</summary>
        [Fact]
        public void Attribute_LastFunctionWithAttributeAndLocalFunction_IsQ91()
        {
            var source = Lines("    [STAThread] ;", "FUNCTION F AS VOID", "    LOCAL c AS STRING", "    LOCAL FUNCTION G() AS INT", "        RETURN 1", "    END FUNCTION", "    RETURN");
            var old = F(E("Function", "F", startLine: 0, endLine: 1, start: 4, stop: 37), E("LocalFunc", "G", startLine: 3, endLine: 5, start: 60, stop: 110));
            var nu = F(E("Function", "F", startLine: 0, endLine: 6, start: 4, stop: 130), E("LocalFunc", "G", startLine: 3, endLine: 5, start: 60, stop: 110));

            Assert.Equal("xsparser:Q91", Cause(old, nu, Ent("|Function|F|0", field: "span.stop", oldValue: "37", newValue: "130", line: 1), source));
        }

        /// <summary>Q91: a header range with a later top-level entity is not this quirk.</summary>
        [Fact]
        public void Attribute_HeaderRangeNotLast_IsNotQ91()
        {
            var source = Lines("FUNCTION F AS VOID", "    LOCAL FUNCTION G() AS INT", "        RETURN 1", "    END FUNCTION", "    RETURN", "FUNCTION H() AS INT", "    RETURN 1");
            IdeFile File(int stop, int endLine) => F(E("Function", "F", startLine: 0, endLine: endLine, start: 0, stop: stop),
                E("LocalFunc", "G", startLine: 1, endLine: 3, start: 20, stop: 70), E("Function", "H", startLine: 5, endLine: 6, start: 90, stop: 120));

            Assert.NotEqual("xsparser:Q91", Cause(File(17, 0), File(85, 4), Ent("|Function|F|0", field: "span.stop", oldValue: "17", newValue: "85", line: 1), source));
        }

        /// <summary>unnamed-local widened: the declarators of a LOCAL line on which XsParser made a local without a name.</summary>
        [Fact]
        public void Attribute_DeclaratorsBesideUnnamedLocal_AreUnnamedLocal()
        {
            var (old, nu, source) = FunctionBody(new[] { L("a", 1, typeName: "INT"), L("b", 1, typeName: "INT"), L("c", 1, typeName: "INT"), L("d", 2, typeName: "INT") },
                "    LOCAL a, b, c AS INT", "    LOCAL d AS INT");
            old.Dialect = "VO";
            nu.Dialect = "VO";
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("a", 1, typeName: "USUAL"), new IdeLocal { Name = "", Span = new IdeSpan { StartLine = 1, EndLine = 1 } }, L("d", 2, typeName: "USUAL") };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "a|0", DiffRule.Value, "typeName", "USUAL", "INT", line: 2), Loc(owner + "c|0", DiffRule.ExtraInNew, line: 2),
                Loc(owner + "d|0", DiffRule.Value, "typeName", "USUAL", "INT", line: 3));

            Assert.Equal(new[] { "xsparser:unnamed-local", "xsparser:unnamed-local", "unattributed" }, causes);
        }

        /// <summary>unnamed-local widened: a local whose initializer XsParser cut (Q16) keeps Q16 for its type.</summary>
        [Fact]
        public void Attribute_CutInitializerBesideUnnamedLocal_StaysQ16()
        {
            var (old, nu, source) = FunctionBody(new[] { new IdeLocal { Name = "n", TypeName = "INT", Expression = "IIF(x > 0, x, 1)", Span = new IdeSpan { StartLine = 1, EndLine = 1 } } },
                "    LOCAL n := IIF(x > 0, x, 1) AS INT");
            old.Dialect = "VO";
            nu.Dialect = "VO";
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal>
            {
                new IdeLocal { Name = "n", TypeName = "USUAL", Expression = "IIF(x > 0", Span = new IdeSpan { StartLine = 1, EndLine = 1 } },
                new IdeLocal { Name = "", Span = new IdeSpan { StartLine = 1, EndLine = 1 } },
            };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "n|0", DiffRule.Value, "expression", "IIF(x > 0", "IIF(x > 0, x, 1)", line: 2),
                Loc(owner + "n|0", DiffRule.Value, "typeName", "USUAL", "INT", line: 2));

            Assert.Equal(new[] { "xsparser:Q16", "xsparser:Q16" }, causes);
        }

        /// <summary>Q81 widened: XsParser's token-built sourceCode drops a U+FEFF in front of the entity; another text is no quirk.</summary>
        [Fact]
        public void Attribute_LeadingByteOrderMark_IsQ81()
        {
            var source = "﻿CLASS C\r\nEND CLASS\r\n";
            var f = F(E("Class", "C", endLine: 1, stop: 20));

            var causes = Causes(f, F(E("Class", "C", endLine: 1, stop: 20)), source,
                Ent("|Class|C|0", field: "sourceCode", oldValue: "CLASS C", newValue: "﻿CLASS C", line: 1),
                Ent("|Class|C|0", field: "sourceCode", oldValue: "CLASS C", newValue: "﻿CLASS D", line: 1));

            Assert.Equal(new[] { "xsparser:Q81", "unattributed" }, causes);
        }

        /// <summary>Q82 widened: the columns of enum members separated by ';' on one line; a member on its own line is no quirk.</summary>
        [Fact]
        public void Attribute_SemicolonEnumMemberColumns_AreQ82()
        {
            var source = Lines("ENUM E ; MEMBER A ; MEMBER B ; END ENUM", "ENUM G", "    C := 1", "END ENUM");
            IdeFile File() => F(E("Enum", "E", stop: 40), E("EnumMember", "A", parent: "E", start: 9, stop: 18), E("EnumMember", "B", parent: "E", start: 20, stop: 29),
                E("Enum", "G", startLine: 1, endLine: 3, start: 42, stop: 70), E("EnumMember", "C", parent: "G", startLine: 2, endLine: 2, start: 54, stop: 63));

            var causes = Causes(File(), File(), source, Ent("E|EnumMember|A|0", field: "span.startColumn", oldValue: "7", newValue: "9", line: 1),
                Ent("E|EnumMember|B|0", field: "span.startColumn", oldValue: "16", newValue: "20", line: 1),
                Ent("G|EnumMember|C|0", field: "span.startColumn", oldValue: "2", newValue: "4", line: 3));

            Assert.Equal(new[] { "xsparser:Q82", "xsparser:Q82", "enum" }, causes);
        }

        /// <summary>Q42 widened: an ENUM closed by a lone END: its END token, its last member's end, and the members behind it.</summary>
        [Fact]
        public void Attribute_EnumLoneEnd_IsQ42()
        {
            var source = Lines("CLASS N", "    ENUM K AS INT", "        A := 1", "    END", "    STATIC METHOD M() AS LOGIC", "        RETURN FALSE", "END CLASS");
            int endStart = source.IndexOf("    END\r\n", StringComparison.Ordinal) + 4;
            int a = source.IndexOf("A := 1", StringComparison.Ordinal);
            int m = source.IndexOf("STATIC", StringComparison.Ordinal);
            IdeEntity Enum(bool withEnd)
            {
                var e = E("Enum", "K", parent: "N", startLine: 1, endLine: 3, start: 13, stop: endStart + 2);
                e.BlockTokens.Add(new IdeToken { Type = "ENUM", Start = 13, Line = 1 });
                if (withEnd)
                {
                    e.BlockTokens.Add(new IdeToken { Type = "END", Start = endStart, Line = 3 });
                }
                return e;
            }
            var old = F(E("Class", "N", endLine: 6), Enum(false), E("EnumMember", "A", parent: "N/K", startLine: 2, endLine: 3, start: a, stop: endStart + 2),
                E("Method", "M", parent: "N/K", startLine: 4, endLine: 5, start: m, stop: m + 40));
            var nu = F(E("Class", "N", endLine: 6), Enum(true), E("EnumMember", "A", parent: "N/K", startLine: 2, endLine: 2, start: a, stop: a + 5),
                E("Method", "M", parent: "N", startLine: 4, endLine: 5, start: m, stop: m + 40));

            var causes = Causes(old, nu, source, Ent("N|Enum|K|0", field: "blockTokens[1]", newValue: "END@" + endStart, line: 2),
                Ent("N/K|EnumMember|A|0", field: "span.endLine", oldValue: "3", newValue: "2", line: 3),
                Ent("N/K|Method|M|0", DiffRule.MissingInNew, line: 5), Ent("N|Method|M|0", DiffRule.ExtraInNew, line: 5));

            Assert.Equal(new[] { "xsparser:Q42", "xsparser:Q42", "xsparser:Q42", "xsparser:Q42" }, causes);
        }

        /// <summary>Q22 widened: '>>' on the header line behind an attribute line, a cut type naming the next declarator, a cut tuple type.</summary>
        [Fact]
        public void Attribute_NestedGenericForms_AreQ22()
        {
            var source = Lines("CLASS C", "    [Obsolete];", "    METHOD M(d AS Dictionary<STRING, List<INT>>, n AS INT) AS INT",
                "    PRIVATE _c := X{} AS Dictionary<ValueTuple<STRING, INT>, Other>", "    PRIVATE P AS List<tuple(a AS STRING, f AS Func<LOGIC>)>", "    PRIVATE Q AS Other", "END CLASS");
            int lineM = source.IndexOf("    [Obsolete]", StringComparison.Ordinal);
            int lineC = source.IndexOf("    PRIVATE _c", StringComparison.Ordinal);
            int lineQ = source.IndexOf("    PRIVATE Q", StringComparison.Ordinal);
            IdeFile File(bool oldSide)
            {
                var f = F(E("Class", "C", endLine: 6, stop: source.Length - 1), E("Method", "M", parent: "C", startLine: 1, endLine: 2, start: lineM + 4, stop: lineC - 3),
                    E("Field", "_c", parent: "C", startLine: 3, endLine: 3, start: lineC + 12, stop: lineC + 60),
                    E("Field", "P", parent: "C", startLine: 4, endLine: 4, start: lineC + 70, stop: lineC + 120), E("Field", "Q", parent: "C", startLine: 5, endLine: 5, start: lineQ + 12, stop: lineQ + 20));
                if (oldSide)
                {
                    f.Entities.Insert(3, E("Field", "Other", parent: "C", startLine: 3, endLine: 3, start: lineC + 62, stop: lineC + 68));
                }
                f.Dialect = "VO";
                return f;
            }

            var causes = Causes(File(true), File(false), source,
                Ent("C|Method|M|0", oldValue: "USUAL", newValue: "INT", line: 2), Ent("C|Method|M|0", field: "parameters[1]", newValue: "n", line: 2),
                Ent("C|Field|Other|0", DiffRule.MissingInNew, line: 4),
                Ent("C|Field|P|0", oldValue: "List<tuple(aASSTRING,fASFunc<LOGIC>", newValue: "List<tuple(a AS STRING,f AS Func<LOGIC>)>", line: 5));

            Assert.Equal(new[] { "xsparser:Q22", "xsparser:Q22", "xsparser:Q22", "xsparser:Q22" }, causes);
        }

        /// <summary>Q22 widened: the nested list closed by '>>' behind an earlier simple generic parameter.</summary>
        [Fact]
        public void Attribute_ShiftTokenBehindSimpleGeneric_IsQ22()
        {
            var (old, nu, source) = MemberLine("Method", "    METHOD M(l AS List<INT>, a AS Action<STRING, List<INT>>) AS LOGIC");

            Assert.Equal("xsparser:Q22", Cause(old, nu, Ent("C|Method|M|0", oldValue: "USUAL", newValue: "LOGIC", line: 2), source));
        }

        /// <summary>A local's span diffs take the Q50 cause of its expression even inside a member with an #if region (if-contains).</summary>
        [Fact]
        public void Attribute_SiblingOfQ50InsideIfContains_IsQ50()
        {
            var source = Lines("FUNCTION F(o AS OBJECT)", "#ifdef OI130_UNDEFINED", "    ? 1", "#endif", "    VAR l := o IS STRING", "    RETURN");
            var old = F(E("Function", "F", startLine: 0, endLine: 5, start: 0, stop: 120));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("l", 4) };
            var nu = F(E("Function", "F", startLine: 0, endLine: 5, start: 0, stop: 120));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("l", 4) };

            var causes = Causes(old, nu, source, Loc("|Function|F|0|local|l|0", DiffRule.Value, "expression", "o", "o IS STRING", line: 5),
                Loc("|Function|F|0|local|l|0", DiffRule.Value, "span.stop", "70", "80", line: 5));

            Assert.Equal(new[] { "xsparser:Q50", "xsparser:Q50" }, causes);
        }

        /// <summary>Q22 widened: a second declarator on a line without a nested argument list is no quirk.</summary>
        [Fact]
        public void Attribute_SecondDeclaratorWithoutNestedGeneric_IsNotQ22()
        {
            var source = Lines("CLASS C", "    PRIVATE _a, Other AS INT", "END CLASS");
            var old = F(E("Class", "C", endLine: 2, stop: 40), E("Field", "_a", parent: "C", startLine: 1, endLine: 1, start: 21, stop: 22),
                E("Field", "Other", parent: "C", startLine: 1, endLine: 1, start: 25, stop: 29));
            var nu = F(E("Class", "C", endLine: 2, stop: 40), E("Field", "_a", parent: "C", startLine: 1, endLine: 1, start: 21, stop: 22));

            Assert.NotEqual("xsparser:Q22", Cause(old, nu, Ent("C|Field|Other|0", DiffRule.MissingInNew, line: 2), source));
        }

        /// <summary>Q23 widened: a qualified name behind a generic type (List&lt;T&gt;.Enumerator) is dropped as the rank is.</summary>
        [Fact]
        public void Attribute_QualifiedNameBehindGeneric_IsQ23()
        {
            var f = TwoFunctions();

            var causes = Causes(f, TwoFunctions(), "", Ent("|Function|F1|0", oldValue: "List<T>", newValue: "List<T>.Enumerator"),
                Ent("|Function|F1|0", field: "sourceCode", oldValue: "FUNCTION F1() AS List<T>", newValue: "FUNCTION F1() AS List<T>.Enumerator"));

            Assert.Equal(new[] { "xsparser:Q23", "xsparser:Q23" }, causes);
        }

        /// <summary>Q84, the type form: an accessor's Value local takes the property type of the excluded #else line.</summary>
        [Fact]
        public void Attribute_ValueTypeFromExcludedLine_IsQ84()
        {
            var source = Lines("CLASS C", "#ifndef OI130_UNDEFINED", "    PROPERTY H AS PTR", "#else", "    PROPERTY H AS IntPtr", "#endif", "        SET",
                "            ? value", "        END SET", "    END PROPERTY", "END CLASS");
            IdeFile File(string valueType)
            {
                var f = F(E("Class", "C", endLine: 10, stop: 250), E("Property", "H", parent: "C", startLine: 2, endLine: 9, start: 40, stop: 220));
                f.LocalsByEntity["C|Property|H|0"] = new List<IdeLocal> { L("Value", 6, typeName: valueType) };
                return f;
            }

            var causes = Causes(File("IntPtr"), File("PTR"), source, Loc("C|Property|H|0|local|Value|0", DiffRule.Value, "typeName", "IntPtr", "PTR", line: 7),
                Loc("C|Property|H|0|local|Value|0", DiffRule.Value, "typeName", "LONG", "PTR", line: 7));

            Assert.Equal(new[] { "xsparser:Q84", "unattributed" }, causes);
        }

        // ---- further quirk cases ------------------------------------------------------------------------

        /// <summary>S2 does not apply when an aligned pair (the same local on both sides) has other values.</summary>
        [Fact]
        public void Attribute_OccurrenceShiftWithDifferingAlignedPair_IsNotS2()
        {
            var (old, nu, source) = ThreeCatches();
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 2, typeName: "Exception"), L("e", 11, typeName: "Exception") };
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("e", 2, typeName: "Exception"), L("e", 5, typeName: "Exception"), L("e", 11, typeName: "IOException") };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "e|1", DiffRule.Value, "span.startLine", "11", "5"), Loc(owner + "e|2", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "unattributed", "unattributed" }, causes);
        }

        /// <summary>A new local on an excluded line is no XsParser quirk (the new side has no local there).</summary>
        [Fact]
        public void Attribute_ExtraLocalOnExcludedLine_IsNotAQuirk()
        {
            var (old, nu, source) = FunctionBody(new[] { L("a", 2), L("b", 2) }, "#ifdef OI130_UNDEFINED", "    VAR (a, b) := Pair()", "#endif");
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source, Loc(owner + "a|0", DiffRule.ExtraInNew, line: 3), Loc(owner + "b|0", DiffRule.ExtraInNew, line: 3));

            Assert.Equal(new[] { "if-region", "if-region" }, causes);
        }

        /// <summary>'&lt;&lt;' operators are no nested generic argument list.</summary>
        [Fact]
        public void Attribute_SecondDeclaratorBehindShiftOperator_IsNotQ22()
        {
            var source = Lines("CLASS C", "    PRIVATE _a := 1 << 2 << 3, b AS INT", "END CLASS");
            var old = F(E("Class", "C", endLine: 2, stop: 60), E("Field", "_a", parent: "C", startLine: 1, endLine: 1, start: 21, stop: 22),
                E("Field", "b", parent: "C", startLine: 1, endLine: 1, start: 40, stop: 47));
            var nu = F(E("Class", "C", endLine: 2, stop: 60), E("Field", "_a", parent: "C", startLine: 1, endLine: 1, start: 21, stop: 22));

            Assert.NotEqual("xsparser:Q22", Cause(old, nu, Ent("C|Field|b|0", DiffRule.MissingInNew, line: 2), source));
        }

        /// <summary>The member's own enum must be the one closed by a lone END in front of its old end.</summary>
        [Fact]
        public void Attribute_MemberOfOtherLoneEndEnum_IsNotQ42()
        {
            var source = Lines("CLASS N", "    ENUM K1", "        A := 1", "    END", "    ENUM K2", "        B := 1", "        C := 2", "        D := 3", "    END", "END CLASS");
            int end1 = source.IndexOf("    END\r\n", StringComparison.Ordinal) + 4;
            int end2 = source.IndexOf("    END\r\n", end1, StringComparison.Ordinal) + 4;
            IdeEntity Enum(string name, int line, int endLine, int endStart, bool withEnd)
            {
                var e = E("Enum", name, parent: "N", startLine: line, endLine: endLine, start: line * 20, stop: endStart + 2);
                e.BlockTokens.Add(new IdeToken { Type = "ENUM", Start = line * 20, Line = line });
                if (withEnd)
                {
                    e.BlockTokens.Add(new IdeToken { Type = "END", Start = endStart, Line = endLine });
                }
                return e;
            }
            IdeEntity C(int endLine) => E("EnumMember", "C", parent: "N/K2", startLine: 6, endLine: endLine, start: 120, stop: 120 + endLine);
            var old = F(E("Class", "N", endLine: 9), Enum("K1", 1, 3, end1, false), Enum("K2", 4, 8, end2, false), C(7));
            var nu = F(E("Class", "N", endLine: 9), Enum("K1", 1, 3, end1, true), Enum("K2", 4, 8, end2, true), C(6));

            // C's old end (line 7) lies behind K1's END (line 3) but in front of K2's own END (line 8)
            Assert.NotEqual("xsparser:Q42", Cause(old, nu, Ent("N/K2|EnumMember|C|0", field: "span.endLine", oldValue: "7", newValue: "6", line: 7), source));
        }

        /// <summary>The Q84 type form is for an accessor's implicit Value local only.</summary>
        [Fact]
        public void Attribute_OrdinaryLocalTypeFromExcludedLine_IsNotQ84()
        {
            var (old, nu, source) = FunctionBody(new[] { L("u", 4, typeName: "INT") }, "#ifdef OI130_UNDEFINED", "    LOCAL t AS STRING", "#endif", "    LOCAL u AS INT");
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("u", 4, typeName: "STRING") };

            Assert.NotEqual("xsparser:Q84", Cause(old, nu, Loc("|Function|F|0|local|u|0", DiffRule.Value, "typeName", "STRING", "INT", line: 5), source));
        }

        /// <summary>The Q22 prefix form needs the old text cut at its first '>'.</summary>
        [Fact]
        public void Attribute_TypeExtendedBehindFullGeneric_IsNotQ22()
        {
            var (old, nu, source) = MemberLine("Field", "    PRIVATE M AS List<List<INT>>X");

            Assert.NotEqual("xsparser:Q22", Cause(old, nu, Ent("C|Field|M|0", oldValue: "List<List<INT>>", newValue: "List<List<INT>>X", line: 2), source));
        }

        /// <summary>The Q16 field form needs a '&lt;' or '&gt;' in the initializer, which upsets XsParser's nesting count.</summary>
        [Fact]
        public void Attribute_AsClauseInValueWithoutComparison_IsNotQ16()
        {
            var (old, nu, source) = MemberLine("Field", "    PUBLIC STATIC M := Foo{1} AS Foo",
                o => { o.Value = "Foo{1} AS Foo"; o.TypeName = "USUAL"; }, n => { n.Value = "Foo{1}"; n.TypeName = "Foo"; });

            Assert.NotEqual("xsparser:Q16", Cause(old, nu, Ent("C|Field|M|0", oldValue: "USUAL", newValue: "Foo", line: 2), source));
        }

        /// <summary>Q90 needs the modifier word declared as the member's name on its line.</summary>
        [Fact]
        public void Attribute_ModifierNamedEntityNotDeclaredSo_IsNotQ90()
        {
            var source = Lines("CLASS C", "    METHOD M() AS VOID", "END CLASS");
            var old = F(E("Class", "C", endLine: 2, stop: 40));
            var nu = F(E("Class", "C", endLine: 2, stop: 40), E("Method", "abstract", parent: "C", startLine: 1, endLine: 1, start: 9, stop: 30));

            Assert.NotEqual("xsparser:Q90", Cause(old, nu, Ent("C|Method|abstract|0", DiffRule.ExtraInNew, line: 2), source));
        }

        /// <summary>The Q84 locals form reads the old local's line less the owner's Q17 prefix shift.</summary>
        [Fact]
        public void Attribute_ExcludedLocalWithPrefixShift_UsesTheShiftedLine()
        {
            var source = Lines("[A];", "[B]", "CLASS Foo", "    METHOD M() AS VOID", "        LOCAL n AS INT", "#ifdef OI130_UNDEFINED", "        LOCAL x AS INT",
                "#endif", "END CLASS");
            IdeFile Entities() => F(E("Attribute", "A", start: 0, stop: 8, endLine: 1, sourceCode: "[A];\r\n[B]"),
                E("Class", "Foo", start: 10, stop: 200, startLine: 2, endLine: 8, sourceCode: "CLASS Foo"),
                E("Method", "M", parent: "Foo", start: 22, stop: 180, startLine: 3, endLine: 7));
            var old = Entities();
            var nu = Entities();
            // the old n is one line late (line 5, the #ifdef line is not excluded code); the old x on line 7 is excluded code (line 6 + 1)
            old.LocalsByEntity["Foo|Method|M|0"] = new List<IdeLocal> { L("n", 5), L("x", 7) };
            nu.LocalsByEntity["Foo|Method|M|0"] = new List<IdeLocal>();

            var causes = Causes(old, nu, source, Loc("Foo|Method|M|0|local|n|0", line: 6), Loc("Foo|Method|M|0|local|x|0", line: 8));

            Assert.NotEqual("xsparser:Q84", causes[0]);
            Assert.Equal("xsparser:Q84", causes[1]);
        }

        /// <summary>S1: a diff no quirk explains inside an #if region stays if-region.</summary>
        [Fact]
        public void Attribute_UnexplainedDiffInsideRegion_StaysIfRegion()
        {
            var source = Lines("#ifndef OI130_UNDEFINED", "FUNCTION F() AS INT", "    RETURN 1", "#endif");
            var old = F(E("Function", "F", startLine: 1, endLine: 2, start: 25, stop: 60));
            var nu = F(E("Function", "F", startLine: 1, endLine: 2, start: 25, stop: 60));

            Assert.Equal("if-region", Cause(old, nu, Ent("|Function|F|0", oldValue: "STRING", newValue: "INT", line: 2), source));
        }

        [Fact]
        public void Attribute_ForDeclarationBlock_IsQ14c()
        {
            var source = Lines("FUNCTION F()", "    FOR LOCAL i := 1 AS INT TO 3", "    FOR i := 1 TO 3", "    FOR IMPLIED x := 1 TO 3");
            var nu = F();
            nu.Blocks.Add(B("For", "FOR", 20, 1, true));
            nu.Blocks.Add(B("For", "FOR", 60, 2, true));
            nu.Blocks.Add(B("For", "FOR", 90, 3, true));

            // XsParser opens no block for FOR LOCAL / FOR IMPLIED; a plain FOR block the old side lacks is something else
            Assert.Equal(new[] { "xsparser:Q14c", "unattributed", "xsparser:Q14c" },
                Causes(TwoFunctions(), nu, source, Blk(20, DiffRule.ExtraInNew), Blk(60, DiffRule.ExtraInNew), Blk(90, DiffRule.ExtraInNew)));
        }

        [Fact]
        public void Attribute_OneWordEnd_IsQ54()
        {
            var source = Lines("FUNCTION F()", "    FOR n := 1 TO 3", "    ENDFOR", "    FOR n := 1 TO 3", "    NEXT");
            var old = TwoFunctions();
            old.Blocks.Add(B("For", "FOR", 10, 1, true, ("EndFor", 40, 2)));
            old.Blocks.Add(B("For", "FOR", 60, 3, true, ("Next", 90, 4)));
            var nu = F();
            nu.Blocks.Add(B("For", "FOR", 10, 1, false));
            nu.Blocks.Add(B("For", "FOR", 60, 3, false));

            // ENDFOR is an identifier in Core/VO for the compiler, an end keyword for XsParser's lexer; a lost NEXT is not Q54
            Assert.Equal(new[] { "xsparser:Q54", "xsparser:Q54", "unattributed", "unattributed" }, Causes(old, nu, source,
                BlkValue(10, "children[0]", "EndFor", null), BlkValue(10, "closed", "true", "false"),
                BlkValue(60, "children[0]", "Next", null), BlkValue(60, "closed", "true", "false")));
        }

        [Fact]
        public void Attribute_CommandLineBlock_IsQ66()
        {
            // TRY / SET DEFAULT TO (x) / FINALLY / END TRY: XsParser's unclosed SET block takes the TRY's FINALLY and END TRY
            var source = Lines("FUNCTION F()", "    TRY", "        SET DEFAULT TO (x)", "        SET(1, 2)", "    FINALLY", "    END TRY",
                "    FOR i := 1 TO 3", "        locate for x == i", "    NEXT");
            // token offsets of the source: TRY 18, SET 31, SET( 59, FINALLY 74, END 87, FOR 100, locate 125, NEXT 148
            var old = TwoFunctions();
            old.Blocks.Add(B("Try", "TRY", 18, 1, false));
            old.Blocks.Add(B("Set", "SET", 31, 2, false));
            old.Blocks.Add(B("Set", "SET", 59, 3, false));
            old.Blocks.Add(B("For", "FOR", 100, 6, false));
            old.Blocks.Add(B("For", "UDC_KEYWORD", 125, 7, true, ("Next", 148, 8)));
            var nu = F();
            nu.Blocks.Add(B("Try", "TRY", 18, 1, true, ("Finally", 74, 4), ("End Try", 87, 5)));
            nu.Blocks.Add(B("For", "FOR", 100, 6, true, ("Next", 148, 8)));

            // the SET( call block keeps its own quirk (Set(, R2)
            Assert.Equal(new[] { "xsparser:Q66", "xsparser:Q66", "xsparser:Q66", "xsparser:Set(", "xsparser:Q66", "xsparser:Q66" }, Causes(old, nu, source,
                BlkValue(18, "children[0]", null, "Finally"), BlkValue(18, "closed", "false", "true"), Blk(31), Blk(59),
                BlkValue(100, "children[0]", null, "Next"), Blk(125)));

            // without a command block inside the TRY the lost child is not explained
            var plain = TwoFunctions();
            plain.Blocks.Add(B("Try", "TRY", 18, 1, false));
            Assert.Equal("unattributed", Cause(plain, nu, BlkValue(18, "children[0]", null, "Finally"), source));

            // an unclosed SET( call block inside the TRY: the lost children are the Set( quirk's
            var setCall = TwoFunctions();
            setCall.Blocks.Add(B("Try", "TRY", 18, 1, false));
            setCall.Blocks.Add(B("Set", "SET", 59, 3, false));
            Assert.Equal("xsparser:Set(", Cause(setCall, nu, BlkValue(18, "children[0]", null, "Finally"), source));
        }

        /// <summary>
        /// Q66: a command block explains only the keywords it comes in front of. In TRY / FINALLY /
        /// SET DEFAULT TO (x) / END TRY the FINALLY comes before the command line, so a lost FINALLY is not Q66; the END TRY (and the
        /// closed flag) behind it are. XsParser's TEXT ... ENDTEXT block (PP_TEXT) is no command block (the adapter builds
        /// it too), so a PP_text block the new side lacks is not Q66.
        /// </summary>
        [Fact]
        public void CommandBlock_Ordering()
        {
            var source = Lines("FUNCTION F()", "    TRY", "    FINALLY", "        SET DEFAULT TO (x)", "    END TRY",
                "    TEXT TO c", "    ENDTEXT");
            // token offsets of the source: TRY 18, FINALLY 27, SET 44, END 68, TEXT 81, ENDTEXT 96
            var old = TwoFunctions();
            old.Blocks.Add(B("Try", "TRY", 18, 1, false));
            old.Blocks.Add(B("Set", "UDC_KEYWORD", 44, 3, false));
            old.Blocks.Add(B("PP_text", "PP_TEXT", 81, 5, true, ("PP_endtext", 96, 6)));
            var nu = F();
            nu.Blocks.Add(B("Try", "TRY", 18, 1, true, ("Finally", 27, 2), ("End Try", 68, 4)));

            Assert.Equal(new[] { "unattributed", "xsparser:Q66", "xsparser:Q66", "xsparser:Q66", "unattributed" }, Causes(old, nu, source,
                BlkValue(18, "children[0]", null, "Finally"), BlkValue(18, "children[1]", null, "End Try"), BlkValue(18, "closed", "false", "true"),
                Blk(44), Blk(81)));

            // the same lost FINALLY with the command block in front of it: Q66 (unchanged)
            var before = TwoFunctions();
            before.Blocks.Add(B("Try", "TRY", 18, 1, false));
            before.Blocks.Add(B("Set", "UDC_KEYWORD", 20, 1, false));
            Assert.Equal("xsparser:Q66", Cause(before, nu, BlkValue(18, "children[0]", null, "Finally"), source));
        }

        /// <summary>
        /// In a FoxPro file a closed old Scan block is no Q66 (Q66's mechanism is a block that never closes; R697's
        /// SCAN ... END SCAN is a Scan block closed by its own end line, which the adapter builds). An unclosed Scan block and a
        /// closed `locate for` block that took the NEXT of the FOR around it (R915) in a FoxPro file, and a closed Scan block in a Core file,
        /// keep Q66 (no change outside FoxPro).
        /// </summary>
        [Fact]
        public void CommandBlock_ClosedScanInFoxPro_IsNotQ66()
        {
            var source = Lines("FUNCTION F()", "    SCAN", "    END SCAN", "    SCAN", "    FOR i := 1 TO 3", "        locate for x", "    NEXT");
            // token offsets of the source: SCAN 18, END 28, SCAN 32, SCAN 42, FOR 52, locate 77, NEXT 95
            IdeFile Old(string dialect)
            {
                var old = TwoFunctions();
                old.Blocks.Add(B("Scan", "UDC_KEYWORD", 18, 1, true, ("End Scan", 28, 2), ("End Scan", 32, 2)));
                old.Blocks.Add(B("Scan", "UDC_KEYWORD", 42, 3, false));
                old.Blocks.Add(B("For", "FOR", 52, 4, false));
                old.Blocks.Add(B("For", "UDC_KEYWORD", 77, 5, true, ("Next", 95, 6)));
                old.Dialect = dialect;
                return old;
            }
            IdeFile New(string dialect)
            {
                var nu = F();
                nu.Blocks.Add(B("For", "FOR", 52, 4, true, ("Next", 95, 6)));
                nu.Dialect = dialect;
                return nu;
            }

            Assert.Equal(new[] { "unattributed", "xsparser:Q66", "xsparser:Q66", "xsparser:Q66" }, Causes(Old("FoxPro"), New("FoxPro"), source,
                Blk(18), Blk(42), Blk(77), BlkValue(52, "children[0]", null, "Next")));
            Assert.Equal(new[] { "xsparser:Q66", "xsparser:Q66", "xsparser:Q66", "xsparser:Q66" }, Causes(Old("Core"), New("Core"), source,
                Blk(18), Blk(42), Blk(77), BlkValue(52, "children[0]", null, "Next")));
        }

        /// <summary>
        /// Q74: XsParser keeps the PP_text block of a TEXT command open when its ENDTEXT follows a line continuation (C947);
        /// the adapter closes it there. An ENDTEXT at the start of its own line that the old side lacks is no Q74.
        /// </summary>
        [Fact]
        public void Attribute_EndTextBehindContinuation_IsQ74()
        {
            var source = Lines("FUNCTION F()", "TEXT TO c", "a;", "ENDTEXT", "TEXT TO d", "b", "ENDTEXT");
            // token offsets: TEXT 14, ENDTEXT 29, TEXT 38, ENDTEXT 52
            var old = TwoFunctions();
            old.Blocks.Add(B("PP_text", "PP_TEXT", 14, 1, false));
            old.Blocks.Add(B("PP_text", "PP_TEXT", 38, 4, false));
            var nu = F();
            nu.Blocks.Add(B("PP_text", "PP_TEXT", 14, 1, true, ("PP_endtext", 29, 3)));
            nu.Blocks.Add(B("PP_text", "PP_TEXT", 38, 4, true, ("PP_endtext", 52, 6)));
            Assert.Equal(new[] { "xsparser:Q74", "xsparser:Q74", "unattributed", "unattributed" }, Causes(old, nu, source,
                BlkValue(14, "children[0]", null, "PP_endtext"), BlkValue(14, "closed", "false", "true"),
                BlkValue(38, "children[0]", null, "PP_endtext"), BlkValue(38, "closed", "false", "true")));
        }

        [Fact]
        public void Attribute_StatementLocals_AreQ52Q53Q55Q57Q64()
        {
            var source = Lines("FUNCTION F()", "    TRY", "    CATCH TO oErr", "    TRY", "    CATCH e AS Exception",
                "    BEGIN USING VAR r := StringReader{s}", "    IF o IS NOT Foo VAR f", "    LOCAL lOk := Do({ =>", "    CATCH x AS Exception",
                "    IF o IS Foo VAR g");
            var old = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 500));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("TO", 2), L("lOk", 7, typeName: "OBJECT") };
            old.Blocks.Add(B("Try", "TRY", 10, 1, true, ("Catch", 20, 2)));
            old.Blocks.Add(B("Try", "TRY", 40, 3, true, ("Catch", 50, 4)));
            var nu = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 500));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal>
            {
                L("oErr", 2), L("e", 4), L("r", 5), L("f", 6), L("lOk", 7, typeName: "LOGIC"), L("x", 8), L("g", 9),
            };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source,
                Loc(owner + "TO|0"), Loc(owner + "oErr|0", DiffRule.ExtraInNew), Loc(owner + "e|0", DiffRule.ExtraInNew),
                Loc(owner + "r|0", DiffRule.ExtraInNew), Loc(owner + "f|0", DiffRule.ExtraInNew),
                Loc(owner + "lOk|0", DiffRule.Value, "typeName", "OBJECT", "LOGIC"), Loc(owner + "x|0", DiffRule.ExtraInNew),
                Loc(owner + "g|0", DiffRule.ExtraInNew));

            // x: no Catch child of the old blocks on its line (the blocks pass did not see it either); g: IS without NOT
            Assert.Equal(new[] { "xsparser:Q52", "xsparser:Q52", "xsparser:Q53", "xsparser:Q55", "xsparser:Q57", "xsparser:Q64", "unattributed", "unattributed" }, causes);
        }

        /// <summary>
        /// Q64 explains only the type XsParser falls back to when it loses the AS type behind the lambda's
        /// closing brace, the dialect's missing type (OBJECT in Core, USUAL otherwise: LocalBuilder's missing type); another old type on
        /// such a line is a real difference.
        /// </summary>
        [Fact]
        public void Attribute_BlockLambdaLocalWithOtherOldType_IsNotQ64()
        {
            var source = Lines("FUNCTION F()", "    LOCAL a := Do({ =>", "    LOCAL b := Do({|x| =>", "    LOCAL c := Do({ =>");
            var old = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 500));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("a", 1, typeName: "OBJECT"), L("b", 2, typeName: "INT"), L("c", 3, typeName: "USUAL") };
            var nu = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 500));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("a", 1, typeName: "LOGIC"), L("b", 2, typeName: "LOGIC"), L("c", 3, typeName: "LOGIC") };
            const string owner = "|Function|F|0|local|";
            IdeDiff[] Diffs() => new[]
            {
                Loc(owner + "a|0", DiffRule.Value, "typeName", "OBJECT", "LOGIC"), Loc(owner + "b|0", DiffRule.Value, "typeName", "INT", "LOGIC"),
                Loc(owner + "c|0", DiffRule.Value, "typeName", "USUAL", "LOGIC"),
            };

            // Core (no dialect): OBJECT is the missing type; INT and USUAL are not
            Assert.Equal(new[] { "xsparser:Q64", "unattributed", "unattributed" }, Causes(old, nu, source, Diffs()));
            // VO: USUAL is the missing type
            nu.Dialect = "VO";
            Assert.Equal(new[] { "unattributed", "unattributed", "xsparser:Q64" }, Causes(old, nu, source, Diffs()));
        }

        [Fact]
        public void Attribute_LocalFunctionLocalsOfOwner_IsQ59()
        {
            // FUNCTION F (0-400) with LOCAL FUNCTION G (100-200); XsParser gives F the locals of G as well
            var old = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 400), E("LocalFunc", "G", startLine: 5, endLine: 10, start: 100, stop: 200));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("a", 2, 50), L("b", 6, 150), L("n", 7, 160), L("c", 15, 300), L("n", 16, 310) };
            var nu = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 400), E("LocalFunc", "G", startLine: 5, endLine: 10, start: 100, stop: 200));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("a", 2, 50), L("n", 16, 310) };

            var causes = Causes(old, nu, "",
                Loc("|Function|F|0|local|b|0"), Loc("|Function|F|0|local|n|0", DiffRule.Value, "span.start", "160", "310"),
                Loc("|Function|F|0|local|n|1"), Loc("|Function|F|0|local|c|0"), Loc("|LocalFunc|G|0|local|b|0", DiffRule.ExtraInNew));

            // c lies outside G; a diff of the local function's own locals is not Q59
            Assert.Equal(new[] { "xsparser:Q59", "xsparser:Q59", "xsparser:Q59", "unattributed", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_OwnLocalBeforeLocalFunctionLocal_IsNotQ59()
        {
            // F declares its own m (line 3) before G declares m (line 7). The quirk only adds G's m as
            // F's m|1, so a diff of F's own m|0 is not explained by it, and an ExtraInNew never is
            var old = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 400), E("LocalFunc", "G", startLine: 5, endLine: 10, start: 100, stop: 200));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("m", 3, 60, "INT"), L("m", 7, 170, "STRING") };
            var nu = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 400), E("LocalFunc", "G", startLine: 5, endLine: 10, start: 100, stop: 200));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("m", 3, 60, "LOGIC"), L("z", 15, 300) };

            var causes = Causes(old, nu, "",
                Loc("|Function|F|0|local|m|0", DiffRule.Value, "typeName", "INT", "LOGIC"), Loc("|Function|F|0|local|m|1"),
                Loc("|Function|F|0|local|m|2", DiffRule.ExtraInNew));

            Assert.Equal(new[] { "unattributed", "xsparser:Q59", "unattributed" }, causes);
        }

        [Fact]
        public void Attribute_StatementEntityQuirks_AreQ47Q62Q65()
        {
            var oldInit = X("Procedure", "Input", null, 3, 8, 0, 137, 300, null, null, "INIT");
            var newInit = X("Procedure", "Input", null, 3, 8, 0, 137, 300, null, null, "PROCEDURE");
            var oldTest = E("Function", "Test2", startLine: 10, endLine: 12, start: 310, stop: 400);
            oldTest.Parameters.Add(new IdeParameter { Name = "n", DefaultValue = "-2L)" });
            oldTest.Parameters.Add(new IdeParameter { Name = "m", DefaultValue = "1 + 2" });
            var newTest = E("Function", "Test2", startLine: 10, endLine: 12, start: 310, stop: 400);
            newTest.Parameters.Add(new IdeParameter { Name = "n", DefaultValue = "-2L" });
            newTest.Parameters.Add(new IdeParameter { Name = "m", DefaultValue = "1" });
            var oldFill = E("Function", "AFill", startLine: 14, endLine: 16, start: 410, stop: 480);
            oldFill.Parameters.Add(new IdeParameter { Name = "uValue", DefaultValue = "NIL IN USUAL", ParamKind = "0" });
            var newFill = E("Function", "AFill", startLine: 14, endLine: 16, start: 410, stop: 480);
            newFill.Parameters.Add(new IdeParameter { Name = "uValue", DefaultValue = "NIL", ParamKind = "In" });
            var old = F(oldInit, oldTest, oldFill, E("Function", "G", startLine: 20, endLine: 22, start: 500, stop: 550));
            var nu = F(newInit, newTest, newFill, E("Function", "G", startLine: 20, endLine: 22, start: 500, stop: 550));

            var causes = Causes(old, nu, "",
                Ent("|Procedure|Input|0", field: "blockTokens[0].type", oldValue: "INIT", newValue: "PROCEDURE"),
                Ent("|LocalFunc|SortFunc|0", field: "namespace", oldValue: "ArrayTests.AsortFuncTest", newValue: "XSharp.RT.Tests.ArrayTests.AsortFuncTest"),
                Ent("|Method|M|0", field: "namespace", oldValue: "C.M", newValue: "Ns.C.M"),
                Ent("|Function|Test2|0", field: "parameters[0].defaultValue", oldValue: "-2L)", newValue: "-2L"),
                Ent("|Function|Test2|0", field: "parameters[0].span.stop", oldValue: "257", newValue: "256"),
                Ent("|Function|Test2|0", field: "parameters[1].defaultValue", oldValue: "1 + 2", newValue: "1"),
                Ent("|Function|AFill|0", field: "parameters[0].paramKind", oldValue: "0", newValue: "In"));

            // a namespace diff of a type member and a default value cut elsewhere are not these quirks; Q62 needs the
            // namespace of the local function's type, which this file lacks (Attribute_LocalFunctionNamespace_IsQ62OnlyWithTheTypeNamespace)
            Assert.Equal(new[] { "xsparser:Q47", "unattributed", "unattributed", "xsparser:Q65", "xsparser:Q65", "unattributed", "xsparser:Q65" }, causes);
        }

        /// <summary>
        /// Q65 also explains the lost return type of a function whose last parameter's default runs over ') AS T' (Array.prg
        /// AScan), and Q73 XsParser's STRUCTURE entity of a COPY STRUCTURE command line with the span end of the entity it ends.
        /// </summary>
        [Fact]
        public void Attribute_CommandLineStructure_IsQ73_ReturnTypeRunOn_IsQ65()
        {
            var source = Lines("FUNCTION AScan(a, n := NIL IN USUAL) AS DWORD", "    RETURN 0", "FUNCTION Start() AS VOID", "    COPY STRUCTURE TO x FIELDS a",
                "    RETURN", "FUNCTION Other() AS VOID", "    RETURN");
            var oldScan = E("Function", "AScan", startLine: 0, endLine: 1, start: 0, stop: 60);
            oldScan.TypeName = "USUAL";
            oldScan.Parameters.Add(new IdeParameter { Name = "n", DefaultValue = "NIL IN USUAL) AS DWORD", ParamKind = "0" });
            var newScan = E("Function", "AScan", startLine: 0, endLine: 1, start: 0, stop: 60);
            newScan.TypeName = "DWORD";
            newScan.Parameters.Add(new IdeParameter { Name = "n", DefaultValue = "NIL", ParamKind = "In" });
            var old = F(oldScan, E("Function", "Start", startLine: 2, endLine: 2, start: 62, stop: 85),
                E("Structure", "TO", startLine: 3, endLine: 4, start: 91, stop: 130), E("Function", "Other", startLine: 5, endLine: 6, start: 132, stop: 170));
            var nu = F(newScan, E("Function", "Start", startLine: 2, endLine: 4, start: 62, stop: 130), E("Function", "Other", startLine: 5, endLine: 6, start: 132, stop: 170));

            var causes = Causes(old, nu, source,
                Ent("|Function|AScan|0", field: "typeName", oldValue: "USUAL", newValue: "DWORD"),
                Ent("|Function|AScan|0", field: "typeName", oldValue: "USUAL", newValue: "INT"),
                Ent("|Structure|TO|0", DiffRule.MissingInNew),
                Ent("|Function|Start|0", field: "span.endLine", oldValue: "2", newValue: "4"),
                Ent("|Function|Start|0", field: "span.stop", oldValue: "85", newValue: "130"));

            // a return type the run-on default does not hold is something else
            Assert.Equal(new[] { "xsparser:Q65", "unattributed", "xsparser:Q73", "xsparser:Q73", "xsparser:Q73" }, causes);
        }

        [Fact]
        public void Attribute_TypeClosedByStrayEnd_IsQ67()
        {
            // CLASS C / METHOD M / PUBLIC a(2) (a class variable without memvars) / x := 1 / END METHOD / END CLASS: XsParser's END METHOD
            // finds no METHOD on its entity stack and ends the class before the line
            var source = Lines("CLASS C", "METHOD M()", "PUBLIC a(2)", "    x := 1", "", "END METHOD", "END CLASS");
            var old = F(X("Class", "C", null, 0, 3, 14, 0, 50, null, null, "CLASS"), X("Method", "M", "C", 1, 1, 10, 9, 19),
                X("Field", "a", "C", 2, 3, 14, 21, 50));
            Assert.Equal(new[] { "xsparser:Q67", "xsparser:Q67" }, Causes(old, F(), source,
                Ent("|Class|C|0", field: "span.endLine", oldValue: "3", newValue: "6"), Ent("|Class|C|0", field: "blockTokens[1]", oldValue: null, newValue: "END@70")));

            // the line after the old end is no END <member> line
            var other = Lines("CLASS C", "METHOD M()", "PUBLIC a(2)", "    x := 1", "METHOD N()", "END CLASS");
            Assert.Equal("unattributed", Cause(old, F(), Ent("|Class|C|0", field: "span.endLine", oldValue: "3", newValue: "5"), other));
        }

        [Fact]
        public void Attribute_EndOverParentEndBehindLocalFunction_IsQ4()
        {
            // CLASS Foo / METHOD Bar ... LOCAL PROCEDURE teststring ... END PROCEDURE / RETURN c1 / END CLASS (END@483) / PROC xAssert
            var foo = X("Class", "Foo", null, 7, 18, 9, 207, 491);
            foo.BlockTokens.Add(new IdeToken { Type = "CLASS", Start = 207, Line = 7 });
            foo.BlockTokens.Add(new IdeToken { Type = "END", Start = 483, Line = 18 });
            var old = F(foo, X("Method", "Bar", "Foo", 8, 18, 11, 222, 493), X("LocalProc", "teststring", "Foo", 12, 15, 21, 329, 459),
                X("Procedure", "xAssert", null, 20, 29, 0, 496, 628));

            Assert.Equal("xsparser:Q4", Cause(old, F(), Ent("Foo|Method|Bar|0", field: "span.stop", oldValue: "493", newValue: "478")));
            // an old end before END CLASS is not explained
            var shortOld = F(foo, X("Method", "Bar", "Foo", 8, 16, 11, 222, 470), X("LocalProc", "teststring", "Foo", 12, 15, 21, 329, 459),
                X("Procedure", "xAssert", null, 20, 29, 0, 496, 628));
            Assert.Equal("unattributed", Cause(shortOld, F(), Ent("Foo|Method|Bar|0", field: "span.stop", oldValue: "470", newValue: "478")));
        }

        // ---- end-of-file and stray-end rules -------------------------------------------------------------------------------

        /// <summary>
        /// A stray END METHOD (Q67) pops XsParser's class, so the methods behind it are global entities in the
        /// old dump and class members in the new one. Their Missing/Extra pair and the locals of both owners are Q67, ahead of the
        /// cascade rule (the Missing method has a new partner at its start).
        /// </summary>
        [Fact]
        public void Attribute_Q67BeforeCascade()
        {
            var source = Lines("CLASS C", "METHOD M()", "PUBLIC a(2)", "    x := 1", "END METHOD", "", "METHOD N()", "    LOCAL y", "END METHOD", "END CLASS");
            int n = source.IndexOf("METHOD N", StringComparison.Ordinal);
            int y = source.IndexOf("LOCAL y", StringComparison.Ordinal);
            IdeFile Old(string text)
            {
                var old = F(X("Class", "C", null, 0, 3, 14, 0, 50, null, null, "CLASS"), X("Method", "M", "C", 1, 1, 10, 9, 19),
                    X("Field", "a", "C", 2, 3, 14, 21, 50), X("Method", "N", null, 6, 8, 10, n, text.Length - 13));
                old.LocalsByEntity["|Method|N|0"] = new List<IdeLocal> { L("y", 7, y) };
                return old;
            }
            var nu = F(X("Class", "C", null, 0, 9, 9, 0, source.Length - 2, null, null, "CLASS", "END", "CLASS"), X("Method", "M", "C", 1, 4, 10, 9, 60),
                X("Method", "N", "C", 6, 8, 10, n, source.Length - 13));
            nu.LocalsByEntity["C|Method|N|0"] = new List<IdeLocal> { L("y", 7, y) };
            IdeDiff[] Diffs() => new[]
            {
                Ent("|Method|N|0", DiffRule.MissingInNew), Ent("C|Method|N|0", DiffRule.ExtraInNew),
                Loc("|Method|N|0|local|y|0"), Loc("C|Method|N|0|local|y|0", DiffRule.ExtraInNew),
            };

            Assert.Equal(new[] { "xsparser:Q67", "xsparser:Q67", "xsparser:Q67", "xsparser:Q67" }, Causes(Old(source), nu, source, Diffs()));

            // the line behind the class's old end is no END <member> line: the pair stays a cascade
            var other = Lines("CLASS C", "METHOD M()", "PUBLIC a(2)", "    x := 1", "METHOD Q()", "", "METHOD N()", "    LOCAL y", "END METHOD", "END CLASS");
            Assert.Equal(new[] { "cascade", "cascade", "cascade", "cascade" }, Causes(Old(other), nu, other, Diffs()));
        }

        // 0 CLASS C, 1 METHOD M(), 2 RETURN, 3 #ifdef NOTDEFINED, 4 METHOD N(), 5 RETURN, 6 #endif, 7 METHOD P(), 8 RETURN, 9 END CLASS
        private static readonly string Q20Source = Lines("CLASS C", "METHOD M()", "    RETURN", "#ifdef NOTDEFINED", "METHOD N()", "    RETURN", "#endif",
            "METHOD P()", "    RETURN", "END CLASS");

        private static IdeFile Q20File(int endLine, int lineShift = 0)
            => F(X("Class", "C", null, lineShift, 9 + lineShift, 9, 0, 200), X("Method", "M", "C", 1 + lineShift, endLine + lineShift, 10, 9, 100),
                X("Method", "P", "C", 7 + lineShift, 8 + lineShift, 10, 120, 150));

        [Fact]
        public void Attribute_EndInExcludedCode_IsQ20()
        {
            // XsParser ends M at the EOS of the last excluded line (or the #endif); the new side at its RETURN
            Assert.Equal(new[] { "xsparser:Q20", "xsparser:Q20" }, Causes(Q20File(5), F(), Q20Source,
                Ent("C|Method|M|0", field: "span.endLine", oldValue: "5", newValue: "2", line: 2),
                Ent("C|Method|M|0", field: "span.stop", oldValue: "70", newValue: "30", line: 2)));
            Assert.Equal("xsparser:Q20", Cause(Q20File(6), F(), Ent("C|Method|M|0", field: "span.endColumn", oldValue: "6", newValue: "10", line: 2), Q20Source));

            // an active region (#define): the member contains it, the old rule (if-contains) stays
            var active = "#define NOTDEFINED\r\n" + Q20Source;
            Assert.Equal("if-contains", Cause(Q20File(5, 1), F(), Ent("C|Method|M|0", field: "span.endLine", oldValue: "6", newValue: "3", line: 3), active));

            // WinBase FormatMessage: the entity sits in the active #ifndef branch, its old end in the excluded #else branch; the
            // diff's line lies inside the region, so the if-region rule would take it
            var branches = Lines("#ifndef NOTDEFINED", "_DLL FUNC F(a AS DWORD) AS DWORD PASCAL:K.F", "#else", "   _DLL FUNC F(a AS PTR) AS DWORD PASCAL:K.F",
                "#endif", "", "FUNCTION G()", "    RETURN");
            var dll = F(X("VODLL", "F", null, 1, 3, 40, 20, 120), X("Function", "G", null, 6, 7, 10, 150, 180));
            Assert.Equal("xsparser:Q20", Cause(dll, F(), Ent("|VODLL|F|0", field: "span.endLine", oldValue: "3", newValue: "1", line: 2), branches));

            // the type form (WinNT.prg _winRTL_CRITICAL_SECTION): the VOSTRUCT header ends in the excluded member line in front of its
            // first active member, the new type at its last member
            var vostruct = Lines("VOSTRUCT S", "#ifdef NOTDEFINED", "\tMEMBER A AS PTR", "#else", "\tMEMBER A AS INT", "#endif", "\tMEMBER B AS INT");
            var s = F(X("VOStruct", "S", null, 0, 2, 16, 0, 40), X("Field", "A", "S", 4, 4, 16, 60, 75), X("Field", "B", "S", 6, 6, 16, 85, 100));
            Assert.Equal("xsparser:Q20", Cause(s, F(), Ent("|VOStruct|S|0", field: "span.endLine", oldValue: "2", newValue: "6", line: 1), vostruct));
        }

        /// <summary>
        /// XsParser adds a (Global Scope) Namespace entity to a file without entities (XsParser.prg:437-446): Q20 when the
        /// preprocessor excludes all of the file's code (the old range runs over the excluded lines), Q75 for a file without code.
        /// </summary>
        [Fact]
        public void Attribute_GlobalScopeOfFileWithoutEntities_IsQ20OrQ75()
        {
            IdeFile GlobalScope() => F(X("Namespace", "(Global Scope)", null, 0, 4, 0, 0, 60));
            var missing = Ent("|Namespace|(Global Scope)|0", DiffRule.MissingInNew);

            var excluded = Lines("// header", "#ifdef NOTDEFINED", "FUNCTION F()", "    RETURN 1", "#endif");
            Assert.Equal("xsparser:Q20", Cause(GlobalScope(), F(), missing, excluded));
            var comments = Lines("// header", "/*", "FUNCTION F()", "*/");
            Assert.Equal("xsparser:Q75", Cause(GlobalScope(), F(), Ent("|Namespace|(Global Scope)|0", DiffRule.MissingInNew), comments));
            // active code: not the shape (the old side would have entities)
            Assert.Equal("unattributed", Cause(GlobalScope(), F(), Ent("|Namespace|(Global Scope)|0", DiffRule.MissingInNew), Lines("FUNCTION F()", "    RETURN 1")));
            // another old entity besides it, or an entity on the new side
            var two = F(X("Namespace", "(Global Scope)", null, 0, 4, 0, 0, 60), X("Function", "F", null, 2, 3, 10, 30, 50));
            Assert.NotEqual("xsparser:Q20", Cause(two, F(), Ent("|Namespace|(Global Scope)|0", DiffRule.MissingInNew), excluded));
            Assert.NotEqual("xsparser:Q20", Cause(GlobalScope(), F(X("Function", "F", null, 2, 3, 10, 30, 50)), Ent("|Namespace|(Global Scope)|0", DiffRule.MissingInNew), excluded));
        }

        /// <summary>
        /// Q21: a /// doc comment in front of an #ifdef ... #else region is lost for the entity of the active branch;
        /// the new side attaches it across the excluded text (SharedFileStream XsWin32FileStream, XPP Abstract/DataObject NoMethod).
        /// </summary>
        [Fact]
        public void Attribute_DocCommentAcrossExcludedBranch_IsQ21()
        {
            var source = Lines("BEGIN NAMESPACE N", "    /// <summary/>", "#ifdef NOTDEFINED", "    CLASS A INHERIT B", "#else", "    CLASS A", "#endif",
                "    END CLASS", "END NAMESPACE");
            var old = F(X("Namespace", "N", null, 0, 8, 13, 0, 150), X("Class", "A", null, 5, 7, 13, 100, 130));
            var nuA = X("Class", "A", null, 5, 7, 13, 100, 130, "<summary/>");
            nuA.StartOfXmlComments = 1;
            var nu = F(X("Namespace", "N", null, 0, 8, 13, 0, 150), nuA);
            Assert.Equal(new[] { "xsparser:Q21", "xsparser:Q21" }, Causes(old, nu, source,
                Ent("|Class|A|0", field: "xmlComments", oldValue: null, newValue: "<summary/>", line: 6),
                Ent("|Class|A|0", field: "startOfXmlComments", oldValue: "0", newValue: "1", line: 6)));

            // no excluded line between the doc comment and the entity: not the quirk
            var plain = Lines("BEGIN NAMESPACE N", "    /// <summary/>", "", "", "", "    CLASS A", "", "    END CLASS", "END NAMESPACE");
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(old, nu, plain,
                Ent("|Class|A|0", field: "xmlComments", oldValue: null, newValue: "<summary/>", line: 6),
                Ent("|Class|A|0", field: "startOfXmlComments", oldValue: "0", newValue: "1", line: 6)));
        }

        [Fact]
        public void Attribute_LastEntityAtEofInsideIfRegion_IsQ3Q12()
        {
            // SharedFileStream GetFileSizeEx: the last member sits in the #else branch; its old end is the end of the file
            var source = Lines("CLASS C", "#ifdef NOTDEFINED", "    METHOD A()", "#else", "    METHOD B()", "#endif", "END CLASS");
            int last = source.TrimEnd().Length - 1;
            var old = F(X("Class", "C", null, 0, 6, 9, 0, last), X("Method", "B", "C", 4, 6, 9, 60, last));
            Assert.Equal("xsparser:Q3/Q12", Cause(old, F(), Ent("C|Method|B|0", field: "span.stop", oldValue: last.ToString(), newValue: "70", line: 5), source));
            // not the last entity: the if-region rule stays
            var notLast = F(X("Class", "C", null, 0, 6, 9, 0, last), X("Method", "B", "C", 4, 6, 9, 60, last), X("Method", "Z", "C", 6, 6, 9, last, last));
            Assert.Equal("if-region", Cause(notLast, F(), Ent("C|Method|B|0", field: "span.stop", oldValue: last.ToString(), newValue: "70", line: 5), source));
        }

        [Fact]
        public void Attribute_GlobalAliasStatementBlock_IsQ68()
        {
            // R925: XsParser opens an unclosed Global block for the statement GLOBAL::System.Console.WriteLine(); an enclosing IF loses
            // its ENDIF to it
            var source = Lines("FUNCTION F()", "    IF x", "        GLOBAL::System.Console.WriteLine()", "    ENDIF", "    GLOBAL y := 1");
            int ifStart = source.IndexOf("IF x", StringComparison.Ordinal);
            int global = source.IndexOf("GLOBAL::", StringComparison.Ordinal);
            int endif = source.IndexOf("ENDIF", StringComparison.Ordinal);
            int globalY = source.IndexOf("GLOBAL y", StringComparison.Ordinal);
            var old = TwoFunctions();
            old.Blocks.Add(B("If", "IF", ifStart, 1, false));
            old.Blocks.Add(B("Global", "GLOBAL", global, 2, false));
            old.Blocks.Add(B("Global", "GLOBAL", globalY, 4, false));
            var nu = F();
            nu.Blocks.Add(B("If", "IF", ifStart, 1, true, ("Endif", endif, 3)));

            Assert.Equal(new[] { "xsparser:Q68", "xsparser:Q68", "xsparser:Q68", "unattributed" }, Causes(old, nu, source,
                Blk(global), BlkValue(ifStart, "children[0]", null, "Endif"), BlkValue(ifStart, "closed", "false", "true"), Blk(globalY)));
        }

        [Fact]
        public void Attribute_TupleTypes_AreQ69()
        {
            // C893: FUNCTION GetTuple3(t2 AS Tuple(INT,STRING)) AS (INT,LOGIC,INT); FUNCTION GetTupleByRef(t2 OUT TUPLE(INT, STRING),
            // t3 REF (INT,LOGIC,INT)) AS VOID; XsParser reads no tuple type and loses the rest of the header
            var oldGet = E("Function", "GetTuple3", startLine: 0, endLine: 2, start: 0, stop: 60);
            oldGet.TypeName = "USUAL";
            oldGet.Parameters.Add(new IdeParameter { Name = "t2", TypeName = "Tuple" });
            var newGet = E("Function", "GetTuple3", startLine: 0, endLine: 2, start: 0, stop: 60);
            newGet.TypeName = "(INT,LOGIC,INT)";
            newGet.Parameters.Add(new IdeParameter { Name = "t2", TypeName = "Tuple(INT,STRING)" });
            var oldRef = E("Function", "GetTupleByRef", startLine: 3, endLine: 5, start: 70, stop: 140);
            oldRef.TypeName = "USUAL";
            oldRef.Parameters.Add(new IdeParameter { Name = "t2", TypeName = "TUPLE" });
            var newRef = E("Function", "GetTupleByRef", startLine: 3, endLine: 5, start: 70, stop: 140);
            newRef.TypeName = "VOID";
            newRef.Parameters.Add(new IdeParameter { Name = "t2", TypeName = "TUPLE(INT, STRING)" });
            newRef.Parameters.Add(new IdeParameter { Name = "t3", TypeName = "(INT,LOGIC,INT)" });
            var oldPlain = E("Function", "Plain", startLine: 6, endLine: 8, start: 150, stop: 200);
            oldPlain.TypeName = "USUAL";
            var newPlain = E("Function", "Plain", startLine: 6, endLine: 8, start: 150, stop: 200);
            newPlain.TypeName = "INT";
            var old = F(oldGet, oldRef, oldPlain, E("Function", "Start", startLine: 10, endLine: 20, start: 210, stop: 500));
            var nu = F(newGet, newRef, newPlain, E("Function", "Start", startLine: 10, endLine: 20, start: 210, stop: 500));
            const string start = "|Function|Start|0|local|";

            var causes = Causes(old, nu, "",
                Ent("|Function|GetTuple3|0", field: "typeName", oldValue: "USUAL", newValue: "(INT,LOGIC,INT)"),
                Ent("|Function|GetTuple3|0", field: "parameters[0].typeName", oldValue: "Tuple", newValue: "Tuple(INT,STRING)"),
                Ent("|Function|GetTuple3|0", field: "parameters[0].span.stop", oldValue: "854", newValue: "866"),
                Ent("|Function|GetTuple3|0", field: "sourceCode", oldValue: "FUNCTION GetTuple3(t2 AS Tuple", newValue: "FUNCTION GetTuple3(t2 AS Tuple(INT,STRING) ) AS (INT,LOGIC,INT)"),
                Ent("|Function|GetTupleByRef|0", field: "typeName", oldValue: "USUAL", newValue: "VOID"),
                Ent("|Function|GetTupleByRef|0", field: "parameters[1]", oldValue: null, newValue: "t3"),
                Loc(start + "t2|0", DiffRule.Value, "typeName", "Tuple", "Tuple(INT,STRING)"),
                Loc(start + "t2|0", DiffRule.Value, "span.stop", "60", "72"),
                Loc(start + "t3|0", DiffRule.Value, "typeName", "OBJECT", "(i1 AS INT,i2 AS LOGIC,i3 AS INT)"),
                // no tuple: a lost return type and a local's type are something else
                Ent("|Function|Plain|0", field: "typeName", oldValue: "USUAL", newValue: "INT"),
                Loc(start + "x|0", DiffRule.Value, "typeName", "OBJECT", "(INT)"));

            Assert.Equal(new[]
            {
                "xsparser:Q69", "xsparser:Q69", "xsparser:Q69", "xsparser:Q69", "xsparser:Q69", "xsparser:Q69", "xsparser:Q69", "xsparser:Q69",
                "xsparser:Q69", "unattributed", "unattributed",
            }, causes);
        }

        /// <summary>Cause-rule tightening: negative cases of Q52, Q55, Q47 and Q64 (without a block lambda), the Q53 CATCH name.</summary>
        [Fact]
        public void Attribute_StatementQuirks_Negatives()
        {
            var source = Lines("FUNCTION F()", "    LOCAL TO := 1", "    CATCH TO oErr", "    BEGIN LOCK o", "    LOCAL lOk := Do(x)",
                "    CATCH e AS Exception WHEN e IS Foo VAR f", "    CATCH TO z");
            var old = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 500));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("TO", 1), L("lOk", 4, typeName: "OBJECT") };
            old.Blocks.Add(B("Try", "TRY", 10, 1, true, ("Catch", 20, 2), ("Catch", 60, 5), ("Catch", 90, 6)));
            var nu = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 500));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("oErr", 2), L("o", 3), L("lOk", 4, typeName: "LOGIC"), L("f", 5), L("z", 6) };
            const string owner = "|Function|F|0|local|";

            var causes = Causes(old, nu, source,
                Loc(owner + "TO|0"),                                    // a local TO that is not on a CATCH TO line
                Loc(owner + "oErr|0", DiffRule.ExtraInNew),             // CATCH TO without an old TO local on its line: Q53 (TO and the name)
                Loc(owner + "o|0", DiffRule.ExtraInNew),                // BEGIN LOCK is no BEGIN USING / FIXED
                Loc(owner + "lOk|0", DiffRule.Value, "typeName", "OBJECT", "LOGIC"),   // no block lambda on the line
                Loc(owner + "f|0", DiffRule.ExtraInNew),                // not the name behind CATCH (Q53 checks it)
                Loc(owner + "z|0", DiffRule.ExtraInNew));
            Assert.Equal(new[] { "unattributed", "xsparser:Q53", "unattributed", "unattributed", "unattributed", "xsparser:Q53" }, causes);

            // Q47: only INIT/EXIT in front of PROCEDURE/FUNCTION, only blockTokens[0]
            var oldProc = X("Procedure", "P", null, 3, 8, 0, 137, 300, null, null, "PROCEDURE");
            var newProc = X("Procedure", "P", null, 3, 8, 0, 137, 300, null, null, "FUNCTION");
            var oldInit = X("Procedure", "Q", null, 10, 12, 0, 310, 400, null, null, "INIT", "PROCEDURE");
            var newInit = X("Procedure", "Q", null, 10, 12, 0, 310, 400, null, null, "METHOD", "PROCEDURE");
            Assert.Equal(new[] { "unattributed", "unattributed", "unattributed" }, Causes(F(oldProc, oldInit, E("Function", "G", startLine: 20, endLine: 22, start: 500, stop: 550)),
                F(newProc, newInit, E("Function", "G", startLine: 20, endLine: 22, start: 500, stop: 550)), "",
                Ent("|Procedure|P|0", field: "blockTokens[0].type", oldValue: "PROCEDURE", newValue: "FUNCTION"),
                Ent("|Procedure|Q|0", field: "blockTokens[0].type", oldValue: "INIT", newValue: "METHOD"),
                Ent("|Procedure|Q|0", field: "blockTokens[1].type", oldValue: "PROCEDURE", newValue: "FUNCTION")));
        }

        /// <summary>
        /// Q71 (corpus lines: OOP.prg, XMLFunctions.prg, PropertyContainer.prg, AdsColumn.prg, ...):
        /// XsParser reads a statement line with an OUT token only for its inline OUT locals, so the declared local is lost.
        /// </summary>
        [Fact]
        public void Attribute_DeclarationWithOutArgument_IsQ71()
        {
            var source = Lines("FUNCTION F()", "    VAR nResult := XMLDocOpenFile(c, OUT nErr)", "    local lOk := Send(o, out var result) as logic",
                "    VAR x := G(y)", "    H(OUT VAR z)");
            var old = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 500));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("result", 2) };
            var nu = F(E("Function", "F", startLine: 0, endLine: 20, start: 0, stop: 500));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("nResult", 1), L("lOk", 2), L("result", 2), L("x", 3), L("z", 4) };
            const string owner = "|Function|F|0|local|";

            // x: no OUT on its line; z: an inline OUT local, which XsParser does declare
            Assert.Equal(new[] { "xsparser:Q71", "xsparser:Q71", "unattributed", "unattributed" }, Causes(old, nu, source,
                Loc(owner + "nResult|0", DiffRule.ExtraInNew), Loc(owner + "lOk|0", DiffRule.ExtraInNew), Loc(owner + "x|0", DiffRule.ExtraInNew),
                Loc(owner + "z|0", DiffRule.ExtraInNew)));
        }

        [Fact]
        public void Attribute_LocalFunctionNamespace_IsQ62OnlyWithTheTypeNamespace()
        {
            // Q62: New is the namespace of the local function's type, ".", Old
            var oldType = X("Class", "ArrayTests", null, 0, 20, 9, 0, 500);
            var newType = X("Class", "ArrayTests", null, 0, 20, 9, 0, 500);
            newType.Namespace = "XSharp.RT.Tests";
            var old = F(oldType, E("Method", "AsortFuncTest", "ArrayTests", 2, 10, 20, 300), E("LocalFunc", "SortFunc", "ArrayTests", 4, 8, 60, 200));
            var nu = F(newType, E("Method", "AsortFuncTest", "ArrayTests", 2, 10, 20, 300), E("LocalFunc", "SortFunc", "ArrayTests", 4, 8, 60, 200));
            Assert.Equal(new[] { "xsparser:Q62", "unattributed" }, Causes(old, nu, "",
                Ent("ArrayTests|LocalFunc|SortFunc|0", field: "namespace", oldValue: "ArrayTests.AsortFuncTest", newValue: "XSharp.RT.Tests.ArrayTests.AsortFuncTest"),
                Ent("ArrayTests|LocalFunc|SortFunc|0", field: "namespace", oldValue: "ArrayTests.AsortFuncTest", newValue: "Other.ArrayTests.AsortFuncTest")));
        }

        [Fact]
        public void Attribute_NextIsUsing_IsQ14aOnlyForHeaderRange()
        {
            // the USING form of Q14a needs the old range to be the header (XsParser added the USING without WithEnd, so the
            // entity kept the range of its own header); a function whose old range runs over its body is something else
            var old = F(X("VODefine", "D", null, 0, 0, 41, 0, 41), X("Function", "F", null, 1, 6, 10, 43, 120), X("Using", "System.Reflection", null, 8, 8, 22, 130, 152),
                X("Function", "G", null, 10, 12, 3, 160, 200));
            old.Entities[1].SourceCode = "FUNCTION F() AS INT";
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("a", 2) };
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(old, F(), "",
                Ent("|Function|F|0", field: "span.stop", oldValue: "120", newValue: "110"), Loc("|Function|F|0|local|b|0", DiffRule.ExtraInNew)));
            // header-only (one line, no locals): Q14a
            var header = F(X("Function", "F", null, 1, 1, 19, 43, 61), X("Using", "System.Reflection", null, 8, 8, 22, 130, 152), X("Function", "G", null, 10, 12, 3, 160, 200));
            header.Entities[0].SourceCode = "FUNCTION F() AS INT";
            Assert.Equal(new[] { "xsparser:Q14a", "xsparser:Q14a" }, Causes(header, F(), "",
                Ent("|Function|F|0", field: "span.stop", oldValue: "61", newValue: "110"), Loc("|Function|F|0|local|b|0", DiffRule.ExtraInNew)));
        }

        [Fact]
        public void Attribute_W3TestGaps_Q41Q42Q43()
        {
            // Q41: the kind or the occurrence must be equal too
            var kind = Causes(PartialParts(true, "TestClass"), PartialParts(true, "TESTCLASS"), "",
                Ent("TestClass|Destructor|.dtor|0", DiffRule.MissingInNew), Ent("TESTCLASS|Method|.dtor|0", DiffRule.ExtraInNew));
            Assert.DoesNotContain("xsparser:Q41", kind);
            var occurrence = Causes(PartialParts(true, "TestClass"), PartialParts(true, "TESTCLASS"), "",
                Ent("TestClass|Destructor|.dtor|0", DiffRule.MissingInNew), Ent("TESTCLASS|Destructor|.dtor|1", DiffRule.ExtraInNew));
            Assert.DoesNotContain("xsparser:Q41", occurrence);

            // Q42: every accessor keyword; a closed flip whose new last child is no End, and a children diff with an old child, are not Q42
            var old = TwoFunctions();
            var nu = F();
            int start = 10;
            foreach (var accessor in new[] { "Set", "Add", "Remove", "Init" })
            {
                old.Blocks.Add(Block(accessor, start, false));
                nu.Blocks.Add(Block(accessor, start, true, "End"));
                start += 100;
            }
            old.Blocks.Add(Block("Get", 900, false));
            nu.Blocks.Add(Block("Get", 900, true, "Else"));
            Assert.Equal(new[] { "xsparser:Q42", "xsparser:Q42", "xsparser:Q42", "xsparser:Q42", "unattributed", "unattributed" }, Causes(old, nu, "",
                BlkValue(10, "children[0]", null, "End"), BlkValue(110, "closed", "false", "true"), BlkValue(210, "children[0]", null, "End"),
                BlkValue(310, "closed", "false", "true"), BlkValue(900, "closed", "false", "true"), BlkValue(10, "children[0]", "Else", "End")));

            // Q43: exactly one more modifier, Const; the CONST line in any case
            var global = F(E("VOGlobal", "ggg", start: 0, stop: 20), E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));
            Assert.Equal("xsparser:Q43", Cause(global, F(), Ent("|VOGlobal|ggg|0", field: "modifiers", oldValue: "Public", newValue: "Const, Public"), "global   const ggg := 1\r\n"));
            Assert.Equal("unattributed", Cause(global, F(), Ent("|VOGlobal|ggg|0", field: "modifiers", oldValue: "Public", newValue: "Const, Public, Static"), "GLOBAL CONST ggg := 1\r\n"));
            Assert.Equal("unattributed", Cause(global, F(), Ent("|VOGlobal|ggg|0", field: "typeName", oldValue: "Public", newValue: "Const, Public"), "GLOBAL CONST ggg := 1\r\n"));
        }

        [Fact]
        public void Attribute_InitializerCutAtIs_NeedsTheSourceLine()
        {
            // Q50 checks the old element's line for "<value> IS <type>"
            var source = Lines("GLOBAL dw2 := 512 AS DWORD", "", "", "FUNCTION F()", "    LOCAL t := SELF AS CdxTagList");
            var old = F(E("VOGlobal", "dw2", start: 0, stop: 20), E("Function", "F", start: 30, stop: 90, startLine: 3, endLine: 6),
                E("Function", "G", start: 100, stop: 150, startLine: 10, endLine: 12));
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("t", 4) };
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(old, F(), source,
                Ent("|VOGlobal|dw2|0", field: "value", oldValue: "512", newValue: "512 IS DWORD"),
                Loc("|Function|F|0|local|t|0", DiffRule.Value, "expression", "SELF", "SELF IS CdxTagList")));
        }

        [Fact]
        public void Attribute_LastTypeToEof_NewEndNotBeforeLastChild()
        {
            // the Q5 EOF form needs the new end at or after the start of the type's last old child entity
            var source = "VOSTRUCT P\r\nMEMBER x AS INT\r\nMEMBER y AS INT\r\n\r\nFUNCTION G()\r\nRETURN\r\n";
            var old = F(X("VOStruct", "P", null, 0, 7, 0, 0, 68), X("Field", "x", "P", 1, 1, 14, 12, 26), X("Field", "y", "P", 2, 2, 14, 29, 43),
                X("Function", "G", null, 4, 5, 5, 48, 67));
            var newEnd = F(X("VOStruct", "P", null, 0, 2, 15, 0, 43));
            Assert.Equal("xsparser:Q5", Cause(old, newEnd, Ent("|VOStruct|P|0", field: "span.endLine", oldValue: "7", newValue: "2"), source));
            var shortEnd = F(X("VOStruct", "P", null, 0, 1, 15, 0, 26));
            Assert.Equal("unattributed", Cause(old, shortEnd, Ent("|VOStruct|P|0", field: "span.endLine", oldValue: "7", newValue: "1"), source));
        }

        // ---- remaining rules -----------------------------------------------------------

        /// <summary>
        /// Q4, the namespace form (C116, C149, C407, State.prg IsExternalInit, ...): a memberless class as the last entity of a BEGIN
        /// NAMESPACE ends for XsParser at the EOS of the END NAMESPACE line (the next entity's WithEnd(tokenBefore) crosses it).
        /// </summary>
        [Fact]
        public void Attribute_ClassPastEndNamespace_IsQ4()
        {
            var source = Lines("BEGIN NAMESPACE N", "CLASS C", "END CLASS", "END NAMESPACE", "", "CLASS D", "END CLASS");
            int c = source.IndexOf("CLASS C", StringComparison.Ordinal);
            int endClass = source.IndexOf("END CLASS", StringComparison.Ordinal);
            int endNs = source.IndexOf("END NAMESPACE", StringComparison.Ordinal);
            int d = source.IndexOf("CLASS D", StringComparison.Ordinal);
            IdeFile Old(int classStop)
            {
                var ns = X("Namespace", "N", null, 0, 3, 13, 0, endNs + 12);
                ns.BlockTokens.Add(new IdeToken { Type = "BEGIN", Start = 0, Line = 0 });
                ns.BlockTokens.Add(new IdeToken { Type = "END", Start = endNs, Line = 3 });
                return F(ns, X("Class", "C", null, 1, 3, 15, c, classStop), X("Class", "D", null, 5, 6, 9, d, source.Length - 3));
            }
            var nu = F(X("Class", "C", null, 1, 2, 9, c, endClass + 8));
            Assert.Equal("xsparser:Q4", Cause(Old(endNs + 14), nu, Ent("|Class|C|0", field: "span.stop", oldValue: (endNs + 14).ToString(), newValue: (endClass + 8).ToString()), source));
            // an old end before the END NAMESPACE line is something else
            Assert.Equal("unattributed", Cause(Old(endClass + 10), nu, Ent("|Class|C|0", field: "span.stop", oldValue: (endClass + 10).ToString(), newValue: (endClass + 8).ToString()), source));
        }

        /// <summary>Q26, the file-wide form (R930): a FUNCTION pops XsParser's file-wide NAMESPACE, the class behind it gets no namespace.</summary>
        [Fact]
        public void Attribute_FileWideNamespacePopped_IsQ26()
        {
            var ns = X("Namespace", "Test", null, 0, 7, 0, 0, 90);
            ns.BlockTokens.Add(new IdeToken { Type = "NAMESPACE", Start = 0, Line = 0 });
            var popped = F(ns, X("Function", "Start", null, 1, 5, 6, 16, 80), X("Class", "Foo", null, 8, 9, 9, 96, 115, null, null, "CLASS", "END", "CLASS"));
            Assert.Equal("xsparser:Q26", Cause(popped, F(), Ent("|Class|Foo|0", field: "namespace", oldValue: null, newValue: "Test")));
            // no global member between the namespace and the class: something else
            var notPopped = F(ns, X("Class", "Foo", null, 8, 9, 9, 96, 115, null, null, "CLASS", "END", "CLASS"));
            Assert.Equal("unattributed", Cause(notPopped, F(), Ent("|Class|Foo|0", field: "namespace", oldValue: null, newValue: "Test")));
        }

        /// <summary>Q46 for a type of any kind (unsafe.prg CLASS VOBitmaps behind VOSTRUCT PALETTEENTRY inside BEGIN NAMESPACE XSharp.VO).</summary>
        [Fact]
        public void Attribute_ClassBehindVoStruct_IsQ46()
        {
            IdeFile Old(string previousKind)
            {
                var ns = X("Namespace", "N", null, 0, 9, 13, 0, 200, null, null, "BEGIN", "NAMESPACE", "END", "NAMESPACE");
                return F(ns, X(previousKind, "A", null, 1, 2, 0, 20, 60), X("Class", "C", null, 3, 4, 9, 62, 90));
            }
            Assert.Equal("xsparser:Q46", Cause(Old("VOStruct"), F(), Ent("|Class|C|0", field: "namespace", oldValue: null, newValue: "N")));
            Assert.Equal("unattributed", Cause(Old("Class"), F(), Ent("|Class|C|0", field: "namespace", oldValue: null, newValue: "N")));
        }

        /// <summary>
        /// Q16, the split form (NtxOrderNavigate.prg nRes, Xml.prg nFraction): the comma behind the cut expression starts another
        /// declarator for XsParser, a local named nRes; the missing local and the occurrence shift it causes.
        /// </summary>
        [Fact]
        public void Attribute_LocalSplitAtComparison_IsQ16()
        {
            IdeLocal Local(string name, int line, int column, string? expression)
                => new IdeLocal { Name = name, Expression = expression, Span = new IdeSpan { StartLine = line, EndLine = line, StartColumn = column, Start = column, Stop = column + 3 } };
            IdeFile Old(string text)
            {
                var old = F(E("Function", "F", startLine: 0, endLine: 5, start: 0, stop: 300), E("Function", "G", startLine: 10, endLine: 12, start: 400, stop: 450));
                int split = text.Split(new[] { "\r\n" }, StringSplitOptions.None)[1].LastIndexOf("nRes", StringComparison.Ordinal);
                old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { Local("lBOF", 1, 8, "IIF(x, nRes > 0"), Local("nRes", 1, split, null), Local("nRes", 2, 8, "G()") };
                return old;
            }
            var nu = F(E("Function", "F", startLine: 0, endLine: 5, start: 0, stop: 300), E("Function", "G", startLine: 10, endLine: 12, start: 400, stop: 450));
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { Local("lBOF", 1, 8, "IIF(x, nRes > 0, nRes < 0)"), Local("nRes", 2, 8, "G()") };
            const string owner = "|Function|F|0|local|nRes|";
            var source = Lines("FUNCTION F()", "    VAR lBOF := IIF(x, nRes > 0, nRes < 0)", "    VAR nRes := G()");
            Assert.Equal(new[] { "xsparser:Q16", "xsparser:Q16" }, Causes(Old(source), nu, source,
                Loc(owner + "0", DiffRule.Value, "span.startLine", "1", "2"), Loc(owner + "1")));
            // a comma without a comparison in front of it: a declarator list, not the quirk
            var plain = Lines("FUNCTION F()", "    VAR lBOF := IIF(x, nRes, nRes)", "    VAR nRes := G()");
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(Old(plain), nu, plain,
                Loc(owner + "0", DiffRule.Value, "span.startLine", "1", "2"), Loc(owner + "1")));
            // a comparison in front of a comma at nesting 0 is a real second declarator (LOCAL a := x > 0, b); a new side
            // without that local is a new-parser error, not the quirk
            var declarators = Lines("FUNCTION F()", "    LOCAL a := x > 0, nRes", "    VAR nRes := G()");
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(Old(declarators), nu, declarators,
                Loc(owner + "0", DiffRule.Value, "span.startLine", "1", "2"), Loc(owner + "1")));
            // the open bracket is counted outside string literals: "(" in a string does not open one
            var quoted = Lines("FUNCTION F()", "    LOCAL a := \"(\" > c, nRes", "    VAR nRes := G()");
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(Old(quoted), nu, quoted,
                Loc(owner + "0", DiffRule.Value, "span.startLine", "1", "2"), Loc(owner + "1")));
        }

        /// <summary>Q79 (C431): XsParser opens blocks for the block keywords in the result text of a #command directive.</summary>
        [Fact]
        public void Attribute_DirectiveResultBlocks_AreQ79()
        {
            var source = Lines("#command PROP <n> => PROPERTY <n> AS INT;;", "    GET;;", "        RETURN 1;;", "    END GET", "FUNCTION F()", "    IF x",
                "    ENDIF");
            int property = source.IndexOf("PROPERTY", StringComparison.Ordinal);
            int get = source.IndexOf("GET", StringComparison.Ordinal);
            int ifStart = source.IndexOf("IF x", StringComparison.Ordinal);
            var old = F(X("Command", "PROP", null, 0, 3, 11, 0, 40), X("Function", "F", null, 4, 6, 9, ifStart - 18, source.Length - 3),
                X("Function", "G", null, 8, 9, 0, source.Length + 10, source.Length + 30));
            old.Blocks.Add(B("Property", "PROPERTY", property, 0, false));
            old.Blocks.Add(B("Get", "GET", get, 1, true));
            old.Blocks.Add(B("If", "IF", ifStart, 5, false));
            // the IF block outside the directive is not explained
            Assert.Equal(new[] { "xsparser:Q79", "xsparser:Q79", "unattributed" }, Causes(old, F(), source, Blk(property), Blk(get), Blk(ifStart)));
        }

        /// <summary>
        /// Q73, the blocks form (C831): XsParser clears its block stack at the STRUCTURE entity it makes of a COPY STRUCTURE line, so the
        /// IF around it loses its END IF.
        /// </summary>
        [Fact]
        public void Attribute_BlockAcrossCopyStructure_IsQ73()
        {
            var source = Lines("FUNCTION F()", "    IF x", "        COPY STRUCTURE TO y", "    END IF", "    RETURN", "FUNCTION G()", "    RETURN");
            int ifStart = source.IndexOf("IF x", StringComparison.Ordinal);
            int copy = source.IndexOf("COPY", StringComparison.Ordinal);
            int endIf = source.IndexOf("END IF", StringComparison.Ordinal);
            int g = source.IndexOf("FUNCTION G", StringComparison.Ordinal);
            IdeFile Old(bool structure)
            {
                var old = structure
                    ? F(X("Function", "F", null, 0, 1, 8, 0, copy - 1), X("Structure", "TO", null, 2, 4, 10, copy, g - 2), X("Function", "G", null, 5, 6, 10, g, source.Length - 3))
                    : F(X("Function", "F", null, 0, 4, 10, 0, g - 2), X("Function", "G", null, 5, 6, 10, g, source.Length - 3));
                old.Blocks.Add(B("If", "IF", ifStart, 1, false));
                return old;
            }
            var nu = F(X("Function", "F", null, 0, 4, 10, 0, g - 2), X("Function", "G", null, 5, 6, 10, g, source.Length - 3));
            nu.Blocks.Add(B("If", "IF", ifStart, 1, true, ("End If", endIf, 3), ("End If", endIf + 4, 3)));
            Assert.Equal(new[] { "xsparser:Q73", "xsparser:Q73", "xsparser:Q73" }, Causes(Old(true), nu, source,
                Ent("|Structure|TO|0", DiffRule.MissingInNew), BlkValue(ifStart, "children[0]", null, "End If"), BlkValue(ifStart, "closed", "false", "true")));
            // without XsParser's STRUCTURE entity the lost END IF is something else
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(Old(false), nu, source,
                BlkValue(ifStart, "children[0]", null, "End If"), BlkValue(ifStart, "closed", "false", "true")));
        }

        /// <summary>
        /// Q80 (DBOrderSpec.prg PROPERTY __DBF): XsParser reads the member line as a statement of the method before it (PROPERTY opens
        /// a block there): the new property, the old block and the old end of the method that runs over the line.
        /// </summary>
        [Fact]
        public void Attribute_MemberLineReadAsStatement_IsQ80()
        {
            var source = Lines("CLASS C", "METHOD M() AS LOGIC", "    RETURN TRUE", "PROPERTY __DBF AS INT GET 1", "METHOD X() AS VOID", "    RETURN", "END CLASS");
            int m = source.IndexOf("METHOD M", StringComparison.Ordinal);
            int ret = source.IndexOf("RETURN TRUE", StringComparison.Ordinal);
            int prop = source.IndexOf("PROPERTY", StringComparison.Ordinal);
            int x = source.IndexOf("METHOD X", StringComparison.Ordinal);
            IdeFile Old(bool block)
            {
                var old = F(X("Class", "C", null, 0, 6, 9, 0, source.Length - 3, null, null, "CLASS", "END", "CLASS"), X("Method", "M", "C", 1, 3, 27, m, x - 3),
                    X("Method", "X", "C", 4, 5, 10, x, source.Length - 14));
                if (block)
                {
                    old.Blocks.Add(B("Property", "PROPERTY", prop, 3, false));
                }
                return old;
            }
            var property = X("Property", "__DBF", "C", 3, 3, 27, prop, x - 3);
            property.BlockTokens.Add(new IdeToken { Type = "PROPERTY", Start = prop, Line = 3 });
            var nu = F(X("Class", "C", null, 0, 6, 9, 0, source.Length - 3, null, null, "CLASS", "END", "CLASS"), X("Method", "M", "C", 1, 2, 15, m, ret + 12),
                property, X("Method", "X", "C", 4, 5, 10, x, source.Length - 14));
            IdeDiff[] Diffs() => new[]
            {
                Ent("C|Property|__DBF|0", DiffRule.ExtraInNew), Blk(prop),
                Ent("C|Method|M|0", field: "span.stop", oldValue: (x - 3).ToString(), newValue: (ret + 12).ToString()),
                Ent("C|Method|M|0", field: "span.endLine", oldValue: "3", newValue: "2"),
            };
            Assert.Equal(new[] { "xsparser:Q80", "xsparser:Q80", "xsparser:Q80", "xsparser:Q80" }, Causes(Old(true), nu, source, Diffs()));
            // no old block at the property's keyword: XsParser did not read the line as a statement
            var causes = Causes(Old(false), nu, source, Diffs());
            Assert.Equal(new[] { "unattributed", "unattributed", "unattributed" }, new[] { causes[0], causes[2], causes[3] });
        }

        /// <summary>
        /// Q80 needs XsParser's mechanism, not only its consequence: the same shape as
        /// <see cref="Attribute_MemberLineReadAsStatement_IsQ80"/> with a property name that abbreviates no #translate word of the
        /// standard header (<c>__ABC</c>, <c>__DBFX</c>, a three-character <c>__D</c>) is what a new-parser error looks like that takes a
        /// statement line for a member start: no Q80.
        /// </summary>
        [Theory]
        [InlineData("__ABC")]
        [InlineData("__DBFX")]
        [InlineData("__D")]
        public void Attribute_MemberLineWithoutTranslateWord_IsNotQ80(string name)
        {
            var source = Lines("CLASS C", "METHOD M() AS LOGIC", "    RETURN TRUE", "PROPERTY " + name + " AS INT GET 1", "METHOD X() AS VOID", "    RETURN", "END CLASS");
            int m = source.IndexOf("METHOD M", StringComparison.Ordinal);
            int ret = source.IndexOf("RETURN TRUE", StringComparison.Ordinal);
            int prop = source.IndexOf("PROPERTY", StringComparison.Ordinal);
            int x = source.IndexOf("METHOD X", StringComparison.Ordinal);
            var old = F(X("Class", "C", null, 0, 6, 9, 0, source.Length - 3, null, null, "CLASS", "END", "CLASS"), X("Method", "M", "C", 1, 3, 27, m, x - 3),
                X("Method", "X", "C", 4, 5, 10, x, source.Length - 14));
            old.Blocks.Add(B("Property", "PROPERTY", prop, 3, false));
            var property = X("Property", name, "C", 3, 3, 27, prop, x - 3);
            property.BlockTokens.Add(new IdeToken { Type = "PROPERTY", Start = prop, Line = 3 });
            var nu = F(X("Class", "C", null, 0, 6, 9, 0, source.Length - 3, null, null, "CLASS", "END", "CLASS"), X("Method", "M", "C", 1, 2, 15, m, ret + 12),
                property, X("Method", "X", "C", 4, 5, 10, x, source.Length - 14));
            var causes = Causes(old, nu, source,
                Ent("C|Property|" + name + "|0", DiffRule.ExtraInNew), Blk(prop),
                Ent("C|Method|M|0", field: "span.stop", oldValue: (x - 3).ToString(), newValue: (ret + 12).ToString()),
                Ent("C|Method|M|0", field: "span.endLine", oldValue: "3", newValue: "2"));
            Assert.DoesNotContain("xsparser:Q80", causes);
        }

        /// <summary>
        /// Q115: a difference on a line the oracle claimed as a UDC statement (FoxPro <c>Assert(x)</c>, the header #command ASSERT, inside
        /// an IF block): the block the old side files at its first token, and one that starts inside its continuation line. Not Q115 without
        /// the new side's command lines, on an unclaimed line, or for an element on the line of the IF.
        /// </summary>
        [Fact]
        public void Q115_ClaimedAssertLine()
        {
            var source = Lines("FUNCTION F()", "IF x", "    Assert(x) ;", "        .AND. y", "ENDIF");
            var newTree = XsIdeAdapter.Build(source, "a.prg", new IdeOptions { Dialect = "FoxPro", Blocks = true, Locals = true }, out var lines);
            var assertLine = Assert.Single(lines, l => l.Claimed);
            Assert.Equal(2, assertLine.Line);
            Assert.Equal(3, assertLine.EndLine);
            int ifStart = source.IndexOf("IF x", StringComparison.Ordinal);
            int asrt = source.IndexOf("Assert", StringComparison.Ordinal);
            int cont = source.IndexOf(".AND.", StringComparison.Ordinal);
            var old = F(X("Function", "F", null, 0, 4, 5, 0, source.Length - 2));
            IdeFile New()
            {
                var nu = F(X("Function", "F", null, 0, 4, 5, 0, source.Length - 2));
                nu.Blocks.Add(B("If", "IF", ifStart, 1, true));
                nu.Blocks.Add(B("Assert", "ASSERT", asrt, 2, false));
                nu.Blocks.Add(B("And", "AND", cont, 3, false));
                return nu;
            }
            IdeDiff[] Diffs() => new[] { Blk(asrt, DiffRule.ExtraInNew, line: 3), Blk(cont, DiffRule.ExtraInNew, line: 4), Blk(ifStart, DiffRule.ExtraInNew, line: 2) };
            string?[] Run(IReadOnlyList<IdeCommandLine>? commandLines)
            {
                var diffs = Diffs();
                CauseAttributor.Attribute(diffs, old, New(), OldFacts.Build(old, source), commandLines);
                return Array.ConvertAll(diffs, d => d.Cause);
            }
            Assert.Equal(new[] { "xsparser:Q115", "xsparser:Q115", "unattributed" }, Run(lines));
            Assert.DoesNotContain("xsparser:Q115", Run(null));
            Assert.DoesNotContain("xsparser:Q115", Run(new List<IdeCommandLine> { new IdeCommandLine { Line = 4, EndLine = 4, Known = true, Claimed = true } }));
            // a re-read statement (known, not claimed) is not a claim
            Assert.DoesNotContain("xsparser:Q115", Run(new List<IdeCommandLine> { new IdeCommandLine { Line = 2, EndLine = 3, Known = true } }));
        }

        /// <summary>Q15, the END form (R737 END CLASS&lt;TAB&gt;1): the END of an END line with more tokens is a UDC keyword for XsParser.</summary>
        [Fact]
        public void Attribute_EndLineWithMoreTokens_IsQ15()
        {
            var source = Lines("CLASS Foo", "    PUBLIC x AS INT", "END CLASS\t1", "", "CLASS Bar", "END CLASS // ok", "FUNCTION G()", "    RETURN");
            int endFoo = source.IndexOf("END CLASS\t", StringComparison.Ordinal);
            int endBar = source.IndexOf("END CLASS //", StringComparison.Ordinal);
            IdeEntity Type(string name, int startLine, int end, bool withEnd)
            {
                var t = X("Class", name, null, startLine, startLine + 1, 9, startLine * 10, end + 9);
                t.BlockTokens.Add(new IdeToken { Type = "CLASS", Start = startLine * 10, Line = startLine });
                if (withEnd)
                {
                    t.BlockTokens.Add(new IdeToken { Type = "END", Start = end, Line = startLine + 2 - (name == "Bar" ? 1 : 0) });
                    t.BlockTokens.Add(new IdeToken { Type = "CLASS", Start = end + 4, Line = startLine + 2 - (name == "Bar" ? 1 : 0) });
                }
                return t;
            }
            var old = F(Type("Foo", 0, endFoo, false), Type("Bar", 4, endBar, false), X("Function", "G", null, 6, 7, 10, source.Length - 30, source.Length - 3));
            var nu = F(Type("Foo", 0, endFoo, true), Type("Bar", 4, endBar, true), X("Function", "G", null, 6, 7, 10, source.Length - 30, source.Length - 3));
            Assert.Equal(new[] { "xsparser:Q15", "xsparser:Q15", "unattributed" }, Causes(old, nu, source,
                Ent("|Class|Foo|0", field: "blockTokens[1]", oldValue: null, newValue: "END@" + endFoo),
                Ent("|Class|Foo|0", field: "blockTokens[2]", oldValue: null, newValue: "CLASS@" + (endFoo + 4)),
                Ent("|Class|Bar|0", field: "blockTokens[1]", oldValue: null, newValue: "END@" + endBar)));
        }

        /// <summary>Q31 (C556): XsParser makes a Field named FIXED of EXPORT UNSAFE FIXED DIM buf[100] AS BYTE; the new side the field buf.</summary>
        [Fact]
        public void Attribute_FixedBufferField_IsQ31()
        {
            var fixedSource = Lines("STRUCTURE S", "    EXPORT UNSAFE FIXED DIM buf[100] AS BYTE", "END STRUCTURE", "FUNCTION G()", "    RETURN");
            var plainSource = Lines("STRUCTURE S", "    EXPORT FIXED AS INT", "END STRUCTURE", "FUNCTION G()", "    RETURN");
            IdeFile Old() => F(X("Structure", "S", null, 0, 2, 13, 0, 80), X("Field", "FIXED", "S", 1, 1, 21, 15, 35), X("Function", "G", null, 3, 4, 10, 100, 130));
            IdeFile New(string field) => F(X("Structure", "S", null, 0, 2, 13, 0, 80), X("Field", field, "S", 1, 1, 44, 21, 55), X("Function", "G", null, 3, 4, 10, 100, 130));
            Assert.Equal(new[] { "xsparser:Q31", "xsparser:Q31" }, Causes(Old(), New("buf"), fixedSource,
                Ent("S|Field|FIXED|0", DiffRule.MissingInNew), Ent("S|Field|buf|0", DiffRule.ExtraInNew)));
            // a field named Fixed (FIXED followed by AS): no fixed-size buffer
            Assert.Equal(new[] { "unattributed", "unattributed" }, Causes(Old(), New("Other"), plainSource,
                Ent("S|Field|FIXED|0", DiffRule.MissingInNew), Ent("S|Field|Other|0", DiffRule.ExtraInNew)));
        }

        /// <summary>
        /// Q81 (FptHeaders.prg 10_000, R892, UpdatePrg.prg, StringFunctions.prg): XsParser's texts come from the token texts, which
        /// drop the '_' digit separators and collapse doubled quotes; the local's end follows the shorter text.
        /// </summary>
        [Fact]
        public void Attribute_LexerTokenTexts_AreQ81()
        {
            IdeLocal Local(string name, string expression)
                => new IdeLocal { Name = name, Expression = expression, Span = new IdeSpan { StartLine = 3, EndLine = 3, Start = 40, Stop = 60 } };
            IdeFile File(string c, string cmtLine)
            {
                var f = F(E("Function", "Start", startLine: 0, endLine: 5, start: 0, stop: 200), E("Function", "G", startLine: 10, endLine: 12, start: 300, stop: 350));
                f.LocalsByEntity["|Function|Start|0"] = new List<IdeLocal> { Local("c", c), Local("cmtLine", cmtLine) };
                return f;
            }
            // UpdatePrg.prg: three doubled quotes in the expression, two of them in its last string token
            var old = File("i\"<a href=\"{c}\">\"", "\"f=\"\" + x+\"\" p=\"d/\"");
            var nu = File("i\"<a href=\"\"{c}\"\">\"", "\"f=\"\"\" + x+\"\"\" p=\"\"d/\"");
            const string local = "|Function|Start|0|local|c|0";
            const string cmtLine = "|Function|Start|0|local|cmtLine|0";
            var causes = Causes(old, nu, "",
                Ent("FptHeader|Field|LOCK_TIMEOUT|0", field: "value", oldValue: "10000", newValue: "10_000"),
                Ent("FptHeader|Field|LOCK_TIMEOUT|0", field: "sourceCode", oldValue: "PRIVATE CONST X := 10000 AS LONG", newValue: "PRIVATE CONST X := 10_000 AS LONG"),
                Loc(local, DiffRule.Value, "expression", "i\"<a href=\"{c}\">\"", "i\"<a href=\"\"{c}\"\">\""),
                Loc(local, DiffRule.Value, "expression", "\"(\"[^\"]*\"|')\"", "\"(\"\"[^\"\"]*\"\"|')\""),
                Loc(local, DiffRule.Value, "span.endColumn", "33", "35"),
                Loc(cmtLine, DiffRule.Value, "span.endColumn", "70", "72"),
                // other values, another length difference (the whole expression's 3 for cmtLine), span.stop (the token's real stop),
                // an empty string that is no doubled quote
                Ent("FptHeader|Field|LOCK_TIMEOUT|0", field: "value", oldValue: "10000", newValue: "10_001"),
                Loc(cmtLine, DiffRule.Value, "span.endColumn", "70", "73"),
                Loc(local, DiffRule.Value, "span.stop", "61", "63"),
                Loc(local, DiffRule.Value, "expression", "\"", "\"\""));
            Assert.Equal(new[]
            {
                "xsparser:Q81", "xsparser:Q81", "xsparser:Q81", "xsparser:Q81", "xsparser:Q81", "xsparser:Q81",
                "unattributed", "unattributed", "unattributed", "unattributed",
            }, causes);
        }

        /// <summary>Q82 (C890 ACCESS A; RETURN "A", VFP.UI IF x ; y ; ENDIF): XsParser's end column drops each ';' delimiter and the blanks behind it.</summary>
        [Fact]
        public void Attribute_EndColumnBehindDelimiters_IsQ82()
        {
            var source = Lines("CLASS C", "    ACCESS A; RETURN 1", "    ACCESS B;  x := 1; RETURN 2", "    ACCESS D", "    RETURN \";\"", "END CLASS");
            IdeFile File(int endA, int endB, int endD, int stopA = 32)
                => F(X("Class", "C", null, 0, 5, 9, 0, 120), X("Access", "A", "C", 1, 1, endA, 13, stopA), X("Access", "B", "C", 2, 2, endB, 37, 70),
                    X("Access", "D", "C", 3, 4, endD, 75, 100), X("Access", "E", "C", 5, 5, 9, 105, 115));
            var old = File(22, 29, 15);
            var nu = File(24, 34, 17);
            Assert.Equal(new[] { "xsparser:Q82", "xsparser:Q82", "unattributed" }, Causes(old, nu, source,
                Ent("C|Access|A|0", field: "span.endColumn", oldValue: "22", newValue: "24"),
                Ent("C|Access|B|0", field: "span.endColumn", oldValue: "29", newValue: "34"),
                // the ';' of a string literal is no delimiter
                Ent("C|Access|D|0", field: "span.endColumn", oldValue: "15", newValue: "17")));
            // another span.stop: not the quirk
            Assert.Equal("unattributed", Cause(old, File(24, 34, 17, 33), Ent("C|Access|A|0", field: "span.endColumn", oldValue: "22", newValue: "24"), source));
        }

        /// <summary>
        /// Q108 takes a new Field inside the old range of a FoxPro method only when it comes from a line
        /// that ends a method body (a typed class variable line, a FIELD line); a field from a plain assignment line (a body that ended
        /// where it must not) is not Q108.
        /// </summary>
        [Fact]
        public void Attribute_FoxMethodBodyLineField_OnlyTypedAndFieldLines()
        {
            var source = Lines("DEFINE CLASS Foo AS Custom", "   PROCEDURE Run", "      LOCAL k", "   k = 1", "   cAfter AS STRING", "   FIELD nAfter = 4", "ENDDEFINE");
            IdeEntity Cls()
            {
                var c = E("Class", "Foo", startLine: 0, endLine: 6, start: 0, stop: 140);
                c.ClassType = "FoxPro";
                return c;
            }
            IdeEntity Fld(string name, int line, int start, string sourceCode, string typeName, string? value)
            {
                var f = E("Field", name, "Foo", line, line, start, start + 15, sourceCode);
                f.TypeName = typeName;
                f.Value = value;
                f.SingleLine = true;
                return f;
            }
            var old = F(Cls(), E("Method", "", "Foo", 1, 5, 30, 130));
            var nu = F(Cls(), E("Method", "Run", "Foo", 1, 2, 30, 59),
                Fld("k", 3, 63, "k = 1", "USUAL", "1"), Fld("cAfter", 4, 75, "cAfter AS STRING", "STRING", null), Fld("nAfter", 5, 95, "FIELD nAfter = 4", "USUAL", "4"));
            old.Dialect = "FoxPro";
            nu.Dialect = "FoxPro";
            var causes = Causes(old, nu, source,
                Ent("Foo|Field|k|0", DiffRule.ExtraInNew, line: 3), Ent("Foo|Field|cAfter|0", DiffRule.ExtraInNew, line: 4),
                Ent("Foo|Field|nAfter|0", DiffRule.ExtraInNew, line: 5));
            Assert.NotEqual("xsparser:Q108", causes[0]);
            Assert.Equal(new[] { "xsparser:Q108", "xsparser:Q108" }, causes.Skip(1));
        }

        /// <summary>
        /// Q109: a new local behind a token at which XsParser stops reading a FoxPro declaration line (the M. prefix, AS,
        /// '(' dims behind a declared name, ARRAY behind PUBLIC, '&amp;') is Q109; the same local on a line without such a stop, a line that is
        /// no declaration, and a Core file are not.
        /// </summary>
        [Fact]
        public void Attribute_FoxDeclarationStop_Q109()
        {
            var source = Lines("FUNCTION F", "   LPARAMETERS m.lp, q", "   PUBLIC ARRAY pa(4)", "   LOCAL ARRAY arr(1), arr2[2]", "   PRIVATE x AS INT, y",
                "   PRIVATE u, v", "   w = Foo(1), z", "   LOCAL c := Foo(1), c2", "   RETURN 1");
            IdeFile Old() => F(E("Function", "F", startLine: 0, endLine: 8, start: 0, stop: 200));
            IdeFile New(string dialect)
            {
                var nu = F(E("Function", "F", startLine: 0, endLine: 8, start: 0, stop: 200));
                nu.Dialect = dialect;
                nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("lp", 1), L("q", 1), L("pa", 2), L("arr2", 3), L("y", 4), L("v", 5), L("z", 6), L("c2", 7) };
                return nu;
            }
            string?[] Run(string dialect)
            {
                var old = Old();
                old.Dialect = dialect;
                return Causes(old, New(dialect), source, new[] { "lp", "q", "pa", "arr2", "y", "v", "z", "c2" }
                    .Select((n, i) => Loc("|Function|F|0|local|" + n + "|0", DiffRule.ExtraInNew, line: i + 2)).ToArray());
            }
            var fox = Run("FoxPro");
            Assert.Equal(Enumerable.Repeat("xsparser:Q109", 5), fox.Take(5));
            Assert.All(fox.Skip(5), c => Assert.NotEqual("xsparser:Q109", c));
            Assert.All(Run("Core"), c => Assert.NotEqual("xsparser:Q109", c));
        }

        /// <summary>
        /// Q109 values: the typed LPARAMETERS parameter (old USUAL, new its AS type) and the shared span that XsParser ends at
        /// the last name it read; another type, another field and an untyped line are not Q109.
        /// </summary>
        [Fact]
        public void Attribute_FoxLParametersValues_Q109()
        {
            var source = Lines("FUNCTION F", "   LPARAMETERS a AS STRING, b", "   PARAMETERS p, r", "   PARAMETERS q := 1, s, t", "   RETURN 1");
            IdeLocal Local(string name, int line, int start, int stop, string type) => new IdeLocal
            {
                Name = name, TypeName = type, LocalKind = "As",
                Span = new IdeSpan { StartLine = line, EndLine = line, StartColumn = 3, EndColumn = 3 + stop - start, Start = start, Stop = stop },
            };
            var old = F(E("Function", "F", startLine: 0, endLine: 3, start: 0, stop: 80));
            var nu = F(E("Function", "F", startLine: 0, endLine: 3, start: 0, stop: 80));
            old.Dialect = nu.Dialect = "FoxPro";
            old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { Local("a", 1, 15, 27, "USUAL"), Local("p", 2, 45, 59, "USUAL"), Local("s", 3, 100, 119, "USUAL") };
            nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal>
            {
                Local("a", 1, 15, 41, "STRING"), Local("b", 1, 15, 41, "USUAL"), Local("p", 2, 45, 62, "INT"), Local("s", 3, 100, 122, "USUAL"),
            };
            var causes = Causes(old, nu, source,
                Loc("|Function|F|0|local|a|0", DiffRule.Value, "typeName", "USUAL", "STRING", line: 2),
                Loc("|Function|F|0|local|a|0", DiffRule.Value, "span.stop", "27", "41", line: 2),
                Loc("|Function|F|0|local|a|0", DiffRule.Value, "isArray", "false", "true", line: 2),
                Loc("|Function|F|0|local|p|0", DiffRule.Value, "typeName", "USUAL", "INT", line: 3),
                Loc("|Function|F|0|local|p|0", DiffRule.Value, "span.stop", "59", "62", line: 3),
                // the line's only stop (:=) lies in front of the old end (s): XsParser did not end there, not Q109
                Loc("|Function|F|0|local|s|0", DiffRule.Value, "span.stop", "119", "122", line: 4));
            Assert.Equal(new[] { "xsparser:Q109", "xsparser:Q109" }, causes.Take(2));
            Assert.All(causes.Skip(2), c => Assert.NotEqual("xsparser:Q109", c));
        }

        /// <summary>
        /// Q116: XsParser builds no entity for the FoxPro main program; the new Function named after the file (a.prg: "a") in front of
        /// the first entity and its locals are Q116. Not: the same entity in a Core file, a Function of another name, a main program that
        /// shares its start with an old entity.
        /// </summary>
        [Fact]
        public void Attribute_FoxMainProgram_Q116()
        {
            var source = Lines("PRIVATE i1", "FUNCTION Test1() AS VOID", "   RETURN");
            IdeFile Old(string dialect)
            {
                var old = F(E("Function", "Test1", startLine: 1, endLine: 2, start: 12, stop: 46));
                old.Dialect = dialect;
                return old;
            }
            IdeFile New(string dialect, string name, int start = 0)
            {
                var nu = F(E("Function", name, startLine: 0, endLine: 0, start: start, stop: 10, sourceCode: "PRIVATE i1"),
                    E("Function", "Test1", startLine: 1, endLine: 2, start: 12, stop: 46));
                nu.Dialect = dialect;
                return nu;
            }
            string?[] Run(string dialect, string name, int start = 0) => Causes(Old(dialect), New(dialect, name, start), source,
                Ent("|Function|" + name + "|0", DiffRule.ExtraInNew, line: 1),
                Loc("|Function|" + name + "|0|local|i1|0", DiffRule.ExtraInNew, line: 1));
            Assert.Equal(new[] { "xsparser:Q116", "xsparser:Q116" }, Run("FoxPro", "a"));
            Assert.All(Run("Core", "a"), c => Assert.NotEqual("xsparser:Q116", c));
            Assert.All(Run("FoxPro", "Other"), c => Assert.NotEqual("xsparser:Q116", c));
            Assert.All(Run("FoxPro", "a", start: 12), c => Assert.NotEqual("xsparser:Q116", c));

            // a directive in front of the main program is a pseudo-entity in front of it (the common main.prg shape)
            var withInclude = F(E("Include", "foxpro.h", startLine: 0, endLine: 0, start: 0, stop: 18),
                E("Function", "a", startLine: 1, endLine: 1, start: 20, stop: 30, sourceCode: "PRIVATE i1"),
                E("Function", "Test1", startLine: 2, endLine: 3, start: 32, stop: 66));
            withInclude.Dialect = "FoxPro";
            var oldInclude = F(E("Include", "foxpro.h", startLine: 0, endLine: 0, start: 0, stop: 18), E("Function", "Test1", startLine: 2, endLine: 3, start: 32, stop: 66));
            oldInclude.Dialect = "FoxPro";
            Assert.Equal(new[] { "xsparser:Q116", "xsparser:Q116" }, Causes(oldInclude, withInclude, "#include \"foxpro.h\"\r\n" + source,
                Ent("|Function|a|0", DiffRule.ExtraInNew, line: 2), Loc("|Function|a|0|local|i1|0", DiffRule.ExtraInNew, line: 2)));
            // only the main program's extra locals, not a Value or MissingInNew diff under the same key
            Assert.NotEqual("xsparser:Q116", Causes(Old("FoxPro"), New("FoxPro", "a"), source,
                Loc("|Function|a|0|local|i1|0", DiffRule.Value, field: "typeName", oldValue: "USUAL", newValue: "INT"))[0]);
        }

        /// <summary>
        /// Q110: XsParser builds no entity for a FoxPro DLL declaration: the new VODLL of a DECLARE ... IN line, the span end
        /// of the old entity that runs over it, and XsParser's (Global Scope) entity of a file of DLL lines only are Q110. Not: a VODLL of a _DLL
        /// line, an old entity that ends in front of the DLL line, a (Global Scope) next to another new entity, a Core file.
        /// </summary>
        [Fact]
        public void Attribute_FoxDll_Q110()
        {
            var source = Lines("FUNCTION Start", "   RETURN 1", "DECLARE INTEGER GetTickCount IN kernel32", "_DLL FUNCTION Beep(n AS INT) AS INT PASCAL:kernel32.Beep",
                "PROCEDURE Last", "   RETURN");
            IdeFile Old(string dialect)
            {
                var old = F(E("Function", "Start", startLine: 0, endLine: 3, start: 0, stop: 120), E("Procedure", "Last", startLine: 4, endLine: 5, start: 160, stop: 180));
                old.Dialect = dialect;
                return old;
            }
            IdeFile New(string dialect)
            {
                var nu = F(E("Function", "Start", startLine: 0, endLine: 1, start: 0, stop: 26),
                    E("VODLL", "GetTickCount", startLine: 2, endLine: 2, start: 28, stop: 69, sourceCode: "DECLARE INTEGER GetTickCount IN kernel32"),
                    E("VODLL", "Beep", startLine: 3, endLine: 3, start: 70, stop: 158, sourceCode: "_DLL FUNCTION Beep(n AS INT) AS INT PASCAL:kernel32.Beep"),
                    E("Procedure", "Last", startLine: 4, endLine: 5, start: 160, stop: 180));
                nu.Dialect = dialect;
                return nu;
            }
            string?[] Run(string dialect) => Causes(Old(dialect), New(dialect), source,
                Ent("|VODLL|GetTickCount|0", DiffRule.ExtraInNew, line: 3),
                Ent("|Function|Start|0", field: "span.stop", oldValue: "120", newValue: "26"),
                Ent("|VODLL|Beep|0", DiffRule.ExtraInNew, line: 4),
                Ent("|Procedure|Last|0", field: "span.stop", oldValue: "181", newValue: "180"));
            var fox = Run("FoxPro");
            Assert.Equal(new[] { "xsparser:Q110", "xsparser:Q110" }, fox.Take(2));
            Assert.All(fox.Skip(2), c => Assert.NotEqual("xsparser:Q110", c));
            Assert.All(Run("Core"), c => Assert.NotEqual("xsparser:Q110", c));

            // an old entity that ends in front of the DLL line, and one whose end runs over the next old entity behind
            // the DLL line, are no Q110
            IdeFile OldEnding(int stop)
            {
                var old = F(E("Function", "Start", startLine: 0, endLine: 3, start: 0, stop: stop), E("Procedure", "Last", startLine: 4, endLine: 5, start: 160, stop: 180));
                old.Dialect = "FoxPro";
                return old;
            }
            Assert.Equal("xsparser:Q110", Cause(OldEnding(120), New("FoxPro"), Ent("|Function|Start|0", field: "span.stop", oldValue: "120", newValue: "26"), source));
            Assert.NotEqual("xsparser:Q110", Cause(OldEnding(27), New("FoxPro"), Ent("|Function|Start|0", field: "span.stop", oldValue: "27", newValue: "26"), source));
            Assert.NotEqual("xsparser:Q110", Cause(OldEnding(170), New("FoxPro"), Ent("|Function|Start|0", field: "span.stop", oldValue: "170", newValue: "26"), source));

            // a file of DLL lines only: XsParser's (Global Scope) entity
            var dllsOnly = Lines("DECLARE INTEGER GetTickCount IN kernel32", "DECLARE Sleep IN kernel32 INTEGER");
            var globalScope = F(E("Namespace", "(Global Scope)", startLine: 0, endLine: 1, start: 0, stop: 75));
            globalScope.Dialect = "FoxPro";
            var dlls = F(E("VODLL", "GetTickCount", startLine: 0, endLine: 0, start: 0, stop: 41, sourceCode: "DECLARE INTEGER GetTickCount IN kernel32"),
                E("VODLL", "Sleep", startLine: 1, endLine: 1, start: 42, stop: 75, sourceCode: "DECLARE Sleep IN kernel32 INTEGER"));
            dlls.Dialect = "FoxPro";
            Assert.Equal("xsparser:Q110", Cause(globalScope, dlls, Ent("|Namespace|(Global Scope)|0", DiffRule.MissingInNew), dllsOnly));
            var mixed = F(dlls.Entities[0], E("Function", "F", startLine: 1, endLine: 1, start: 42, stop: 75));
            mixed.Dialect = "FoxPro";
            Assert.NotEqual("xsparser:Q110", Cause(globalScope, mixed, Ent("|Namespace|(Global Scope)|0", DiffRule.MissingInNew), dllsOnly));
        }

        /// <summary>
        /// Q111 (C833): XsParser marks a match word of the file's own #translate as UDC_KEYWORD in its block children: a
        /// token.type diff Old UDC_KEYWORD, New EACH is Q111 when a rule of the file has EACH in its match pattern; without that rule, with
        /// EACH only in the result pattern, or with another old type it is not.
        /// </summary>
        [Fact]
        public void Attribute_FileRuleWordAsUdcKeyword_Q111()
        {
            string? Run(string rule, string oldType, string dialect = "FoxPro", int line = 3)
            {
                var source = Lines(rule, "FUNCTION F(a)", "   FOR EACH x IN a", "   NEXT", "   RETURN 1");
                var old = F(E("Translate", "FOR", startLine: 0, endLine: 0, start: 0, stop: 20), E("Function", "F", startLine: 1, endLine: 4, start: 30, stop: 80));
                var nu = F(E("Function", "F", startLine: 1, endLine: 4, start: 30, stop: 80));
                old.Dialect = nu.Dialect = dialect;
                var diff = new IdeDiff
                {
                    File = "a.prg", Area = IdeArea.Blocks, Category = DiffCategory.Mismatch, Key = "block|47", Rule = DiffRule.Value,
                    Field = "children[0].token.type", Old = oldType, New = "EACH", Line = line,
                };
                return Cause(old, nu, diff, source);
            }
            Assert.Equal("xsparser:Q111", Run("#translate FOR EACH => FOREACH", "UDC_KEYWORD"));
            Assert.NotEqual("xsparser:Q111", Run("#translate FOREACH => FOR EACH", "UDC_KEYWORD"));
            Assert.NotEqual("xsparser:Q111", Run("#translate FOR EACH => FOREACH", "ID"));
            Assert.NotEqual("xsparser:Q111", Run("// no rule", "UDC_KEYWORD"));
            // FoxPro files only, and only for a block behind the rule's line
            Assert.NotEqual("xsparser:Q111", Run("#translate FOR EACH => FOREACH", "UDC_KEYWORD", dialect: "Core"));
            Assert.NotEqual("xsparser:Q111", Run("#translate FOR EACH => FOREACH", "UDC_KEYWORD", line: 1));
        }

        /// <summary>
        /// Q112 (C976): XsParser's IsKeywordFox lacks THISFORM, so a member or local named ThisForm is missing on the old
        /// side: the new Field ThisForm and a new local thisform are Q112 in a FoxPro file; another name, an old element at the same start and a
        /// Core file are not.
        /// </summary>
        [Fact]
        public void Attribute_ThisFormName_Q112()
        {
            var source = Lines("CLASS C", "   PROTECT ThisForm AS OBJECT", "   PROTECT Other AS OBJECT", "METHOD M() CLASS C", "   LOCAL thisform", "   RETURN");
            string?[] Run(string dialect, bool oldOther)
            {
                var old = F(E("Class", "C", startLine: 0, endLine: 2, start: 0, stop: 60), E("Method", "M", "C", startLine: 3, endLine: 5, start: 70, stop: 120));
                if (oldOther)
                {
                    old.Entities.Insert(1, E("Field", "x", "C", startLine: 1, endLine: 1, start: 9, stop: 30));
                }
                var nu = F(E("Class", "C", startLine: 0, endLine: 2, start: 0, stop: 60), E("Field", "ThisForm", "C", startLine: 1, endLine: 1, start: 9, stop: 30),
                    E("Field", "Other", "C", startLine: 2, endLine: 2, start: 33, stop: 58), E("Method", "M", "C", startLine: 3, endLine: 5, start: 70, stop: 120));
                nu.LocalsByEntity["C|Method|M|0"] = new List<IdeLocal> { L("thisform", 4, 93), L("other", 4, 99) };
                old.Dialect = nu.Dialect = dialect;
                return Causes(old, nu, source,
                    Ent("C|Field|ThisForm|0", DiffRule.ExtraInNew, line: 2),
                    Ent("C|Field|Other|0", DiffRule.ExtraInNew, line: 3),
                    Loc("C|Method|M|0|local|thisform|0", DiffRule.ExtraInNew, line: 5),
                    Loc("C|Method|M|0|local|other|0", DiffRule.ExtraInNew, line: 5));
            }
            var fox = Run("FoxPro", oldOther: false);
            Assert.Equal(new[] { "xsparser:Q112", "xsparser:Q112" }, new[] { fox[0], fox[2] });
            Assert.NotEqual("xsparser:Q112", fox[1]);
            Assert.NotEqual("xsparser:Q112", fox[3]);
            Assert.NotEqual("xsparser:Q112", Run("FoxPro", oldOther: true)[0]);
            Assert.All(Run("Core", oldOther: false), c => Assert.NotEqual("xsparser:Q112", c));
        }

        /// <summary>
        /// Q73 widened (CommandTests): XsParser skips the UDC words at the start of a line and reads <c>CLEAR CLASS xyz</c>
        /// as a Class (the Q73 mechanism of COPY STRUCTURE): the old Class (MissingInNew) and the span end / blockTokens diffs of the method in
        /// front of it are Q73 in a FoxPro file. Not: a class line without a command word in front, a word that is no command of the standard
        /// header, a Core file (there Q73 stays the COPY STRUCTURE form).
        /// </summary>
        [Fact]
        public void Attribute_UdcWordEntity_Q73()
        {
            string?[] Run(string line, string dialect)
            {
                var source = Lines("CLASS T", "METHOD M() AS VOID", "   " + line, "   RETURN", "END METHOD", "END CLASS");
                var old = F(E("Class", "T", startLine: 0, endLine: 5, start: 0, stop: 120), E("Method", "M", "T", startLine: 1, endLine: 1, start: 9, stop: 28),
                    E("Class", "xyz", "T", startLine: 2, endLine: 5, start: 32, stop: 120));
                var nu = F(E("Class", "T", startLine: 0, endLine: 5, start: 0, stop: 120), E("Method", "M", "T", startLine: 1, endLine: 4, start: 9, stop: 108));
                old.Dialect = nu.Dialect = dialect;
                return Causes(old, nu, source,
                    Ent("T|Class|xyz|0", DiffRule.MissingInNew, line: 3),
                    Ent("T|Method|M|0", field: "span.endLine", oldValue: "1", newValue: "4", line: 2),
                    Ent("T|Method|M|0", field: "blockTokens[1]", oldValue: null, newValue: "END@97", line: 2));
            }
            Assert.All(Run("CLEAR CLASS xyz", "FoxPro"), c => Assert.Equal("xsparser:Q73", c));
            Assert.All(Run("CLASS xyz", "FoxPro"), c => Assert.NotEqual("xsparser:Q73", c));
            Assert.All(Run("FOOBAR CLASS xyz", "FoxPro"), c => Assert.NotEqual("xsparser:Q73", c));
            Assert.All(Run("CLEAR CLASS xyz", "Core"), c => Assert.NotEqual("xsparser:Q73", c));
        }

        /// <summary>
        /// Q113 (R920): behind a string continued with ';' the old line numbers are too low by the continued line
        /// breaks: a line diff whose New − Old is that count is Q113; another delta, an offset field, a line in front of the string, a ';'
        /// in a closed string and a Core file are not.
        /// </summary>
        [Fact]
        public void Attribute_ContinuedStringLines_Q113()
        {
            var source = Lines("FUNCTION Start()", "   x := \"abc ;    // continued", "   def\"", "   y := \"a;b\" ; ", "   z := 'g ;", "   h ;  && more", "   i'",
                "   RETURN", "PROC P()", "   RETURN");
            string?[] Run(string dialect)
            {
                var old = F(E("Function", "Start", startLine: 0, endLine: 4, start: 0, stop: 100), E("Procedure", "P", startLine: 5, endLine: 6, start: 110, stop: 130));
                var nu = F(E("Function", "Start", startLine: 0, endLine: 7, start: 0, stop: 100), E("Procedure", "P", startLine: 8, endLine: 9, start: 110, stop: 130));
                old.Dialect = nu.Dialect = dialect;
                return Causes(old, nu, source,
                    Ent("|Function|Start|0", field: "span.endLine", oldValue: "4", newValue: "7", line: 1),
                    Ent("|Procedure|P|0", field: "span.startLine", oldValue: "5", newValue: "8", line: 6),
                    Ent("|Procedure|P|0", field: "blockTokens[0].line", oldValue: "5", newValue: "8", line: 6),
                    Ent("|Procedure|P|0", field: "span.endLine", oldValue: "7", newValue: "9", line: 6),
                    Ent("|Procedure|P|0", field: "span.stop", oldValue: "127", newValue: "130", line: 6),
                    Ent("|Function|Start|0", field: "span.startLine", oldValue: "0", newValue: "1", line: 1));
            }
            var fox = Run("FoxPro");
            Assert.Equal(new[] { "xsparser:Q113", "xsparser:Q113", "xsparser:Q113" }, fox.Take(3));
            Assert.All(fox.Skip(3), c => Assert.NotEqual("xsparser:Q113", c));
            Assert.All(Run("Core"), c => Assert.NotEqual("xsparser:Q113", c));
        }

        /// <summary>
        /// Q114 (SetDateCommandTests): XsParser's FOREACH x AS T[] local is no array: isArray false/true of such a local
        /// is Q114 in a FoxPro file. Not: a FOREACH of a type without ']', the other direction, a Core file.
        /// </summary>
        [Fact]
        public void Attribute_ForeachArrayLocal_Q114()
        {
            string? Run(string header, string dialect, string oldValue = "false", string newValue = "true")
            {
                var source = Lines("FUNCTION F()", "   " + header, "   NEXT", "   RETURN 1");
                var old = F(E("Function", "F", startLine: 0, endLine: 3, start: 0, stop: 80));
                var nu = F(E("Function", "F", startLine: 0, endLine: 3, start: 0, stop: 80));
                old.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("oPair", 1, 22) };
                nu.LocalsByEntity["|Function|F|0"] = new List<IdeLocal> { L("oPair", 1, 22) };
                old.Dialect = nu.Dialect = dialect;
                return Cause(old, nu, Loc("|Function|F|0|local|oPair|0", DiffRule.Value, "isArray", oldValue, newValue, line: 2), source);
            }
            Assert.Equal("xsparser:Q114", Run("FOREACH oPair AS STRING[] IN aPairs", "FoxPro"));
            Assert.NotEqual("xsparser:Q114", Run("FOREACH oPair AS STRING IN aPairs", "FoxPro"));
            Assert.NotEqual("xsparser:Q114", Run("FOREACH oPair AS STRING[] IN aPairs", "FoxPro", "true", "false"));
            Assert.NotEqual("xsparser:Q114", Run("FOREACH oPair AS STRING[] IN aPairs", "Core"));
        }

        /// <summary>
        /// The locals of a Q102 method pair (the old nameless FoxPro method and the new named one at the same
        /// start) are paired by name: equal ones (only the owner key differs) are Q102, a local with other values or without a partner is not.
        /// </summary>
        [Fact]
        public void Attribute_NamelessFoxMethodLocals_PairedByName()
        {
            var source = Lines("DEFINE CLASS Foo AS Custom", "   PROCEDURE Run", "      LOCAL k", "      LOCAL n", "      LOCAL extra", "ENDDEFINE");
            IdeEntity Cls()
            {
                var c = E("Class", "Foo", startLine: 0, endLine: 5, start: 0, stop: 110);
                c.ClassType = "FoxPro";
                return c;
            }
            var old = F(Cls(), E("Method", "", "Foo", 1, 4, 30, 100));
            var nu = F(Cls(), E("Method", "Run", "Foo", 1, 4, 30, 100));
            old.Dialect = nu.Dialect = "FoxPro";
            old.LocalsByEntity["Foo|Method||0"] = new List<IdeLocal> { L("k", 2, 50), L("n", 3, 64, "USUAL") };
            nu.LocalsByEntity["Foo|Method|Run|0"] = new List<IdeLocal> { L("k", 2, 50), L("n", 3, 64, "INT"), L("extra", 4, 78) };
            var causes = Causes(old, nu, source,
                Ent("Foo|Method||0", DiffRule.MissingInNew, line: 2), Ent("Foo|Method|Run|0", DiffRule.ExtraInNew, line: 2),
                Loc("Foo|Method||0|local|k|0", DiffRule.MissingInNew, line: 3), Loc("Foo|Method|Run|0|local|k|0", DiffRule.ExtraInNew, line: 3),
                Loc("Foo|Method||0|local|n|0", DiffRule.MissingInNew, line: 4), Loc("Foo|Method|Run|0|local|n|0", DiffRule.ExtraInNew, line: 4),
                Loc("Foo|Method|Run|0|local|extra|0", DiffRule.ExtraInNew, line: 5));
            Assert.Equal(new[] { "xsparser:Q102", "xsparser:Q102", "xsparser:Q102", "xsparser:Q102" }, causes.Take(4));
            Assert.All(causes.Skip(4), c => Assert.NotEqual("xsparser:Q102", c));
        }

        [Fact]
        public void Attribute_ExpressionCut_NeedsAnUnclosedBracket()
        {
            // the cut form of Q16 lies inside a bracket that is still open (XsParser's '>' took the nesting back to 0)
            var old = F(E("Function", "F", start: 0, stop: 300, endLine: 30), E("Function", "G", start: 400, stop: 450, startLine: 40, endLine: 42));
            Assert.Equal(new[] { "xsparser:Q16", "unattributed" }, Causes(old, F(), "",
                Loc("|Function|F|0|local|a|0", DiffRule.Value, "expression", "IIF(n > 0", "IIF(n > 0, 1, 2)"),
                Loc("|Function|F|0|local|b|0", DiffRule.Value, "expression", "n > 0", "n > 0, 1")));
        }
    }
}
