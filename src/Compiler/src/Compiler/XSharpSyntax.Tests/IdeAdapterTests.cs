//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Text;
using System.Text.Json;
using XSharp.Syntax.Diff;
using XSharp.Syntax.Ide;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The adapter output for the IDE fixtures against the XsParser goldens (IdeFixtures\golden). Differences that come
    /// from XsParser bugs are accepted by IdeFixtures\fixture-allowlist.json (each entry names its quirk);
    /// what is left must not be a mismatch.
    /// </summary>
    public class IdeAdapterTests
    {
        internal static string AllowlistPath => Path.Combine(IdeGoldenTests.FixtureDir, "fixture-allowlist.json");

        public static IEnumerable<object[]> Fixtures() => IdeGoldenTests.Fixtures();

        /// <summary>The golden of a fixture and the adapter output for the same file.</summary>
        internal static (IdeFile Old, IdeFile New) Build(string name, IdeOptions options)
        {
            var source = Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
            var golden = IdeJsonReader.Read(new StringReader(File.ReadAllText(Path.Combine(IdeGoldenTests.FixtureDir, "golden", name + ".old.json"), Encoding.UTF8)));
            options.Dialect = IdeGoldenTests.DialectOf(source);
            options.SourcePath = source;    // as DiffRun.BuildNew: includes resolve against the fixture's folder
            var actual = XsIdeAdapter.Build(File.ReadAllText(source), Corpus.ToRelative(source), options);
            return (golden, actual);
        }

        internal static string Describe(IEnumerable<IdeDiff> diffs)
        {
            var sb = new StringBuilder();
            foreach (var d in diffs)
            {
                sb.Append(d.Key).Append(' ').Append(d.Field ?? d.Rule.ToString()).Append(' ')
                  .Append(d.Old ?? "<null>").Append(" -> ").Append(d.New ?? "<null>")
                  .Append("  (").Append(d.Category);
                if (d.Construct != null)
                {
                    sb.Append(": ").Append(d.Construct);
                }
                if (d.AllowlistIndex.HasValue)
                {
                    sb.Append(": allowlist #").Append(d.AllowlistIndex.Value);
                }
                sb.Append(", line ").Append(d.Line).Append(")\n");
            }
            return sb.ToString();
        }

        [Theory]
        [MemberData(nameof(Fixtures))]
        public void Entities_MatchGolden(string name)
        {
            var (golden, actual) = Build(name, new IdeOptions());
            AssertMatches(name, golden, actual, IdeArea.Entities);
        }

        /// <summary>
        /// vo_classes_q29: XsParser nests every type after a VO class without END CLASS (Q29), so two broad fixture-allowlist
        /// entries accept every MissingInNew/ExtraInNew diff of that file. The new side's entities are pinned here instead:
        /// all types top level, the members (also VO methods with a CLASS clause) under their own type.
        /// </summary>
        [Fact]
        public void VoClassesQ29_NewSideEntityKeys()
        {
            var (_, actual) = Build("vo_classes_q29", new IdeOptions());
            var keys = actual.Entities.Select(e => (e.ParentPath ?? "") + "|" + e.Kind + "|" + e.Name + "|" + (e.Namespace ?? "")).ToList();
            Assert.Equal(new[]
            {
                "|Class|Customer|", "Customer|Field|Name|", "|Class|Order|", "Order|Field|Total|", "Order|Method|Add|", "|Class|Empty|",
                "|Function|Report|", "|Class|AfterFunction|", "AfterFunction|Field|Flag|", "|Structure|Position|", "Position|Field|Row|",
                "|Interface|IPrintable|", "IPrintable|Method|Print|", "|Enum|Level|", "Level|EnumMember|Low|", "Level|EnumMember|High|",
                "|Class|Last|", "Last|Field|Done|",
            }, keys);
        }

        /// <summary>
        /// Q42: a lone END closing a multi-line property is the END line of the entity as XSharp.g4 allows
        /// (propertyDecl END PROPERTY?), and the lone END closing an accessor is the END child of its block (END Key2=GET?).
        /// XsParser does not (IsEndOfEntity ignores a lone END): the goldens differ, see the Q42 fixture-allowlist entries.
        /// </summary>
        [Fact]
        public void Property_LoneEnd_IsEndLine()
        {
            var actual = XsIdeAdapter.Build("CLASS C\nPROPERTY P AS INT\nGET\nRETURN 1\nEND\nEND\nEND CLASS\n", "f.prg",
                new IdeOptions { Dialect = "Core", Blocks = true });
            var property = actual.Entities.Single(e => e.Kind == "Property");
            Assert.Equal(new[] { "PROPERTY", "END" }, property.BlockTokens.Select(t => t.Type));
            Assert.Equal(5, property.Span.EndLine);
            var get = actual.Blocks.Single(b => b.Keyword == "Get");
            Assert.Equal(new[] { "END" }, get.Children.Select(c => c.Token.Type));
        }

        private static readonly string FoxMain = "LOCAL x\r\nx = 1\r\n? x\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n";

        /// <summary>The FoxPro main program is a Function entity named after the file, type USUAL, over its statements.</summary>
        [Fact]
        public void FoxMainProgram_IsFunctionNamedAfterFile()
        {
            var file = XsIdeAdapter.Build(FoxMain, "C:\\work\\Startup.prg", new IdeOptions { Dialect = "FoxPro", Blocks = true, Locals = true, SourcePath = "C:\\work\\Startup.prg" });
            Assert.True(string.IsNullOrEmpty(file.Crash), file.Crash);
            var main = file.Entities[0];
            Assert.Equal(("Function", "Startup", "USUAL"), (main.Kind, main.Name, main.TypeName));
            Assert.Equal(0, main.Span.StartLine);
            Assert.Equal(2, main.Span.EndLine);
            Assert.Empty(main.Parameters ?? new List<IdeParameter>());
            Assert.Equal("F", file.Entities[1].Name);
        }

        [Fact]
        public void FoxMainProgram_LocalsAndBlocks()
        {
            var source = "LOCAL x\r\nIF x\r\n   ? 1\r\nENDIF\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n";
            var file = XsIdeAdapter.Build(source, "C:\\work\\Startup.prg", new IdeOptions { Dialect = "FoxPro", Blocks = true, Locals = true });
            Assert.True(string.IsNullOrEmpty(file.Crash), file.Crash);
            Assert.Contains(file.LocalsByEntity.SelectMany(p => p.Value), l => l.Name == "x" && l.Span.StartLine == 0);
            Assert.Contains(file.Blocks, b => b.Keyword == "If");
        }

        [Fact]
        public void MainProgram_NoFilePath_NamedMain()
        {
            var file = XsIdeAdapter.Build(FoxMain, "", new IdeOptions { Dialect = "FoxPro" });
            Assert.True(string.IsNullOrEmpty(file.Crash), file.Crash);
            Assert.Equal("main", file.Entities[0].Name);
        }

        [Fact]
        public void FoxMainProgram_CoreDialect_NoEntity()
        {
            var file = XsIdeAdapter.Build(FoxMain, "C:\\work\\Startup.prg", new IdeOptions { Dialect = "Core" });
            Assert.DoesNotContain(file.Entities, e => e.Name == "Startup");
        }

        /// <summary>
        /// A file that starts with two byte order marks keeps the second one as U+FEFF in its text (a reader strips one). A doc
        /// comment on the first entity has the same xmlComments as without it; XsParser drops it too.
        /// </summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void XmlComments_SecondByteOrderMark_IsNotPartOfTheDocText(string dialect)
        {
            const string Source = "/// <summary>x</summary>\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n";
            var options = new IdeOptions { Dialect = dialect };
            var plain = XsIdeAdapter.Build(Source, "f.prg", options).Entities.Single(e => e.Kind == "Function");
            var withBom = XsIdeAdapter.Build("﻿" + Source, "f.prg", options).Entities.Single(e => e.Kind == "Function");
            Assert.NotNull(plain.XmlComments);
            Assert.Equal(plain.XmlComments, withBom.XmlComments);
            Assert.Equal(plain.StartOfXmlComments, withBom.StartOfXmlComments);
        }

        /// <summary>
        /// A single lone END behind an accessor body (GET ... END, then END CLASS): it is the END child of the GET block and not
        /// the END line of the property (the property has none), END CLASS stays the class's (Q42).
        /// </summary>
        [Fact]
        public void Property_SingleLoneEnd_ClosesTheAccessorOnly()
        {
            var actual = XsIdeAdapter.Build("CLASS C\nPROPERTY P AS INT\nGET\nRETURN 1\nEND\nEND CLASS\n", "f.prg",
                new IdeOptions { Dialect = "Core", Blocks = true });
            var property = actual.Entities.Single(e => e.Kind == "Property");
            Assert.Equal(new[] { "PROPERTY" }, property.BlockTokens.Select(t => t.Type));
            Assert.Equal(4, property.Span.EndLine);     // 0-based: the property ends at the lone END (the last token before END CLASS)
            var get = actual.Blocks.Single(b => b.Keyword == "Get");
            Assert.Equal(new[] { "END" }, get.Children.Select(c => c.Token.Type));
            Assert.Equal(new[] { "CLASS", "END", "CLASS" }, actual.Entities.Single(e => e.Kind == "Class").BlockTokens.Select(t => t.Type));
        }

        /// <summary>Q42 for an event: the lone END closing the event is its END line, the one closing ADD the END child of the ADD block.</summary>
        [Fact]
        public void Event_LoneEnd_IsEndLine()
        {
            var actual = XsIdeAdapter.Build("CLASS C\nEVENT E AS EventHandler\nADD\n_e += value\nEND\nEND\nEND CLASS\n", "f.prg",
                new IdeOptions { Dialect = "Core", Blocks = true });
            var ev = actual.Entities.Single(e => e.Kind == "Event");
            Assert.Equal(new[] { "EVENT", "END" }, ev.BlockTokens.Select(t => t.Type));
            Assert.Equal(5, ev.Span.EndLine);
            var add = actual.Blocks.Single(b => b.Keyword == "Add");
            Assert.Equal(new[] { "END" }, add.Children.Select(c => c.Token.Type));
        }

        /// <summary>
        /// VODefine and VOGlobal entities (XsParser.ParseVoDefine, ParseVOGlobals). Q43: every declarator of a GLOBAL
        /// CONST line is Const (XsParser marks only the later ones), without CONST in SourceCode; a file-wide STATIC variable
        /// is no entity, as XsParser finds no entity kind for it.
        /// </summary>
        [Fact]
        public void DefineAndGlobals_Entities()
        {
            var actual = XsIdeAdapter.Build("STATIC s := 1\nDEFINE D := (-1) AS INT\nGLOBAL CONST a, b := 2 AS INT\n", "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "VODefine D", "VOGlobal a", "VOGlobal b" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            var define = actual.Entities[0];
            Assert.Equal("(-1)", define.Value);
            Assert.Equal("INT", define.TypeName);
            Assert.True(define.SingleLine);
            Assert.Equal("DEFINE D := (-1) AS INT", define.SourceCode);
            Assert.All(actual.Entities.Skip(1), e => Assert.Equal(new[] { "Const", "Public" }, e.Modifiers));
            Assert.Equal("PUBLIC  GLOBAL a AS INT", actual.Entities[1].SourceCode);     // the AS type copied back (CopyClassVarTypes)
            Assert.Equal("PUBLIC  GLOBAL b := 2 AS INT", actual.Entities[2].SourceCode);
        }

        /// <summary>
        /// A DEFINE value and a parameter default that hold a multi-line block lambda end on their first line,
        /// as XsParser reads the lines (values from XsParserBaseline dump of the same text: Value "{ =&gt;", SourceCode "DEFINE D :=
        /// { =&gt;" and "FUNCTION F(a := { =&gt;", DefaultValue "{ =&gt;"). Q72, not reproduced: XsParser's parameter list stops there too
        /// (a is USUAL, b is lost); the adapter keeps the parameters of the tree.
        /// </summary>
        [Fact]
        public void DefineAndDefault_WithMultiLineBlockLambda()
        {
            var actual = XsIdeAdapter.Build("DEFINE D := { =>\n    RETURN 1\n    }\nFUNCTION F(a := { =>\n    RETURN 1\n    } AS OBJECT, b := 2 AS INT) AS VOID\n    RETURN\nDEFINE E := 3\n",
                "f.prg", new IdeOptions { Dialect = "Core" });
            Assert.Equal(new[] { "VODefine D", "Function F", "VODefine E" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            var d = actual.Entities[0];
            Assert.Equal("{ =>", d.Value);
            Assert.Equal("DEFINE D := { =>", d.SourceCode);
            var f = actual.Entities[1];
            Assert.Equal("FUNCTION F(a := { =>", f.SourceCode);
            Assert.Equal("{ =>", f.Parameters[0].DefaultValue);
            Assert.Equal("a", f.Parameters[0].Name);
            Assert.Equal(new[] { "a", "b" }, f.Parameters.Select(p => p.Name));     // Q72: XsParser has only a (USUAL)
            Assert.Equal("2", f.Parameters[1].DefaultValue);
            Assert.Equal("3", actual.Entities[2].Value);
        }

        /// <summary>
        /// The VO dummy clauses EXPORT LOCAL and DLLEXPORT "name" are tokens of the header now; the IDE view
        /// keeps XsParser's SourceCode, which ends in front of them (values from XsParserBaseline dump of the same text).
        /// </summary>
        [Fact]
        public void VoDummyClauses_NotInSourceCode()
        {
            var actual = XsIdeAdapter.Build("FUNCTION F() AS VOID EXPORT LOCAL\n    RETURN\nFUNCTION G() AS VOID DLLEXPORT \"G\"\n    RETURN\n"
                + "PROCEDURE P() _INIT1 EXPORT LOCAL\n    RETURN\nCLASS C\nMETHOD M() CLASS C EXPORT LOCAL\n    RETURN NIL\n"
                + "METHOD N() AS VOID DLLEXPORT \"N\"\n    RETURN\nACCESS A AS INT EXPORT LOCAL\n    RETURN 1\nEND CLASS\nFUNCTION Z() AS INT\n    RETURN 1\n",
                "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[]
            {
                "FUNCTION F() AS VOID", "FUNCTION G() AS VOID", "PROCEDURE P() _INIT1", "CLASS C", "METHOD M() CLASS C", "METHOD N() AS VOID",
                "ACCESS A AS INT", "FUNCTION Z() AS INT",
            }, actual.Entities.Select(e => e.SourceCode));
        }

        /// <summary>
        /// VODLL entities (XsParser.ParseVODLL). SubType Function or Procedure; SourceCode runs through the entry point
        /// or ordinal of the target (Q44: XsParser cuts my.dll.Entry at "dll" and KERNEL32.123 at KERNEL32, the adapter does not);
        /// the address, number, hint and charset behind it are not in it, as in XsParser; the modifiers are the
        /// BlockTokens; the last entity of the file ends at the end of the file. Values from XsParser (vo_dll golden).
        /// </summary>
        [Fact]
        public void Dll_Entities()
        {
            var actual = XsIdeAdapter.Build(
                "INTERNAL _DLL PROCEDURE P(a AS INT) STRICT:my.dll.Entry\n_DLL FUNCTION F() AS INT PASCAL:KERNEL32.123\n_DLL FUNCTION G() AS INT PASCAL:\"x.dll\".Name#12 AUTO\n",
                "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "VODLL P", "VODLL F", "VODLL G" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            var p = actual.Entities[0];
            Assert.Equal("Procedure", p.SubType);
            Assert.Equal("Strict", p.CallingConvention);
            Assert.Equal(new[] { "Internal" }, p.Modifiers);
            Assert.Equal(new[] { "INTERNAL" }, p.BlockTokens.Select(t => t.Type));
            Assert.Equal("INTERNAL _DLL PROCEDURE P(a AS INT) STRICT:my.dll.Entry", p.SourceCode);
            Assert.Equal("USUAL", p.TypeName);
            Assert.Equal(new[] { "a" }, p.Parameters.Select(x => x.Name));
            Assert.Equal("_DLL FUNCTION F() AS INT PASCAL:KERNEL32.123", actual.Entities[1].SourceCode);
            Assert.Equal("Function", actual.Entities[1].SubType);
            Assert.Equal("_DLL FUNCTION G() AS INT PASCAL:\"x.dll\".Name", actual.Entities[2].SourceCode);
            Assert.Equal(3, actual.Entities[2].Span.EndLine);       // the last entity of the file ends at the end of the file
        }

        /// <summary>A _DLL FUNCTION without its ':dll.entry' part still is an entity (no XsParser value to follow), the next entity parses.</summary>
        [Fact]
        public void Dll_MissingTarget_IsEntity()
        {
            var actual = XsIdeAdapter.Build("_DLL FUNCTION K() AS INT PASCAL\nFUNCTION Next() AS VOID\n    RETURN\n", "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "VODLL K", "Function Next" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            Assert.Equal("_DLL FUNCTION K() AS INT PASCAL", actual.Entities[0].SourceCode);
        }

        /// <summary>
        /// INIT and EXIT procedures (XsParser.ParseFuncProc): the SourceCode of the header runs through the INIT1/INIT2/INIT3/
        /// EXIT clause and starts at the XPP style INIT/EXIT prefix; the BlockTokens have the modifiers and the PROCEDURE keyword (XsParser
        /// has INIT or EXIT instead of it, Q47). The file-wide MEMVAR, FIELD and PUBLIC lines are no entities and extend or end nothing.
        /// Values from XsParser (vo_init_filewide golden).
        /// </summary>
        [Fact]
        public void InitExit_Entities_AndFileWideLinesAreNone()
        {
            var actual = XsIdeAdapter.Build(
                "MEMVAR a\nPUBLIC b := 1\nFIELD f IN c\nPROCEDURE A() _INIT1\n    RETURN\nSTATIC init procedure B()\n    RETURN\nexit procedure C()\n    RETURN\n",
                "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "Procedure A", "Procedure B", "Procedure C" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            Assert.Equal("PROCEDURE A() _INIT1", actual.Entities[0].SourceCode);
            Assert.Equal(3, actual.Entities[0].Span.StartLine);
            Assert.Equal("STATIC init procedure B()", actual.Entities[1].SourceCode);
            Assert.Equal(new[] { "STATIC", "PROCEDURE" }, actual.Entities[1].BlockTokens.Select(t => t.Type));
            Assert.Equal(new[] { "Public", "Static" }, actual.Entities[1].Modifiers);
            Assert.Equal("exit procedure C()", actual.Entities[2].SourceCode);
            Assert.Equal(7, actual.Entities[2].Span.StartLine);
        }

        /// <summary>
        /// VOStruct and Union entities (XsParser.ParseVoStruct, ParseVOUnion) with one Field per MEMBER line
        /// (ParseVoStructMember: "[]" appended for DIM). A dotted name puts the prefix into Namespace; the alignment of ALIGN n
        /// is the one interface (none without ALIGN, see AddVoStruct); the END line is in the BlockTokens. A struct without members (one diagnostic) still is an entity, its
        /// placeholder member is none. Values from XsParser (vo_structs golden).
        /// </summary>
        [Fact]
        public void VoStruct_Entities()
        {
            var actual = XsIdeAdapter.Build(
                "VOSTRUCT Ns.P ALIGN 2\n    MEMBER DIM a[4] AS BYTE\n    MEMBER b IS Point\nEND VOSTRUCT\nUNION U\n    MEMBER n AS INT\nVOSTRUCT E\nFUNCTION F() AS VOID\n    RETURN\n",
                "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "VOStruct P", "Field a", "Field b", "Union U", "Field n", "VOStruct E", "Function F" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            var p = actual.Entities[0];
            Assert.Equal("Ns", p.Namespace);
            Assert.Equal("USUAL", p.TypeName);
            Assert.Equal(new[] { "2" }, p.Interfaces);
            Assert.Equal("VOSTRUCT Ns.P ALIGN 2", p.SourceCode);
            Assert.Empty(actual.Entities[3].Interfaces);
            Assert.Empty(actual.Entities[5].Interfaces);
            Assert.Equal(new[] { "END", "VOSTRUCT" }, p.BlockTokens.Select(t => t.Type));
            Assert.Equal(3, p.Span.EndLine);
            var a = actual.Entities[1];
            Assert.Equal("P", a.ParentPath);
            Assert.Equal("BYTE[]", a.TypeName);
            Assert.True(a.SingleLine);
            Assert.Equal("MEMBER DIM a[4] AS BYTE", a.SourceCode);
            Assert.Equal("Point", actual.Entities[2].TypeName);
            Assert.Equal("U", actual.Entities[4].ParentPath);
            Assert.Equal("INT", actual.Entities[4].TypeName);
        }

        /// <summary>
        /// A dotted-name struct inside BEGIN NAMESPACE: the Namespace of the struct entity is the enclosing namespace followed by
        /// the prefix of its name, as for a class (TypeNamespace); the struct is a sibling of the namespace's other entities (no
        /// ParentPath), its members are its Fields, and the END NAMESPACE line ends it (no END VOSTRUCT of its own, so no END
        /// block tokens; the span ends at the MEMBER line).
        /// </summary>
        [Fact]
        public void VoStruct_DottedNameInNamespace()
        {
            var actual = XsIdeAdapter.Build("BEGIN NAMESPACE N\nVOSTRUCT A.B.S\n    MEMBER x AS INT\nEND NAMESPACE\n", "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "Namespace N", "VOStruct S", "Field x" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            var s = actual.Entities[1];
            Assert.Equal("N.A.B", s.Namespace);
            Assert.Null(s.ParentPath);
            Assert.Equal("VOSTRUCT A.B.S", s.SourceCode);
            Assert.Empty(s.BlockTokens);
            Assert.Equal(2, s.Span.EndLine);        // 0-based
            Assert.Equal("S", actual.Entities[2].ParentPath);
        }

        /// <summary>
        /// A VOSTRUCT without a name is no struct for the new parser (VOSTRUCT is an entity keyword only in front of a name): the
        /// header, its MEMBER lines and its END VOSTRUCT build no entity, and the function behind it is the only one.
        /// </summary>
        [Fact]
        public void VoStruct_Nameless_BuildsNoEntity()
        {
            foreach (var header in new[] { "VOSTRUCT", "[A] VOSTRUCT" })
            {
                var actual = XsIdeAdapter.Build(header + "\nMEMBER x AS INT\nEND VOSTRUCT\nFUNCTION F() AS VOID\n    RETURN\n", "f.prg", new IdeOptions { Dialect = "VO" });
                Assert.Equal(new[] { "Function F" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            }
        }

        /// <summary>A MEMBER line without AS or IS is a Field of type USUAL (XsParser.ParseDataType without a type), also with DIM.</summary>
        [Fact]
        public void VoStruct_MemberWithoutAs_IsUsual()
        {
            var actual = XsIdeAdapter.Build("VOSTRUCT S\n    MEMBER a\n    MEMBER DIM b[2]\n    MEMBER c AS INT\n", "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "VOStruct S", "Field a", "Field b", "Field c" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            Assert.Equal(new[] { "USUAL", "USUAL[]", "INT" }, actual.Entities.Skip(1).Select(e => e.TypeName));
            Assert.Equal("MEMBER a", actual.Entities[1].SourceCode);
            Assert.All(actual.Entities.Skip(1), e => Assert.True(e.SingleLine));
        }

        /// <summary>
        /// A stray END VOSTRUCT line (behind a struct that already has its END, or after a function) is an END line for
        /// XsParser.IsEndOfEntity (IsEndLine): the entity before it ends at the last token before that line, not at its EOS,
        /// as before an END CLASS; it is no entity of its own.
        /// </summary>
        [Fact]
        public void VoStruct_StrayEndLine_EndsTheEntityBefore()
        {
            const string withStray = "FUNCTION F() AS VOID\n    RETURN\nEND VOSTRUCT\n";
            const string withoutStray = "FUNCTION F() AS VOID\n    RETURN\nFUNCTION G() AS VOID\n    RETURN\n";
            var stray = XsIdeAdapter.Build(withStray, "f.prg", new IdeOptions { Dialect = "VO" });
            var next = XsIdeAdapter.Build(withoutStray, "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "Function F" }, stray.Entities.Select(e => e.Kind + " " + e.Name));
            int returnEnd = withStray.IndexOf("RETURN", StringComparison.Ordinal) + "RETURN".Length;
            Assert.Equal(returnEnd - 1, stray.Entities[0].Span.Stop);                 // ends at RETURN (Stop is inclusive)
            Assert.Equal(returnEnd, next.Entities[0].Span.Stop);                      // the same function before another entity takes its line break
            var twice = XsIdeAdapter.Build("VOSTRUCT S\n    MEMBER x AS INT\nEND VOSTRUCT\nEND VOSTRUCT\nFUNCTION F() AS VOID\n    RETURN\n", "f.prg", new IdeOptions { Dialect = "VO" });
            Assert.Equal(new[] { "VOStruct S", "Field x", "Function F" }, twice.Entities.Select(e => e.Kind + " " + e.Name));
        }

        /// <summary>
        /// A GLOBAL that follows a USING ends the USING at the token before the GLOBAL line (XsParser's tokenBefore of the
        /// line start), not at the token before the declarator: the span of a VOGlobal starts at its name (corpus
        /// run, C260.prg). Values from XsParser (XsParserBaseline dump of the same text).
        /// </summary>
        [Fact]
        public void Using_FollowedByGlobal_EndsBeforeTheGlobalLine()
        {
            var actual = XsIdeAdapter.Build("// dialect: VO\nUSING System\n[A] GLOBAL p AS INT\nUSING System.Text\nGLOBAL q, r AS INT\nFUNCTION F() AS VOID\n    RETURN\n",
                "f.prg", new IdeOptions { Dialect = "VO" });
            var usings = actual.Entities.Where(e => e.Kind == "Using").Select(e => (e.Span.EndLine, e.Span.EndColumn, e.Span.Stop)).ToArray();
            Assert.Equal(new[] { (1, 13, 27), (3, 18, 65) }, usings);
        }

        [Theory]
        [MemberData(nameof(Fixtures))]
        public void Blocks_MatchGolden(string name)
        {
            var (golden, actual) = Build(name, new IdeOptions { Blocks = true });
            AssertMatches(name, golden, actual, IdeArea.Blocks);
        }

        /// <summary>
        /// UDC lines that a rule word accounts for are no Unsupported region: the standard header's SET, COUNT,
        /// COPY and TEXT ... ENDTEXT, the file's GETSTATE, a line holding the file's #xtranslate WITH, and C431's member-level
        /// PROPERTY ... GETSET under its #command PROPERTY (no Property entity, as XsParser). FOOBAR x y stays unsupported. The entities
        /// are the golden's apart from XsParser's COPY STRUCTURE entity (Q73, fixture-allowlist).
        /// </summary>
        [Fact]
        public void UdcLines_AreNotUnsupported()
        {
            var (golden, actual) = Build("udc_lines", new IdeOptions { Blocks = true, Locals = true });
            var source = File.ReadAllText(Path.Combine(IdeGoldenTests.FixtureDir, "udc_lines.prg"));
            var unsupported = Assert.Single(actual.Unsupported);
            Assert.Equal("command (name followed by name/keyword/literal)", unsupported.Construct);
            Assert.Equal("FOOBAR x y\r\n", source.Substring(unsupported.Start, unsupported.Stop - unsupported.Start + 1));     // the statement with its EOS
            Assert.Equal(golden.Entities.Where(e => !(e.Kind == "Structure" && e.Name == "TO")).Select(e => e.Kind + " " + e.Name),
                actual.Entities.Select(e => e.Kind + " " + e.Name));
            Assert.DoesNotContain(actual.Entities, e => e.Name == "testprop2");
            Assert.Equal(golden.LocalsByEntity["|Function|Start|0"].Select(l => l.Name), actual.LocalsByEntity["|Function|Start|0"].Select(l => l.Name));
            // the TEXT ... ENDTEXT block as XsParser shows it (PP_text at TEXT, closed by PP_endtext at ENDTEXT)
            var (goldenBlocks, actualBlocks) = Build("udc_lines", new IdeOptions { Blocks = true });
            Assert.Equal(BlockText(goldenBlocks.Blocks.Single(b => b.Keyword == "PP_text")), BlockText(Assert.Single(actualBlocks.Blocks)));

            // the same lines without the fixture's rules: the standard header's commands are supported, the file's are unknown
            var inline = XsIdeAdapter.Build("FUNCTION F() AS VOID\r\n    SET DELETED ON\r\n    COPY STRUCTURE TO x FIELDS a\r\n    GETSTATE DWORD Set.Cpu\r\n",
                "f.prg", new IdeOptions { Dialect = "VO" }, out var lines);
            var unknown = Assert.Single(inline.Unsupported);
            Assert.Equal("command (name followed by name/keyword/literal)", unknown.Construct);
            Assert.Equal(new[] { ("SET", true), ("COPY", true), ("GETSTATE", false) }, lines.Select(l => (l.Word, l.Known)));
            Assert.Equal(new[] { 1, 2, 3 }, lines.Select(l => l.Line));
        }

        private static string BlockText(IdeBlock b)
            => b.Keyword + " " + b.Token.Type + "@" + b.Token.Start + ":" + b.Token.Line + " closed " + b.Closed + " canJump " + b.CanJump + " ["
                + string.Join(", ", b.Children.Select(c => c.Keyword + " " + c.Token.Type + "@" + c.Token.Start + ":" + c.Token.Line)) + "]";

        /// <summary>
        /// A TEXT command's text block is XsParser's PP_text block; ENDTEXT behind a line continuation closes it (the compiler's
        /// text mode; Q74: XsParser keeps it open), a TEXT without ENDTEXT (the text ends at the next entity) stays open.
        /// </summary>
        [Fact]
        public void TextBlocks_ArePpTextBlocks()
        {
            const string src = "FUNCTION F() AS VOID\r\nTEXT TO c\r\nsome;\r\nENDTEXT\r\nTEXT\r\nx\r\n  ENDTEXT\r\nTEXT TO d\r\nno end\r\nFUNCTION G() AS VOID\r\n";
            var blocks = XsIdeAdapter.Build(src, "f.prg", new IdeOptions { Dialect = "VO", Blocks = true }).Blocks;
            Assert.Equal(new[]
            {
                "PP_text PP_TEXT@22:1 closed True canJump False [PP_endtext PP_ENDTEXT@40:3]",
                "PP_text PP_TEXT@49:4 closed True canJump False [PP_endtext PP_ENDTEXT@60:6]",
                "PP_text PP_TEXT@69:7 closed False canJump False []",
            }, blocks.Select(BlockText));
        }

        [Fact]
        public void Blocks_OnlyWhenRequested()
        {
            var actual = XsIdeAdapter.Build("FUNCTION F() AS VOID\n    IF TRUE\n    ENDIF\n", "f.prg", new IdeOptions());
            Assert.Empty(actual.Blocks);
        }

        [Theory]
        [MemberData(nameof(Fixtures))]
        public void Locals_MatchGolden(string name)
        {
            var (golden, actual) = Build(name, new IdeOptions { Locals = true });
            AssertMatches(name, golden, actual, IdeArea.Locals);
        }

        [Fact]
        public void Locals_OnlyWhenRequested()
        {
            var actual = XsIdeAdapter.Build("FUNCTION F() AS VOID\n    LOCAL x AS INT\n", "f.prg", new IdeOptions());
            Assert.Empty(actual.LocalsByEntity);
        }

        /// <summary>The dialect default for a local without a type: OBJECT in Core, USUAL in VO (XsParser._missingType).</summary>
        [Theory]
        [InlineData("Core", "OBJECT")]
        [InlineData("VO", "USUAL")]
        public void Locals_MissingType_IsDialectDefault(string dialect, string expected)
        {
            var actual = XsIdeAdapter.Build("FUNCTION F() AS VOID\n    LOCAL x, y := 1\n    FOR LOCAL i := 1 TO 3\n    NEXT\n", "f.prg", new IdeOptions { Dialect = dialect, Locals = true });
            var locals = actual.LocalsByEntity["|Function|F|0"];
            Assert.Equal(new[] { "x", "y", "i" }, locals.Select(l => l.Name));
            Assert.All(locals, l => Assert.Equal(expected, l.TypeName));
        }

        /// <summary>
        /// The variables of a designation are locals (Q69, XsParser declares one nameless local per line): VAR (a, b) := e
        /// as $VAR$ / Var, LOCAL (c AS INT, d AS STRING) := e with the AS types; a tuple type is written as the adapter presents it.
        /// </summary>
        [Fact]
        public void Locals_DesignationsAndTupleTypes()
        {
            var actual = XsIdeAdapter.Build("FUNCTION F(t AS OBJECT) AS VOID\n    VAR (a, b) := t\n    LOCAL (c AS INT, d AS STRING) := t\n"
                + "    LOCAL e AS (INT, STRING)\n    LOCAL g AS TUPLE(x AS INT, y AS List<INT>)\n", "f.prg", new IdeOptions { Locals = true });
            var locals = actual.LocalsByEntity["|Function|F|0"];
            Assert.Equal(new[] { "a", "b", "c", "d", "e", "g" }, locals.Select(l => l.Name));
            Assert.Equal(new[] { "$VAR$", "$VAR$", "INT", "STRING", "(INT,STRING)", "TUPLE(x AS INT,y AS List<INT>)" }, locals.Select(l => l.TypeName));
            Assert.Equal(new[] { "Var", "Var", "As", "As", "As", "As" }, locals.Select(l => l.LocalKind));
            Assert.All(locals.Take(4), l => Assert.Null(l.Expression));
            Assert.Equal((1, 9, 1, 9), (locals[0].Span.StartLine, locals[0].Span.StartColumn, locals[0].Span.EndLine, locals[0].Span.EndColumn));
            Assert.Equal((2, 11, 2, 18), (locals[2].Span.StartLine, locals[2].Span.StartColumn, locals[2].Span.EndLine, locals[2].Span.EndColumn));
        }

        /// <summary>
        /// The declarations in a block lambda of a property's initializer are locals of the
        /// property, as those in a block lambda of a member body are locals of the member (and as XsParser's locals pass, which
        /// reads the property's text, has them).
        /// </summary>
        [Fact]
        public void Locals_BlockLambdaInPropertyInitializer_BelongToTheProperty()
        {
            var actual = XsIdeAdapter.Build("CLASS C\n    PROPERTY P AS Lazy<STRING> AUTO GET SET := Lazy<STRING>{{ =>\n        VAR cName := \"x\"\n"
                + "        RETURN cName\n    }}\n    PROPERTY Q AS INT AUTO GET SET := 1\nEND CLASS\n", "f.prg", new IdeOptions { Locals = true });
            var locals = actual.LocalsByEntity["C|Property|P|0"];
            Assert.Equal(new[] { "cName" }, locals.Select(l => l.Name));
            Assert.Equal(2, locals[0].Span.StartLine);
            Assert.Empty(actual.LocalsByEntity["C|Property|Q|0"]);
        }

        /// <summary>
        /// An implied local carries XsParser's ImpliedKind (XsParser.prg ParseForLocalDeclaration and
        /// ParseForInlineLocals), which the language service's type lookup (XSharpLookup.ResolveImpliedType) switches on. A
        /// designation's variables have none (XsParser has no such local, Q69); declared locals have none.
        /// </summary>
        [Fact]
        public void Locals_ImpliedKind()
        {
            var actual = XsIdeAdapter.Build("FUNCTION F(c AS OBJECT[], o AS OBJECT) AS VOID\n    VAR a := Foo{}\n    FOREACH VAR b IN c\n    NEXT\n"
                + "    FOR VAR i := 1 TO 3\n    NEXT\n    BEGIN USING VAR u := Bar{}\n    END USING\n    IF o IS Foo VAR p\n    ENDIF\n"
                + "    Baz(OUT VAR q)\n    VAR (r, s) := o\n    LOCAL t := 1 AS INT\n", "f.prg", new IdeOptions { Locals = true });
            var locals = actual.LocalsByEntity["|Function|F|0"];
            Assert.Equal(new[] { "a", "b", "i", "u", "p", "q", "r", "s", "t" }, locals.Select(l => l.Name));
            Assert.Equal(new[] { "Assignment", "InCollection", "LoopCounter", "Using", "TypeCheck", "OutParam", null, null, null },
                locals.Select(l => l.ImpliedKind));
        }

        /// <summary>
        /// The tests' and the benchmarks' corpus options are the IDE adapter's (and so the runner's) options: the
        /// options drive #include resolution and #if evaluation, so every preprocessor-relevant option must agree.
        /// </summary>
        [Theory]
        [InlineData("Core", "src/Runtime/XSharp.Core/CollationHelpers/CreateResx.prg")]
        [InlineData("VO", "src/Runtime/VOSDK/Applications/PaulStuff/Prg/ChildWinForm.prg")]
        public void CorpusOptions_MatchAdapterOptions(string dialect, string path)
        {
            var expected = XsIdeAdapter.ParseOptionsFor(dialect);
            var file = Corpus.ToAbsolute(path);     // BenchCorpus resolves a relative path against the current directory
            foreach (var actual in new[] { Corpus.OptionsFor(file), XSharp.Syntax.Bench.BenchCorpus.OptionsFor(file) })
            {
                Assert.Equal(expected.Dialect, actual.Dialect);
                Assert.Equal(expected.IncludePaths.ToArray(), actual.IncludePaths.ToArray());
                Assert.Equal(expected.NoStdDef, actual.NoStdDef);
                Assert.Equal(expected.StdDefs, actual.StdDefs);
                Assert.Equal(expected.VOPreprocessorBehaviour, actual.VOPreprocessorBehaviour);
                Assert.Equal(expected.PreprocessorSymbolNames, actual.PreprocessorSymbolNames);
                Assert.Equal(expected.RuntimeAssemblies, actual.RuntimeAssemblies);
                Assert.Equal(expected.ArrayZero, actual.ArrayZero);
                Assert.Equal(expected.ClrVersion, actual.ClrVersion);
                Assert.Equal(expected.ParseLevel, actual.ParseLevel);
                Assert.Equal(expected.SupportsMemvars, actual.SupportsMemvars);
                Assert.Equal(expected.CaseSensitive, actual.CaseSensitive);
                Assert.Equal(
                    new[] { expected.vo1, expected.vo2, expected.vo3, expected.vo4, expected.vo5, expected.vo6, expected.vo7, expected.vo9, expected.vo10, expected.vo11, expected.vo12, expected.vo13, expected.vo14, expected.vo15, expected.vo16, expected.vo17, expected.xpp1, expected.fox2, expected.lb },
                    new[] { actual.vo1, actual.vo2, actual.vo3, actual.vo4, actual.vo5, actual.vo6, actual.vo7, actual.vo9, actual.vo10, actual.vo11, actual.vo12, actual.vo13, actual.vo14, actual.vo15, actual.vo16, actual.vo17, actual.xpp1, actual.fox2, actual.lb });
            }
            Assert.NotEmpty(expected.IncludePaths);
        }

        /// <summary>The adapter parses XBase++ and Harbour files with their own dialect; other names stay unsupported.</summary>
        [Fact]
        public void ParseOptionsFor_XppAndHarbour()
        {
            Assert.Equal(LanguageService.CodeAnalysis.XSharp.XSharpDialect.XPP, XsIdeAdapter.ParseOptionsFor("XPP").Dialect);
            Assert.Equal(LanguageService.CodeAnalysis.XSharp.XSharpDialect.Harbour, XsIdeAdapter.ParseOptionsFor("harbour").Dialect);
            Assert.Throws<ArgumentException>(() => XsIdeAdapter.ParseOptionsFor("Vulcan"));
        }

        /// <summary>
        /// FoxPro with the project's option values (as XParseOptions.FromVsValues takes them): "memvar+" turns the
        /// MemVars option on, without it it is off.
        /// </summary>
        [Fact]
        public void ParseOptionsFor_FoxProWithMemvar()
        {
            var with = XsIdeAdapter.ParseOptionsFor("FoxPro", new[] { "memvar+" });
            Assert.Equal(LanguageService.CodeAnalysis.XSharp.XSharpDialect.FoxPro, with.Dialect);
            Assert.True(with.HasOption2(LanguageService.CodeAnalysis.XSharp.CompilerOption.MemVars, null!, null!));
            foreach (var without in new[] { XsIdeAdapter.ParseOptionsFor("foxpro"), XsIdeAdapter.ParseOptionsFor("FoxPro", Array.Empty<string>()),
                XsIdeAdapter.ParseOptionsFor("FoxPro", new[] { "memvar-" }) })
            {
                Assert.Equal(LanguageService.CodeAnalysis.XSharp.XSharpDialect.FoxPro, without.Dialect);
                Assert.False(without.HasOption2(LanguageService.CodeAnalysis.XSharp.CompilerOption.MemVars, null!, null!));
            }
            // the dialect argument decides, also over a "dialect:" value
            Assert.Equal(LanguageService.CodeAnalysis.XSharp.XSharpDialect.FoxPro, XsIdeAdapter.ParseOptionsFor("FoxPro", new[] { "dialect:Core", "memvar+" }).Dialect);
        }

        /// <summary>A command of FoxProCmd.xh is a standard-header command word for FoxPro, not for Core.</summary>
        [Fact]
        public void StandardHeaderWords_FoxPro()
        {
            Assert.True(XsIdeAdapter.IsStandardHeaderCommandWord("SCATTER", "FoxPro"));
            Assert.False(XsIdeAdapter.IsStandardHeaderCommandWord("SCATTER", "Core"));
            // FoxProSql.xh, which FoxProCmd.xh includes
            Assert.True(XsIdeAdapter.IsStandardHeaderCommandWord("ALTER", "FoxPro"));
        }

        #region XPP

        /// <summary>The adapter output of an XPP text, with blocks and locals.</summary>
        private static IdeFile BuildXpp(string text) => XsIdeAdapter.Build(text, "f.prg", new IdeOptions { Dialect = "XPP", Blocks = true, Locals = true });

        /// <summary>Kind, Name, ParentPath, Modifiers, ClassType, SingleLine and span (startLine:startColumn-endLine:endColumn (start-stop)) of an entity.</summary>
        private static string XppShape(IdeEntity e)
        {
            var s = e.Span;
            return e.Kind + " " + e.Name + " p=" + e.ParentPath + " m=[" + string.Join(",", e.Modifiers) + "] ct=" + e.ClassType + " sl=" + e.SingleLine
                + " " + s.StartLine + ":" + s.StartColumn + "-" + s.EndLine + ":" + s.EndColumn + " (" + s.Start + "-" + s.Stop + ")";
        }

        private static string XppBlockTokens(IdeEntity e) => string.Join(",", e.BlockTokens.Select(t => t.Type + "@" + t.Start));

        /// <summary>
        /// A method declared in the class body and implemented after ENDCLASS gives two members,
        /// Bar_declaration from the declaration line and Bar from the implementation (which takes the declaration's visibility), and
        /// an INLINE METHOD gives one. Values from XsParserBaseline dump of the same text (dialect XPP), except Baz's end: XsParser
        /// moves it to the EOS after ENDCLASS (Q4, the next entity's WithEnd across the END line); the adapter ends it as a member
        /// before an END line (Q11). The locals of an implementation body are its own (XsParser: Foo|Method|Bar|0 local b).
        /// </summary>
        [Fact]
        public void XppMethod_DeclarationAndImplementation_TwoMembers()
        {
            var actual = BuildXpp("CLASS Foo\nEXPORTED:\n   SYNC METHOD Bar\n   INLINE METHOD Baz() AS INT\n      RETURN 1\nENDCLASS\n\nMETHOD Bar(a AS INT) AS LOGIC\n   LOCAL b := 1\n   RETURN b\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[Public] ct=XPP sl=False 0:0-5:9 (0-92)",
                "Method Bar_declaration p=Foo m=[Public] ct= sl=True 2:3-2:19 (23-38)",
                "Method Baz p=Foo m=[Public] ct= sl=False 3:3-4:14 (42-82)",       // XsParser 3:3-5:9 (42-92), Q4
                "Method Bar p=Foo m=[Public] ct= sl=False 7:0-9:12 (94-151)",
            }, actual.Entities.Select(XppShape));
            var type = actual.Entities[0];
            Assert.Equal("CLASS Foo", type.SourceCode);
            Assert.Equal("USUAL", type.TypeName);
            Assert.Equal("ID@6,ENDCLASS@84", XppBlockTokens(type));     // XsParser.ParseXppClass adds the token behind CLASS
            var declaration = actual.Entities[1];
            Assert.Equal("PUBLIC : \r\n METHOD Bar_declaration", declaration.SourceCode);
            Assert.Equal("USUAL", declaration.TypeName);
            Assert.Equal("SYNC@23,METHOD@28", XppBlockTokens(declaration));
            Assert.Empty(declaration.Parameters);
            var inline = actual.Entities[2];
            Assert.Equal("INLINE METHOD Baz() AS INT", inline.SourceCode);
            Assert.Equal("INT", inline.TypeName);
            Assert.Equal("INLINE@42,METHOD@49", XppBlockTokens(inline));
            var implementation = actual.Entities[3];
            Assert.Equal("METHOD Bar(a AS INT) AS LOGIC", implementation.SourceCode);
            Assert.Equal("LOGIC", implementation.TypeName);
            Assert.Equal("METHOD@94", XppBlockTokens(implementation));
            Assert.Equal(new[] { "a INT" }, implementation.Parameters.Select(p => p.Name + " " + p.TypeName));
            Assert.Equal(new[] { "b" }, actual.LocalsByEntity["Foo|Method|Bar|0"].Select(l => l.Name));
            Assert.Empty(actual.LocalsByEntity["Foo|Method|Baz|0"]);
        }

        /// <summary>
        /// A file-level METHOD is attached as XsParser.FindXPPClass does: METHOD a:M to the class
        /// named A (ignoring case), METHOD M without prefix to the last XPP class before it (B), METHOD C:M (no class C) and a
        /// METHOD before any CLASS to no class, with no Modifiers. The visibility is that of the class's M_declaration. Values
        /// from XsParserBaseline dump of the same text, except B's M_declaration end: XsParser moves it to the EOS after ENDCLASS
        /// (Q4; A's is accepted by the oldNextHasOtherParent condition, B's next entity has the same parent).
        /// </summary>
        [Fact]
        public void XppImplementation_NamedAndFallbackAttach()
        {
            var actual = BuildXpp("METHOD First()\n   RETURN NIL\nCLASS A\nHIDDEN:\n   METHOD M\nENDCLASS\nCLASS B\nPROTECTED:\n   METHOD M\nENDCLASS\n"
                + "METHOD M()\n   RETURN NIL\nMETHOD a:M()\n   RETURN NIL\nMETHOD C:M()\n   RETURN NIL\n");
            Assert.Equal(new[]
            {
                "Method First p= m=[] ct= sl=False 0:0-1:14 (0-28)",
                "Class A p= m=[Public] ct=XPP sl=False 2:0-5:9 (29-65)",
                "Method M_declaration p=A m=[Private] ct= sl=True 4:3-4:12 (48-56)",       // XsParser 4:3-5:9 (48-65), Q4
                "Class B p= m=[Public] ct=XPP sl=False 6:0-9:9 (66-105)",
                "Method M_declaration p=B m=[Protected] ct= sl=True 8:3-8:12 (88-96)",     // XsParser 8:3-9:9 (88-105), Q4
                "Method M p=B m=[Protected] ct= sl=False 10:0-11:14 (106-130)",
                "Method M p=A m=[Private] ct= sl=False 12:0-13:14 (131-157)",
                "Method M p= m=[] ct= sl=False 14:0-15:14 (158-184)",                       // XsParser 14:0-16:0, Q3/Q12 (end of file)
            }, actual.Entities.Select(XppShape));
            Assert.Equal("METHOD a:M()", actual.Entities[6].SourceCode);
            Assert.Equal("METHOD@131", XppBlockTokens(actual.Entities[6]));
        }

        /// <summary>
        /// The members take the visibility of the last visibility section above them, Public before the first
        /// one; a member line ends at the last token before the next member line, over the visibility lines between. Values from
        /// XsParserBaseline dump of the same text, except d: XsParser keeps Protected after EXPORTED: (EXPORTED is no modifier for
        /// its ParseVisibilityAndModifiers, so the line is no entity start; not reproduced, a quirk) and ends d at the end of the
        /// file (9:0 (72-86), Q3/Q12).
        /// </summary>
        [Fact]
        public void XppVisibility_AppliesToFollowingMembers()
        {
            var actual = BuildXpp("CLASS Foo\n   VAR a\nHIDDEN:\n   VAR b\nPROTECTED:\n   METHOD c\nEXPORTED:\n   VAR d\nENDCLASS\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[Public] ct=XPP sl=False 0:0-8:9 (0-86)",
                "Field a p=Foo m=[Public] ct= sl=True 1:3-2:8 (13-26)",
                "Field b p=Foo m=[Private] ct= sl=True 3:3-4:11 (30-46)",
                "Method c_declaration p=Foo m=[Protected] ct= sl=True 5:3-6:10 (50-68)",
                "Field d p=Foo m=[Public] ct= sl=True 7:3-7:9 (72-77)",
            }, actual.Entities.Select(XppShape));
            Assert.Equal(new[] { "PUBLIC : \r\n VAR a", "PRIVATE : \r\n VAR b", "PROTECTED : \r\n METHOD c_declaration", "PUBLIC : \r\n VAR d" },
                actual.Entities.Skip(1).Select(e => e.SourceCode));
        }

        /// <summary>
        /// One Field per name of a VAR line, all with the line's AS type, CLASS VAR with "STATIC" in its SourceCode
        /// and no Static modifier (XsParser.ParseXppClassVars passes only the visibility). Values from XsParserBaseline dump of the
        /// same text, except a, which XsParser ends before it starts (1:3-0:10 (13-9), Q13 (1) as for fields), and d at the end of
        /// the file (5:0 (47-61), Q3/Q12).
        /// </summary>
        [Fact]
        public void XppClassVars_OneFieldPerName()
        {
            var actual = BuildXpp("CLASS Foo\n   VAR a, b AS INT\n   CLASS VAR c\n   VAR d\nENDCLASS\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[Public] ct=XPP sl=False 0:0-4:9 (0-61)",
                "Field a p=Foo m=[Public] ct= sl=True 1:3-1:8 (13-17)",
                "Field b p=Foo m=[Public] ct= sl=True 1:3-1:19 (13-28)",
                "Field c p=Foo m=[Public] ct= sl=True 2:3-2:15 (32-43)",
                "Field d p=Foo m=[Public] ct= sl=True 3:3-3:9 (47-52)",
            }, actual.Entities.Select(XppShape));
            Assert.Equal(new[] { "INT", "INT", "USUAL", "USUAL" }, actual.Entities.Skip(1).Select(e => e.TypeName));
            Assert.Equal(new[] { "PUBLIC : \r\n VAR a", "PUBLIC : \r\n VAR b", "PUBLIC : \r\nSTATIC VAR c", "PUBLIC : \r\n VAR d" },
                actual.Entities.Skip(1).Select(e => e.SourceCode));
            Assert.All(actual.Entities.Skip(1), e => Assert.Empty(e.BlockTokens));
        }

        /// <summary>
        /// An ACCESS ASSIGN ... METHOD line gives the Property Name_declaration (XsParser.ParseXppProperty), TypeName
        /// the AS type, SourceCode the line. Not as XsParser: its IsStartOfEntity takes ACCESS/ASSIGN only before an identifier, so it
        /// never reaches ParseXppProperty and the line is no entity (XsParserBaseline dump of the same text: no Property, _name ends
        /// at 3:49 (81) over the line, an Access block at 36); a quirk, the members are kept. The other values are from that dump,
        /// except Bar_declaration at the end of the file (6:0 (85-104), Q3/Q12).
        /// </summary>
        [Fact]
        public void XppProperty_DeclarationName()
        {
            var actual = BuildXpp("CLASS Foo\nEXPORTED:\n   VAR _name\n   ACCESS ASSIGN METHOD Name VAR _name AS STRING\n   METHOD Bar\nENDCLASS\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[Public] ct=XPP sl=False 0:0-5:9 (0-104)",
                "Field _name p=Foo m=[Public] ct= sl=True 2:3-2:13 (23-32)",
                "Property Name_declaration p=Foo m=[Public] ct= sl=True 3:3-3:49 (36-81)",
                "Method Bar_declaration p=Foo m=[Public] ct= sl=True 4:3-4:14 (85-95)",
            }, actual.Entities.Select(XppShape));
            var property = actual.Entities[2];
            Assert.Equal("STRING", property.TypeName);
            Assert.Equal("ACCESS ASSIGN METHOD Name VAR _name AS STRING", property.SourceCode);
            Assert.Equal("ACCESS@36,ASSIGN@43", XppBlockTokens(property));
        }

        /// <summary>
        /// A block and a LOCAL inside an INLINE METHOD body and inside a file-level METHOD body
        /// belong to that method. Values from XsParserBaseline dump of the same text (dialect XPP): the same two If blocks and one
        /// local per method (no diff left; Baz_declaration's end behind ENDCLASS is Q4, allowlisted).
        /// </summary>
        [Fact]
        public void XppBodies_BlocksAndLocals()
        {
            var actual = BuildXpp("CLASS Foo\nEXPORTED:\n   INLINE METHOD Bar(a)\n      LOCAL x := 1\n      IF a\n         x := 2\n      ENDIF\n      RETURN x\n"
                + "   METHOD Baz\nENDCLASS\n\nMETHOD Baz(b)\n   LOCAL y := 2\n   IF b\n      y := 3\n   ENDIF\n   RETURN y\n");
            Assert.Equal(new[] { "If@69", "If@174" }, actual.Blocks.Select(b => b.Keyword + "@" + b.Token.Start));
            Assert.All(actual.Blocks, b => Assert.True(b.Closed));
            Assert.Equal(new[] { "x USUAL As 3:12-3:17" }, actual.LocalsByEntity["Foo|Method|Bar|0"].Select(LocalShape));
            Assert.Equal(new[] { "y USUAL As 12:9-12:14" }, actual.LocalsByEntity["Foo|Method|Baz|0"].Select(LocalShape));
            Assert.Empty(actual.LocalsByEntity["Foo|Method|Baz_declaration|0"]);
        }

        private static string LocalShape(IdeLocal l)
            => l.Name + " " + l.TypeName + " " + l.LocalKind + " " + l.Span.StartLine + ":" + l.Span.StartColumn + "-" + l.Span.EndLine + ":" + l.Span.EndColumn;

        /// <summary>
        /// A <c>LOCAL name := ...</c> line that is an opaque UDC statement because a #translate rule
        /// word stands in its initializer declares the local, as the compiler and XsParser do. Values from XsParserBaseline dump of the
        /// same text (dialect VO), except o's expression: XsParser reads it from the preprocessed tokens (<c>new Example( 2)</c>, Q101).
        /// A UDC line of another shape declares nothing.
        /// </summary>
        [Fact]
        public void UdcLocalLine_DeclaresTheLocal()
        {
            var actual = XsIdeAdapter.Build("#xtranslate new <Exp> ( [<args,...>] ) => <Exp>():new([<args>])\n#command SHOW <x> => QOut(<x>)\nPROCEDURE main()\n"
                + "    LOCAL o := new Example(2)\n    SHOW new Example(1)\n    LOCAL p := 1\n    RETURN\n", "f.prg", new IdeOptions { Dialect = "VO", Locals = true });
            var locals = actual.LocalsByEntity["|Procedure|main|0"];
            Assert.Equal(new[] { "o USUAL As 3:10-3:28", "p USUAL As 5:10-5:15" }, locals.Select(LocalShape));
            Assert.Equal("new Example(2)", locals[0].Expression);
        }

        /// <summary>
        /// The XPP entities come out the same from the incremental fragments as from a full build (the class is
        /// one fragment; the implementations are attached in the file-level pass), also after an edit in front of them.
        /// </summary>
        /// <summary>
        /// Roslyn's CompositeText.RemoveSplitLineBreaksAndEmptySegments throws ArgumentOutOfRangeException when a change of
        /// an update meets a text that an earlier change of the same update made a composite of segments, around CR and LF (found
        /// by a seeded random search: 1 to 3 changes per update next to CR / LF, the text a mix of CRLF, lone CR and lone LF). The
        /// update builds the text without WithChanges: every update applies, and the text is the changes applied in order.
        /// </summary>
        [Fact]
        public void Update_ChangesAroundCrLf_NoCompositeTextFailure()
        {
            var rnd = new Random(179);
            var sb = new System.Text.StringBuilder("FUNCTION F() AS VOID\r\n");
            for (int i = 0; i < 3000; i++)
            {
                sb.Append(rnd.Next(4) switch { 0 => "ab\r\n", 1 => "c\rx\n", 2 => "\r", _ => "\n" });
            }
            var expected = sb.ToString();
            var document = XsIdeDocument.Parse(expected, new IdeParseOptions { Dialect = "Core" });
            for (int round = 0; round < 400; round++)
            {
                var changes = new List<IdeTextChange>();
                int n = 1 + rnd.Next(3);
                for (int k = 0; k < n; k++)
                {
                    int pos = rnd.Next(expected.Length);
                    for (int t = 0; t < 20 && expected[pos] != '\r' && expected[pos] != '\n'; t++)
                        pos = rnd.Next(expected.Length);
                    int del = Math.Min(rnd.Next(3), expected.Length - pos);
                    string ins = rnd.Next(4) switch { 0 => "", 1 => "\r", 2 => "\n", _ => "q" };
                    changes.Add(new IdeTextChange(pos, del, ins));
                    expected = expected.Remove(pos, del).Insert(pos, ins);
                }
                document.Update(changes);
            }
            Assert.Equal(expected, document.Tree.Text.ToString());
        }

        [Fact]
        public void XppEntities_FragmentsEqualFullBuild()
        {
            const string text = "CLASS A\nHIDDEN:\n   METHOD M\nENDCLASS\nCLASS B\nPROTECTED:\n   METHOD M\nENDCLASS\nMETHOD M()\n   RETURN NIL\nMETHOD a:M()\n   RETURN NIL\n";
            var options = new IdeParseOptions { Dialect = "XPP", Blocks = true, Locals = true, VerifyReuse = true };
            var document = XsIdeDocument.Parse(text, options);
            var full = BuildXpp(text);
            Assert.Equal(full.Entities.Select(XppShape), document.Current.File.Entities.Select(XppShape));
            var edited = document.Update(new[] { new IdeTextChange(0, 0, "// x\n") });
            var editedFull = BuildXpp("// x\n" + text);
            Assert.Equal(editedFull.Entities.Select(XppShape), edited.File.Entities.Select(XppShape));
            Assert.Equal(new[] { "B", "A" }, edited.File.Entities.Where(e => e.Name == "M" && e.Kind == "Method").Select(e => e.ParentPath));
        }

        #endregion

        #region FoxPro

        /// <summary>The adapter output of a FoxPro text, with blocks and locals.</summary>
        private static IdeFile BuildFox(string text) => XsIdeAdapter.Build(text, "f.prg", new IdeOptions { Dialect = "FoxPro", Blocks = true, Locals = true });

        /// <summary>
        /// The class (ClassType FoxPro, no default visibility, BlockTokens the modifiers, DEFINE, CLASS and the end
        /// line), one Field per name of a class variable line (SourceCode "FIELD name AS type" when the line has several names), one
        /// Field per initialised field line and one ARRAY Field per DIMENSION line. Values from XsParserBaseline dump of the same text
        /// (dialect FoxPro), except: the base type (XsParser drops it, Q103); cA, which XsParser ends before it starts (1:3-0:27 (30-26),
        /// Q13 (1) as for fields); nY's AS type (XsParser: USUAL and the SourceCode without " AS INT", Q104) and its end (XsParser runs it
        /// to the end of the file, 3:3-7:0 (67-148)); the DIMENSION fields, for which XsParser builds no entity (Q106).
        /// </summary>
        [Fact]
        public void FoxClass_EntityShapes()
        {
            var actual = BuildFox("DEFINE CLASS Foo AS Custom\n   cA, cB AS INT\n   PROTECTED nX = 1\n   HIDDEN FIELD nY = 2 AS INT\n   DIMENSION aList[10]\n"
                + "   DIMENSION aGrid(3)\nENDDEFINE\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[] ct=FoxPro sl=False 0:0-6:10 (0-148)",
                "Field cA p=Foo m=[Public] ct= sl=True 1:3-1:5 (30-31)",            // XsParser 1:3-0:27 (30-26), Q13
                "Field cB p=Foo m=[Public] ct= sl=True 1:3-1:17 (30-43)",
                "Field nX p=Foo m=[Protected] ct= sl=True 2:3-2:20 (47-63)",
                "Field nY p=Foo m=[Private] ct= sl=True 3:3-3:30 (67-93)",          // XsParser 3:3-7:0 (67-148), Q106
                "Field aList p=Foo m=[Public] ct= sl=True 4:3-4:23 (97-116)",       // no entity in XsParser, Q106
                "Field aGrid p=Foo m=[Public] ct= sl=True 5:3-5:22 (120-138)",      // no entity in XsParser, Q106
            }, actual.Entities.Select(XppShape));
            var type = actual.Entities[0];
            Assert.Equal("DEFINE CLASS Foo AS Custom", type.SourceCode);
            Assert.Equal("Custom", type.BaseTypeName);                              // XsParser null, Q103
            Assert.Equal("DEFINE@0,CLASS@7,ENDDEFINE@139", XppBlockTokens(type));
            Assert.Equal(new[] { "INT", "INT", "USUAL", "INT", "ARRAY", "ARRAY" }, actual.Entities.Skip(1).Select(e => e.TypeName));
            Assert.Equal(new[] { "FIELD cA AS INT", "FIELD cB AS INT", "PROTECTED nX = 1", "HIDDEN FIELD nY = 2 AS INT", "DIMENSION aList[10]", "DIMENSION aGrid(3)" },
                actual.Entities.Skip(1).Select(e => e.SourceCode));
            Assert.Equal(new[] { "", "", "PROTECTED@47", "HIDDEN@67", "", "" }, actual.Entities.Skip(1).Select(XppBlockTokens));
            Assert.Equal("1", actual.Entities[3].Value);
        }

        /// <summary>
        /// A FoxPro method whose name ends in _ACCESS or _ASSIGN (ignoring case) is an Access or Assign
        /// of the stripped name (XsParser.ParseFoxMethod :3566-3574), any other one a Method; the signature, SourceCode and the END tokens
        /// as for a METHOD. Spans and BlockTokens from XsParserBaseline dump of the same text; not as XsParser (Q102): ParseFoxMethod
        /// never consumes FUNCTION/PROCEDURE, so its ParseSignature reads no name: three Methods named "" without parameters or type,
        /// SourceCode the modifiers only, and the suffix check never fires. The locals of a method body are its own (XsParser:
        /// Foo|Method||1 local x).
        /// </summary>
        [Fact]
        public void FoxMethod_AccessAssignSuffix()
        {
            var actual = BuildFox("DEFINE CLASS Foo AS Custom\n   FUNCTION Name_Access() AS STRING\n      RETURN \"\"\n   ENDFUNC\n   PROCEDURE Name_ASSIGN(v)\n"
                + "      LOCAL x\n   ENDPROC\n   PROTECTED FUNCTION Run(a AS INT) AS LOGIC\n      RETURN .T.\nENDDEFINE\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[] ct=FoxPro sl=False 0:0-9:10 (0-214)",
                "Access Name p=Foo m=[Public] ct= sl=False 1:3-3:11 (30-89)",       // XsParser Method "", Q102
                "Assign Name p=Foo m=[Public] ct= sl=False 4:3-6:11 (93-142)",      // XsParser Method "", Q102
                "Method Run p=Foo m=[Protected] ct= sl=False 7:3-8:16 (146-203)",   // XsParser Method "", Q102
            }, actual.Entities.Select(XppShape));
            Assert.Equal(new[] { "STRING", "USUAL", "LOGIC" }, actual.Entities.Skip(1).Select(e => e.TypeName));
            Assert.Equal(new[] { "FUNCTION Name_Access() AS STRING", "PROCEDURE Name_ASSIGN(v)", "PROTECTED FUNCTION Run(a AS INT) AS LOGIC" },
                actual.Entities.Skip(1).Select(e => e.SourceCode));
            Assert.Equal(new[] { "FUNCTION@30,ENDFUNC@82", "PROCEDURE@93,ENDPROC@135", "PROTECTED@146,FUNCTION@156" }, actual.Entities.Skip(1).Select(XppBlockTokens));
            Assert.Equal(new[] { "v USUAL" }, actual.Entities[2].Parameters.Select(p => p.Name + " " + p.TypeName));
            Assert.Equal(new[] { "a INT" }, actual.Entities[3].Parameters.Select(p => p.Name + " " + p.TypeName));
            Assert.Equal(new[] { "x" }, actual.LocalsByEntity["Foo|Assign|Name|0"].Select(l => l.Name));
            Assert.Empty(actual.LocalsByEntity["Foo|Access|Name|0"]);
        }

        /// <summary>
        /// An IMPLEMENTS line adds its type to the class's Interfaces and is no entity, so the member before it runs over
        /// it (XsParser.ParseFoxFields returns no entity, the next entity's WithEnd(tokenBefore) moves the end). Values from XsParserBaseline
        /// dump of the same text, except the base type (Q103) and nA's end: XsParser runs the last member over ENDDEFINE to the end of the
        /// file (2:3-5:0 (49-103)).
        /// </summary>
        [Fact]
        public void FoxClass_ImplementsAddsInterface()
        {
            var actual = BuildFox("DEFINE CLASS Foo AS Custom\n   IMPLEMENTS IFoo\n   nA = 1\n   IMPLEMENTS IBar EXCLUDE IN \"x.dll\"\nENDDEFINE\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[] ct=FoxPro sl=False 0:0-4:10 (0-103)",
                "Field nA p=Foo m=[Public] ct= sl=True 2:3-3:38 (49-93)",           // XsParser 2:3-5:0 (49-103)
            }, actual.Entities.Select(XppShape));
            Assert.Equal(new[] { "IFoo", "IBar" }, actual.Entities[0].Interfaces);
            Assert.Equal("nA = 1", actual.Entities[1].SourceCode);
        }

        /// <summary>
        /// An ADD OBJECT line is a Field of the AS type, SourceCode the whole line, BlockTokens its modifiers. Values
        /// from XsParserBaseline dump of the same text, except oLbl's visibility (XsParser parses the modifiers behind OBJECT but builds
        /// the member with those in front of ADD: Public, Q105) and its end (XsParser runs it to the end of the file, 2:3-4:0 (84-128)).
        /// </summary>
        [Fact]
        public void FoxAddObject_Entity()
        {
            var actual = BuildFox("DEFINE CLASS Foo AS Form\n   ADD OBJECT oBtn AS CommandButton WITH Caption = \"OK\"\n   ADD OBJECT PROTECTED oLbl AS Label\nENDDEFINE\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[] ct=FoxPro sl=False 0:0-3:10 (0-128)",
                "Field oBtn p=Foo m=[Public] ct= sl=True 1:3-1:56 (28-80)",
                "Field oLbl p=Foo m=[Protected] ct= sl=True 2:3-2:38 (84-118)",     // XsParser [Public] (Q105), 2:3-4:0 (84-128)
            }, actual.Entities.Select(XppShape));
            Assert.Equal(new[] { "CommandButton", "Label" }, actual.Entities.Skip(1).Select(e => e.TypeName));
            Assert.Equal(new[] { "ADD OBJECT oBtn AS CommandButton WITH Caption = \"OK\"", "ADD OBJECT PROTECTED oLbl AS Label" },
                actual.Entities.Skip(1).Select(e => e.SourceCode));
            Assert.Equal(new[] { "", "PROTECTED@95" }, actual.Entities.Skip(1).Select(XppBlockTokens));
        }

        /// <summary>
        /// A typed or FIELD line in a method body ends the body and is a member of the class, as in ANTLR;
        /// a DIMENSION statement stays in the body and declares no field. XsParser (dump of the same text) keeps both lines in the
        /// method (Method "" 1:3-6:19 (30-130), locals k and nAfter: Q108) and builds no entity for the DIMENSION line either, so the
        /// adapter matches it there.
        /// </summary>
        [Fact]
        public void FoxMethod_TypedLineEndsBody()
        {
            var actual = BuildFox("DEFINE CLASS Foo AS Custom\n   PROCEDURE Run\n      LOCAL k\n      DIMENSION aD[3]\n      k = 1\n   cAfter AS STRING\n"
                + "   FIELD nAfter = 4\nENDDEFINE\n");
            Assert.Equal(new[]
            {
                "Class Foo p= m=[] ct=FoxPro sl=False 0:0-7:10 (0-141)",
                "Method Run p=Foo m=[Public] ct= sl=False 1:3-4:12 (30-91)",        // XsParser Method "" 1:3-6:19 (30-130), Q102/Q108
                "Field cAfter p=Foo m=[Public] ct= sl=True 5:3-5:20 (95-111)",      // no entity in XsParser, Q108
                "Field nAfter p=Foo m=[Public] ct= sl=True 6:3-6:20 (115-131)",     // no entity in XsParser, Q108
            }, actual.Entities.Select(XppShape));
            Assert.Equal(new[] { "STRING", "USUAL" }, actual.Entities.Skip(2).Select(e => e.TypeName));
            Assert.Equal(new[] { "k" }, actual.LocalsByEntity["Foo|Method|Run|0"].Select(l => l.Name));
        }

        /// <summary>
        /// The FoxPro class is one fragment, so its entities come out the same from the incremental
        /// fragments as from a full build, also after an edit in front of it and inside a method body.
        /// </summary>
        [Fact]
        public void FoxEntities_FragmentsEqualFullBuild()
        {
            const string text = "DEFINE CLASS A AS Custom\n   IMPLEMENTS IFoo\n   nA = 1\n   FUNCTION Get_Access\n      RETURN 1\n   ENDFUNC\n"
                + "   PROCEDURE Run\n      LOCAL k\nENDDEFINE\nFUNCTION F()\n   RETURN 1\n";
            var options = new IdeParseOptions { Dialect = "FoxPro", Blocks = true, Locals = true, VerifyReuse = true };
            var document = XsIdeDocument.Parse(text, options);
            var full = BuildFox(text);
            Assert.Equal(full.Entities.Select(XppShape), document.Current.File.Entities.Select(XppShape));
            var edited = document.Update(new[] { new IdeTextChange(0, 0, "// x\n") });
            var editedText = "// x\n" + text;
            Assert.Equal(BuildFox(editedText).Entities.Select(XppShape), edited.File.Entities.Select(XppShape));
            int body = editedText.IndexOf("LOCAL k", StringComparison.Ordinal);
            edited = document.Update(new[] { new IdeTextChange(body, 0, "LOCAL m\n      ") });
            editedText = editedText.Insert(body, "LOCAL m\n      ");
            var editedFull = BuildFox(editedText);
            Assert.Equal(editedFull.Entities.Select(XppShape), edited.File.Entities.Select(XppShape));
            Assert.Equal(new[] { "Class A", "Field nA", "Access Get", "Method Run", "Function F" }, edited.File.Entities.Select(e => e.Kind + " " + e.Name));
            Assert.Equal(new[] { "IFoo" }, edited.File.Entities[0].Interfaces);
            // edits that move a member's end: an IMPLEMENTS line behind nA (nA runs over it), a typed line in Run's body (it ends the body)
            int behindNa = editedText.IndexOf("   FUNCTION Get_Access", StringComparison.Ordinal);
            var nAEnd = edited.File.Entities[1].Span.Stop;
            edited = document.Update(new[] { new IdeTextChange(behindNa, 0, "   IMPLEMENTS IBar\n") });
            editedText = editedText.Insert(behindNa, "   IMPLEMENTS IBar\n");
            Assert.Equal(BuildFox(editedText).Entities.Select(XppShape), edited.File.Entities.Select(XppShape));
            Assert.Equal(nAEnd + "   IMPLEMENTS IBar\n".Length, edited.File.Entities[1].Span.Stop);
            Assert.Equal(new[] { "IFoo", "IBar" }, edited.File.Entities[0].Interfaces);
            int inRun = editedText.IndexOf("ENDDEFINE", StringComparison.Ordinal);
            edited = document.Update(new[] { new IdeTextChange(inRun, 0, "   cTyped AS STRING\n") });
            editedText = editedText.Insert(inRun, "   cTyped AS STRING\n");
            Assert.Equal(BuildFox(editedText).Entities.Select(XppShape), edited.File.Entities.Select(XppShape));
            Assert.Equal(new[] { "Class A", "Field nA", "Access Get", "Method Run", "Field cTyped", "Function F" }, edited.File.Entities.Select(e => e.Kind + " " + e.Name));
        }

        /// <summary>
        /// Q107: a dotted field line and an array element line declare no member and give no
        /// entity; the member before them ends in front of them, as in XsParser, which builds a Field there (dump of the same text: Field
        /// oChild 2:3-2:21 (30-47) and Field aList 3:3-5:0 (51-73); nB as here).
        /// </summary>
        [Fact]
        public void FoxField_DottedAndElementLines_NoEntity()
        {
            var actual = BuildFox("DEFINE CLASS Bar\n   nB = 1\n   oChild.Name = \"x\"\n   aList[1] = 2\nENDDEFINE\n");
            Assert.Equal(new[]
            {
                "Class Bar p= m=[] ct=FoxPro sl=False 0:0-4:10 (0-73)",
                "Field nB p=Bar m=[Public] ct= sl=True 1:3-1:10 (20-26)",
            }, actual.Entities.Select(XppShape));
        }

        private static string FoxLocalShape(IdeLocal l)
            => l.Name + " " + l.TypeName + " " + l.LocalKind + " " + (l.IsArray ? "array " : "") + (l.Expression != null ? "=" + l.Expression + " " : "")
                + l.Span.StartLine + ":" + l.Span.StartColumn + "-" + l.Span.EndLine + ":" + l.Span.EndColumn + " (" + l.Span.Start + "-" + l.Span.Stop + ")";

        /// <summary>
        /// The locals of the FoxPro declaration statements as XsParser reads them (ParseMemvarDeclarationStatement for
        /// LPARAMETERS / PARAMETERS / MEMVAR, ParseXBaseVar for PRIVATE / PUBLIC, ParseLocalVar for LOCAL ARRAY, ParseFoxProDim and
        /// ParseDimensionVar for DIMENSION / DECLARE with ParseArraySubFox). Values from an XsParserBaseline dump of the same text (dialect
        /// FoxPro, memvar+); F1 to F3 are XsParser's locals except three R10 lines, F4 is R10 only. Not as XsParser: cName (a '&amp;' right
        /// behind PUBLIC is no ID behind the PUBLIC modifier, so XsParser reads nothing; behind a comma ParseXBaseVar reads it); aP (XsParser stops at the
        /// '(' of aValues and loses the rest of the line, Q109); the DIMENSION of this.aRows declares no local (XsParser: a nameless ARRAY
        /// local 16:13-16:11 (282-280), the generic allowlist entry for unnamed locals); F4 has no locals in XsParser (Q109: it stops at the M. prefix, at ARRAY behind PUBLIC and at
        /// the M. of LOCAL m.k). The typed LPARAMETERS name keeps its type (Q109: XsParser stops at AS). Without the memvar option only
        /// LPARAMETERS and LOCAL [ARRAY] declare locals, as in XsParser (dump: F1 a, b and F3 d, e). The offsets are the dump's minus one
        /// (Q10: SourceWalker.ParseLocals adds one).
        /// </summary>
        [Fact]
        public void FoxLocals_AsXsParser()
        {
            const string text = "FUNCTION F1\n   LPARAMETERS a, b\n   RETURN a\n\nFUNCTION F2\n   PRIVATE x, y = 1, z AS INT\n   PUBLIC aValues(3,3), aP[2]\n"
                + "   PARAMETERS p1, p2\n   MEMVAR mv\n   PUBLIC &cName\n   RETURN x\n\nFUNCTION F3\n   DIMENSION a(3,3) AS INT, b[2]\n   DECLARE c(5)\n"
                + "   LOCAL ARRAY d[5], e(2)\n   DIMENSION this.aRows(10)\n   RETURN a\n\nFUNCTION F4\n   LPARAMETERS m.lp, q AS STRING, r\n"
                + "   PUBLIC ARRAY pa(4)\n   LOCAL m.k\n   RETURN 1\n";
            var actual = XsIdeAdapter.Build(text, "f.prg", new IdeOptions { Dialect = "FoxPro", VsValues = new[] { "dialect:FoxPro", "memvar+" }, Locals = true });
            Assert.Equal(new[] { "a USUAL As 1:3-1:18 (15-30)", "b USUAL As 1:3-1:18 (15-30)" }, actual.LocalsByEntity["|Function|F1|0"].Select(FoxLocalShape));
            Assert.Equal(new[]
            {
                "x USUAL As 5:11-5:11 (68-68)",
                "y USUAL As =1 5:14-5:18 (71-75)",
                "z USUAL As 5:21-5:21 (78-78)",
                "aValues USUAL As 6:10-6:16 (97-103)",
                "aP USUAL As array 6:24-6:28 (111-115)",            // XsParser: none (Q109)
                "p1 USUAL As 7:3-7:19 (120-136)",
                "p2 USUAL As 7:3-7:19 (120-136)",
                "mv USUAL As 8:3-8:11 (141-149)",
                "cName USUAL As 9:10-9:15 (161-166)",               // XsParser: none, a first '&' stops PUBLIC (Q109)
            }, actual.LocalsByEntity["|Function|F2|0"].Select(FoxLocalShape));
            Assert.Equal(new[]
            {
                "a INT As array 13:13-13:25 (206-218)",
                "b ARRAY As 13:28-13:31 (221-224)",
                "c ARRAY As 14:11-14:14 (237-240)",
                "d USUAL As array 15:15-15:18 (257-260)",
                "e USUAL As 15:21-15:21 (263-263)",
            }, actual.LocalsByEntity["|Function|F3|0"].Select(FoxLocalShape));
            Assert.Equal(new[]                                      // XsParser: none (Q109)
            {
                "lp USUAL As 20:3-20:34 (324-355)",
                "q STRING As 20:3-20:34 (324-355)",
                "r USUAL As 20:3-20:34 (324-355)",
                "pa USUAL As 21:16-21:17 (373-374)",
                "k USUAL As 22:11-22:11 (390-390)",
            }, actual.LocalsByEntity["|Function|F4|0"].Select(FoxLocalShape));

            var without = XsIdeAdapter.Build(text, "f.prg", new IdeOptions { Dialect = "FoxPro", VsValues = new[] { "dialect:FoxPro" }, Locals = true });
            Assert.Equal(new[] { "a", "b" }, without.LocalsByEntity["|Function|F1|0"].Select(l => l.Name));
            Assert.Empty(without.LocalsByEntity["|Function|F2|0"]);
            Assert.Equal(new[] { "d", "e" }, without.LocalsByEntity["|Function|F3|0"].Select(l => l.Name));
            Assert.Equal(new[] { "lp", "q", "r", "k" }, without.LocalsByEntity["|Function|F4|0"].Select(l => l.Name));
        }

        /// <summary>
        /// Q110: a FoxPro DLL declaration is a VODLL entity as a VO <c>_DLL FUNCTION</c> line gives it: SubType
        /// Function, the alias as its name when there is one (the compiler declares the function under it), TypeName the written type or VOID
        /// without one (the compiler's foxdll), one parameter per foxdllparam (a nameless one named $param1, $param2, ... by position as the
        /// compiler names it; Ref for '@'), SourceCode the line. XsParser builds no entity for it (dump of the same text: only F, whose range starts
        /// at its own line), so the DLL lines are Q110.
        /// </summary>
        [Fact]
        public void FoxDll_Entity()
        {
            var actual = BuildFox("DECLARE INTEGER GetTickCount IN kernel32\nDECLARE Sleep IN win32api AS Wait INTEGER\n"
                + "DECLARE STRING GetEnv IN mylib.dll STRING @cName, INTEGER\nFUNCTION F()\n   RETURN 1\n");
            Assert.Equal(new[] { "VODLL GetTickCount", "VODLL Wait", "VODLL GetEnv", "Function F" }, actual.Entities.Select(e => e.Kind + " " + e.Name));
            var dlls = actual.Entities.Take(3).ToList();
            Assert.All(dlls, e => Assert.Equal("Function", e.SubType));
            Assert.All(dlls, e => Assert.False(e.SingleLine));      // as a VODLL of a _DLL line (golden vo_dll)
            Assert.All(dlls, e => Assert.Equal(new[] { "Public" }, e.Modifiers));
            Assert.Equal(new[] { 0, 1, 2 }, dlls.Select(e => e.Span.StartLine));
            Assert.Equal(new[] { 0, 1, 2 }, dlls.Select(e => e.Span.EndLine));
            Assert.Equal(new[] { "INTEGER", "VOID", "STRING" }, dlls.Select(e => e.TypeName));
            Assert.Equal(new[] { "DECLARE INTEGER GetTickCount IN kernel32", "DECLARE Sleep IN win32api AS Wait INTEGER",
                "DECLARE STRING GetEnv IN mylib.dll STRING @cName, INTEGER" }, dlls.Select(e => e.SourceCode));
            Assert.Empty(dlls[0].Parameters);
            Assert.Equal(new[] { "$param1 INTEGER As" }, dlls[1].Parameters.Select(p => p.Name + " " + p.TypeName + " " + p.ParamKind));
            Assert.Equal(new[] { "cName STRING Ref", "$param2 INTEGER As" }, dlls[2].Parameters.Select(p => p.Name + " " + p.TypeName + " " + p.ParamKind));
            Assert.Equal(3, actual.Entities[3].Span.StartLine);
        }

        /// <summary>
        /// FOR EACH (two keywords in FoxPro) is a For Each block as XsParser files it: the keyword "For Each" at FOR, EACH as its
        /// first child (the two-word start of Q8, mirrored), then the end line (XsParserBaseline dump of the same text: block|17 For Each,
        /// children For Each@EACH, Next).
        /// </summary>
        [Fact]
        public void FoxForEach_TwoWordBlock()
        {
            var actual = BuildFox("FUNCTION F(a)\n   FOR EACH x IN a\n   NEXT\n   RETURN 1\n");
            var block = Assert.Single(actual.Blocks);
            Assert.Equal("For Each", block.Keyword);
            Assert.Equal("FOR", block.Token.Type);
            Assert.Equal(new[] { "For Each EACH", "Next NEXT" }, block.Children.Select(c => c.Keyword + " " + c.Token.Type));
            Assert.True(block.CanJump);
        }

        /// <summary>
        /// SCAN ... ENDSCAN / END SCAN (FoxProCmd.xh commands, UDC statements of the new tree) is a Scan block as XsParser
        /// files it from its formatting rules SCAN,ENDSCAN / SCAN,END SCAN (XsParserBaseline dump of the same text): every token UDC_KEYWORD,
        /// ENDSCAN one EndScan child, END SCAN two End Scan children, no jump target (an EXIT goes to the FOR around it), a SCAN without an
        /// end stays open. Nested in a FOR and in another SCAN.
        /// </summary>
        [Fact]
        public void FoxScan_Block()
        {
            var actual = BuildFox("FUNCTION F()\n   FOR i := 1 TO 2\n      SCAN FOR x = 1\n         ? x\n         SCAN\n            EXIT\n         ENDSCAN\n"
                + "      END SCAN\n      SCAN\n      ENDSCAN\n   NEXT\n   SCAN ALL\n   RETURN 1\n");
            Assert.Equal(new[] { "For FOR 1", "Scan UDC_KEYWORD 2", "Scan UDC_KEYWORD 4", "Scan UDC_KEYWORD 8", "Scan UDC_KEYWORD 11" },
                actual.Blocks.Select(b => b.Keyword + " " + b.Token.Type + " " + b.Token.Line));
            Assert.Equal(new[] { "Exit EXIT 5", "Next NEXT 10" }, actual.Blocks[0].Children.Select(c => c.Keyword + " " + c.Token.Type + " " + c.Token.Line));
            Assert.Equal(new[] { "End Scan UDC_KEYWORD 7", "End Scan UDC_KEYWORD 7" }, actual.Blocks[1].Children.Select(c => c.Keyword + " " + c.Token.Type + " " + c.Token.Line));
            Assert.Equal(new[] { "EndScan UDC_KEYWORD 6" }, actual.Blocks[2].Children.Select(c => c.Keyword + " " + c.Token.Type + " " + c.Token.Line));
            Assert.Equal(new[] { "EndScan UDC_KEYWORD 9" }, actual.Blocks[3].Children.Select(c => c.Keyword + " " + c.Token.Type + " " + c.Token.Line));
            Assert.Empty(actual.Blocks[4].Children);
            Assert.Equal(new[] { true, true, true, true, false }, actual.Blocks.Select(b => b.Closed));
            Assert.All(actual.Blocks.Skip(1), b => Assert.False(b.CanJump));
            Assert.True(actual.Blocks[1].Children[1].Token.Start > actual.Blocks[1].Children[0].Token.Start);
        }

        /// <summary>A SCAN left open in one function is not closed by an ENDSCAN of the next one (XsParser clears its blocks at every entity).</summary>
        [Fact]
        public void FoxScan_OpenScanEndsAtTheMember()
        {
            var actual = BuildFox("FUNCTION F()\n   SCAN\n   RETURN 1\nFUNCTION G()\n   ENDSCAN\n   RETURN 2\n");
            var block = Assert.Single(actual.Blocks);
            Assert.Equal("Scan", block.Keyword);
            Assert.False(block.Closed);
        }

        /// <summary>Outside FoxPro SCAN is no keyword of the lexer, so a Core <c>SCAN</c> line opens no block.</summary>
        [Fact]
        public void Scan_Core_NoBlock()
        {
            var actual = XsIdeAdapter.Build("FUNCTION F()\n   SCAN\n   ENDSCAN\n   RETURN 1\n", "f.prg", new IdeOptions { Dialect = "Core", Blocks = true, Locals = true });
            Assert.Empty(actual.Blocks);
        }

        #endregion

        /// <summary>
        /// No diff of <paramref name="area"/> is a mismatch, and the diffs classified Unsupported are exactly the pinned ones,
        /// so that an unsupported region cannot silently absorb more diffs.
        /// </summary>
        private static void AssertMatches(string name, IdeFile golden, IdeFile actual, IdeArea area)
        {
            var diffs = IdeComparer.Compare(golden, actual, Allowlist.Load(AllowlistPath), area);
            Assert.True(!diffs.Any(d => d.Category == DiffCategory.Mismatch), name + ": mismatches in\n" + Describe(diffs));

            var unsupported = diffs.Where(d => d.Category == DiffCategory.Unsupported).Select(d => d.Key + " " + (d.Field ?? d.Rule.ToString()))
                .OrderBy(s => s, StringComparer.Ordinal).ToList();
            Assert.True(ExpectedUnsupported(name, area).SequenceEqual(unsupported),
                name + ": the Unsupported " + area + " diffs differ from IdeFixtures\\expected-unsupported.json; actual:\n" + string.Join("\n", unsupported));
        }

        /// <summary>The UDC statements of the block walk are the ones of the whole-tree walk, so the regions are equal.</summary>
        [Fact]
        public void Unsupported_FromBlockWalk_EqualsDescendantWalk()
        {
            int checkedFiles = 0;
            foreach (var path in Corpus.Files().Where(f => Corpus.KnownGapReason(f) == null))
            {
                var dialect = CorpusFiles.DialectFor(path) == CorpusFiles.VO ? "VO" : "Core";
                var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(File.ReadAllText(path)),
                    XsIdeAdapter.ParseOptionsFor(dialect), XsParseMode.Ide, path);
                var expectedStatements = tree.Root.DescendantNodes().OfType<UdcStatementSyntax>().ToList();
                if (expectedStatements.Count == 0)
                {
                    continue;
                }
                checkedFiles++;
                var collected = new List<UdcStatementSyntax>();
                BlockBuilder.Build(tree, TreeScan.Of(tree), collected);
                Assert.True(expectedStatements.Count == collected.Count, Path.GetFileName(path) + ": " + expectedStatements.Count + " UDC statements in the tree, " + collected.Count + " collected");
                var fromWalk = XsIdeAdapter.Unsupported(tree, collected);
                var fromTree = XsIdeAdapter.Unsupported(tree, null);
                Assert.True(fromTree.Select(u => u.Construct + "|" + u.Start + "|" + u.Stop).SequenceEqual(fromWalk.Select(u => u.Construct + "|" + u.Start + "|" + u.Stop)),
                    Path.GetFileName(path));
            }
            Assert.True(checkedFiles > 0, "no corpus file has a UDC statement");
        }

        internal static string ExpectedUnsupportedPath => Path.Combine(IdeGoldenTests.FixtureDir, "expected-unsupported.json");

        /// <summary>
        /// The pinned "Key Field" (Rule for missing/extra elements) of the Unsupported diffs of a fixture in one area, sorted
        /// ordinally. JSON: { fixture: { area: [ ... ] } }.
        /// </summary>
        private static List<string> ExpectedUnsupported(string name, IdeArea area)
        {
            using var doc = JsonDocument.Parse(File.ReadAllText(ExpectedUnsupportedPath, Encoding.UTF8));
            Assert.True(doc.RootElement.TryGetProperty(name, out var areas), "expected-unsupported.json has no entry for " + name);
            Assert.True(areas.TryGetProperty(area.ToString(), out var list), "expected-unsupported.json has no " + area + " entry for " + name);
            return list.EnumerateArray().Select(e => e.GetString()!).ToList();
        }
    }
}
