//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The VO entities: DEFINE and GLOBAL (XSharp.g4 vodefine, voglobal) with the file-wide STATIC variables, parsed by
    /// <c>ParseDefine</c> and <c>ParseGlobal</c>, _DLL FUNCTION/PROCEDURE (vodll, <c>ParseDll</c>) and VOSTRUCT/UNION with their
    /// MEMBER lines (vostruct, vounion, vostructmember, <c>ParseVoStruct</c>). VO options unless a test says otherwise.
    /// </summary>
    public class ParserVoEntityTests
    {
        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options ?? TestParser.VO);
            Assert.Empty(tree.GetParseDiagnostics());
            return tree;
        }

        private static string[] Shapes(SyntaxList<MemberDeclarationSyntax> members) => members.Select(m => TreeDump.Shape(m)).ToArray();

        // ---- DEFINE ----

        /// <summary>The DEFINE values the expression parser has to cope with, each one node.</summary>
        [Fact]
        public void Define_Forms()
        {
            var tree = ParseClean(
                "DEFINE A := 1\r\n" +
                "DEFINE B = 0x00020000U AS DWORD\r\n" +
                "STATIC DEFINE C := (-1)\r\n" +
                "INTERNAL DEFINE D := \"x\" + \"y\"\r\n" +
                "DEFINE E := {^1900-01-01:00:00:00}\r\n" +
                "DEFINE F := ccNone + 1 // c\r\n" +
                "DEFINE G := 11L\r\n" +
                "DEFINE H := -9999\r\n");
            Assert.All(tree.Root.Members, m => Assert.Equal(XsSyntaxKind.DefineDeclaration, m.Kind()));
            Assert.Equal(new[]
            {
                "DEFINE A := Literal",
                "DEFINE B = Literal AS DWORD",
                "STATIC DEFINE C := Paren[Unary(-)[Literal]]",
                "INTERNAL DEFINE D := Binary(+)[Literal, Literal]",
                "DEFINE E := Literal",
                "DEFINE F := Binary(+)[Name, Literal]",
                "DEFINE G := Literal",
                "DEFINE H := Unary(-)[Literal]",
            }, Shapes(tree.Root.Members));
            var a = Assert.IsType<DefineDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Empty(a.Modifiers);
            Assert.Equal(XsSyntaxKind.DEFINE, a.DefineKeyword.Kind());
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, a.AssignToken.Kind());
            Assert.Equal(XsSyntaxKind.None, a.AsKeyword.Kind());
            Assert.Null(a.Type);
            Assert.Equal(XsSyntaxKind.EOS, a.Eos.Kind());
            var b = Assert.IsType<DefineDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal(XsSyntaxKind.EQ, b.AssignToken.Kind());
            Assert.Equal(XsSyntaxKind.AS, b.AsKeyword.Kind());
            var f = Assert.IsType<DefineDeclarationSyntax>(tree.Root.Members[5]);
            Assert.Equal("ccNone + 1", f.Value.ToString());
        }

        /// <summary>A missing value is a missing expression with one diagnostic; the next line parses.</summary>
        [Fact]
        public void Define_MissingValue()
        {
            var src = "DEFINE X :=\r\nFUNCTION F() AS VOID\r\n";
            var tree = Parse(src, TestParser.VO);
            Assert.Equal(2, tree.Root.Members.Count);
            var define = Assert.IsType<DefineDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal("X", define.Identifier.Text);
            var value = Assert.IsType<NameExpressionSyntax>(define.Value);
            Assert.True(value.Identifier.IsMissing);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// DEFINE X 5 (no ':=' or '='): the assignment token is missing and so is the value (the 5 is not the value): the missing
        /// ':=' and the missing value are two diagnostics, one per missing piece; the 5 is skipped tokens (a third); the next
        /// line parses.
        /// </summary>
        [Fact]
        public void Define_MissingAssign_DiagnosticCount()
        {
            var tree = Parse("DEFINE X 5\r\nFUNCTION F() AS VOID\r\n", TestParser.VO);
            Assert.Equal(2, tree.Root.Members.Count);
            var define = Assert.IsType<DefineDeclarationSyntax>(tree.Root.Members[0]);
            Assert.True(define.AssignToken.IsMissing);
            Assert.True(Assert.IsType<NameExpressionSyntax>(define.Value).Identifier.IsMissing);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal(new[] { "XS1003", "XS1003", "XS1073" }, tree.GetParseDiagnostics().Select(d => d.Id));
        }

        [Fact]
        public void Define_Core()
        {
            var tree = ParseClean("DEFINE A := 1\r\n", XSharpParseOptions.Default);
            Assert.Equal("DEFINE A := Literal", TreeDump.Shape(tree.Root.Members.Single()));
        }

        /// <summary>XSharp.g4 vodefine has no attributes: lists in front of DEFINE become skipped tokens (one diagnostic), as for namespaces.</summary>
        [Fact]
        public void Define_AttributesAreSkipped()
        {
            var tree = Parse("[Obsolete] DEFINE A := 1\r\n", TestParser.VO);
            Assert.Equal("DEFINE A := Literal", TreeDump.Shape(tree.Root.Members.Single()));
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// DEFINE CLASS (FoxPro syntax; the VO lexer makes CLASS an ID there) stays a skipped entity; a DEFINE named
        /// Class with its value is a DEFINE.
        /// </summary>
        [Fact]
        public void Define_Class_StaysSkipped()
        {
            var tree = Parse("DEFINE CLASS Foo AS Custom\r\nENDDEFINE\r\nFUNCTION F() AS VOID\r\n", TestParser.VO);
            Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[0]);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Last());
            Assert.Equal("entity: DEFINE CLASS", XSharp.Syntax.Ide.ConstructNames.ConstructOf(tree, tree.GetParseDiagnostics().First()));
            Assert.Equal("DEFINE Class := Literal", TreeDump.Shape(ParseClean("DEFINE Class := 1\r\n").Root.Members.Single()));
        }

        // ---- GLOBAL and file-wide STATIC ----

        [Fact]
        public void Global_Forms()
        {
            var tree = ParseClean(
                "GLOBAL g AS INT\r\n" +
                "GLOBAL a, b := 2 AS LONG\r\n" +
                "STATIC GLOBAL p AS SomeFunc PTR\r\n" +
                "GLOBAL CONST c := 1 AS INT\r\n" +
                "GLOBAL DIM m[11,2] AS DWORD\r\n" +
                "PUBLIC GLOBAL d := {^1900-01-01} AS DATE\r\n" +
                "INTERNAL GLOBAL t := <CHAR>{ ' ' } AS CHAR[]\r\n");
            Assert.All(tree.Root.Members, m => Assert.Equal(XsSyntaxKind.GlobalDeclaration, m.Kind()));
            Assert.Equal(new[]
            {
                "GLOBAL g AS INT",
                "GLOBAL a, b := Literal AS LONG",
                "STATIC GLOBAL p AS Pointer(Id(SomeFunc))",
                "GLOBAL CONST c := Literal AS INT",
                "GLOBAL DIM m[2] AS DWORD",
                "PUBLIC GLOBAL d := Literal AS DATE",
                "INTERNAL GLOBAL t := Array<CHAR>(1) AS ArrayType(CHAR)[]", // the typed literal array
            }, Shapes(tree.Root.Members));
            var g = Assert.IsType<GlobalDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Empty(g.AttributeLists);
            Assert.Empty(g.Modifiers);
            Assert.Equal(XsSyntaxKind.GLOBAL, g.GlobalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.EOS, g.Eos.Kind());
            var c = Assert.IsType<GlobalDeclarationSyntax>(tree.Root.Members[3]);
            Assert.Equal(XsSyntaxKind.CONST, c.ConstKeyword.Kind());
            Assert.Empty(c.Declarators.Single().Modifiers);     // CONST belongs to the declaration, not to the declarator
        }

        /// <summary>
        /// A typed literal array (XSharp.g4 literalArray with &lt;type&gt;, <c>&lt;CHAR&gt;{ ' ' }</c>) as a GLOBAL's initializer
        /// (the String.prg GLOBAL): the GLOBAL line parses without a diagnostic and the
        /// next line parses.
        /// </summary>
        [Fact]
        public void Global_TypedArrayInitializer_Parses()
        {
            var tree = ParseClean("INTERNAL GLOBAL t := <CHAR>{ ' ' } AS CHAR[]\r\nGLOBAL g AS INT\r\n");
            Assert.Equal("INTERNAL GLOBAL t := Array<CHAR>(1) AS ArrayType(CHAR)[]", TreeDump.Shape(tree.Root.Members[0]));
            Assert.Equal("GLOBAL g AS INT", TreeDump.Shape(tree.Root.Members[1]));
        }

        [Fact]
        public void Global_Attributes()
        {
            var tree = ParseClean("[ThreadStatic] STATIC GLOBAL g AS INT\r\n");
            var g = Assert.IsType<GlobalDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal("[ThreadStatic]", TreeDump.Shape(g.AttributeLists.Single()));
            Assert.Equal("STATIC GLOBAL g AS INT", TreeDump.Shape(g));
        }

        /// <summary>
        /// Modifiers in front of GLOBAL USING: XSharp.g4 using_ takes none and no voglobal declares a variable named USING, so the
        /// line is a skipped entity with one diagnostic, as before (not a GLOBAL with a variable USING); GLOBAL USING without
        /// modifiers stays a using directive, and the next line parses.
        /// </summary>
        [Fact]
        public void Global_ModifiersBeforeUsing_AreSkippedEntity()
        {
            foreach (var line in new[] { "PUBLIC GLOBAL USING x", "STATIC GLOBAL USING System.Text" })
            {
                var tree = Parse(line + "\r\nFUNCTION F() AS VOID\r\n", TestParser.VO);
                Assert.Equal(new[] { XsSyntaxKind.SkippedEntity, XsSyntaxKind.FunctionDeclaration }, tree.Root.Members.Select(m => m.Kind()));
                Assert.Empty(tree.Root.DescendantNodes().OfType<GlobalDeclarationSyntax>());
                Assert.Single(tree.GetParseDiagnostics());
                Assert.Equal(0, tree.GetParseDiagnostics().Single().Location.GetLineSpan().StartLinePosition.Line);
            }
            var plain = ParseClean("GLOBAL USING System.Text\r\nFUNCTION F() AS VOID\r\n");
            Assert.IsType<UsingDirectiveSyntax>(plain.Root.Members[0]);
        }

        /// <summary>XSharp.g4 voglobal alternative 2: STATIC [CONST] variables at file level are globals without GLOBAL.</summary>
        [Fact]
        public void FileWideStatic()
        {
            var tree = ParseClean(
                "STATIC staticGlobal := {}\r\n" +
                "STATIC avalues[0] AS ARRAY\r\n" +
                "STATIC CONST k := 1 AS INT\r\n" +
                "FUNCTION F() AS VOID\r\n");
            Assert.Equal(new[]
            {
                "STATIC staticGlobal := Array(0)",
                "STATIC avalues[1] AS ARRAY",
                "STATIC CONST k := Literal AS INT",
                "FunctionDeclaration",
            }, Shapes(tree.Root.Members));
            foreach (var member in tree.Root.Members.Take(3))
            {
                var g = Assert.IsType<GlobalDeclarationSyntax>(member);
                Assert.Equal(XsSyntaxKind.None, g.GlobalKeyword.Kind());
                Assert.Equal(XsSyntaxKind.STATIC, g.Modifiers.Single().Kind());
            }
        }

        /// <summary>
        /// A file-level STATIC DIM (XSharp.g4 voglobal alternative 2 with the classvar DIM form): a global without GLOBAL, the
        /// DIM keyword is a declarator modifier (not a LOCAL, as the static local STATIC DIM is none).
        /// </summary>
        [Fact]
        public void FileWideStatic_Dim()
        {
            var tree = ParseClean("STATIC DIM a[3] AS INT\r\nSTATIC DIM b[2,4]\r\nFUNCTION F() AS VOID\r\n");
            Assert.Equal(new[] { "STATIC DIM a[1] AS INT", "STATIC DIM b[2]", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            var a = Assert.IsType<GlobalDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(XsSyntaxKind.None, a.GlobalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.STATIC, a.Modifiers.Single().Kind());
            Assert.Equal(XsSyntaxKind.DIM, a.Declarators.Single().Modifiers.Single().Kind());
        }

        /// <summary>Inside a function body STATIC x := 1 is a static local (a statement), not a global.</summary>
        [Fact]
        public void FileWideStatic_InFunctionBody_IsStatement()
        {
            var tree = ParseClean("FUNCTION F() AS VOID\r\nSTATIC x := 1\r\nRETURN\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.IsType<LocalDeclarationStatementSyntax>(function.Body.Statements[0]);
        }

        /// <summary>INTERNAL name at file level matches no grammar rule and stays a skipped entity.</summary>
        [Fact]
        public void FileWideInternal_StaysSkipped()
        {
            var tree = Parse("INTERNAL x AS INT\r\nFUNCTION F() AS VOID\r\n", TestParser.VO);
            Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[0]);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        [Fact]
        public void Global_InNamespace()
        {
            var tree = ParseClean("BEGIN NAMESPACE N\r\nGLOBAL g AS INT\r\nDEFINE D := 1\r\nSTATIC s := 2\r\nEND NAMESPACE\r\n");
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "GLOBAL g AS INT", "DEFINE D := Literal", "STATIC s := Literal" }, Shapes(ns.Members));
            Assert.NotNull(ns.End);
        }

        /// <summary>
        /// A VO class without END CLASS ends before DEFINE, GLOBAL and STATIC GLOBAL (top-level-only entities);
        /// a STATIC x := 1 line directly behind the class stays a field of the class (XsParser's parent rule).
        /// </summary>
        [Fact]
        public void VoClass_EndsAtDefineAndGlobal()
        {
            var tree = Parse("CLASS C\r\nEXPORT x AS INT\r\nSTATIC y := 1\r\nDEFINE Z := 1\r\nGLOBAL g AS INT\r\nMETHOD M() CLASS C\r\n", TestParser.VO);
            Assert.Equal(new[] { "ClassDeclaration", "DEFINE Z := Literal", "GLOBAL g AS INT", "MethodDeclaration" }, Shapes(tree.Root.Members));
            var c = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(new[] { "x", "y" }, c.Members.Select(m => Assert.IsType<FieldDeclarationSyntax>(m).Declarators.Single().Identifier.Text));
            Assert.Single(tree.GetParseDiagnostics());      // the missing END CLASS of the VO class only

            tree = Parse("CLASS C\r\nEXPORT x AS INT\r\nSTATIC GLOBAL sg AS INT\r\nSTATIC y := 1\r\n", TestParser.VO);
            Assert.Equal(new[] { "ClassDeclaration", "STATIC GLOBAL sg AS INT", "STATIC y := Literal" }, Shapes(tree.Root.Members));
            Assert.IsType<FieldDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members.Single());
        }

        // ---- _DLL FUNCTION / PROCEDURE ----

        /// <summary>XSharp.g4 vodll: the forms of the signature and of the dll.entry target.</summary>
        [Fact]
        public void Dll_Forms()
        {
            var src =
                "_DLL FUNCTION GetTickCount() AS DWORD PASCAL:KERNEL32.GetTickCount\r\n" +
                "_DLL FUNC F(a AS PSZ) AS PTR PASCAL:KERNEL32.GetProcAddress\r\n" +
                "INTERNAL _DLL FUNCTION G(a AS BYTE[]) AS LOGIC PASCAL:USER32.CharToOemBuffA\r\n" +
                "_DLL PROCEDURE P() STRICT:my.dll.Entry\r\n" +
                "_DLL FUNCTION H() AS INT PASCAL:KERNEL32.123\r\n" +
                "_DLL FUNCTION I() AS INT PASCAL:\"my.dll\".Name#12 AUTO\r\n";
            var tree = ParseClean(src);
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.All(tree.Root.Members, m => Assert.Equal(XsSyntaxKind.DllDeclaration, m.Kind()));
            Assert.Equal(new[]
            {
                "_DLL FUNCTION GetTickCount(0) AS DWORD PASCAL:Dll=KERNEL32 Entry=GetTickCount",
                "_DLL FUNC F(1) AS PTR PASCAL:Dll=KERNEL32 Entry=GetProcAddress",
                "INTERNAL _DLL FUNCTION G(1) AS LOGIC PASCAL:Dll=USER32 Entry=CharToOemBuffA",
                "_DLL PROCEDURE P(0) STRICT:Dll=my Ext=dll Entry=Entry",
                "_DLL FUNCTION H(0) AS INT PASCAL:Dll=KERNEL32 Ordinal=.123",
                "_DLL FUNCTION I(0) AS INT PASCAL:Dll=\"my.dll\" Entry=Name Hint=12 CharSet=AUTO",
            }, Shapes(tree.Root.Members));
            var first = Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Empty(first.AttributeLists);
            Assert.Empty(first.Modifiers);
            Assert.Equal(XsSyntaxKind.DLL, first.DllKeyword.Kind());
            Assert.Equal(XsSyntaxKind.FUNCTION, first.Keyword.Kind());
            Assert.Equal(XsSyntaxKind.AS, first.AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.PASCAL, first.CallingConvention.Kind());
            Assert.Equal(XsSyntaxKind.COLON, first.ColonToken.Kind());
            Assert.Equal(XsSyntaxKind.EOS, first.Eos.Kind());
            Assert.Equal("KERNEL32", first.Target!.DllName.Text);
            Assert.Equal(XsSyntaxKind.DOT, first.Target.EntryDot.Kind());
            Assert.Equal("GetTickCount", first.Target.EntryPoint.Text);
            var third = Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[2]);
            Assert.Equal(new[] { XsSyntaxKind.INTERNAL }, third.Modifiers.Select(m => m.Kind()));
            var procedure = Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[3]);
            Assert.Equal(XsSyntaxKind.PROCEDURE, procedure.Keyword.Kind());
            Assert.Null(procedure.ReturnType);
            Assert.Equal(XsSyntaxKind.None, procedure.AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.DOT, procedure.Target!.ExtensionDot.Kind());
            var ordinal = Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[4]);
            Assert.Equal(XsSyntaxKind.REAL_CONST, ordinal.Target!.Ordinal.Kind());
            Assert.Equal(XsSyntaxKind.None, ordinal.Target.EntryDot.Kind());
            var hint = Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[5]);
            Assert.Equal(XsSyntaxKind.STRING_CONST, hint.Target!.DllName.Kind());
            Assert.Equal(XsSyntaxKind.NEQ2, hint.Target.HintToken.Kind());
            Assert.Equal(XsSyntaxKind.INT_CONST, hint.Target.HintNumber.Kind());
            Assert.Equal(XsSyntaxKind.AUTO, hint.Target.CharSet.Kind());
        }

        /// <summary>An address token, an ordinal behind an extension, and the charsets.</summary>
        [Fact]
        public void Dll_TargetForms()
        {
            var tree = ParseClean(
                "_DLL FUNCTION A() AS INT PASCAL:USER32.Name@12 ANSI\r\n" +
                "_DLL FUNCTION B() AS INT PASCAL:USER32.Name@ UNICODE\r\n" +
                "_DLL FUNCTION C() AS INT PASCAL:my.dll.123 ANSI\r\n" +
                "_DLL FUNCTION D() AS INT PASCAL:USER32.Name12#13\r\n" +
                "_DLL FUNCTION E() AS INT PASCAL:USER32.Name 12\r\n" +
                "_DLL FUNCTION F() AS INT:USER32.F\r\n");
            Assert.Equal(new[]
            {
                "_DLL FUNCTION A(0) AS INT PASCAL:Dll=USER32 Entry=Name Addr Number=12 CharSet=ANSI",
                "_DLL FUNCTION B(0) AS INT PASCAL:Dll=USER32 Entry=Name Addr CharSet=UNICODE",
                "_DLL FUNCTION C(0) AS INT PASCAL:Dll=my Ext=dll Ordinal=.123 CharSet=ANSI",
                "_DLL FUNCTION D(0) AS INT PASCAL:Dll=USER32 Entry=Name12 Hint=13",
                "_DLL FUNCTION E(0) AS INT PASCAL:Dll=USER32 Entry=Name Number=12",
                "_DLL FUNCTION F(0) AS INT:Dll=USER32 Entry=F",
            }, Shapes(tree.Root.Members));
        }

        /// <summary>A parameter list continued with ';' over three lines is one DLL declaration (C371.prg).</summary>
        [Fact]
        public void Dll_ContinuedParameters()
        {
            var src =
                "_DLL FUNC GetPrivateProfileInt(lpAppName AS PSZ, lpKeyName AS PSZ, nDefault AS INT,;\r\n" +
                "\tlpFileName AS PSZ,;\r\n" +
                "\tx AS INT) AS DWORD PASCAL:KERNEL32.GetPrivateProfileIntA\r\n" +
                "FUNCTION Next() AS VOID\r\n";
            var tree = ParseClean(src);
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.Equal(new[]
            {
                "_DLL FUNC GetPrivateProfileInt(5) AS DWORD PASCAL:Dll=KERNEL32 Entry=GetPrivateProfileIntA",
                "FunctionDeclaration",
            }, Shapes(tree.Root.Members));
        }

        /// <summary>C134.prg: the attribute line with ';' in front of _DLL FUNCTION is the declaration's attribute list.</summary>
        [Fact]
        public void Dll_WithAttribute()
        {
            var tree = ParseClean("[DllImport(\"USER32.dll\")];\r\n_DLL FUNCTION J() AS INT PASCAL:USER32.J\r\nFUNCTION Next() AS VOID\r\n");
            var dll = Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal("[DllImport(1)]", TreeDump.Shape(dll.AttributeLists.Single()));
            Assert.Equal("_DLL FUNCTION J(0) AS INT PASCAL:Dll=USER32 Entry=J", TreeDump.Shape(dll));
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        /// <summary>
        /// A _DLL FUNCTION without its ':dll.entry' part is a declaration with a missing ':' (one diagnostic) and the
        /// next entity parses; so are a missing dll name, a missing entry point and a missing hint number.
        /// </summary>
        [Fact]
        public void Dll_MissingTarget()
        {
            var tree = Parse("_DLL FUNCTION K() AS INT PASCAL\r\nFUNCTION Next() AS VOID\r\n", TestParser.VO);
            Assert.Equal(2, tree.Root.Members.Count);
            var dll = Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[0]);
            Assert.True(dll.ColonToken.IsMissing);
            Assert.Null(dll.Target);
            Assert.Equal("K", dll.Identifier.Text);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Single(tree.GetParseDiagnostics());

            foreach (var (text, shape) in new[]
            {
                ("_DLL FUNCTION K() AS INT PASCAL:", "_DLL FUNCTION K(0) AS INT PASCAL:Dll=?"),
                ("_DLL FUNCTION K() AS INT PASCAL:KERNEL32", "_DLL FUNCTION K(0) AS INT PASCAL:Dll=KERNEL32 Entry=?"),
                ("_DLL FUNCTION K() AS INT PASCAL:KERNEL32.", "_DLL FUNCTION K(0) AS INT PASCAL:Dll=KERNEL32 Entry=?"),
                ("_DLL FUNCTION K() AS INT PASCAL:K.E@", "_DLL FUNCTION K(0) AS INT PASCAL:Dll=K Entry=E Addr"),
            })
            {
                tree = Parse(text + "\r\nFUNCTION Next() AS VOID\r\n", TestParser.VO);
                Assert.Equal(new[] { shape, "FunctionDeclaration" }, Shapes(tree.Root.Members));
                Assert.Equal(text.EndsWith("@") ? 0 : 1, tree.GetParseDiagnostics().Length);
            }
            // a hint without its number: '#' is a skipped token on that line only
            tree = Parse("_DLL FUNCTION K() AS INT PASCAL:K.E# AUTO\r\nFUNCTION Next() AS VOID\r\n", TestParser.VO);
            Assert.Equal(new[] { "_DLL FUNCTION K(0) AS INT PASCAL:Dll=K Entry=E", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>Tokens behind the target are skipped tokens on the Eos (one diagnostic), the next entity parses.</summary>
        [Fact]
        public void Dll_TrailingTokens_AreSkipped()
        {
            var tree = Parse("_DLL FUNCTION K() AS INT PASCAL:K.E AUTO extra\r\nFUNCTION Next() AS VOID\r\n", TestParser.VO);
            Assert.Equal(new[] { "_DLL FUNCTION K(0) AS INT PASCAL:Dll=K Entry=E CharSet=AUTO", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            Assert.Single(tree.GetParseDiagnostics());
            Assert.Equal("_DLL FUNCTION K() AS INT PASCAL:K.E AUTO extra\r\n", tree.Root.Members[0].ToFullString());
        }

        /// <summary>_DLL METHOD, ACCESS and ASSIGN are no vodll: they stay skipped entities and end a VO class.</summary>
        [Fact]
        public void Dll_MethodAccessAssign_StaySkipped()
        {
            var tree = Parse("_DLL METHOD M() AS INT PASCAL:K.M\r\n_DLL ACCESS A() AS INT PASCAL:K.A\r\n_DLL ASSIGN B() AS INT PASCAL:K.B\r\nFUNCTION F() AS VOID\r\n", TestParser.VO);
            Assert.Equal(4, tree.Root.Members.Count);
            Assert.All(tree.Root.Members.Take(3), m => Assert.IsType<SkippedEntitySyntax>(m));
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[3]);
        }

        [Fact]
        public void Dll_InNamespace()
        {
            var tree = ParseClean("BEGIN NAMESPACE N\r\n_DLL FUNCTION K() AS INT PASCAL:K.E\r\nFUNCTION F() AS VOID\r\nEND NAMESPACE\r\n");
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "_DLL FUNCTION K(0) AS INT PASCAL:Dll=K Entry=E", "FunctionDeclaration" }, Shapes(ns.Members));
        }

        /// <summary>A _DLL FUNCTION line ends the body of the function in front of it.</summary>
        [Fact]
        public void Dll_EndsFunctionBody()
        {
            var tree = ParseClean("FUNCTION F() AS VOID\r\n    RETURN\r\n_DLL FUNCTION K() AS INT PASCAL:K.E\r\n");
            Assert.Equal(new[] { "FunctionDeclaration", "_DLL FUNCTION K(0) AS INT PASCAL:Dll=K Entry=E" }, Shapes(tree.Root.Members));
            Assert.Single(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]).Body.Statements);
        }

        /// <summary>A VO class without END CLASS ends before _DLL FUNCTION.</summary>
        [Fact]
        public void VoClass_EndsAtDll()
        {
            var tree = Parse("CLASS C\r\nEXPORT x AS INT\r\n_DLL FUNCTION K() AS INT PASCAL:K.E\r\nMETHOD M() CLASS C\r\n", TestParser.VO);
            Assert.Equal(new[] { "ClassDeclaration", "_DLL FUNCTION K(0) AS INT PASCAL:Dll=K Entry=E", "MethodDeclaration" }, Shapes(tree.Root.Members));
            Assert.Single(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members);
        }

        /// <summary>
        /// Golden <c>vo_dll_nocolon.prg</c>, Q78: a target without its ':' is parsed when a name follows
        /// the signature (one diagnostic, the missing ':' in front of the target); XsParser consumes any token there, so
        /// <c>IsDllNameAt</c> is stricter: a number or an operator in that place gives no target (and no swallowed token).
        /// </summary>
        [Fact]
        public void Dll_MissingColon_TargetStillParsed()
        {
            var tree = Parse("_DLL FUNCTION NoColon() AS DWORD PASCAL KERNEL32.GetTickCount\r\n_DLL FUNCTION ByOrdinal() AS INT PASCAL USER32.123\r\nFUNCTION Next() AS VOID\r\n", TestParser.VO);
            Assert.Equal(new[]
            {
                "_DLL FUNCTION NoColon(0) AS DWORD PASCAL?Dll=KERNEL32 Entry=GetTickCount",
                "_DLL FUNCTION ByOrdinal(0) AS INT PASCAL?Dll=USER32 Ordinal=.123",
                "FunctionDeclaration",
            }, Shapes(tree.Root.Members));
            var first = Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[0]);
            Assert.True(first.ColonToken.IsMissing);
            Assert.Equal(2, tree.GetParseDiagnostics().Length);
            Assert.All(tree.GetParseDiagnostics(), d => Assert.Contains("COLON", d.GetMessage()));

            // not a name behind the signature: no target, the next line is not swallowed
            tree = Parse("_DLL FUNCTION K() AS INT PASCAL 12\r\nFUNCTION Next() AS VOID\r\n", TestParser.VO);
            Assert.Equal(2, tree.Root.Members.Count);
            Assert.Null(Assert.IsType<DllDeclarationSyntax>(tree.Root.Members[0]).Target);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        // ---- VOSTRUCT and UNION ----

        /// <summary>
        /// Golden <c>vo_structs_nameless.prg</c>: a VOSTRUCT or UNION header without a name is no
        /// struct (the keyword is a skipped entity, as XsParser.IsStartOfEntity wants a name behind it), the MEMBER lines behind it are
        /// no entities of a struct either, and the FUNCTION behind them parses; every skipped line has a diagnostic.
        /// </summary>
        [Fact]
        public void VoStruct_Nameless_IsSkipped()
        {
            var src = "VOSTRUCT\r\nMEMBER x AS INT\r\nMEMBER y AS INT\r\n\r\nUNION\r\nMEMBER n AS INT\r\n\r\nFUNCTION Start() AS VOID\r\n    RETURN\r\n";
            var tree = Parse(src, TestParser.VO);
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.Empty(tree.Root.DescendantNodes().OfType<VoStructDeclarationSyntax>());
            Assert.Equal(XsSyntaxKind.FunctionDeclaration, tree.Root.Members.Last().Kind());
            Assert.All(tree.Root.Members.Take(tree.Root.Members.Count - 1), m => Assert.Equal(XsSyntaxKind.SkippedEntity, m.Kind()));
            Assert.NotEmpty(tree.GetParseDiagnostics());
        }

        /// <summary>XSharp.g4 vostruct / vostructmember: the member lines after the header; no END line.</summary>
        [Fact]
        public void VoStruct_Members()
        {
            var tree = ParseClean("VOSTRUCT Point\r\nMEMBER x AS INT\r\nMEMBER y AS INT\r\n");
            var s = Assert.IsType<VoStructDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.VoStructDeclaration, s.Kind());
            Assert.Equal("VOSTRUCT Point [MEMBER x AS INT; MEMBER y AS INT]", TreeDump.Shape(s));
            Assert.Empty(s.Modifiers);
            Assert.Equal(XsSyntaxKind.VOSTRUCT, s.Keyword.Kind());
            Assert.Null(s.NamespacePrefix);
            Assert.Equal(XsSyntaxKind.None, s.NamespaceDot.Kind());
            Assert.Equal("Point", s.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, s.AlignKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, s.Alignment.Kind());
            Assert.Equal(XsSyntaxKind.EOS, s.Eos.Kind());
            Assert.Null(s.End);
            var x = s.Members[0];
            Assert.Equal(XsSyntaxKind.VoStructMemberDeclaration, x.Kind());
            Assert.Equal(XsSyntaxKind.MEMBER, x.MemberKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, x.DimKeyword.Kind());
            Assert.Equal("x", x.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, x.OpenBracketToken.Kind());
            Assert.Empty(x.Dimensions);
            Assert.Equal(XsSyntaxKind.AS, x.AsKeyword.Kind());
            Assert.Equal("INT", TreeDump.Shape(x.Type));
            Assert.Equal(XsSyntaxKind.EOS, x.Eos.Kind());
        }

        /// <summary>Modifiers, ALIGN, DIM members with constant and expression dimensions (x,y form), IS and END VOSTRUCT.</summary>
        [Fact]
        public void VoStruct_AlignDimEnd()
        {
            var tree = ParseClean(
                "INTERNAL VOSTRUCT _winX ALIGN 1\r\n" +
                "MEMBER DIM a[10] AS DWORD\r\n" +
                "MEMBER DIM b[ MAXLEN + 1 ] AS BYTE\r\n" +
                "MEMBER DIM m[11, 2] AS DWORD\r\n" +
                "MEMBER p IS _winPOINT\r\n" +
                "END VOSTRUCT\r\n");
            var s = Assert.IsType<VoStructDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal("INTERNAL VOSTRUCT _winX ALIGN 1 [MEMBER DIM a[1] AS DWORD; MEMBER DIM b[1] AS BYTE; MEMBER DIM m[2] AS DWORD; MEMBER p IS Id(_winPOINT)] END",
                TreeDump.Shape(s));
            Assert.Equal(XsSyntaxKind.ALIGN, s.AlignKeyword.Kind());
            Assert.Equal(XsSyntaxKind.INT_CONST, s.Alignment.Kind());
            var b = s.Members[1];
            Assert.Equal(XsSyntaxKind.DIM, b.DimKeyword.Kind());
            Assert.Equal(XsSyntaxKind.LBRKT, b.OpenBracketToken.Kind());
            Assert.Equal(XsSyntaxKind.RBRKT, b.CloseBracketToken.Kind());
            Assert.Equal("Binary(+)[Name, Literal]", TreeDump.Shape(b.Dimensions.Single().Expression));
            Assert.Equal(XsSyntaxKind.COMMA, s.Members[2].Dimensions.GetSeparator(0).Kind());
            Assert.Equal(XsSyntaxKind.IS, s.Members[3].AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.END, s.End!.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.VOSTRUCT, s.End.TrailingToken.Kind());
            Assert.Equal(XsSyntaxKind.EOS, s.End.Eos.Kind());
        }

        [Fact]
        public void Union_Members()
        {
            var tree = ParseClean("UNION U\r\nMEMBER n AS DWORD\r\nMEMBER DIM s[8] AS BYTE\r\nEND UNION\r\n");
            var u = Assert.IsType<VoStructDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.VoUnionDeclaration, u.Kind());
            Assert.Equal("UNION U [MEMBER n AS DWORD; MEMBER DIM s[1] AS BYTE] END", TreeDump.Shape(u));
            Assert.Equal(XsSyntaxKind.UNION, u.End!.TrailingToken.Kind());
        }

        /// <summary>XSharp.g4 vounion has no ALIGN clause: it is a skipped token on the header line (one diagnostic), the members parse.</summary>
        [Fact]
        public void Union_Align_IsSkipped()
        {
            var tree = Parse("UNION U ALIGN 4\r\nMEMBER n AS DWORD\r\n", TestParser.VO);
            Assert.Equal("UNION U [MEMBER n AS DWORD]", TreeDump.Shape(tree.Root.Members.Single()));
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>XSharp.g4 nameDot in vostruct / vounion, modifiers, attribute lists in front (skipped, as for namespaces) and a namespace around them.</summary>
        [Fact]
        public void VoStruct_NamePrefixModifiersNamespace()
        {
            var tree = ParseClean("BEGIN NAMESPACE N\r\nSTATIC VOSTRUCT Ns.Sub.S\r\nMEMBER x AS INT\r\nPUBLIC UNION Ns.U\r\nMEMBER y AS INT\r\nEND NAMESPACE\r\n");
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "STATIC VOSTRUCT Ns.Sub.S [MEMBER x AS INT]", "PUBLIC UNION Ns.U [MEMBER y AS INT]" }, Shapes(ns.Members));
            var s = Assert.IsType<VoStructDeclarationSyntax>(ns.Members[0]);
            Assert.Equal(XsSyntaxKind.DOT, s.NamespaceDot.Kind());
            Assert.NotNull(ns.End);

            tree = Parse("[Obsolete] VOSTRUCT S\r\nMEMBER x AS INT\r\n", TestParser.VO);
            Assert.Equal("VOSTRUCT S [MEMBER x AS INT]", TreeDump.Shape(tree.Root.Members.Single()));
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// A VOSTRUCT without END VOSTRUCT ends at the first line that is no MEMBER line (a FUNCTION, another
        /// VOSTRUCT, the end of the file without a final line break); nothing is swallowed and the round trip holds. A #define
        /// line is preprocessor trivia (as for ANTLR and XsParser): it does not end the member list.
        /// </summary>
        [Fact]
        public void VoStruct_EndsWithoutEnd()
        {
            var tree = ParseClean("VOSTRUCT S\r\nMEMBER x AS INT\r\nFUNCTION F() AS VOID\r\n    RETURN\r\n");
            Assert.Equal(new[] { "VOSTRUCT S [MEMBER x AS INT]", "FunctionDeclaration" }, Shapes(tree.Root.Members));

            tree = ParseClean("VOSTRUCT S\r\nMEMBER x AS INT\r\n\r\nVOSTRUCT T\r\nMEMBER y AS INT\r\nUNION U\r\nMEMBER z AS INT\r\n");
            Assert.Equal(new[] { "VOSTRUCT S [MEMBER x AS INT]", "VOSTRUCT T [MEMBER y AS INT]", "UNION U [MEMBER z AS INT]" }, Shapes(tree.Root.Members));

            tree = ParseClean("VOSTRUCT S\r\nMEMBER x AS INT\r\n#define X 1\r\nFUNCTION F() AS VOID\r\n");
            Assert.Equal(new[] { "VOSTRUCT S [MEMBER x AS INT]", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            Assert.Contains("#define", tree.Root.Members[1].GetLeadingTrivia().ToFullString());

            tree = ParseClean("VOSTRUCT S\r\nMEMBER x AS INT\r\n#define X 1\r\nMEMBER y AS INT\r\n");
            Assert.Equal("VOSTRUCT S [MEMBER x AS INT; MEMBER y AS INT]", TreeDump.Shape(tree.Root.Members.Single()));

            tree = ParseClean("VOSTRUCT S\r\nMEMBER x AS INT");
            var s = Assert.IsType<VoStructDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal("VOSTRUCT S [MEMBER x AS INT]", TreeDump.Shape(s));
            Assert.Equal(0, s.Members.Single().Eos.Span.Length);     // no line break behind the last member
        }

        /// <summary>
        /// A line between the members that is no MEMBER line (a statement) ends the struct; it becomes a
        /// skipped entity of its own that takes the MEMBER lines behind it up to the next entity (one diagnostic), no throw.
        /// </summary>
        [Fact]
        public void VoStruct_StrayLine()
        {
            var src = "VOSTRUCT S\r\nMEMBER x AS INT\r\nx := 1\r\nMEMBER y AS INT\r\nMEMBER z AS INT\r\nFUNCTION F() AS VOID\r\n";
            var tree = Parse(src, TestParser.VO);
            Assert.Equal(new[] { "VOSTRUCT S [MEMBER x AS INT]", "SkippedEntity", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            Assert.Equal("x := 1\r\nMEMBER y AS INT\r\nMEMBER z AS INT\r\n", tree.Root.Members[1].ToFullString());
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>A header without members: the grammar wants at least one member, one diagnostic; both entities parse.</summary>
        [Fact]
        public void VoStruct_NoMembers()
        {
            var tree = Parse("VOSTRUCT E\r\nFUNCTION F()\r\n", TestParser.VO);
            Assert.Equal(new[] { "VOSTRUCT E [?]", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            var placeholder = Assert.IsType<VoStructDeclarationSyntax>(tree.Root.Members[0]).Members.Single();
            Assert.True(placeholder.MemberKeyword.IsMissing);
            Assert.Equal(XsSyntaxKind.None, placeholder.Identifier.Kind());
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// The bracket forms of XSharp.g4 vostructmember: DIM without brackets has a missing '[' (one diagnostic); brackets
        /// without DIM are no part of the member (skipped tokens, one diagnostic); a wrong END line is a skipped entity.
        /// </summary>
        [Fact]
        public void VoStruct_MemberBracketFormsAndWrongEnd()
        {
            var tree = Parse("VOSTRUCT S\r\nMEMBER DIM a AS INT\r\n", TestParser.VO);
            Assert.Equal("VOSTRUCT S [MEMBER DIM a[?] AS INT]", TreeDump.Shape(tree.Root.Members.Single()));
            Assert.Single(tree.GetParseDiagnostics());

            tree = Parse("VOSTRUCT S\r\nMEMBER a[2] AS INT\r\n", TestParser.VO);
            Assert.Equal("VOSTRUCT S [MEMBER a]", TreeDump.Shape(tree.Root.Members.Single()));
            Assert.Single(tree.GetParseDiagnostics());

            tree = Parse("VOSTRUCT S\r\nMEMBER a AS INT\r\nEND UNION\r\nFUNCTION F() AS VOID\r\n", TestParser.VO);
            Assert.Equal(new[] { "VOSTRUCT S [MEMBER a AS INT]", "SkippedEntity", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// A VOSTRUCT without a name (also behind an attribute list): VOSTRUCT is an entity keyword only in front of a name
        /// (IsEntityKeywordAt, as for every entity), so the header, the MEMBER lines and the END VOSTRUCT are skipped entities
        /// with diagnostics on those lines only; no VoStructDeclaration appears, nothing is lost, and the next entity parses.
        /// </summary>
        [Fact]
        public void VoStruct_Nameless_IsSkippedEntities()
        {
            foreach (var header in new[] { "VOSTRUCT", "[A] VOSTRUCT" })
            {
                var src = header + "\r\nMEMBER x AS INT\r\nEND VOSTRUCT\r\nFUNCTION F() AS VOID\r\n";
                var tree = Parse(src, TestParser.VO);
                Assert.Equal(src, tree.Root.ToFullString());
                Assert.Empty(tree.Root.DescendantNodes().OfType<VoStructDeclarationSyntax>());
                Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Last());
                Assert.All(tree.Root.Members.Take(tree.Root.Members.Count - 1), m => Assert.IsType<SkippedEntitySyntax>(m));
                Assert.NotEmpty(tree.GetParseDiagnostics());
                Assert.All(tree.GetParseDiagnostics(), d => Assert.True(d.Location.GetLineSpan().StartLinePosition.Line < 3));
            }
        }

        /// <summary>A VO class without END CLASS ends before VOSTRUCT and UNION (top-level-only entities).</summary>
        [Fact]
        public void VoClass_EndsAtVoStruct()
        {
            var tree = Parse("CLASS C\r\nEXPORT x AS INT\r\nVOSTRUCT S\r\nMEMBER m AS INT\r\nUNION U\r\nMEMBER n AS INT\r\nMETHOD M() CLASS C\r\n", TestParser.VO);
            Assert.Equal(new[] { "ClassDeclaration", "VOSTRUCT S [MEMBER m AS INT]", "UNION U [MEMBER n AS INT]", "MethodDeclaration" }, Shapes(tree.Root.Members));
            Assert.Single(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members);
            Assert.Single(tree.GetParseDiagnostics());      // the missing END CLASS of the VO class only
        }

        // ---- INIT / EXIT procedures ----

        private static FunctionDeclarationSyntax Function(MemberDeclarationSyntax member) => Assert.IsType<FunctionDeclarationSyntax>(member);

        /// <summary>XSharp.g4 funcproc, VO style InitExit=(INIT1|INIT2|INIT3|EXIT): _INIT1 and INIT1 alike (the lexer makes both INIT1).</summary>
        [Fact]
        public void InitClauses()
        {
            var tree = ParseClean(
                "PROCEDURE A() _INIT1\r\n" +
                "PROC B _INIT3\r\n" +
                "STATIC PROCEDURE C() _INIT3\r\n" +
                "INTERNAL PROCEDURE D() AS VOID _INIT3\r\n" +
                "PROCEDURE E AS VOID INIT3\r\n" +
                "procedure f init2\r\n" +
                "PROCEDURE G() EXIT\r\n" +
                "FUNCTION H() AS INT INIT1\r\n" +
                "PROCEDURE I() CLIPPER _INIT2\r\n");
            Assert.All(tree.Root.Members, m => Assert.Equal(XsSyntaxKind.None, Function(m).InitExitPrefix.Kind()));     // none of them has a prefix
            Assert.Equal(new[]
            {
                XsSyntaxKind.INIT1, XsSyntaxKind.INIT3, XsSyntaxKind.INIT3, XsSyntaxKind.INIT3, XsSyntaxKind.INIT3, XsSyntaxKind.INIT2, XsSyntaxKind.EXIT,
                XsSyntaxKind.INIT1, XsSyntaxKind.INIT2,
            }, tree.Root.Members.Select(m => Function(m).InitExitClause.Kind()));
            Assert.Equal(new[] { "_INIT1", "_INIT3", "_INIT3", "_INIT3", "INIT3", "init2", "EXIT", "INIT1", "_INIT2" }, tree.Root.Members.Select(m => Function(m).InitExitClause.Text));
            Assert.Equal(new[] { "A", "B", "C", "D", "E", "f", "G", "H", "I" }, tree.Root.Members.Select(m => Function(m).Identifier.Text));
            Assert.Equal(XsSyntaxKind.FunctionDeclaration, tree.Root.Members[7].Kind());
            Assert.All(tree.Root.Members, m => Assert.Equal(XsSyntaxKind.EOS, Function(m).Eos.Kind()));
            Assert.Equal(XsSyntaxKind.CLIPPER, Function(tree.Root.Members[8]).CallingConvention.Kind());
            Assert.Equal("ProcedureDeclaration[clause=INIT1]", TreeDump.Shape(tree.Root.Members[0]));
        }

        /// <summary>The clause comes behind the expression body, and a body follows as usual (the clause is part of the header line).</summary>
        [Fact]
        public void InitClause_WithBody()
        {
            var tree = ParseClean("PROCEDURE A() _INIT3\r\n? 1\r\nRETURN\r\nPROCEDURE B() => Foo() EXIT\r\n");
            var a = Function(tree.Root.Members[0]);
            Assert.Equal(XsSyntaxKind.INIT3, a.InitExitClause.Kind());
            Assert.Equal(2, a.Body.Statements.Count);
            var b = Function(tree.Root.Members[1]);
            Assert.NotNull(b.ExpressionBody);
            Assert.Equal(XsSyntaxKind.EXIT, b.InitExitClause.Kind());
        }

        /// <summary>
        /// INIT and EXIT are ordinary words elsewhere: a lone EXIT line in a body is the EXIT statement, _INIT is an identifier,
        /// and a line that starts with INIT is no entity (a skipped entity at file level).
        /// </summary>
        [Fact]
        public void InitExit_OrdinaryWords()
        {
            var tree = ParseClean("FUNCTION F() AS INT\r\nDO WHILE TRUE\r\nEXIT\r\nENDDO\r\nRETURN 1\r\n");
            var f = Function(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.None, f.InitExitClause.Kind());
            Assert.Equal(2, f.Body.Statements.Count);

            tree = Parse("PROCEDURE P _INIT\r\nPROCEDURE Q\r\n", TestParser.VO);       // _INIT is an ID: skipped tokens on the Eos
            Assert.Equal(XsSyntaxKind.None, Function(tree.Root.Members[0]).InitExitClause.Kind());
            Assert.Equal(2, tree.Root.Members.Count);
            Assert.Single(tree.GetParseDiagnostics());

            tree = Parse("init := 1\r\nFUNCTION F()\r\n", TestParser.VO);
            Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[0]);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        /// <summary>XSharp.g4 funcproc, XPP style InitExit=(INIT|EXIT) in front of the keyword (R897: init procedure Input / exit procedure Output).</summary>
        [Fact]
        public void InitExitPrefix()
        {
            var tree = ParseClean("init procedure Input()\r\n? 1\r\nreturn\r\nexit procedure Output()\r\n? 2\r\nreturn\r\n");
            Assert.Equal(new[] { "ProcedureDeclaration[prefix=INIT]", "ProcedureDeclaration[prefix=EXIT]" }, Shapes(tree.Root.Members));
            var input = Function(tree.Root.Members[0]);
            var output = Function(tree.Root.Members[1]);
            Assert.Equal("init", input.InitExitPrefix.Text);
            Assert.Equal(XsSyntaxKind.PROCEDURE, input.Keyword.Kind());
            Assert.Equal("Input", input.Identifier.Text);
            Assert.Equal(2, input.Body.Statements.Count);        // the exit procedure line ends the body
            Assert.Equal(XsSyntaxKind.EXIT, output.InitExitPrefix.Kind());
            Assert.Equal("Output", output.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, output.InitExitClause.Kind());

            tree = ParseClean("STATIC init procedure p()\r\nINIT PROCEDURE init\r\ninit function f() AS INT _INIT2\r\n");
            Assert.Equal(new[] { "ProcedureDeclaration[prefix=INIT]", "ProcedureDeclaration[prefix=INIT]", "FunctionDeclaration[prefix=INIT clause=INIT2]" }, Shapes(tree.Root.Members));
            Assert.Equal(new[] { "STATIC" }, Function(tree.Root.Members[0]).Modifiers.Select(t => t.Text));
            Assert.Equal("init", Function(tree.Root.Members[1]).Identifier.Text);          // the name may be a keyword
        }

        /// <summary>An INIT or EXIT PROCEDURE ends a VO class without END CLASS (a top-level-only entity, as PROCEDURE).</summary>
        [Fact]
        public void VoClass_EndsAtInitProcedure()
        {
            var tree = Parse("CLASS C\r\nEXPORT x AS INT\r\ninit procedure P()\r\nMETHOD M() CLASS C\r\n", TestParser.VO);
            Assert.Equal(new[] { "ClassDeclaration", "ProcedureDeclaration[prefix=INIT]", "MethodDeclaration" }, Shapes(tree.Root.Members));
            Assert.Single(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members);
            Assert.Single(tree.GetParseDiagnostics());      // the missing END CLASS of the VO class only
        }

        // ---- file-wide MEMVAR, FIELD and PUBLIC ----

        /// <summary>XSharp.g4 filewidevar: MEMVAR and FIELD take names, PUBLIC (not FoxPro) the memvar form with dimensions and a value.</summary>
        [Fact]
        public void FileWide_MemvarFieldPublic()
        {
            var tree = ParseClean(
                "MEMVAR myArg\r\n" +
                "MEMVAR a, b\r\n" +
                "FIELD f1, f2 IN Customer\r\n" +
                "FIELD f3\r\n" +
                "PUBLIC gnew1\r\n" +
                "PUBLIC a[3], b := 1\r\n" +
                "PUBLIC m[2,3], &n\r\n" +
                "FUNCTION F()\r\n");
            Assert.Equal(new[]
            {
                "MEMVAR myArg", "MEMVAR a, b", "FIELD f1, f2 IN Customer", "FIELD f3", "PUBLIC gnew1", "PUBLIC a[1], b := Literal", "PUBLIC m[2], &n",
                "FunctionDeclaration",
            }, Shapes(tree.Root.Members));
            Assert.All(tree.Root.Members.Take(7), m => Assert.Equal(XsSyntaxKind.FileWideVariableDeclaration, m.Kind()));
            var field = Assert.IsType<FileWideVariableDeclarationSyntax>(tree.Root.Members[2]);
            Assert.Equal(XsSyntaxKind.FIELD, field.Keyword.Kind());
            Assert.Equal(XsSyntaxKind.IN, field.InKeyword.Kind());
            Assert.Equal("Customer", field.Alias.Text);
            Assert.Equal(XsSyntaxKind.COMMA, field.Variables.GetSeparator(0).Kind());
            Assert.Equal(XsSyntaxKind.EOS, field.Eos.Kind());
            var pub = Assert.IsType<FileWideVariableDeclarationSyntax>(tree.Root.Members[5]);
            var b = pub.Variables[1];
            Assert.Equal(XsSyntaxKind.MemvarDeclarator, b.Kind());
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, b.AssignToken.Kind());
            Assert.Equal(XsSyntaxKind.None, b.OpenBracketToken.Kind());
            var a = pub.Variables[0];
            Assert.Equal(XsSyntaxKind.LBRKT, a.OpenBracketToken.Kind());
            Assert.Equal(XsSyntaxKind.RBRKT, a.CloseBracketToken.Kind());
            Assert.Equal(XsSyntaxKind.None, a.AmpToken.Kind());
            var macro = Assert.IsType<FileWideVariableDeclarationSyntax>(tree.Root.Members[6]).Variables[1];
            Assert.Equal(XsSyntaxKind.AMP, macro.AmpToken.Kind());
            Assert.Equal("n", macro.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, Assert.IsType<FileWideVariableDeclarationSyntax>(tree.Root.Members[0]).InKeyword.Kind());
        }

        /// <summary>The Core dialect parses the same lines.</summary>
        [Fact]
        public void FileWide_Core()
        {
            var tree = ParseClean("MEMVAR a\r\nPUBLIC b := 1\r\n", XSharpParseOptions.Default);
            Assert.Equal(new[] { "MEMVAR a", "PUBLIC b := Literal" }, Shapes(tree.Root.Members));
        }

        /// <summary>
        /// PUBLIC name behind a VO class without END CLASS is a field of that class (XsParser's parent rule), as before;
        /// the class keeps it and no FileWideVariableDeclaration appears.
        /// </summary>
        [Fact]
        public void FileWide_PublicBehindVoClassIsField()
        {
            var tree = Parse("CLASS C\r\nEXPORT x AS INT\r\nPUBLIC y\r\nFUNCTION F()\r\n", TestParser.VO);
            Assert.Equal(new[] { "ClassDeclaration", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            var c = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(new[] { "x", "y" }, c.Members.Select(m => Assert.IsType<FieldDeclarationSyntax>(m).Declarators.Single().Identifier.Text));
            Assert.Empty(tree.Root.DescendantNodes().OfType<FileWideVariableDeclarationSyntax>());
            Assert.Single(tree.GetParseDiagnostics());      // the missing END CLASS of the VO class only
        }

        /// <summary>After a class with its END CLASS (and after DEFINE or GLOBAL) the lines are file-wide declarations.</summary>
        [Fact]
        public void FileWide_AfterEndClassAndDefine()
        {
            var tree = ParseClean("CLASS C\r\nEXPORT x AS INT\r\nEND CLASS\r\nPUBLIC y\r\nMEMVAR m\r\nDEFINE D := 1\r\nFIELD f\r\nGLOBAL g AS INT\r\nPUBLIC z\r\n");
            Assert.Equal(new[] { "ClassDeclaration", "PUBLIC y", "MEMVAR m", "DEFINE D := Literal", "FIELD f", "GLOBAL g AS INT", "PUBLIC z" }, Shapes(tree.Root.Members));
        }

        /// <summary>
        /// MEMVAR and FIELD behind a VO class: neither ends the class (XsParser: no entity, the class range goes on);
        /// they are file-wide declarations among the class members, no skipped member.
        /// </summary>
        [Fact]
        public void FileWide_MemvarFieldBehindVoClassDoNotEndIt()
        {
            var tree = Parse("CLASS C\r\nEXPORT x AS INT\r\nMEMVAR m\r\nFIELD f\r\nFUNCTION F()\r\n", TestParser.VO);
            Assert.Equal(new[] { "ClassDeclaration", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            var members = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members;
            Assert.Equal(new[] { XsSyntaxKind.FieldDeclaration, XsSyntaxKind.FileWideVariableDeclaration, XsSyntaxKind.FileWideVariableDeclaration },
                members.Select(m => m.Kind()));
            Assert.Equal(new[] { "MEMVAR m", "FIELD f" }, members.Skip(1).Select(m => TreeDump.Shape(m)));
            Assert.Empty(tree.Root.DescendantNodes().OfType<SkippedEntitySyntax>());
            Assert.Single(tree.GetParseDiagnostics());      // the missing END CLASS of the VO class only
        }

        /// <summary>Inside a function body MEMVAR, FIELD and PUBLIC are statements: the body takes them, no file-wide declaration.</summary>
        [Fact]
        public void FileWide_InFunctionBodyAreStatements()
        {
            var tree = Parse("FUNCTION F() AS VOID\r\nMEMVAR a\r\nPUBLIC b\r\nFIELD c\r\nRETURN\r\n", TestParser.VO);
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.FieldStatement, XsSyntaxKind.ReturnStatement },
                function.Body.Statements.Select(s => s.Kind()));
            Assert.Empty(tree.Root.DescendantNodes().OfType<FileWideVariableDeclarationSyntax>());
        }

        /// <summary>XSharp.g4 filewidevar has no attributes: a list in front of PUBLIC is skipped tokens (one diagnostic), as for DEFINE.</summary>
        [Fact]
        public void FileWide_AttributesAreSkipped()
        {
            var tree = Parse("[Obsolete] PUBLIC x\r\n", TestParser.VO);
            Assert.Equal("PUBLIC x", TreeDump.Shape(tree.Root.Members.Single()));
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>A missing name or alias is a missing token with one diagnostic; the next line parses.</summary>
        [Fact]
        public void FileWide_MissingPieces()
        {
            var tree = Parse("FIELD a IN\r\nMEMVAR a,\r\nPUBLIC a[\r\nFUNCTION F()\r\n", TestParser.VO);
            Assert.Equal(new[] { "FIELD a IN ?", "MEMVAR a, ?", "PUBLIC a[1]", "FunctionDeclaration" }, Shapes(tree.Root.Members));
            Assert.Equal(3, tree.GetParseDiagnostics().Count());
        }

        /// <summary>
        /// R737: a VO class variable PUBLIC x := 512 IS DWORD is one field in both modes, without a diagnostic. As for
        /// ANTLR (probe r5: Classvar('x' ':=' TypeCheckExpression('512' 'IS' 'DWORD'))) the IS belongs to the initializer, a type
        /// check, and the declarator has no type (XsParser's DWORD is Q50). R737's unsupported rows come from its END CLASS line
        /// (END CLASS followed by a stray '1', which the standard header's #xcommand END CLASS &lt;*any*&gt; removes), not from this line.
        /// </summary>
        [Fact]
        public void ClassVariable_IsClause()
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse("CLASS Foo\r\n\tPUBLIC x := 512 IS DWORD\r\nEND CLASS\r\n", TestParser.VO, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                var field = Assert.IsType<FieldDeclarationSyntax>(type.Members.Single());
                var declarator = field.Declarators.Single();
                Assert.Equal("x", declarator.Identifier.Text);
                Assert.Null(declarator.Type);
                Assert.Contains(declarator.Initializer!.DescendantTokens(), t => t.Kind() == XsSyntaxKind.IS);
                var named = Parse("CLASS Foo\r\n\tEXPORT y IS DWORD\r\nEND CLASS\r\n", TestParser.VO, mode);
                Assert.Empty(named.GetParseDiagnostics());
                var y = Assert.IsType<FieldDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(named.Root.Members.Single()).Members.Single()).Declarators.Single();
                Assert.Equal(XsSyntaxKind.IS, y.AsKeyword.Kind());
                Assert.Equal("DWORD", TreeDump.Shape(y.Type));
            }
        }

        /// <summary>No name behind the keyword: not a declaration (a skipped entity), and the next line parses.</summary>
        [Fact]
        public void FileWide_NoName_StaysSkipped()
        {
            var tree = Parse("MEMVAR\r\nFIELD\r\nPUBLIC\r\nFUNCTION F()\r\n", TestParser.VO);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Last());
            Assert.Empty(tree.Root.DescendantNodes().OfType<FileWideVariableDeclarationSyntax>());
        }
    }
}
