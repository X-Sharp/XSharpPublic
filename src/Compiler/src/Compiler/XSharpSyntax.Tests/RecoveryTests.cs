//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>Error recovery (XsLanguageParser.Recovery.cs) and parse diagnostics.</summary>
    public class RecoveryTests
    {
        [Fact]
        public void Recovery_ClassWithoutEndClass_TreeHasClassAndDiagnostic()
        {
            var src = "CLASS Foo\r\nMETHOD M() AS VOID\r\nRETURN\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n";
            var tree = Parse(src);
            Assert.Equal(2, tree.Root.Members.Count);
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.IsType<MethodDeclarationSyntax>(cls.Members.Single());
            Assert.True(cls.End!.EndKeyword.IsMissing);
            var f = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal("F", f.Identifier.Text);
            var diagnostic = tree.GetParseDiagnostics().Single();
            Assert.Equal(1003, diagnostic.Code);
            Assert.Equal(DiagnosticSeverity.Error, diagnostic.Severity);
            Assert.Equal(src.IndexOf("FUNCTION", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
            Assert.Equal(0, diagnostic.Location.SourceSpan.Length);
            Assert.Contains("END CLASS", diagnostic.GetMessage());
        }

        /// <summary>
        /// STRUCTURE and INTERFACE are parsed types, no unparsed block entities. The line "[B] STRUCTURE
        /// S" behind an attribute line (the one way a skipped run started at such a line) is parsed as a CLASS line is. The
        /// group on the entity line is the type's attribute list (the attribute line above it stays skipped tokens):
        /// the structure and the interface parse as the class does, with their END line.
        /// </summary>
        [Theory]
        [InlineData("STRUCTURE", "StructureDeclaration")]
        [InlineData("INTERFACE", "InterfaceDeclaration")]
        public void Recovery_AttributedStructureOrInterfaceLine_ParsesLikeClassLine(string keyword, string kind)
        {
            static string Shape(string src) => string.Join(" | ", Parse(src).Root.Members.Select(m => m.Kind() + ":" + m.ToFullString()));
            const string template = "[A]\r\n[B] {0} S\r\nx := 1\r\nEND {0}\r\nFUNCTION F() AS VOID\r\n";
            var expected = Shape(string.Format(template, "CLASS")).Replace("CLASS", keyword).Replace("ClassDeclaration", kind);
            Assert.Equal(expected, Shape(string.Format(template, keyword)));
            var type = Assert.IsType<TypeDeclarationSyntax>(Parse(string.Format(template, keyword)).Root.Members[0]);
            Assert.Equal("[B]", TreeDump.Shape(type.AttributeLists.Single()));
            Assert.False(type.End!.EndKeyword.IsMissing);
        }

        /// <summary>
        /// A missing token is named by its symbol ('&gt;', not 'GT'), and the missing END line of a structure or
        /// interface by the whole line, as the END CLASS of a class.
        /// </summary>
        [Theory]
        [InlineData("CLASS Foo<\r\nEND CLASS\r\n", "'>'")]
        [InlineData("FUNCTION F(a AS List<List<INT>) AS VOID\r\nRETURN\r\n", "'>'")]
        [InlineData("STRUCTURE S\r\nEXPORT x AS INT\r\nFUNCTION F() AS VOID\r\nRETURN\r\n", "'END STRUCTURE'")]
        [InlineData("INTERFACE I\r\nMETHOD M() AS VOID\r\nFUNCTION F() AS VOID\r\nRETURN\r\n", "'END INTERFACE'")]
        public void Recovery_MissingToken_MessageNamesSymbolOrEndLine(string src, string expected)
        {
            var diagnostic = Parse(src).GetParseDiagnostics().Single(d => d.Code == 1003);
            Assert.Contains(expected + " expected", diagnostic.GetMessage());
        }

        [Fact]
        public void Recovery_GarbageBetweenFunctions_SkippedEntity_FollowingFunctionIntact()
        {
            var garbage = ") ) garbage +\r\n:= more garbage\r\n";
            var src = "FUNCTION A() AS INT\r\nRETURN 1\r\nEND FUNCTION\r\n" + garbage + "FUNCTION B() AS INT\r\nRETURN 2\r\n";
            var tree = Parse(src);
            Assert.Equal(3, tree.Root.Members.Count);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            var skipped = Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[1]);
            Assert.Equal(garbage, skipped.ToFullString());
            var b = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[2]);
            Assert.Equal("B", b.Identifier.Text);
            Assert.Equal("Literal", TreeDump.Shape(Assert.IsType<ReturnStatementSyntax>(b.Body.Statements.Single()).Expression));
            Assert.DoesNotContain(b.DescendantTokens(), t => t.IsMissing);
            var diagnostic = tree.GetParseDiagnostics().Single();
            Assert.Equal(src.IndexOf(garbage, StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
            Assert.Equal(garbage.TrimEnd().Length, diagnostic.Location.SourceSpan.Length);
        }

        [Fact]
        public void Recovery_GarbageAtFileStart_IsSkippedEntity()
        {
            var src = "+ 1 2\r\nFUNCTION B()\r\n";
            var tree = Parse(src);
            Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[0]);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        [Fact]
        public void Recovery_MissingCloseParen_DiagnosticAtEndOfParameters()
        {
            var src = "FUNCTION A(x AS INT\r\nRETURN x\r\n";
            var tree = Parse(src);
            var a = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.True(a.ParameterList!.CloseParenToken.IsMissing);
            Assert.Single(a.Body.Statements);
            var diagnostic = tree.GetParseDiagnostics().Single();
            Assert.Equal(1003, diagnostic.Code);
            Assert.Equal(src.IndexOf("\r\n", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        }

        [Fact]
        public void Recovery_SkippedTokensAfterStatement_DiagnosticSpansTheTokens()
        {
            var src = "FUNCTION A()\r\nx := 1 2 3\r\n";
            var tree = Parse(src);
            var diagnostic = tree.GetParseDiagnostics().Single();
            Assert.Equal(1073, diagnostic.Code);
            Assert.Equal(src.IndexOf("2 3", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
            Assert.Equal(3, diagnostic.Location.SourceSpan.Length);
            Assert.Equal(1, diagnostic.Location.GetLineSpan().StartLinePosition.Line);
        }

        [Fact]
        public void Recovery_MissingEndif_ClosedByNextEntity()
        {
            var src = "CLASS C\r\nMETHOD M() AS VOID\r\nIF a\r\nx()\r\nMETHOD N() AS VOID\r\nRETURN\r\nEND CLASS\r\n";
            var tree = Parse(src);
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(2, cls.Members.Count);
            Assert.False(cls.End!.EndKeyword.IsMissing);
            var diagnostic = tree.GetParseDiagnostics().Single();
            Assert.Contains("ENDIF", diagnostic.GetMessage());
            Assert.Equal(src.IndexOf("METHOD N", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        }

        [Fact]
        public void Recovery_UnsupportedBlockClosedByBareEnd_DoesNotLoseEntities()
        {
            // the bare END closes the innermost block, the BEGIN SEQUENCE (before, the opaque statement left it to the
            // IF and the ENDIF was left over); the ENDIF closes the IF
            var src = "CLASS C\r\nMETHOD M() AS VOID\r\nIF a\r\nBEGIN SEQUENCE\r\nx()\r\nEND\r\nENDIF\r\nMETHOD N() AS VOID\r\nEND CLASS\r\nFUNCTION F()\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, mode: mode);
                Assert.Empty(tree.GetParseDiagnostics());
                Assert.Equal(2, tree.Root.Members.Count);
                var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
                Assert.Equal(2, cls.Members.Count);
                Assert.False(cls.End!.EndKeyword.IsMissing);
                Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            }
        }

        /// <summary>
        /// A codeblock head without its closing pipe ('{|a' or '{|' at the end of the line) is
        /// no multi-line codeblock: it ends at the EOS with a missing '|' and '}', the next lines are statements of the body, and a
        /// following METHOD is a member of the class.
        /// </summary>
        [Theory]
        [InlineData("{|a")]
        [InlineData("{|")]
        [InlineData("{|a, b")]
        public void Recovery_CodeblockWithoutClosingPipe_DoesNotAbsorbLines(string head)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse("FUNCTION F()\nVAR f := " + head + "\nRETURN 1\n", mode: mode);
                var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements;
                Assert.Equal(new[] { XsSyntaxKind.LocalDeclarationStatement, XsSyntaxKind.ReturnStatement }, body.Select(s => s.Kind()));
                var codeblock = body[0].DescendantNodes().OfType<CodeblockExpressionSyntax>().Single();
                Assert.Null(codeblock.Block);
                Assert.True(codeblock.CloseBraceToken.IsMissing);
                Assert.NotEmpty(tree.GetParseDiagnostics());

                tree = Parse("CLASS C\nMETHOD M()\nVAR f := " + head + "\nRETURN 1\nMETHOD N()\nEND CLASS\n", mode: mode);
                var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(new[] { "M", "N" }, type.Members.Cast<MethodDeclarationSyntax>().Select(m => m.Identifier.Text));
                Assert.Equal(2, ((MethodDeclarationSyntax)type.Members[0]).Body!.Statements.Count);
            }
        }

        [Fact]
        public void Recovery_StrayEndClass_IsSkippedEntity()
        {
            var src = "FUNCTION F()\r\nRETURN 1\r\nEND CLASS\r\nFUNCTION G()\r\n";
            var tree = Parse(src);
            Assert.Equal(3, tree.Root.Members.Count);
            Assert.IsType<SkippedEntitySyntax>(tree.Root.Members[1]);
            Assert.Single(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Recovery_TruncatedInputs_Terminate()
        {
            string[] samples =
            {
                "CLASS", "CLASS Foo INHERIT", "METHOD", "METHOD M(", "METHOD M(a AS", "FUNCTION F(a :=", "PROPERTY P AS",
                "PROPERTY P AS INT GET", "CONSTRUCTOR(", "EXPORT", "CLASS Foo\r\nEXPORT", "CLASS Foo\r\nEXPORT a,", "[", "[Foo",
                "ACCESS", "ASSIGN X(", "FUNCTION F()\r\nIF", "FUNCTION F()\r\nDO CASE\r\nCASE", "END", "END CLASS", "STATIC",
                "PUBLIC PROTECTED", "FUNCTION F()\r\n?", "BEGIN NAMESPACE", "PROPERTY P AS INT\r\nGET",
                "LOCAL x AS List<", "LOCAL x AS List<INT", "LOCAL x AS INT[", "LOCAL x AS ARRAY OF",
                "FUNCTION F(a AS Dictionary<STRING,", "LOCAL x AS GLOBAL::",
                "BEGIN NAMESPACE A.B", "NAMESPACE", "USING", "USING x :=", "USING STATIC", "GLOBAL USING",
                "ENUM", "ENUM E AS", "ENUM E\nMEMBER", "ENUM E\nA :=", "DELEGATE", "DELEGATE D(", "DELEGATE D<T",
                "[Foo(", "[Foo(1,", "[assembly:", "[A];", "METHOD M([A]", "CLASS G<[A]",
                "[A] BEGIN NAMESPACE N\r\nEND NAMESPACE\r\n", "[A];\r\nBEGIN NAMESPACE N", "[A] GLOBAL USING System\r\n", "[A] BEGIN NAMESPACE",
                "METHOD M<", "METHOD M<T", "METHOD M<T>() WHERE", "METHOD IFoo.", "METHOD IFoo.Bar(", "METHOD M(SELF", "METHOD M() =>",
                "CONSTRUCTOR() AS", "FUNCTION F(...,",
                "PROPERTY P AS INT\nGET", "PROPERTY SELF[", "PROPERTY P AS INT AUTO :=", "PROPERTY P AS INT GET PRIVATE", "PROPERTY ITest.",
                "PROPERTY P AS INT\nSET =>",
                "EVENT", "EVENT E AS", "EVENT E AS T\nADD", "OPERATOR", "OPERATOR +(", "OPERATOR >", "DESTRUCTOR(", "DESTRUCTOR() =>",
                "VAR f := { x =>", "VAR f := { x AS", "VAR f := {|a| =>", "VAR f := { x => x +", "VAR f := { x => 1",
                "DEFINE", "DEFINE X", "DEFINE X :=", "GLOBAL", "GLOBAL CONST", "STATIC GLOBAL x AS", "GLOBAL DIM a[",
                "STATIC x :=", "STATIC CONST", "STATIC a[", "[A] DEFINE",
                "_DLL", "_DLL FUNCTION", "_DLL FUNCTION F(", "_DLL FUNCTION F() AS INT PASCAL:", "_DLL FUNCTION F() AS INT PASCAL:K.",
                "_DLL FUNCTION F() AS INT PASCAL:K.E#", "_DLL PROCEDURE", "_DLL FUNCTION F() AS", "INTERNAL _DLL", "[A];\n_DLL FUNCTION F() PASCAL:K.123",
                "_DLL FUNCTION F() PASCAL:K.E@", "_DLL METHOD",
                "VOSTRUCT", "VOSTRUCT S ALIGN", "VOSTRUCT S\nMEMBER", "VOSTRUCT S\nMEMBER DIM a[", "UNION U\nMEMBER x AS",
                "VOSTRUCT S\nMEMBER x AS INT\nEND", "VOSTRUCT S\nMEMBER DIM", "VOSTRUCT S\nMEMBER DIM a[1,", "VOSTRUCT N.", "[A] VOSTRUCT",
                "UNION U\nMEMBER x AS INT\nEND UNION\nEND", "MEMBER x AS INT",
                "PROCEDURE P _INIT", "init procedure", "MEMVAR", "FIELD a IN", "PUBLIC a[", "init", "exit", "INIT PROCEDURE", "exit procedure P(", "PROCEDURE P() INIT",
                "PROCEDURE P() _INIT1 EXIT", "FUNCTION F() AS INT _INIT3", "init function F() AS", "STATIC init", "FIELD", "FIELD a,", "FIELD a IN b,", "PUBLIC",
                "PUBLIC &", "PUBLIC a :=", "PUBLIC a[1,", "PUBLIC a[1", "MEMVAR a,", "MEMVAR &", "[A] PUBLIC", "[A] PUBLIC x,", "PUBLIC x := ", "CLASS C\nPUBLIC",
                "CLASS C\nMEMVAR a\nPUBLIC",
                "CLASS C\nMETHOD M()\nPRIVATE x := (", "CLASS C\nMETHOD M()\nPRIVATE x := {1, BYTE[]{", "CLASS C\nMETHOD M()\nPRIVATE STATIC",
                "CLASS C\nMETHOD M()\nCONST", "CLASS C\nMETHOD M()\nINTERNAL x :=", "CLASS C\nMETHOD M()\nPRIVATE x := 1 AS",
                "CLASS C\nMETHOD M()\nPRIVATE x ) AS", "FUNCTION F()\nprivate o as",
                "THROW", "BREAK (", "YIELD", "YIELD RETURN (", "NOP(", "? 1,",
                "FUNCTION F()\nTHROW", "FUNCTION F()\nTHROW (", "FUNCTION F()\nBREAK (", "FUNCTION F()\nBREAK x,", "FUNCTION F()\nYIELD",
                "FUNCTION F()\nYIELD RETURN (", "FUNCTION F()\nYIELD RETURN", "FUNCTION F()\nYIELD BREAK", "FUNCTION F()\nYIELD EXIT",
                "FUNCTION F()\nNOP(", "FUNCTION F()\nNOP()", "FUNCTION F()\nNOP(1", "FUNCTION F()\n? 1,", "FUNCTION F()\n?? (", "FUNCTION F()\nEXIT x",
                "FUNCTION F()\nexit :=", "FUNCTION F()\nloop:", "FUNCTION F()\nFOR i := 1 TO 2\nLOOP",
                "SWITCH", "SWITCH n\nCASE", "SWITCH n\nCASE x AS", "BEGIN LOCK", "BEGIN USING VAR f :=", "BEGIN FIXED", "WITH", "WITH o\n:",
                "FUNCTION F()\nSWITCH", "FUNCTION F()\nSWITCH n\nCASE", "FUNCTION F()\nSWITCH n\nCASE x AS", "FUNCTION F()\nBEGIN LOCK",
                "FUNCTION F()\nBEGIN USING VAR f :=", "FUNCTION F()\nBEGIN FIXED", "FUNCTION F()\nWITH", "FUNCTION F()\nWITH o\n:",
                "FUNCTION F()\nSWITCH n\nCASE x AS INT WHEN", "FUNCTION F()\nDO SWITCH", "FUNCTION F()\nBEGIN SWITCH (", "FUNCTION F()\nSWITCH (",
                "FUNCTION F()\nSWITCH (n)\nCASE", "FUNCTION F()\nBEGIN USING", "FUNCTION F()\nBEGIN USING LOCAL", "FUNCTION F()\nBEGIN USING VAR",
                "FUNCTION F()\nBEGIN USING LOCAL f := 1 AS", "FUNCTION F()\nBEGIN USING VAR f := 1,", "FUNCTION F()\nBEGIN USING AWAIT",
                "FUNCTION F()\nBEGIN FIXED LOCAL p", "FUNCTION F()\nBEGIN SCOPE", "FUNCTION F()\nBEGIN UNSAFE\nEND", "FUNCTION F()\nWITH o AS",
                "FUNCTION F()\nWITH o\n.", "FUNCTION F()\nx := :", "FUNCTION F()\nSWITCH n\nOTHERWISE", "CLASS C\nMETHOD M()\nSWITCH n\nCASE 1\nMETHOD N()",
                "FUNCTION F()\nIF a\nBEGIN LOCK o\nENDIF", "FUNCTION F()\nswitch[", "FUNCTION F()\nwith:",
                "TRY", "TRY\nCATCH e AS", "TRY\nCATCH e WHEN", "BEGIN SEQUENCE\nRECOVER USING", "REPEAT\nUNTIL", "TRY\nFINALLY",
                "FUNCTION F()\nTRY", "FUNCTION F()\nTRY\nCATCH e AS", "FUNCTION F()\nTRY\nCATCH e WHEN", "FUNCTION F()\nBEGIN SEQUENCE\nRECOVER USING",
                "FUNCTION F()\nREPEAT\nUNTIL", "FUNCTION F()\nTRY\nFINALLY", "FUNCTION F()\nTRY\nCATCH TO", "FUNCTION F()\nBEGIN SEQUENCE\nRECOVER",
                "FUNCTION F()\nBEGIN", "FUNCTION F()\nREPEAT", "FUNCTION F()\nTRY\nCATCH e AS List<", "FUNCTION F()\nTRY\nEND",
                "CLASS C\nMETHOD M()\nTRY\nCATCH\nMETHOD N()", "FUNCTION F()\nIF a\nTRY\nENDIF", "FUNCTION F()\nREPEAT\nuntil :=",
                "FOR LOCAL i := 1 AS", "FOREACH VAR", "FOR EACH x IN", "USING VAR r :=", "IF o IS Foo VAR", "Foo(OUT VAR", "Foo(OUT n AS",
                "FUNCTION F()\nFOR LOCAL i := 1 AS", "FUNCTION F()\nFOREACH VAR", "FUNCTION F()\nFOR EACH x IN", "FUNCTION F()\nUSING VAR r :=",
                "FUNCTION F()\nIF o IS Foo VAR", "FUNCTION F()\nFoo(OUT VAR", "FUNCTION F()\nFoo(OUT n AS", "FUNCTION F()\nFOREACH AWAIT",
                "FUNCTION F()\nFOREACH AWAIT VAR x IN", "FUNCTION F()\nFOR LOCAL IMPLIED", "FUNCTION F()\nFOR VAR i := 1 TO", "FUNCTION F()\nIF o IS NOT",
                "FUNCTION F()\nIF o IS", "FUNCTION F()\nx := o ASTYPE", "FUNCTION F()\nUSING STATIC", "FUNCTION F()\nUSING LOCAL IMPLIED",
                "FUNCTION F()\nFoo(OUT", "FUNCTION F()\nFoo(OUT NULL", "FUNCTION F()\nFOR LOCAL i := 1 AS INT TO 3\nMETHOD M()",
                "LOCAL FUNCTION", "LOCAL FUNCTION F(", "LOCAL FUNCTION F() AS", "LOCAL PROCEDURE P()\nRETURN\nEND",
                "FUNCTION F()\nLOCAL FUNCTION", "FUNCTION F()\nLOCAL FUNCTION F(", "FUNCTION F()\nLOCAL FUNCTION F() AS",
                "FUNCTION F()\nLOCAL PROCEDURE P()\nRETURN\nEND", "FUNCTION F()\nASYNC LOCAL", "FUNCTION F()\nUNSAFE ASYNC LOCAL PROCEDURE",
                "FUNCTION F()\nLOCAL FUNCTION G<", "FUNCTION F()\nLOCAL FUNCTION G() WHERE", "FUNCTION F()\nLOCAL FUNCTION G() =>",
                "FUNCTION F()\nLOCAL FUNCTION G()\nIF x\nEND FUNCTION", "CLASS C\nMETHOD M()\nLOCAL FUNCTION G()\nMETHOD N()",
                "FUNCTION F()\nLOCAL FUNCTION G()\nLOCAL FUNCTION H()\nEND FUNCTION", "FUNCTION F()\nLOCAL FUNCTION G()\nEND",
                "PRIVATE", "PARAMETERS", "FUNCTION F()\nPRIVATE", "FUNCTION F()\nPUBLIC a[", "FUNCTION F()\nMEMVAR a,", "FUNCTION F()\nFIELD a IN",
                "FUNCTION F()\nPARAMETERS", "FUNCTION F()\nPUBLIC &", "FUNCTION F()\nPRIVATE x :=", "FUNCTION F()\nFIELD a,", "FUNCTION F()\nFIELD",
                "CLASS C\nMETHOD M()\nPRIVATE", "CLASS C\nMETHOD M()\nPUBLIC a[", "CLASS C\nMETHOD M()\nMEMVAR a,", "CLASS C\nMETHOD M()\nFIELD a IN",
                "CLASS C\nMEMVAR a,", "CLASS C\nFIELD a IN",
                "VAR l := List<INT>{} {", "VAR o := Foo{}{ Name :=", "VAR a := CLASS{", "VAR f := { =>\nRETURN",
                "FUNCTION F()\nVAR l := List<INT>{} {", "FUNCTION F()\nVAR o := Foo{}{ Name :=", "FUNCTION F()\nVAR a := CLASS{",
                "FUNCTION F()\nVAR f := { =>\nRETURN", "FUNCTION F()\nVAR l := List<INT>{} {1,", "FUNCTION F()\nVAR o := Foo{}{ Name := {",
                "FUNCTION F()\nVAR a := CLASS{ Name :=", "FUNCTION F()\nVAR a := CLASS{ x,", "FUNCTION F()\nVAR d := Foo{}{ {1,",
                "FUNCTION F()\nVAR f := {|a|\nRETURN a", "FUNCTION F()\nVAR f := {|a| =>\n", "FUNCTION F()\nFoo({ =>\nRETURN 1\n}",
                "FUNCTION F()\nVAR f := { =>", "FUNCTION F()\nVAR f := { x AS", "FUNCTION F()\nIF a\nFoo({ =>\nENDIF",
                "CLASS C\nMETHOD M()\nVAR f := { =>\nRETURN 1\nMETHOD N()", "CLASS C\nPRIVATE f := { =>\nRETURN 1\nMETHOD N()",
                "FUNCTION F()\nVAR f := { =>\nVAR g := {|a|\nRETURN a\n}", "FUNCTION F()\nVAR f := { =>\nCLASS{",
                // Codeblock head without its closing pipe, SWITCH without sections, stray middle keywords, USING LOCAL
                "FUNCTION F()\nVAR f := {|a\nRETURN 1\n", "CLASS C\nMETHOD M()\nVAR f := {|a\nRETURN 1\nMETHOD N()", "FUNCTION F()\nVAR f := {|",
                "FUNCTION F()\nSWITCH n\nEND SWITCH", "FUNCTION F()\nSWITCH n\nEND", "FUNCTION F()\nSWITCH n\n", "FUNCTION F()\nBEGIN SWITCH n",
                "FUNCTION F()\nCATCH", "FUNCTION F()\nFINALLY\n", "FUNCTION F()\nRECOVER USING", "FUNCTION F()\nUNTIL", "FUNCTION F()\nBEGIN",
                "FUNCTION F()\nTRY\nFINALLY\nFINALLY", "FUNCTION F()\nUSING LOCAL", "FUNCTION F()\nUSING LOCAL x :=", "FUNCTION F()\nUSING STATIC LOCAL",
                // Typed literal arrays, STACKALLOC, array creation, the x][y dimensions
                "<INT>{", "<INT", "STACKALLOC", "ARRAY OF INT {5} {", "x := <INT>{", "x := <INT", "x := <", "x := STACKALLOC", "x := ARRAY OF INT {5} {",
                "FUNCTION F()\nx := <INT>{", "FUNCTION F()\nx := <INT", "FUNCTION F()\nx := <List<INT>", "FUNCTION F()\nx := <INT>{1,",
                "FUNCTION F()\nx := STACKALLOC", "FUNCTION F()\nx := STACKALLOC <DWORD>{", "FUNCTION F()\nx := ARRAY OF INT {5} {",
                "FUNCTION F()\nx := ARRAY OF", "FUNCTION F()\nx := DWORD[]{", "FUNCTION F()\nx := DWORD[", "FUNCTION F()\n<INT>{1",
                "VOSTRUCT S\nMEMBER DIM a[2][", "VOSTRUCT S\nMEMBER DIM a[2][3", "VOSTRUCT S\nMEMBER DIM a[2]", "FUNCTION F()\nLOCAL DIM a[2][",
                "GLOBAL DIM g[2][", "FUNCTION F()\nPUBLIC a[1][",
                // Conditional access, GLOBAL::, ::Name, late members, generic method names, alias forms
                "a?:", "a?", "GLOBAL::", "::", "o:&", "(c)->", "o:OfType<", "x := a?:", "x := a?", "x := GLOBAL::", "x := ::", "x := o:&",
                "x := (c)->", "x := o:OfType<", "FUNCTION F()\nx := a?:", "FUNCTION F()\nx := a?", "FUNCTION F()\nx := a?.", "FUNCTION F()\nx := a?[",
                "FUNCTION F()\nx := a?:B?:", "FUNCTION F()\nx := a?:B(", "FUNCTION F()\nGLOBAL::", "FUNCTION F()\nGLOBAL::System.", "FUNCTION F()\n::",
                "FUNCTION F()\n::&", "FUNCTION F()\nx := .&", "FUNCTION F()\nx := o:&", "FUNCTION F()\nx := o:&(", "FUNCTION F()\nx := o.&",
                "FUNCTION F()\n(c)->", "FUNCTION F()\n(c)-> ++", "FUNCTION F()\nx := CUSTOMER->&", "FUNCTION F()\nx := o:OfType<",
                "FUNCTION F()\nx := o:OfType<STRING>(", "FUNCTION F()\nx := a?:OfType<", "FUNCTION F()\n? o?:", "FUNCTION F()\n? o?",
                "CLASS C\nPROPERTY P AS OBJECT GET _f?:", "[global::", "[global::System.Obsolete(global::", "GLOBAL::System.Console.WriteLine(",
                // Casts, parenthesized lists, tuple types and expressions, designations, deconstruction
                "(INT)", "(T) (OBJECT)", "LOCAL t AS (INT,", "TUPLE{", "{a, b} :=", "FUNCTION F()\n(INT)", "FUNCTION F()\nx := (T) (OBJECT)",
                "FUNCTION F()\nLOCAL t AS (INT,", "FUNCTION F()\nLOCAL t AS (", "FUNCTION F()\nLOCAL t AS (i1 AS", "FUNCTION F()\nLOCAL t AS TUPLE(",
                "FUNCTION F()\nLOCAL t AS TUPLE{INT", "FUNCTION F()\nx := TUPLE{", "FUNCTION F()\nx := TUPLE{a :=", "FUNCTION F()\nx := TUPLE(1,",
                "FUNCTION F()\n{a, b} :=", "FUNCTION F()\nx := (a,", "FUNCTION F()\nx := (a := b,", "FUNCTION F()\nVAR (a,", "FUNCTION F()\nVAR (a, b)",
                "FUNCTION F()\nVAR (a, b) :=", "FUNCTION F()\nLOCAL (", "FUNCTION F()\nLOCAL (a AS", "FUNCTION F()\nLOCAL (a AS INT,",
                "FUNCTION F()\nLOCAL (a AS INT) :=", "FUNCTION F()\nx := (_winSIZE PTR) @", "FUNCTION F()\nx := (a) STEP", "FUNCTION F()\nx := (INT) n++",
                "FUNCTION F(t AS (INT,", "FUNCTION F() AS (INT, STRING", "CLASS C\nPROPERTY P AS (INT,", "FUNCTION F()\nFoo(OUT VAR _",
                // LINQ queries, AWAIT, lambda comma bodies and parameter modifiers
                "FROM", "FROM d IN", "FROM d IN x WHERE", "AWAIT", "{|a AS", "x := FROM d IN", "x := AWAIT", "x := {|a AS",
                "FUNCTION F()\nFROM", "FUNCTION F()\nFROM d IN", "FUNCTION F()\nFROM d IN x WHERE", "FUNCTION F()\nAWAIT", "FUNCTION F()\nx := {|a AS",
                "FUNCTION F()\nx := FROM d AS", "FUNCTION F()\nx := FROM d AS INT IN x SELECT", "FUNCTION F()\nx := FROM d IN x JOIN",
                "FUNCTION F()\nx := FROM d IN x JOIN e IN y ON", "FUNCTION F()\nx := FROM d IN x JOIN e IN y ON a EQUALS", "FUNCTION F()\nx := FROM d IN x JOIN e IN y ON a EQUALS b INTO",
                "FUNCTION F()\nx := FROM d IN x ORDERBY", "FUNCTION F()\nx := FROM d IN x ORDERBY a,", "FUNCTION F()\nx := FROM d IN x LET",
                "FUNCTION F()\nx := FROM d IN x LET a :=", "FUNCTION F()\nx := FROM d IN x GROUP", "FUNCTION F()\nx := FROM d IN x GROUP d BY",
                "FUNCTION F()\nx := FROM d IN x SELECT d INTO", "FUNCTION F()\nx := FROM d IN x SELECT d INTO g", "FUNCTION F()\nx := (FROM d IN x",
                "FUNCTION F()\nx := AWAIT", "FUNCTION F()\nx := AWAIT AWAIT", "FUNCTION F()\nx := AWAIT (", "FUNCTION F()\nx := { a REF",
                "FUNCTION F()\nx := { a AS CONST", "FUNCTION F()\nx := {|a AS INT,", "FUNCTION F()\nx := {|a AS INT, b", "FUNCTION F()\nx := { a => f(a),",
                "FUNCTION F()\nx := {|a| f(a),", "FUNCTION F()\nx := {|a REF INT|\nRETURN a", "FUNCTION F()\nx := { a, b AS",
                // VO bracketed-string attributes, accessor END lines, initializer kinds, WITH look-ahead, file-wide lines
                "FUNCTION F([ParamArray]", "FUNCTION F([ParamArray] s", "FUNCTION F(a, [ParamArray]", "CLASS C\nCONSTRUCTOR([ParamArray] s AS",
                "CLASS C\nPROPERTY P AS INT\nGET\nRETURN 1\nEND", "CLASS C\nPROPERTY P AS INT\nGET\nRETURN 1\nEND SET", "CLASS C\nPROPERTY P AS INT\nEND",
                "CLASS C\nEVENT E AS T\nADD\nNOP\nEND ADD", "CLASS C\nEVENT E AS T\nADD", "CLASS C\nMEMVAR", "CLASS C\nMEMVAR m\nEND CLASS",
                "FUNCTION F()\nx := Foo{}{ a := 1,", "FUNCTION F()\nx := Foo{}{ a := 1, 2", "FUNCTION F()\nx := Foo{}{ a := { =>", "FUNCTION F()\nCLASS{",
                "FUNCTION F()\nCLASS{ a := 1", "FUNCTION F()\nwith :x", "FUNCTION F()\nWITH (", "FUNCTION F()\nWITH (o)\n:x := 1", "FUNCTION F()\nWITH .",
                "FUNCTION F()\n? 1\nMEMVAR", "FUNCTION F()\n? 1\nPUBLIC", "FUNCTION F()\n? 1\nSTATIC CONST", "FUNCTION F()\n? 1\nSTATIC value :=",
                "FUNCTION F()\nFOR VAR i := (INT) record TO", "FUNCTION F()\nx := FROM c IN l WHERE (LOGIC) record SELECT",
                "FUNCTION F()\nx := FROM c IN l SELECT (INT) group", "FUNCTION F()\nx := FROM c IN l SELECT TUPLE{ (INT) select,",
                "FUNCTION F()\nx := FROM c IN l SELECT CLASS { A := (INT) select", "DEFINE D := { =>", "FUNCTION F(a := { =>",
                "CLASS C\nSTATIC OPERATOR Foo(",
                // UDC lines checked against the rule words, TEXT blocks, member-level command lines, END lines with command text
                "TEXT", "TEXT TO", "TEXT TO c\n", "TEXT TO c\nabc", "FUNCTION F()\nTEXT", "FUNCTION F()\nTEXT TO c\n", "FUNCTION F()\nTEXT TO c\nabc ;",
                "FUNCTION F()\nTEXT TO c\nabc ;\nENDTEXT", "FUNCTION F()\nTEXT\nFUNCTION G()", "CLASS C\nMETHOD M()\nTEXT TO c\nMETHOD N()",
                "FUNCTION F()\nSET", "FUNCTION F()\nSET DELETED", "FUNCTION F()\nFOOBAR x", "CLASS C\nPROPERTY P AS INT GETSET", "CLASS C\nSET x",
                "#command PROPERTY <n> GETSET => x\nCLASS C\nPROPERTY P GETSET", "#xtranslate WITH <e> {<v>} => <e>:<v>\nFUNCTION F()\nLOCAL a := WITH",
                "#xtranslate WITH <e> {<v>} => <e>:<v>\nFUNCTION F()\nLOCAL a := WITH o {", "CLASS C\nEND CLASS 1", "FUNCTION F()\nIF a\nENDIF x y",
                "SET DELETED ON", "TEXT TO c\nFUNCTION F()", "COPY STRUCTURE TO", "FUNCTION F()\nCOPY STRUCTURE TO",
                // Hard keywords as names, switch(x) in a DO CASE clause, a missing ':' of _DLL, a nameless VOSTRUCT, local functions
                "FUNCTION F()\nexit :=", "FUNCTION F()\nloop:", "FUNCTION F()\nthrow := TRUE +", "FUNCTION F()\nrepeat(", "FUNCTION F()\nprivate :=",
                "FUNCTION F()\nDO CASE\nCASE a\nswitch(x)\nCASE", "FUNCTION F()\nDO CASE\nCASE a\nswitch(x)\nOTHERWISE", "FUNCTION F()\nREPEAT\nx()\nFUNCTION G()",
                "_DLL FUNCTION F() AS INT PASCAL KERNEL32.", "_DLL FUNCTION F() AS INT PASCAL KERNEL32", "_DLL FUNCTION F() AS INT PASCAL 12",
                "VOSTRUCT", "VOSTRUCT\nMEMBER", "UNION\nMEMBER x AS INT", "[A(x[1]] FUNCTION F()", "[A(f(] FUNCTION F()", "[A][B(] METHOD M()",
                "FUNCTION F()\nVAR r := Foo({ =>\nRETURN 1\nFUNCTION G()", "FUNCTION F()\nLOCAL n := 1;\nLOCAL FUNCTION G()",
                "CLASS Outer\nCLASS Inner\nMETHOD A()\nLOCAL FUNCTION L()\nMETHOD B()\nEND FUNCTION\nEND CLASS",
                // A generic name as a declarator's value in front of AS
                "FUNCTION F()\nLOCAL l := List<STRING> AS", "FUNCTION F()\nLOCAL l := List<STRING> AS List<", "FUNCTION F()\nx := a < b > AS",
                // The VO dummy clauses, the comma list of an expression statement
                "FUNCTION F() EXPORT", "FUNCTION F() EXPORT LOCAL", "FUNCTION F() DLLEXPORT", "PROCEDURE P() _INIT1 EXPORT", "METHOD M() CLASS C EXPORT LOCAL DLLEXPORT",
                "CLASS C\nMETHOD M() CLASS C EXPORT", "FUNCTION F()\na(),", "FUNCTION F()\na(), b(", "FUNCTION F()\nx := 1,", "FUNCTION F()\n, a()",
                // WITH scan over UNTIL ( and local functions, the LOCAL designation, command words before a name
                // continuation, bracketed arguments
                "FUNCTION F()\nWITH (o)\nREPEAT\nUNTIL (", "FUNCTION F()\nWITH (o)\nREPEAT\nUNTIL (n > 3)\n", "FUNCTION F()\nWITH (o)\nLOCAL FUNCTION G()",
                "FUNCTION F()\nWITH (o)\nLOCAL FUNCTION G()\nEND FUNCTION", "FUNCTION F()\nWITH (o)\nUNSAFE LOCAL", "CLASS C\nMETHOD M()\nWITH (o)\nLOCAL PROCEDURE P()\nEND",
                "FUNCTION F()\nLOCAL (a AS INT) := G(),", "FUNCTION F()\nLOCAL (a AS INT) := G(), H(", "FUNCTION F()\ntotal :=", "FUNCTION F()\ntotal := total +",
                "FUNCTION F()\nindex[", "total :=", "FUNCTION F()\nx := a[", "FUNCTION F()\nx := a[,", "FUNCTION F()\nx := a[1,", "FUNCTION F()\nx := a?[,",
                "FUNCTION F()\nx := a?[1][", "FUNCTION F()\nx := (OBJECT[]) <INT>{", "x := a[]", "x := a[,",
            };
            // Every sample also with the memvar option (the PRIVATE/PUBLIC boundary depends on it)
            foreach (var options in new[] { XSharpParseOptions.Default, TestParser.VOMemvars })
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    foreach (var sample in samples)
                    {
                        var tree = Parse(sample, options, mode);
                        Assert.True(tree.Root.DescendantTokens().Select(t => t.SpanStart).IsMonotonic());
                        tree.GetParseDiagnostics();
                    }
                }
            }
        }

        [Fact]
        public void Recovery_CorpusFiles_CompilerMode_RoundTrip()
        {
            // The corpus is not preprocessed, so Compiler mode reports many errors; it must still be lossless and not throw.
            var failures = new System.Collections.Generic.List<string>();
            foreach (var file in Corpus.Files())
            {
                var text = System.IO.File.ReadAllText(file);
                var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(text), Corpus.OptionsFor(file), XsParseMode.Compiler);
                tree.GetParseDiagnostics();
                if (tree.Root.ToFullString() != text)
                {
                    failures.Add(Corpus.ToRelative(file));
                }
            }
            Assert.Empty(failures);
        }

        [Theory, MemberData(nameof(Corpus.TruncatedSamples), MemberType = typeof(Corpus))] // every corpus file cut at each 50th token, max 200 files
        public void Recovery_TruncatedCorpusFiles_NeverThrow(string path, int cutToken)
        {
            var tree = XsSyntaxTree.ParseText(Corpus.Truncate(path, cutToken), Corpus.OptionsFor(path));
            Assert.NotNull(tree.Root);
            Assert.Equal(Corpus.Truncate(path, cutToken).ToString(), tree.Root.ToFullString());
            Assert.True(tree.Root.DescendantTokens().Select(t => t.SpanStart).IsMonotonic());
        }
    }
}
