//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;
using System.Threading.Tasks;
using XSharp.Syntax.Ide;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Oracle C1 (spec 2.2): the ANTLR parser and the new parser judge one identical preprocessed token stream; the verdicts
    /// (syntax error or not) must agree.
    /// </summary>
    public class OracleTests
    {
        [Fact]
        public void Valid_BothOk()
        {
            var result = XsOracle.Check("FUNCTION F() AS INT\n    RETURN 1\n", "", "Core");
            Assert.Equal(OracleVerdict.Ok, result.Antlr);
            Assert.Equal(OracleVerdict.Ok, result.New);
            Assert.Null(result.AntlrFirstError);
            Assert.Null(result.NewFirstError);
            Assert.True(result.Agree);
        }

        [Fact]
        public void SyntaxError_BothError()
        {
            var result = XsOracle.Check("FUNCTION F() AS INT\n    RETURN 1 +\n", "", "Core");
            Assert.Equal(OracleVerdict.Error, result.Antlr);
            Assert.Equal(OracleVerdict.Error, result.New);
            Assert.NotNull(result.AntlrFirstError);
            Assert.NotNull(result.NewFirstError);
            Assert.True(result.Agree);
        }

        /// <summary>
        /// The ordinals count the default-channel tokens of the preprocessed stream before the error: FUNCTION F ( ) AS INT EOS
        /// RETURN 1 + is ten tokens, and both parsers stop at the EOS behind the '+'.
        /// </summary>
        [Fact]
        public void SyntaxError_OrdinalsCountPreprocessedTokens()
        {
            var result = XsOracle.Check("FUNCTION F() AS INT\n    RETURN 1 +\n", "", "Core");
            Assert.Equal(10, result.AntlrFirstError);
            Assert.Equal(10, result.NewFirstError);
        }

        /// <summary>
        /// The first diagnostic is the one with the minimum start, whatever the order of the diagnostics. A real tree
        /// with two errors, its diagnostics reversed: the earlier error is chosen, and Check reports it as text "XS... message".
        /// </summary>
        [Fact]
        public void NewFirstDiagnostic_IsMinimumStart()
        {
            const string source = "FUNCTION F() AS INT\n    RETURN 1 +\nFUNCTION G() AS INT\n    RETURN 2 +\n";
            var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(source), XsIdeAdapter.ParseOptionsFor("Core"), XsParseMode.Compiler);
            var diagnostics = tree.GetParseDiagnostics();
            Assert.True(diagnostics.Length >= 2);
            var reversed = new System.Collections.Generic.List<LanguageService.CodeAnalysis.Diagnostic>(diagnostics);
            reversed.Reverse();
            Assert.NotEqual(diagnostics[0], reversed[0]);
            Assert.Same(diagnostics[0], XsOracle.FirstDiagnostic(reversed));

            var result = XsOracle.Check(source, "", "Core");
            Assert.NotNull(result.NewFirstDiagnostic);
            Assert.Equal(diagnostics[0].Id + " " + diagnostics[0].GetMessage(), result.NewFirstDiagnostic);
            Assert.StartsWith("XS", result.NewFirstDiagnostic);
            Assert.Null(XsOracle.Check("FUNCTION F() AS INT\n    RETURN 1\n", "", "Core").NewFirstDiagnostic);
        }

        [Fact]
        public void UdcExpanded_SameTokens()
        {
            var result = XsOracle.Check("#command SAY <x> => QOut(<x>)\nFUNCTION F() AS VOID\n    SAY 1\n", "", "Core");
            Assert.Equal(OracleVerdict.Ok, result.Antlr);
            Assert.Equal(OracleVerdict.Ok, result.New);
        }

        /// <summary>
        /// A construct ANTLR accepts and the new parser does not support: the prefix range <c>a[..2]</c> (XSharp.g4 expression 918
        /// <c>Op=DOTDOT Right=expression</c>; the new parser parses _DLL FUNCTION, the typed literal array
        /// <c>&lt;INT&gt;{...}</c> and the LINQ query <c>FROM x IN l SELECT x</c> now).
        /// The Core dialect is used, because ANTLR accepts it in Core (checked with XsOracle: Antlr Ok); the new parser
        /// reports a parse diagnostic for it in Compiler mode.
        /// </summary>
        [Fact]
        public void NewParserGap_Disagrees()
        {
            var result = XsOracle.Check("FUNCTION F() AS VOID\n    ? a[..2]\n    RETURN\n", "", "Core");
            Assert.Equal(OracleVerdict.Ok, result.Antlr);
            Assert.Equal(OracleVerdict.Error, result.New);
            Assert.False(result.Agree);
        }

        /// <summary>
        /// The Compiler-mode C1 splits (including STATIC in a function), one source
        /// per shape, each with ANTLR's verdict (probes a01..a07, b01..b04, c01..c11, d01..d06, s01..s12) and the
        /// new parser's equal to it.
        /// </summary>
        [Theory]
        // CLASS{ } at statement start, the initializer kind from all members, WITH followed by ':' or '('
        [InlineData("FUNCTION F() AS VOID\n    CLASS{ a := 1 }\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    LOCAL o := Foo{}{ a := 1, 2 }\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    LOCAL o := Foo{}{ a := 1, b := 2 }\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    with :x := 1\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    WITH o\n        :x := 1\n    END WITH\n    with :x := 1\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    WITH (o)\n        :x := 1\n    END WITH\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    WITH (o)\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    WITH c\n        WITH .Length\n            ? .ToString()\n        END WITH\n    END WITH\n", "Core", true)]
        // the lone END of another block is no WITH end (probes w01..w05, x01..x12)
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    with:Foo()\n    IF a\n        ? 1\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    IF a\n        with:x := 1\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC) AS VOID\n    with(a)\n    DO WHILE a\n        ? 1\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    with:Foo()\n    IF a\n        ? 1\n    ENDIF\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT, with AS OBJECT) AS VOID\n    with :x := 1\n    WITH (o)\n        :y := 2\n    END WITH\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT, with AS OBJECT) AS VOID\n    with:x := 1\n    ? 1\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    WITH (o)\n        :x := 1\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT, with AS OBJECT) AS VOID\n    with(o)\n    ? 1\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    with :x := 1\n    IF a\n        ? 1\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    IF a\n        with :x := 1\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    with:x := 1\n    IF a\n    END\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, o AS OBJECT) AS VOID\n    WITH (o)\n        IF a\n        END\n    END WITH\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    with:x := 1\n    WHILE a\n    ENDDO\n    END WITH\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    IF a\n        with:x := 1\n    ELSE\n        ? 2\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    IF a\n        with:x := 1\n        ? 1\n        END\n    END\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(n AS INT, with AS OBJECT) AS VOID\n    DO CASE\n    CASE n == 1\n        with:x := 1\n    CASE n == 2\n        ? 2\n    ENDCASE\n    RETURN\n", "Core", true)]
        // the member's own END line (END FUNCTION, END METHOD, END CLASS, END PROCEDURE) closes no statement block
        // (probes r01..r03, r09; controls r06, r11, r12)
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    IF a\n        with:x := 1\n    END\n    RETURN\nEND FUNCTION\n", "Core", true)]
        [InlineData("CLASS C\n    METHOD M(a AS LOGIC, with AS OBJECT) AS VOID\n        IF a\n            with:x := 1\n        END\n        RETURN\nEND CLASS\n", "Core", true)]
        [InlineData("CLASS C\n    METHOD M(a AS LOGIC, with AS OBJECT) AS VOID\n        IF a\n            with:x := 1\n        END\n        RETURN\n    END METHOD\nEND CLASS\n", "Core", true)]
        [InlineData("PROCEDURE P(a AS LOGIC, with AS OBJECT)\n    IF a\n        with(a)\n    END\n    RETURN\nEND PROCEDURE\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    IF a\n        with:x := 1\n    END\n    ENDIF\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    LOCAL b := {||\n        IF a\n            with:x := 1\n        END\n        RETURN NIL\n    }\n    RETURN\nEND FUNCTION\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    FOR VAR i := 1 TO 2\n        with:x := 1\n    END\n    NEXT\n    RETURN\n", "Core", true)]
        // the body block's own end line (END GET / END SET / END ADD, a local function's END FUNCTION) ends the model
        // (probes s01, s02, s06, s09; controls s03, s04, s05, s07, s08)
        [InlineData("CLASS C\n    PROPERTY P AS INT\n        GET\n            IF a\n                with:x := 1\n            END\n            RETURN 1\n        END GET\n    END PROPERTY\nEND CLASS\n", "Core", true)]
        [InlineData("CLASS C\n    PROPERTY P AS INT\n        SET\n            IF a\n                with(value)\n            END\n        END SET\n    END PROPERTY\nEND CLASS\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    LOCAL FUNCTION G() AS VOID\n        IF a\n            with:x := 1\n        END\n        RETURN\n    END FUNCTION\n    RETURN\nEND FUNCTION\n", "Core", true)]
        [InlineData("CLASS C\n    EVENT E AS System.EventHandler\n        ADD\n            IF a\n                with:x := 1\n            END\n        END ADD\n        REMOVE\n        END REMOVE\n    END EVENT\nEND CLASS\n", "Core", true)]
        [InlineData("CLASS C\n    ACCESS P AS INT\n        IF a\n            with:x := 1\n        END\n        RETURN 1\n    END ACCESS\nEND CLASS\n", "Core", true)]
        [InlineData("CLASS C\n    METHOD M(o AS OBJECT, with AS OBJECT) AS VOID\n        with:x := 1\n        ? 1\n        END\n        RETURN\n    END METHOD\nEND CLASS\n", "Core", true)]
        [InlineData("CLASS C\n    METHOD M(a AS LOGIC, with AS OBJECT) AS VOID\n        IF a\n            with:x := 1\n        END\n        RETURN\n    METHOD N() AS VOID\n        RETURN\nEND CLASS\n", "Core", true)]
        [InlineData("FUNCTION F(a AS LOGIC, with AS OBJECT) AS VOID\n    LOCAL FUNCTION G() AS VOID\n        with:x := 1\n        ? 1\n        END\n        RETURN\n    END FUNCTION\n    RETURN\nEND FUNCTION\n", "Core", true)]
        [InlineData("CLASS C\n    CONSTRUCTOR(a AS LOGIC, with AS OBJECT)\n        IF a\n            with:x := 1\n        END\n    END CONSTRUCTOR\nEND CLASS\n", "Core", true)]
        [InlineData("CLASS C\n    PROPERTY P AS INT\n        GET\n            with:x := 1\n            RETURN 1\n        END\n    END PROPERTY\nEND CLASS\n", "Core", true)]
        // the nesting scan reads UNTIL ( as the REPEAT's end line, as IsUntilClause does, and a local
        // function inside the WITH as a block whose END FUNCTION / END PROCEDURE closes it (no member end)
        [InlineData("FUNCTION F(o AS OBJECT, n AS INT) AS VOID\n    WITH (o)\n        REPEAT\n            n++\n        UNTIL (n > 3)\n    END WITH\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT, n AS INT) AS VOID\n    WITH (o)\n        REPEAT\n            :x := n\n        UNTIL(n > 3)\n    END WITH\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    WITH (o)\n        LOCAL FUNCTION G() AS INT\n            RETURN 1\n        END FUNCTION\n    END WITH\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    WITH (o)\n        LOCAL PROCEDURE G()\n            RETURN\n        END PROCEDURE\n    END WITH\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    WITH (o)\n        UNSAFE LOCAL FUNCTION G() AS INT\n            RETURN 1\n        END FUNCTION\n    END WITH\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    WITH (o)\n        LOCAL FUNCTION G() AS INT\n            IF TRUE\n                RETURN 1\n            ENDIF\n            RETURN 2\n        END FUNCTION\n        :x := G()\n    END WITH\n    RETURN\nEND FUNCTION\n", "Core", true)]
        [InlineData("CLASS C\n    METHOD M(o AS OBJECT) AS VOID\n        WITH (o)\n            LOCAL FUNCTION G() AS INT\n                RETURN 1\n            END FUNCTION\n        END WITH\n        RETURN\nEND CLASS\n", "Core", true)]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    WITH (o)\n        LOCAL FUNCTION G() AS INT\n            RETURN 1\n        ENDFUNC\n    END WITH\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    WITH (o)\n        LOCAL FUNCTION G() AS INT\n            RETURN 1\n        END FUNCTION\n    RETURN\n", "Core", true)]
        // T6-4: MEMVAR / FIELD among the members of a type with END CLASS
        [InlineData("CLASS C\n    MEMVAR m\n    EXPORT x AS INT\nEND CLASS\n", "Core", false)]
        [InlineData("CLASS C\n    FIELD f\n    EXPORT x AS INT\nEND CLASS\n", "Core", false)]
        [InlineData("CLASS C\n    EXPORT x AS INT\nEND CLASS\nMEMVAR m\n", "Core", true)]
        // T6-6: a MEMVAR / PUBLIC line ends an END-less top-level funcproc and is a filewidevar
        [InlineData("FUNCTION F() AS VOID\n    ? 1\nMEMVAR m\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\nPUBLIC p\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\nPUBLIC p := 1, q\nDEFINE X := 1\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\nMEMVAR m\nFUNCTION G() AS VOID\n    RETURN\n", "Core", true)]
        [InlineData("PROCEDURE P()\n    ? 1\nPUBLIC p\n", "Core", true)]
        [InlineData("METHOD M() CLASS C\n    ? 1\nMEMVAR m\n", "VO", true)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\nMEMVAR m\n    ? 2\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\nPRIVATE p\n", "Core", false)]
        // T6-7 / R-c: a memvar pragma inside a body
        [InlineData("FUNCTION F() AS VOID\n    ? 1\n#pragma options(\"memvar\", on)\n    PRIVATE p\n    ? 2\n", "Core", false)]
        [InlineData("#pragma options(\"memvar\", on)\nFUNCTION F() AS VOID\n    ? 1\n#pragma options(\"memvar\", off)\n    PRIVATE p\n    ? 2\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n#pragma options(\"memvar\", on)\n    PRIVATE p\n    ? 2\n", "Core", true)]
        [InlineData("FUNCTION F(l AS LOGIC) AS VOID\n    ? 1\n#pragma options(\"memvar\", on)\n    IF l\n        PRIVATE p\n    ENDIF\n", "Core", true)]
        [InlineData("FUNCTION F(l AS LOGIC) AS VOID\n    IF l\n        ? 1\n#pragma options(\"memvar\", on)\n        PRIVATE p\n    ENDIF\n", "Core", false)]
        // STATIC followed by a keyword is no static local (localdecl {!IsKeyword(La(2))}?): a file-wide STATIC or a class variable
        [InlineData("FUNCTION F() AS VOID\n    ? 1\nSTATIC CONST x := 1 AS INT\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\nSTATIC CONST x := 1\n    ? 2\nEND FUNCTION\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\n    STATIC value := 1\n    ? 2\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\n    STATIC DIM a[2]\n    ? 2\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\n    STATIC value := 1\n", "Core", true)]
        [InlineData("CLASS C\n    METHOD M() AS VOID\n        STATIC value := 1\n        ? 2\nEND CLASS\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    ? 1\n    STATIC LOCAL x := 1\n    STATIC VAR y := 1\n    STATIC x2 := 1, value := 2\n    ? 2\n", "Core", true)]
        public void CompilerModeSplits_AgreeWithAntlr(string source, string dialect, bool antlrOk)
        {
            var result = XsOracle.Check(source, "", dialect);
            Assert.Equal(antlrOk ? OracleVerdict.Ok : OracleVerdict.Error, result.Antlr);
            Assert.Equal(result.Antlr, result.New);
        }

        /// <summary>
        /// The VO dummy clauses (XSharp.g4 103 vodummyclauses; C373) and the comma list of an
        /// expression statement (g4 699 expressionStmt; R902, the result of a REPLACE ... IN command), each with ANTLR's verdict and the
        /// new parser's equal to it.
        /// </summary>
        [Theory]
        [InlineData("CLASS DBServer\nMETHOD GoBottom( ) CLASS DbServer EXPORT LOCAL\nRETURN NIL\nEND CLASS\n", "VO", true)]
        [InlineData("CLASS DBServer\nMETHOD GoBottom( ) CLASS DbServer EXPORT LOCAL\nRETURN NIL\nEND CLASS\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID EXPORT LOCAL\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID DLLEXPORT \"F\"\n    RETURN\n", "Core", true)]
        [InlineData("PROCEDURE P() DLLEXPORT \"P\"\n    RETURN\n", "VO", true)]
        // both clauses: the word behind LOCAL is lexed as a name, so DLLEXPORT is no keyword there
        [InlineData("PROCEDURE P() EXPORT LOCAL DLLEXPORT \"P\"\n    RETURN\n", "VO", false)]
        [InlineData("PROCEDURE P() _INIT1 EXPORT LOCAL\n    RETURN\n", "VO", true)]
        [InlineData("METHOD M() CLASS C DLLEXPORT \"M\"\n    RETURN NIL\n", "VO", true)]
        [InlineData("FUNCTION F() AS VOID EXPORT\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID DLLEXPORT\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    a(), b(1), c()\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    x := 1, y := 2\n    RETURN\n", "VO", true)]
        [InlineData("FUNCTION F() AS VOID\n    a(),\n    RETURN\n", "Core", false)]
        [InlineData("#command REPLACE <(f1)> WITH <v1> [, <(fN)> WITH <vN> ] <x:IN,ALIAS> <(a)> => DbAutoLock(<(a)>), __FieldSetWa(<(a)>, <(f1)>,<v1>) [,__FieldSetWa(<(a)>,<(fN)>,<vN>)], DbAutoUnLock(<(a)>)\n"
            + "FUNCTION Start AS VOID\n    REPLACE c with \"d\", e with \"f\" in X\n    RETURN\n", "VO", true)]
        public void VoDummyClausesAndExpressionLists_AgreeWithAntlr(string source, string dialect, bool antlrOk)
        {
            var result = XsOracle.Check(source, "", dialect);
            Assert.Equal(antlrOk ? OracleVerdict.Ok : OracleVerdict.Error, result.Antlr);
            Assert.Equal(result.Antlr, result.New);
        }

        /// <summary>
        /// The oracle parses a FoxPro file with the compiler's start rule foxsource (XSharpLanguageParser.buildTree,
        /// XSharp.g4 foxsource: file-wide PUBLIC lines and a leading statement block, the main program, before the entities), every other
        /// dialect with source. A VFP main program is valid for ANTLR in FoxPro, and the new parser reads it too
        /// (FoxMainProgramSyntax). In Core the same text is an error for both.
        /// </summary>
        [Theory]
        [InlineData("? 1\nx := 2\nDO Main\nPROCEDURE Main\n    ? 3\nENDPROC\n", "FoxPro", OracleVerdict.Ok, OracleVerdict.Ok)]
        [InlineData("? 1\nx := 2\nDO Main\nPROCEDURE Main\n    ? 3\n    RETURN\n", "Core", OracleVerdict.Error, OracleVerdict.Error)]
        [InlineData("PROCEDURE Main\n    ? 3\nENDPROC\n", "FoxPro", OracleVerdict.Ok, OracleVerdict.Ok)]
        [InlineData("PROCEDURE Main\n    ? 3\n    RETURN\n", "Core", OracleVerdict.Ok, OracleVerdict.Ok)]
        public void FoxPro_MainProgram_OracleUsesFoxsource(string source, string dialect, OracleVerdict antlr, OracleVerdict nu)
        {
            var result = XsOracle.Check(source, "", dialect);
            Assert.Equal(antlr, result.Antlr);
            Assert.Equal(nu, result.New);
        }

        /// <summary>
        /// The LOCAL designation takes a single expression (XSharp.g4 #typeLocalDesignation; the VAR
        /// form with a comma list is the call var(a, b) in an expression list for ANTLR); an element access or element binding needs
        /// an argument (g4 bracketedArgumentList: unnamedArgument is an expression), while '[]' in an array type stays.
        /// </summary>
        [Theory]
        [InlineData("FUNCTION F() AS VOID\n    LOCAL (a AS INT, b AS INT) := G(), H()\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    LOCAL (a AS INT, b AS INT) := G()\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    VAR (a, b) := G(), H()\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    x := a[]\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := a?[]\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := a?[1]:b[]\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := a[1,]\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := a[,1]\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := (a[]) < b\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := (OBJECT[]) <INT>{1}\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := (OBJECT[]) o\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    x := INT[]{3}\n    RETURN\n", "Core", true)]
        // the operand of typeof / sizeof is a datatype: '[]' there is an array rank (corpus: SQLHelpers.prg, OOP.prg)
        [InlineData("FUNCTION F() AS VOID\n    x := typeof(BYTE[])\n    y := TYPEOF( USUAL[] )\n    z := typeof(INT[,])\n    RETURN\n", "VO", true)]
        [InlineData("FUNCTION F(oType AS System.Type) AS VOID\n    IF oType == typeof(BYTE[])\n        RETURN\n    ENDIF\n    Foo(typeof(OBJECT[]))\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    x := sizeof(INT[])\n    RETURN\n", "Core", true)]
        // default(type) and NULL(type) take a datatype too (g4 949, 933)
        [InlineData("FUNCTION F() AS VOID\n    x := default(OBJECT[])\n    y := DEFAULT(INT[,])\n    RETURN\n", "Core", true)]
        [InlineData("FUNCTION F() AS OBJECT\n    RETURN default(INT[])\n", "Core", true)]
        [InlineData("FUNCTION F() AS VOID\n    x := NULL(OBJECT[])\n    RETURN\n", "VO", true)]
        [InlineData("FUNCTION F() AS VOID\n    x := default(Foo(a[]))\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := __CastClass(OBJECT[], o)\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := typeof(Foo(a[]))\n    RETURN\n", "Core", false)]
        [InlineData("FUNCTION F() AS VOID\n    x := a?[1]\n    RETURN\n", "Core", true)]
        public void DesignationAndElementAccess_AgreeWithAntlr(string source, string dialect, bool antlrOk)
        {
            var result = XsOracle.Check(source, "", dialect);
            Assert.Equal(antlrOk ? OracleVerdict.Ok : OracleVerdict.Error, result.Antlr);
            Assert.Equal(result.Antlr, result.New);
        }

        [Fact]
        public void ExcludedCode_NotParsed()
        {
            var result = XsOracle.Check("#ifdef NOTDEFINED\n    this is ) not ( valid code +\n#endif\nFUNCTION F() AS INT\n    RETURN 1\n", "", "Core");
            Assert.Equal(OracleVerdict.Ok, result.Antlr);
            Assert.Equal(OracleVerdict.Ok, result.New);
        }

        /// <summary>
        /// The oracle runs the compiler's preprocessor on a real source path (relative includes resolve against its folder), but it
        /// neither deletes an existing &lt;file&gt;.ppo (the compiler build deletes a stale one) nor writes one.
        /// </summary>
        [Fact]
        public void Oracle_DoesNotTouchPpoFile()
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-oracle-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                var source = Path.Combine(folder, "a.prg");
                var ppo = Path.Combine(folder, "a.ppo");
                var text = "FUNCTION F() AS INT\n    RETURN 1\n";
                File.WriteAllText(source, text);
                File.WriteAllText(ppo, "keep me");
                var result = XsOracle.Check(text, source, "Core");
                Assert.Equal(OracleVerdict.Ok, result.Antlr);
                Assert.True(File.Exists(ppo), "the oracle deleted the .ppo file");
                Assert.Equal("keep me", File.ReadAllText(ppo));

                File.Delete(ppo);
                XsOracle.Check(text, source, "Core");
                Assert.False(File.Exists(ppo), "the oracle wrote a .ppo file");
            }
            finally
            {
                Directory.Delete(folder, true);
            }
        }

        /// <summary>A relative #include resolves against the folder of the source path (the include defines what the code uses).</summary>
        [Fact]
        public void RelativeInclude_ResolvedAgainstSourceFolder()
        {
            var folder = Path.Combine(Path.GetTempPath(), "xs-oracle-" + Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(folder);
            try
            {
                var source = Path.Combine(folder, "a.prg");
                File.WriteAllText(Path.Combine(folder, "say.xh"), "#command SAY <x> => QOut(<x>)\n");
                var text = "#include \"say.xh\"\nFUNCTION F() AS VOID\n    SAY 1\n";
                File.WriteAllText(source, text);
                var result = XsOracle.Check(text, source, "Core");
                Assert.Equal(OracleVerdict.Ok, result.Antlr);
                Assert.Equal(OracleVerdict.Ok, result.New);
            }
            finally
            {
                Directory.Delete(folder, true);
            }
        }

        /// <summary>
        /// The four kinds of C1 split that a one-off oracle run over an external VO code base found (ANTLR ok, new
        /// parser error), one synthetic source per shape. The editor path must not report them as Unsupported either.
        /// </summary>
        [Theory]
        // DECLARE ACCESS / ASSIGN / METHOD (XSharp.g4 vodeclare), also abbreviated, with a trailing comment, before a member
        [InlineData("CLASS Foo\n    EXPORT n AS DWORD\nDECLARE ACCESS cA, cB\nDECLARE ASSIGN cA\nDECLARE METHOD DoIt\nEND CLASS\n", "VO")]
        [InlineData("CLASS Foo\n    EXPORT n AS DWORD\ndeclare acces cA\ndeclare  method  DoIt // comment\nEND CLASS\n", "VO")]
        [InlineData("CLASS Foo\nDECLARE ACCESS cA\n    EXPORT n AS DWORD\nEND CLASS\n", "VO")]
        // an anonymous method with typed parameters (XSharp.g4 anonymousMethodExpression)
        [InlineData("FUNCTION F() AS VOID\n    LOCAL h AS System.EventHandler\n    h := delegate (sender AS OBJECT, e AS System.EventArgs) { System.Console.WriteLine(sender) }\n    RETURN\n", "VO")]
        [InlineData("FUNCTION F() AS VOID\n    LOCAL h AS System.Action<OBJECT>\n    h := delegate (_ AS OBJECT) { System.Console.WriteLine(1) }\n    RETURN\n", "VO")]
        [InlineData("FUNCTION F() AS VOID\n    VAR h := delegate (s AS OBJECT, e AS System.EventArgs) { System.Console.WriteLine(s) }\n    RETURN\n", "VO")]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    o:Click += delegate (s AS OBJECT, e AS System.EventArgs) {\n        ? s\n    }\n    RETURN\n", "VO")]
        [InlineData("FUNCTION F(o AS OBJECT) AS VOID\n    o:ContinueWith(delegate (t AS OBJECT) {\n        ? t\n    })\n    RETURN\n", "VO")]
        [InlineData("FUNCTION F() AS System.EventHandler\n    RETURN System.EventHandler{ delegate (s AS OBJECT, e AS System.EventArgs) { System.Console.WriteLine(s) } }\n", "VO")]
        [InlineData("FUNCTION F() AS VOID\n    LOCAL h AS System.EventHandler\n    h := delegate (sender AS OBJECT, e AS System.EventArgs) { System.Console.WriteLine(sender) }\n    RETURN\n", "Core")]
        // a tuple type with named elements inside default(...)
        [InlineData("FUNCTION F() AS VOID\n    LOCAL t AS OBJECT\n    t := default(tuple(A AS INT, B AS STRING))\n    RETURN\n", "VO")]
        [InlineData("FUNCTION F(t AS OBJECT) AS VOID\n    IF t:Equals(default(tuple(A AS INT, B AS STRING)))\n        ? 1\n    ENDIF\n    RETURN\n", "VO")]
        // a field named like a modifier keyword
        [InlineData("CLASS Foo\n    PUBLIC STATIC INITONLY abstract := 1 AS INT\nEND CLASS\n", "VO")]
        [InlineData("CLASS Foo\n    PUBLIC STATIC INITONLY abstract := 1 AS INT\nEND CLASS\n", "Core")]
        public void ExternalCodeBaseSplits_AgreeWithAntlr(string source, string dialect)
        {
            var result = XsOracle.Check(source, "", dialect);
            Assert.Equal(OracleVerdict.Ok, result.Antlr);
            Assert.True(result.New == OracleVerdict.Ok, "new parser: " + result.NewFirstDiagnostic);
            var file = XsIdeAdapter.Build(source, "f.prg", new IdeOptions { Dialect = dialect, Blocks = true, Locals = true });
            Assert.True(string.IsNullOrEmpty(file.Crash), file.Crash);
            Assert.True(file.Unsupported.Count == 0, string.Join(", ", file.Unsupported.Select(u => u.Construct)));
        }

        /// <summary>The runner calls the oracle from many threads: no shared parser state.</summary>
        [Fact]
        public void Check_IsThreadSafe()
        {
            var sources = new[]
            {
                ("FUNCTION F() AS INT\n    RETURN 1\n", OracleVerdict.Ok),
                ("FUNCTION F() AS INT\n    RETURN 1 +\n", OracleVerdict.Error),
                ("#command SAY <x> => QOut(<x>)\nFUNCTION F() AS VOID\n    SAY 1\n", OracleVerdict.Ok),
            };
            var failures = new System.Collections.Concurrent.ConcurrentBag<string>();
            Parallel.For(0, 96, new ParallelOptions { MaxDegreeOfParallelism = 8 }, i =>
            {
                var (text, expected) = sources[i % sources.Length];
                var result = XsOracle.Check(text, "", "Core");
                if (result.Antlr != expected || result.New != expected)
                {
                    failures.Add(i + ": " + result.Antlr + "/" + result.New);
                }
            });
            Assert.Empty(failures);
        }
    }
}
