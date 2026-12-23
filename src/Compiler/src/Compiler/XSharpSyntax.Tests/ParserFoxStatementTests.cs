//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The FoxPro declaration statements (including <c>m.name</c>): LPARAMETERS (XSharp.g4 foxlparameters),
    /// the FoxPro memvar statement (foxmemvardecl, foxmemvar), the array statements (foxdimvardecl, foxdimvar), the FoxPro file-wide PUBLIC
    /// (filewidevar {IsFox}?) and the M. prefix of varidentifier. Every new path is gated on the FoxPro dialect.
    /// </summary>
    public class ParserFoxStatementTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        /// <summary>FoxPro with the memvar option, as the FoxPro corpus projects set it.</summary>
        private static XSharpParseOptions FoxMemvars => ParserFoxClassTests.FoxOptions;

        /// <summary>FoxPro without the memvar option.</summary>
        private static readonly XSharpParseOptions FoxNoMemvars = XSharpParseOptions.Default.WithXSharpSpecificOptions(
            new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.FoxPro });

        private static readonly string[] MemvarValues = { "dialect:FoxPro", "memvar+" };
        private static readonly string[] NoMemvarValues = { "dialect:FoxPro" };

        private static List<StatementSyntax> Body(XsSyntaxTree tree)
            => Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.ToList();

        private static (Ide.OracleVerdict Antlr, Ide.OracleVerdict New) Oracle(string src, bool memvars)
        {
            var result = Ide.XsOracle.Check(src, "", "FoxPro", memvars ? MemvarValues : NoMemvarValues);
            return (result.Antlr, result.New);
        }

        private static readonly (Ide.OracleVerdict, Ide.OracleVerdict) BothOk = (Ide.OracleVerdict.Ok, Ide.OracleVerdict.Ok);
        private static readonly (Ide.OracleVerdict, Ide.OracleVerdict) BothError = (Ide.OracleVerdict.Error, Ide.OracleVerdict.Error);

        private static string Name(FoxMemvarSyntax v) => (v.AmpToken.Kind() == XsSyntaxKind.AMP ? "&" : "") + (v.MKeyword.Kind() == XsSyntaxKind.FOX_M ? "m." : "")
            + v.Identifier.Text + (v.Initializer != null ? " = " + TreeDump.Shape(v.Initializer) : "") + (v.TypeDecl != null ? " AS " + v.TypeDecl.Type
                + (v.TypeDecl.OfKeyword.Kind() == XsSyntaxKind.OF ? " OF " + v.TypeDecl.ClassLib.Text : "") : "");

        private static string Name(FoxDimVarSyntax v) => (v.AmpToken.Kind() == XsSyntaxKind.AMP ? "&" : "") + (v.MKeyword.Kind() == XsSyntaxKind.FOX_M ? "m." : "")
            + (v.Identifier.Kind() != XsSyntaxKind.None ? v.Identifier.Text : "expr:" + v.Expression) + v.OpenToken.Text + v.Dimensions.Count + v.CloseToken.Text
            + (v.TypeDecl != null ? " AS " + v.TypeDecl.Type : "");

        /// <summary>LPARAMETERS with an AS type and an OF class library, in both modes and with and without the memvar option (it needs none).</summary>
        [Fact]
        public void FoxLParameters_WithTypes()
        {
            const string src = "FUNCTION F\r\n   LPARAMETERS a AS STRING OF lib, b\r\n   LPARAMETERS m.c\r\n   RETURN a\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var body = Body(tree);
                    var lparameters = Assert.IsType<FoxLParametersStatementSyntax>(body[0]);
                    Assert.Equal(XsSyntaxKind.FoxLParametersStatement, lparameters.Kind());
                    Assert.Equal(XsSyntaxKind.LPARAMETERS, lparameters.Keyword.Kind());
                    Assert.Equal(new[] { "a AS STRING OF lib", "b" }, lparameters.Parameters.Select(Name));
                    Assert.Equal(XsSyntaxKind.AS, lparameters.Parameters[0].TypeDecl!.AsKeyword.Kind());
                    Assert.Equal(XsSyntaxKind.EOS, lparameters.Eos.Kind());
                    Assert.Equal(new[] { "m.c" }, Assert.IsType<FoxLParametersStatementSyntax>(body[1]).Parameters.Select(Name));
                }
            }
            Assert.Equal(BothOk, Oracle(src, memvars: true));
            Assert.Equal(BothOk, Oracle(src, memvars: false));
        }

        /// <summary>
        /// With the memvar option PRIVATE, PUBLIC, PARAMETERS and MEMVAR are FoxPro memvar statements (foxmemvar: '&amp;', the
        /// M. prefix, an initializer and an AS type), and PUBLIC name(dims) an array statement. Without it the lines parse as ANTLR parses them:
        /// the same nodes, which a Compiler mode parse reports (ANTLR has no foxmemvardecl then), while the array statement needs no option.
        /// </summary>
        [Fact]
        public void FoxMemvar_OptionOnAndOff()
        {
            const string src = "FUNCTION F\r\n   PRIVATE x, y = 1, z AS INT, m.w\r\n   PUBLIC &cName, g := 2 AS STRING OF lib\r\n   PARAMETERS a, b\r\n"
                + "   MEMVAR mv\r\n   PUBLIC aValues(3,3)\r\n   RETURN x\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var body = Body(tree);
                Assert.Equal(new[]
                {
                    XsSyntaxKind.FoxMemvarDeclarationStatement, XsSyntaxKind.FoxMemvarDeclarationStatement, XsSyntaxKind.FoxMemvarDeclarationStatement,
                    XsSyntaxKind.FoxMemvarDeclarationStatement, XsSyntaxKind.FoxDimensionStatement, XsSyntaxKind.ReturnStatement,
                }, body.Select(s => s.Kind()));
                var memvars = body.Take(4).Cast<FoxMemvarDeclarationStatementSyntax>().ToList();
                Assert.Equal(new[] { "PRIVATE", "PUBLIC", "PARAMETERS", "MEMVAR" }, memvars.Select(s => s.Keyword.Text));
                Assert.Equal(new[] { "x", "y = Literal", "z AS INT", "m.w" }, memvars[0].Variables.Select(Name));
                Assert.Equal(new[] { "&cName", "g = Literal AS STRING OF lib" }, memvars[1].Variables.Select(Name));
                Assert.Equal(XsSyntaxKind.ASSIGN_OP, memvars[1].Variables[1].AssignToken.Kind());
                Assert.Equal(new[] { "a", "b" }, memvars[2].Variables.Select(Name));
                Assert.Equal(new[] { "mv" }, memvars[3].Variables.Select(Name));
                var array = Assert.IsType<FoxDimensionStatementSyntax>(body[4]);
                Assert.Equal(XsSyntaxKind.PUBLIC, array.Keyword.Kind());
                Assert.Equal(XsSyntaxKind.None, array.ArrayKeyword.Kind());
                Assert.Equal(new[] { "aValues(2)" }, array.Variables.Select(Name));
            }
            Assert.Equal(BothOk, Oracle(src, memvars: true));

            // without memvars: the same nodes; Ide mode reports nothing, Compiler mode the memvar keywords (ANTLR: an error)
            var ide = Parse(src, FoxNoMemvars, XsParseMode.Ide);
            Assert.Empty(ide.GetParseDiagnostics());
            Assert.Equal(4, Body(ide).OfType<FoxMemvarDeclarationStatementSyntax>().Count());
            Assert.IsType<FoxDimensionStatementSyntax>(Body(ide)[4]);
            Assert.NotEmpty(Parse(src, FoxNoMemvars, XsParseMode.Compiler).GetParseDiagnostics());
            Assert.Equal(BothError, Oracle(src, memvars: false));
            const string arrayOnly = "FUNCTION F\r\n   PUBLIC aValues(3,3)\r\n   RETURN 1\r\n";
            Assert.Equal(BothOk, Oracle(arrayOnly, memvars: false));
            Assert.Empty(Parse(arrayOnly, FoxNoMemvars, XsParseMode.Compiler).GetParseDiagnostics());

            // the other dialects keep their memvar node
            Assert.IsType<MemvarDeclarationStatementSyntax>(Body(Parse("FUNCTION F\r\nPRIVATE x\r\nRETURN\r\n", TestParser.VOMemvars)).First());
        }

        /// <summary>
        /// The array statements: DIMENSION and DECLARE with parentheses or brackets and an AS type, PUBLIC ARRAY, LOCAL ARRAY, DIMENSION of a
        /// member (the expression form of foxdimvar) and of a macro name. DECLARE with a type in front of the name (the DLL form) is no
        /// array statement.
        /// </summary>
        [Fact]
        public void FoxDimension_FourForms()
        {
            const string src = "FUNCTION F\r\n   DIMENSION a(3,3) AS INT\r\n   DECLARE b[2]\r\n   PUBLIC ARRAY c(4)\r\n   LOCAL ARRAY d(5), d2[1]\r\n"
                + "   DIMENSION this.aRows(10)\r\n   DIMENSION &cName(4), e[2,3], m.f(1)\r\n   RETURN a\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var body = Body(tree);
                    var arrays = body.Take(6).Select(s => Assert.IsType<FoxDimensionStatementSyntax>(s)).ToList();
                    Assert.All(arrays, s => Assert.Equal(XsSyntaxKind.FoxDimensionStatement, s.Kind()));
                    Assert.Equal(new[] { "DIMENSION", "DECLARE", "PUBLIC", "LOCAL", "DIMENSION", "DIMENSION" }, arrays.Select(s => s.Keyword.Text));
                    Assert.Equal(new[] { false, false, true, true, false, false }, arrays.Select(s => s.ArrayKeyword.Kind() == XsSyntaxKind.ARRAY));
                    Assert.Equal(new[]
                    {
                        "a(2) AS INT", "b[1]", "c(1)", "d(1)|d2[1]", "expr:this.aRows(1)", "&cName(1)|e[2]|m.f(1)",
                    }, arrays.Select(s => string.Join("|", s.Variables.Select(Name))));
                    Assert.IsType<MemberAccessExpressionSyntax>(arrays[4].Variables[0].Expression);
                    Assert.IsType<ReturnStatementSyntax>(body[6]);
                }
                Assert.Equal(BothOk, Oracle(src, memvars: options.SupportsMemvars));
            }
            // the DLL form is an entity: it ends the function's body
            var dll = Parse("FUNCTION F\r\n   DECLARE INTEGER GetTickCount IN kernel32\r\n   RETURN 1\r\n", FoxMemvars).Root.Members;
            Assert.Empty(Assert.IsType<FunctionDeclarationSyntax>(dll[0]).Body.Statements);
            Assert.IsType<FoxDllDeclarationSyntax>(dll[1]);
        }

        /// <summary>
        /// The FoxPro file-wide PUBLIC (filewidevar {IsFox}? PUBLIC foxmemvar): with an initializer and an AS type, with and without the memvar
        /// option; the other dialects keep FileWideVariableDeclarationSyntax.
        /// </summary>
        [Fact]
        public void FoxFileWidePublic()
        {
            const string src = "PUBLIC gOne, gTwo = 5\r\nPUBLIC gThree AS String\r\nFUNCTION UsesGlobals\r\n   RETURN gOne\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var members = tree.Root.Members;
                    Assert.Equal(new[] { XsSyntaxKind.FoxFileWideVariableDeclaration, XsSyntaxKind.FoxFileWideVariableDeclaration, XsSyntaxKind.FunctionDeclaration },
                        members.Select(m => m.Kind()));
                    var first = Assert.IsType<FoxFileWideVariableDeclarationSyntax>(members[0]);
                    Assert.Equal(XsSyntaxKind.PUBLIC, first.Keyword.Kind());
                    Assert.Equal(new[] { "gOne", "gTwo = Literal" }, first.Variables.Select(Name));
                    Assert.Equal(new[] { "gThree AS String" }, Assert.IsType<FoxFileWideVariableDeclarationSyntax>(members[1]).Variables.Select(Name));
                }
                Assert.Equal(BothOk, Oracle(src, memvars: options.SupportsMemvars));
            }
            var vo = Parse("PUBLIC gOne\r\nFUNCTION F\r\nRETURN gOne\r\n", TestParser.VOMemvars);
            Assert.IsType<FileWideVariableDeclarationSyntax>(vo.Root.Members[0]);
        }

        /// <summary>
        /// The M. prefix (XSharp.g4 varidentifier, FOX_M DOT): in expressions M is a name (keywordsoft), so m.x is a member access; in front of
        /// a declared name (LOCAL, FOR EACH, CATCH TO, PRIVATE) it is the declarator's MKeyword and MDotToken.
        /// </summary>
        [Fact]
        public void FoxMDotName()
        {
            const string src = "FUNCTION F\r\n   m.x = m.y + 1\r\n   LOCAL m.k, M.k2 := 1\r\n   FOR EACH m.e IN aList\r\n   NEXT\r\n   TRY\r\n"
                + "   CATCH TO m.ex\r\n   END TRY\r\n   PRIVATE M.pv\r\n   RETURN m.x\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var body = Body(tree);
                Assert.Equal(new[]
                {
                    XsSyntaxKind.ExpressionStatement, XsSyntaxKind.LocalDeclarationStatement, XsSyntaxKind.ForeachStatement, XsSyntaxKind.TryStatement,
                    XsSyntaxKind.FoxMemvarDeclarationStatement, XsSyntaxKind.ReturnStatement,
                }, body.Select(s => s.Kind()));
                // '=' on a statement line is the binary operator, as for every name (the compiler makes the assignment of it)
                Assert.Equal("Binary(=)[MemberAccess(.)[Name, Name], Binary(+)[MemberAccess(.)[Name, Name], Literal]]",
                    TreeDump.Shape(Assert.IsType<ExpressionStatementSyntax>(body[0]).Expressions.Single()));
                var local = Assert.IsType<LocalDeclarationStatementSyntax>(body[1]);
                Assert.Equal(new[] { "m.k", "M.k2" }, local.Declarators.Select(d => d.MKeyword.Text + d.MDotToken.Text + d.Identifier.Text));
                Assert.Equal(XsSyntaxKind.FOX_M, local.Declarators[0].MKeyword.Kind());
                var each = Assert.IsType<ForeachStatementSyntax>(body[2]);
                Assert.Equal(("m", ".", "e"), (each.MKeyword.Text, each.MDotToken.Text, each.Identifier.Text));
                var catchClause = Assert.IsType<TryStatementSyntax>(body[3]).Catches.Single();
                Assert.Equal(("m", ".", "ex"), (catchClause.MKeyword.Text, catchClause.MDotToken.Text, catchClause.Identifier.Text));
                Assert.Equal(new[] { "m.pv" }, Assert.IsType<FoxMemvarDeclarationStatementSyntax>(body[4]).Variables.Select(Name));
            }
            Assert.Equal(BothOk, Oracle(src, memvars: true));
            // a LOCAL in Core keeps its tree: M is no keyword there
            var core = Assert.IsType<LocalDeclarationStatementSyntax>(Body(Parse("FUNCTION F\r\nLOCAL m\r\nRETURN\r\n")).First());
            Assert.Equal(XsSyntaxKind.None, core.Declarators[0].MKeyword.Kind());
            Assert.Equal("m", core.Declarators[0].Identifier.Text);
        }

        /// <summary>
        /// With the memvar option a typed PRIVATE / PUBLIC line in the body of a FoxPro class method is the FoxPro
        /// memvar statement (foxmemvar takes the AS type), so it stays in the body, as in ANTLR; without the option it still ends the body.
        /// </summary>
        [Fact]
        public void FoxMethodBody_TypedMemvarStaysInBody()
        {
            const string src = "DEFINE CLASS Foo AS Custom\r\n   PROCEDURE Run\r\n      PRIVATE x AS INT\r\n      PUBLIC ARRAY aP(2)\r\n      LOCAL k\r\nENDDEFINE\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var method = Assert.IsType<FoxMethodSyntax>(Assert.IsType<FoxClassDeclarationSyntax>(tree.Root.Members.Single()).Members.Single());
                Assert.Equal(new[] { XsSyntaxKind.FoxMemvarDeclarationStatement, XsSyntaxKind.FoxDimensionStatement, XsSyntaxKind.LocalDeclarationStatement },
                    method.Body.Statements.Select(s => s.Kind()));
            }
            Assert.Equal(BothOk, Oracle(src, memvars: true));
            // Without the option the new tree agrees with ANTLR's error too: PRIVATE x AS INT ends the method body
            // (ANTLR has no memvar statement then and reads a class variable line)
            Assert.Equal(BothError, Oracle(src, memvars: false));
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxNoMemvars, mode);
                var members = Assert.IsType<FoxClassDeclarationSyntax>(tree.Root.Members.Single()).Members;
                var method = Assert.IsType<FoxMethodSyntax>(members[0]);
                Assert.Empty(method.Body.Statements);
                Assert.True(members.Count > 1);
            }
        }

        /// <summary>A bare <c>m</c> (no '.' behind it) is a name in FoxPro, declared, assigned and printed.</summary>
        [Fact]
        public void FoxBareM_IsAName()
        {
            const string src = "FUNCTION F\r\n   LOCAL m\r\n   m := 1\r\n   ? m\r\n   RETURN m\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var body = Body(tree);
                Assert.Equal(new[] { XsSyntaxKind.LocalDeclarationStatement, XsSyntaxKind.ExpressionStatement, XsSyntaxKind.QoutStatement, XsSyntaxKind.ReturnStatement },
                    body.Select(s => s.Kind()));
                var local = Assert.IsType<LocalDeclarationStatementSyntax>(body[0]).Declarators.Single();
                Assert.Equal(XsSyntaxKind.None, local.MKeyword.Kind());
                Assert.Equal("m", local.Identifier.Text);
                Assert.Equal("Assignment[Name, Literal]", TreeDump.Shape(Assert.IsType<ExpressionStatementSyntax>(body[1]).Expressions.Single()));
            }
            Assert.Equal(BothOk, Oracle(src, memvars: true));
        }

        /// <summary>
        /// The FoxPro dims in parentheses belong to LOCAL only (localvar {IsFox}?); XSharp.g4 impliedvar has none, so
        /// VAR and LOCAL IMPLIED do not take them (a call stays the initializer's start, ANTLR rejects the line). The M. prefix is read behind
        /// VAR, IMPLIED and behind CONST / DIM of a LOCAL (localvar: [CONST] [DIM] varidentifier).
        /// </summary>
        [Fact]
        public void FoxImpliedAndModifiedLocals_MPrefixWithoutDims()
        {
            const string src = "FUNCTION F\r\n   VAR m.v := 1\r\n   LOCAL IMPLIED M.w := 2\r\n   LOCAL CONST m.c := 3, DIM m.d[2]\r\n   RETURN m.v\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var body = Body(tree);
                var names = body.Take(3).Select(s => string.Join("|", Assert.IsType<LocalDeclarationStatementSyntax>(s).Declarators
                    .Select(d => d.MKeyword.Text + d.MDotToken.Text + d.Identifier.Text))).ToList();
                Assert.Equal(new[] { "m.v", "M.w", "m.c|m.d" }, names);
            }
            Assert.Equal(BothOk, Oracle(src, memvars: true));

            // VAR / IMPLIED take no (dims): the declarator has no brackets, the line has an error, as in ANTLR
            const string dims = "FUNCTION F\r\n   VAR v(2) := 1\r\n   RETURN v\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(dims, FoxMemvars, mode);
                var declarator = Assert.IsType<LocalDeclarationStatementSyntax>(Body(tree)[0]).Declarators[0];
                Assert.Equal(XsSyntaxKind.None, declarator.OpenBracketToken.Kind());
                Assert.NotEmpty(tree.GetParseDiagnostics());
            }
            Assert.Equal(BothError, Oracle(dims, memvars: true));
        }

        // ---- The other FoxPro statements and DECLARE ... IN dll ----

        /// <summary>The '=' statement (XSharp.g4 #foxexpressionStmt): '=' and one expression, in both modes, with and without the memvar option.</summary>
        [Fact]
        public void FoxExpressionStatement()
        {
            const string src = "FUNCTION F\r\n   = Foo(1)\r\n   = nValue + 1\r\n   = SomeObj.Method(2)\r\n   RETURN 1\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var body = Body(tree);
                    var statements = body.Take(3).Select(s => Assert.IsType<FoxExpressionStatementSyntax>(s)).ToList();
                    Assert.All(statements, s => Assert.Equal(XsSyntaxKind.FoxExpressionStatement, s.Kind()));
                    Assert.All(statements, s => Assert.Equal(XsSyntaxKind.EQ, s.EqualsToken.Kind()));
                    Assert.All(statements, s => Assert.Equal(XsSyntaxKind.EOS, s.Eos.Kind()));
                    Assert.Equal(new[] { "Invocation[Name, Args(1)]", "Binary(+)[Name, Literal]", "Invocation[MemberAccess(.)[Name, Name], Args(1)]" },
                        statements.Select(s => TreeDump.Shape(s.Expression)));
                    Assert.IsType<ReturnStatementSyntax>(body[3]);
                }
                Assert.Equal(BothOk, Oracle(src, memvars: options.SupportsMemvars));
            }
            // Core keeps its reading of the line
            Assert.IsNotType<FoxExpressionStatementSyntax>(Body(Parse("FUNCTION F\r\n= Foo(1)\r\nRETURN 1\r\n")).First());
        }

        /// <summary>The text output lines (XSharp.g4 #foxtextoutStmt): '\' and '\\' with the rest of the line as one TEXT_STRING_CONST.</summary>
        [Fact]
        public void FoxTextOut_BothForms()
        {
            const string src = "FUNCTION F\r\n\\Line of text\r\n   \\\\Today is: << Today() >>\r\n\\\r\n   RETURN 1\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var body = Body(tree);
                var lines = body.Take(3).Select(s => Assert.IsType<FoxTextOutStatementSyntax>(s)).ToList();
                Assert.All(lines, s => Assert.Equal(XsSyntaxKind.FoxTextOutStatement, s.Kind()));
                Assert.Equal(new[] { XsSyntaxKind.BACKSLASH, XsSyntaxKind.BACKBACKSLASH, XsSyntaxKind.BACKSLASH }, lines.Select(s => s.BackslashToken.Kind()));
                Assert.Equal(XsSyntaxKind.TEXT_STRING_CONST, lines[0].Text.Kind());
                Assert.Equal(new[] { "Line of text", "Today is: << Today() >>" }, lines.Take(2).Select(s => s.Text.Text));
                Assert.Equal(XsSyntaxKind.EOS, lines[1].Eos.Kind());
                Assert.IsType<ReturnStatementSyntax>(body[3]);
            }
            Assert.Equal(BothOk, Oracle(src, memvars: true));
        }

        /// <summary>
        /// A '\' line in VO and Core code keeps its old reading (the FoxPro text output is gated on the dialect;
        /// the lexer makes no TEXT_STRING_CONST there): no FoxTextOutStatement, the line is the statement it was before the FoxPro text output.
        /// </summary>
        [Fact]
        public void BackslashLine_OtherDialects_KeepsOldReading()
        {
            const string src = "FUNCTION F\r\n\\Line of text\r\nRETURN 1\r\n";
            foreach (var options in new[] { TestParser.VO, XSharpParseOptions.Default })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    var body = Body(tree);
                    Assert.DoesNotContain(body, s => s is FoxTextOutStatementSyntax);
                    // Ide mode: the unknown command line; Compiler mode: an expression statement with a syntax error (as ANTLR, no rule for '\')
                    Assert.Equal(mode == XsParseMode.Ide ? "UdcStatement,ReturnStatement" : "ExpressionStatement,ReturnStatement",
                        string.Join(",", body.Select(s => s.Kind())));
                    Assert.Equal(mode == XsParseMode.Ide ? "XS9002" : "XS1003", tree.GetParseDiagnostics().First().Id);
                }
            }
        }

        /// <summary>
        /// The DO statement (XSharp.g4 #doStmt, unguarded): DO name, DO name WITH arguments, DO &amp;macro [WITH ...] and DO m.name, in every dialect
        /// and both modes. In Ide mode a DO line of another shape (DO FORM ... NAME ..., a command of a user header) stays the opaque line it was.
        /// </summary>
        [Fact]
        public void DoStatement_WithArgsAndMacro()
        {
            const string src = "FUNCTION F\r\n   DO MyProg\r\n   DO MyProg WITH 1, \"two\"\r\n   DO &cName\r\n   DO &cName WITH x\r\n   DO m.prog WITH y\r\n   RETURN 1\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var body = Body(tree);
                var statements = body.Take(5).Select(s => Assert.IsType<DoStatementSyntax>(s)).ToList();
                Assert.All(statements, s => Assert.Equal(XsSyntaxKind.DoStatement, s.Kind()));
                Assert.Equal(new[] { "MyProg/0", "MyProg/2", "&cName/0", "&cName/1", "m.prog/1" }, statements.Select(s =>
                    s.AmpToken.Text + s.MKeyword.Text + s.MDotToken.Text + s.Identifier.Text + "/" + s.Arguments.Count));
                Assert.Equal(new[] { false, true, false, true, true }, statements.Select(s => s.WithKeyword.Kind() == XsSyntaxKind.WITH));
                Assert.Equal("Literal", TreeDump.Shape(statements[1].Arguments[1]));
                Assert.IsType<ReturnStatementSyntax>(body[5]);
            }
            Assert.Equal(BothOk, Oracle(src, memvars: true));

            // every dialect: the grammar has no guard
            const string core = "FUNCTION F\r\n   DO Proc WITH a, b\r\n   RETURN 1\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(core, null, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                Assert.Equal(2, Assert.IsType<DoStatementSyntax>(Body(tree)[0]).Arguments.Count);
            }

            // Ide mode: another shape stays opaque, without a diagnostic (today's reading)
            var form = Parse("FUNCTION F\r\n   DO FORM frmMain NAME oForm LINKED\r\n   RETURN 1\r\n", FoxMemvars);
            Assert.Empty(form.GetParseDiagnostics());
            Assert.IsType<UdcStatementSyntax>(Body(form)[0]);
        }

        /// <summary>
        /// DECLARE [type] name IN dll[.ext] [AS alias] params (XSharp.g4 entity {IsFox}? foxdll, foxdllparam): an entity at file level, in both
        /// modes and with and without the memvar option. A DLL line behind a function without its END line ends the function's body, as in
        /// ANTLR (foxdll is no statement). The other dialects keep their skipped entity.
        /// </summary>
        [Fact]
        public void FoxDll_AllClauses()
        {
            const string src = "DECLARE INTEGER GetTickCount IN kernel32\r\nDECLARE Sleep IN win32api AS Wait INTEGER\r\n"
                + "DECLARE STRING GetEnv IN mylib.dll STRING @cName, INTEGER nSize\r\nFUNCTION F\r\n   RETURN 1\r\n"
                + "DECLARE INTEGER GetLastError IN kernel32\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var members = tree.Root.Members;
                    Assert.Equal(new[]
                    {
                        XsSyntaxKind.FoxDllDeclaration, XsSyntaxKind.FoxDllDeclaration, XsSyntaxKind.FoxDllDeclaration, XsSyntaxKind.FunctionDeclaration,
                        XsSyntaxKind.FoxDllDeclaration,
                    }, members.Select(m => m.Kind()));
                    var dlls = members.OfType<FoxDllDeclarationSyntax>().ToList();
                    Assert.Equal(new[] { "INTEGER GetTickCount IN kernel32", "- Sleep IN win32api AS Wait", "STRING GetEnv IN mylib.dll", "INTEGER GetLastError IN kernel32" },
                        dlls.Select(d => (d.ReturnType?.ToString() ?? "-") + " " + d.Identifier.Text + " " + d.InKeyword.Text + " " + d.DllName.Text
                            + d.ExtensionDot.Text + d.Extension.Text + (d.Alias.Kind() != XsSyntaxKind.None ? " " + d.AsKeyword.Text + " " + d.Alias.Text : "")));
                    Assert.Equal(XsSyntaxKind.DECLARE, dlls[0].DeclareKeyword.Kind());
                    Assert.Empty(dlls[0].Parameters);
                    Assert.Equal(new[] { "INTEGER" }, dlls[1].Parameters.Select(p => p.Type.ToString() + p.AddressToken.Text + p.Identifier.Text));
                    Assert.Equal(new[] { "STRING@cName", "INTEGERnSize" }, dlls[2].Parameters.Select(p => p.Type.ToString() + p.AddressToken.Text + p.Identifier.Text));
                    Assert.Equal(XsSyntaxKind.FoxDllParameter, dlls[2].Parameters[0].Kind());
                    Assert.Equal(XsSyntaxKind.ADDROF, dlls[2].Parameters[0].AddressToken.Kind());
                    Assert.Single(Assert.IsType<FunctionDeclarationSyntax>(members[3]).Body.Statements);
                }
                Assert.Equal(BothOk, Oracle(src, memvars: options.SupportsMemvars));
            }
            // the other dialects: a skipped entity, as before
            Assert.Equal(XsSyntaxKind.SkippedEntity, Parse("DECLARE INTEGER GetTickCount IN kernel32\r\n").Root.Members[0].Kind());
        }

        /// <summary>
        /// DECLARE ... IN dll inside a method of a FoxPro class is invalid code (ANTLR reports
        /// 'ENDDEFINE' expected: foxdll is an entity). Both modes end the method and the class at the DLL line, as ANTLR; the rest of the
        /// body, its ENDPROC and the ENDDEFINE are skipped entities, the next method a file-level procedure. XsParser keeps the line as a
        /// statement of the method (the class goes on): this pins the recovery shape.
        /// </summary>
        [Fact]
        public void FoxDll_InsideFoxMethod_EndsTheClass()
        {
            const string src = "DEFINE CLASS Foo AS Custom\r\n   PROCEDURE Bar\r\n      DECLARE INTEGER GetTickCount IN kernel32\r\n      x = 1\r\n"
                + "   ENDPROC\r\n   PROCEDURE Baz\r\n   ENDPROC\r\nENDDEFINE\r\nFUNCTION Last\r\nRETURN 1\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxMemvars, mode);
                Assert.NotEmpty(tree.GetParseDiagnostics());
                var members = tree.Root.Members;
                Assert.Equal(new[]
                {
                    XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.FoxDllDeclaration, XsSyntaxKind.SkippedEntity, XsSyntaxKind.SkippedEntity,
                    XsSyntaxKind.ProcedureDeclaration, XsSyntaxKind.SkippedEntity, XsSyntaxKind.FunctionDeclaration,
                }, members.Select(m => m.Kind()));
                var method = Assert.IsType<FoxMethodSyntax>(Assert.IsType<FoxClassDeclarationSyntax>(members[0]).Members.Single());
                Assert.Equal("Bar", method.Identifier.Text);
            }
            Assert.Equal(BothError, Oracle(src, memvars: true));
        }

        /// <summary>The expression of an expression statement or the value of a RETURN.</summary>
        private static string ShapeOf(StatementSyntax statement) => TreeDump.Shape(statement switch
        {
            ExpressionStatementSyntax e => e.Expressions.Single(),
            ReturnStatementSyntax r => r.Expression,
            _ => null,
        });

        /// <summary>
        /// R682: the FoxPro word operators AND, OR and NOT as names (XSharp.g4 keywordsoft: FOX_AND, FOX_OR, FOX_NOT): a function named Not,
        /// locals named and/or/not, assignments to them, and NOT as a name behind the prefix NOT. NOT is a name where no operand follows it.
        /// </summary>
        [Fact]
        public void FoxWordOperators_AsNames()
        {
            const string src = "Function Not(a,b,c)\r\n\tlocal and , or, not\r\n\tand := a and b and c\r\n\tor  := a or b or c \r\n"
                + "\tnot := a or b and not c\r\n\tRETURN and and or and not not\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
                    Assert.Equal("Not", function.Identifier.Text);
                    var body = function.Body.Statements.ToList();
                    Assert.Equal(new[] { "and", "or", "not" }, Assert.IsType<LocalDeclarationStatementSyntax>(body[0]).Declarators.Select(d => d.Identifier.Text));
                    Assert.Equal("Assignment[Name, Binary(and)[Binary(and)[Name, Name], Name]]", ShapeOf(body[1]));
                    Assert.Equal("Assignment[Name, Binary(or)[Binary(or)[Name, Name], Name]]", ShapeOf(body[2]));
                    Assert.Equal("Assignment[Name, Binary(or)[Name, Binary(and)[Name, Unary(not)[Name]]]]", ShapeOf(body[3]));
                    Assert.Equal("Binary(and)[Binary(and)[Name, Name], Unary(not)[Name]]", ShapeOf(body[4]));
                }
                Assert.Equal(BothOk, Oracle(src, memvars: options.SupportsMemvars));
            }
            // the prefix NOT keeps its operand, also in front of a name, a call and a parenthesis. Behind a parenthesis AND / OR / XOR
            // are binary operators, also when followed by '(' (CanFollowCast rejects the FoxPro word operators)
            const string operators = "FUNCTION F\r\nx := not a\r\nx := not F(1)\r\nx := not (b)\r\nx := (a) and (b)\r\nx := (a) or b\r\nx := (a) xor (b)\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(operators, FoxNoMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                Assert.Equal(new[]
                {
                    "Assignment[Name, Unary(not)[Name]]", "Assignment[Name, Unary(not)[Invocation[Name, Args(1)]]]", "Assignment[Name, Unary(not)[Paren[Name]]]",
                    "Assignment[Name, Binary(and)[Paren[Name], Paren[Name]]]", "Assignment[Name, Binary(or)[Paren[Name], Name]]",
                    "Assignment[Name, Binary(xor)[Paren[Name], Paren[Name]]]",
                }, Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.Select(ShapeOf));
            }
            Assert.Equal(BothOk, Oracle(operators, memvars: false));
        }

        /// <summary>
        /// The FoxPro soft keywords (XSharp.g4 keywordsoft) as names: locals named HELPSTRING, THIS_ACCESS,
        /// EXCLUDE, NOINIT, OLEPUBLIC, AND, OR and THEN, assigned and read, in both modes, with and without memvars, checked with the oracle.
        /// </summary>
        [Fact]
        public void FoxSoftKeywords_AsNames()
        {
            const string src = "FUNCTION F\r\n\tLOCAL helpstring, this_access, exclude, noinit, olepublic, and, or, then\r\n\thelpstring := 1\r\n"
                + "\tthis_access := helpstring\r\n\texclude := this_access\r\n\tnoinit := exclude\r\n\tolepublic := noinit\r\n\tand := olepublic\r\n"
                + "\tor := and\r\n\tthen := or\r\n\tRETURN then\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.ToList();
                    Assert.Equal(new[] { "helpstring", "this_access", "exclude", "noinit", "olepublic", "and", "or", "then" },
                        Assert.IsType<LocalDeclarationStatementSyntax>(body[0]).Declarators.Select(d => d.Identifier.Text));
                    Assert.All(body.Skip(1).Take(8), s => Assert.Equal("Assignment[Name, " + (s == body[1] ? "Literal" : "Name") + "]", ShapeOf(s)));
                    Assert.Equal("Name", ShapeOf(body[9]));
                }
                Assert.Equal(BothOk, Oracle(src, memvars: options.SupportsMemvars));
            }
        }

        /// <summary>
        /// <c>IF (x) THEN</c> and <c>ELSEIF (y) THEN</c> in FoxPro are an IF / ELSEIF whose condition is a cast of the name
        /// THEN to the type x (THEN is a soft keyword, XSharp.g4 keywordsoft): the ANTLR tree in SLL and in LL mode (probe of the
        /// reviewer's antlrtree script: condBlock (expression ( datatype x ) (expression ... keywordsoft THEN))).
        /// <c>IF (a) AND (b)</c> / <c>x := (a) AND (b)</c> are the operator AND. Pinned with the oracle.
        /// </summary>
        [Fact]
        public void FoxThenBehindParenthesis_IsCast_AndIsOperator()
        {
            const string src = "FUNCTION F\r\nIF (x) THEN\r\n? 1\r\nELSEIF (y) THEN\r\n? 2\r\nENDIF\r\nIF (a) AND (b)\r\nENDIF\r\nx := (a) AND (b)\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.ToList();
                    Assert.Equal(3, body.Count);
                    var first = Assert.IsType<IfStatementSyntax>(body[0]);
                    Assert.Equal("Cast[Id(x), Name]", TreeDump.Shape(first.Condition));
                    Assert.Equal(XsSyntaxKind.None, first.ThenKeyword.Kind());
                    var elseIf = Assert.Single(first.ElseIfClauses);
                    Assert.Equal("Cast[Id(y), Name]", TreeDump.Shape(elseIf.Condition));
                    Assert.Equal("THEN", Assert.IsType<NameExpressionSyntax>(Assert.IsType<CastExpressionSyntax>(elseIf.Condition).Expression).Identifier.Text);
                    Assert.Equal("Binary(AND)[Paren[Name], Paren[Name]]", TreeDump.Shape(Assert.IsType<IfStatementSyntax>(body[1]).Condition));
                    Assert.Equal("Assignment[Name, Binary(AND)[Paren[Name], Paren[Name]]]", ShapeOf(body[2]));
                }
                Assert.Equal(BothOk, Oracle(src, memvars: options.SupportsMemvars));
            }
        }

        /// <summary>
        /// R682 in the other dialects: AND and OR are no keywords there (the lexer makes them names) and a NOT at the end of a LOCAL
        /// line is a name already (the lexer); the FoxPro path does not touch them.
        /// </summary>
        [Fact]
        public void WordOperators_OtherDialects_Unchanged()
        {
            foreach (var options in new[] { XSharpParseOptions.Default, TestParser.VO })
            {
                Assert.Empty(Parse("FUNCTION F\r\nlocal and, or\r\nand := 1\r\nRETURN and\r\n", options).GetParseDiagnostics());
                Assert.Empty(Parse("FUNCTION F\r\nlocal not\r\nRETURN 1\r\n", options).GetParseDiagnostics());
            }
        }

        /// <summary>
        /// CAST(expr AS type) (XSharp.g4 primary #foxCastExpression): the parts of the node in both modes. Without the AS, CAST is a
        /// name (keywordsoft). In the other dialects the lexer makes it a name, and the AS is an error.
        /// </summary>
        [Fact]
        public void FoxCast_Shapes()
        {
            const string src = "FUNCTION F\r\nx := CAST(a AS N(10, 2) NOT NULL)\r\nx := cast(a as (cType))\r\nx := CAST(CAST(a AS C(5) NULL) AS INT)\r\n"
                + "x := Cast(a, b)\r\nx := Cast(a)\r\ncast := 1\r\nx := o.Cast\r\nx := CAST({||\r\nRETURN 1\r\n} AS C)\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxNoMemvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                Assert.Equal(src, tree.Root.ToFullString());
                var body = Body(tree);
                Assert.Equal(new[]
                {
                    "Assignment[Name, FoxCast[Name AS N, Literal, Literal NOT NULL]]",
                    "Assignment[Name, FoxCast[Name AS (Name)]]",
                    "Assignment[Name, FoxCast[FoxCast[Name AS C, Literal NULL] AS INT]]",
                    "Assignment[Name, Invocation[Name, Args(2)]]",
                    "Assignment[Name, Invocation[Name, Args(1)]]",
                    "Assignment[Name, Literal]",
                    "Assignment[Name, MemberAccess(.)[Name, Name]]",
                }, body.Take(7).Select(ShapeOf));
                var value = Assert.IsType<AssignmentExpressionSyntax>(Assert.IsType<ExpressionStatementSyntax>(body[7]).Expressions.Single()).Right;
                Assert.IsType<CodeblockExpressionSyntax>(Assert.IsType<FoxCastExpressionSyntax>(value).Expression);
            }
            Assert.Equal(BothOk, Oracle(src, memvars: false));
            Assert.NotEmpty(Parse("FUNCTION F\r\nx := CAST(a AS C)\r\n", XSharpParseOptions.Default, XsParseMode.Compiler).GetParseDiagnostics());
        }

        /// <summary>A CAST that is not closed ends at its line: the next statement and the next function stay as they are.</summary>
        [Theory]
        [InlineData("x := CAST(a AS")]
        [InlineData("x := CAST(a AS N(10")]
        [InlineData("x := CAST((a")]
        [InlineData("x := CAST({a")]
        public void FoxCast_NotClosed_NextFunctionStays(string statement)
        {
            var src = "FUNCTION F\r\n" + statement + "\r\nFUNCTION G\r\nx := CAST(b} AS C)\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, FoxNoMemvars, mode);
                Assert.NotEmpty(tree.GetParseDiagnostics());
                Assert.Equal(src, tree.Root.ToFullString());
                Assert.Equal(2, tree.Root.Members.Count);
            }
        }

        /// <summary>
        /// R861, R851, C976: THISFORM (a FoxPro keyword; XSharp.g4 keywordsoft) is a name in an expression, also in front of '.' and ':'
        /// and as the target of a FoxPro '=' assignment line; a class field may be named ThisForm.
        /// </summary>
        [Fact]
        public void FoxThisForm_AsName()
        {
            const string src = "CLASS ComboBox\r\n\tPROTECT ThisForm AS OBJECT\r\n\tMETHOD Click() AS VOID\r\n"
                + "\t\tthisform.Button.Caption = \"test\"\r\n\t\t? thisform.Button.Caption\r\n\t\tx := thisform:s:Length\r\n\t\tSELF:ThisForm := NULL\r\n"
                + "\tEND METHOD\r\nEND CLASS\r\n";
            foreach (var options in new[] { FoxMemvars, FoxNoMemvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                    Assert.Equal(2, type.Members.Count);
                    var body = Assert.IsType<MethodDeclarationSyntax>(type.Members[1]).Body.Statements.ToList();
                    Assert.Equal(4, body.Count);
                    Assert.Equal("Binary(=)[MemberAccess(.)[MemberAccess(.)[Name, Name], Name], Literal]", ShapeOf(body[0]));
                    Assert.Equal("Assignment[Name, MemberAccess(:)[MemberAccess(:)[Name, Name], Name]]", ShapeOf(body[2]));
                }
                Assert.Equal(BothOk, Oracle(src, memvars: options.SupportsMemvars));
            }
        }
    }
}
