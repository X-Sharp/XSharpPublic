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
    /// The memvar statements MEMVAR, PARAMETERS, PRIVATE and PUBLIC (XSharp.g4 statement
    /// #memvardeclStmt, memvardecl) and the FIELD statement (#fieldStmt, fielddecl) under both settings of the memvar option
    /// (XSharpParseOptions.SupportsMemvars, the compiler's HasMemVars). Without memvars a memvar statement is still a node, a
    /// Compiler mode parse adds one diagnostic on its keyword and an Ide mode parse none; inside the body of a type member a
    /// PRIVATE / PUBLIC name line is a class variable that ends the body. With memvars both are statements everywhere.
    /// </summary>
    public class ParserMemvarStatementTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        /// <summary>VO with the memvar option (/memvar): SupportsMemvars.</summary>
        internal static XSharpParseOptions Memvars => TestParser.VOMemvars;

        /// <summary>The dialects without memvars: Core (no memvars at all) and VO without /memvar.</summary>
        private static readonly XSharpParseOptions[] NoMemvars = { XSharpParseOptions.Default, TestParser.VO };

        private static List<StatementSyntax> Body(XsSyntaxTree tree)
            => Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.ToList();

        private const string FormsSource =
            "FUNCTION F() AS VOID\r\n" +
            "MEMVAR a, b\r\n" +
            "PARAMETERS p1, p2\r\n" +
            "PRIVATE x := 1, aArr[3]\r\n" +
            "PUBLIC &cName\r\n" +
            "FIELD f1, f2 IN Customer\r\n" +
            "FIELD f3\r\n" +
            "RETURN\r\n";

        [Fact]
        public void Memvar_Forms()
        {
            Assert.True(Memvars.SupportsMemvars);
            foreach (var mode in Modes)
            {
                var tree = Parse(FormsSource, Memvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var body = Body(tree);
                Assert.Equal(new[]
                {
                    "MEMVAR a, b", "PARAMETERS p1, p2", "PRIVATE x := Literal, aArr[1]", "PUBLIC &cName", "FIELD f1, f2 IN Customer", "FIELD f3",
                    "ReturnStatement",
                }, body.Select(s => TreeDump.Shape(s)));
                Assert.Equal(new[]
                {
                    XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.MemvarDeclarationStatement,
                    XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.FieldStatement, XsSyntaxKind.FieldStatement, XsSyntaxKind.ReturnStatement,
                }, body.Select(s => s.Kind()));

                var memvar = Assert.IsType<MemvarDeclarationStatementSyntax>(body[0]);
                Assert.Equal(XsSyntaxKind.MEMVAR, memvar.Keyword.Kind());
                Assert.Equal(XsSyntaxKind.COMMA, memvar.Variables.GetSeparator(0).Kind());
                Assert.Equal(XsSyntaxKind.EOS, memvar.Eos.Kind());
                Assert.Equal(XsSyntaxKind.PARAMETERS, Assert.IsType<MemvarDeclarationStatementSyntax>(body[1]).Keyword.Kind());
                var priv = Assert.IsType<MemvarDeclarationStatementSyntax>(body[2]);
                Assert.Equal(XsSyntaxKind.PRIVATE, priv.Keyword.Kind());
                Assert.Equal(XsSyntaxKind.ASSIGN_OP, priv.Variables[0].AssignToken.Kind());
                Assert.Equal(XsSyntaxKind.LBRKT, priv.Variables[1].OpenBracketToken.Kind());
                var macro = Assert.IsType<MemvarDeclarationStatementSyntax>(body[3]).Variables.Single();
                Assert.Equal(XsSyntaxKind.AMP, macro.AmpToken.Kind());
                Assert.Equal("cName", macro.Identifier.Text);

                var field = Assert.IsType<FieldStatementSyntax>(body[4]);
                Assert.Equal(XsSyntaxKind.FIELD, field.FieldKeyword.Kind());
                Assert.Equal(new[] { "f1", "f2" }, field.Fields.Select(f => f.Identifier.Text));
                Assert.Equal(XsSyntaxKind.IN, field.InKeyword.Kind());
                Assert.Equal("Customer", field.Alias!.Identifier.Text);
                var plain = Assert.IsType<FieldStatementSyntax>(body[5]);
                Assert.Equal(XsSyntaxKind.None, plain.InKeyword.Kind());
                Assert.Null(plain.Alias);
            }
        }

        /// <summary>Without memvars the same lines are the same nodes; Ide mode reports nothing, Compiler mode one diagnostic per memvar keyword (FIELD none).</summary>
        [Fact]
        public void NoMemvars_Forms_SameNodes()
        {
            var tree = Parse(FormsSource, TestParser.VO, XsParseMode.Ide);
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.Equal(new[] { "MEMVAR", "PARAMETERS", "PRIVATE", "PUBLIC" },
                Body(tree).OfType<MemvarDeclarationStatementSyntax>().Select(s => s.Keyword.Text));
            Assert.Equal(2, Body(tree).OfType<FieldStatementSyntax>().Count());

            // Compiler mode: without memvars the MEMVAR line is no statement for ANTLR, it ends the END-less
            // function and is a file-wide declaration; PARAMETERS and PRIVATE start no entity, so the rest of the file is an error (as
            // for ANTLR). Inside a function that ends before them the same lines are statements with one diagnostic each.
            var compiler = Parse(FormsSource, TestParser.VO, XsParseMode.Compiler);
            Assert.Empty(Assert.IsType<FunctionDeclarationSyntax>(compiler.Root.Members[0]).Body.Statements);
            Assert.Equal("MEMVAR a, b", TreeDump.Shape(compiler.Root.Members[1]));
            Assert.NotEmpty(compiler.GetParseDiagnostics());
            var oracle = Ide.XsOracle.Check(FormsSource, "", "VO");
            Assert.Equal((Ide.OracleVerdict.Error, Ide.OracleVerdict.Error), (oracle.Antlr, oracle.New));

            const string inMethod = "CLASS C\r\nMETHOD M() AS VOID\r\nMEMVAR a, b\r\nPARAMETERS p1, p2\r\nRETURN\r\nEND CLASS\r\n";
            var method = Parse(inMethod, TestParser.VO, XsParseMode.Compiler);
            Assert.Equal(new[] { "MEMVAR", "PARAMETERS" }, method.GetParseDiagnostics().Select(d => inMethod.Substring(d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)));
        }

        /// <summary>
        /// Compiler mode only: XSharp.g4 has no memvardecl without memvars, so a MEMVAR or PUBLIC
        /// line in the body of a top-level FUNCTION, PROCEDURE or VO METHOD ends the body and is a filewidevar (ANTLR ok, probes c01,
        /// c02, s08, s09, s11, s12); STATIC followed by a keyword (STATIC CONST x, STATIC value) is no static local
        /// (localdecl {!IsKeyword(La(2))}?) and ends the body as a file-wide STATIC (c03, s03, s07) or, in a type, a class variable.
        /// Ide mode keeps today's statements. A line that follows in the same function is then an error for both parsers (c04, s01).
        /// </summary>
        [Fact]
        public void CompilerMode_FileWideLines_EndTopLevelBodies()
        {
            foreach (var options in NoMemvars)
            {
                foreach (var (line, shape) in new[] { ("MEMVAR m", "MEMVAR m"), ("PUBLIC p := 1, q", "PUBLIC p := Literal, q") })
                {
                    var src = "FUNCTION F() AS VOID\r\n? 1\r\n" + line + "\r\nFUNCTION G() AS VOID\r\nRETURN\r\n";
                    var compiler = Parse(src, options, XsParseMode.Compiler);
                    Assert.Empty(compiler.GetParseDiagnostics());
                    Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.FileWideVariableDeclaration, XsSyntaxKind.FunctionDeclaration },
                        compiler.Root.Members.Select(m => m.Kind()));
                    Assert.Equal(shape, TreeDump.Shape(compiler.Root.Members[1]));
                    Assert.Single(Assert.IsType<FunctionDeclarationSyntax>(compiler.Root.Members[0]).Body.Statements);
                    var ide = Parse(src, options, XsParseMode.Ide);
                    Assert.Equal(2, Assert.IsType<FunctionDeclarationSyntax>(ide.Root.Members[0]).Body.Statements.Count);
                }
                var statics = Parse("FUNCTION F() AS VOID\r\n? 1\r\nSTATIC CONST x := 1 AS INT\r\n", options, XsParseMode.Compiler);
                Assert.Empty(statics.GetParseDiagnostics());
                Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.GlobalDeclaration }, statics.Root.Members.Select(m => m.Kind()));
                var value = Parse("FUNCTION F() AS VOID\r\n? 1\r\nSTATIC value := 1\r\n", options, XsParseMode.Compiler);
                Assert.Empty(value.GetParseDiagnostics());
                Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.GlobalDeclaration }, value.Root.Members.Select(m => m.Kind()));
                // STATIC name, STATIC LOCAL and STATIC VAR stay static locals
                var locals = Parse("FUNCTION F() AS VOID\r\nSTATIC x := 1\r\nSTATIC LOCAL y := 1\r\nSTATIC VAR z := 1\r\nRETURN\r\n", options, XsParseMode.Compiler);
                Assert.Empty(locals.GetParseDiagnostics());
                Assert.Equal(4, Body(locals).Count);
                // in a type method STATIC value is a class variable that ends the method (ANTLR classvars)
                var cls = Parse("CLASS C\r\nMETHOD M() AS VOID\r\nRETURN\r\nSTATIC value := 1\r\nEND CLASS\r\n", options, XsParseMode.Compiler);
                Assert.Empty(cls.GetParseDiagnostics());
                Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration },
                    Assert.IsType<TypeDeclarationSyntax>(cls.Root.Members.Single()).Members.Select(m => m.Kind()));
                // a following statement is an error, as for ANTLR
                Assert.NotEmpty(Parse("FUNCTION F() AS VOID\r\n? 1\r\nMEMVAR m\r\n? 2\r\n", options, XsParseMode.Compiler).GetParseDiagnostics());
                Assert.NotEmpty(Parse("FUNCTION F() AS VOID\r\n? 1\r\nSTATIC value := 1\r\n? 2\r\n", options, XsParseMode.Compiler).GetParseDiagnostics());
            }
            // with memvars the lines stay statements in both modes
            foreach (var mode in Modes)
            {
                var tree = Parse("FUNCTION F() AS VOID\r\n? 1\r\nMEMVAR m\r\nPUBLIC p\r\nRETURN\r\n", Memvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                Assert.Equal(4, Body(tree).Count);
            }
        }

        /// <summary>
        /// Compiler mode: a MEMVAR or FIELD line among the members of a type with its END line is an error for
        /// ANTLR (classmember has no filewidevar; probes b01, b02): one diagnostic on the keyword. Ide mode reports nothing, and behind
        /// an END-less VO class the line is accepted (it ends the class for ANTLR, whose missing END CLASS is the one error, b03).
        /// </summary>
        [Fact]
        public void CompilerMode_FileWideLinesAmongTypeMembers()
        {
            foreach (var line in new[] { "MEMVAR m", "FIELD f" })
            {
                var src = "CLASS C\r\n" + line + "\r\nEXPORT x AS INT\r\nEND CLASS\r\n";
                Assert.Empty(Parse(src, TestParser.VO, XsParseMode.Ide).GetParseDiagnostics());
                var compiler = Parse(src, TestParser.VO, XsParseMode.Compiler);
                var d = Assert.Single(compiler.GetParseDiagnostics());
                Assert.Equal(src.IndexOf(line, StringComparison.Ordinal), d.Location.SourceSpan.Start);
                Assert.Contains("not allowed among the members of a type", d.GetMessage());
                var endless = Parse("CLASS C\r\nEXPORT x AS INT\r\n" + line + "\r\nMETHOD M() CLASS C\r\nRETURN NIL\r\n", TestParser.VO, XsParseMode.Compiler);
                var missingEnd = Assert.Single(endless.GetParseDiagnostics());
                Assert.Contains("END CLASS", missingEnd.GetMessage());
            }
        }

        /// <summary>
        /// In Compiler mode ANTLR's HasMemVars predicate decides a memvar statement at the
        /// start of the enclosing statement block (the prediction of the block's loop) and again at the statement (the validating
        /// predicate): a <c>#pragma options("memvar", ...)</c> between two statements of one block makes PRIVATE an error whichever way
        /// it switches (probes d01, d03, d05); a pragma in front of the first statement of a block (also of a nested IF block) takes
        /// effect (d04, d06).
        /// </summary>
        [Fact]
        public void Pragma_Memvar_AtBlockStart()
        {
            foreach (var (src, ok) in new[]
            {
                ("FUNCTION F() AS VOID\r\n? 1\r\n#pragma options(\"memvar\", on)\r\nPRIVATE p\r\n? 2\r\n", false),
                ("#pragma options(\"memvar\", on)\r\nFUNCTION F() AS VOID\r\n? 1\r\n#pragma options(\"memvar\", off)\r\nPRIVATE p\r\n? 2\r\n", false),
                ("FUNCTION F(l AS LOGIC) AS VOID\r\nIF l\r\n? 1\r\n#pragma options(\"memvar\", on)\r\nPRIVATE p\r\nENDIF\r\n", false),
                ("FUNCTION F() AS VOID\r\n#pragma options(\"memvar\", on)\r\nPRIVATE p\r\n? 2\r\n", true),
                ("FUNCTION F(l AS LOGIC) AS VOID\r\n? 1\r\n#pragma options(\"memvar\", on)\r\nIF l\r\nPRIVATE p\r\nENDIF\r\n", true),
            })
            {
                var compiler = Parse(src, TestParser.VO, XsParseMode.Compiler);
                Assert.True(ok == compiler.GetParseDiagnostics().IsEmpty, src.Replace("\r\n", " | "));
                Assert.Single(compiler.Root.DescendantNodes().OfType<MemvarDeclarationStatementSyntax>());
                var oracle = Ide.XsOracle.Check(src, "", "VO");
                Assert.Equal(ok ? Ide.OracleVerdict.Ok : Ide.OracleVerdict.Error, oracle.Antlr);
                Assert.Equal(oracle.Antlr, oracle.New);
                Assert.Empty(Parse(src, TestParser.VO, XsParseMode.Ide).GetParseDiagnostics());     // Ide mode ignores pragmas
            }
        }

        /// <summary>FUNCTION F() / PRIVATE x without memvars: a MemvarDeclarationStatement; Compiler mode one diagnostic on PRIVATE, Ide mode none.</summary>
        [Fact]
        public void NoMemvars_Function()
        {
            const string src = "FUNCTION F()\r\nPRIVATE x\r\nRETURN\r\n";
            foreach (var options in NoMemvars)
            {
                Assert.False(options.SupportsMemvars);
                var ide = Parse(src, options, XsParseMode.Ide);
                Assert.Equal(new[] { XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.ReturnStatement }, Body(ide).Select(s => s.Kind()));
                Assert.Equal("PRIVATE x", TreeDump.Shape(Body(ide)[0]));
                Assert.Empty(ide.GetParseDiagnostics());

                var compiler = Parse(src, options, XsParseMode.Compiler);
                Assert.Equal(new[] { XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.ReturnStatement }, Body(compiler).Select(s => s.Kind()));
                var diagnostic = Assert.Single(compiler.GetParseDiagnostics());
                Assert.Equal(src.IndexOf("PRIVATE", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
                Assert.Equal("PRIVATE".Length, diagnostic.Location.SourceSpan.Length);
                Assert.Contains("PRIVATE", diagnostic.GetMessage());
            }
        }

        private const string TypeMethodSource = "CLASS C\r\nMETHOD M()\r\nRETURN\r\nPRIVATE x\r\nEND CLASS\r\n";

        /// <summary>CLASS C / METHOD M() / RETURN / PRIVATE x / END CLASS without memvars: x is a class variable of C (ANTLR classvars, XsParser a Field).</summary>
        [Fact]
        public void NoMemvars_TypeMethod()
        {
            foreach (var options in NoMemvars)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(TypeMethodSource, options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                    Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration }, cls.Members.Select(m => m.Kind()));
                    Assert.Single(Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]).Body.Statements);
                    Assert.Equal("x", Assert.IsType<FieldDeclarationSyntax>(cls.Members[1]).Declarators.Single().Identifier.Text);
                }
            }
        }

        /// <summary>The two sources of NoMemvars_Function and NoMemvars_TypeMethod with memvars: statements in both bodies, no diagnostic in either mode.</summary>
        [Fact]
        public void WithMemvars_Both()
        {
            foreach (var mode in Modes)
            {
                var function = Parse("FUNCTION F()\r\nPRIVATE x\r\nRETURN\r\n", Memvars, mode);
                Assert.Empty(function.GetParseDiagnostics());
                Assert.Equal(new[] { XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.ReturnStatement }, Body(function).Select(s => s.Kind()));

                var tree = Parse(TypeMethodSource, Memvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                var method = Assert.IsType<MethodDeclarationSyntax>(cls.Members.Single());
                Assert.Equal(new[] { XsSyntaxKind.ReturnStatement, XsSyntaxKind.MemvarDeclarationStatement }, method.Body.Statements.Select(s => s.Kind()));
            }
        }

        /// <summary>
        /// The type-clause check of the member boundary answers for each line on its own. One parser meets PRIVATE lines
        /// without a type clause (memvar statements of M1), then a line with one and a line without one: the line with AS ends the body
        /// of M2 and becomes a class variable, so does the line behind it.
        /// </summary>
        [Fact]
        public void TypeClause_DifferentLinesDifferentAnswers()
        {
            const string source = "CLASS C\r\nMETHOD M1()\r\nPRIVATE a := 1\r\nPRIVATE a2 := 1\r\nRETURN\r\nMETHOD M2()\r\nPRIVATE b := 2 AS INT\r\nPRIVATE c := 3\r\nEND CLASS\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(source, Memvars, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration, XsSyntaxKind.FieldDeclaration },
                    cls.Members.Select(m => m.Kind()));
                Assert.Equal(new[] { XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.ReturnStatement },
                    Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]).Body.Statements.Select(s => s.Kind()));
                Assert.Empty(Assert.IsType<MethodDeclarationSyntax>(cls.Members[1]).Body.Statements);
                Assert.Equal("b", Assert.IsType<FieldDeclarationSyntax>(cls.Members[2]).Declarators.Single().Identifier.Text);
                Assert.Equal("c", Assert.IsType<FieldDeclarationSyntax>(cls.Members[3]).Declarators.Single().Identifier.Text);
            }
        }

        /// <summary>
        /// PRIVATE x := 1 AS INT (memvar has no AS clause): inside a function a memvar statement whose AS INT is skipped tokens, inside
        /// a type method a class variable, with and without memvars.
        /// </summary>
        [Fact]
        public void PrivateWithAs()
        {
            foreach (var options in new[] { TestParser.VO, Memvars })
            {
                foreach (var mode in Modes)
                {
                    var function = Parse("FUNCTION F()\r\nPRIVATE x := 1 AS INT\r\nRETURN\r\n", options, mode);
                    var statement = Assert.IsType<MemvarDeclarationStatementSyntax>(Body(function)[0]);
                    Assert.Equal("PRIVATE x := Literal", TreeDump.Shape(statement));
                    var skipped = Assert.Single(statement.Eos.LeadingTrivia, t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
                    Assert.Equal("AS INT", skipped.ToString().Trim());
                    Assert.Equal(2, Body(function).Count);
                    // The diagnostics by count and position. XS1073 on the skipped AS INT in every
                    // case (the Ide mode too); Compiler mode without the memvar option adds XS9002 on the PRIVATE keyword
                    int privateAt = 14, asAt = 29;
                    var expected = mode == XsParseMode.Compiler && !options.SupportsMemvars
                        ? new[] { (9002, privateAt, 7), (1073, asAt, 6) }
                        : new[] { (1073, asAt, 6) };
                    Assert.Equal(expected, function.GetParseDiagnostics().Select(d => (d.Code, d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)));

                    var tree = Parse("CLASS C\r\nMETHOD M()\r\nRETURN\r\nPRIVATE x := 1 AS INT\r\nEND CLASS\r\n", options, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                    Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration }, cls.Members.Select(m => m.Kind()));
                }
            }
        }

        /// <summary>
        /// <c>private oTest as TestClass</c> (R873) and <c>PUBLIC x AS STRING</c> (R864) in a
        /// function: one XS1073 on the skipped AS clause in VO with and without memvars and in every mode, plus XS9002 on the keyword in
        /// Compiler mode without the memvar option; both lines stay memvar statements of the body. FoxPro: foxmemvar
        /// takes the AS type (no XS1073); without memvars a Compiler mode parse reports the PRIVATE keyword and, as for VO, ends the function
        /// in front of the PUBLIC line, which is the FoxPro file-wide PUBLIC (ANTLR: filewidevar {IsFox}?).
        /// </summary>
        [Theory]
        [InlineData("private oTest as TestClass", "as TestClass")]
        [InlineData("PUBLIC x AS STRING", "AS STRING")]
        public void MemvarWithAs_DiagnosticCounts(string line, string skippedText)
        {
            var fox = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.FoxPro });
            var foxMemvars = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.FoxPro, MemVars = true });
            foreach (var options in new[] { fox, foxMemvars })
            {
                foreach (var mode in Modes)
                {
                    var src = "FUNCTION F()\r\n" + line + "\r\nRETURN\r\n";
                    var tree = Parse(src, options, mode);
                    var diagnostics = tree.GetParseDiagnostics().Select(d => (d.Code, d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)).ToArray();
                    if (mode == XsParseMode.Compiler && !options.SupportsMemvars && line.StartsWith("PUBLIC"))
                    {
                        Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.FoxFileWideVariableDeclaration, XsSyntaxKind.SkippedEntity }, tree.Root.Members.Select(m => m.Kind()));
                        Assert.Equal(new[] { (9002, src.IndexOf("RETURN", StringComparison.Ordinal), 6) }, diagnostics);
                        continue;
                    }
                    var statement = Assert.IsType<FoxMemvarDeclarationStatementSyntax>(Body(tree)[0]);
                    Assert.Equal(2, Body(tree).Count);
                    Assert.NotNull(statement.Variables.Single().TypeDecl);
                    Assert.Equal(mode == XsParseMode.Compiler && !options.SupportsMemvars
                        ? new[] { (9002, src.IndexOf(line, StringComparison.Ordinal), statement.Keyword.Text.Length) } : new (int, int, int)[0], diagnostics);
                }
            }
            foreach (var options in new[] { TestParser.VO, Memvars })
            {
                foreach (var mode in Modes)
                {
                    var src = "FUNCTION F()\r\n" + line + "\r\nRETURN\r\n";
                    var tree = Parse(src, options, mode);
                    if (mode == XsParseMode.Compiler && options.Dialect == XSharpDialect.VO && !options.SupportsMemvars && line.StartsWith("PUBLIC"))
                    {
                        // Known gap: without the memvar option a Compiler mode PUBLIC line with a type clause is a file-wide
                        // declaration (ANTLR: filewidevar), it ends the function, and the RETURN behind it is a skipped entity
                        Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.FileWideVariableDeclaration, XsSyntaxKind.SkippedEntity }, tree.Root.Members.Select(m => m.Kind()));
                        Assert.Equal(new[] { (1073, src.IndexOf(skippedText, StringComparison.Ordinal), skippedText.Length), (9002, src.IndexOf("RETURN", StringComparison.Ordinal), 6) },
                            tree.GetParseDiagnostics().Select(d => (d.Code, d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)));
                        continue;
                    }
                    var statement = Assert.IsType<MemvarDeclarationStatementSyntax>(Body(tree)[0]);
                    Assert.Equal(2, Body(tree).Count);
                    int keywordAt = src.IndexOf(line, StringComparison.Ordinal);
                    int asAt = src.IndexOf(skippedText, StringComparison.Ordinal);
                    var expected = mode == XsParseMode.Compiler && !options.SupportsMemvars
                        ? new[] { (9002, keywordAt, statement.Keyword.Text.Length), (1073, asAt, skippedText.Length) }
                        : new[] { (1073, asAt, skippedText.Length) };
                    Assert.Equal(expected, tree.GetParseDiagnostics().Select(d => (d.Code, d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)));
                }
            }
        }

        /// <summary>FIELD, MEMVAR and PARAMETERS (XSharp.g4 keywordsoft) followed by a token that continues an expression are a name.</summary>
        [Theory]
        [InlineData("field:Name := 1")]
        [InlineData("field->Name := 1")]
        [InlineData("memvar := 3")]
        [InlineData("parameters[1] := 4")]
        [InlineData("Field(1)")]
        public void SoftKeywords_StayExpressions(string line)
        {
            foreach (var options in new[] { TestParser.VO, Memvars })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse("FUNCTION F()\r\n" + line + "\r\nRETURN\r\n", options, mode);
                    var body = Body(tree);
                    Assert.Equal(2, body.Count);
                    Assert.IsType<ExpressionStatementSyntax>(body[0]);
                    Assert.Empty(tree.GetParseDiagnostics());
                    Assert.Empty(tree.Root.DescendantNodes().OfType<MemvarDeclarationStatementSyntax>());
                    Assert.Empty(tree.Root.DescendantNodes().OfType<FieldStatementSyntax>());
                }
            }
        }

        /// <summary>
        /// PRIVATE and PUBLIC are hard keywords (not in XSharp.g4 keywordsoft): followed by a token that continues an expression they
        /// start no memvar statement. Ide mode reads the keyword as a name, as EXIT and LOOP:
        /// an expression statement without diagnostics; Compiler mode keeps ANTLR's error. Both round trip.
        /// </summary>
        [Theory]
        [InlineData("private := 2", "Assignment[Name, Literal]")]
        [InlineData("public:Foo()", "Invocation[MemberAccess(:)[Name, Name], Args(0)]")]
        public void HardKeywords_AreNamesInIdeMode(string line, string shape)
        {
            var src = "FUNCTION F()\r\n" + line + "\r\nRETURN\r\n";
            foreach (var options in new[] { TestParser.VO, Memvars })
            {
                var ide = Parse(src, options, XsParseMode.Ide);
                var body = Body(ide);
                Assert.Equal(2, body.Count);
                var statement = Assert.IsType<ExpressionStatementSyntax>(body[0]);
                Assert.Equal(shape, TreeDump.Shape(statement.Expressions.Single()));
                Assert.Equal(line.Substring(0, line.IndexOfAny(new[] { ' ', ':' })), statement.Expressions.Single().GetFirstToken().Text);
                Assert.Empty(ide.GetParseDiagnostics());

                var compiler = Parse(src, options, XsParseMode.Compiler);
                Assert.NotEmpty(compiler.GetParseDiagnostics());
                Assert.Empty(compiler.Root.DescendantNodes().OfType<MemvarDeclarationStatementSyntax>());
                Assert.Equal(2, Body(compiler).Count);
            }
        }

        private const string PragmaSource =
            "#pragma options(\"memvar\", on)\r\n" +
            "FUNCTION F()\r\n" +
            "PRIVATE x\r\n" +
            "RETURN\r\n" +
            "CLASS C\r\n" +
            "METHOD M()\r\n" +
            "RETURN\r\n" +
            "PRIVATE y\r\n" +
            "END CLASS\r\n" +
            "#pragma options(\"memvar\", {0})\r\n" +
            "FUNCTION G()\r\n" +
            "PRIVATE z\r\n" +
            "RETURN\r\n";

        /// <summary>
        /// A Compiler mode parse decides memvar statements as ANTLR's HasMemVars, with the
        /// <c>#pragma options("memvar", ...)</c> lines above the statement (Options.HasOption(MemVars, context, PragmaOptions)):
        /// below <c>on</c> PRIVATE x is a statement without a diagnostic and PRIVATE y stays in the method; below <c>off</c> or
        /// <c>default</c> (the option is off) PRIVATE z has the diagnostic again. Ide mode ignores the pragma (XsParser evaluates
        /// none): PRIVATE y ends the method there.
        /// </summary>
        [Theory]
        [InlineData("off")]
        [InlineData("default")]
        public void Pragma_Memvar_CompilerMode(string state)
        {
            var src = string.Format(System.Globalization.CultureInfo.InvariantCulture, PragmaSource, state);
            var tree = Parse(src, TestParser.VO, XsParseMode.Compiler);
            var members = tree.Root.Members;
            var f = Assert.IsType<FunctionDeclarationSyntax>(members[0]);
            Assert.IsType<MemvarDeclarationStatementSyntax>(f.Body.Statements[0]);
            var method = Assert.IsType<MethodDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(members[1]).Members.Single());
            Assert.Equal(new[] { XsSyntaxKind.ReturnStatement, XsSyntaxKind.MemvarDeclarationStatement }, method.Body.Statements.Select(s => s.Kind()));
            var g = Assert.IsType<FunctionDeclarationSyntax>(members[2]);
            Assert.IsType<MemvarDeclarationStatementSyntax>(g.Body.Statements[0]);
            var diagnostic = Assert.Single(tree.GetParseDiagnostics());
            Assert.Equal(src.IndexOf("PRIVATE z", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);

            var ide = Parse(src, TestParser.VO, XsParseMode.Ide);
            Assert.Empty(ide.GetParseDiagnostics());
            Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.FieldDeclaration },
                Assert.IsType<TypeDeclarationSyntax>(ide.Root.Members[1]).Members.Select(m => m.Kind()));
        }

        private static readonly string ExcludedRegion =
            "#ifdef NOTDEFINED\r\n" + string.Concat(Enumerable.Range(1, 8).Select(i => "    x" + i + " := " + i + "\r\n")) + "#endif\r\n";

        /// <summary>
        /// The memvar table is built per green token from the lexer token it came from, so an <c>#ifdef</c> region with
        /// excluded lines (whose EOS tokens become disabled text) does not shift it: <c>on</c> after the region accepts PRIVATE x,
        /// <c>off</c> after the region rejects PRIVATE y below it (Compiler mode ParseText and the oracle agree).
        /// </summary>
        [Fact]
        public void Pragma_Memvar_AfterExcludedRegion()
        {
            var on = ExcludedRegion + "#pragma options(\"memvar\", on)\r\nFUNCTION F()\r\nPRIVATE x\r\nRETURN\r\n";
            var tree = Parse(on, TestParser.VO, XsParseMode.Compiler);
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.IsType<MemvarDeclarationStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements[0]);
            var onResult = Ide.XsOracle.Check(on, "", "VO");
            Assert.Equal((Ide.OracleVerdict.Ok, Ide.OracleVerdict.Ok), (onResult.Antlr, onResult.New));

            var off = "#pragma options(\"memvar\", on)\r\n" + ExcludedRegion + "FUNCTION F()\r\nPRIVATE x\r\nRETURN\r\n" + ExcludedRegion
                + "#pragma options(\"memvar\", off)\r\nFUNCTION G()\r\nPRIVATE y\r\nRETURN\r\n";
            var offTree = Parse(off, TestParser.VO, XsParseMode.Compiler);
            var diagnostic = Assert.Single(offTree.GetParseDiagnostics());
            Assert.Equal(off.IndexOf("PRIVATE y", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
            var offResult = Ide.XsOracle.Check(off, "", "VO");
            Assert.Equal((Ide.OracleVerdict.Error, Ide.OracleVerdict.Error), (offResult.Antlr, offResult.New));
            Assert.Equal(offResult.AntlrFirstError, offResult.NewFirstError);
        }

        /// <summary>The memvar table has exactly one entry per green token, also with excluded regions (LexFile and the oracle's Convert path).</summary>
        [Fact]
        public void Pragma_MemvarTable_InStepWithGreenTokens()
        {
            var src = "#pragma options(\"memvar\", on)\r\n" + ExcludedRegion + "FUNCTION F()\r\n" + ExcludedRegion + "PRIVATE x\r\nRETURN\r\n// trailing comment";
            var green = InternalSyntax.XsTokenAdapter.LexFile(src, TestParser.VO, "", out _, out _, out var memvarsAt);
            Assert.NotNull(memvarsAt);
            Assert.Equal(green.Length, memvarsAt!.Length);
            int privateIndex = green.IndexOf(green.First(t => t.Kind == XsSyntaxKind.PRIVATE));
            Assert.True(memvarsAt[privateIndex]);

            var tokens = InternalSyntax.XsTokenAdapter.LexFileTokens(src, TestParser.VO, "", conditionalsOnly: false, out _, out _, out _, out var pragmas);
            var converted = InternalSyntax.XsTokenAdapter.Convert(tokens, TestParser.VO, pragmas, out var table);
            Assert.NotNull(table);
            Assert.Equal(converted.Length, table!.Length);
            Assert.True(table[converted.IndexOf(converted.First(t => t.Kind == XsSyntaxKind.PRIVATE))]);
        }

        /// <summary>The oracle hands its preprocessor's pragma options to the new parser: with <c>#pragma options("memvar", on)</c> both parsers accept the memvar lines.</summary>
        [Fact]
        public void Pragma_Memvar_OracleAgrees()
        {
            var on = string.Format(System.Globalization.CultureInfo.InvariantCulture, PragmaSource, "on");
            var result = Ide.XsOracle.Check(on, "", "VO");
            Assert.Equal(Ide.OracleVerdict.Ok, result.Antlr);
            Assert.Equal(Ide.OracleVerdict.Ok, result.New);
            var off = string.Format(System.Globalization.CultureInfo.InvariantCulture, PragmaSource, "off");
            var resultOff = Ide.XsOracle.Check(off, "", "VO");
            Assert.Equal(Ide.OracleVerdict.Error, resultOff.Antlr);
            Assert.Equal(Ide.OracleVerdict.Error, resultOff.New);
        }

        /// <summary>A missing name (behind the keyword, a ',' or IN) is a missing identifier; the next line parses.</summary>
        [Fact]
        public void MissingPieces()
        {
            var tree = Parse("FUNCTION F()\r\nPRIVATE\r\nMEMVAR a,\r\nFIELD a IN\r\nPUBLIC a[\r\nRETURN\r\n", Memvars, XsParseMode.Ide);
            Assert.Equal(new[] { "PRIVATE ?", "MEMVAR a, ?", "FIELD a IN ?","PUBLIC a[1]", "ReturnStatement" }, Body(tree).Select(s => TreeDump.Shape(s)));
            Assert.Equal(4, tree.GetParseDiagnostics().Length);
        }

        /// <summary>
        /// FIELD lines and memvar lines inside a VO class are no skipped members any more: MEMVAR and FIELD lines
        /// in the member list are file-wide declarations that do not end the class, MEMVAR and FIELD in a method body are statements.
        /// </summary>
        [Fact]
        public void VoClass_MemvarAndFieldLines()
        {
            var tree = Parse("CLASS C\r\nEXPORT x AS INT\r\nMEMVAR m\r\nFIELD f\r\nMETHOD M() CLASS C\r\nFIELD g\r\nMEMVAR n\r\nRETURN\r\n", TestParser.VO);
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { XsSyntaxKind.FieldDeclaration, XsSyntaxKind.FileWideVariableDeclaration, XsSyntaxKind.FileWideVariableDeclaration, XsSyntaxKind.MethodDeclaration },
                cls.Members.Select(m => m.Kind()));
            var method = Assert.IsType<MethodDeclarationSyntax>(cls.Members[3]);
            Assert.Equal(new[] { XsSyntaxKind.FieldStatement, XsSyntaxKind.MemvarDeclarationStatement, XsSyntaxKind.ReturnStatement },
                method.Body.Statements.Select(s => s.Kind()));
            Assert.Empty(tree.Root.DescendantNodes().OfType<SkippedEntitySyntax>());
        }

        /// <summary>
        /// The adapter's locals (XsParser.ParseStatement with lLocals): FIELD names always (ParseFieldStatement: USUAL, the span of the
        /// whole statement), the memvar names only with the memvar option, which the adapter's own options (as XsParserBaseline's)
        /// never set; with it MEMVAR/PARAMETERS share the statement span (ParseMemvarDeclarationStatement), PRIVATE/PUBLIC variables
        /// have their own span, IsArray and Expression (ParseXBaseVar). Values from XsParser (vo_memvars golden; the memvar
        /// option path from the XsParser code, no golden runs with it).
        /// </summary>
        [Fact]
        public void Adapter_Locals()
        {
            const string src = "FUNCTION F() AS VOID\nMEMVAR a, b\nPRIVATE x := 1 + 2, aArr[3]\nPUBLIC &cName\nFIELD f1, f2 IN Customer\nRETURN\n";
            var off = Ide.XsIdeAdapter.Build(src, "f.prg", new Ide.IdeOptions { Dialect = "VO", Locals = true });
            var offLocals = off.LocalsByEntity["|Function|F|0"];
            Assert.Equal(new[] { "f1", "f2" }, offLocals.Select(l => l.Name));
            Assert.All(offLocals, l =>
            {
                Assert.Equal("USUAL", l.TypeName);
                Assert.Equal("As", l.LocalKind);
                Assert.Null(l.Expression);
                Assert.Equal((4, 0, 4, 23), (l.Span.StartLine, l.Span.StartColumn, l.Span.EndLine, l.Span.EndColumn));
            });

            var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(src), Memvars, XsParseMode.Ide);
            var on = Ide.XsIdeAdapter.Build(tree, new Ide.IdeOptions { Dialect = "VO", Locals = true });
            var locals = on.LocalsByEntity["|Function|F|0"];
            Assert.Equal(new[] { "a", "b", "x", "aArr", "cName", "f1", "f2" }, locals.Select(l => l.Name));
            Assert.All(locals, l => Assert.Equal("USUAL", l.TypeName));
            Assert.Equal((1, 0, 1, 10), (locals[0].Span.StartLine, locals[0].Span.StartColumn, locals[0].Span.EndLine, locals[0].Span.EndColumn));
            Assert.Equal(locals[0].Span.Stop, locals[1].Span.Stop);
            Assert.Equal("1 + 2", locals[2].Expression);
            Assert.False(locals[2].IsArray);
            Assert.Equal((2, 8, 2, 17), (locals[2].Span.StartLine, locals[2].Span.StartColumn, locals[2].Span.EndLine, locals[2].Span.EndColumn));
            Assert.True(locals[3].IsArray);
            Assert.Null(locals[3].Expression);
            Assert.Equal((3, 7, 3, 12), (locals[4].Span.StartLine, locals[4].Span.StartColumn, locals[4].Span.EndLine, locals[4].Span.EndColumn));
        }

        /// <summary>
        /// FoxPro has its own file-wide PUBLIC (foxmemvar): the non-Fox form is not taken there (XSharp.g4 filewidevar {!IsFox}?);
        /// it is FoxFileWideVariableDeclarationSyntax, and a memvar line in a body the FoxPro memvar statement.
        /// </summary>
        [Fact]
        public void FileWidePublic_NotInFoxPro()
        {
            var fox = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.FoxPro });
            const string src = "PUBLIC x\r\nFUNCTION F()\r\nMEMVAR nVar\r\n";
            var tree = Parse(src, fox);
            Assert.Equal(new[] { XsSyntaxKind.FoxFileWideVariableDeclaration, XsSyntaxKind.FunctionDeclaration }, tree.Root.Members.Select(m => m.Kind()));
            var vo = Parse(src, TestParser.VO);
            Assert.Equal(new[] { XsSyntaxKind.FileWideVariableDeclaration, XsSyntaxKind.FunctionDeclaration }, vo.Root.Members.Select(m => m.Kind()));
            Assert.IsType<FoxMemvarDeclarationStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]).Body.Statements.Single());
        }
    }
}
