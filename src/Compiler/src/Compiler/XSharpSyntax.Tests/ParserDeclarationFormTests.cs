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
using XSharp.Syntax.Ide;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Declarations inside statements and expressions, in both parse modes: the declaration forms of FOR (XSharp.g4
    /// statement #forStmt) and FOREACH / FOR EACH (#foreachStmt), the using declaration USING VAR / USING [LOCAL] IMPLIED
    /// (localdecl #varLocalDecl with Using), the patterns expr IS [NOT] NULL, expr IS [NOT] Type [VAR name] and expr ASTYPE Type
    /// (expression #typeCheckExpression), and the OUT VAR name / OUT name AS Type / OUT NULL arguments (namedArgument); the
    /// IDE locals the adapter builds from them (designations are locals, the plain forms are not).
    /// </summary>
    public class ParserDeclarationFormTests
    {
        private static readonly string[] Dialects = { "Core", "VO" };

        private static XSharpParseOptions Options(string dialect) => XsIdeAdapter.ParseOptionsFor(dialect);

        private static XSharpParseOptions DialectOptions(XSharpDialect dialect)
            => XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = dialect });

        /// <summary>The statements of the body of the one function of <paramref name="tree"/>.</summary>
        private static List<StatementSyntax> Body(XsSyntaxTree tree)
            => Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.ToList();

        /// <summary>
        /// Parses the lines as the body of a function and returns its only statement; the tree has no diagnostics and no skipped
        /// tokens (no VAR, NOT or AS is left over).
        /// </summary>
        private static StatementSyntax OnlyStatement(XSharpParseOptions options, string lines, XsParseMode mode = XsParseMode.Ide)
        {
            var tree = Parse("FUNCTION F() AS VOID\r\n" + lines + "\r\n", options, mode);
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.DoesNotContain(tree.Root.DescendantTrivia(), t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
            var statement = Assert.Single(Body(tree));
            Assert.Equal(lines + "\r\n", statement.ToFullString());
            return statement;
        }

        private static IEnumerable<object[]> WithModes(IEnumerable<(string Text, string Shape)> forms)
            => from dialect in Dialects
               from mode in new[] { XsParseMode.Ide, XsParseMode.Compiler }
               from form in forms
               select new object[] { dialect, mode.ToString(), form.Text, form.Shape };

        private static XsParseMode Mode(string mode) => (XsParseMode)Enum.Parse(typeof(XsParseMode), mode);

        // ---- FOR ----

        public static IEnumerable<object[]> ForForms() => WithModes(new (string, string)[]
        {
            ("FOR LOCAL i := 1 AS INT UPTO 10\r\nx(i)\r\nNEXT", "FOR LOCAL Name := Literal AS INT UPTO Literal(1) NEXT"),
            ("FOR VAR i := 1 TO n\r\nNEXT", "FOR VAR Name := Literal TO Name(0) NEXT"),
            ("FOR IMPLIED i := 1 TO n STEP 2\r\nNEXT i", "FOR IMPLIED Name := Literal TO Name STEP Literal(0) NEXT I"),
            ("FOR LOCAL IMPLIED i := 1 TO n\r\nNEXT", "FOR LOCAL IMPLIED Name := Literal TO Name(0) NEXT"),
            ("FOR i := 1 TO n\r\nNEXT", "FOR Name := Literal TO Name(0) NEXT"),
            ("FOR LOCAL i := 10 DOWNTO 1\r\nEND FOR", "FOR LOCAL Name := Literal DOWNTO Literal(0) END FOR"),
            ("FOR LOCAL i = 0 AS List<INT> TO 3\r\nNEXT", "FOR LOCAL Name = Literal AS Generic(List)<INT> TO Literal(0) NEXT"),
            ("FOR o:Count := 1 TO 3\r\nNEXT", "FOR MemberAccess(:)[Name, Name] := Literal TO Literal(0) NEXT"),
            ("FOR var := 1 TO 3\r\nNEXT", "FOR Name := Literal TO Literal(0) NEXT"),     // VAR followed by := is the name
            ("for local i := 1 as int upto n\r\nnext", "FOR LOCAL Name := Literal AS int UPTO Name(0) NEXT"),
        });

        [Theory, MemberData(nameof(ForForms))]
        public void For_DeclarationForms(string dialect, string mode, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text, Mode(mode))));
        }

        [Fact]
        public void For_Fields()
        {
            var typed = Assert.IsType<ForStatementSyntax>(OnlyStatement(Options("Core"), "FOR LOCAL i := 1 AS INT UPTO 10\r\nNEXT"));
            Assert.Equal(XsSyntaxKind.LOCAL, typed.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, typed.VarKeyword.Kind());
            Assert.Equal("i", Assert.IsType<NameExpressionSyntax>(typed.Variable).Identifier.Text);
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, typed.AssignToken.Kind());
            Assert.Equal("Literal", TreeDump.Shape(typed.InitialValue));
            Assert.Equal(XsSyntaxKind.AS, typed.AsKeyword.Kind());
            Assert.Equal("INT", TreeDump.Shape(typed.Type));
            Assert.Equal(XsSyntaxKind.UPTO, typed.ToKeyword.Kind());

            var implied = Assert.IsType<ForStatementSyntax>(OnlyStatement(Options("VO"), "FOR LOCAL IMPLIED i := 1 TO n\r\nNEXT"));
            Assert.Equal(XsSyntaxKind.LOCAL, implied.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.IMPLIED, implied.VarKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, implied.AsKeyword.Kind());
            Assert.Null(implied.Type);

            var plain = Assert.IsType<ForStatementSyntax>(OnlyStatement(Options("VO"), "FOR i := 1 TO n\r\nNEXT"));
            Assert.Equal(XsSyntaxKind.None, plain.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, plain.VarKeyword.Kind());
            Assert.Null(plain.Type);
        }

        // ---- FOREACH / FOR EACH ----

        public static IEnumerable<object[]> ForeachForms() => WithModes(new (string, string)[]
        {
            ("FOREACH VAR x IN c\r\nx:Foo()\r\nNEXT", "FOREACH VAR x IN Name(1) NEXT"),
            ("FOREACH x AS STRING IN c\r\nNEXT", "FOREACH x AS STRING IN Name(0) NEXT"),
            ("FOREACH IMPLIED x IN c\r\nNEXT", "FOREACH IMPLIED x IN Name(0) NEXT"),
            ("FOREACH AWAIT VAR x IN c\r\nNEXT", "FOREACH AWAIT VAR x IN Name(0) NEXT"),
            ("FOREACH AWAIT x AS INT IN c\r\nNEXT", "FOREACH AWAIT x AS INT IN Name(0) NEXT"),
            ("FOREACH x IN c\r\nNEXT", "FOREACH x IN Name(0) NEXT"),
            ("FOREACH x IN o:Items\r\nEND FOR", "FOREACH x IN MemberAccess(:)[Name, Name](0) END FOR"),
            ("FOREACH await IN c\r\nNEXT", "FOREACH await IN Name(0) NEXT"),       // AWAIT followed by IN: the name
            // after VAR the lexer makes a keyword such as IN an ID (fixPositionalKeyword), so FOREACH var IN c is an error for the compiler too
            ("FOREACH VAR in IN c\r\nNEXT", "FOREACH VAR in IN Name(0) NEXT"),
        });

        [Theory, MemberData(nameof(ForeachForms))]
        public void Foreach_Forms(string dialect, string mode, string text, string shape)
        {
            Assert.Equal(shape, TreeDump.Shape(OnlyStatement(Options(dialect), text, Mode(mode))));
        }

        /// <summary>FOR EACH: EACH is a keyword in FoxPro only (the compiler's lexer), ENDFOR too.</summary>
        [Theory]
        [InlineData("FOR EACH x IN c\r\nx:Foo()\r\nENDFOR", "FOR EACH x IN Name(1) ENDFOR")]
        [InlineData("FOR EACH x AS STRING IN c\r\nNEXT", "FOR EACH x AS STRING IN Name(0) NEXT")]
        [InlineData("FOR EACH VAR x IN c\r\nEND FOR", "FOR EACH VAR x IN Name(0) END FOR")]
        [InlineData("for each x in c\r\nendfor", "FOR EACH x IN Name(0) ENDFOR")]
        public void Foreach_ForEach_FoxPro(string text, string shape)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var statement = Assert.IsType<ForeachStatementSyntax>(OnlyStatement(DialectOptions(XSharpDialect.FoxPro), text, mode));
                Assert.Equal(shape, TreeDump.Shape(statement));
                Assert.Equal(XsSyntaxKind.None, statement.ForeachKeyword.Kind());
                Assert.Equal(XsSyntaxKind.FOR, statement.ForKeyword.Kind());
                Assert.Equal(XsSyntaxKind.EACH, statement.EachKeyword.Kind());
            }
        }

        [Fact]
        public void Foreach_Fields()
        {
            var statement = Assert.IsType<ForeachStatementSyntax>(OnlyStatement(Options("Core"), "FOREACH AWAIT VAR x IN c\r\nNEXT"));
            Assert.Equal(XsSyntaxKind.FOREACH, statement.ForeachKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, statement.ForKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, statement.EachKeyword.Kind());
            Assert.Equal(XsSyntaxKind.AWAIT, statement.AwaitKeyword.Kind());
            Assert.Equal(XsSyntaxKind.VAR, statement.VarKeyword.Kind());
            Assert.Equal("x", statement.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, statement.AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.IN, statement.InKeyword.Kind());
            Assert.Equal("Name", TreeDump.Shape(statement.Container));
        }

        // ---- USING declaration ----

        public static IEnumerable<object[]> UsingForms() => WithModes(new (string, string)[]
        {
            ("USING VAR r := StringReader{\"a\"}", "USING VAR r := ObjectCreation[Name, Args(1)]"),
            ("USING IMPLIED r2 := StringReader{\"b\"}", "USING IMPLIED r2 := ObjectCreation[Name, Args(1)]"),
            ("USING LOCAL IMPLIED r3 := Foo{}", "USING LOCAL IMPLIED r3 := ObjectCreation[Name, Args(0)]"),
            ("USING STATIC VAR r4 := Foo{}", "USING STATIC VAR r4 := ObjectCreation[Name, Args(0)]"),
            ("USING STATIC LOCAL IMPLIED r5 := Foo{}", "USING STATIC LOCAL IMPLIED r5 := ObjectCreation[Name, Args(0)]"),
            ("USING VAR a := Foo{}, b := Bar{1}", "USING VAR a := ObjectCreation[Name, Args(0)], b := ObjectCreation[Name, Args(1)]"),
            ("using var r := GetReader()", "USING VAR r := Invocation[Name, Args(0)]"),
        });

        [Theory, MemberData(nameof(UsingForms))]
        public void UsingVar_Statement(string dialect, string mode, string text, string shape)
        {
            var statement = Assert.IsType<LocalDeclarationStatementSyntax>(OnlyStatement(Options(dialect), text, Mode(mode)));
            Assert.Equal(shape, TreeDump.Shape(statement));
            Assert.Equal(XsSyntaxKind.USING, statement.UsingKeyword.Kind());
        }

        /// <summary>
        /// USING starts a using declaration only in the grammar's forms (XSharp.g4 756, 757: USING [STATIC]
        /// VAR | USING [STATIC] [LOCAL] IMPLIED). LOCAL without IMPLIED behind it (USING LOCAL x, USING STATIC LOCAL x) is
        /// no using declaration: in Compiler mode the line is an expression statement on the name 'using' with the rest as skipped
        /// tokens (an error, as for ANTLR: the oracle agrees), in Ide mode a command-shaped UDC line. (USING STATIC name is the start of
        /// a static using directive, a member boundary.)
        /// </summary>
        [Theory]
        [InlineData("USING LOCAL x := 1")]
        [InlineData("USING STATIC LOCAL x := 1")]
        [InlineData("USING LOCAL x := 1 AS INT")]
        public void UsingLocal_WithoutImplied_IsNoDeclaration(string line)
        {
            var src = "FUNCTION F() AS VOID\r\n" + line + "\r\nRETURN\r\n";
            foreach (var dialect in Dialects)
            {
                var compiler = Parse(src, Options(dialect), XsParseMode.Compiler);
                var statement = Assert.IsType<ExpressionStatementSyntax>(Body(compiler)[0]);
                Assert.Equal("Name", TreeDump.Shape(statement.Expressions.Single()));
                Assert.Equal(XsSyntaxKind.USING, statement.Expressions.Single().GetFirstToken().Kind());
                Assert.NotEmpty(compiler.GetParseDiagnostics());

                var ide = Parse(src, Options(dialect));
                Assert.Equal(new[] { XsSyntaxKind.UdcStatement, XsSyntaxKind.ReturnStatement }, Body(ide).Select(s => s.Kind()));

                var oracle = XsOracle.Check(src, "", dialect);
                Assert.Equal(OracleVerdict.Error, oracle.Antlr);
                Assert.Equal(OracleVerdict.Error, oracle.New);
            }
            foreach (var valid in new[] { "USING LOCAL IMPLIED x := 1", "USING STATIC LOCAL IMPLIED x := 1", "USING STATIC VAR x := 1" })
            {
                var oracle = XsOracle.Check("FUNCTION F() AS VOID\r\n" + valid + "\r\nRETURN\r\n", "", "Core");
                Assert.Equal(OracleVerdict.Ok, oracle.Antlr);
                Assert.Equal(OracleVerdict.Ok, oracle.New);
            }
        }

        /// <summary>USING is a soft keyword: followed by anything but a declaration keyword it is a name.</summary>
        [Theory]
        [InlineData("using := 1", "Assignment[Name, Literal]")]
        [InlineData("using:Dispose()", "Invocation[MemberAccess(:)[Name, Name], Args(0)]")]
        [InlineData("using[1] := 2", "Assignment[ElementAccess[Name, Args(1)], Literal]")]
        public void UsingAsName_StaysExpression(string text, string shape)
        {
            foreach (var dialect in Dialects)
            {
                var statement = Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(Options(dialect), text));
                Assert.Equal(shape, TreeDump.Shape(statement.Expressions.Single()));
            }
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(OnlyStatement(Options("Core"), "LOCAL x := 1 AS INT"));
            Assert.Equal(XsSyntaxKind.None, local.UsingKeyword.Kind());
        }

        // ---- IS / ASTYPE ----

        public static IEnumerable<object[]> PatternForms() => WithModes(new (string, string)[]
        {
            ("o IS Foo VAR f .AND. f:X > 1", "Binary(.AND.)[Is[Name, Id(Foo) VAR f], Binary(>)[MemberAccess(:)[Name, Name], Literal]]"),
            ("o IS Foo", "Is[Name, Id(Foo)]"),
            ("o IS NULL", "Is[Name, NULL]"),
            ("o IS NOT NULL", "Is[Name, NOT NULL]"),
            ("o IS NOT Foo", "Is[Name, NOT Id(Foo)]"),
            ("o IS List<INT> VAR l", "Is[Name, Generic(List)<INT> VAR l]"),
            ("o IS System.IO.Stream VAR s", "Is[Name, Qualified(Qualified(Id(System).Id(IO)).Id(Stream)) VAR s]"),
            ("o:P IS STRING VAR s .OR. o ASTYPE Foo != NULL", "Binary(.OR.)[Is[MemberAccess(:)[Name, Name], STRING VAR s], Binary(!=)[AsType[Name, Id(Foo)], Literal]]"),
            ("-a IS INT", "Is[Unary(-)[Name], INT]"),
            ("a + b IS INT", "Binary(+)[Name, Is[Name, INT]]"),
            (".NOT. o IS Foo", "Unary(.NOT.)[Is[Name, Id(Foo)]]"),
            ("(o ASTYPE Foo):Bar", "MemberAccess(:)[Paren[AsType[Name, Id(Foo)]], Name]"),
        });

        [Theory, MemberData(nameof(PatternForms))]
        public void IsPattern_Forms(string dialect, string mode, string condition, string shape)
        {
            var statement = Assert.IsType<IfStatementSyntax>(OnlyStatement(Options(dialect), "IF " + condition + "\r\nENDIF", Mode(mode)));
            Assert.Equal(shape, TreeDump.Shape(statement.Condition));
        }

        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void IsPattern_InStatements(string dialect)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var assignment = Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(Options(dialect), "x := o ASTYPE Foo", mode));
                Assert.Equal("Assignment[Name, AsType[Name, Id(Foo)]]", TreeDump.Shape(assignment.Expressions.Single()));

                var doCase = Assert.IsType<DoCaseStatementSyntax>(OnlyStatement(Options(dialect),
                    "DO CASE\r\nCASE o IS Bar VAR b\r\nx(b)\r\nCASE o IS NULL\r\nENDCASE", mode));
                Assert.Equal(new[] { "Is[Name, Id(Bar) VAR b]", "Is[Name, NULL]" }, doCase.CaseClauses.Select(c => TreeDump.Shape(c.Condition)));

                var elseIf = Assert.IsType<IfStatementSyntax>(OnlyStatement(Options(dialect), "IF o IS NOT NULL\r\nELSEIF o IS Foo VAR f\r\nENDIF", mode));
                Assert.Equal("Is[Name, Id(Foo) VAR f]", TreeDump.Shape(elseIf.ElseIfClauses.Single().Condition));

                var ret = Assert.IsType<ReturnStatementSyntax>(OnlyStatement(Options(dialect), "RETURN o IS Foo VAR f .AND. f:Ok", mode));
                Assert.Equal("Binary(.AND.)[Is[Name, Id(Foo) VAR f], MemberAccess(:)[Name, Name]]", TreeDump.Shape(ret.Expression));
            }
        }

        [Fact]
        public void IsPattern_Fields()
        {
            var statement = Assert.IsType<IfStatementSyntax>(OnlyStatement(Options("Core"), "IF o IS Foo VAR f\r\nENDIF"));
            var pattern = Assert.IsType<IsPatternExpressionSyntax>(statement.Condition);
            Assert.Equal(XsSyntaxKind.IsPatternExpression, pattern.Kind());
            Assert.Equal("Name", TreeDump.Shape(pattern.Expression));
            Assert.Equal(XsSyntaxKind.IS, pattern.IsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, pattern.NotKeyword.Kind());
            Assert.Equal("Id(Foo)", TreeDump.Shape(pattern.Type));
            Assert.Equal(XsSyntaxKind.None, pattern.NullKeyword.Kind());
            Assert.Equal(XsSyntaxKind.VAR, pattern.VarKeyword.Kind());
            Assert.Equal("f", pattern.Designation.Text);

            var isNull = Assert.IsType<IsPatternExpressionSyntax>(Assert.IsType<IfStatementSyntax>(OnlyStatement(Options("Core"), "IF o IS NOT NULL\r\nENDIF")).Condition);
            Assert.Equal(XsSyntaxKind.FOX_NOT, isNull.NotKeyword.Kind());
            Assert.Null(isNull.Type);
            Assert.Equal(XsSyntaxKind.NULL, isNull.NullKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, isNull.VarKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, isNull.Designation.Kind());

            var asType = Assert.IsType<AsTypeExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(
                Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(Options("Core"), "x := o ASTYPE Foo")).Expressions.Single()).Right);
            Assert.Equal(XsSyntaxKind.AsTypeExpression, asType.Kind());
            Assert.Equal("Name", TreeDump.Shape(asType.Expression));
            Assert.Equal(XsSyntaxKind.ASTYPE, asType.AsTypeKeyword.Kind());
            Assert.Equal("Id(Foo)", TreeDump.Shape(asType.Type));
        }

        /// <summary>NOT in IS NOT is lexed as FOX_NOT in every dialect (the core keyword list of the lexer); .NOT. is LOGIC_NOT.</summary>
        [Theory]
        [InlineData(XSharpDialect.Core)]
        [InlineData(XSharpDialect.VO)]
        [InlineData(XSharpDialect.Vulcan)]
        [InlineData(XSharpDialect.Harbour)]
        [InlineData(XSharpDialect.XPP)]
        [InlineData(XSharpDialect.FoxPro)]
        public void IsNot_IsFoxNotInEveryDialect(XSharpDialect dialect)
        {
            var statement = Assert.IsType<IfStatementSyntax>(OnlyStatement(DialectOptions(dialect), "IF o IS NOT NULL .AND. .NOT. o IS Foo\r\nENDIF"));
            var and = Assert.IsType<BinaryExpressionSyntax>(statement.Condition);
            Assert.Equal(XsSyntaxKind.FOX_NOT, Assert.IsType<IsPatternExpressionSyntax>(and.Left).NotKeyword.Kind());
            Assert.Equal(XsSyntaxKind.LOGIC_NOT, Assert.IsType<UnaryExpressionSyntax>(and.Right).OperatorToken.Kind());
        }

        // ---- OUT arguments ----

        public static IEnumerable<object[]> ArgumentForms() => WithModes(new (string, string)[]
        {
            ("Int32.TryParse(s, OUT VAR n)", "Name; Out(Var n)"),
            ("Foo(OUT n AS INT)", "Out(n As INT)"),
            ("Foo(OUT NULL)", "Out(Null)"),
            ("Foo(OUT x)", "Out(Name)"),
            ("Foo(REF y)", "Ref(Name)"),
            ("Foo(1,, OUT VAR _)", "Literal; Empty; Out(Var _)"),
            ("Foo(OUT var)", "Out(Name)"),
            ("Foo(OUT n AS List<INT>, OUT VAR m, REF k)", "Out(n As Generic(List)<INT>); Out(Var m); Ref(Name)"),
            ("o:Get(OUT VAR a, OUT b AS STRING)", "Out(Var a); Out(b As STRING)"),
        });

        [Theory, MemberData(nameof(ArgumentForms))]
        public void OutArguments(string dialect, string mode, string text, string shapes)
        {
            var statement = Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(Options(dialect), text, Mode(mode)));
            var invocation = Assert.IsType<InvocationExpressionSyntax>(statement.Expressions.Single());
            Assert.Equal(shapes, string.Join("; ", invocation.Arguments.Select(TreeDump.Shape)));
        }

        /// <summary>The FoxPro M. prefix of the variable an OUT argument declares.</summary>
        [Fact]
        public void OutArguments_FoxMPrefix()
        {
            var statement = Assert.IsType<ExpressionStatementSyntax>(OnlyStatement(DialectOptions(XSharpDialect.FoxPro), "Foo(OUT VAR m.a, OUT m.b AS INT)"));
            var invocation = Assert.IsType<InvocationExpressionSyntax>(statement.Expressions.Single());
            Assert.Equal("Out(Var m.a); Out(m.b As INT)", string.Join("; ", invocation.Arguments.Select(TreeDump.Shape)));
        }

        [Fact]
        public void OutArguments_Fields()
        {
            var invocation = Assert.IsType<InvocationExpressionSyntax>(Assert.IsType<ExpressionStatementSyntax>(
                OnlyStatement(Options("Core"), "Foo(OUT VAR n, OUT m AS INT, OUT NULL)")).Expressions.Single());
            var outVar = invocation.Arguments[0];
            Assert.Equal(XsSyntaxKind.OUT, outVar.RefKindKeyword.Kind());
            Assert.Equal(XsSyntaxKind.VAR, outVar.VarKeyword.Kind());
            Assert.Equal("n", outVar.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, outVar.AsKeyword.Kind());
            Assert.Null(outVar.Type);
            Assert.Null(outVar.Expression);

            var outTyped = invocation.Arguments[1];
            Assert.Equal(XsSyntaxKind.None, outTyped.VarKeyword.Kind());
            Assert.Equal("m", outTyped.Identifier.Text);
            Assert.Equal(XsSyntaxKind.AS, outTyped.AsKeyword.Kind());
            Assert.Equal("INT", TreeDump.Shape(outTyped.Type));
            Assert.Null(outTyped.Expression);

            var outNull = invocation.Arguments[2];
            Assert.Equal(XsSyntaxKind.None, outNull.Identifier.Kind());
            Assert.Equal(XsSyntaxKind.NULL, Assert.IsType<LiteralExpressionSyntax>(outNull.Expression).Token.Kind());

            var creation = Assert.IsType<ObjectCreationExpressionSyntax>(Assert.IsType<ExpressionStatementSyntax>(
                OnlyStatement(Options("VO"), "Foo{OUT VAR n}")).Expressions.Single());
            Assert.Equal("Out(Var n)", TreeDump.Shape(creation.Arguments.Single()));
        }

        // ---- recovery ----

        [Theory]
        [InlineData("FOR LOCAL i := 1 AS")]
        [InlineData("FOREACH VAR")]
        [InlineData("FOR EACH x IN")]
        [InlineData("USING VAR r :=")]
        [InlineData("IF o IS Foo VAR")]
        [InlineData("Foo(OUT VAR")]
        [InlineData("Foo(OUT n AS")]
        [InlineData("FOREACH AWAIT")]
        [InlineData("IF o IS NOT")]
        [InlineData("x := o ASTYPE")]
        [InlineData("FOR LOCAL IMPLIED i :=")]
        public void Truncated_HaveDiagnostics(string lines)
        {
            foreach (var options in new[] { Options("Core"), DialectOptions(XSharpDialect.FoxPro) })
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var src = "FUNCTION F() AS VOID\n" + lines;
                    var tree = Parse(src, options, mode);
                    Assert.Equal(src, tree.Root.ToFullString());
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                }
            }
        }

        /// <summary>A FOR / FOREACH without its NEXT does not swallow the next member; the declaration keeps its local.</summary>
        [Fact]
        public void MissingNext_DoesNotSwallowNextMember()
        {
            var src = "CLASS C\r\nMETHOD M(c AS OBJECT) AS VOID\r\nFOR LOCAL i := 1 AS INT TO 3\r\nFOREACH VAR x IN c\r\nx()\r\nMETHOD N() AS VOID\r\nRETURN\r\nEND CLASS\r\n";
            var tree = Parse(src, Options("Core"));
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "M", "N" }, type.Members.Select(m => Assert.IsType<MethodDeclarationSyntax>(m).Identifier.Text));
            var forStatement = Assert.IsType<ForStatementSyntax>(Assert.IsType<MethodDeclarationSyntax>(type.Members[0]).Body.Statements.Single());
            Assert.True(forStatement.End.EndKeyword.IsMissing);
            Assert.IsType<ForeachStatementSyntax>(forStatement.Statements.Statements.Single());
        }

        // ---- IDE adapter ----

        private static IdeFile Adapt(string src, string dialect = "Core")
            => XsIdeAdapter.Build(src, "f.prg", new IdeOptions { Dialect = dialect, Blocks = true, Locals = true });

        private static string Describe(IdeLocal l)
            => $"{l.Name} {l.TypeName} {l.LocalKind} {l.Expression ?? "-"} {l.Span.StartLine}:{l.Span.StartColumn}-{l.Span.EndLine}:{l.Span.EndColumn}";

        /// <summary>
        /// Values as the statements_declarations goldens show them (XsParser's ParseForInlineLocals,
        /// ParseUsingDeclarationStatement, ParseForLocalDeclaration): IS T VAR x is a local of type T (LocalKind Var, span from IS to
        /// the name), OUT VAR x one of type $VAR$ (span from OUT), OUT x AS T one of type T (As, span from OUT to the type), USING
        /// VAR as VAR, FOR LOCAL x := e AS T with the type and the initializer as its expression (span from LOCAL to the type).
        /// The plain forms declare nothing: IS T, IS NULL, ASTYPE, OUT x, REF x, OUT NULL and the discard OUT VAR _.
        /// </summary>
        [Fact]
        public void Adapter_Locals()
        {
            var file = Adapt("FUNCTION F(o AS OBJECT, s AS STRING, c AS OBJECT) AS VOID\n"
                + "IF o IS Foo VAR f .AND. f:X > 1\nENDIF\n"
                + "IF o IS Foo .OR. o IS NOT NULL\nENDIF\n"
                + "x := o ASTYPE Foo\n"
                + "Int32.TryParse(s, OUT VAR n)\n"
                + "Foo(OUT m AS INT, OUT VAR _, OUT k, REF j, OUT NULL)\n"
                + "USING VAR r := Foo{}\n"
                + "FOR LOCAL i := 1 AS INT UPTO 10\nNEXT\n"
                + "FOR LOCAL e := 1 TO 3\nNEXT\n"
                + "FOREACH VAR v IN c\nNEXT\n"
                + "DO CASE\nCASE o IS Bar VAR b\nENDCASE\n");
            Assert.Equal(new[]
            {
                "f Foo Var - 1:5-1:16",
                "n $VAR$ Var - 6:18-6:26",
                "m INT As - 7:4-7:15",
                "r $VAR$ Var Foo{} 8:10-8:19",
                "i INT As 1 9:4-9:22",
                "e OBJECT As 1 TO 3 11:4-11:20",
                "v c Var c 13:12-13:17",
                "b Bar Var - 16:7-16:18",
            }, file.LocalsByEntity["|Function|F|0"].Select(Describe));
        }

        /// <summary>Q14 (not reproduced): FOR LOCAL / FOR IMPLIED loops are blocks like every FOR; FOREACH AWAIT too.</summary>
        [Fact]
        public void Adapter_Blocks()
        {
            var file = Adapt("FUNCTION F(n AS INT, c AS OBJECT) AS VOID\nFOR LOCAL i := 1 AS INT UPTO 10\nEXIT\nNEXT\nFOR IMPLIED j := 1 TO n\nNEXT j\n"
                + "FOREACH AWAIT VAR x IN c\nLOOP\nNEXT\n");
            Assert.Equal(new[] { "For@1:Exit/EXIT@2,Next/NEXT@3", "For@4:Next/NEXT@5", "Foreach@6:Loop/LOOP@7,Next/NEXT@8" },
                file.Blocks.Select(b => b.Keyword + "@" + b.Token.Line + ":" + string.Join(",", b.Children.Select(c => c.Keyword + "/" + c.Token.Type + "@" + c.Token.Line))));
        }

        /// <summary>
        /// statements_declarations_q14_q57: the Q14 and Q57 fixture-allowlist entries accept every extra block and every extra
        /// local of a function of that file (the format has no key), so the new side is pinned here: one closed FOR block per FOR
        /// LOCAL / FOR IMPLIED loop, which XsParser does not open (Q14), and the local r of IS NOT T VAR r, which XsParser does
        /// not declare (Q57).
        /// </summary>
        [Fact]
        public void QuirkFixture_NewSide()
        {
            var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, "statements_declarations_q14_q57.prg");
            var file = XsIdeAdapter.Build(System.IO.File.ReadAllText(path), "f.prg", new IdeOptions { Dialect = "Core", Blocks = true, Locals = true });
            Assert.Equal(new[] { "For@3:Next@5", "For@6:Next@8", "For@9:Next@11", "For@12:Next@14", "If@18:Endif@20", "For@27:Next@29" },
                file.Blocks.Select(b => b.Keyword + "@" + b.Token.Line + ":" + string.Join(",", b.Children.Select(c => c.Keyword + "@" + c.Token.Line))));
            Assert.Equal(new[] { "r System.IO.StringReader Var - 18:9-18:43" }, file.LocalsByEntity["|Function|Negated|0"].Select(Describe));
            Assert.Equal(new[] { "total", "a", "d", "e", "h" }, file.LocalsByEntity["|Function|Counters|0"].Select(l => l.Name));
        }

        /// <summary>The IDE fixtures parse without diagnostics and without opaque statements in both modes, every new form occurs.</summary>
        [Fact]
        public void Fixtures_HaveNoOpaqueStatements()
        {
            var kinds = new HashSet<XsSyntaxKind>();
            var nodes = new List<SyntaxNode>();
            foreach (var name in new[] { "statements_declarations", "statements_declarations_q14_q57" })
            {
                var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = Parse(System.IO.File.ReadAllText(path), Options("Core"), mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    kinds.UnionWith(tree.Root.DescendantNodes().Select(n => (XsSyntaxKind)n.RawKind));
                    nodes.AddRange(tree.Root.DescendantNodes());
                }
            }
            Assert.DoesNotContain(XsSyntaxKind.UdcStatement, kinds);
            Assert.Contains(XsSyntaxKind.IsPatternExpression, kinds);
            Assert.Contains(XsSyntaxKind.AsTypeExpression, kinds);
            Assert.Contains(nodes, n => n is LocalDeclarationStatementSyntax l && l.UsingKeyword.Kind() == XsSyntaxKind.USING);
            Assert.Contains(nodes, n => n is ForStatementSyntax f && f.Type != null);
            Assert.Contains(nodes, n => n is ForStatementSyntax f && f.VarKeyword.Kind() == XsSyntaxKind.IMPLIED && f.LocalKeyword.Kind() == XsSyntaxKind.LOCAL);
            Assert.Contains(nodes, n => n is ForeachStatementSyntax f && f.AwaitKeyword.Kind() == XsSyntaxKind.AWAIT);
            Assert.Contains(nodes, n => n is ArgumentSyntax a && a.VarKeyword.Kind() == XsSyntaxKind.VAR);
            Assert.Contains(nodes, n => n is ArgumentSyntax a && a.AsKeyword.Kind() == XsSyntaxKind.AS);
            Assert.Contains(nodes, n => n is IsPatternExpressionSyntax p && p.NotKeyword.Kind() == XsSyntaxKind.FOX_NOT);
        }
    }
}
