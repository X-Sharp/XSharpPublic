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
    /// LOCAL FUNCTION and LOCAL PROCEDURE (XSharp.g4 statement #localFunctionStmt, localfuncproc) in both parse modes:
    /// the local function is a statement of the enclosing member, its END FUNCTION / END PROCEDURE (ENDFUNC / ENDPROC where the
    /// lexer makes them keywords) ends only the local function, and the IDE adapter builds one LocalFunc /
    /// LocalProc entity per local function with its own locals.
    /// </summary>
    public class ParserLocalFunctionTests
    {
        private static readonly string[] Dialects = { "Core", "VO" };

        private static XSharpParseOptions Options(string dialect) => XsIdeAdapter.ParseOptionsFor(dialect);

        private static XSharpParseOptions DialectOptions(XSharpDialect dialect)
            => XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = dialect });

        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        private static XsParseMode Mode(string mode) => (XsParseMode)Enum.Parse(typeof(XsParseMode), mode);

        /// <summary>Parses <paramref name="src"/>: no diagnostics, no skipped tokens, round trip.</summary>
        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions options, XsParseMode mode)
        {
            var tree = Parse(src, options, mode);
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.DoesNotContain(tree.Root.DescendantTrivia(), t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
            return tree;
        }

        private static string Shapes(StatementBlockSyntax body) => string.Join(" | ", body.Statements.Select(TreeDump.Shape));

        // ---- the local function's END ends only the local function ----

        private const string ClassWithEnd =
            "CLASS C\r\n" +
            "    METHOD M() AS VOID\r\n" +
            "        LOCAL FUNCTION Twice(n AS INT) AS INT\r\n" +
            "            RETURN n * 2\r\n" +
            "        END FUNCTION\r\n" +
            "        ? Twice(2)\r\n" +
            "    METHOD N() AS VOID\r\n" +
            "        RETURN\r\n" +
            "END CLASS\r\n";

        [Theory]
        [InlineData("Core", "Ide")]
        [InlineData("Core", "Compiler")]
        [InlineData("VO", "Ide")]
        [InlineData("VO", "Compiler")]
        public void LocalFunction_InMethod(string dialect, string mode)
        {
            var tree = ParseClean(ClassWithEnd, Options(dialect), Mode(mode));
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "M", "N" }, type.Members.Select(m => Assert.IsType<MethodDeclarationSyntax>(m).Identifier.Text));
            Assert.False(type.End!.EndKeyword.IsMissing);
            var m = (MethodDeclarationSyntax)type.Members[0];
            Assert.Equal("LOCAL FUNCTION Twice(1) AS INT Body(1) END FUNCTION | ?[Invocation[Name, Args(1)]]", Shapes(m.Body));
        }

        /// <summary>
        /// A VO class without END CLASS and its METHOD ... CLASS members: the local procedure's END PROCEDURE ends only the local
        /// procedure, the method goes on, the next METHOD is still a member of the class, the FUNCTION behind them ends it.
        /// </summary>
        [Theory]
        [InlineData("Ide")]
        [InlineData("Compiler")]
        public void LocalFunction_InVoClassWithoutEndClass(string mode)
        {
            var src =
                "CLASS C\r\n" +
                "    EXPORT n AS INT\r\n" +
                "METHOD M() AS VOID CLASS C\r\n" +
                "    LOCAL PROCEDURE Show(s AS STRING)\r\n" +
                "        ? s\r\n" +
                "    END PROCEDURE\r\n" +
                "    Show(\"x\")\r\n" +
                "    RETURN\r\n" +
                "METHOD N() AS VOID CLASS C\r\n" +
                "    RETURN\r\n" +
                "FUNCTION F() AS VOID\r\n" +
                "    RETURN\r\n";
            var tree = Parse(src, Options("VO"), Mode(mode));
            Assert.Equal(src, tree.Root.ToFullString());
            // the one diagnostic of every VO class without END CLASS (its missing ENDCLASS), nothing from the local procedure
            Assert.Contains("'END CLASS' expected", Assert.Single(tree.GetParseDiagnostics()).GetMessage());
            Assert.Equal(2, tree.Root.Members.Count);
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.True(type.End!.EndKeyword.IsMissing);
            Assert.Equal(new[] { "n", "M", "N" }, type.Members.Select(m => m is MethodDeclarationSyntax method ? method.Identifier.Text
                : Assert.IsType<FieldDeclarationSyntax>(m).Declarators.Single().Identifier.Text));
            Assert.Equal("LOCAL PROCEDURE Show(1) Body(1) END PROCEDURE | ExpressionStatement | ReturnStatement",
                Shapes(((MethodDeclarationSyntax)type.Members[1]).Body));
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
        }

        /// <summary>In a FUNCTION the local function takes the first END FUNCTION, the function its own.</summary>
        [Theory]
        [InlineData("Core", "Ide")]
        [InlineData("Core", "Compiler")]
        [InlineData("VO", "Ide")]
        [InlineData("VO", "Compiler")]
        public void LocalFunction_InFunction(string dialect, string mode)
        {
            var src =
                "FUNCTION Outer(a AS INT) AS INT\r\n" +
                "    LOCAL FUNCTION Inner(b AS INT) AS INT\r\n" +
                "        LOCAL FUNCTION Deepest(c AS INT) AS INT\r\n" +
                "            RETURN c\r\n" +
                "        END FUNCTION\r\n" +
                "        RETURN Deepest(b)\r\n" +
                "    END FUNCTION\r\n" +
                "    RETURN Inner(a)\r\n" +
                "END FUNCTION\r\n" +
                "PROCEDURE Next()\r\n" +
                "    RETURN\r\n";
            var tree = ParseClean(src, Options(dialect), Mode(mode));
            Assert.Equal(2, tree.Root.Members.Count);
            var outer = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            Assert.NotNull(outer.End);
            Assert.Equal("END FUNCTION\r\n", outer.End!.ToString());
            Assert.Equal("LOCAL FUNCTION Inner(1) AS INT Body(2) END FUNCTION | ReturnStatement", Shapes(outer.Body));
            var inner = Assert.IsType<LocalFunctionStatementSyntax>(outer.Body.Statements[0]);
            Assert.Equal("LOCAL FUNCTION Deepest(1) AS INT Body(1) END FUNCTION | ReturnStatement", Shapes(inner.Body));
        }

        // ---- forms ----

        public static IEnumerable<object[]> Forms()
        {
            var forms = new (string Text, string Shape)[]
            {
                ("LOCAL PROCEDURE P()\r\n? 1\r\nEND PROCEDURE", "LOCAL PROCEDURE P(0) Body(1) END PROCEDURE"),
                ("ASYNC LOCAL FUNCTION F() AS Task\r\nTask.Delay(1):Wait()\r\nEND FUNCTION", "ASYNC LOCAL FUNCTION F(0) AS Id(Task) Body(1) END FUNCTION"),
                ("UNSAFE LOCAL FUNCTION F(p AS INT PTR) AS INT\r\nRETURN p[1]\r\nEND FUNCTION", "UNSAFE LOCAL FUNCTION F(1) AS INT Body(1) END FUNCTION"),
                ("UNSAFE ASYNC LOCAL PROCEDURE P()\r\nEND PROCEDURE", "UNSAFE ASYNC LOCAL PROCEDURE P(0) Body(0) END PROCEDURE"),
                ("LOCAL FUNCTION G<T>(x AS T) AS T WHERE T IS NEW()\r\nRETURN x\r\nEND FUNCTION", "LOCAL FUNCTION G<1>(1) AS Id(T) WHERE(1) Body(1) END FUNCTION"),
                ("LOCAL FUNCTION Inc(n AS INT) AS INT => n + 1\r\nEND FUNCTION", "LOCAL FUNCTION Inc(1) AS INT Arrow[Binary(+)[Name, Literal]] Body(0) END FUNCTION"),
                ("LOCAL PROCEDURE P(s AS STRING) STRICT\r\nEND PROCEDURE", "LOCAL PROCEDURE P(1) STRICT Body(0) END PROCEDURE"),
                ("LOCAL FUNCTION F\r\nRETURN 1\r\nEND FUNCTION", "LOCAL FUNCTION F Body(1) END FUNCTION"),
                ("local function f() as int\r\nreturn 1\r\nend function", "LOCAL FUNCTION f(0) AS int Body(1) END FUNCTION"),
                // XSharp.g4: END funcproctype, either keyword closes either kind
                ("LOCAL FUNCTION F() AS INT\r\nRETURN 1\r\nEND PROCEDURE", "LOCAL FUNCTION F(0) AS INT Body(1) END PROCEDURE"),
                ("LOCAL FUNCTION F() AS INT\r\nIF TRUE\r\nRETURN 1\r\nENDIF\r\nRETURN 2\r\nEND FUNCTION", "LOCAL FUNCTION F(0) AS INT Body(2) END FUNCTION"),
                ("LOCAL FUNCTION Outer() AS INT\r\nLOCAL FUNCTION Inner() AS INT\r\nRETURN 1\r\nEND FUNCTION\r\nRETURN Inner()\r\nEND FUNCTION",
                    "LOCAL FUNCTION Outer(0) AS INT Body(2) END FUNCTION"),
            };
            return from dialect in Dialects
                   from mode in Modes
                   from form in forms
                   select new object[] { dialect, mode.ToString(), form.Text, form.Shape };
        }

        [Theory, MemberData(nameof(Forms))]
        public void LocalProcedure_AndModifiers(string dialect, string mode, string text, string shape)
        {
            var src = "FUNCTION F() AS VOID\r\n" + text + "\r\nRETURN\r\n";
            var tree = ParseClean(src, Options(dialect), Mode(mode));
            var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body;
            Assert.Equal(2, body.Statements.Count);
            Assert.Equal(shape, TreeDump.Shape(Assert.IsType<LocalFunctionStatementSyntax>(body.Statements[0])));
            Assert.Equal(text + "\r\n", body.Statements[0].ToFullString());
        }

        /// <summary>ENDFUNC and ENDPROC: keywords in FoxPro only (the compiler's lexer).</summary>
        [Theory]
        [InlineData("LOCAL FUNCTION G<T>(x AS T) AS T WHERE T IS NEW()\r\nRETURN x\r\nENDFUNC", "LOCAL FUNCTION G<1>(1) AS Id(T) WHERE(1) Body(1) ENDFUNC")]
        [InlineData("LOCAL PROCEDURE P()\r\n? 1\r\nENDPROC", "LOCAL PROCEDURE P(0) Body(1) ENDPROC")]
        [InlineData("LOCAL PROCEDURE P()\r\nENDFUNC", "LOCAL PROCEDURE P(0) Body(0) ENDFUNC")]
        [InlineData("local function f()\r\nendfunc", "LOCAL FUNCTION f(0) Body(0) ENDFUNC")]
        public void OneWordEnds_FoxPro(string text, string shape)
        {
            foreach (var mode in Modes)
            {
                var src = "FUNCTION F() AS VOID\r\n" + text + "\r\nRETURN\r\n";
                var tree = ParseClean(src, DialectOptions(XSharpDialect.FoxPro), mode);
                var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body;
                Assert.Equal(2, body.Statements.Count);
                Assert.Equal(shape, TreeDump.Shape(body.Statements[0]));
            }
        }

        /// <summary>In Core and VO ENDFUNC is a name: the local function has no END (one diagnostic) and ends at the next member.</summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void OneWordEnds_AreNamesInCoreAndVo(string dialect)
        {
            var src = "FUNCTION F() AS VOID\r\nLOCAL FUNCTION G() AS INT\r\nRETURN 1\r\nENDFUNC\r\nFUNCTION H() AS VOID\r\nRETURN\r\n";
            var tree = Parse(src, Options(dialect));
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.Equal(2, tree.Root.Members.Count);
            var local = Assert.IsType<LocalFunctionStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]).Body.Statements.Single());
            Assert.True(local.End.EndKeyword.IsMissing);
            Assert.Equal("ReturnStatement | ExpressionStatement", Shapes(local.Body));
            Assert.Single(tree.GetParseDiagnostics());
        }

        [Fact]
        public void LocalFunction_Fields()
        {
            var src = "FUNCTION F() AS VOID\r\nASYNC UNSAFE LOCAL FUNCTION G<T>(x AS T, y AS INT) AS T WHERE T IS NEW() STRICT\r\nRETURN x\r\nEND FUNCTION\r\n";
            var tree = ParseClean(src, Options("Core"), XsParseMode.Ide);
            var local = Assert.IsType<LocalFunctionStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.Single());
            Assert.Equal(new[] { XsSyntaxKind.ASYNC, XsSyntaxKind.UNSAFE }, local.Modifiers.Select(t => t.Kind()));
            Assert.Equal(XsSyntaxKind.LOCAL, local.LocalKeyword.Kind());
            Assert.Equal(XsSyntaxKind.FUNCTION, local.Keyword.Kind());
            Assert.Equal("G", local.Identifier.Text);
            Assert.Equal("T", local.TypeParameterList!.Parameters.Single().Identifier.Text);
            Assert.Equal(new[] { "x", "y" }, local.ParameterList!.Parameters.Select(p => p.Identifier.Text));
            Assert.Equal(XsSyntaxKind.AS, local.AsKeyword.Kind());
            Assert.Equal("Id(T)", TreeDump.Shape(local.ReturnType));
            Assert.Single(local.ConstraintClauses);
            Assert.Equal(XsSyntaxKind.STRICT, local.CallingConvention.Kind());
            Assert.Null(local.ExpressionBody);
            Assert.Equal(XsSyntaxKind.EOS, local.Eos.Kind());
            Assert.Equal("RETURN x\r\n", local.Body.ToFullString());
            Assert.Equal(XsSyntaxKind.END, local.End.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.FUNCTION, local.End.TrailingToken.Kind());
            Assert.Equal(XsSyntaxKind.LocalFunctionStatement, local.Kind());

            var plain = Assert.IsType<LocalFunctionStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(
                ParseClean("FUNCTION F() AS VOID\r\nLOCAL PROCEDURE P\r\nEND PROCEDURE\r\n", Options("VO"), XsParseMode.Ide).Root.Members.Single()).Body.Statements.Single());
            Assert.Empty(plain.Modifiers);
            Assert.Equal(XsSyntaxKind.PROCEDURE, plain.Keyword.Kind());
            Assert.Null(plain.TypeParameterList);
            Assert.Null(plain.ParameterList);
            Assert.Equal(XsSyntaxKind.None, plain.AsKeyword.Kind());
            Assert.Null(plain.ReturnType);
            Assert.Empty(plain.ConstraintClauses);
            Assert.Equal(XsSyntaxKind.None, plain.CallingConvention.Kind());
        }

        /// <summary>A local function anywhere a statement goes: inside an IF block and in a property GET body.</summary>
        [Theory]
        [InlineData("Ide")]
        [InlineData("Compiler")]
        public void LocalFunction_InBlocksAndAccessors(string mode)
        {
            var src =
                "CLASS C\r\n" +
                "    METHOD M(x AS LOGIC) AS VOID\r\n" +
                "        IF x\r\n" +
                "            LOCAL FUNCTION F() AS INT\r\n" +
                "                RETURN 1\r\n" +
                "            END FUNCTION\r\n" +
                "            ? F()\r\n" +
                "        ENDIF\r\n" +
                "    PROPERTY P AS INT\r\n" +
                "        GET\r\n" +
                "            LOCAL FUNCTION G() AS INT\r\n" +
                "                RETURN 2\r\n" +
                "            END FUNCTION\r\n" +
                "            RETURN G()\r\n" +
                "        END GET\r\n" +
                "    END PROPERTY\r\n" +
                "END CLASS\r\n";
            var tree = ParseClean(src, Options("Core"), Mode(mode));
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(2, type.Members.Count);
            var ifStatement = Assert.IsType<IfStatementSyntax>(Assert.IsType<MethodDeclarationSyntax>(type.Members[0]).Body.Statements.Single());
            Assert.Equal("LOCAL FUNCTION F(0) AS INT Body(1) END FUNCTION | ?[Invocation[Name, Args(0)]]", Shapes(ifStatement.Statements));
            var get = Assert.IsType<PropertyDeclarationSyntax>(type.Members[1]).Accessors.Single();
            Assert.Equal("LOCAL FUNCTION G(0) AS INT Body(1) END FUNCTION | ReturnStatement", Shapes(get.Body!));
        }

        /// <summary>
        /// The END FUNCTION of a local function does not stop the scan for the END line of the enclosing class: a CLASS behind it
        /// is still a nested type.
        /// </summary>
        [Theory]
        [InlineData("Ide")]
        [InlineData("Compiler")]
        public void LocalFunction_BeforeNestedType(string mode)
        {
            var src =
                "CLASS Outer\r\n" +
                "    METHOD M() AS VOID\r\n" +
                "        LOCAL FUNCTION F() AS INT\r\n" +
                "            RETURN 1\r\n" +
                "        END FUNCTION\r\n" +
                "    CLASS Inner\r\n" +
                "    END CLASS\r\n" +
                "    METHOD N() AS VOID\r\n" +
                "END CLASS\r\n";
            var tree = ParseClean(src, Options("Core"), Mode(mode));
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "MethodDeclaration", "ClassDeclaration", "MethodDeclaration" }, type.Members.Select(m => m.Kind().ToString()));
        }

        /// <summary>ASYNC as a name stays an expression; a modifier list is a local function only in front of LOCAL FUNCTION/PROCEDURE.</summary>
        [Theory]
        [InlineData("async := 1", "ExpressionStatement")]
        [InlineData("async:Foo()", "ExpressionStatement")]
        [InlineData("LOCAL fn := 1 AS INT", "LocalDeclarationStatement")]
        public void SoftKeywords_StayStatements(string text, string kind)
        {
            foreach (var mode in Modes)
            {
                var tree = ParseClean("FUNCTION F() AS VOID\r\n" + text + "\r\n", Options("Core"), mode);
                Assert.Equal(kind, Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.Single().Kind().ToString());
            }
        }

        // ---- recovery ----

        /// <summary>A local function without its END line: one diagnostic, its body ends at the next member, the class keeps its members.</summary>
        [Theory]
        [InlineData("Core", "Ide")]
        [InlineData("Core", "Compiler")]
        [InlineData("VO", "Ide")]
        [InlineData("VO", "Compiler")]
        public void LocalFunction_MissingEnd(string dialect, string mode)
        {
            var src =
                "CLASS C\r\n" +
                "    METHOD M() AS VOID\r\n" +
                "        LOCAL FUNCTION F() AS INT\r\n" +
                "            RETURN 1\r\n" +
                "    METHOD N() AS VOID\r\n" +
                "        RETURN\r\n" +
                "END CLASS\r\n";
            var tree = Parse(src, Options(dialect), Mode(mode));
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.Single(tree.GetParseDiagnostics());
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(new[] { "M", "N" }, type.Members.Select(m => Assert.IsType<MethodDeclarationSyntax>(m).Identifier.Text));
            var local = Assert.IsType<LocalFunctionStatementSyntax>(((MethodDeclarationSyntax)type.Members[0]).Body.Statements.Single());
            Assert.True(local.End.EndKeyword.IsMissing);
            Assert.Equal("ReturnStatement", Shapes(local.Body));
            Assert.False(type.End!.EndKeyword.IsMissing);
        }

        /// <summary>
        /// In a FUNCTION a local function without its own END takes the function's END FUNCTION (as ANTLR); the function then has no
        /// END line, which is optional, and the next FUNCTION is still a member.
        /// </summary>
        [Fact]
        public void LocalFunction_MissingEnd_TakesTheFunctionsEnd()
        {
            var src = "FUNCTION F() AS VOID\r\nLOCAL FUNCTION G() AS INT\r\nRETURN 1\r\n? 2\r\nEND FUNCTION\r\nFUNCTION H() AS VOID\r\nRETURN\r\n";
            var tree = ParseClean(src, Options("Core"), XsParseMode.Ide);
            Assert.Equal(2, tree.Root.Members.Count);
            var f = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Null(f.End);
            var local = Assert.IsType<LocalFunctionStatementSyntax>(f.Body.Statements.Single());
            Assert.Equal("ReturnStatement | ?[Literal]", Shapes(local.Body));
            Assert.False(local.End.EndKeyword.IsMissing);
        }

        /// <summary>
        /// A LOCAL FUNCTION that follows a ';' line continuation is no statement start (the text is
        /// one logical line with the statement before it): no LocalFunctionStatement, tokens skipped with diagnostics in both modes, and
        /// the adapter builds no LocalFunc entity for it (XsParser reads the line the same way: no local entity either).
        /// </summary>
        [Fact]
        public void LocalFunction_AfterContinuation_IsNoStatementStart()
        {
            var src = "FUNCTION Joined() AS INT\r\n    LOCAL n := 1 AS INT;\r\n    LOCAL FUNCTION Hidden() AS INT\r\n        RETURN 4\r\n    END FUNCTION\r\n    RETURN n\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, Options("Core"), mode);
                Assert.Equal(src, tree.Root.ToFullString());
                Assert.Empty(tree.Root.DescendantNodes().OfType<LocalFunctionStatementSyntax>());
                Assert.NotEmpty(tree.GetParseDiagnostics());
            }
            var file = Adapt(src);
            Assert.DoesNotContain(file.Entities, e => e.Kind is "LocalFunc" or "LocalProc");
        }

        /// <summary>
        /// (Documented at <c>ScanTypeEnds</c>.) A nested type whose method has a LOCAL FUNCTION without
        /// END, then the next method and a stray END FUNCTION. Recovery only: the parse terminates, the text round-trips, both methods
        /// are members of the inner type and the incremental reparse equals the full parse.
        /// </summary>
        [Fact]
        public void LocalFunction_WithoutEnd_BeforeNextMember_StrayEndFunction()
        {
            const string src =
                "CLASS Outer\r\n" +
                "CLASS Inner\r\n" +
                "METHOD A() AS VOID\r\n" +
                "LOCAL FUNCTION L() AS VOID\r\n" +
                "METHOD B() AS VOID\r\n" +
                "END FUNCTION\r\n" +
                "END CLASS\r\n" +
                "END CLASS\r\n";
            foreach (var mode in Modes)
            {
                var tree = Parse(src, Options("Core"), mode);
                Assert.Equal(src, tree.Root.ToFullString());
                var inner = tree.Root.DescendantNodes().OfType<TypeDeclarationSyntax>().Single(t => t.Identifier.Text == "Inner");
                Assert.Equal(new[] { "A", "B" }, inner.Members.OfType<MethodDeclarationSyntax>().Select(m => m.Identifier.Text));
                Assert.NotEmpty(tree.GetParseDiagnostics());
                var edited = (XsSyntaxTree)tree.WithChangedText(tree.Text.WithChanges(new LanguageService.CodeAnalysis.Text.TextChange(new LanguageService.CodeAnalysis.Text.TextSpan(src.IndexOf("METHOD B", StringComparison.Ordinal) + 8, 0), "x")));
                Assert.Equal(TreeDump.Full(XsSyntaxTree.ParseText(edited.Text, Options("Core"), mode).Root), TreeDump.Full(edited.Root));
            }
        }

        [Theory]
        [InlineData("LOCAL FUNCTION")]
        [InlineData("LOCAL FUNCTION F(")]
        [InlineData("LOCAL FUNCTION F() AS")]
        [InlineData("LOCAL PROCEDURE P()\nRETURN\nEND")]
        [InlineData("ASYNC LOCAL PROCEDURE")]
        [InlineData("LOCAL FUNCTION F<")]
        [InlineData("LOCAL FUNCTION F() WHERE")]
        [InlineData("LOCAL FUNCTION F() =>")]
        [InlineData("LOCAL FUNCTION F()\nIF x\nEND FUNCTION")]
        public void Truncated_HaveDiagnostics(string lines)
        {
            foreach (var options in new[] { Options("Core"), DialectOptions(XSharpDialect.FoxPro) })
            {
                foreach (var mode in Modes)
                {
                    var src = "FUNCTION F() AS VOID\n" + lines;
                    var tree = Parse(src, options, mode);
                    Assert.Equal(src, tree.Root.ToFullString());
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                }
            }
        }

        // ---- IDE adapter ----

        private static IdeFile Adapt(string src, string dialect = "Core")
            => XsIdeAdapter.Build(src, "f.prg", new IdeOptions { Dialect = dialect, Blocks = true, Locals = true });

        private static string Describe(IdeEntity e)
            => $"{e.Kind} {e.Name} parent={e.ParentPath ?? "-"} ns={e.Namespace ?? "-"} [{string.Join(",", e.Modifiers)}] {e.TypeName} "
                + $"{e.Span.StartLine}:{e.Span.StartColumn}-{e.Span.EndLine}:{e.Span.EndColumn} {{{string.Join(" ", e.BlockTokens.Select(t => t.Type))}}}";

        /// <summary>
        /// One LocalFunc / LocalProc entity per local function after its member, as the goldens show them (XsParser.ParseLocalFuncProc):
        /// the member's ParentPath, Namespace the member's FullName (the enclosing local function's for a nested one), the modifiers
        /// with Private and without Public, the span from the first token to the END line's second token, the block tokens from the
        /// modifiers to the END line. The enclosing member keeps its span.
        /// </summary>
        [Fact]
        public void Adapter_Entities()
        {
            var file = Adapt(
                "CLASS C\n" +
                "    METHOD M() AS VOID\n" +
                "        ASYNC LOCAL FUNCTION Twice(n AS INT) AS INT\n" +
                "            LOCAL FUNCTION Inner() AS INT\n" +
                "                RETURN 1\n" +
                "            END FUNCTION\n" +
                "            RETURN n * 2\n" +
                "        END FUNCTION\n" +
                "        ? Twice(2)\n" +
                "    METHOD N() AS VOID\n" +
                "        LOCAL PROCEDURE P() STRICT\n" +
                "        END PROCEDURE\n" +
                "END CLASS\n");
            Assert.Equal(new[]
            {
                "Class C parent=- ns=- [Public] USUAL 0:0-12:9 {CLASS END CLASS}",
                "Method M parent=C ns=- [Public] VOID 1:4-8:19 {METHOD}",
                "LocalFunc Twice parent=C ns=C.M [Async,Private] INT 2:8-7:20 {ASYNC LOCAL FUNCTION END FUNCTION}",
                "LocalFunc Inner parent=C ns=C.M.Twice [Private] INT 3:12-5:24 {LOCAL FUNCTION END FUNCTION}",
                "Method N parent=C ns=- [Public] VOID 9:4-11:21 {METHOD}",
                "LocalProc P parent=C ns=C.N [Private] USUAL 10:8-11:21 {LOCAL PROCEDURE END PROCEDURE}",
            }, file.Entities.Select(Describe));
            var p = file.Entities.Single(e => e.Name == "P");
            Assert.Equal("Strict", p.CallingConvention);
            Assert.Equal("LOCAL PROCEDURE P() STRICT", p.SourceCode);
            Assert.Equal(new[] { "n INT As" }, file.Entities.Single(e => e.Name == "Twice").Parameters.Select(x => x.Name + " " + x.TypeName + " " + x.ParamKind));
        }

        /// <summary>
        /// Local functions in a constructor and in a GET body (XsParser: Namespace C..ctor and C.P, the member's FullName). Q61, not
        /// reproduced: XsParser loses the END GET child of the GET block, it clears its block stack at the local function.
        /// </summary>
        [Fact]
        public void Adapter_ConstructorAndAccessor()
        {
            var file = Adapt(
                "CLASS C\n" +
                "    CONSTRUCTOR()\n" +
                "        LOCAL PROCEDURE Setup()\n" +
                "            LOCAL k := 1 AS INT\n" +
                "        END PROCEDURE\n" +
                "        Setup()\n" +
                "    PROPERTY P AS INT\n" +
                "        GET\n" +
                "            LOCAL FUNCTION G() AS INT\n" +
                "                RETURN 2\n" +
                "            END FUNCTION\n" +
                "            RETURN G()\n" +
                "        END GET\n" +
                "    END PROPERTY\n" +
                "    METHOD N() AS VOID\n" +
                "        RETURN\n" +
                "END CLASS\n");
            Assert.Equal(string.Join("\n", new[]
            {
                "Class C parent=- ns=- [Public] USUAL 0:0-16:9 {CLASS END CLASS}",
                "Constructor .ctor parent=C ns=- [Public] USUAL 1:4-5:16 {CONSTRUCTOR}",
                "LocalProc Setup parent=C ns=C..ctor [Private] USUAL 2:8-4:21 {LOCAL PROCEDURE END PROCEDURE}",
                "Property P parent=C ns=- [Public] INT 6:4-13:17 {PROPERTY END PROPERTY}",
                "LocalFunc G parent=C ns=C.P [Private] INT 8:12-10:24 {LOCAL FUNCTION END FUNCTION}",
                "Method N parent=C ns=- [Public] VOID 14:4-15:14 {METHOD}",
            }), string.Join("\n", file.Entities.Select(Describe)));
            Assert.Empty(file.LocalsByEntity["C|Constructor|.ctor|0"]);
            Assert.Equal(new[] { "k" }, file.LocalsByEntity["C|LocalProc|Setup|0"].Select(l => l.Name));
            Assert.Equal(new[] { "Get@7:End Get@12,End Get@12" },
                file.Blocks.Select(b => b.Keyword + "@" + b.Token.Line + ":" + string.Join(",", b.Children.Select(c => c.Keyword + "@" + c.Token.Line))));
        }

        /// <summary>
        /// The locals of a local function belong to it, keyed by its entity; the enclosing member does not get them (Q59, not
        /// reproduced: XsParser's locals pass reads the member's whole source, local functions included).
        /// </summary>
        [Fact]
        public void Adapter_Locals_BelongToTheLocalFunction()
        {
            var file = Adapt(
                "FUNCTION F(a AS INT) AS INT\n" +
                "    LOCAL total := a AS INT\n" +
                "    LOCAL FUNCTION G(n AS INT) AS INT\n" +
                "        LOCAL doubled := n * 2 AS INT\n" +
                "        LOCAL PROCEDURE H()\n" +
                "            VAR inner := 1\n" +
                "        END PROCEDURE\n" +
                "        FOREACH VAR x IN List<INT>{}\n" +
                "        NEXT\n" +
                "        RETURN doubled\n" +
                "    END FUNCTION\n" +
                "    LOCAL after := G(total) AS INT\n" +
                "    RETURN after\n" +
                "CLASS C\n" +
                "    METHOD M() AS VOID\n" +
                "        LOCAL PROCEDURE P()\n" +
                "            LOCAL i := 1 AS INT\n" +
                "        END PROCEDURE\n" +
                "        LOCAL j := 2 AS INT\n" +
                "END CLASS\n");
            string Names(string key) => string.Join(",", file.LocalsByEntity[key].Select(l => l.Name));
            Assert.Equal("total,after", Names("|Function|F|0"));
            Assert.Equal("doubled,x", Names("|LocalFunc|G|0"));
            Assert.Equal("inner", Names("|LocalProc|H|0"));
            Assert.Equal("j", Names("C|Method|M|0"));
            Assert.Equal("i", Names("C|LocalProc|P|0"));
        }

        /// <summary>The blocks inside a local function are blocks of the file; an EXIT in its loop belongs to that loop, not to one around the local function.</summary>
        [Fact]
        public void Adapter_Blocks()
        {
            var file = Adapt(
                "FUNCTION F() AS VOID\n" +
                "    WHILE TRUE\n" +
                "        LOCAL FUNCTION G() AS INT\n" +
                "            IF TRUE\n" +
                "                RETURN 1\n" +
                "            ENDIF\n" +
                "            EXIT\n" +
                "        END FUNCTION\n" +
                "        LOOP\n" +
                "    ENDDO\n");
            Assert.Equal(new[] { "While@1:Loop@8,Enddo@9", "If@3:Endif@5" },
                file.Blocks.Select(b => b.Keyword + "@" + b.Token.Line + ":" + string.Join(",", b.Children.Select(c => c.Keyword + "@" + c.Token.Line))));
        }

        /// <summary>
        /// local_functions_q59_q62: the Q59, Q60 and Q62 fixture-allowlist entries accept the differing locals, spans and namespaces
        /// of that file (the format has no key), so the new side is pinned here: the local functions' locals belong to them (Q59),
        /// the function whose last entity is a local procedure ends at the end of the file (Q60), the Namespace of a local function
        /// in a class in a namespace is the member's final FullName (Q62). The file also holds Q28 / Q40 (WHERE T IS NEW()) and Q4.
        /// </summary>
        [Fact]
        public void QuirkFixture_NewSide()
        {
            var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, "local_functions_q59_q62.prg");
            var file = XsIdeAdapter.Build(System.IO.File.ReadAllText(path), "f.prg", new IdeOptions { Dialect = "Core", Blocks = true, Locals = true });
            string Names(string key) => string.Join(",", file.LocalsByEntity[key].Select(l => l.Name));
            Assert.Equal("cResult", Names("|Function|Load|0"));
            Assert.Equal("cTrim,ch", Names("|LocalFunc|Clean|0"));
            Assert.Equal("nTotal", Names("|Function|Tail|0"));
            Assert.Equal("nStep", Names("|LocalProc|Accumulate|0"));
            Assert.Equal("", Names("|Function|Make|0"));
            Assert.Equal("", Names("|LocalFunc|Create|0"));
            var tail = file.Entities.Single(e => e.Name == "Tail");
            Assert.Equal("32:0-40:0", $"{tail.Span.StartLine}:{tail.Span.StartColumn}-{tail.Span.EndLine}:{tail.Span.EndColumn}");
            Assert.Equal("Fixture.Locals.Holder.Run", file.Entities.Single(e => e.Name == "Twice").Namespace);
            Assert.Empty(file.LocalsByEntity["Holder|Method|Run|0"]);
        }

        /// <summary>
        /// The IDE fixtures parse without opaque statements in both modes and without diagnostics, apart from the missing END CLASS of
        /// the VO class; every form occurs.
        /// </summary>
        [Fact]
        public void Fixtures_HaveNoOpaqueStatements()
        {
            var nodes = new List<SyntaxNode>();
            foreach (var (name, dialect) in new[] { ("local_functions", "Core"), ("vo_local_functions", "VO"), ("local_functions_q59_q62", "Core") })
            {
                var path = System.IO.Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
                foreach (var mode in Modes)
                {
                    var tree = Parse(System.IO.File.ReadAllText(path), Options(dialect), mode);
                    var diagnostics = tree.GetParseDiagnostics().Select(d => d.GetMessage()).ToList();
                    if (dialect == "VO")
                    {
                        Assert.Contains("'END CLASS' expected", Assert.Single(diagnostics));
                    }
                    else
                    {
                        Assert.Empty(diagnostics);
                    }
                    nodes.AddRange(tree.Root.DescendantNodes());
                }
            }
            Assert.DoesNotContain(nodes, n => (XsSyntaxKind)n.RawKind == XsSyntaxKind.UdcStatement);
            var locals = nodes.OfType<LocalFunctionStatementSyntax>().ToList();
            Assert.Contains(locals, f => f.Keyword.Kind() == XsSyntaxKind.PROCEDURE);
            Assert.Contains(locals, f => f.Modifiers.Any(t => t.Kind() == XsSyntaxKind.ASYNC));
            Assert.Contains(locals, f => f.Modifiers.Any(t => t.Kind() == XsSyntaxKind.UNSAFE));
            Assert.Contains(locals, f => f.TypeParameterList != null);
            Assert.Contains(locals, f => f.ConstraintClauses.Count > 0);
            Assert.Contains(locals, f => f.CallingConvention.Kind() != XsSyntaxKind.None);
            Assert.Contains(locals, f => f.ExpressionBody != null);
            Assert.Contains(locals, f => f.Parent?.Parent is ConstructorDeclarationSyntax);
            Assert.Contains(locals, f => f.Keyword.Text == "function");
            Assert.Contains(locals, f => f.Body.Statements.OfType<LocalFunctionStatementSyntax>().Any());
            Assert.Contains(locals, f => f.Parent?.Parent is MethodDeclarationSyntax m && m.ClassKeyword.Kind() == XsSyntaxKind.CLASS);
        }
    }
}
