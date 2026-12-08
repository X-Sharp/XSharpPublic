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
    /// Object and collection initializers behind a constructor call (XSharp.g4 primary #ctorCall with
    /// objectOrCollectioninitializer), anonymous types (CLASS { ... }, anonType) and block lambdas / multi-line codeblocks
    /// (codeblockCode: eos statementBlock) in both parse modes. An initializer follows only directly behind Type{...} on the same
    /// line; a literal array or codeblock anywhere else is unchanged.
    /// </summary>
    public class ParserInitializerTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        private static string Diagnostics(XsSyntaxTree tree)
            => string.Join("; ", tree.GetParseDiagnostics().Select(d => $"{d.Code}@{d.Location.SourceSpan.Start}+{d.Location.SourceSpan.Length}"));

        /// <summary>Parses a function with the statement as its only body line (both modes, no diagnostics) and returns the statement of each mode.</summary>
        private static List<StatementSyntax> Statement(string line)
        {
            var result = new List<StatementSyntax>();
            foreach (var mode in Modes)
            {
                var tree = Parse("FUNCTION F() AS VOID\r\n" + line + "\r\n", XSharpParseOptions.Default, mode);
                Assert.True(!tree.GetParseDiagnostics().Any(), mode + " '" + line + "': " + Diagnostics(tree));
                var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
                result.Add(function.Body.Statements.Single());
            }
            return result;
        }

        /// <summary>The shape of the initializer of the single declarator of a local declaration, equal in both modes.</summary>
        private static string InitializerShape(string line)
        {
            var shapes = Statement(line).Select(s => TreeDump.Shape(Assert.IsType<LocalDeclarationStatementSyntax>(s).Declarators.Single().Initializer)).ToList();
            Assert.Equal(shapes[0], shapes[1]);
            return shapes[0];
        }

        [Fact]
        public void CollectionInitializer()
        {
            Assert.Equal("ObjectCreation[Generic(List)<INT>, Args(0), Collection{Literal, Literal, Literal}]", InitializerShape("VAR l := List<INT>{} {1, 2, 3}"));
            Assert.Equal("ObjectCreation[Name, Args(0), Collection{Literal, Literal, Literal}]", InitializerShape("LOCAL IMPLIED a := ArrayList{}{1,2,3}"));
            Assert.Equal("ObjectCreation[Name, Args(2), Collection{Name}]", InitializerShape("VAR c := Foo{1, 2}{x}"));

            var local = Assert.IsType<LocalDeclarationStatementSyntax>(Statement("VAR l := List<INT>{} {1, 2, 3}")[0]);
            var creation = Assert.IsType<ObjectCreationExpressionSyntax>(local.Declarators.Single().Initializer);
            var initializer = Assert.IsType<CollectionInitializerExpressionSyntax>(creation.Initializer);
            Assert.Equal(XsSyntaxKind.CollectionInitializerExpression, initializer.Kind());
            Assert.Equal(XsSyntaxKind.LCURLY, initializer.OpenBraceToken.Kind());
            Assert.Equal(3, initializer.Elements.Count);
            Assert.Equal(2, initializer.Elements.SeparatorCount);
            Assert.Equal(XsSyntaxKind.RCURLY, initializer.CloseBraceToken.Kind());
            Assert.Equal("{1, 2, 3}", initializer.ToString());
        }

        [Fact]
        public void ObjectInitializer_GenericMemberValue()
        {
            // The commas of a generic argument list in a member value are no member separators;
            // ANTLR reads an objectinitializer
            Assert.Equal("ObjectCreation[Name, Args(0), Object{A := Name, B := ObjectCreation[Generic(Dictionary)<Generic(ValueTuple)<INT, STRING>, INT>, Args(0)]}]",
                InitializerShape("VAR t := T{}{ A := x, B := Dictionary<ValueTuple<INT, STRING>, INT>{} }"));
            Assert.Equal("ObjectCreation[Name, Args(0), Object{A := ObjectCreation[Generic(List)<Generic(KeyValuePair)<INT, INT>>, Args(0)], B := Literal}]",
                InitializerShape("VAR t := T{}{ A := List<KeyValuePair<INT, INT>>{}, B := 1 }"));
            // a comparison in a member value stays one: x < y, B := 1 is no generic name
            Assert.Equal("ObjectCreation[Name, Args(0), Object{A := Binary(<)[Name, Name], B := Literal}]",
                InitializerShape("VAR t := T{}{ A := x < y, B := 1 }"));
        }

        [Fact]
        public void ObjectInitializer()
        {
            Assert.Equal("ObjectCreation[Name, Args(0), Object{Name := Literal, Age := Literal}]", InitializerShape("VAR o := Foo{}{ Name := \"x\", Age := 3 }"));
            Assert.Equal("ObjectCreation[Generic(List)<Id(ValueClass)>, Args(0), Collection{ObjectCreation[Name, Args(0), Object{valueFloat := Literal}]}]",
                InitializerShape("VAR n := List<ValueClass>{} { ValueClass{} { valueFloat := 1.1 } }"));
            Assert.Equal("ObjectCreation[Generic(Dictionary)<STRING, INT>, Args(0), Collection{Collection{Literal, Literal}, Collection{Literal, Literal}}]",
                InitializerShape("VAR d := Dictionary<STRING,INT>{}{ {\"a\", 1}, {\"b\", 2} }"));
            // objectinitializer allows no members: {} behind a constructor call is an empty object initializer
            Assert.Equal("ObjectCreation[Name, Args(0), Object{}]", InitializerShape("VAR e := Foo{}{}"));
            // initializervalue: a nested object or collection initializer ({} included) before an expression
            Assert.Equal("ObjectCreation[Name, Args(0), Object{Items := Collection{Literal, Literal}, Sub := Object{}, Child := Object{A = Literal}}]",
                InitializerShape("VAR o := Foo{}{ Items := {1, 2}, Sub := {}, Child := { A = 1 } }"));
            // a codeblock or lambda is no initializer: it stays an expression (member value, collection element)
            Assert.Equal("ObjectCreation[Name, Args(0), Object{Action := Codeblock[Params(1), Name], Fn := Lambda[Params(0), Literal]}]",
                InitializerShape("VAR o := Foo{}{ Action := {|x| x}, Fn := { => 1 } }"));
            Assert.Equal("ObjectCreation[Generic(List)<OBJECT>, Args(0), Collection{Codeblock[Params(1), Name], Lambda[Params(1), Name], Array(0)}]",
                InitializerShape("VAR l := List<OBJECT>{}{ {|x| x}, { y => y }, {} }"));
            // the creation with its initializer continues as an expression
            Assert.Equal("Invocation[MemberAccess(:)[ObjectCreation[Name, Args(0), Object{A := Literal}], Name], Args(0)]", InitializerShape("VAR s := Foo{}{ A := 1 }:Bar()"));

            var local = Assert.IsType<LocalDeclarationStatementSyntax>(Statement("VAR o := Foo{}{ Name := \"x\", Age := 3 }")[0]);
            var initializer = Assert.IsType<ObjectInitializerExpressionSyntax>(Assert.IsType<ObjectCreationExpressionSyntax>(local.Declarators.Single().Initializer).Initializer);
            Assert.Equal(XsSyntaxKind.ObjectInitializerExpression, initializer.Kind());
            var member = initializer.Members[0];
            Assert.Equal(XsSyntaxKind.MemberInitializer, member.Kind());
            Assert.Equal("Name", member.Name.Identifier.Text);
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, member.AssignToken.Kind());
            Assert.Equal("\"x\"", member.Value.ToString());
        }

        [Fact]
        public void AnonymousType()
        {
            Assert.Equal("Anonymous{Assembly := Name, Name := MemberAccess(:)[Name, Name]}", InitializerShape("VAR a := CLASS{ Assembly := sFile, Name := m:Name }"));
            Assert.Equal("Anonymous{Name, Name}", InitializerShape("VAR a := CLASS{ oObject, oObject }"));
            Assert.Equal("Anonymous{MemberAccess(:)[Name, Name], Count = Literal}", InitializerShape("VAR a := CLASS{ o:Name, Count = 1 }"));
            Assert.Equal("Anonymous{}", InitializerShape("VAR a := CLASS{}"));

            var local = Assert.IsType<LocalDeclarationStatementSyntax>(Statement("VAR a := CLASS{ Assembly := sFile, oObject }")[0]);
            var anonymous = Assert.IsType<AnonymousObjectCreationExpressionSyntax>(local.Declarators.Single().Initializer);
            Assert.Equal(XsSyntaxKind.AnonymousObjectCreationExpression, anonymous.Kind());
            Assert.Equal(XsSyntaxKind.CLASS, anonymous.ClassKeyword.Kind());
            Assert.Equal(XsSyntaxKind.LCURLY, anonymous.OpenBraceToken.Kind());
            Assert.Equal(XsSyntaxKind.RCURLY, anonymous.CloseBraceToken.Kind());
            Assert.Equal(XsSyntaxKind.AnonymousMember, anonymous.Members[0].Kind());
            Assert.Equal("Assembly", anonymous.Members[0].Name!.Identifier.Text);
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, anonymous.Members[0].AssignToken.Kind());
            Assert.Null(anonymous.Members[1].Name);
            Assert.Equal(XsSyntaxKind.None, anonymous.Members[1].AssignToken.Kind());
            Assert.Equal("oObject", anonymous.Members[1].Expression.ToString());
        }

        /// <summary>
        /// The initializer kind is decided from all members, as ANTLR takes objectinitializer only when
        /// every member is name := value: Foo{}{ a := 1, 2 } is a collection initializer with the assignment a := 1 (probe a02, ANTLR
        /// ok); CLASS{ a := 1 } at the start of a statement is an expression statement in Compiler mode (probe a01; Ide mode keeps
        /// its UDC line).
        /// </summary>
        [Fact]
        public void InitializerKind_FromAllMembers_AndAnonymousTypeStatement()
        {
            Assert.Equal("ObjectCreation[Name, Args(0), Collection{Assignment[Name, Literal], Literal}]", InitializerShape("LOCAL o := Foo{}{ a := 1, 2 }"));
            Assert.Equal("ObjectCreation[Name, Args(0), Collection{Literal, Assignment[Name, Literal]}]", InitializerShape("LOCAL o := Foo{}{ 2, a := 1 }"));
            Assert.Equal("ObjectCreation[Name, Args(0), Object{a := Literal, b := Invocation[Name, Args(2)]}]", InitializerShape("LOCAL o := Foo{}{ a := 1, b := f(1, 2) }"));
            Assert.Equal("ObjectCreation[Name, Args(0), Collection{Assignment[Name, Array(2)], Literal}]",
                InitializerShape("LOCAL o := Foo{}{ a := {1, 2}, 3 }"));
            var src = "FUNCTION F() AS VOID\r\nCLASS{ a := 1 }\r\nRETURN\r\n";
            var compiler = Parse(src, XSharpParseOptions.Default, XsParseMode.Compiler);
            Assert.Empty(compiler.GetParseDiagnostics());
            var statement = Assert.IsType<ExpressionStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(compiler.Root.Members.Single()).Body.Statements[0]);
            Assert.Equal("Anonymous{a := Literal}", TreeDump.Shape(statement.Expressions.Single()));
            var ide = Parse(src, XSharpParseOptions.Default, XsParseMode.Ide);
            Assert.Equal(XsSyntaxKind.UdcStatement, Assert.IsType<FunctionDeclarationSyntax>(ide.Root.Members.Single()).Body.Statements[0].Kind());
        }

        /// <summary>Parses the source in both modes without diagnostics and returns the statements of the single function's body (Ide mode).</summary>
        private static SyntaxList<StatementSyntax> Body(string src)
        {
            SyntaxList<StatementSyntax> body = default;
            foreach (var mode in Modes)
            {
                var tree = Parse(src, XSharpParseOptions.Default, mode);
                Assert.True(!tree.GetParseDiagnostics().Any(), mode + ": " + Diagnostics(tree));
                if (mode == XsParseMode.Ide)
                {
                    body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements;
                }
            }
            return body;
        }

        private static string Kinds(IEnumerable<SyntaxNode> nodes) => string.Join(" | ", nodes.Select(n => ((XsSyntaxKind)n.RawKind).ToString()));

        [Fact]
        public void BlockLambda()
        {
            // as the initializer of a local: the closing '}' on its own line ends the block, the next statement parses normally
            var body = Body("FUNCTION F() AS VOID\r\nVAR f := { =>\r\n    LOCAL x := 1 AS INT\r\n    RETURN x\r\n}\r\n? f\r\nRETURN\r\n");
            Assert.Equal("LocalDeclarationStatement | QoutStatement | ReturnStatement", Kinds(body));
            var lambda = Assert.IsType<LambdaExpressionSyntax>(Assert.IsType<LocalDeclarationStatementSyntax>(body[0]).Declarators.Single().Initializer);
            Assert.Equal("Lambda[Params(0), Block(LocalDeclarationStatement | ReturnStatement)]", TreeDump.Shape(lambda));
            Assert.Empty(lambda.Expressions);
            Assert.Equal(XsSyntaxKind.EOS, lambda.Eos.Kind());
            Assert.Equal(XsSyntaxKind.RCURLY, lambda.CloseBraceToken.Kind());
            Assert.Equal("VAR f := { =>\r\n    LOCAL x := 1 AS INT\r\n    RETURN x\r\n}\r\n", body[0].ToFullString());

            // typed parameters, a multi-line codeblock after the pipe and after '=>' (the list was { n AS INT, m =>, which
            // mixes a typed and an untyped parameter; ANTLR rejects that, ParserLambdaTests.MixedTypedParams)
            body = Body("FUNCTION F() AS VOID\r\nVAR f := { n AS INT, m AS INT =>\r\nRETURN n + m\r\n}\r\nVAR g := {|a|\r\nRETURN a\r\n}\r\nVAR h := {|a, b| =>\r\n? a\r\nRETURN b\r\n}\r\nRETURN\r\n");
            Assert.Equal("Lambda[Params(2), Block(ReturnStatement)]", TreeDump.Shape(((LocalDeclarationStatementSyntax)body[0]).Declarators[0].Initializer));
            var codeblock = Assert.IsType<CodeblockExpressionSyntax>(((LocalDeclarationStatementSyntax)body[1]).Declarators[0].Initializer);
            Assert.Equal("Codeblock[Params(1), Block(ReturnStatement)]", TreeDump.Shape(codeblock));
            Assert.Equal(XsSyntaxKind.EOS, codeblock.Eos.Kind());
            Assert.Empty(codeblock.Expressions);
            Assert.Equal("Codeblock[Params(2) =>, Block(QoutStatement | ReturnStatement)]", TreeDump.Shape(((LocalDeclarationStatementSyntax)body[2]).Declarators[0].Initializer));

            // as arguments (the '}' line continues the call), in a RETURN, nested, with blocks inside
            body = Body("FUNCTION F() AS VOID\r\nlist:ForEach({ i =>\r\n    IF i > 1\r\n        ? i\r\n    ENDIF\r\n})\r\nFoo({ =>\r\nRETURN 1\r\n}, 2)\r\nRETURN { =>\r\n    VAR g := {|a|\r\n        RETURN a\r\n    }\r\n    RETURN g\r\n}\r\n");
            Assert.Equal("ExpressionStatement | ExpressionStatement | ReturnStatement", Kinds(body));
            var call = Assert.IsType<InvocationExpressionSyntax>(((ExpressionStatementSyntax)body[0]).Expressions.Single());
            Assert.Equal("Lambda[Params(1), Block(IfStatement)]", TreeDump.Shape(call.Arguments.Single().Expression));
            call = Assert.IsType<InvocationExpressionSyntax>(((ExpressionStatementSyntax)body[1]).Expressions.Single());
            Assert.Equal("Invocation[Name, Args(2)]", TreeDump.Shape(call));
            Assert.Equal("Lambda[Params(0), Block(ReturnStatement)]", TreeDump.Shape(call.Arguments[0].Expression));
            var returned = Assert.IsType<LambdaExpressionSyntax>(((ReturnStatementSyntax)body[2]).Expression);
            Assert.Equal("Lambda[Params(0), Block(LocalDeclarationStatement | ReturnStatement)]", TreeDump.Shape(returned));
            Assert.Equal("Codeblock[Params(1), Block(ReturnStatement)]", TreeDump.Shape(((LocalDeclarationStatementSyntax)returned.Block!.Statements[0]).Declarators[0].Initializer));
        }

        /// <summary>
        /// Recovery: a block lambda without its closing '}' ends at the enclosing member boundary or at the end line of an enclosing
        /// block (the terminators of the blocks around it); the closing brace and the EOS of the statement are missing, nothing after
        /// it is swallowed.
        /// </summary>
        [Fact]
        public void BlockLambda_MissingCloseBrace()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse("CLASS C\r\nMETHOD M() AS VOID\r\nVAR f := { =>\r\nRETURN 1\r\nMETHOD N() AS VOID\r\nRETURN\r\nEND CLASS\r\n", XSharpParseOptions.Default, mode);
                var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(new[] { "M", "N" }, type.Members.Select(m => Assert.IsType<MethodDeclarationSyntax>(m).Identifier.Text));
                var local = Assert.IsType<LocalDeclarationStatementSyntax>(Assert.IsType<MethodDeclarationSyntax>(type.Members[0]).Body.Statements.Single());
                Assert.Equal("Lambda[Params(0), Block(ReturnStatement)}?]", TreeDump.Shape(local.Declarators.Single().Initializer));
                Assert.True(local.Eos.IsMissing);
                Assert.Equal("ReturnStatement", Kinds(Assert.IsType<MethodDeclarationSyntax>(type.Members[1]).Body.Statements));
                Assert.NotEmpty(tree.GetParseDiagnostics());

                tree = Parse("FUNCTION F() AS VOID\r\nIF a\r\nFoo({|x|\r\nRETURN x\r\nENDIF\r\n? 2\r\nRETURN\r\n", XSharpParseOptions.Default, mode);
                var body = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements;
                Assert.Equal("IfStatement | QoutStatement | ReturnStatement", Kinds(body));
                var ifStatement = Assert.IsType<IfStatementSyntax>(body[0]);
                Assert.False(ifStatement.End.EndKeyword.IsMissing);
                var call = Assert.IsType<InvocationExpressionSyntax>(Assert.IsType<ExpressionStatementSyntax>(ifStatement.Statements.Statements.Single()).Expressions.Single());
                Assert.Equal("Codeblock[Params(1), Block(ReturnStatement)}?]", TreeDump.Shape(call.Arguments.Single().Expression));

                // a field initializer of a class: the class has no enclosing statement block
                tree = Parse("CLASS C\r\nPRIVATE f := { =>\r\nRETURN 1\r\nMETHOD N() AS VOID\r\nRETURN\r\nEND CLASS\r\n", XSharpParseOptions.Default, mode);
                type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal("FieldDeclaration | MethodDeclaration", Kinds(type.Members));
                Assert.False(type.End!.EndKeyword.IsMissing);
            }
        }

        /// <summary>
        /// A block lambda or multi-line codeblock without its closing '}' in front of the next
        /// FUNCTION (a member boundary at the top level): the FUNCTION is the next member, the local declaration of the lambda has a
        /// missing EOS, the lambda has a missing '}' and the call around it a missing ')' (two diagnostics, both zero-width at the
        /// FUNCTION line), and nothing of the next function is swallowed. Core and VO, both modes.
        /// </summary>
        [Theory]
        [InlineData("Core", "VAR r := Foo({ =>", "Lambda[Params(0), Block(ReturnStatement)}?]")]
        [InlineData("VO", "VAR r := Foo({|a|", "Codeblock[Params(1), Block(ReturnStatement)}?]")]
        public void BlockLambda_MissingCloseBrace_BeforeFunction(string dialect, string head, string lambda)
        {
            foreach (var mode in Modes)
            {
                var src = "FUNCTION F() AS VOID\r\n" + head + "\r\nRETURN 1\r\nFUNCTION G() AS VOID\r\nRETURN\r\n";
                var tree = Parse(src, XsIdeAdapter.ParseOptionsFor(dialect), mode);
                Assert.Equal(src, tree.Root.ToFullString());
                Assert.Equal(new[] { "F", "G" }, tree.Root.Members.Select(m => Assert.IsType<FunctionDeclarationSyntax>(m).Identifier.Text));
                var local = Assert.IsType<LocalDeclarationStatementSyntax>(((FunctionDeclarationSyntax)tree.Root.Members[0]).Body.Statements.Single());
                var call = Assert.IsType<InvocationExpressionSyntax>(local.Declarators.Single().Initializer);
                Assert.Equal(lambda, TreeDump.Shape(call.Arguments.Single().Expression));
                Assert.True(call.CloseParenToken.IsMissing);
                Assert.True(local.Eos.IsMissing);
                Assert.Equal("ReturnStatement", Kinds(((FunctionDeclarationSyntax)tree.Root.Members[1]).Body.Statements));
                Assert.Equal(new[] { (1003, src.IndexOf("FUNCTION G", StringComparison.Ordinal), 0), (1003, src.IndexOf("FUNCTION G", StringComparison.Ordinal), 0) },
                    tree.GetParseDiagnostics().Select(d => (d.Code, d.Location.SourceSpan.Start, d.Location.SourceSpan.Length)));
            }
        }

        [Fact]
        public void NotAnInitializer()
        {
            Assert.Equal("Array(2)", InitializerShape("VAR a := { a, b }"));
            Assert.Equal("Codeblock[Params(1), Binary(+)[Name, Literal]]", InitializerShape("VAR a := {|x| x + 1}"));
            Assert.Equal("Lambda[Params(0), Literal]", InitializerShape("VAR a := { => 1 }"));
            Assert.Equal("ObjectCreation[Name, Args(0)]", InitializerShape("VAR a := Foo{ }"));
            Assert.Equal("Invocation[Name, Args(2)]", InitializerShape("VAR a := Bar({1}, {2})"));

            // the braces on the next line are a statement of their own (a literal array), not an initializer
            var body = Body("FUNCTION F() AS VOID\r\nVAR o := Foo{ }\r\n{1,2}\r\nRETURN\r\n");
            Assert.Equal("LocalDeclarationStatement | ExpressionStatement | ReturnStatement", Kinds(body));
            Assert.Equal("ObjectCreation[Name, Args(0)]", TreeDump.Shape(((LocalDeclarationStatementSyntax)body[0]).Declarators.Single().Initializer));
            Assert.Equal("Array(2)", TreeDump.Shape(((ExpressionStatementSyntax)body[1]).Expressions.Single()));

            // a codeblock directly behind the constructor call is no initializer (skipped tokens, as for ANTLR)
            foreach (var mode in Modes)
            {
                var tree = Parse("FUNCTION F() AS VOID\r\nVAR o := Foo{}{|x| x}\r\n", XSharpParseOptions.Default, mode);
                Assert.NotEmpty(tree.GetParseDiagnostics());
                var local = Assert.IsType<LocalDeclarationStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single()).Body.Statements.Single());
                Assert.Equal("ObjectCreation[Name, Args(0)]", TreeDump.Shape(local.Declarators.Single().Initializer));
            }
        }

        // ---- IDE adapter ----

        private static IdeFile Adapt(string src, string dialect = "Core")
            => XsIdeAdapter.Build(src, "f.prg", new IdeOptions { Dialect = dialect, Blocks = true, Locals = true });

        private static string Describe(IdeLocal l)
            => $"{l.Name} {l.TypeName} {l.LocalKind} {l.Expression ?? "-"} {l.Span.StartLine}:{l.Span.StartColumn}-{l.Span.EndLine}:{l.Span.EndColumn}";

        /// <summary>
        /// As the initializers_lambdas golden shows (XsParser scans the statements line by line): the statements of a block lambda
        /// give locals and blocks of the enclosing member, and the local declared with the block lambda gets the text of its first
        /// line as expression and span.
        /// </summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]      // the adapter tests also run with VO, not only Core
        public void Adapter_BlockLambdaLocalsAndBlocks(string dialect)
        {
            var file = Adapt("FUNCTION F() AS VOID\r\nVAR f := { n AS INT =>\r\n    LOCAL m := n AS INT\r\n    IF m > 1\r\n        m := 1\r\n    ENDIF\r\n    RETURN m\r\n}\r\nRETURN\r\n", dialect);
            Assert.Equal(new[]
            {
                "f $VAR$ Var { n AS INT => 1:4-1:21",
                "m INT As n 2:10-2:22",
            }, file.LocalsByEntity["|Function|F|0"].Select(Describe));
            Assert.Equal(new[] { "If" }, file.Blocks.Select(b => b.Keyword));
        }

        /// <summary>
        /// Q64 (new side, fixture initializers_lambdas_q64): the AS type behind the closing '}' of a block lambda or multi-line
        /// codeblock belongs to the declaration, as for the compiler; XsParser reads the declaration's line only and loses it. The
        /// expression, the field's value and source code and the spans end on the declaration's line, as in XsParser.
        /// </summary>
        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]      // the adapter tests also run with VO, not only Core
        public void Adapter_Q64_TypeBehindBlockLambda(string dialect)
        {
            var file = Adapt("FUNCTION Typed() AS VOID\r\nLOCAL g := { =>\r\nRETURN 2\r\n} AS Func<INT>\r\nRETURN\r\n"
                + "CLASS Holder\r\nPRIVATE f := { =>\r\nRETURN 1\r\n} AS Func<INT>\r\nMETHOD M() AS VOID\r\nRETURN\r\nEND CLASS\r\n", dialect);
            Assert.Equal(new[] { "g Func<INT> As { => 1:6-1:14" }, file.LocalsByEntity["|Function|Typed|0"].Select(Describe));
            var field = file.Entities.Single(e => e.Kind == "Field");
            Assert.Equal("Func<INT> { => PRIVATE  f := { =>", field.TypeName + " " + field.Value + " " + field.SourceCode);
        }
    }
}
