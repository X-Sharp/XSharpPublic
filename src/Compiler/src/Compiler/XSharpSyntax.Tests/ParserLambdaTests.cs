//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;
using static XSharp.Syntax.Tests.TestParser;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Single-line lambdas (XSharp.g4 codeblock alternative 3, { [params] => expression }) and the '=>' of codeblocks
    /// (alternatives 1 and 2, {|a| => a}, {|| => x}). Block lambdas ('=>' at the end of the line): see also
    /// ParserInitializerTests.
    /// </summary>
    public class ParserLambdaTests
    {
        private static ExpressionSyntax VarInitializer(string statement)
        {
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(ParseStmt(statement));
            return local.Declarators.Single().Initializer!;
        }

        private static string Diagnostics(XsSyntaxTree tree)
            => string.Join("; ", tree.GetParseDiagnostics().Select(d => $"{d.Code}@{d.Location.SourceSpan.Start}+{d.Location.SourceSpan.Length}"));

        /// <summary>
        /// Parses one expression as the initializer of a local in a function (TestParser.ParseExpr cannot report diagnostics)
        /// and asserts that it parses without any: the shapes below must not hide a parse error.
        /// </summary>
        private static ExpressionSyntax ParseExprChecked(string src)
        {
            var tree = Parse("FUNCTION F() AS VOID\r\nVAR x := " + src + "\r\nRETURN\r\n");
            Assert.True(!tree.GetParseDiagnostics().Any(), "'" + src + "': " + Diagnostics(tree));
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(function.Body.Statements[0]);
            return local.Declarators.Single().Initializer!;
        }

        [Fact]
        public void Lambda_OneParam()
        {
            var invocation = Assert.IsType<InvocationExpressionSyntax>(VarInitializer("VAR s := list:Sum({ q => q:Value })\r\n"));
            var lambda = Assert.IsType<LambdaExpressionSyntax>(invocation.Arguments.Single().Expression);
            Assert.Equal(XsSyntaxKind.LambdaExpression, lambda.Kind());
            Assert.Equal(XsSyntaxKind.LCURLY, lambda.OpenBraceToken.Kind());
            var parameter = lambda.Parameters.Single();
            Assert.Equal(XsSyntaxKind.LambdaParameter, parameter.Kind());
            Assert.Equal("q", parameter.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, parameter.AsKeyword.Kind());
            Assert.Null(parameter.Type);
            Assert.Equal(XsSyntaxKind.UDCSEP, lambda.ArrowToken.Kind());
            Assert.Equal("MemberAccess(:)[Name, Name]", TreeDump.Shape(lambda.Expressions.Single()));
            Assert.Equal(XsSyntaxKind.RCURLY, lambda.CloseBraceToken.Kind());
            Assert.Equal("Lambda[Params(1), MemberAccess(:)[Name, Name]]", TreeDump.Shape(lambda));
        }

        [Fact]
        public void Lambda_NoParams()
        {
            var assignment = Assert.IsType<ExpressionStatementSyntax>(ParseStmt("whileCondition := { => TRUE }\r\n"));
            var lambda = Assert.IsType<LambdaExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(assignment.Expressions.Single()).Right);
            Assert.Empty(lambda.Parameters);
            Assert.Equal("Lambda[Params(0), Literal]", TreeDump.Shape(lambda));

            // XSharp.g4 codeblockCode: Expr=expression? - the body may be empty
            var empty = Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ =>  }"));
            Assert.Empty(empty.Expressions);
            Assert.Equal("Lambda[Params(0), null]", TreeDump.Shape(empty));
            Assert.Equal("Lambda[Params(2), null]", TreeDump.Shape(ParseExprChecked("{o,e => }")));
        }

        [Fact]
        public void Lambda_TwoParams()
        {
            var lambda = Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ x, y => IIF(x < y, -1, 1) }"));
            Assert.Equal(new[] { "x", "y" }, lambda.Parameters.Select(p => p.Identifier.Text));
            Assert.Equal(1, lambda.Parameters.SeparatorCount);
            Assert.Equal("Lambda[Params(2), Invocation[Name, Args(3)]]", TreeDump.Shape(lambda));
        }

        [Fact]
        public void Lambda_TypedParam()
        {
            var lambda = Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ x AS INT => x * 2 }"));
            var parameter = lambda.Parameters.Single();
            Assert.Equal("x", parameter.Identifier.Text);
            Assert.Equal(XsSyntaxKind.AS, parameter.AsKeyword.Kind());
            Assert.Equal("INT", TreeDump.Shape(parameter.Type));
            Assert.Equal("Lambda[Params(1), Binary(*)[Name, Literal]]", TreeDump.Shape(lambda));

            var mixed = Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ m AS Match, n AS List<INT> => m:Success }"));
            Assert.Equal("Id(Match)", TreeDump.Shape(mixed.Parameters[0].Type));
            Assert.Equal("Generic(List)<INT>", TreeDump.Shape(mixed.Parameters[1].Type));
        }

        [Fact]
        public void Lambda_InFieldInitializer()
        {
            var tree = Parse("CLASS C\r\nPRIVATE STATIC s := ThreadLocal<INT>{ {=> 1} } AS ThreadLocal<INT>\r\nEND CLASS\r\n");
            Assert.Empty(tree.GetParseDiagnostics());
            var type = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            var field = Assert.IsType<FieldDeclarationSyntax>(type.Members.Single());
            var declarator = field.Declarators.Single();
            Assert.Equal("ObjectCreation[Generic(ThreadLocal)<INT>, Args(1)]", TreeDump.Shape(declarator.Initializer));
            var creation = Assert.IsType<ObjectCreationExpressionSyntax>(declarator.Initializer);
            Assert.Equal("Lambda[Params(0), Literal]", TreeDump.Shape(creation.Arguments.Single().Expression));
            Assert.Equal("Generic(ThreadLocal)<INT>", TreeDump.Shape(declarator.Type));
        }

        [Fact]
        public void Codeblock_WithArrow()
        {
            var cb = Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{|a, b| => a + b}"));
            Assert.Equal(XsSyntaxKind.PIPE, cb.ClosePipeToken.Kind());
            Assert.Equal(XsSyntaxKind.UDCSEP, cb.ArrowToken.Kind());
            Assert.Equal("Codeblock[Params(2) =>, Binary(+)[Name, Name]]", TreeDump.Shape(cb));

            // {|| => x} - the lexer delivers one OR token, ClosePipeToken stays null
            var empty = Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{|| => x}"));
            Assert.Equal(XsSyntaxKind.OR, empty.OpenPipeToken.Kind());
            Assert.Equal(XsSyntaxKind.None, empty.ClosePipeToken.Kind());
            Assert.Equal(XsSyntaxKind.UDCSEP, empty.ArrowToken.Kind());
            Assert.Equal("Codeblock[Params(0) =>, Name]", TreeDump.Shape(empty));

            Assert.Equal("Codeblock[Params(1) =>]", TreeDump.Shape(ParseExprChecked("{|a| => }")));
        }

        [Fact]
        public void Array_NotLambda()
        {
            Assert.Equal("Array(2)", TreeDump.Shape(ParseExprChecked("{ a, b }")));
            Assert.Equal("Array(1)", TreeDump.Shape(ParseExprChecked("{ a }")));
            Assert.Equal("Array(0)", TreeDump.Shape(ParseExprChecked("{}")));
            Assert.Equal("Array(2)", TreeDump.Shape(ParseExprChecked("{ a := 1, b }")));
            Assert.Equal("ObjectCreation[Name, Args(0)]", TreeDump.Shape(ParseExprChecked("Foo{ }")));
            Assert.Equal("ObjectCreation[Name, Args(2)]", TreeDump.Shape(ParseExprChecked("Foo{ a, b }")));
            // a lambda as a constructor argument next to an array
            Assert.Equal("ObjectCreation[Name, Args(2)]", TreeDump.Shape(ParseExprChecked("Foo{ {a, b}, { x => x * 2 } }")));
        }

        /// <summary>An array and a lambda side by side as arguments of an object creation (the shape as TreeDump.Shape writes it).</summary>
        [Fact]
        public void Mixed_ArrayAndLambda()
        {
            var creation = Assert.IsType<ObjectCreationExpressionSyntax>(ParseExprChecked("Foo{ {a, b}, { x => x * 2 } }"));
            Assert.Equal(2, creation.Arguments.Count);
            Assert.Equal("Array(2)", TreeDump.Shape(creation.Arguments[0].Expression));
            Assert.Equal("Lambda[Params(1), Binary(*)[Name, Literal]]", TreeDump.Shape(creation.Arguments[1].Expression));
            Assert.Equal("ObjectCreation[Name, Args(2)]", TreeDump.Shape(creation));
        }

        [Fact]
        public void Codeblock_Unchanged()
        {
            var cb = Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{|x| x + 1}"));
            Assert.Equal(XsSyntaxKind.None, cb.ArrowToken.Kind());
            Assert.Equal("Codeblock[Params(1), Binary(+)[Name, Literal]]", TreeDump.Shape(cb));
            Assert.Equal("Codeblock[Params(0), Literal]", TreeDump.Shape(ParseExprChecked("{|| 1}")));
            Assert.Equal("Codeblock[Params(2), Name, Name]", TreeDump.Shape(ParseExprChecked("{|a, b| a, b}")));
        }

        /// <summary>The parameters as "name", "name AS Type", "name REF Type", ... ("?" for a missing token).</summary>
        private static string Params(SeparatedSyntaxList<LambdaParameterSyntax> parameters)
            => string.Join(", ", parameters.Select(p => p.Identifier.Text
                + (p.AsKeyword.Kind() != XsSyntaxKind.None ? (p.AsKeyword.IsMissing ? " AS?" : " AS") : "")
                + (p.Modifier.Kind() != XsSyntaxKind.None ? " " + p.Modifier.Text.ToUpperInvariant() : "")
                + (p.ConstKeyword.Kind() != XsSyntaxKind.None ? " CONST" : "")
                + (p.Type != null ? " " + TreeDump.Shape(p.Type) : "")));

        /// <summary>
        /// XSharp.g4 codeblockCode: ExprList=codeblockExprList ((expression? ',')+ expression): the comma bodies of a
        /// lambda and of a codeblock with or without '=>' (probes p1 l01, l02, l16, l17). An element in front of a ',' may be left out
        /// (an OmittedExpressionSyntax, probes l03, l19 and the C507 V line); the last one cannot, that is an error in ANTLR too (l18).
        /// </summary>
        [Fact]
        public void CommaBodies()
        {
            var lambda = Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ a => f(a), g(a) }"));
            Assert.Equal("Lambda[Params(1), Invocation[Name, Args(1)], Invocation[Name, Args(1)]]", TreeDump.Shape(lambda));
            Assert.Equal(2, lambda.Expressions.Count);
            Assert.Equal(1, lambda.Expressions.SeparatorCount);
            Assert.Equal("Lambda[Params(0), Invocation[Name, Args(0)], Invocation[Name, Args(0)]]", TreeDump.Shape(ParseExprChecked("{ => f(), g() }")));
            Assert.Equal("Lambda[Params(2), Name, Binary(+)[Name, Name], Name]", TreeDump.Shape(ParseExprChecked("{ a AS INT, b AS INT => a, a + b, b }")));
            Assert.Equal("Codeblock[Params(1), Invocation[Name, Args(1)], Invocation[Name, Args(1)]]", TreeDump.Shape(ParseExprChecked("{|a| f(a), g(a)}")));
            Assert.Equal("Codeblock[Params(1) =>, Invocation[Name, Args(1)], Invocation[Name, Args(1)]]", TreeDump.Shape(ParseExprChecked("{|a| => f(a), g(a)}")));
            Assert.Equal("Codeblock[Params(1), Postfix(++)[Name], Postfix(++)[Name], Name]", TreeDump.Shape(ParseExprChecked("{|n AS INT| n++, n++, n}")));
            // omitted elements (C507)
            var c507 = Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{ |x|, x[1] == 1 }"));
            Assert.Equal("Codeblock[Params(1), Omitted, Binary(==)[ElementAccess[Name, Args(1)], Literal]]", TreeDump.Shape(c507));
            Assert.Equal(XsSyntaxKind.OmittedExpression, c507.Expressions[0].Kind());
            Assert.Equal(0, c507.Expressions[0].FullSpan.Length);
            // Zero width but not missing, as Roslyn's omitted-array-size expression (its token is a
            // zero-width token that is not missing)
            Assert.False(c507.Expressions[0].IsMissing);
            Assert.False(c507.Expressions[0].GetFirstToken(includeZeroWidth: true).IsMissing);
            Assert.Equal("Lambda[Params(1), Omitted, Invocation[Name, Args(1)]]", TreeDump.Shape(ParseExprChecked("{ a => , g(a) }")));
            Assert.Equal("Codeblock[Params(1), Omitted, Omitted, Name]", TreeDump.Shape(ParseExprChecked("{|a| ,, a}")));
            // a trailing empty element: an error, as in ANTLR
            var tree = Parse("FUNCTION F() AS VOID\r\nVAR x := { a => f(a), }\r\nRETURN\r\n");
            Assert.NotEmpty(tree.GetParseDiagnostics());
            Assert.Equal("FUNCTION F() AS VOID\r\nVAR x := { a => f(a), }\r\nRETURN\r\n", tree.Root.ToFullString());
        }

        /// <summary>
        /// XSharp.g4 explicitAnonymousFunctionParameter: Id parameterDeclMods Type, parameterDeclMods (AS | REF | OUT | IS | PARAMS | IN)
        /// [CONST]: the token other than AS is the parameter's Modifier, in the lambda and the codeblock forms (probes l05..l09, l12..l14).
        /// The R710 / DiskIO.prg V lines: {|n AS INT| n+1}, {|x AS ARRAY , y AS ARRAY| ...}.
        /// </summary>
        [Fact]
        public void RefOutParams()
        {
            var lambda = Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ a REF INT => a }"));
            Assert.Equal("a REF INT", Params(lambda.Parameters));
            var parameter = lambda.Parameters.Single();
            Assert.Equal(XsSyntaxKind.REF, parameter.Modifier.Kind());
            Assert.Equal(XsSyntaxKind.None, parameter.AsKeyword.Kind());
            Assert.Equal("a OUT INT, b IN INT", Params(Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ a OUT INT, b IN INT => a }")).Parameters));
            Assert.Equal("a PARAMS ArrayType(INT)[]", Params(Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ a PARAMS INT[] => a }")).Parameters));
            Assert.Equal("a AS CONST INT", Params(Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ a AS CONST INT => a }")).Parameters));
            Assert.Equal("a IS INT", Params(Assert.IsType<LambdaExpressionSyntax>(ParseExprChecked("{ a IS INT => a }")).Parameters));
            Assert.Equal("Lambda[Params(1), Name]", TreeDump.Shape(ParseExprChecked("{ a REF INT => a }")));
            // the codeblock form: typed parameters and modifiers between the pipes
            var codeblock = Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{|a AS INT| a}"));
            Assert.Equal("a AS INT", Params(codeblock.Parameters));
            Assert.Equal(XsSyntaxKind.LambdaParameter, codeblock.Parameters.Single().Kind());
            Assert.Equal("Codeblock[Params(1), Name]", TreeDump.Shape(codeblock));
            Assert.Equal("a REF INT", Params(Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{|a REF INT| a}")).Parameters));
            Assert.Equal("n AS dword", Params(Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{|n as dword| n+1}")).Parameters));
            Assert.Equal("x AS ARRAY, y AS ARRAY",
                Params(Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{|x AS ARRAY , y AS ARRAY| String.Compare( (STRING)x[1] , (STRING)y[1] , StringComparison.InvariantCultureIgnoreCase ) <= 0 }")).Parameters));
            Assert.Equal("a, b", Params(Assert.IsType<CodeblockExpressionSyntax>(ParseExprChecked("{|a, b| a + b}")).Parameters));
            Assert.Equal("Codeblock[Params(1) =>, Name]", TreeDump.Shape(ParseExprChecked("{|a AS INT| => a}")));
            // a multi-line codeblock with typed parameters (R710: {|n as int | at the end of the line)
            var tree = Parse("FUNCTION F() AS VOID\r\nVAR cb := {|n as int |\r\nRETURN n\r\n}\r\nRETURN\r\n");
            Assert.Equal("", Diagnostics(tree));
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(function.Body.Statements[0]);
            Assert.Equal("Codeblock[Params(1), Block(ReturnStatement)]", TreeDump.Shape(local.Declarators.Single().Initializer));
        }

        /// <summary>
        /// A parameter list that mixes typed and untyped parameters: every parameter is a LambdaParameterSyntax in the tree, and the
        /// list is an error, as ANTLR reports it (lambdaParameterList is all codeblockParamList or all explicitAnonymousFunctionParamList;
        /// probes l04, l10, l11, l20): when the first parameter is typed, an untyped one gets a missing AS at the token behind its name
        /// (ANTLR's error position); when the first one is untyped, a later AS is an unexpected token.
        /// </summary>
        [Fact]
        public void MixedTypedParams()
        {
            foreach (var (src, parameters, diagnostic) in new[]
            {
                ("{|a AS INT, b| a}", "a AS INT, b AS?", "1003@44+0"),
                ("{ a AS INT, b => a }", "a AS INT, b AS?", "1003@45+0"),
                ("{|a, b AS INT| a}", "a, b AS INT", "9002@38+2"),
                ("{ a, b AS INT => a }", "a, b AS INT", "9002@38+2"),
            })
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var text = "FUNCTION F() AS VOID\r\nVAR x := " + src + "\r\nRETURN\r\n";
                    var tree = Parse(text, LanguageService.CodeAnalysis.XSharp.XSharpParseOptions.Default, mode);
                    Assert.Equal(text, tree.Root.ToFullString());
                    Assert.Equal(diagnostic, Diagnostics(tree));
                    if (diagnostic.StartsWith("9002", System.StringComparison.Ordinal))
                    {
                        // The default branch of XsParseDiagnostics.UnexpectedTokenText (documented there) writes this message
                        Assert.Contains("unexpected token 'AS'", Assert.Single(tree.GetParseDiagnostics()).GetMessage());
                    }
                    var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
                    var initializer = Assert.IsType<LocalDeclarationStatementSyntax>(function.Body.Statements[0]).Declarators.Single().Initializer;
                    var list = initializer is LambdaExpressionSyntax l ? l.Parameters : Assert.IsType<CodeblockExpressionSyntax>(initializer).Parameters;
                    Assert.Equal(parameters, Params(list));
                    Assert.Equal(2, function.Body.Statements.Count);
                }
            }
        }

        // XSharp.g4 codeblockCode: eos statementBlock: a block lambda or multi-line codeblock as an argument. The
        // statements up to the '}' at the start of a line are the lambda's block, the '}' line continues the call, and the
        // statement after it parses normally.
        [Theory]
        [InlineData("Foo({ =>", "Lambda[Params(0), Block(ReturnStatement)]")]
        [InlineData("Foo({|a| =>", "Codeblock[Params(1) =>, Block(ReturnStatement)]")]
        [InlineData("Foo({|a|", "Codeblock[Params(1), Block(ReturnStatement)]")]
        [InlineData("o:Do({ x AS INT =>", "Lambda[Params(1), Block(ReturnStatement)]")]
        public void BlockLambda_AsArgument(string head, string lambda)
        {
            var src = "FUNCTION F() AS VOID\r\nVAR r := " + head + "\r\nRETURN 1\r\n})\r\n? r\r\nRETURN\r\n";
            var tree = Parse(src);
            Assert.Equal("", Diagnostics(tree));
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal("LocalDeclarationStatement | QoutStatement | ReturnStatement",
                string.Join(" | ", function.Body.Statements.Select(s => s.Kind().ToString())));
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(function.Body.Statements[0]);
            var invocation = Assert.IsType<InvocationExpressionSyntax>(local.Declarators.Single().Initializer);
            Assert.Equal(lambda, TreeDump.Shape(invocation.Arguments.Single().Expression));
            Assert.Equal("VAR r := " + head + "\r\nRETURN 1\r\n})\r\n", local.ToFullString());
            Assert.Equal("? r\r\n", function.Body.Statements[1].ToFullString());
        }

        // In "Do(" DO is a hard keyword, so the whole initializer is still skipped (the values recorded earlier, HEAD
        // f5d690a8ce): the lines of the block are statements of the function, the statement after the '})' line parses normally.
        [Theory]
        [InlineData("Do({ =>")]
        [InlineData("Do({|a| =>")]
        public void BlockLambda_AfterKeywordDo_Skipped(string head)
        {
            var src = "FUNCTION F() AS VOID\r\nVAR r := " + head + "\r\nRETURN 1\r\n})\r\n? r\r\nRETURN\r\n";
            var tree = Parse(src);
            // The '})' line is a UDC line that no rule word accounts for, the Ide mode "unknown command" XS9002
            Assert.Equal("1003@31+0; 1073@31+" + head.Length + "; 9002@" + (43 + head.Length) + "+1", Diagnostics(tree));
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal("LocalDeclarationStatement | ReturnStatement | UdcStatement | QoutStatement | ReturnStatement",
                string.Join(" | ", function.Body.Statements.Select(s => s.Kind().ToString())));
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(function.Body.Statements[0]);
            Assert.Equal("Name", TreeDump.Shape(local.Declarators.Single().Initializer));
            Assert.Equal("VAR r := " + head + "\r\n", local.ToFullString());
            Assert.Equal("? r\r\n", function.Body.Statements[3].ToFullString());
            Assert.DoesNotContain(tree.Root.DescendantNodes(), n => n is LambdaExpressionSyntax);
        }

        /// <summary>
        /// XSharp.g4 1168 anonymousMethodExpression with ASYNC as the operand of a cast or of AWAIT: ASYNC is a soft keyword, but in
        /// front of an anonymous method it is no name. ANTLR accepts all of them (the oracle).
        /// </summary>
        [Theory]
        [InlineData("(Func<Task>) ASYNC DELEGATE() {\r\nAWAIT Task.Delay(1)\r\n}", true)]
        [InlineData("(Func<Task>) ASYNC DELEGATE() { Foo() }", true)]
        [InlineData("(Func<Task>) ASYNC DELEGATE { Foo() }", true)]
        [InlineData("(Func<INT, Task>) ASYNC DELEGATE(x AS INT) { Foo(x) }", true)]
        [InlineData("(OBJECT) ASYNC DELEGATE() { Foo() }", true)]
        [InlineData("Foo((Func<Task>) ASYNC DELEGATE() { Foo() }, 1)", true)]
        [InlineData("FROM x IN l SELECT (Func<Task>) ASYNC DELEGATE() { Foo() }", true)]
        [InlineData("AWAIT ASYNC DELEGATE() { Foo() }", false)]
        public void AsyncAnonymousMethod_AsOperand(string expression, bool isCast)
        {
            var src = "FUNCTION F() AS VOID\r\nVAR f := " + expression + "\r\nRETURN\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, mode: mode);
                Assert.Equal("", Diagnostics(tree));
                Assert.Equal(src, tree.Root.ToFullString());
                var anonymous = Assert.Single(tree.Root.DescendantNodes().OfType<AnonymousMethodExpressionSyntax>());
                Assert.Equal(XsSyntaxKind.ASYNC, anonymous.AsyncKeyword.Kind());
                Assert.Equal(isCast ? typeof(CastExpressionSyntax) : typeof(AwaitExpressionSyntax), anonymous.Parent!.GetType());
            }
            var oracle = Ide.XsOracle.Check(src, "", "Core");
            Assert.Equal(Ide.OracleVerdict.Ok, oracle.Antlr);
            Assert.Equal(Ide.OracleVerdict.Ok, oracle.New);
        }

        /// <summary>Not in front of an anonymous method ASYNC stays a name behind a cast; with a name behind it both parsers report an error.</summary>
        [Theory]
        [InlineData("(Foo) async", true)]
        [InlineData("(Foo) async + 1", true)]
        [InlineData("(Foo) async()", true)]
        [InlineData("(OBJECT) async:Bar()", true)]
        [InlineData("(Foo) async delegate", false)]
        [InlineData("(Foo) async delegate(x)", false)]
        public void AsyncAsName_BehindCast(string expression, bool valid)
        {
            var src = "FUNCTION F() AS VOID\r\nVAR f := " + expression + "\r\nRETURN\r\n";
            var tree = Parse(src);
            Assert.Equal(valid, !tree.GetParseDiagnostics().Any());
            Assert.DoesNotContain(tree.Root.DescendantNodes(), n => n is AnonymousMethodExpressionSyntax);
            if (valid)
            {
                Assert.Contains(tree.Root.DescendantNodes(), n => n is CastExpressionSyntax);
            }
            var expected = valid ? Ide.OracleVerdict.Ok : Ide.OracleVerdict.Error;
            var oracle = Ide.XsOracle.Check(src, "", "Core");
            Assert.Equal(expected, oracle.Antlr);
            Assert.Equal(expected, oracle.New);
        }
    }
}
