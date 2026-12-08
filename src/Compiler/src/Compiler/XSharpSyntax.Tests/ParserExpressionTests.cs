//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using Xunit;
using static XSharp.Syntax.Tests.TestParser;

namespace XSharp.Syntax.Tests
{
    public class ParserExpressionTests
    {
        [Theory]
        [InlineData("1 + 2 * 3", "Binary(+)[Literal, Binary(*)[Literal, Literal]]")]
        [InlineData("a := b := 1", "Assignment[Name, Assignment[Name, Literal]]")]   // right-assoc
        [InlineData("o:M(1, , 3)", "Invocation[MemberAccess(:)[Name, Name], Args(3)]")] // missing arg kept
        [InlineData("{|x| x + 1}", "Codeblock[Params(1), Binary(+)[Name, Literal]]")]
        [InlineData("a[1, 2]", "ElementAccess[Name, Args(2)]")]
        public void ParseExpression_Shape(string src, string expected) => Assert.Equal(expected, TreeDump.Shape(ParseExpr(src)));

        [Theory]
        // binary levels and associativity (XSharp.g4 expression alternatives 903..920)
        [InlineData("a - b - c", "Binary(-)[Binary(-)[Name, Name], Name]")]
        [InlineData("a * b + c / d", "Binary(+)[Binary(*)[Name, Name], Binary(/)[Name, Name]]")]
        [InlineData("a ^ b * c", "Binary(*)[Binary(^)[Name, Name], Name]")]
        [InlineData("a + b << 2", "Binary(<<)[Binary(+)[Name, Name], Literal]")]
        [InlineData("a >> 2", "Binary(>>)[Name, Literal]")]
        [InlineData("a << 1 < b", "Binary(<)[Binary(<<)[Name, Literal], Name]")]
        [InlineData("a == b .AND. c != d", "Binary(.AND.)[Binary(==)[Name, Name], Binary(!=)[Name, Name]]")]
        [InlineData("a .OR. b .AND. c", "Binary(.OR.)[Name, Binary(.AND.)[Name, Name]]")]
        [InlineData("a | b & c", "Binary(|)[Name, Binary(&)[Name, Name]]")]
        [InlineData("a $ b", "Binary($)[Name, Name]")]
        [InlineData("a ?? b", "Binary(??)[Name, Name]")]
        [InlineData("a += b * 2", "Assignment[Name, Binary(*)[Name, Literal]]")]
        // prefix operators: + - ~ @ ++ -- bind tighter than every binary operator (899), .NOT. / ! below relational (913)
        [InlineData("-a ^ 2", "Binary(^)[Unary(-)[Name], Literal]")]
        [InlineData("!a == b", "Unary(!)[Binary(==)[Name, Name]]")]
        [InlineData(".NOT. a .AND. b", "Binary(.AND.)[Unary(.NOT.)[Name], Name]")]
        [InlineData("@x", "Unary(@)[Name]")]
        [InlineData("--i", "Unary(--)[Name]")]
        // postfix operators (879..895)
        [InlineData("i++", "Postfix(++)[Name]")]
        [InlineData("-a++", "Unary(-)[Postfix(++)[Name]]")]
        [InlineData("System.Console.WriteLine(1)", "Invocation[MemberAccess(.)[MemberAccess(.)[Name, Name], Name], Args(1)]")]
        [InlineData("SELF:Foo[1]:Bar()", "Invocation[MemberAccess(:)[ElementAccess[MemberAccess(:)[Name, Name], Args(1)], Name], Args(0)]")]
        [InlineData("Foo()", "Invocation[Name, Args(0)]")]
        [InlineData("Foo(,)", "Invocation[Name, Args(2)]")]
        [InlineData("Foo(@a, REF b)", "Invocation[Name, Args(2)]")]
        // primaries
        [InlineData("(1 + 2) * 3", "Binary(*)[Paren[Binary(+)[Literal, Literal]], Literal]")]
        [InlineData("{|| 1}", "Codeblock[Params(0), Literal]")]
        [InlineData("{|a, b| a, b}", "Codeblock[Params(2), Name, Name]")]
        [InlineData("{1, , 3}", "Array(3)")]
        [InlineData("{}", "Array(0)")]
        [InlineData("Customer{1, \"a\"}", "ObjectCreation[Name, Args(2)]")]
        [InlineData("System.Text.StringBuilder{}", "ObjectCreation[MemberAccess(.)[MemberAccess(.)[Name, Name], Name], Args(0)]")]
        [InlineData("IIF(a, 1, 2)", "Invocation[Name, Args(3)]")]
        [InlineData("CUSTOMER->NAME", "Binary(->)[Name, Name]")]
        [InlineData("&cMacro", "Unary(&)[Name]")]
        [InlineData("NIL", "Literal")]
        [InlineData("\"abc\"", "Literal")]
        [InlineData("INT(x)", "Invocation[Name, Args(1)]")]
        [InlineData("DWORD(_CAST, x)", "Invocation[Name, Args(2)]")]
        [InlineData("_OR(a, b)", "Invocation[Name, Args(2)]")]
        [InlineData("TypeOf(INT)", "Invocation[Name, Args(1)]")]
        [InlineData("_sizeof(Foo)", "Invocation[Name, Args(1)]")]
        [InlineData("INT[]{10}", "ObjectCreation[ArrayType(INT)[], Args(1)]")]                   // the type is an ArrayTypeSyntax
        [InlineData("<INT>{1, 2}", "Array<INT>(2)")]
        // typecasts (894)
        [InlineData("(INT) a[1]", "Cast[INT, ElementAccess[Name, Args(1)]]")]
        [InlineData("(INT) -1", "Cast[INT, Unary(-)[Literal]]")]
        [InlineData("(Foo) o:Bar + 1", "Binary(+)[Cast[Id(Foo), MemberAccess(:)[Name, Name]], Literal]")]
        [InlineData("(System.String) o", "Cast[Qualified(Id(System).Id(String)), Name]")]
        [InlineData("(Window) SELF:Owner", "Cast[Id(Window), MemberAccess(:)[Name, Name]]")]
        [InlineData("(Foo) SUPER", "Cast[Id(Foo), Name]")]
        [InlineData("(a) - b", "Binary(-)[Paren[Name], Name]")]
        [InlineData("(INT)", "Paren[Name]")]
        public void ParseExpression_Precedence(string src, string expected) => Assert.Equal(expected, TreeDump.Shape(ParseExpr(src)));

        [Fact]
        public void ParseExpression_MissingArgument_IsEmptyArgumentNode()
        {
            var invocation = (InvocationExpressionSyntax)ParseExpr("o:M(1, , 3)");
            Assert.Equal(3, invocation.Arguments.Count);
            Assert.Equal(2, invocation.Arguments.SeparatorCount);
            Assert.Null(invocation.Arguments[1].Expression);
            Assert.Equal(XsSyntaxKind.None, invocation.Arguments[1].RefKindKeyword.Kind());
            Assert.Equal(0, invocation.Arguments[1].FullSpan.Length);
        }

        [Fact]
        public void ParseExpression_RefArgument()
        {
            var invocation = (InvocationExpressionSyntax)ParseExpr("Foo(REF b)");
            Assert.Equal(XsSyntaxKind.REF, invocation.Arguments[0].RefKindKeyword.Kind());
            Assert.IsType<NameExpressionSyntax>(invocation.Arguments[0].Expression);
        }

        [Fact]
        public void ParseExpression_Codeblock_TokensAndParameters()
        {
            var cb = (CodeblockExpressionSyntax)ParseExpr("{|a, b| a + b}");
            Assert.Equal(XsSyntaxKind.PIPE, cb.OpenPipeToken.Kind());
            Assert.Equal(XsSyntaxKind.PIPE, cb.ClosePipeToken.Kind());
            Assert.Equal(new[] { "a", "b" }, cb.Parameters.Select(p => p.Identifier.Text));

            var empty = (CodeblockExpressionSyntax)ParseExpr("{|| x}");
            Assert.Equal(XsSyntaxKind.OR, empty.OpenPipeToken.Kind());
            Assert.Equal(XsSyntaxKind.None, empty.ClosePipeToken.Kind());
        }

        [Fact]
        public void ParseExpression_MemberAccessKinds()
        {
            Assert.Equal(XsSyntaxKind.ColonMemberAccessExpression, ParseExpr("o:Name").Kind());
            Assert.Equal(XsSyntaxKind.DotMemberAccessExpression, ParseExpr("o.Name").Kind());
        }

        [Fact]
        public void ParseExpression_MissingOperand_IsMissingName()
        {
            var binary = (BinaryExpressionSyntax)ParseExpr("a +\r\n");
            var right = Assert.IsType<NameExpressionSyntax>(binary.Right);
            Assert.True(right.Identifier.IsMissing);
        }

        [Fact]
        public void ParseExpression_MissingCloseParen_IsMissingToken()
        {
            var invocation = (InvocationExpressionSyntax)ParseExpr("Foo(1\r\n");
            Assert.True(invocation.CloseParenToken.IsMissing);
            Assert.Equal(1, invocation.Arguments.Count);
        }

        [Fact]
        public void ParseExpression_RightShift_IsOneOperatorToken()
        {
            var binary = (BinaryExpressionSyntax)ParseExpr("a >> 2");
            Assert.Equal(XsSyntaxKind.RSHIFT, binary.OperatorToken.Kind());
            Assert.Equal(">>", binary.OperatorToken.Text);
            // with a space in between it is not a shift: the second '>' has a missing left operand
            Assert.Equal("Binary(>)[Binary(>)[Name, Name], Literal]", TreeDump.Shape(ParseExpr("a > > 2")));
        }

        [Fact]
        public void ParseExpression_VoDialect()
        {
            Assert.Equal("Binary(.AND.)[Name, Unary(.NOT.)[Name]]", TreeDump.Shape(ParseExpr("a .AND. .NOT. b", VO)));
            Assert.Equal("Invocation[MemberAccess(:)[Name, Name], Args(3)]", TreeDump.Shape(ParseExpr("SELF:Foo(1, , 3)", VO)));
        }

        [Fact]
        public void ParseExpression_Dump_IsGolden()
        {
            var dump = TreeDump.Dump(ParseExpr("a + 1"));
            Assert.Equal(
                "BinaryExpression[0..5)\n" +
                "  NameExpression[0..1)\n" +
                "    ID[0..1) \"a\"\n" +
                "  PLUS[2..3) \"+\"\n" +
                "  LiteralExpression[4..5)\n" +
                "    INT_CONST[4..5) \"1\"\n",
                dump);
        }
    }
}
