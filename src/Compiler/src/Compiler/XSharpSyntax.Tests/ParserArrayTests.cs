//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Typed literal arrays (XSharp.g4 literalArray with '&lt;' datatype '&gt;'), STACKALLOC (expression
    /// #stackAllocExpression), array creation with an array type (primary #ctorCall with datatype #arrayDatatype / #arrayOfType)
    /// and the x][y form of arraysub for VOSTRUCT members and declarators. '&lt;' starts a typed
    /// literal array only when a complete type, '&gt;' and '{' follow; otherwise it stays a comparison operator. Every test runs in
    /// the Core and VO dialects and in both parse modes unless it says otherwise.
    /// </summary>
    public class ParserArrayTests
    {
        private static readonly XsParseMode[] Modes = { XsParseMode.Ide, XsParseMode.Compiler };

        private static readonly XSharpParseOptions[] Dialects = { XSharpParseOptions.Default, TestParser.VO };

        private static string Diagnostics(XsSyntaxTree tree)
            => string.Join("; ", tree.GetParseDiagnostics().Select(d => $"{d.Code}@{d.Location.SourceSpan.Start}+{d.Location.SourceSpan.Length}"));

        /// <summary>Parses the source in every dialect and mode (round trip, no diagnostics) and returns the trees.</summary>
        private static List<XsSyntaxTree> ParseAll(string src, XSharpParseOptions[]? dialects = null)
        {
            var trees = new List<XsSyntaxTree>();
            foreach (var options in dialects ?? Dialects)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse(src, options, mode);
                    Assert.True(!tree.GetParseDiagnostics().Any(), options.Dialect + " " + mode + " '" + src + "': " + Diagnostics(tree));
                    trees.Add(tree);
                }
            }
            return trees;
        }

        /// <summary>
        /// The single statement of a function body with <paramref name="line"/> (Core, Ide mode); its shape is equal in every dialect
        /// and mode (the tokens may differ: VO lexes the ranks behind '&gt;' as one bracketed string, see BracketedStringRank_Vo).
        /// </summary>
        private static StatementSyntax Statement(string line)
        {
            var statements = ParseAll("FUNCTION F() AS USUAL\r\n" + line + "\r\n")
                .Select(t => Assert.IsType<FunctionDeclarationSyntax>(t.Root.Members.Single()).Body.Statements.Single())
                .ToList();
            string ShapeOf(StatementSyntax s) => TreeDump.Shape(s) + " / " + TreeDump.Shape(ExpressionOf(s));
            Assert.All(statements, s => Assert.Equal(ShapeOf(statements[0]), ShapeOf(s)));
            return statements[0];
        }

        /// <summary>The expression of the statement: a declarator's initializer, the value of RETURN / THROW, or the expression itself.</summary>
        private static ExpressionSyntax? ExpressionOf(StatementSyntax statement) => statement switch
        {
            LocalDeclarationStatementSyntax l => l.Declarators.Single().Initializer,
            ReturnStatementSyntax r => r.Expression,
            ThrowStatementSyntax t => t.Expression,
            ExpressionStatementSyntax e => e.Expressions.Single(),
            IfStatementSyntax i => i.Condition,
            _ => null,
        };

        private static string Shape(string line) => TreeDump.Shape(ExpressionOf(Statement(line)));

        [Fact]
        public void TypedLiteralArray_Forms()
        {
            Assert.Equal("Array<INT>(2)", Shape("LOCAL a := <INT>{1, 2}"));
            Assert.Equal("Array<STRING>(0)", Shape("LOCAL s := <STRING>{}"));
            Assert.Equal("Array<OBJECT>(2)", Shape("THROW <OBJECT>{ a, b }"));
            Assert.Equal("Array<OBJECT>(2)", Shape("RETURN <OBJECT>{ a, b }"));
            // '>>' lexes as two GT tokens: the first closes the generic argument list, the second the element type
            Assert.Equal("Array<Generic(List)<INT>>(1)", Shape("LOCAL l := <List<INT>>{ l1 }"));
            Assert.Equal("Array<Qualified(Id(System).Id(Object))>(1)", Shape("LOCAL o := <System.Object>{ NIL }"));
            // the element type is any datatype (XSharp.g4 literalArray: LT datatype GT)
            Assert.Equal("Array<Pointer(INT)>(1)", Shape("LOCAL p := <INT PTR>{ NULL }"));
            Assert.Equal("Array<ArrayType(INT)[]>(1)", Shape("LOCAL m := <INT[]>{ NULL }"));
            // as an argument, an operand and the start of a postfix chain
            Assert.Equal("Invocation[Name, Args(2)]", Shape("Foo(<INT>{1}, <STRING>{ \"a\" })"));
            Assert.Equal("Invocation[MemberAccess(:)[Array<INT>(1), Name], Args(0)]", Shape("<INT>{1}:ToString()"));
            Assert.Equal("Binary(+)[Literal, ElementAccess[Array<INT>(2), Args(1)]]", Shape("RETURN 1 + <INT>{1, 2}[1]"));

            var array = Assert.IsType<LiteralArrayExpressionSyntax>(ExpressionOf(Statement("LOCAL a := <INT>{1, 2}")));
            Assert.Equal(XsSyntaxKind.LiteralArrayExpression, array.Kind());
            Assert.Equal(XsSyntaxKind.LT, array.LessThanToken.Kind());
            Assert.Equal("INT", Assert.IsType<PredefinedTypeSyntax>(array.ElementType).Keyword.Text);
            Assert.Equal(XsSyntaxKind.GT, array.GreaterThanToken.Kind());
            Assert.Equal(XsSyntaxKind.LCURLY, array.OpenBraceToken.Kind());
            Assert.Equal(2, array.Elements.Count);
            Assert.Equal("<INT>{1, 2}", array.ToString());

            // an untyped literal array has none of the three
            var untyped = Assert.IsType<LiteralArrayExpressionSyntax>(ExpressionOf(Statement("LOCAL a := {1, 2}")));
            Assert.Equal(XsSyntaxKind.None, untyped.LessThanToken.Kind());
            Assert.Null(untyped.ElementType);
            Assert.Equal(XsSyntaxKind.None, untyped.GreaterThanToken.Kind());
        }

        /// <summary>A typed literal array as the value of a DEFINE and a GLOBAL (the String.prg GLOBAL).</summary>
        [Fact]
        public void TypedLiteralArray_DefineAndGlobal()
        {
            foreach (var tree in ParseAll("DEFINE D := <INT>{1, 2}\r\nINTERNAL GLOBAL t := <CHAR>{ ' ' } AS CHAR[]\r\nGLOBAL g AS INT\r\n"))
            {
                Assert.Equal(new[] { "DEFINE D := Array<INT>(2)", "INTERNAL GLOBAL t := Array<CHAR>(1) AS ArrayType(CHAR)[]", "GLOBAL g AS INT" },
                    tree.Root.Members.Select(m => TreeDump.Shape(m)).ToArray());
            }
        }

        [Fact]
        public void ArrayCreation_Forms()
        {
            Assert.Equal("ObjectCreation[ArrayType(DWORD)[], Args(1)]", Shape("LOCAL a := DWORD[]{10}"));
            Assert.Equal("ObjectCreation[ArrayType(Generic(List)<INT>)[], Args(1)]", Shape("LOCAL l := List<INT>[]{2}"));
            Assert.Equal("ObjectCreation[ArrayType(INT)[,], Args(2)]", Shape("LOCAL m := INT[,]{2, 3}"));
            Assert.Equal("ObjectCreation[ArrayType(Generic(Dictionary)<INT, STRING>)[,], Args(2)]", Shape("LOCAL d := Dictionary<INT, STRING>[,]{2, 3}"));
            Assert.Equal("ObjectCreation[ArrayType(Qualified(Id(System).Id(Byte)))[], Args(1)]", Shape("LOCAL b := System.Byte[]{4}"));
            Assert.Equal("ObjectCreation[ArrayType(Id(Foo))[][], Args(1)]", Shape("LOCAL j := Foo[][]{3}"));
            // ARRAY OF T with the collection initializer behind the argument braces
            Assert.Equal("ObjectCreation[ArrayOf(INT), Args(1), Collection{Literal, Literal, Literal, Literal, Literal}]",
                Shape("LOCAL o := ARRAY OF INT {5} { 1, 2, 3, 4, 5 }"));
            Assert.Equal("ObjectCreation[ArrayOf(Id(Foo)), Args(0)]", Shape("LOCAL e := ARRAY OF Foo{}"));
            Assert.Equal("StackAlloc[Array<DWORD>(2)]", Shape("LOCAL p := STACKALLOC <DWORD>{1, 2}"));
            Assert.Equal("StackAlloc[ObjectCreation[ArrayType(DWORD)[], Args(1)]]", Shape("LOCAL q := STACKALLOC DWORD[]{10}"));
            // the operand is parsed at the prefix level: a binary operator behind it applies to the STACKALLOC expression
            Assert.Equal("Binary(+)[StackAlloc[Name], Literal]", Shape("LOCAL r := STACKALLOC n + 1"));

            var creation = Assert.IsType<ObjectCreationExpressionSyntax>(ExpressionOf(Statement("LOCAL a := DWORD[]{10}")));
            var type = Assert.IsType<ArrayTypeSyntax>(creation.Type);
            Assert.Equal("DWORD", Assert.IsType<PredefinedTypeSyntax>(type.ElementType).Keyword.Text);
            Assert.Equal("[]", type.RankSpecifiers.Single().ToString());
            Assert.Equal("10", creation.Arguments.Single().ToString());

            var stackAlloc = Assert.IsType<StackAllocExpressionSyntax>(ExpressionOf(Statement("LOCAL p := STACKALLOC <DWORD>{1, 2}")));
            Assert.Equal(XsSyntaxKind.StackAllocExpression, stackAlloc.Kind());
            Assert.Equal(XsSyntaxKind.STACKALLOC, stackAlloc.StackAllocKeyword.Kind());
            Assert.IsType<LiteralArrayExpressionSyntax>(stackAlloc.Expression);
        }

        /// <summary>
        /// VO lexes '[' behind '&gt;' as the start of a bracketed string: the ranks of List&lt;INT&gt;[] are one BRACKETED_STRING_CONST
        /// token, which XSharp.g4 arrayRank accepts (String=BRACKETED_STRING_CONST). It is a rank in a type and in an array creation;
        /// Core lexes LBRKT RBRKT. A bracketed string with other text than commas is no rank.
        /// </summary>
        [Fact]
        public void BracketedStringRank_Vo()
        {
            Assert.Equal("LOCAL t AS ArrayType(Generic(List)<INT>)[]", TreeDump.Shape(Statement("LOCAL t AS List<INT>[]")));
            Assert.Equal("LOCAL t AS ArrayType(Generic(List)<INT>)[,]", TreeDump.Shape(Statement("LOCAL t AS List<INT>[ , ]")));
            foreach (var mode in Modes)
            {
                var local = Assert.IsType<LocalDeclarationStatementSyntax>(Assert.IsType<FunctionDeclarationSyntax>(
                    Parse("FUNCTION F() AS VOID\r\nLOCAL t := List<INT>[]{2}\r\n", TestParser.VO, mode).Root.Members.Single()).Body.Statements.Single());
                var rank = Assert.IsType<ArrayTypeSyntax>(Assert.IsType<ObjectCreationExpressionSyntax>(local.Declarators.Single().Initializer).Type).RankSpecifiers.Single();
                Assert.Equal(XsSyntaxKind.BRACKETED_STRING_CONST, rank.OpenBracketToken.Kind());
                Assert.Equal("[]", rank.OpenBracketToken.Text);
                Assert.Equal(XsSyntaxKind.None, rank.CloseBracketToken.Kind());
                Assert.NotEmpty(Parse("FUNCTION F() AS VOID\r\nLOCAL t AS List<INT>[x]\r\n", TestParser.VO, mode).GetParseDiagnostics());
            }
        }

        /// <summary>
        /// STACKALLOC is a soft keyword (keywordsoft): followed by '(' it is a call (the predicate of #stackAllocExpression), at the
        /// end of an expression or before an operator it is a name; R883.prg declares and prints a local named STACKALLOC.
        /// </summary>
        [Fact]
        public void StackAlloc_AsName()
        {
            Assert.Equal("Invocation[Name, Args(1)]", Shape("RETURN STACKALLOC(1)"));
            Assert.Equal("Name", Shape("RETURN stackalloc"));
            Assert.Equal("Binary(+)[Name, Literal]", Shape("RETURN stackalloc + 1"));
            Assert.Equal("Invocation[MemberAccess(:)[Name, Name], Args(0)]", Shape("RETURN stackalloc:ToString()"));
            Assert.Equal("Binary(<)[Name, Name]", Shape("RETURN stackalloc < n"));
            Assert.Equal("LOCAL STACKALLOC := Literal AS STRING", TreeDump.Shape(Statement("LOCAL STACKALLOC := \"sometext\" AS STRING")));
        }

        /// <summary>'&lt;' without a complete type, '&gt;' and '{' behind it stays a comparison operator.</summary>
        [Fact]
        public void LessThan_StaysComparison()
        {
            Assert.Equal("Binary(.AND.)[Binary(<)[Name, Name], Binary(>)[Name, Name]]", Shape("IF a < b .AND. c > d\r\nENDIF"));
            Assert.Equal("Assignment[Name, Binary(<)[Name, Name]]", Shape("x := a < b"));
            var call = Assert.IsType<InvocationExpressionSyntax>(ExpressionOf(Statement("f(a < b, c > d)")));
            Assert.Equal(new[] { "Binary(<)[Name, Name]", "Binary(>)[Name, Name]" }, call.Arguments.Select(a => TreeDump.Shape(a.Expression)).ToArray());
            Assert.Equal("Assignment[Name, Binary(<)[Name, Array<INT>(1)]]", Shape("x := a < <INT>{1}"));
            Assert.Equal("Binary(<)[Name, Literal]", Shape("RETURN a < 10"));
        }

        /// <summary>A '&lt;' at the start of an expression without the rest of a typed literal array is no array and keeps its diagnostic.</summary>
        [Fact]
        public void LessThan_WithoutTypedArray_IsAnError()
        {
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    foreach (var line in new[] { "x := <INT> 1", "x := <INT>", "x := < 1", "x := <a b>{1}" })
                    {
                        var tree = Parse("FUNCTION F() AS VOID\r\n" + line + "\r\n", options, mode);
                        Assert.NotEmpty(tree.GetParseDiagnostics());
                        Assert.DoesNotContain(tree.Root.DescendantNodes(), n => n is LiteralArrayExpressionSyntax a && a.ElementType != null);
                    }
                }
            }
        }

        /// <summary>
        /// XSharp.g4 379 arraysub, x][y form: the dimensions of MEMBER DIM and of a DIM declarator are separated by
        /// ',' or by '][' (one separator token, the trivia between the two brackets kept in its text); one form per list, as in
        /// ANTLR. A MEMBER without DIM takes no brackets (ANTLR rejects it, the line keeps its diagnostic).
        /// </summary>
        [Fact]
        public void VoStructMember_ArraySub()
        {
            foreach (var mode in Modes)
            {
                var tree = Parse("VOSTRUCT S\r\n    MEMBER DIM a[2][3] AS INT\r\n    MEMBER DIM b[2, 3] AS INT\r\n    MEMBER DIM c[2] [3][4] AS INT\r\n", TestParser.VO, mode);
                Assert.True(!tree.GetParseDiagnostics().Any(), mode + ": " + Diagnostics(tree));
                var members = Assert.IsType<VoStructDeclarationSyntax>(tree.Root.Members.Single()).Members;
                Assert.Equal(new[] { "MEMBER DIM a[2] AS INT", "MEMBER DIM b[2] AS INT", "MEMBER DIM c[3] AS INT" }, members.Select(m => TreeDump.Shape(m)).ToArray());
                var a = members[0].Dimensions;
                Assert.Equal(new[] { "2", "3" }, a.Select(d => d.ToString()).ToArray());
                Assert.Equal(XsSyntaxKind.RBRKT, a.GetSeparator(0).Kind());
                Assert.Equal("][", a.GetSeparator(0).Text);
                Assert.Equal(XsSyntaxKind.COMMA, members[1].Dimensions.GetSeparator(0).Kind());
                Assert.Equal("] [", members[2].Dimensions.GetSeparator(0).Text);
                Assert.Equal("][", members[2].Dimensions.GetSeparator(1).Text);
            }
            foreach (var bad in new[] { "    MEMBER a[2][3] AS INT", "    MEMBER DIM a[1, 2][3] AS INT", "    MEMBER DIM a[1][2, 3] AS INT" })
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse("VOSTRUCT S\r\n" + bad + "\r\n    MEMBER z AS INT\r\n", TestParser.VO, mode);
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                    Assert.All(tree.GetParseDiagnostics(), d => Assert.Equal(1, d.Location.GetLineSpan().StartLinePosition.Line));
                    Assert.Equal(2, Assert.IsType<VoStructDeclarationSyntax>(tree.Root.Members.Single()).Members.Count);
                }
            }
        }

        /// <summary>The x][y form in the declarators: LOCAL DIM, GLOBAL DIM, a class variable and a file-wide PUBLIC (memvar).</summary>
        [Fact]
        public void Declarator_ArraySub()
        {
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(Statement("LOCAL DIM a[2][3] AS INT"));
            Assert.Equal("LOCAL DIM a[2] AS INT", TreeDump.Shape(local));
            Assert.Equal("][", local.Declarators.Single().Dimensions.GetSeparator(0).Text);
            foreach (var tree in ParseAll("GLOBAL DIM g[2][3] AS INT\r\nCLASS C\r\n    EXPORT DIM f[2] [3] AS INT\r\nEND CLASS\r\n"))
            {
                var global = Assert.IsType<GlobalDeclarationSyntax>(tree.Root.Members[0]);
                Assert.Equal("GLOBAL DIM g[2] AS INT", TreeDump.Shape(global));
                var field = Assert.IsType<FieldDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[1]).Members.Single());
                Assert.Equal("] [", field.Declarators.Single().Dimensions.GetSeparator(0).Text);
            }
            foreach (var tree in ParseAll("PUBLIC a[2][3]\r\nFUNCTION F() AS VOID\r\n", new[] { TestParser.VO }))
            {
                var variable = Assert.IsType<FileWideVariableDeclarationSyntax>(tree.Root.Members[0]).Variables.Single();
                Assert.Equal(2, variable.Dimensions.Count);
                Assert.Equal("][", variable.Dimensions.GetSeparator(0).Text);
            }
        }
    }
}
