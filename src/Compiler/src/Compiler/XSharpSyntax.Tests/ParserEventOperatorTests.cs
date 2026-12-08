//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// EVENT, OPERATOR and DESTRUCTOR (XSharp.g4 event_, eventLineAccessor, eventAccessor, operator_, overloadedOps,
    /// conversionOps, destructor).
    /// </summary>
    public class ParserEventOperatorTests
    {
        private static XsSyntaxTree ParseClean(string src)
        {
            var tree = Parse(src);
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.DoesNotContain(tree.Root.DescendantTrivia(), t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
            return tree;
        }

        private static SyntaxList<MemberDeclarationSyntax> ClassMembers(XsSyntaxTree tree)
            => Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members;

        private static T InClass<T>(string member) where T : MemberDeclarationSyntax
            => Assert.IsType<T>(ClassMembers(ParseClean("CLASS C\r\n" + member + "\r\nEND CLASS\r\n")).Single());

        private static string Shapes(SeparatedSyntaxList<ExpressionSyntax> expressions) => string.Join(" | ", expressions.Select(e => TreeDump.Shape(e)));

        // ---- EVENT ----

        [Fact]
        public void Event_Simple()
        {
            var e = InClass<EventDeclarationSyntax>("EVENT Changed AS EventHandler");
            Assert.Equal(XsSyntaxKind.EventDeclaration, e.Kind());
            Assert.Equal(XsSyntaxKind.EVENT, e.EventKeyword.Kind());
            Assert.Null(e.ExplicitInterface);
            Assert.Equal("Changed", e.Identifier.Text);
            Assert.Equal("Id(EventHandler)", TreeDump.Shape(e.Type));
            Assert.Empty(e.LineAccessors);
            Assert.Equal(XsSyntaxKind.EOS, e.Eos.Kind());
            Assert.Empty(e.Accessors);
            Assert.Null(e.End);

            // a top-level EVENT is an entity too; a single-line event does not take the next member or a lone END
            var tree = ParseClean("PUBLIC EVENT Changed AS EventHandler\r\nFUNCTION F() AS VOID\r\nRETURN\r\n");
            var top = Assert.IsType<EventDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(XsSyntaxKind.PUBLIC, top.Modifiers.Single().Kind());
            Assert.Equal("PUBLIC EVENT Changed AS EventHandler\r\n", top.ToFullString());
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);

            var members = ClassMembers(ParseClean("CLASS C\r\nEVENT E AS EventHandler\r\nMETHOD M()\r\nRETURN\r\nEND CLASS\r\n"));
            Assert.Equal(2, members.Count);
            Assert.Empty(Assert.IsType<EventDeclarationSyntax>(members[0]).Accessors);
        }

        [Fact]
        public void Event_LineAccessors()
        {
            var e = InClass<EventDeclarationSyntax>("EVENT E AS EventHandler ADD _e += value REMOVE _e -= value");
            Assert.Equal(new[] { XsSyntaxKind.AddAccessorDeclaration, XsSyntaxKind.RemoveAccessorDeclaration }, e.LineAccessors.Select(a => a.Kind()));
            Assert.Equal(XsSyntaxKind.ADD, e.LineAccessors[0].Keyword.Kind());
            Assert.Equal("Assignment[Name, Name]", Shapes(e.LineAccessors[0].Expressions));
            Assert.Equal("Assignment[Name, Name]", Shapes(e.LineAccessors[1].Expressions));
            Assert.All(e.LineAccessors, a =>
            {
                Assert.Equal(0, a.Eos.RawKind);
                Assert.Null(a.Body);
                Assert.Null(a.End);
            });
            Assert.Empty(e.Accessors);
            Assert.Null(e.End);

            // expression lists, a cast of VALUE, ADD without expression (La(2) predicate: ADD REMOVE), accessor attributes
            var lists = InClass<EventDeclarationSyntax>("EVENT F AS EventHandler ADD Log(), _f := (EventHandler) value REMOVE");
            Assert.Equal("Invocation[Name, Args(0)] | Assignment[Name, Cast[Id(EventHandler), Name]]", Shapes(lists.LineAccessors[0].Expressions));
            Assert.Empty(lists.LineAccessors[1].Expressions);
            var bare = InClass<EventDeclarationSyntax>("EVENT G AS EventHandler [Foo] ADD PRIVATE REMOVE");
            Assert.Equal("[Foo]", TreeDump.Shape(bare.LineAccessors[0].AttributeLists.Single()));
            Assert.Empty(bare.LineAccessors[0].Expressions);
            Assert.Equal(XsSyntaxKind.PRIVATE, bare.LineAccessors[1].Modifiers.Single().Kind());
        }

        [Fact]
        public void Event_MultiLine()
        {
            var e = InClass<EventDeclarationSyntax>("EVENT E AS EventHandler\r\nADD\r\n_e += value\r\nEND ADD\r\nREMOVE\r\n_e -= value\r\nEND REMOVE\r\nEND EVENT");
            Assert.Empty(e.LineAccessors);
            Assert.Equal(new[] { XsSyntaxKind.AddAccessorDeclaration, XsSyntaxKind.RemoveAccessorDeclaration }, e.Accessors.Select(a => a.Kind()));
            var add = e.Accessors[0];
            Assert.Equal(XsSyntaxKind.EOS, add.Eos.Kind());
            var statement = Assert.IsType<ExpressionStatementSyntax>(add.Body!.Statements.Single());
            Assert.Equal("Assignment[Name, Name]", TreeDump.Shape(statement.Expressions.Single()));
            Assert.Equal(XsSyntaxKind.ADD, add.End!.TrailingToken.Kind());
            Assert.Equal(XsSyntaxKind.REMOVE, e.Accessors[1].End!.TrailingToken.Kind());
            Assert.Equal(XsSyntaxKind.END, e.End!.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.EVENT, e.End.TrailingToken.Kind());

            var arrows = InClass<EventDeclarationSyntax>("EVENT F AS EventHandler\r\nADD => _f += value\r\nREMOVE => _f -= (EventHandler) value\r\nEND");
            Assert.Equal("Arrow[Assignment[Name, Name]]", TreeDump.Shape(arrows.Accessors[0].ExpressionBody));
            Assert.Equal("Arrow[Assignment[Name, Cast[Id(EventHandler), Name]]]", TreeDump.Shape(arrows.Accessors[1].ExpressionBody));
            Assert.All(arrows.Accessors, a => Assert.Null(a.Body));
            Assert.Equal(0, arrows.End!.TrailingToken.RawKind);
        }

        [Fact]
        public void Event_MultiLine_VoStyleWithoutEnds()
        {
            var src = "CLASS C\r\nEVENT E AS EventHandler\r\nADD\r\n_e += value\r\nREMOVE\r\n_e -= value\r\nMETHOD M()\r\nRETURN\r\nEND CLASS\r\n";
            var members = ClassMembers(ParseClean(src));
            Assert.Equal(2, members.Count);
            var e = Assert.IsType<EventDeclarationSyntax>(members[0]);
            Assert.Equal(2, e.Accessors.Count);
            Assert.All(e.Accessors, a => Assert.Null(a.End));
            Assert.Null(e.End);
            Assert.IsType<MethodDeclarationSyntax>(members[1]);
        }

        [Fact]
        public void Event_ExplicitInterface()
        {
            var e = InClass<EventDeclarationSyntax>("EVENT INotify.Changed AS EventHandler");
            Assert.Equal("Id(INotify).", TreeDump.Shape(e.ExplicitInterface));
            Assert.Equal("Changed", e.Identifier.Text);
            var g = InClass<EventDeclarationSyntax>("EVENT Ns.IFoo<T>.Changed AS EventHandler ADD _e += value");
            Assert.Equal("Qualified(Id(Ns).Generic(IFoo)<Id(T)>).", TreeDump.Shape(g.ExplicitInterface));
            Assert.Single(g.LineAccessors);
        }

        // ---- OPERATOR ----

        [Fact]
        public void Operator_Binary()
        {
            var o = InClass<OperatorDeclarationSyntax>("STATIC OPERATOR +(a AS Foo, b AS Foo) AS Foo\r\nRETURN Foo{a:V + b:V}\r\nEND OPERATOR");
            Assert.Equal(XsSyntaxKind.OperatorDeclaration, o.Kind());
            Assert.Equal(XsSyntaxKind.STATIC, o.Modifiers.Single().Kind());
            Assert.Equal(XsSyntaxKind.OPERATOR, o.OperatorKeyword.Kind());
            Assert.Equal(XsSyntaxKind.PLUS, o.OperatorToken.Kind());
            Assert.Equal(0, o.SecondGreaterThanToken.RawKind);
            Assert.Equal(new[] { "a", "b" }, o.ParameterList.Parameters.Select(p => p.Identifier.Text));
            Assert.Equal("Id(Foo)", TreeDump.Shape(o.ReturnType));
            Assert.Null(o.ExpressionBody);
            Assert.IsType<ReturnStatementSyntax>(o.Body.Statements.Single());
            Assert.Equal(XsSyntaxKind.OPERATOR, o.End!.TrailingToken.Kind());
        }

        /// <summary>
        /// An OPERATOR without its operator token reports "'overloadable operator' expected" at the
        /// missing token, not the "PLUS expected" of the placeholder token kind; the tree keeps the missing PLUS.
        /// </summary>
        [Fact]
        public void Operator_MissingOperatorToken_Message()
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var src = "CLASS C\r\nSTATIC OPERATOR Foo(a AS C, b AS C) AS C\r\nRETURN a\r\nEND OPERATOR\r\nEND CLASS\r\n";
                var tree = Parse(src, mode: mode);
                var o = Assert.IsType<OperatorDeclarationSyntax>(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single()).Members.Single());
                Assert.True(o.OperatorToken.IsMissing);
                var diagnostics = tree.GetParseDiagnostics();
                var d = diagnostics.First();
                Assert.Contains("'overloadable operator' expected", d.GetMessage());
                Assert.Equal(src.IndexOf("Foo(", System.StringComparison.Ordinal), d.Location.SourceSpan.Start);
                Assert.DoesNotContain(diagnostics, x => x.GetMessage().Contains("PLUS"));
            }
        }

        /// <summary>'&gt;&gt;' is lexed as two GT tokens; the comparison in the body stays an expression.</summary>
        [Fact]
        public void Operator_ShiftRight()
        {
            var o = InClass<OperatorDeclarationSyntax>("OPERATOR >>(a AS Foo, n AS INT) AS Foo\r\nIF n > 0\r\nRETURN Foo{a:V >> n}\r\nENDIF\r\nRETURN a\r\nEND OPERATOR");
            Assert.Equal(XsSyntaxKind.OperatorDeclaration, o.Kind());
            Assert.Equal(XsSyntaxKind.GT, o.OperatorToken.Kind());
            Assert.Equal(XsSyntaxKind.GT, o.SecondGreaterThanToken.Kind());
            Assert.Equal(2, o.ParameterList.Parameters.Count);
            var ifStatement = Assert.IsType<IfStatementSyntax>(o.Body.Statements[0]);
            Assert.Equal("Binary(>)[Name, Literal]", TreeDump.Shape(ifStatement.Condition));
            Assert.NotNull(o.End);

            // '<<' is one LSHIFT token
            var l = InClass<OperatorDeclarationSyntax>("OPERATOR <<(a AS Foo, n AS INT) AS Foo => a");
            Assert.Equal(XsSyntaxKind.LSHIFT, l.OperatorToken.Kind());
            Assert.Equal(0, l.SecondGreaterThanToken.RawKind);
        }

        [Fact]
        public void Operator_GreaterThan()
        {
            var o = InClass<OperatorDeclarationSyntax>("OPERATOR >(a AS Foo, b AS Foo) AS LOGIC\r\nRETURN a:V > b:V");
            Assert.Equal(XsSyntaxKind.GT, o.OperatorToken.Kind());
            Assert.Equal(0, o.SecondGreaterThanToken.RawKind);
            Assert.Equal(2, o.ParameterList.Parameters.Count);
            var ret = Assert.IsType<ReturnStatementSyntax>(o.Body.Statements.Single());
            Assert.Equal("Binary(>)[MemberAccess(:)[Name, Name], MemberAccess(:)[Name, Name]]", TreeDump.Shape(ret.Expression));
            Assert.Null(o.End);

            foreach (var (text, kind) in new[] { (">=", XsSyntaxKind.GTE), ("<", XsSyntaxKind.LT), ("==", XsSyntaxKind.EEQ), ("!=", XsSyntaxKind.NEQ),
                ("-", XsSyntaxKind.MINUS), ("*", XsSyntaxKind.MULT), ("++", XsSyntaxKind.INC), ("TRUE", XsSyntaxKind.TRUE_CONST) })
            {
                var other = InClass<OperatorDeclarationSyntax>("OPERATOR " + text + "(a AS Foo, b AS Foo) AS LOGIC => TRUE");
                Assert.Equal(kind, other.OperatorToken.Kind());
            }
        }

        [Fact]
        public void Operator_Implicit()
        {
            var o = InClass<OperatorDeclarationSyntax>("STATIC OPERATOR IMPLICIT(a AS Foo) AS INT\r\nRETURN a:V");
            Assert.Equal(XsSyntaxKind.ConversionOperatorDeclaration, o.Kind());
            Assert.Equal(XsSyntaxKind.IMPLICIT, o.OperatorToken.Kind());
            Assert.Equal("INT", TreeDump.Shape(o.ReturnType));
            var e = InClass<OperatorDeclarationSyntax>("STATIC OPERATOR EXPLICIT(a AS INT) AS Foo => Foo{a}");
            Assert.Equal(XsSyntaxKind.ConversionOperatorDeclaration, e.Kind());
            Assert.Equal(XsSyntaxKind.EXPLICIT, e.OperatorToken.Kind());
        }

        [Fact]
        public void Operator_ExpressionBody()
        {
            var o = InClass<OperatorDeclarationSyntax>("OPERATOR -(a AS Foo) AS Foo => a:Negate()");
            Assert.Equal(XsSyntaxKind.MINUS, o.OperatorToken.Kind());
            Assert.Equal("Arrow[Invocation[MemberAccess(:)[Name, Name], Args(0)]]", TreeDump.Shape(o.ExpressionBody));
            Assert.Empty(o.Body.Statements);
            Assert.Null(o.End);
        }

        // ---- DESTRUCTOR ----

        [Fact]
        public void Destructor_Forms()
        {
            // Not Close(): the standard header's #command CLOSE claims 'Close()' as the compiler does (xsc rewrites it to
            // '()->( DbCloseArea() )'), so the body statement would be a UdcStatement
            var d = InClass<DestructorDeclarationSyntax>("DESTRUCTOR()\r\nDispose()\r\nEND DESTRUCTOR");
            Assert.Equal(XsSyntaxKind.DestructorDeclaration, d.Kind());
            Assert.Equal(XsSyntaxKind.LPAREN, d.OpenParenToken.Kind());
            Assert.Equal(XsSyntaxKind.RPAREN, d.CloseParenToken.Kind());
            Assert.Equal(0, d.ClassKeyword.RawKind);
            Assert.IsType<ExpressionStatementSyntax>(d.Body.Statements.Single());
            Assert.Equal(XsSyntaxKind.DESTRUCTOR, d.End!.TrailingToken.Kind());

            // VO: DESTRUCTOR CLASS Foo at file level
            var tree = ParseClean("DESTRUCTOR CLASS Foo\r\nClose()\r\nEND DESTRUCTOR\r\n");
            var vo = Assert.IsType<DestructorDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(0, vo.OpenParenToken.RawKind);
            Assert.Equal(XsSyntaxKind.CLASS, vo.ClassKeyword.Kind());
            Assert.Equal("Foo", vo.ClassName.Text);
            Assert.NotNull(vo.End);

            var arrow = InClass<DestructorDeclarationSyntax>("DESTRUCTOR() => Close()");
            Assert.Equal("Arrow[Invocation[Name, Args(0)]]", TreeDump.Shape(arrow.ExpressionBody));
            Assert.Empty(arrow.Body.Statements);
            Assert.Null(arrow.End);

            var bare = InClass<DestructorDeclarationSyntax>("DESTRUCTOR\r\nClose()");
            Assert.Equal(0, bare.OpenParenToken.RawKind);
            Assert.Single(bare.Body.Statements);

            var noParens = InClass<DestructorDeclarationSyntax>("DESTRUCTOR => Close()");
            Assert.NotNull(noParens.ExpressionBody);
        }

        [Fact]
        public void Members_InClass_AllParsed_RoundTrip()
        {
            var src = "CLASS Foo\r\n" +
                      "[Description(\"x\")] EVENT E AS EventHandler\r\n" +
                      "OPERATOR ==(a AS Foo, b AS Foo) AS LOGIC => a:V == b:V\r\n" +
                      "DESTRUCTOR()\r\n" +
                      "RETURN\r\n" +
                      "METHOD M() AS VOID\r\n" +
                      "RETURN\r\n" +
                      "END CLASS\r\n";
            var members = ClassMembers(ParseClean(src));
            Assert.Equal(4, members.Count);
            Assert.Equal("[Description(1)]", TreeDump.Shape(Assert.IsType<EventDeclarationSyntax>(members[0]).AttributeLists.Single()));
            Assert.IsType<OperatorDeclarationSyntax>(members[1]);
            Assert.IsType<DestructorDeclarationSyntax>(members[2]);
            Assert.IsType<MethodDeclarationSyntax>(members[3]);
        }

        private const string AdapterClass =
            "CLASS TestClass\r\n" +
            "EVENT INotify.Changed AS EventHandler ADD _e += value REMOVE _e -= value\r\n" +
            "EVENT Multi AS EventHandler\r\n" +
            "ADD\r\n" +
            "LOCAL old := _e AS EventHandler\r\n" +
            "_e += value\r\n" +
            "END ADD\r\n" +
            "REMOVE => _e -= value\r\n" +
            "END EVENT\r\n" +
            "STATIC OPERATOR >>(a AS TestClass, n AS INT) AS TestClass\r\n" +
            "LOCAL r := a AS TestClass\r\n" +
            "RETURN r\r\n" +
            "END OPERATOR\r\n" +
            "OPERATOR IMPLICIT(a AS TestClass) AS INT => 1\r\n" +
            "DESTRUCTOR()\r\n" +
            "LOCAL done := TRUE AS LOGIC\r\n" +
            "END DESTRUCTOR\r\n" +
            "END CLASS\r\n";

        [Fact]
        public void Adapter_Entities_NamesTypesSingleLine()
        {
            var file = XSharp.Syntax.Ide.XsIdeAdapter.Build(AdapterClass, "f.prg", new XSharp.Syntax.Ide.IdeOptions { Dialect = "Core", Locals = true });
            var members = file.Entities.Where(e => e.ParentPath == "TestClass").ToList();
            Assert.Equal(new[] { "Event", "Event", "Operator", "Operator", "Destructor" }, members.Select(e => e.Kind));
            Assert.Equal(new[] { "INotify.Changed", "Multi", ">>", "IMPLICIT", ".dtor" }, members.Select(e => e.Name));
            Assert.Equal(new[] { "EventHandler", "EventHandler", "TestClass", "INT", "VOID" }, members.Select(e => e.TypeName));
            Assert.Equal(new[] { true, false, false, false, false }, members.Select(e => e.SingleLine));
            Assert.Equal(new[] { "a", "n" }, members[2].Parameters.Select(p => p.Name));
            Assert.Equal(new[] { "STATIC", "OPERATOR", "END", "OPERATOR" }, members[2].BlockTokens.Select(t => t.Type));
            Assert.Equal("OPERATOR IMPLICIT(a AS TestClass) AS INT => 1", members[3].SourceCode);
            Assert.Equal(new[] { "EVENT", "END", "EVENT" }, members[1].BlockTokens.Select(t => t.Type));
            Assert.Empty(members[4].Parameters);

            // ADD / REMOVE accessors have the implicit Value local (also REMOVE =>), keyed by the event; line accessors have none
            Assert.Empty(file.LocalsByEntity["TestClass|Event|INotify.Changed|0"]);
            var locals = file.LocalsByEntity["TestClass|Event|Multi|0"];
            Assert.Equal(new[] { "Value", "old", "Value" }, locals.Select(l => l.Name));
            Assert.All(locals, l => Assert.Equal("EventHandler", l.TypeName));
            Assert.Equal(AdapterClass.IndexOf("ADD\r\nLOCAL", System.StringComparison.Ordinal), locals[0].Span.Start);
            Assert.Equal(new[] { "r" }, file.LocalsByEntity["TestClass|Operator|>>|0"].Select(l => l.Name));
            Assert.Equal(new[] { "done" }, file.LocalsByEntity["TestClass|Destructor|.dtor|0"].Select(l => l.Name));
        }

        [Fact]
        public void Adapter_AccessorBlocks()
        {
            var file = XSharp.Syntax.Ide.XsIdeAdapter.Build(AdapterClass, "f.prg", new XSharp.Syntax.Ide.IdeOptions { Dialect = "Core", Blocks = true });
            Assert.Equal(new[] { "Add", "Remove" }, file.Blocks.Select(b => b.Keyword));
            Assert.Equal(new[] { "End Add", "End Add" }, file.Blocks[0].Children.Select(c => c.Keyword));
            Assert.Empty(file.Blocks[1].Children);
        }

        /// <summary>The member-kind keys of corpus files C045 and C123 (baseline.tsv MissingInNew before this task).</summary>
        [Theory]
        [InlineData("CLASS TestClass\r\nDESTRUCTOR()\r\nEND CLASS\r\n", "TestClass|Destructor|.dtor|0")]
        [InlineData("CLASS MyTest\r\nEVENT ev AS EventHandler\r\nEND CLASS\r\n", "MyTest|Event|ev|0")]
        public void Adapter_MemberKindKeys(string src, string key)
        {
            var file = XSharp.Syntax.Ide.XsIdeAdapter.Build(src, "f.prg", new XSharp.Syntax.Ide.IdeOptions { Dialect = "Core", Locals = true });
            Assert.Contains(key, file.LocalsByEntity.Keys);
            Assert.Empty(file.Unsupported);
        }

        [Theory]
        [InlineData("EVENT E AS", typeof(EventDeclarationSyntax))]
        [InlineData("EVENT E AS T\nADD", typeof(EventDeclarationSyntax))]
        [InlineData("EVENT E AS T ADD", typeof(EventDeclarationSyntax))]
        [InlineData("OPERATOR +(", typeof(OperatorDeclarationSyntax))]
        [InlineData("OPERATOR >", typeof(OperatorDeclarationSyntax))]
        [InlineData("OPERATOR Foo(a AS INT)", typeof(OperatorDeclarationSyntax))]
        [InlineData("DESTRUCTOR(", typeof(DestructorDeclarationSyntax))]
        [InlineData("DESTRUCTOR() =>", typeof(DestructorDeclarationSyntax))]
        public void Truncated_RoundTrip(string src, System.Type memberType)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, mode: mode);
                Assert.IsType(memberType, tree.Root.Members.Single());
                // an accessor keyword alone after the header is a valid VO-style accessor line, as "PROPERTY P AS INT GET"
                if (src != "EVENT E AS T\nADD" && src != "EVENT E AS T ADD")
                {
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                }
            }
        }
    }
}
