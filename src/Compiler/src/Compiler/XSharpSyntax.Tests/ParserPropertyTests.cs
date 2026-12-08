//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// PROPERTY with accessors (XSharp.g4 property, propertyParameterList, propertyAutoAccessor, propertyLineAccessor,
    /// accessorModifiers, propertyAccessor): multi-line, indexed, AUTO and line accessors, VALUE in setters, VO-style
    /// properties without END lines.
    /// </summary>
    public class ParserPropertyTests
    {
        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options);
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.DoesNotContain(tree.Root.DescendantTrivia(), t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
            return tree;
        }

        private static SyntaxList<MemberDeclarationSyntax> ClassMembers(XsSyntaxTree tree)
            => Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).Members;

        private static PropertyDeclarationSyntax InClass(string member)
            => Assert.IsType<PropertyDeclarationSyntax>(ClassMembers(ParseClean("CLASS C\r\n" + member + "\r\nEND CLASS\r\n")).Single());

        private static string Shapes(SeparatedSyntaxList<ExpressionSyntax> expressions) => string.Join(" | ", expressions.Select(e => TreeDump.Shape(e)));

        [Fact]
        public void MultiLine_GetSet()
        {
            var p = InClass("PROPERTY P AS INT\r\nGET\r\nRETURN _p\r\nEND GET\r\nSET\r\n_p := value\r\nEND SET\r\nEND PROPERTY");
            Assert.Equal("P", p.Identifier.Text);
            Assert.Null(p.ParameterList);
            Assert.Equal("INT", TreeDump.Shape(p.Type));
            Assert.Equal(0, p.AutoKeyword.RawKind);
            Assert.Empty(p.LineAccessors);
            Assert.Equal(2, p.Accessors.Count);

            var get = p.Accessors[0];
            Assert.Equal(XsSyntaxKind.GetAccessorDeclaration, get.Kind());
            Assert.Equal(XsSyntaxKind.GET, get.Keyword.Kind());
            Assert.Empty(get.Expressions);
            Assert.Null(get.ExpressionBody);
            Assert.Equal(XsSyntaxKind.EOS, get.Eos.Kind());
            Assert.IsType<ReturnStatementSyntax>(get.Body!.Statements.Single());
            Assert.Equal(XsSyntaxKind.END, get.End!.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.GET, get.End.TrailingToken.Kind());

            var set = p.Accessors[1];
            Assert.Equal(XsSyntaxKind.SetAccessorDeclaration, set.Kind());
            var statement = Assert.IsType<ExpressionStatementSyntax>(set.Body!.Statements.Single());
            Assert.Equal("Assignment[Name, Name]", TreeDump.Shape(statement.Expressions.Single()));
            Assert.Equal(XsSyntaxKind.SET, set.End!.TrailingToken.Kind());

            Assert.Equal(XsSyntaxKind.END, p.End!.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.PROPERTY, p.End.TrailingToken.Kind());
        }

        [Fact]
        public void MultiLine_ArrowAccessors()
        {
            var p = InClass("PROPERTY P AS INT\r\nGET => _p\r\nSET => _p := value\r\nEND PROPERTY");
            Assert.Equal(2, p.Accessors.Count);
            Assert.Equal("Arrow[Name]", TreeDump.Shape(p.Accessors[0].ExpressionBody));
            Assert.Equal("Arrow[Assignment[Name, Name]]", TreeDump.Shape(p.Accessors[1].ExpressionBody));
            Assert.All(p.Accessors, a =>
            {
                Assert.Null(a.Body);
                Assert.Null(a.End);
                Assert.Equal(XsSyntaxKind.EOS, a.Eos.Kind());
                Assert.Empty(a.Expressions);
            });
            Assert.NotNull(p.End);
        }

        [Fact]
        public void MultiLine_BareEndLines_AndIfInsideGet()
        {
            var p = InClass("PROPERTY P AS INT\r\nGET\r\nIF x\r\nRETURN 1\r\nEND\r\nRETURN 2\r\nEND\r\nEND");
            var get = p.Accessors.Single();
            Assert.Equal(2, get.Body!.Statements.Count);
            Assert.IsType<IfStatementSyntax>(get.Body.Statements[0]);
            Assert.Equal(XsSyntaxKind.END, get.End!.EndKeyword.Kind());
            Assert.Equal(0, get.End.TrailingToken.RawKind);
            Assert.Equal(XsSyntaxKind.END, p.End!.EndKeyword.Kind());
            Assert.Equal(0, p.End.TrailingToken.RawKind);
        }

        [Fact]
        public void MultiLine_AccessorAttributesAndModifiers_UdcInSetBody()
        {
            var p = InClass("PROPERTY P AS INT\r\nPROTECTED GET\r\nRETURN 1\r\nEND GET\r\n[Foo] PRIVATE SET\r\nSET DELETED ON\r\nEND SET\r\nEND PROPERTY");
            Assert.Equal(XsSyntaxKind.PROTECTED, p.Accessors[0].Modifiers.Single().Kind());
            var set = p.Accessors[1];
            Assert.Equal("[Foo]", TreeDump.Shape(set.AttributeLists.Single()));
            Assert.Equal(XsSyntaxKind.PRIVATE, set.Modifiers.Single().Kind());
            Assert.IsType<UdcStatementSyntax>(set.Body!.Statements.Single());
        }

        [Fact]
        public void MultiLine_InterfaceAccessorsWithoutBodies()
        {
            var tree = ParseClean("INTERFACE I\r\nPROPERTY P AS INT\r\nGET\r\nSET\r\nEND PROPERTY\r\nEND INTERFACE\r\n");
            var p = Assert.IsType<PropertyDeclarationSyntax>(ClassMembers(tree).Single());
            Assert.Equal(new[] { XsSyntaxKind.GetAccessorDeclaration, XsSyntaxKind.SetAccessorDeclaration }, p.Accessors.Select(a => a.Kind()));
            Assert.All(p.Accessors, a => Assert.Empty(a.Body!.Statements));
            Assert.All(p.Accessors, a => Assert.Null(a.End));
        }

        [Fact]
        public void Indexed_Self()
        {
            var p = InClass("PROPERTY SELF[i AS INT] AS STRING\r\nGET\r\nRETURN _a[i]\r\nEND GET\r\nEND PROPERTY");
            Assert.Equal(XsSyntaxKind.SELF, p.Identifier.Kind());
            var list = Assert.IsType<BracketedParameterListSyntax>(p.ParameterList);
            Assert.Equal(XsSyntaxKind.LBRKT, list.OpenBracketToken.Kind());
            Assert.Equal(XsSyntaxKind.RBRKT, list.CloseBracketToken.Kind());
            var parameter = list.Parameters.Single();
            Assert.Equal("i", parameter.Identifier.Text);
            Assert.Equal("INT", TreeDump.Shape(parameter.Type));
            Assert.Equal("STRING", TreeDump.Shape(p.Type));
            Assert.Single(p.Accessors);
        }

        [Fact]
        public void Indexed_Parens()
        {
            var p = InClass("PROPERTY Item(i AS INT, j AS INT) AS STRING GET _a[i]");
            var list = Assert.IsType<BracketedParameterListSyntax>(p.ParameterList);
            Assert.Equal(XsSyntaxKind.LPAREN, list.OpenBracketToken.Kind());
            Assert.Equal(XsSyntaxKind.RPAREN, list.CloseBracketToken.Kind());
            Assert.Equal(new[] { "i", "j" }, list.Parameters.Select(x => x.Identifier.Text));
            var get = p.LineAccessors.Single();
            Assert.Equal(XsSyntaxKind.GetAccessorDeclaration, get.Kind());
            Assert.Equal("ElementAccess[Name, Args(1)]", Shapes(get.Expressions));
            Assert.Empty(p.Accessors);
            Assert.Null(p.End);
        }

        [Fact]
        public void ExplicitInterface()
        {
            var p = InClass("PROPERTY ITest.MyProp AS INT GET 1");
            Assert.Equal("Id(ITest).", TreeDump.Shape(p.ExplicitInterface));
            Assert.Equal("MyProp", p.Identifier.Text);
            Assert.Equal("Literal", Shapes(p.LineAccessors.Single().Expressions));
        }

        [Fact]
        public void Auto_AccessorsAndInitializer()
        {
            var p = InClass("PROPERTY P AS STRING AUTO GET PRIVATE SET := \"\"");
            Assert.Equal(XsSyntaxKind.AUTO, p.AutoKeyword.Kind());
            Assert.Equal(new[] { XsSyntaxKind.GetAccessorDeclaration, XsSyntaxKind.SetAccessorDeclaration }, p.LineAccessors.Select(a => a.Kind()));
            Assert.Empty(p.LineAccessors[0].Modifiers);
            Assert.Equal(XsSyntaxKind.PRIVATE, p.LineAccessors[1].Modifiers.Single().Kind());
            Assert.All(p.LineAccessors, a => Assert.Empty(a.Expressions));
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, p.AssignToken.Kind());
            Assert.Equal("Literal", TreeDump.Shape(p.Initializer));
            Assert.Empty(p.Accessors);

            var q = InClass("PROPERTY Q AS INT AUTO GET INIT");
            Assert.Equal(new[] { XsSyntaxKind.GetAccessorDeclaration, XsSyntaxKind.InitAccessorDeclaration }, q.LineAccessors.Select(a => a.Kind()));
            Assert.Null(q.Initializer);
        }

        [Fact]
        public void Line_ExpressionLists()
        {
            var p = InClass("PROPERTY P AS BYTE GET _b ;\r\n    SET _b := value, Notify()");
            Assert.Equal(2, p.LineAccessors.Count);
            Assert.Equal("Name", Shapes(p.LineAccessors[0].Expressions));
            Assert.Equal("Assignment[Name, Name] | Invocation[Name, Args(0)]", Shapes(p.LineAccessors[1].Expressions));
            Assert.All(p.LineAccessors, a =>
            {
                Assert.Equal(0, a.Eos.RawKind);
                Assert.Null(a.Body);
                Assert.Null(a.End);
            });
        }

        [Fact]
        public void Line_GetSetWithoutExpressions_AndAccessorAttributes()
        {
            var p = InClass("PROPERTY P AS LOGIC [NODEBUG] GET SET");
            Assert.Equal("[NODEBUG]", TreeDump.Shape(p.LineAccessors[0].AttributeLists.Single()));
            Assert.All(p.LineAccessors, a => Assert.Empty(a.Expressions));
            Assert.Equal(2, p.LineAccessors.Count);
        }

        [Fact]
        public void Line_Arrow()
        {
            var p = InClass("PROPERTY P AS INT => 42");
            var arrow = p.LineAccessors.Single();
            Assert.Equal(XsSyntaxKind.GetAccessorDeclaration, arrow.Kind());
            Assert.Equal(XsSyntaxKind.UDCSEP, arrow.Keyword.Kind());
            Assert.Equal("Literal", Shapes(arrow.Expressions));
            Assert.Null(arrow.ExpressionBody);
        }

        [Fact]
        public void Value_InCast()
        {
            var p = InClass("PROPERTY A AS LONG GET _x SET _x := (LONG) value");
            Assert.Equal("Assignment[Name, Cast[LONG, Name]]", Shapes(p.LineAccessors[1].Expressions));

            var multi = InClass("PROPERTY B AS LONG\r\nSET\r\n_x := (Foo) value\r\nEND SET\r\nINIT => _y := (LONG) value\r\nEND PROPERTY");
            var statement = Assert.IsType<ExpressionStatementSyntax>(multi.Accessors[0].Body!.Statements.Single());
            Assert.Equal("Assignment[Name, Cast[Id(Foo), Name]]", TreeDump.Shape(statement.Expressions.Single()));
            Assert.Equal("Arrow[Assignment[Name, Cast[LONG, Name]]]", TreeDump.Shape(multi.Accessors[1].ExpressionBody));
        }

        /// <summary>A VO-style property without END GET and END PROPERTY ends at the next member or at END CLASS.</summary>
        [Fact]
        public void VoStyle_NoEnds()
        {
            var src = "CLASS C\r\nPROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nMETHOD M()\r\nRETURN\r\nEND CLASS\r\n";
            var members = ClassMembers(ParseClean(src));
            Assert.Equal(2, members.Count);
            var p = Assert.IsType<PropertyDeclarationSyntax>(members[0]);
            var get = p.Accessors.Single();
            Assert.IsType<ReturnStatementSyntax>(get.Body!.Statements.Single());
            Assert.Null(get.End);
            Assert.Null(p.End);
            Assert.Equal("PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\n", p.ToFullString());
            Assert.IsType<MethodDeclarationSyntax>(members[1]);

            src = "CLASS C\r\nMETHOD M()\r\nRETURN\r\nPROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nSET\r\n_p := value\r\nEND CLASS\r\n";
            var tree = ParseClean(src);
            members = ClassMembers(tree);
            Assert.Equal(2, members.Count);
            p = Assert.IsType<PropertyDeclarationSyntax>(members[1]);
            Assert.Equal(2, p.Accessors.Count);
            Assert.All(p.Accessors, a => Assert.Single(a.Body!.Statements));
            Assert.Null(p.End);
            Assert.False(Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]).End!.EndKeyword.IsMissing);
        }

        [Fact]
        public void VoStyle_EndGetWithoutEndProperty_NextMember()
        {
            var members = ClassMembers(ParseClean("CLASS C\r\nPROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND GET\r\n\r\nPROPERTY Q AS INT GET 2\r\nEND CLASS\r\n"));
            Assert.Equal(2, members.Count);
            var p = Assert.IsType<PropertyDeclarationSyntax>(members[0]);
            Assert.NotNull(p.Accessors.Single().End);
            Assert.Null(p.End);
            Assert.Single(Assert.IsType<PropertyDeclarationSyntax>(members[1]).LineAccessors);
        }

        private const string AdapterClass =
            "CLASS TestClass\r\n" +
            "PROPERTY ITest.MyProp AS INT GET 1\r\n" +
            "PROPERTY SELF[i AS INT, j AS STRING] AS STRING\r\n" +
            "GET\r\n" +
            "LOCAL n := i AS INT\r\n" +
            "RETURN _a[n]\r\n" +
            "END GET\r\n" +
            "PRIVATE SET\r\n" +
            "LOCAL m := i AS INT\r\n" +
            "_a[m] := value\r\n" +
            "END SET\r\n" +
            "END PROPERTY\r\n" +
            "PROPERTY Wide AS LONG GET _x SET _x := (LONG) value\r\n" +
            "PROPERTY Arrow AS INT\r\n" +
            "GET => _p\r\n" +
            "INIT => _p := value\r\n" +
            "END\r\n" +
            "END CLASS\r\n";

        [Fact]
        public void Adapter_PropertyEntities_NamesParametersSingleLine()
        {
            var file = XSharp.Syntax.Ide.XsIdeAdapter.Build(AdapterClass, "f.prg", new XSharp.Syntax.Ide.IdeOptions { Dialect = "Core", Locals = true });
            var properties = file.Entities.Where(e => e.Kind == "Property").ToList();
            Assert.Equal(new[] { "ITest.MyProp", "SELF", "Wide", "Arrow" }, properties.Select(e => e.Name));
            Assert.Equal(new[] { true, false, true, false }, properties.Select(e => e.SingleLine));
            var indexer = properties[1];
            Assert.Equal(new[] { "i", "j" }, indexer.Parameters.Select(p => p.Name));
            Assert.Equal(new[] { "INT", "STRING" }, indexer.Parameters.Select(p => p.TypeName));
            Assert.Equal("PROPERTY SELF[i AS INT, j AS STRING] AS STRING", indexer.SourceCode);
            Assert.Equal(new[] { "PROPERTY", "END", "PROPERTY" }, indexer.BlockTokens.Select(t => t.Type));
            // Q42: a lone END is the END line of the property for the adapter (XsParser.IsEndOfEntity ignores it)
            Assert.Equal(new[] { "PROPERTY", "END" }, properties[3].BlockTokens.Select(t => t.Type));

            Assert.Contains("TestClass|Property|ITest.MyProp|0", file.LocalsByEntity.Keys);
            // locals of the accessor bodies belong to the property, with Value for SET / INIT (not for line accessors)
            var locals = file.LocalsByEntity["TestClass|Property|SELF|0"];
            Assert.Equal(new[] { "n", "Value", "m" }, locals.Select(l => l.Name));
            var value = locals[1];
            Assert.Equal("STRING", value.TypeName);
            Assert.Equal("As", value.LocalKind);
            Assert.Equal(AdapterClass.IndexOf("SET\r\nLOCAL m", System.StringComparison.Ordinal), value.Span.Start);
            Assert.Empty(file.LocalsByEntity["TestClass|Property|Wide|0"]);
            var initValue = Assert.Single(file.LocalsByEntity["TestClass|Property|Arrow|0"]);
            Assert.Equal("INT", initValue.TypeName);
            int init = AdapterClass.IndexOf("INIT =>", System.StringComparison.Ordinal);
            Assert.Equal(init, initValue.Span.Start);
            Assert.Equal(init + "INIT =>".Length - 1, initValue.Span.Stop);
        }

        [Fact]
        public void Adapter_AccessorBlocks()
        {
            var file = XSharp.Syntax.Ide.XsIdeAdapter.Build(AdapterClass, "f.prg", new XSharp.Syntax.Ide.IdeOptions { Dialect = "Core", Blocks = true });
            Assert.Equal(new[] { "Get", "Set", "Get", "Init" }, file.Blocks.Select(b => b.Keyword));
            Assert.Equal(new[] { "End Get", "End Get" }, file.Blocks[0].Children.Select(c => c.Keyword));
            Assert.Equal(new[] { "END", "SET" }, file.Blocks[1].Children.Select(c => c.Token.Type));
            Assert.True(file.Blocks[1].Closed);
            Assert.Empty(file.Blocks[2].Children);
            Assert.Empty(file.Blocks[3].Children);
            Assert.All(file.Blocks, b => Assert.False(b.CanJump));
        }

        /// <summary>
        /// With TRY, SWITCH, BEGIN SEQUENCE, the BEGIN blocks and WITH as nodes, a lone
        /// END inside a GET body closes the innermost such block; the accessor keeps its own END GET and the property its END
        /// PROPERTY. IsAtAccessorBodyEnd only sees the END that is left over.
        /// </summary>
        [Theory]
        [InlineData("TRY", "TryStatement")]
        [InlineData("SWITCH n\r\nCASE 1", "SwitchStatement")]
        [InlineData("BEGIN LOCK o", "LockStatement")]
        [InlineData("BEGIN SEQUENCE", "SequenceStatement")]
        [InlineData("BEGIN USING VAR f := Foo{}", "UsingStatement")]
        [InlineData("BEGIN UNSAFE", "UnsafeStatement")]
        [InlineData("WITH o", "WithStatement")]
        public void LoneEndOfInnerBlock_InGetBody(string opener, string kindName)
        {
            var kind = System.Enum.Parse<XsSyntaxKind>(kindName);
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var src = "CLASS C\r\nPROPERTY P AS INT\r\nGET\r\n" + opener + "\r\nRETURN 1\r\nEND\r\nRETURN 2\r\nEND GET\r\nEND PROPERTY\r\nEND CLASS\r\n";
                var tree = Parse(src, mode: mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var property = Assert.IsType<PropertyDeclarationSyntax>(ClassMembers(tree).Single());
                var get = property.Accessors.Single();
                Assert.Equal(new[] { kind, XsSyntaxKind.ReturnStatement }, get.Body!.Statements.Select(s => s.Kind()));
                var inner = get.Body.Statements[0];
                Assert.Equal("END\r\n", inner.ChildNodes().OfType<EndClauseSyntax>().Single().ToFullString());
                Assert.Equal("END GET\r\n", get.End!.ToFullString());
                Assert.Equal(XsSyntaxKind.PROPERTY, property.End!.TrailingToken.Kind());
            }
        }

        /// <summary>
        /// The contrast row of <see cref="LoneEndOfInnerBlock_InGetBody"/>: without an inner
        /// block a lone END directly in the GET body is the END of the accessor, and END PROPERTY follows as the property's own end.
        /// </summary>
        [Fact]
        public void LoneEnd_DirectlyInGetBody_EndsTheAccessor()
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var src = "CLASS C\r\nPROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND\r\nEND PROPERTY\r\nEND CLASS\r\n";
                var tree = Parse(src, mode: mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var property = Assert.IsType<PropertyDeclarationSyntax>(ClassMembers(tree).Single());
                var get = property.Accessors.Single();
                Assert.Equal(new[] { XsSyntaxKind.ReturnStatement }, get.Body!.Statements.Select(s => s.Kind()));
                Assert.Equal("END\r\n", get.End!.ToFullString());
                Assert.Equal(XsSyntaxKind.END, get.End.EndKeyword.Kind());
                Assert.Equal(XsSyntaxKind.None, get.End.TrailingToken.Kind());
                Assert.Equal("END PROPERTY\r\n", property.End!.ToFullString());
            }
        }

        /// <summary>
        /// A single lone END after the accessor body (GET ... END, then END CLASS) closes the accessor
        /// (XSharp.g4 END Key2=GET?) and nothing else: the property has no END clause of its own, END CLASS is the
        /// class's, and the round trip holds.
        /// </summary>
        [Fact]
        public void SingleLoneEnd_AfterAccessor_ClosesTheAccessorOnly()
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var src = "CLASS C\r\nPROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND\r\nEND CLASS\r\n";
                var tree = Parse(src, mode: mode);
                Assert.Equal(src, tree.Root.ToFullString());
                var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(XsSyntaxKind.CLASS, cls.End!.TrailingToken.Kind());
                var property = Assert.IsType<PropertyDeclarationSyntax>(Assert.Single(cls.Members));
                var get = property.Accessors.Single();
                Assert.Equal("END\r\n", get.End!.ToFullString());
                Assert.Equal(XsSyntaxKind.None, get.End.TrailingToken.Kind());
                Assert.True(property.End == null || property.End.EndKeyword.IsMissing);
                // Flipped on purpose: the missing END PROPERTY is a diagnostic in Compiler mode, as XSharp.g4
                // requires END PROPERTY? EOS behind the accessors (ANTLR rejects the class, probe g02); Ide mode keeps the VO style
                var diagnostics = tree.GetParseDiagnostics();
                if (mode == XsParseMode.Compiler)
                {
                    var d = Assert.Single(diagnostics);
                    Assert.Contains("END PROPERTY", d.GetMessage());
                    Assert.True(property.End!.EndKeyword.IsMissing);
                }
                else
                {
                    Assert.Empty(diagnostics);
                    Assert.Null(property.End);
                }
            }
        }

        /// <summary>
        /// XSharp.g4 property / propertyAccessor / event_ / eventAccessor require the END lines (END Key2=GET?,
        /// END Key2=(SET|INIT)?, END PROPERTY? EOS, END ADD?, END REMOVE?, END EVENT? EOS) and at least one multi-line accessor. In Compiler
        /// mode each missing END line, a property without accessors and an END keyword of another accessor is one diagnostic, where
        /// ANTLR reports an error (probes g01..g05, g10, g12); Ide mode keeps the VO style without diagnostics. The complete forms and
        /// the lone ENDs stay clean in both modes (g06, g07, g11).
        /// </summary>
        [Fact]
        public void MissingAccessorEnds_CompilerMode()
        {
            var cases = new (string Members, string Message)[]
            {
                ("PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND PROPERTY", "END GET"),                                   // missing END GET
                ("PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nSET\r\nNOP\r\nEND SET\r\nEND PROPERTY", "END GET"),          // missing END GET before SET
                ("PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND GET", "END PROPERTY"),                                   // missing END PROPERTY
                ("PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND GET\r\nMETHOD M() AS VOID", "END PROPERTY"),             // ... before the next member
                ("EVENT E AS System.EventHandler\r\nADD\r\nNOP\r\nEND ADD\r\nREMOVE\r\nNOP\r\nEND REMOVE", "END EVENT"),  // missing END EVENT
                ("EVENT E AS System.EventHandler\r\nADD\r\nNOP\r\nREMOVE\r\nNOP\r\nEND REMOVE\r\nEND EVENT", "END ADD"),  // missing END ADD
                ("PROPERTY P AS INT\r\nEND PROPERTY", "accessor"),                                                      // a zero-accessor property
                ("PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND SET\r\nEND PROPERTY", "END SET"),                        // GET ... END SET
            };
            foreach (var (members, message) in cases)
            {
                var src = "CLASS C\r\n" + members + "\r\nEND CLASS\r\n";
                Assert.Empty(Parse(src, mode: XsParseMode.Ide).GetParseDiagnostics());
                var tree = Parse(src, mode: XsParseMode.Compiler);
                var d = Assert.Single(tree.GetParseDiagnostics());
                Assert.True(d.GetMessage().Contains(message), members.Replace("\r\n", " | ") + ": " + d.GetMessage());
                var oracle = XSharp.Syntax.Ide.XsOracle.Check(src, "", "Core");
                Assert.Equal(XSharp.Syntax.Ide.OracleVerdict.Error, oracle.Antlr);
                Assert.True(oracle.Agree, members.Replace("\r\n", " | "));
            }
            foreach (var members in new[]
            {
                "PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND GET\r\nEND PROPERTY",
                "PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND\r\nSET\r\nNOP\r\nEND\r\nEND",
                "PROPERTY P AS INT\r\nSET\r\nNOP\r\nEND INIT\r\nEND PROPERTY",
                "PROPERTY P AS INT\r\nGET => 1\r\nEND PROPERTY",
                "EVENT E AS System.EventHandler\r\nADD\r\nNOP\r\nEND ADD\r\nREMOVE\r\nNOP\r\nEND REMOVE\r\nEND EVENT",
                "EVENT E AS System.EventHandler",
                "PROPERTY P AS INT AUTO",
                "PROPERTY P AS INT GET 1",
            })
            {
                var src = "CLASS C\r\n" + members + "\r\nEND CLASS\r\n";
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    Assert.True(Parse(src, mode: mode).GetParseDiagnostics().IsEmpty, mode + ": " + members.Replace("\r\n", " | "));
                }
                Assert.True(XSharp.Syntax.Ide.XsOracle.Check(src, "", "Core").Agree, members.Replace("\r\n", " | "));
            }
        }

        [Theory]
        [InlineData("PROPERTY P AS INT\nGET")]
        [InlineData("PROPERTY SELF[")]
        [InlineData("PROPERTY P AS INT AUTO :=")]
        [InlineData("PROPERTY P AS INT GET PRIVATE")]
        [InlineData("PROPERTY ITest.")]
        [InlineData("PROPERTY P AS INT\nSET =>")]
        public void Truncated_RoundTrip(string src)
        {
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, mode: mode);
                Assert.IsType<PropertyDeclarationSyntax>(tree.Root.Members.Single());
                // "PROPERTY P AS INT" + line break + "GET" is valid by design (VO style accessor line)
                if (src != "PROPERTY P AS INT\nGET")
                {
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                }
            }
        }
    }
}
