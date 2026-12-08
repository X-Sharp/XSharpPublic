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
    /// Attribute lists (XSharp.g4 attributes, attributeBlock, attribute, attributeParam, globalAttributes): AttributeListSyntax
    /// on entities, parameters, type parameters and enum members, GlobalAttributeDeclarationSyntax, and the attribute lines that
    /// stay skipped tokens (own-line attributes without ';', attributes in front of an END line).
    /// </summary>
    public class ParserAttributeTests
    {
        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options);
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.DoesNotContain(tree.Root.DescendantTrivia(), t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
            return tree;
        }

        private static TypeDeclarationSyntax Type(MemberDeclarationSyntax member) => Assert.IsType<TypeDeclarationSyntax>(member);

        private static string Shapes(SyntaxList<AttributeListSyntax> lists) => string.Join(" ", lists.Select(l => TreeDump.Shape(l)));

        [Fact]
        public void Method_ContinuedAttribute()
        {
            var tree = ParseClean("CLASS C\r\n[Obsolete(\"x\")];\r\nMETHOD M() AS VOID\r\nEND CLASS\r\n");
            var c = Type(tree.Root.Members.Single());
            var method = Assert.IsType<MethodDeclarationSyntax>(c.Members.Single());
            var list = method.AttributeLists.Single();
            Assert.Equal(XsSyntaxKind.AttributeList, list.Kind());
            Assert.Null(list.Target);
            var attribute = list.Attributes.Single();
            Assert.Equal("Id(Obsolete)", TreeDump.Shape(attribute.Name));
            var argument = attribute.ArgumentList!.Arguments.Single();
            Assert.Null(argument.Name);
            Assert.Equal("Literal", TreeDump.Shape(argument.Expression));
            Assert.Equal("[Obsolete(1)]", TreeDump.Shape(list));
            Assert.Equal(XsSyntaxKind.METHOD, method.Keyword.Kind());
        }

        [Fact]
        public void Function_SameLineAttributes()
        {
            var tree = ParseClean("[STAThread][Foo(1, Name := \"n\")]FUNCTION Start() AS INT\r\n");
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(2, function.AttributeLists.Count);
            Assert.Equal("[STAThread] [Foo(2)]", Shapes(function.AttributeLists));
            var arguments = function.AttributeLists[1].Attributes.Single().ArgumentList!.Arguments;
            Assert.Null(arguments[0].Name);
            Assert.Equal("Name", arguments[1].Name!.Identifier.Text);
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, arguments[1].AssignToken.Kind());
            Assert.Equal("Literal", TreeDump.Shape(arguments[1].Expression));
            Assert.Equal(function.AttributeLists[0].SpanStart, function.SpanStart);
        }

        [Fact]
        public void Target_Return()
        {
            var tree = ParseClean("CLASS C\r\n[return: MarshalAs(UnmanagedType.Bool)];\r\nMETHOD M() AS LOGIC\r\nEND CLASS\r\n");
            var method = Assert.IsType<MethodDeclarationSyntax>(Type(tree.Root.Members.Single()).Members.Single());
            var list = method.AttributeLists.Single();
            Assert.Equal(XsSyntaxKind.AttributeTargetSpecifier, list.Target!.Kind());
            Assert.Equal(XsSyntaxKind.RETURN, list.Target.Identifier.Kind());
            Assert.Equal(XsSyntaxKind.COLON, list.Target.ColonToken.Kind());
            Assert.Equal("[return: MarshalAs(1)]", TreeDump.Shape(list));
        }

        [Theory]
        [InlineData("[assembly: AssemblyTitle(\"x\")]\r\nFUNCTION F()\r\n", "")]
        [InlineData("BEGIN NAMESPACE N\r\n[assembly: AssemblyTitle(\"x\")]\r\nFUNCTION F()\r\nEND NAMESPACE\r\n", "N")]
        public void Global_Assembly(string src, string ns)
        {
            var tree = ParseClean(src);
            var members = ns.Length == 0 ? tree.Root.Members : Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single()).Members;
            Assert.Equal(new[] { XsSyntaxKind.GlobalAttributeDeclaration, XsSyntaxKind.FunctionDeclaration }, members.Select(m => m.Kind()));
            var global = Assert.IsType<GlobalAttributeDeclarationSyntax>(members[0]);
            Assert.Equal(XsSyntaxKind.ID, global.AttributeList.Target!.Identifier.Kind());
            Assert.Equal("assembly", global.AttributeList.Target.Identifier.Text);
            Assert.Equal(XsSyntaxKind.EOS, global.Eos.Kind());
            Assert.False(global.Eos.IsMissing);
            Assert.Empty(Assert.IsType<FunctionDeclarationSyntax>(members[1]).AttributeLists);
        }

        [Theory]
        [InlineData("[assembly: AssemblyTitle(\"x\")]")]
        [InlineData("USING System\r\n[module: Foo]")]
        public void Global_LastLineWithoutNewline(string src)
        {
            var tree = ParseClean(src);
            var global = Assert.IsType<GlobalAttributeDeclarationSyntax>(tree.Root.Members.Last());
            Assert.Equal(XsSyntaxKind.EOS, global.Eos.Kind());
            Assert.Equal(0, global.Eos.Span.Length);        // the lexer's empty EOS at the end of the file
            Assert.Equal("[" + src.Split('[')[1], global.ToString());
        }

        /// <summary>A global attribute line above END NAMESPACE is a member of the namespace, not skipped tokens on its END line.</summary>
        [Fact]
        public void Global_AboveEndNamespace_IsMember()
        {
            var tree = ParseClean("BEGIN NAMESPACE N\r\n[assembly: Foo]\r\nEND NAMESPACE\r\n");
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single());
            Assert.IsType<GlobalAttributeDeclarationSyntax>(ns.Members.Single());
            Assert.Equal(XsSyntaxKind.NAMESPACE, ns.End!.TrailingToken.Kind());
        }

        [Fact]
        public void OwnLine_WithoutContinuation_StaysSkipped()
        {
            var src = "CLASS C\r\n[Obsolete]\r\nMETHOD M()\r\nEND CLASS\r\n";
            var tree = Parse(src);
            var method = Assert.IsType<MethodDeclarationSyntax>(Type(tree.Root.Members.Single()).Members.Single());
            Assert.Empty(method.AttributeLists);
            Assert.Equal("M", method.Identifier.Text);
            var diagnostic = tree.GetParseDiagnostics().Single();
            Assert.Equal(src.IndexOf("[Obsolete]", System.StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        }

        [Fact]
        public void Parameter_And_TypeParameter_Attributes()
        {
            var tree = ParseClean("CLASS G<[Foo] T>\r\nMETHOD M([CallerMemberName] name := \"\" AS STRING) AS VOID\r\nEND CLASS\r\n");
            var g = Type(tree.Root.Members.Single());
            var typeParameter = g.TypeParameterList!.Parameters.Single();
            Assert.Equal("[Foo]", Shapes(typeParameter.AttributeLists));
            Assert.Equal("T", typeParameter.Identifier.Text);
            var parameter = Assert.IsType<MethodDeclarationSyntax>(g.Members.Single()).ParameterList!.Parameters.Single();
            Assert.Equal("[CallerMemberName]", Shapes(parameter.AttributeLists));
            Assert.Equal("name", parameter.Identifier.Text);
            Assert.Equal("STRING", TreeDump.Shape(parameter.Type));
        }

        [Fact]
        public void Field_EnumMember_Attributes()
        {
            var tree = ParseClean("STRUCTURE S\r\n[FieldOffset(0)] PUBLIC b1 AS BYTE\r\nEND STRUCTURE\r\nENUM E\r\n[Description(\"x\")];\r\nMEMBER A\r\nB\r\nEND ENUM\r\n");
            var field = Assert.IsType<FieldDeclarationSyntax>(Type(tree.Root.Members[0]).Members.Single());
            Assert.Equal("[FieldOffset(1)]", Shapes(field.AttributeLists));
            Assert.Equal(XsSyntaxKind.PUBLIC, field.Modifiers.Single().Kind());
            var e = Assert.IsType<EnumDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal("[Description(1)]", Shapes(e.Members[0].AttributeLists));
            Assert.Equal(XsSyntaxKind.MEMBER, e.Members[0].MemberKeyword.Kind());
            Assert.Empty(e.Members[1].AttributeLists);
        }

        [Fact]
        public void NestedBracketsAndStrings()
        {
            var tree = ParseClean("CLASS C\r\n[Description(\"a]b\")];\r\nMETHOD M()\r\n[Foo(a[1], Bar := {1,2})];\r\nMETHOD N()\r\n[A][B(1)];\r\nMETHOD P()\r\nEND CLASS\r\n");
            var members = Type(tree.Root.Members.Single()).Members;
            Assert.Equal(3, members.Count);
            Assert.Equal("[Description(1)]", Shapes(((MethodDeclarationSyntax)members[0]).AttributeLists));
            var n = (MethodDeclarationSyntax)members[1];
            Assert.Equal("[Foo(2)]", Shapes(n.AttributeLists));
            var arguments = n.AttributeLists.Single().Attributes.Single().ArgumentList!.Arguments;
            Assert.Equal("ElementAccess[Name, Args(1)]", TreeDump.Shape(arguments[0].Expression));
            Assert.Equal("Bar", arguments[1].Name!.Identifier.Text);
            Assert.Equal("Array(2)", TreeDump.Shape(arguments[1].Expression));
            Assert.Equal("[A] [B(1)]", Shapes(((MethodDeclarationSyntax)members[2]).AttributeLists));

            // unterminated: skipped tokens on that line, the next line parses normally
            var src = "CLASS C\r\n[Foo(1\r\nMETHOD O()\r\nEND CLASS\r\n";
            var bad = Parse(src);
            var c = Type(bad.Root.Members.Single());
            var o = Assert.IsType<MethodDeclarationSyntax>(c.Members.Last());
            Assert.Equal("O", o.Identifier.Text);
            Assert.Empty(o.AttributeLists);
            Assert.False(c.End!.EndKeyword.IsMissing);
            var diagnostic = bad.GetParseDiagnostics().First();
            Assert.Equal(1, diagnostic.Location.GetLineSpan().StartLinePosition.Line);
        }

        [Fact]
        public void AttributeLineAboveEnds()
        {
            // an attribute line above END CLASS: skipped tokens on END, the class keeps its END line
            var tree = Parse("CLASS C\r\nMETHOD M()\r\n[Foo]\r\nEND CLASS\r\n");
            var c = Type(tree.Root.Members.Single());
            Assert.IsType<MethodDeclarationSyntax>(c.Members.Single());
            Assert.False(c.End!.EndKeyword.IsMissing);
            Assert.Single(tree.GetParseDiagnostics());

            // two attribute lines above END NAMESPACE inside a class: the class ends before them, the namespace has its End
            tree = Parse("BEGIN NAMESPACE N\r\nCLASS C\r\n[Foo]\r\n[Bar]\r\nEND NAMESPACE\r\n");
            var ns = Assert.IsType<NamespaceDeclarationSyntax>(tree.Root.Members.Single());
            c = Type(ns.Members.Single());
            Assert.Empty(c.Members);
            Assert.True(c.End!.EndKeyword.IsMissing);
            Assert.NotNull(ns.End);
            Assert.Equal(XsSyntaxKind.NAMESPACE, ns.End!.TrailingToken.Kind());

            // END FUNCTION and END PROCEDURE behind an attribute line end the class too
            foreach (var keyword in new[] { "FUNCTION", "PROCEDURE" })
            {
                tree = Parse("CLASS C\r\nEXPORT x AS INT\r\n[Foo]\r\nEND " + keyword + "\r\n");
                Assert.Equal(2, tree.Root.Members.Count);
                c = Type(tree.Root.Members[0]);
                Assert.IsType<FieldDeclarationSyntax>(c.Members.Single());
                Assert.True(c.End!.EndKeyword.IsMissing);
            }

            // [A] END CLASS on one line: the class's END line, [A] skipped tokens on END
            tree = Parse("CLASS C\r\n[A] END CLASS\r\n");
            c = Type(tree.Root.Members.Single());
            Assert.Empty(c.Members);
            Assert.False(c.End!.EndKeyword.IsMissing);
            Assert.Single(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Vo_AttributeLists()
        {
            var tree = ParseClean("CLASS C\r\n[NOSHOW] PRIVATE x AS BYTE[]\r\n[Fact];\r\nMETHOD T() AS VOID\r\nEND CLASS\r\n", TestParser.VO);
            var members = Type(tree.Root.Members.Single()).Members;
            Assert.Equal("[NOSHOW]", Shapes(Assert.IsType<FieldDeclarationSyntax>(members[0]).AttributeLists));
            Assert.Equal("[Fact]", Shapes(Assert.IsType<MethodDeclarationSyntax>(members[1]).AttributeLists));
        }

        /// <summary>
        /// A type's scan start (the key of OuterTypeHasEnd) is the token behind its attribute lists, the token ScanTypeEnds
        /// records and XsIncrementalParser.PresetTypeEnds presets: one scan answers the outer and the nested type, and presets at
        /// those tokens answer all without a scan.
        /// </summary>
        [Fact]
        public void TypeScanStart_IsTheTokenBehindTheAttributeLists()
        {
            const string src = "CLASS Outer\r\n[A][B];\r\nPUBLIC CLASS Inner\r\nCLASS Deep\r\nEND CLASS\r\nEND CLASS\r\nEND CLASS\r\n";
            var options = XSharpParseOptions.Default;
            var tokens = XSharp.Syntax.InternalSyntax.XsTokenAdapter.Lex(LanguageService.CodeAnalysis.Text.SourceText.From(src), options);
            int inner = tokens.IndexOf(tokens.First(t => t.Kind == XsSyntaxKind.PUBLIC));

            var parser = new XSharp.Syntax.InternalSyntax.XsLanguageParser(tokens, options);
            var unit = parser.ParseCompilationUnit();
            Assert.Equal(src, unit.ToFullString());
            Assert.Equal(1, parser.TypeEndScans);

            parser = new XSharp.Syntax.InternalSyntax.XsLanguageParser(tokens, options);
            parser.PresetTypeHasEnd(0, true);
            parser.PresetTypeHasEnd(inner, true);
            parser.ParseCompilationUnit();
            Assert.Equal(0, parser.TypeEndScans);
        }

        /// <summary>
        /// BEGIN NAMESPACE and GLOBAL USING take no attributes (XSharp.g4 namespace_, using_), but
        /// IsEntityKeywordAt accepts them behind the groups: the consumed lists become skipped tokens on the keyword (one
        /// diagnostic) and the namespace or using still parses; the text round-trips.
        /// </summary>
        [Theory]
        [InlineData("[A] BEGIN NAMESPACE N\r\nEND NAMESPACE\r\n", "NamespaceDeclaration")]
        [InlineData("[A];\r\nBEGIN NAMESPACE N\r\nFUNCTION F() AS VOID\r\nEND NAMESPACE\r\n", "NamespaceDeclaration")]
        [InlineData("[A] GLOBAL USING System\r\n", "UsingDirective")]
        public void ListsInFrontOfNamespaceOrGlobalUsing_AreSkippedTokens(string src, string kind)
        {
            var tree = Parse(src);      // asserts the round trip
            var member = tree.Root.Members.Single();
            Assert.Equal(kind, member.Kind().ToString());
            var diagnostic = tree.GetParseDiagnostics().Single();
            Assert.Equal(0, diagnostic.Location.SourceSpan.Start);
            Assert.Equal(XsSyntaxKind.SkippedTokensTrivia, member.GetFirstToken().LeadingTrivia.First().Kind());
        }

        /// <summary>
        /// Attribute lists in front of every entity start, on the line and continued ([A];), at file level, in a
        /// namespace and in a class (Ide and Compiler mode): the consumed lists are never lost (round trip), whether the entity
        /// takes them, skips them (BEGIN NAMESPACE, GLOBAL USING) or is a SkippedEntity that keeps them as tokens.
        /// </summary>
        [Fact]
        public void ListsInFrontOfEveryEntityStart_RoundTrip()
        {
            string[] entities =
            {
                "FUNCTION F() AS VOID", "PROCEDURE P()", "CLASS C\r\nEND CLASS", "RECORD R\r\nEND RECORD", "STRUCTURE S\r\nEND STRUCTURE",
                "INTERFACE I\r\nEND INTERFACE", "ENUM E\r\nA\r\nEND ENUM", "DELEGATE D() AS VOID", "METHOD M() AS VOID", "ACCESS A AS INT",
                "ASSIGN A(x AS INT)", "CONSTRUCTOR()", "DESTRUCTOR()", "PROPERTY P AS INT AUTO", "PROPERTY P AS INT\r\nGET\r\nRETURN 1\r\nEND GET\r\nEND PROPERTY",
                "EVENT E AS EventHandler", "OPERATOR +(a AS C, b AS C) AS C", "DEFINE X := 1", "GLOBAL g AS INT", "VOSTRUCT V\r\nMEMBER m AS INT",
                "UNION U\r\nMEMBER m AS INT", "_DLL FUNCTION Beep() AS VOID PASCAL:Kernel32.Beep", "DECLARE METHOD M", "BEGIN NAMESPACE N\r\nEND NAMESPACE",
                "NAMESPACE N", "USING System", "GLOBAL USING System", "STATIC USING System.Math", "PUBLIC x AS INT", "PUBLIC BEGIN NAMESPACE N",
                "PUBLIC USING System", "PUBLIC NAMESPACE N", "PUBLIC STATIC CLASS C\r\nEND CLASS",
            };
            var failures = new System.Collections.Generic.List<string>();
            foreach (var entity in entities)
            {
                foreach (var prefix in new[] { "[A] ", "[A][B(1)];\r\n" })
                {
                    foreach (var (open, close) in new[] { ("", ""), ("BEGIN NAMESPACE Outer\r\n", "END NAMESPACE\r\n"), ("CLASS Host\r\n", "END CLASS\r\n") })
                    {
                        var src = open + prefix + entity + "\r\n" + close;
                        foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                        {
                            var tree = XsSyntaxTree.ParseText(LanguageService.CodeAnalysis.Text.SourceText.From(src), XSharpParseOptions.Default, mode);
                            if (tree.Root.ToFullString() != src)
                            {
                                failures.Add(mode + ": " + src.Replace("\r\n", "\\r\\n"));
                            }
                            tree.GetParseDiagnostics();
                        }
                    }
                }
            }
            Assert.Empty(failures);
        }

        /// <summary>
        /// C677: VO lexes [ParamArray] behind the '(' or ',' of a parameter list as one BRACKETED_STRING_CONST token, which
        /// XSharp.g4 attributeBlock takes (String=BRACKETED_STRING_CONST): an attribute list whose OpenBracketToken is that token,
        /// without attributes and without a closing bracket. ANTLR accepts all of these (probes e01..e03); without a parameter
        /// name behind it the string is skipped (e04, an error for ANTLR too).
        /// </summary>
        [Fact]
        public void ParamArray_StringForm_Vo()
        {
            var options = XSharp.Syntax.Ide.XsIdeAdapter.ParseOptionsFor("VO");
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse("CLASS C\r\nCONSTRUCTOR([ParamArray] s AS STRING[])\r\nRETURN\r\nSTATIC METHOD Test([ParamArray] s AS STRING[]) AS VOID\r\nRETURN\r\nEND CLASS\r\n",
                    options, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var members = Type(tree.Root.Members.Single()).Members;
                var ctor = Assert.IsType<ConstructorDeclarationSyntax>(members[0]);
                var method = Assert.IsType<MethodDeclarationSyntax>(members[1]);
                foreach (var parameter in new[] { ctor.ParameterList!.Parameters.Single(), method.ParameterList!.Parameters.Single() })
                {
                    Assert.Equal("s", parameter.Identifier.Text);
                    Assert.Equal("ArrayType(STRING)[]", TreeDump.Shape(parameter.Type));
                    var list = parameter.AttributeLists.Single();
                    Assert.Equal(XsSyntaxKind.BRACKETED_STRING_CONST, list.OpenBracketToken.Kind());
                    Assert.Equal("[ParamArray]", list.OpenBracketToken.Text);
                    Assert.Empty(list.Attributes);
                    Assert.Equal(XsSyntaxKind.None, list.CloseBracketToken.Kind());
                    Assert.Equal("String[ParamArray]", TreeDump.Shape(list));
                }
                var second = Parse("FUNCTION F(a AS INT, [ParamArray] [Foo] s AS STRING[]) AS VOID\r\nRETURN\r\n", options, mode);
                Assert.Empty(second.GetParseDiagnostics());
                var parameters = Assert.IsType<FunctionDeclarationSyntax>(second.Root.Members.Single()).ParameterList!.Parameters;
                Assert.Equal(new[] { "String[ParamArray]", "String[Foo]" }, parameters[1].AttributeLists.Select(l => TreeDump.Shape(l)));
                var noName = Parse("FUNCTION F([ParamArray] ) AS VOID\r\nRETURN\r\n", options, mode);
                Assert.NotEmpty(noName.GetParseDiagnostics());
            }
            // Core lexes '[' as a bracket: the same text is an ordinary attribute list
            var core = ParseClean("FUNCTION F([ParamArray] s AS STRING[]) AS VOID\r\nRETURN\r\n", XSharpParseOptions.Default);
            var p = Assert.IsType<FunctionDeclarationSyntax>(core.Root.Members.Single()).ParameterList!.Parameters.Single();
            Assert.Equal("[ParamArray]", TreeDump.Shape(p.AttributeLists.Single()));
        }

        /// <summary>
        /// The <c>ParseAttributeLists</c> overshoot fallback: the branch that resets and skips a group
        /// whose parse ran past its closing ']' is defensive, a balanced group always ends at its ']' (attribute parts are bounded by the
        /// group's close index, <c>ParseAttributeList(close)</c>). This test tries to reach it: a seeded fuzz of balanced bracket groups
        /// built from tokens that start expressions, types and lambdas, nested groups and unbalanced parentheses and braces inside, in
        /// front of a FUNCTION. Every group must become one AttributeList whose close bracket is the group's own ']' (a fallback would
        /// skip the rest as tokens and lose a list), the text must round-trip, and no group may swallow the entity behind it.
        /// </summary>
        [Fact]
        public void AttributeLists_BalancedGroups_AlwaysEndAtTheirClosingBracket()
        {
            var vocabulary = new[] { "A", "B.C", "(", ")", ",", "x", "1", "\"s]\"", ":=", "=", "=>", ":", ".", "::", "{", "}", "|", "<", ">", "?", "typeof", "INT", "AS", "ARRAY", "OF",
                "+", "-", "NEW", "IS", "->", "&", "@", "{|a|", "x[1]", "INT[]", "f(a, b)", "NULL", "TRUE", "STRING", "REF", "OUT", "CLASS", "FUNCTION", "RETURN", "FIELD", "METHOD" };
            var random = new System.Random(4711);
            string Group(int depth)
            {
                var sb = new System.Text.StringBuilder("[");
                int count = random.Next(0, 7);
                for (int i = 0; i < count; i++)
                {
                    sb.Append(depth < 2 && random.Next(0, 6) == 0 ? Group(depth + 1) : vocabulary[random.Next(vocabulary.Length)]).Append(' ');
                }
                return sb.Append(']').ToString();
            }
            int checkedSamples = 0;
            for (int sample = 0; sample < 6000; sample++)
            {
                int groups = random.Next(1, 4);
                var text = new System.Text.StringBuilder();
                var expectedCloses = new System.Collections.Generic.List<int>();
                for (int g = 0; g < groups; g++)
                {
                    var group = Group(0);
                    text.Append(group);
                    expectedCloses.Add(text.Length - 1);
                    text.Append(g + 1 < groups ? " " : "");
                }
                var src = text + " FUNCTION F() AS VOID\r\nRETURN\r\n";
                var tree = Parse(src);
                Assert.Equal(src, tree.Root.ToFullString());
                var function = tree.Root.Members.OfType<FunctionDeclarationSyntax>().FirstOrDefault();
                if (function == null)
                {
                    continue;       // the groups read differently ('A(' ... as a continuation, a lexer effect): not what the test is about
                }
                Assert.True(function.AttributeLists.Count == groups, src + ": " + function.AttributeLists.Count + " attribute lists for " + groups + " groups");
                Assert.Equal(expectedCloses, function.AttributeLists.Select(l => l.CloseBracketToken.SpanStart));
                Assert.Equal("F", function.Identifier.Text);
                checkedSamples++;
            }
            Assert.True(checkedSamples > 3000, "only " + checkedSamples + " samples were checked");
        }

        [Fact]
        public void SkippedEntity_KeepsItsAttributeTokens()
        {
            // an entity the parser does not model: the attribute lists are tokens of the SkippedEntity (no extra diagnostic)
            var src = "CLASS C\r\n[Foo] DECLARE METHOD M\r\nMETHOD M()\r\nEND CLASS\r\n";
            var tree = Parse(src);
            var members = Type(tree.Root.Members.Single()).Members;
            var skipped = Assert.IsType<SkippedEntitySyntax>(members[0]);
            Assert.StartsWith("[Foo] DECLARE", skipped.ToString());
            Assert.IsType<MethodDeclarationSyntax>(members[1]);
            Assert.Single(tree.GetParseDiagnostics());
        }
    }
}
