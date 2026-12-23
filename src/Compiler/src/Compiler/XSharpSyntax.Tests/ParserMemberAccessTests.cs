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
    /// Names and member access. The conditional access (XSharp.g4 expression #condAccessExpr with boundExpression),
    /// GLOBAL:: and alias:: in expressions (aliasedName in primary #typeExpression), ::Name and the late-bound implicit member .&amp;Name
    /// (#accessMember / #accessMemberLate, second alternatives), the late-bound member o:&amp;cName (#accessMemberLate), generic method
    /// names behind ':' and '.' (simpleName with genericArgumentList) and the alias expressions (aliasExpression):
    /// '?' followed by ':', '.' or '[' behind an expression is a conditional access; a '?' at the start of a statement stays the
    /// QOUT statement and a '?' behind a type stays the nullable type. GLOBAL:: never starts a GLOBAL entity.
    /// Every test runs in the Core and VO dialects and in both parse modes unless it says otherwise.
    /// </summary>
    public class ParserMemberAccessTests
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

        /// <summary>The single statement of a function body with <paramref name="line"/> (Core, Ide mode); its shape is equal in every dialect and mode.</summary>
        private static StatementSyntax Statement(string line, XSharpParseOptions[]? dialects = null)
        {
            var statements = ParseAll("FUNCTION F() AS USUAL\r\n" + line + "\r\n", dialects)
                .Select(t => Assert.IsType<FunctionDeclarationSyntax>(t.Root.Members.Single()).Body.Statements.Single())
                .ToList();
            string ShapeOf(StatementSyntax s) => TreeDump.Shape(s) + " / " + TreeDump.Shape(ExpressionOf(s));
            Assert.All(statements, s => Assert.Equal(ShapeOf(statements[0]), ShapeOf(s)));
            return statements[0];
        }

        /// <summary>The expression of the statement: a declarator's initializer, the value of RETURN, or the expression itself.</summary>
        private static ExpressionSyntax? ExpressionOf(StatementSyntax statement) => statement switch
        {
            LocalDeclarationStatementSyntax l => l.Declarators.Single().Initializer,
            ReturnStatementSyntax r => r.Expression,
            ExpressionStatementSyntax e => e.Expressions.Single(),
            IfStatementSyntax i => i.Condition,
            _ => null,
        };

        private static string Shape(string line, XSharpParseOptions[]? dialects = null) => TreeDump.Shape(ExpressionOf(Statement(line, dialects)));

        private static readonly XSharpParseOptions[] CoreOnly = { XSharpParseOptions.Default };

        /// <summary>'?' + ':' / '.' / '[' behind an expression (XSharp.g4 #condAccessExpr, boundExpression).</summary>
        [Fact]
        public void ConditionalAccess_Forms()
        {
            Assert.Equal("Assignment[Name, CondAccess[Name, Bind(:)[Name]]]", Shape("x := a?:B"));
            // #boundCondAccessExpr is right associative: the second '?' nests inside WhenNotNull, as in Roslyn
            Assert.Equal("Assignment[Name, CondAccess[Name, CondAccess[Bind(:)[Name], Bind(:)[Name]]]]", Shape("x := a?:B?:C"));
            Assert.Equal("CondAccess[Name, ElementAccess[Bind(:)[Name], Args(1)]]", Shape("RETURN o?:Items[1]"));
            Assert.Equal("Assignment[Name, CondAccess[Name, Bind(.)[Name]]]", Shape("x := a?.B"));
            // the member accesses, calls and element accesses behind the binding belong to WhenNotNull (#boundAccessMember, ...)
            Assert.Equal("Assignment[Name, CondAccess[Name, ElementAccess[MemberAccess(:)[Invocation[Bind(:)[Name], Args(1)], Name], Args(1)]]]",
                Shape("x := a?:B(1):C[2]"));
            Assert.Equal("Assignment[Name, CondAccess[Name, Invocation[MemberAccess(.)[Bind(.)[Name], Name], Args(0)]]]", Shape("x := a?.B.C()"));
            Assert.Equal("Invocation[Name, Args(1)]", Shape("Foo(GetEntryAssembly()?:Location)"));
            var argument = Assert.IsType<InvocationExpressionSyntax>(ExpressionOf(Statement("Foo(GetEntryAssembly()?:Location)"))).Arguments.Single();
            Assert.Equal("CondAccess[Invocation[Name, Args(0)], Bind(:)[Name]]", TreeDump.Shape(argument.Expression));
            Assert.Equal("CondAccess[Invocation[MemberAccess(:)[Name, Name], Args(0)], Invocation[Bind(:)[Name], Args(0)]]",
                Shape("SELF:_GetHeader()?:FireDblClick()"));
            Assert.Equal("LOCAL b := CondAccess[Name, Bind(:)[Name]] AS Id(ClassB)", TreeDump.Shape(Statement("LOCAL b := a?:B AS ClassB")));
            Assert.Equal("Assignment[CondAccess[Name, Bind(:)[Name]], Literal]", Shape("a?:B := 1"));
            Assert.Equal("Postfix(++)[CondAccess[Name, Bind(:)[Name]]]", Shape("a?:B++"));
            Assert.Equal("Assignment[Name, Paren[Binary(DEFAULT)[CondAccess[Name, Bind(:)[Name]], Literal]]]", Shape("x := (args?:Length DEFAULT 0)"));
            Assert.Equal("Assignment[Name, Invocation[Name, Args(3)]]", Shape("x := IIF(a?:B == NULL, 1, 2)"));
            // a late-bound member is no part of boundExpression: it applies to the whole conditional access (#accessMemberLate)
            Assert.Equal("Assignment[Name, MemberAccess(:)[CondAccess[Name, Bind(:)[Name]], Unary(&)[Name]]]", Shape("x := a?:B:&c"));
            // '[' behind '?': an element binding; in VO the lexer makes '[1]' behind '?' a bracketed string (ANTLR rejects it there too)
            Assert.Equal("Assignment[Name, CondAccess[Name, BindElement[Args(1)]]]", Shape("x := a?[1]", CoreOnly));
            Assert.NotEmpty(Parse("FUNCTION F() AS VOID\r\nx := a?[1]\r\n", TestParser.VO).GetParseDiagnostics());

            // the QOUT statement: its '?' is the statement keyword, the conditional access is inside its expression
            Assert.Equal("?[CondAccess[Name, Bind(:)[Name]]]", TreeDump.Shape(Statement("? o?:Name")));
            Assert.Equal("?[CondAccess[Name, Bind(:)[Name]]]", TreeDump.Shape(Statement("? a ?:B")));
            Assert.Equal("??[CondAccess[Name, Bind(:)[Name]], CondAccess[Name, BindElement[Args(1)]]]", TreeDump.Shape(Statement("?? a?:B, c?[1]", CoreOnly)));
            Assert.Equal(XsSyntaxKind.QoutStatement, Statement("? o?:Name").Kind());

            // GET with a conditional access in a single-line property (XSharp.g4 propertyLineAccessor), with and without SET behind it
            foreach (var tree in ParseAll("CLASS C\r\nPROPERTY P AS OBJECT GET _f?:SendTo\r\n"
                + "PROPERTY Q AS STRING GET _q?:SendTo SET Set_Load( VFPOverride{SELF, VALUE} )\r\n"
                + "PROPERTY N AS LONG GET _Fields?:Length DEFAULT 0\r\nEND CLASS\r\n"))
            {
                var properties = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single()).Members.Cast<PropertyDeclarationSyntax>().ToList();
                Assert.Equal("GET[CondAccess[Name, Bind(:)[Name]]]", TreeDump.Shape(properties[0].LineAccessors.Single()));
                Assert.Equal(new[] { "GET[CondAccess[Name, Bind(:)[Name]]]", "SET[Invocation[Name, Args(1)]]" },
                    properties[1].LineAccessors.Select(a => TreeDump.Shape(a)).ToArray());
                Assert.Equal("GET[Binary(DEFAULT)[CondAccess[Name, Bind(:)[Name]], Literal]]", TreeDump.Shape(properties[2].LineAccessors.Single()));
            }

            var access = Assert.IsType<ConditionalAccessExpressionSyntax>(ExpressionOf(Statement("RETURN o?:Items[1]")));
            Assert.Equal(XsSyntaxKind.ConditionalAccessExpression, access.Kind());
            Assert.Equal("o", Assert.IsType<NameExpressionSyntax>(access.Expression).Identifier.Text);
            Assert.Equal(XsSyntaxKind.QMARK, access.QuestionToken.Kind());
            var element = Assert.IsType<ElementAccessExpressionSyntax>(access.WhenNotNull);
            var binding = Assert.IsType<MemberBindingExpressionSyntax>(element.Expression);
            Assert.Equal(XsSyntaxKind.MemberBindingExpression, binding.Kind());
            Assert.Equal(XsSyntaxKind.COLON, binding.OperatorToken.Kind());
            Assert.Equal("Items", Assert.IsType<NameExpressionSyntax>(binding.Name).Identifier.Text);
            Assert.Equal("o?:Items[1]", access.ToString());

            var elementBinding = Assert.IsType<ElementBindingExpressionSyntax>(
                Assert.IsType<ConditionalAccessExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := a?[1, 2]", CoreOnly))).Right).WhenNotNull);
            Assert.Equal(XsSyntaxKind.ElementBindingExpression, elementBinding.Kind());
            Assert.Equal(XsSyntaxKind.LBRKT, elementBinding.OpenBracketToken.Kind());
            Assert.Equal(2, elementBinding.Arguments.Count);
            Assert.Equal(XsSyntaxKind.RBRKT, elementBinding.CloseBracketToken.Kind());
        }

        /// <summary>A '?' behind a type stays the nullable type; IIF and '??' do not change.</summary>
        [Fact]
        public void NullableType_Unchanged()
        {
            Assert.Equal("LOCAL n AS Nullable(INT)", TreeDump.Shape(Statement("LOCAL n AS INT?")));
            Assert.Equal("LOCAL n := Literal AS Nullable(INT)", TreeDump.Shape(Statement("LOCAL n := 1 AS INT?")));
            Assert.Equal("Assignment[Name, Cast[Nullable(INT), Name]]", Shape("x := (INT?) y"));
            Assert.Equal("Assignment[Name, Invocation[Name, Args(3)]]", Shape("x := IIF(a, b, c)"));
            Assert.Equal("Assignment[Name, Binary(??)[Name, Name]]", Shape("x := a ?? b"));
            Assert.Equal("Assignment[Name, ObjectCreation[Generic(List)<Nullable(INT)>, Args(0)]]", Shape("x := List<INT?>{}"));
            Assert.Equal("?[Name, Name]", TreeDump.Shape(Statement("? a, b")));
            // a '?' that no ':', '.' or '[' follows is no conditional access: the statement keeps its error ('a?' at the end, '? a ?')
            foreach (var mode in Modes)
            {
                Assert.NotEmpty(Parse("FUNCTION F() AS VOID\r\nx := a?\r\n", XSharpParseOptions.Default, mode).GetParseDiagnostics());
                Assert.NotEmpty(Parse("FUNCTION F() AS VOID\r\n? a ?\r\n", XSharpParseOptions.Default, mode).GetParseDiagnostics());
            }
        }

        /// <summary>GLOBAL:: (and alias::) in types, attributes, casts and expressions; GLOBAL entities are not affected.</summary>
        [Fact]
        public void GlobalQualified_Forms()
        {
            foreach (var tree in ParseAll("FUNCTION F() AS GLOBAL::System.Resources.ResourceManager\r\nRETURN NULL\r\n"))
            {
                var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal("Qualified(Qualified(AliasQualified(GLOBAL::Id(System)).Id(Resources)).Id(ResourceManager))", TreeDump.Shape(function.ReturnType));
            }
            foreach (var tree in ParseAll("[global::System.Obsolete];\r\n"
                + "[global::System.ComponentModel.EditorBrowsableAttribute(global::System.ComponentModel.EditorBrowsableState.Advanced)];\r\n"
                + "FUNCTION F() AS VOID\r\nRETURN\r\n"))
            {
                var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(new[] { "[global::System.Obsolete]", "[global::System.ComponentModel.EditorBrowsableAttribute(1)]" },
                    function.AttributeLists.Select(l => TreeDump.Shape(l)).ToArray());
                var attribute = function.AttributeLists[0].Attributes.Single();
                var alias = Assert.IsType<AliasQualifiedNameSyntax>(Assert.IsType<QualifiedNameSyntax>(attribute.Name).Left);
                Assert.Equal(XsSyntaxKind.GLOBAL, alias.Alias.Kind());
                Assert.Equal("MemberAccess(.)[MemberAccess(.)[MemberAccess(.)[AliasQualified(global::Id(System)), Name], Name], Name]",
                    TreeDump.Shape(function.AttributeLists[1].Attributes.Single().ArgumentList!.Arguments.Single().Expression));
            }
            Assert.Equal("Assignment[Name, Cast[Qualified(AliasQualified(GLOBAL::Id(Foo)).Id(Bar)), Name]]", Shape("y := (GLOBAL::Foo.Bar) x"));

            // in an expression (XSharp.g4 primary #typeExpression with aliasedName): the alias-qualified name is the primary, the dots behind it member accesses
            Assert.Equal("Invocation[MemberAccess(.)[MemberAccess(.)[AliasQualified(GLOBAL::Id(System)), Name], Name], Args(0)]",
                Shape("GLOBAL::System.Console.WriteLine()"));
            Assert.Equal(XsSyntaxKind.ExpressionStatement, Statement("GLOBAL::System.Console.WriteLine()").Kind());
            Assert.Equal("Assignment[Name, MemberAccess(.)[MemberAccess(.)[AliasQualified(GLOBAL::Id(System)), Name], Name]]", Shape("x := GLOBAL::System.String.Empty"));
            Assert.Equal("Assignment[Name, MemberAccess(.)[AliasQualified(Sys::Id(Console)), Name]]", Shape("x := Sys::Console.Title"));
            Assert.Equal("ObjectCreation[MemberAccess(.)[MemberAccess(.)[AliasQualified(global::Id(System)), Name], Name], Args(2)]",
                Shape("LOCAL temp := global::System.Resources.ResourceManager{\"X\", typeof(C):@@Assembly} AS global::System.Resources.ResourceManager"));
            Assert.Equal("Assignment[Name, ObjectCreation[Qualified(Qualified(Qualified(AliasQualified(GLOBAL::Id(System)).Id(Collections)).Id(Generic)).Generic(List)<INT>), Args(0)]]",
                Shape("x := GLOBAL::System.Collections.Generic.List<INT>{}"));
            Assert.Equal("Assignment[Name, ObjectCreation[AliasQualified(GLOBAL::Generic(List)<INT>), Args(0)]]", Shape("x := GLOBAL::List<INT>{}"));
            Assert.Equal("Assignment[Name, Cast[INT, ImplicitMember(::)[Name]]]", Shape("x := (INT)::y"));

            var name = Assert.IsType<AliasQualifiedNameSyntax>(Assert.IsType<MemberAccessExpressionSyntax>(Assert.IsType<MemberAccessExpressionSyntax>(
                Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := GLOBAL::System.String.Empty"))).Right).Expression).Expression);
            Assert.Equal(XsSyntaxKind.GLOBAL, name.Alias.Kind());
            Assert.Equal(XsSyntaxKind.COLONCOLON, name.ColonColonToken.Kind());
            Assert.Equal("System", Assert.IsType<IdentifierNameSyntax>(name.Name).Identifier.Text);

            // at file level the statement is no GLOBAL entity (ANTLR rejects the line too)
            foreach (var options in Dialects)
            {
                foreach (var mode in Modes)
                {
                    var tree = Parse("GLOBAL::System.Console.WriteLine()\r\nFUNCTION F() AS VOID\r\nRETURN\r\n", options, mode);
                    Assert.NotEmpty(tree.GetParseDiagnostics());
                    Assert.DoesNotContain(tree.Root.Members, m => m is GlobalDeclarationSyntax);
                    Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Last());
                }
            }
            // GLOBAL x AS INT and STATIC GLOBAL y := 1 stay GLOBAL entities
            foreach (var tree in ParseAll("GLOBAL x AS INT\r\nSTATIC GLOBAL y := 1\r\nGLOBAL z := GLOBAL::System.String.Empty AS STRING\r\n"))
            {
                Assert.Equal(new[] { "GLOBAL x AS INT", "STATIC GLOBAL y := Literal", "GLOBAL z := MemberAccess(.)[MemberAccess(.)[AliasQualified(GLOBAL::Id(System)), Name], Name] AS STRING" },
                    tree.Root.Members.Select(m => Assert.IsType<GlobalDeclarationSyntax>(m)).Select(m => TreeDump.Shape(m)).ToArray());
            }
        }

        /// <summary>::Name and the late-bound implicit members .&amp;Name, :&amp;Name, ::&amp;Name (XSharp.g4 #accessMember / #accessMemberLate, second alternatives).</summary>
        [Fact]
        public void ImplicitMember_ColonColonAndMacro()
        {
            Assert.Equal("Assignment[ImplicitMember(::)[Name], Literal]", Shape("::Pos := 1"));
            Assert.Equal("Invocation[ImplicitMember(::)[Name], Args(0)]", Shape("LOCAL nCost := ::totalCost()"));
            Assert.Equal("Assignment[Name, ImplicitMember(.)[Unary(&)[Name]]]", Shape("x := .&cName"));
            Assert.Equal("Assignment[Name, ImplicitMember(:)[Unary(&)[Name]]]", Shape("x := :&cName"));
            Assert.Equal("Assignment[Name, ImplicitMember(::)[Unary(&)[Name]]]", Shape("x := ::&cName"));
            Assert.Equal("Assignment[Name, Invocation[ImplicitMember(:)[Generic(OfType)<INT>], Args(0)]]", Shape("x := :OfType<INT>()"));

            var member = Assert.IsType<ImplicitMemberAccessExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("::Pos := 1"))).Left);
            Assert.Equal(XsSyntaxKind.ImplicitMemberAccessExpression, member.Kind());
            Assert.Equal(XsSyntaxKind.COLONCOLON, member.OperatorToken.Kind());
            Assert.Equal("Pos", Assert.IsType<NameExpressionSyntax>(member.Name).Identifier.Text);
            var late = Assert.IsType<ImplicitMemberAccessExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := .&cName"))).Right);
            var macro = Assert.IsType<UnaryExpressionSyntax>(late.Name);
            Assert.Equal(XsSyntaxKind.AMP, macro.OperatorToken.Kind());
            Assert.Equal("cName", Assert.IsType<NameExpressionSyntax>(macro.Operand).Identifier.Text);
        }

        /// <summary>The late-bound member o:&amp;cName, o.&amp;cProp, o:&amp;(cExpr) (XSharp.g4 #accessMemberLate): the member is the AMP macro.</summary>
        [Fact]
        public void LateMember_Forms()
        {
            Assert.Equal("Assignment[Name, MemberAccess(:)[Name, Unary(&)[Name]]]", Shape("x := o:&cName"));
            Assert.Equal("Assignment[Name, MemberAccess(.)[Name, Unary(&)[Name]]]", Shape("x := o.&cProp"));
            Assert.Equal("Assignment[Name, MemberAccess(:)[Name, Unary(&)[Paren[Name]]]]", Shape("x := o:&(cName)"));
            Assert.Equal("Assignment[Name, MemberAccess(.)[Name, Unary(&)[Paren[Name]]]]", Shape("x := o.&(cProp)"));
            Assert.Equal("Invocation[MemberAccess(:)[Name, Unary(&)[Name]], Args(1)]", Shape("o:&cMethod(1)"));
            Assert.Equal("Assignment[MemberAccess(:)[Name, Unary(&)[Name]], Literal]", Shape("o:&cName := 1"));

            var access = Assert.IsType<MemberAccessExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := o:&cName"))).Right);
            Assert.Equal(XsSyntaxKind.ColonMemberAccessExpression, access.Kind());
            var macro = Assert.IsType<UnaryExpressionSyntax>(access.Name);
            Assert.Equal(XsSyntaxKind.AMP, macro.OperatorToken.Kind());
            Assert.Equal("cName", Assert.IsType<NameExpressionSyntax>(macro.Operand).Identifier.Text);
        }

        /// <summary>
        /// C970, R936: the static member access Type.:Member (XSharp.g4 #accessMember / #accessMemberLate with the DOTCOLON
        /// token, every dialect): a DotMemberAccessExpression with the '.:' operator token, also late-bound and called. Both parsers accept it.
        /// </summary>
        [Fact]
        public void DotColonMember_Forms()
        {
            var dialects = new[] { XSharpParseOptions.Default, TestParser.VO, ParserFoxClassTests.FoxOptions };
            Assert.Equal("Assignment[Name, MemberAccess(.:)[Name, Name]]", Shape("x := Int32.:MaxValue", dialects));
            Assert.Equal("Assignment[MemberAccess(.:)[Name, Name], Literal]", Shape("Foo.:Bar := 444", dialects));
            Assert.Equal("Invocation[MemberAccess(.:)[Name, Name], Args(1)]", Shape("Foo.:Bar(1)", dialects));
            Assert.Equal("Assignment[Name, MemberAccess(.:)[Name, Unary(&)[Name]]]", Shape("x := Foo.:&cName", dialects));
            Assert.Equal("Assignment[Name, MemberAccess(.:)[MemberAccess(.)[Name, Name], Name]]", Shape("x := System.Int32.:MaxValue", dialects));

            var access = Assert.IsType<MemberAccessExpressionSyntax>(Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := Int32.:MaxValue"))).Right);
            Assert.Equal(XsSyntaxKind.DotMemberAccessExpression, access.Kind());
            Assert.Equal(XsSyntaxKind.DOTCOLON, access.OperatorToken.Kind());
            foreach (var dialect in new[] { "Core", "VO", "FoxPro" })
            {
                var result = Ide.XsOracle.Check("FUNCTION F() AS USUAL\r\nx := System.Int32.:MaxValue\r\nFoo.:Bar := 444\r\n? Foo.:&cName\r\nRETURN x\r\n", "", dialect);
                Assert.Equal((Ide.OracleVerdict.Ok, Ide.OracleVerdict.Ok), (result.Antlr, result.New));
            }
        }

        /// <summary>
        /// Generic method names behind ':' and '.' (XSharp.g4 #accessMember with simpleName: identifier genericArgumentList) and as a
        /// primary; '&lt;' behind a member stays a comparison unless a complete type argument list and a follower come.
        /// </summary>
        [Fact]
        public void GenericMethodCall()
        {
            Assert.Equal("Assignment[Name, Invocation[MemberAccess(:)[MemberAccess(:)[Name, Name], Generic(OfType)<STRING>], Args(0)]]",
                Shape("x := o:Items:OfType<STRING>()"));
            Assert.Equal("Assignment[Name, Invocation[Generic(GenericTest)<INT>, Args(0)]]", Shape("x := GenericTest<INT>()"));
            Assert.Equal("Invocation[MemberAccess(:)[Name, Generic(GenericTest)<Id(TestClass)>], Args(0)]", Shape("o:GenericTest<TestClass>()"));
            // behind a name the dotted form stays the qualified generic name (Ns.List<INT>{...})
            Assert.Equal("Assignment[Name, Invocation[Qualified(Id(o).Generic(OfType)<STRING>), Args(0)]]", Shape("x := o.OfType<STRING>()"));
            Assert.Equal("Assignment[Name, Invocation[MemberAccess(.)[MemberAccess(:)[Name, Name], Generic(OfType)<STRING>], Args(0)]]",
                Shape("x := o:Items.OfType<STRING>()"));
            Assert.Equal("Assignment[Name, Invocation[MemberAccess(:)[Invocation[MemberAccess(:)[MemberAccess(:)[Name, Name], Generic(OfType)<Id(VOMenuItem)>], Args(0)], Name], Args(0)]]",
                Shape("x := SELF:Items:OfType<VOMenuItem>():ToList()"));
            Assert.Equal("Assignment[Name, CondAccess[Name, Invocation[Bind(:)[Generic(OfType)<STRING>], Args(0)]]]", Shape("x := a?:OfType<STRING>()"));
            // comparisons
            Assert.Equal("Assignment[Name, Binary(<)[MemberAccess(:)[Name, Name], Name]]", Shape("x := o:a < b"));
            Assert.Equal("Binary(.AND.)[Binary(<)[MemberAccess(:)[Name, Name], Name], Binary(>)[Name, Name]]", TreeDump.Shape(((IfStatementSyntax)Statement("IF o:a < b .AND. c > d\r\nENDIF")).Condition));
            var call = Assert.IsType<InvocationExpressionSyntax>(ExpressionOf(Statement("f(o:a < b, c > d)")));
            Assert.Equal(new[] { "Binary(<)[MemberAccess(:)[Name, Name], Name]", "Binary(>)[Name, Name]" }, call.Arguments.Select(a => TreeDump.Shape(a)).ToArray());

            var generic = Assert.IsType<GenericNameSyntax>(Assert.IsType<MemberAccessExpressionSyntax>(Assert.IsType<InvocationExpressionSyntax>(
                Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := o:Items:OfType<STRING>()"))).Right).Expression).Name);
            Assert.Equal("OfType", generic.Identifier.Text);
            Assert.Equal("STRING", TreeDump.Shape(generic.TypeArgumentList.Arguments.Single()));
        }

        /// <summary>
        /// C623 (an in-scope V line: ANTLR ok, new parser error): a generic name as the value of a declarator in front of its
        /// AS clause (XSharp.g4 localvar Expression=expression AS datatype, primary #nameExpression with genericArgumentList). AS cannot
        /// start an operand, so '&lt;' ... '&gt;' AS is never a comparison; ANTLR reads the generic name (oracle: C623 ok).
        /// </summary>
        [Fact]
        public void GenericNameAsValue_BeforeAs()
        {
            Assert.Equal("Generic(List)<STRING>", Shape("LOCAL list := List<STRING> AS List<STRING>"));
            Assert.Equal("Generic(TestClass)<INT>", Shape("LOCAL o := TestClass<INT> AS TestClass<INT>"));
            // a comparison chain without AS is unchanged
            Assert.Equal("Assignment[Name, Binary(>)[Binary(<)[Name, Name], Name]]", Shape("x := a < b > c"));
        }

        /// <summary>The alias expressions (XSharp.g4 aliasExpression): a BinaryExpression with the '-&gt;' operator, the right side a primary with its postfix operators.</summary>
        [Fact]
        public void Alias_Forms()
        {
            Assert.Equal("Assignment[Name, Binary(->)[Paren[Name], Name]]", Shape("x := (nArea)->Name"));
            Assert.Equal("Assignment[Name, Binary(->)[Paren[Name], Paren[Invocation[Name, Args(0)]]]]", Shape("x := (c)->(Eof())"));
            Assert.Equal("Assignment[Name, Binary(->)[Name, Unary(&)[Name]]]", Shape("x := CUSTOMER->&fld"));
            Assert.Equal("Assignment[Name, Binary(->)[Paren[Name], Unary(&)[Name]]]", Shape("x := (nArea)->&fld"));
            Assert.Equal("Assignment[Name, Binary(->)[Paren[Name], Unary(&)[Paren[Name]]]]", Shape("x := (nArea)->&(cFld)"));
            Assert.Equal("Assignment[Name, Binary(->)[Name, Name]]", Shape("x := _FIELD->Name"));
            // _FIELD->CUSTOMER->Name (#aliasedField with its optional alias): the right side takes the second alias
            Assert.Equal("Assignment[Name, Binary(->)[Name, Binary(->)[Name, Name]]]", Shape("x := _FIELD->CUSTOMER->Name"));
            Assert.Equal("Assignment[Name, Binary(->)[Name, Paren[Invocation[Name, Args(0)]]]]", Shape("x := CUSTOMER->(Eof())"));
            // #aliasedExpr: the right side may start with a prefix operator (C599)
            Assert.Equal("Binary(->)[Paren[Name], Unary(++)[Name]]", Shape("(c)-> ++nfield"));
        }

        /// <summary>
        /// The date literals a preprocessor rule builds (XSharp.g4 parserLiteralValue), in both
        /// modes: '{' '^' y '-' m '-' d [h [':' m [':' s]]] ... '}' and y '.' m '.' d.
        /// </summary>
        [Fact]
        public void ParserLiteral()
        {
            // with blanks the lexer gives the token sequence a #translate produces ({^2023-03-23} in a source file is one DATE_CONST)
            Assert.Equal("Assignment[Name, ParserLiteral(8)]", Shape("x := { ^ 2023 - 3 - 23 }"));
            Assert.Equal("Assignment[Name, Literal]", Shape("x := {^2023-03-23}"));
            Assert.Equal("Assignment[Name, ParserLiteral(13)]", Shape("x := { ^ 2023 - 3 - 23 10 : 15 : 30 }"));
            Assert.Equal("Assignment[Name, ParserLiteral(5)]", Shape("x := 2023 . 3 . 23"));
            // a literal array is unchanged
            Assert.Equal("Assignment[Name, Array(2)]", Shape("x := {2023, 3}"));
        }

        /// <summary>
        /// The extent of the right side as ANTLR reads it. #aliasedField takes the name
        /// alone, so member accesses, calls and ++ after it apply to the whole alias expression; #aliasedExpr takes the whole rest of
        /// the expression (assignment included) unless its right side starts with '('.
        /// </summary>
        [Fact]
        public void Alias_RightSideExtent()
        {
            // #aliasedField: the name alone
            Assert.Equal("Postfix(++)[Binary(->)[Name, Name]]", Shape("test->nfield ++"));
            Assert.Equal("MemberAccess(.)[Binary(->)[Name, Name], Name]", Shape("RETURN fox3test->fld1.Length"));
            Assert.Equal("Invocation[MemberAccess(:)[Binary(->)[Name, Name], Name], Args(2)]", Shape("m->a:Redim(5, 2)"));
            Assert.Equal("Assignment[Binary(->)[Paren[Name], Name], Literal]", Shape("(nArea)->LastName := \"x\""));
            Assert.Equal("Binary(+)[Binary(->)[Name, Name], Literal]", Shape("RETURN a->b + 1"));
            // behind FIELD also in front of '(': the call applies to the field
            Assert.Equal("Invocation[Binary(->)[Name, Name], Args(1)]", Shape("RETURN FIELD->b(1)"));
            Assert.Equal("Assignment[Invocation[Binary(->)[Name, Binary(->)[Name, Name]], Args(1)], Literal]", Shape("_FIELD->a->b(1) := 5"));
            // #aliasedExpr: the rest of the expression
            Assert.Equal("Binary(.and.)[Name, Binary(->)[Name, Binary(==)[Invocation[Name, Args(0)], Literal]]]", Shape("RETURN lTest .and. alias->RecNo() == 1"));
            Assert.Equal("Binary(->)[Paren[MemberAccess(:)[Name, Name]], Assignment[Name, Literal]]", Shape("(SELF:cAlias)->row := \"def\""));
            Assert.Equal("Binary(->)[Paren[Name], Binary(+)[Unary(++)[Name], Literal]]", Shape("(c)-> ++n + 1"));
            // a right side in parentheses is the parenthesized expression alone (the first alternative of #aliasedExpr)
            Assert.Equal("Binary(+)[Binary(->)[Name, Paren[Name]], Literal]", Shape("RETURN a->(b) + 1"));
            // a further '->' belongs to the right side
            Assert.Equal("Binary(->)[Name, Binary(->)[Name, Name]]", Shape("RETURN a->b->c"));
            Assert.Equal("Binary(->)[Name, Binary(+)[Binary(->)[Paren[Name], Name], Literal]]", Shape("RETURN a->(b)->c + 1"));
        }

        /// <summary>
        /// The extent of '&amp;' behind '-&gt;': its operand with the calls, indices and members behind it, as the macro compiler reads it.
        /// Operators, the assignment and ++ included, apply to the field. (ANTLR takes the whole rest of the expression.)
        /// </summary>
        [Fact]
        public void Alias_LateFieldExtent()
        {
            Assert.Equal("Assignment[Binary(->)[Name, Unary(&)[Name]], Literal]", Shape("CUSTOMER->&fld := 1"));
            Assert.Equal("Postfix(++)[Binary(->)[Paren[Name], Unary(&)[Name]]]", Shape("(nArea)->&fld ++"));
            Assert.Equal("Binary(==)[Binary(->)[Name, Unary(&)[Name]], Literal]", Shape("RETURN CUSTOMER->&fld == 1"));
            Assert.Equal("Assignment[Binary(->)[Name, Binary(->)[Name, Unary(&)[Name]]], Literal]", Shape("_FIELD->CUSTOMER->&fld := 1"));
            Assert.Equal("Assignment[Binary(->)[Name, Unary(&)[Invocation[MemberAccess(:)[Name, Name], Args(0)]]], Literal]", Shape("CUSTOMER->&fld:Trim() := 1"));
        }

        /// <summary>
        /// The shapes of OUT and REF next to ':' and '.'. At the start of an expression
        /// OUT and REF are names (<c>out:Value</c>, <c>ref.x</c> are member accesses on a variable); in an argument OUT / REF are the
        /// modifier when the expression behind them starts with ':' or '.' (an implicit member of a WITH block: <c>Foo(out:Value)</c>
        /// is OUT plus <c>:Value</c>; a dot only behind a blank, <c>Foo(out .x)</c>, because the lexer makes <c>out.</c> an ID: <c>Foo(out.x)</c>
        /// is the member access <c>out.x</c>), and a bare <c>Foo(out)</c> is the name out. <c>(INT):x</c> is a cast of the implicit member
        /// <c>:x</c> (ANTLR's reading, a typeCast with an implicit member as its operand). All in both modes, no diagnostics.
        /// </summary>
        [Fact]
        public void OutRefAndImplicitMember_Shapes()
        {
            Assert.Equal("MemberAccess(:)[Name, Name]", Shape("out:Value"));
            Assert.Equal("MemberAccess(.)[Name, Name]", Shape("ref.x"));
            Assert.Equal("Cast[INT, ImplicitMember(:)[Name]]", Shape("(INT):x"));
            Assert.Equal("Assignment[Name, Cast[INT, ImplicitMember(:)[Name]]]", Shape("n := (INT):x"));

            foreach (var (line, modifier, shape) in new[]
            {
                ("Foo(out)", XsSyntaxKind.None, "Name"),
                ("Foo(out:Value)", XsSyntaxKind.OUT, "ImplicitMember(:)[Name]"),
                ("Foo(ref:Value)", XsSyntaxKind.REF, "ImplicitMember(:)[Name]"),
                ("Foo(out.x)", XsSyntaxKind.None, "MemberAccess(.)[Name, Name]"),       // the lexer makes OUT / REF an ID in front of a dot
                ("Foo(ref.x)", XsSyntaxKind.None, "MemberAccess(.)[Name, Name]"),
                ("Foo(out .x)", XsSyntaxKind.OUT, "ImplicitMember(.)[Name]"),            // with a blank the keyword stays: OUT plus the implicit member
                ("Foo(ref .x)", XsSyntaxKind.REF, "ImplicitMember(.)[Name]"),
                ("Foo(out x)", XsSyntaxKind.OUT, "Name"),
                ("Foo(ref a, out b)", XsSyntaxKind.REF, "Name"),
            })
            {
                var call = Assert.IsType<InvocationExpressionSyntax>(ExpressionOf(Statement(line)));
                var argument = call.Arguments.First();
                Assert.True(modifier == argument.RefKindKeyword.Kind(), line + ": modifier " + argument.RefKindKeyword.Kind());
                Assert.True(shape == TreeDump.Shape(argument.Expression), line + ": shape " + TreeDump.Shape(argument.Expression));
            }
            var assigned = Assert.IsType<AssignmentExpressionSyntax>(ExpressionOf(Statement("x := Foo(out:Value)")));
            var argumentOfAssigned = Assert.IsType<InvocationExpressionSyntax>(assigned.Right).Arguments.Single();
            Assert.Equal(XsSyntaxKind.OUT, argumentOfAssigned.RefKindKeyword.Kind());
        }
    }
}
