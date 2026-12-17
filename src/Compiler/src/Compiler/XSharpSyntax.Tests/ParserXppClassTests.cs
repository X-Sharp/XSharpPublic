//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;
using static XSharp.Syntax.Tests.ParserDeclarationTests;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The XBase++ class declaration (XSharp.g4 xppclass, xppclassModifiers, xppmethodvis, xppvisibility, xppclassvars,
    /// xppvarassignment): <c>ParseXppClass</c>, <c>ParseXppMember</c>, <c>IsXppClassAt</c>.
    /// </summary>
    public class ParserXppClassTests
    {
        internal static readonly XSharpParseOptions XppOptions
            = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.XPP });

        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options ?? XppOptions, XsParseMode.Ide);
            Assert.Empty(tree.GetParseDiagnostics());
            return tree;
        }

        private static XppClassDeclarationSyntax SingleXppClass(XsSyntaxTree tree) => Assert.IsType<XppClassDeclarationSyntax>(tree.Root.Members.Single());

        [Theory]
        [InlineData("CLASS Foo FROM Bar, Baz\r\nEXPORTED:\r\nENDCLASS\r\n", "", "FROM", "Bar,Baz", "")]
        [InlineData("FINAL CLASS Foo SHARING Bar\r\nEXPORTED:\r\nENDCLASS\r\n", "FINAL", "SHARING", "Bar", "")]
        [InlineData("CLASS Foo IMPLEMENTS IFoo\r\nEXPORTED:\r\nENDCLASS\r\n", "", "None", "", "IFoo")]
        public void XppClass_HeaderForms(string src, string modifiers, string from, string baseTypes, string interfaces)
        {
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(XsSyntaxKind.XppClassDeclaration, cls.Kind());
            Assert.Equal(modifiers, string.Join(" ", cls.Modifiers.Select(m => m.Text)));
            Assert.Equal(XsSyntaxKind.CLASS, cls.Keyword.Kind());
            Assert.Equal("Foo", cls.Identifier.Text);
            Assert.Equal(from, cls.FromKeyword.Kind().ToString());
            Assert.Equal(baseTypes, string.Join(",", cls.BaseTypes.Select(t => t.ToString())));
            Assert.Equal(interfaces.Length > 0 ? XsSyntaxKind.IMPLEMENTS : XsSyntaxKind.None, cls.ImplementsKeyword.Kind());
            Assert.Equal(interfaces, string.Join(",", cls.Interfaces.Select(t => t.ToString())));
            var section = Assert.IsType<XppVisibilitySectionSyntax>(cls.Members.Single());
            Assert.Equal(XsSyntaxKind.XppVisibilitySection, section.Kind());
            Assert.Equal(XsSyntaxKind.EXPORTED, section.Visibility.Kind());
            Assert.Equal(XsSyntaxKind.COLON, section.ColonToken.Kind());
            Assert.Equal(XsSyntaxKind.ENDCLASS, cls.EndKeyword.Kind());
            Assert.False(cls.EndKeyword.IsMissing);
            Assert.Equal(XsSyntaxKind.EOS, cls.EndEos.Kind());
        }

        [Fact]
        public void XppClass_NamePrefixAndTypeParameters()
        {
            var cls = SingleXppClass(ParseClean("CLASS Ns.Foo<T> FROM Bar<T> WHERE T IS NEW()\r\nHIDDEN:\r\nENDCLASS\r\n"));
            Assert.Equal("Ns", cls.NamePrefix!.ToString());
            Assert.Equal(XsSyntaxKind.DOT, cls.NamePrefixDot.Kind());
            Assert.Equal("Foo", cls.Identifier.Text);
            Assert.Single(cls.TypeParameterList!.Parameters);
            Assert.Single(cls.ConstraintClauses);
            Assert.Equal(XsSyntaxKind.HIDDEN, Assert.IsType<XppVisibilitySectionSyntax>(cls.Members.Single()).Visibility.Kind());
        }

        [Fact]
        public void XppClassVars_AllClauses()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    VAR a, b AS INT SHARED READONLY ASSIGNMENT HIDDEN NOSAVE\r\n    CLASS VAR c IS d IN Bar\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(3, cls.Members.Count);
            var first = Assert.IsType<XppClassVarsSyntax>(cls.Members[1]);
            Assert.Equal(XsSyntaxKind.XppClassVars, first.Kind());
            Assert.Empty(first.Modifiers);
            Assert.Equal(XsSyntaxKind.VAR, first.VarKeyword.Kind());
            Assert.Equal(new[] { "a", "b" }, first.Identifiers.Select(t => t.Identifier.Text));
            Assert.Equal(XsSyntaxKind.None, first.IsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, first.InKeyword.Kind());
            Assert.Equal(XsSyntaxKind.AS, first.AsKeyword.Kind());
            Assert.Equal("INT", first.Type!.ToString());
            Assert.Equal(XsSyntaxKind.SHARED, first.SharedKeyword.Kind());
            Assert.Equal(XsSyntaxKind.READONLY, first.ReadOnlyKeyword.Kind());
            Assert.Equal(XsSyntaxKind.ASSIGNMENT, first.AssignmentKeyword.Kind());
            Assert.Equal(XsSyntaxKind.HIDDEN, first.AssignmentVisibility.Kind());
            Assert.Equal(XsSyntaxKind.NOSAVE, first.NoSaveKeyword.Kind());

            var second = Assert.IsType<XppClassVarsSyntax>(cls.Members[2]);
            Assert.Equal(XsSyntaxKind.CLASS, second.Modifiers.Single().Kind());
            Assert.Equal("c", second.Identifiers.Single().Identifier.Text);
            Assert.Equal(XsSyntaxKind.IS, second.IsKeyword.Kind());
            Assert.Equal("d", second.IsName.Text);
            Assert.Equal(XsSyntaxKind.IN, second.InKeyword.Kind());
            Assert.Equal("Bar", second.InName.Text);
            Assert.Equal(XsSyntaxKind.None, second.AsKeyword.Kind());
            Assert.Null(second.Type);
            Assert.Equal(XsSyntaxKind.None, second.SharedKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, second.ReadOnlyKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, second.AssignmentKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, second.AssignmentVisibility.Kind());
            Assert.Equal(XsSyntaxKind.None, second.NoSaveKeyword.Kind());
        }

        /// <summary>A class with END CLASS in an XPP file is an ordinary type (XsParser.HasXppEndClass is false).</summary>
        [Fact]
        public void XppDialect_ClassWithEndClass_IsTypeDeclaration()
        {
            var tree = ParseClean("CLASS Foo\r\nEXPORT x\r\nEND CLASS\r\n");
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.ClassDeclaration, cls.Kind());
            Assert.IsType<FieldDeclarationSyntax>(cls.Members.Single());
            Assert.False(cls.End!.EndKeyword.IsMissing);
        }

        /// <summary>The forward scan of each CLASS stops at the first END CLASS, ENDCLASS, INLINE or visibility section it meets.</summary>
        [Fact]
        public void XppDialect_ScanDecidesPerClass()
        {
            var tree = ParseClean("CLASS A\r\nEXPORT x\r\nEND CLASS\r\n\r\nCLASS B\r\nEXPORTED:\r\nVAR y\r\nENDCLASS\r\n");
            Assert.Equal(new[] { XsSyntaxKind.ClassDeclaration, XsSyntaxKind.XppClassDeclaration }, tree.Root.Members.Select(m => m.Kind()));
        }

        /// <summary>XPP words are names in a Core file (the lexer gives ID outside XPP); the tree is unchanged.</summary>
        [Fact]
        public void CoreDialect_XppWordsAreNames()
        {
            var src = "FUNCTION F() AS VOID\r\nLOCAL exported, inline, sharing\r\nRETURN\r\n\r\nMETHOD Sync() CLASS Foo\r\nRETURN NIL\r\n";
            var tree = ParseClean(src, XSharpParseOptions.Default);
            Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.MethodDeclaration }, tree.Root.Members.Select(m => m.Kind()));
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(function.Body.Statements[0]);
            Assert.Equal("LOCAL exported, inline, sharing", TreeDump.Shape(local));
            Assert.All(local.Declarators, d => Assert.Equal(XsSyntaxKind.ID, d.Identifier.Kind()));
            var method = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal("Sync", method.Identifier.Text);
            Assert.Equal(XsSyntaxKind.ID, method.Identifier.Kind());
            Assert.Equal("Foo", method.ClassName.Text);
        }

        /// <summary>A visibility section line ends the member before it (a fallback METHOD line keeps no class-body lines as statements).</summary>
        [Fact]
        public void XppClass_VisibilitySectionEndsPreviousMember()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    METHOD Bar\r\nHIDDEN:\r\n    VAR x\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppMethodDeclaration, XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppClassVars },
                cls.Members.Select(m => m.Kind()));
        }

        [Fact]
        public void XppMethodDeclaration_Lists()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    METHOD Init, Show(a, b), Hide\r\n    DEFERRED CLASS METHOD Make IS Create IN Factory\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(3, cls.Members.Count);
            var list = Assert.IsType<XppMethodDeclarationSyntax>(cls.Members[1]);
            Assert.Equal(XsSyntaxKind.XppMethodDeclaration, list.Kind());
            Assert.Empty(list.Modifiers);
            Assert.Equal(XsSyntaxKind.METHOD, list.Keyword.Kind());
            Assert.Equal(new[] { "Init", "Show", "Hide" }, list.Names.Select(n => n.Identifier.Text));
            Assert.Equal(XsSyntaxKind.XppDeclaredName, list.Names[1].Kind());
            Assert.Equal(XsSyntaxKind.LPAREN, list.Names[1].OpenParen.Kind());
            Assert.Equal(new[] { "a", "b" }, list.Names[1].Parameters.Select(p => p.Identifier.Text));
            Assert.Equal(XsSyntaxKind.RPAREN, list.Names[1].CloseParen.Kind());
            Assert.Equal(XsSyntaxKind.None, list.Names[0].OpenParen.Kind());
            Assert.Empty(list.Names[0].Parameters);
            Assert.Equal(XsSyntaxKind.None, list.IsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, list.InKeyword.Kind());

            var isIn = Assert.IsType<XppMethodDeclarationSyntax>(cls.Members[2]);
            Assert.Equal(new[] { XsSyntaxKind.DEFERRED, XsSyntaxKind.CLASS }, isIn.Modifiers.Select(m => m.Kind()));
            Assert.Equal("Make", isIn.Names.Single().Identifier.Text);
            Assert.Equal(XsSyntaxKind.IS, isIn.IsKeyword.Kind());
            Assert.Equal("Create", isIn.IsName.Text);
            Assert.Equal(XsSyntaxKind.IN, isIn.InKeyword.Kind());
            Assert.Equal("Factory", isIn.InName.Text);
        }

        /// <summary>A modifier-prefixed CLASS METHOD line is a method declaration, never a nested XBase++ class that takes the ENDCLASS.</summary>
        [Fact]
        public void XppMethodDeclaration_ModifierClassMethod_DoesNotOpenClass()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    STATIC CLASS METHOD Make\r\n    OVERRIDE CLASS METHOD Copy\r\n    FINAL CLASS METHOD Done\r\n"
                + "    CLASS VAR count\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppMethodDeclaration, XsSyntaxKind.XppMethodDeclaration,
                XsSyntaxKind.XppMethodDeclaration, XsSyntaxKind.XppClassVars }, cls.Members.Select(m => m.Kind()));
            Assert.Equal(new[] { XsSyntaxKind.STATIC, XsSyntaxKind.CLASS }, ((XppMethodDeclarationSyntax)cls.Members[1]).Modifiers.Select(m => m.Kind()));
            Assert.Equal(new[] { XsSyntaxKind.OVERRIDE, XsSyntaxKind.CLASS }, ((XppMethodDeclarationSyntax)cls.Members[2]).Modifiers.Select(m => m.Kind()));
            Assert.Equal(new[] { XsSyntaxKind.FINAL, XsSyntaxKind.CLASS }, ((XppMethodDeclarationSyntax)cls.Members[3]).Modifiers.Select(m => m.Kind()));
            Assert.Equal(XsSyntaxKind.ENDCLASS, cls.EndKeyword.Kind());
            Assert.False(cls.EndKeyword.IsMissing);
        }

        [Fact]
        public void XppPropertyDeclaration_AccessAssignVar()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    ACCESS ASSIGN METHOD Name VAR cName AS STRING\r\n    ACCESS CLASS METHOD Count\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(3, cls.Members.Count);
            var property = Assert.IsType<XppPropertyDeclarationSyntax>(cls.Members[1]);
            Assert.Equal(XsSyntaxKind.XppPropertyDeclaration, property.Kind());
            Assert.Equal(new[] { XsSyntaxKind.ACCESS, XsSyntaxKind.ASSIGN }, property.Accessors.Select(a => a.Kind()));
            Assert.Empty(property.Modifiers);
            Assert.Equal(XsSyntaxKind.METHOD, property.Keyword.Kind());
            Assert.Equal("Name", property.Identifier.Text);
            Assert.Equal(XsSyntaxKind.VAR, property.VarKeyword.Kind());
            Assert.Equal("cName", property.VarName.Text);
            Assert.Equal(XsSyntaxKind.AS, property.AsKeyword.Kind());
            Assert.Equal("STRING", property.Type!.ToString());

            var classAccess = Assert.IsType<XppPropertyDeclarationSyntax>(cls.Members[2]);
            Assert.Equal(XsSyntaxKind.ACCESS, classAccess.Accessors.Single().Kind());
            Assert.Equal(XsSyntaxKind.CLASS, classAccess.Modifiers.Single().Kind());
            Assert.Equal("Count", classAccess.Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, classAccess.VarKeyword.Kind());
            Assert.Null(classAccess.Type);
        }

        [Theory]
        [InlineData(false)]
        [InlineData(true)]
        public void XppInlineMethod_BodyAndOptionalEnd(bool withEnd)
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    INLINE METHOD Size() AS INT\r\n        RETURN 1\r\n" + (withEnd ? "    END METHOD\r\n" : "")
                + "    METHOD Show\r\n    INLINE ACCESS CLASS METHOD Total\r\n        RETURN 2\r\n    VAR x\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppInlineMethod, XsSyntaxKind.XppMethodDeclaration,
                XsSyntaxKind.XppInlineMethod, XsSyntaxKind.XppClassVars }, cls.Members.Select(m => m.Kind()));
            var inline = Assert.IsType<XppInlineMethodSyntax>(cls.Members[1]);
            Assert.Equal(XsSyntaxKind.INLINE, inline.InlineKeyword.Kind());
            Assert.Empty(inline.Accessors);
            Assert.Empty(inline.Modifiers);
            Assert.Equal(XsSyntaxKind.METHOD, inline.Keyword.Kind());
            Assert.Equal("Size", inline.Identifier.Text);
            Assert.NotNull(inline.ParameterList);
            Assert.Equal("INT", inline.ReturnType!.ToString());
            Assert.IsType<ReturnStatementSyntax>(inline.Body.Statements.Single());
            Assert.Equal(withEnd, inline.End != null);
            if (withEnd)
            {
                Assert.Equal(XsSyntaxKind.METHOD, inline.End!.TrailingToken.Kind());
            }

            var access = Assert.IsType<XppInlineMethodSyntax>(cls.Members[3]);
            Assert.Equal(XsSyntaxKind.ACCESS, access.Accessors.Single().Kind());
            Assert.Equal(XsSyntaxKind.CLASS, access.Modifiers.Single().Kind());
            Assert.Null(access.ParameterList);
            Assert.IsType<ReturnStatementSyntax>(access.Body.Statements.Single());
            Assert.Null(access.End);
        }

        /// <summary>The inline method takes the full XSharp.g4 signature, as the file-level method (type parameters, constraints,
        /// calling convention, '=&gt;' body).</summary>
        [Fact]
        public void XppInlineMethod_FullSignature()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    INLINE METHOD Map<T>(a AS T) AS T WHERE T IS NEW() STRICT\r\n        RETURN a\r\n"
                + "    INLINE METHOD Zero() CLIPPER\r\n        RETURN 0\r\n"
                + "    INLINE METHOD Twice(a AS INT) AS INT => a * 2\r\n    VAR x\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppInlineMethod, XsSyntaxKind.XppInlineMethod,
                XsSyntaxKind.XppInlineMethod, XsSyntaxKind.XppClassVars }, cls.Members.Select(m => m.Kind()));
            var map = Assert.IsType<XppInlineMethodSyntax>(cls.Members[1]);
            Assert.Single(map.TypeParameterList!.Parameters);
            Assert.Single(map.ConstraintClauses);
            Assert.Equal(XsSyntaxKind.STRICT, map.CallingConvention.Kind());
            Assert.Null(map.ExpressionBody);
            Assert.IsType<ReturnStatementSyntax>(map.Body.Statements.Single());
            var zero = Assert.IsType<XppInlineMethodSyntax>(cls.Members[2]);
            Assert.Null(zero.ReturnType);
            Assert.Equal(XsSyntaxKind.CLIPPER, zero.CallingConvention.Kind());
            Assert.IsType<ReturnStatementSyntax>(zero.Body.Statements.Single());
            var twice = Assert.IsType<XppInlineMethodSyntax>(cls.Members[3]);
            Assert.Equal("Twice", twice.Identifier.Text);
            Assert.NotNull(twice.ExpressionBody);
            Assert.Empty(twice.Body.Statements);
        }

        /// <summary>Every XBase++ member line and the visibility section end an inline body (they are no statements there).</summary>
        [Theory]
        [InlineData("    VAR y\r\n", "XppClassVars")]
        [InlineData("    SYNC METHOD Lock\r\n", "XppMethodDeclaration")]
        [InlineData("    DEFERRED METHOD Abstract\r\n", "XppMethodDeclaration")]
        [InlineData("    CLASS METHOD Make\r\n", "XppMethodDeclaration")]
        [InlineData("    ASSIGN METHOD Name\r\n", "XppPropertyDeclaration")]
        [InlineData("    INLINE METHOD Other\r\n", "XppInlineMethod")]
        [InlineData("    CLASS VAR z\r\n", "XppClassVars")]
        [InlineData("HIDDEN:\r\n", "XppVisibilitySection")]
        public void XppInlineMethod_BodyEndsAtXppMember(string line, string kind)
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    INLINE METHOD Size()\r\n        RETURN 1\r\n" + line + "ENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(new[] { "XppVisibilitySection", "XppInlineMethod", kind }, cls.Members.Select(m => m.Kind().ToString()));
            Assert.Single(Assert.IsType<XppInlineMethodSyntax>(cls.Members[1]).Body.Statements);
        }

        /// <summary>
        /// A [STATIC] VAR line with an assignment (XSharp.g4 localdecl #varLocalDecl, impliedvar) is a local of the inline
        /// body, not a class variable line; the next METHOD line still ends the body. In the class body a VAR line stays XppClassVars.
        /// </summary>
        [Fact]
        public void XppInlineMethod_ImpliedVarLocalsStayStatements()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    INLINE METHOD Size()\r\n        VAR x := 1\r\n        STATIC VAR y := 2\r\n        RETURN x + y\r\n"
                + "    METHOD Show\r\n    VAR a, b AS INT\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppInlineMethod, XsSyntaxKind.XppMethodDeclaration, XsSyntaxKind.XppClassVars },
                cls.Members.Select(m => m.Kind()));
            var body = Assert.IsType<XppInlineMethodSyntax>(cls.Members[1]).Body.Statements;
            Assert.Equal(3, body.Count);
            Assert.IsType<LocalDeclarationStatementSyntax>(body[0]);
            Assert.IsType<LocalDeclarationStatementSyntax>(body[1]);
            Assert.IsType<ReturnStatementSyntax>(body[2]);
            Assert.Equal(new[] { "a", "b" }, Assert.IsType<XppClassVarsSyntax>(cls.Members[3]).Identifiers.Select(i => i.Identifier.Text));
        }

        /// <summary>
        /// Statements that start with an XBase++ member word stay statements of an inline body (no terminator). <c>access := 1</c> and
        /// <c>sync := 1</c> are no valid XPP statements (ACCESS and SYNC are keywords there: XS9002 unknown command), so they are not rows.
        /// </summary>
        [Theory]
        [InlineData("        STATIC x := 1\r\n")]
        [InlineData("        VAR z := 3\r\n")]
        [InlineData("        VAR CONST c = 3\r\n")]
        public void XppInlineMethod_StatementsAreNoTerminator(string line)
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    INLINE METHOD Size()\r\n" + line + "        RETURN 1\r\n    METHOD Show\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppInlineMethod, XsSyntaxKind.XppMethodDeclaration },
                cls.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<XppInlineMethodSyntax>(cls.Members[1]).Body.Statements.Count);
        }

        /// <summary>
        /// XSharp.g4 xppmethod: file-level method implementations behind ENDCLASS, with and without the ClassName ':' prefix; both are
        /// top-level members, each body ends at the next method line or at END METHOD.
        /// </summary>
        [Fact]
        public void XppMethod_WithAndWithoutClassPrefix()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    METHOD Init, Show\r\nENDCLASS\r\n\r\n"
                + "METHOD Foo:Init(a)\r\n    LOCAL x := a\r\nRETURN SELF\r\n\r\n"
                + "METHOD Show()\r\n    LOCAL y\r\n    RETURN NIL\r\nEND METHOD\r\n";
            var tree = ParseClean(src);
            Assert.Equal(new[] { XsSyntaxKind.XppClassDeclaration, XsSyntaxKind.XppMethod, XsSyntaxKind.XppMethod }, tree.Root.Members.Select(m => m.Kind()));
            var init = Assert.IsType<XppMethodSyntax>(tree.Root.Members[1]);
            Assert.Empty(init.Accessors);
            Assert.Empty(init.Modifiers);
            Assert.Equal(XsSyntaxKind.METHOD, init.Keyword.Kind());
            Assert.Equal("Foo", init.ClassName.Text);
            Assert.Equal(XsSyntaxKind.COLON, init.ClassColon.Kind());
            Assert.Equal("Init", init.Identifier.Text);
            Assert.Single(init.ParameterList!.Parameters);
            Assert.Equal(2, init.Body.Statements.Count);
            Assert.Null(init.End);

            var show = Assert.IsType<XppMethodSyntax>(tree.Root.Members[2]);
            Assert.Equal(XsSyntaxKind.None, show.ClassName.Kind());
            Assert.Equal(XsSyntaxKind.None, show.ClassColon.Kind());
            Assert.Equal("Show", show.Identifier.Text);
            Assert.Empty(show.ParameterList!.Parameters);
            Assert.Equal(2, show.Body.Statements.Count);
            Assert.Equal(XsSyntaxKind.METHOD, show.End!.TrailingToken.Kind());
        }

        /// <summary>
        /// XSharp.g4 xppmethod with xppaccessors and xppmemberModifiers: ACCESS METHOD, CLASS METHOD, ACCESS ASSIGN CLASS METHOD and a
        /// SYNC METHOD line (SYNC is no entity keyword, the XBase++ method line still ends the body in front of it).
        /// </summary>
        [Fact]
        public void XppMethod_AccessAssignClass()
        {
            var src = "ACCESS METHOD Name\r\nRETURN 1\r\n"
                + "CLASS METHOD Make()\r\nRETURN NIL\r\n"
                + "ACCESS ASSIGN CLASS METHOD Foo:Total AS INT\r\nRETURN 2\r\n"
                + "SYNC METHOD Foo:Lock\r\nRETURN SELF\r\n";
            var tree = ParseClean(src);
            Assert.Equal(new[] { XsSyntaxKind.XppMethod, XsSyntaxKind.XppMethod, XsSyntaxKind.XppMethod, XsSyntaxKind.XppMethod },
                tree.Root.Members.Select(m => m.Kind()));
            var name = Assert.IsType<XppMethodSyntax>(tree.Root.Members[0]);
            Assert.Equal(XsSyntaxKind.ACCESS, name.Accessors.Single().Kind());
            Assert.Empty(name.Modifiers);
            Assert.Equal("Name", name.Identifier.Text);
            Assert.Null(name.ParameterList);
            Assert.IsType<ReturnStatementSyntax>(name.Body.Statements.Single());

            var make = Assert.IsType<XppMethodSyntax>(tree.Root.Members[1]);
            Assert.Empty(make.Accessors);
            Assert.Equal(XsSyntaxKind.CLASS, make.Modifiers.Single().Kind());
            Assert.Equal("Make", make.Identifier.Text);
            Assert.IsType<ReturnStatementSyntax>(make.Body.Statements.Single());

            var total = Assert.IsType<XppMethodSyntax>(tree.Root.Members[2]);
            Assert.Equal(new[] { XsSyntaxKind.ACCESS, XsSyntaxKind.ASSIGN }, total.Accessors.Select(t => t.Kind()));
            Assert.Equal(XsSyntaxKind.CLASS, total.Modifiers.Single().Kind());
            Assert.Equal("Foo", total.ClassName.Text);
            Assert.Equal("Total", total.Identifier.Text);
            Assert.Equal("INT", total.ReturnType!.ToString());
            Assert.Single(total.Body.Statements);

            var sync = Assert.IsType<XppMethodSyntax>(tree.Root.Members[3]);
            Assert.Equal(XsSyntaxKind.SYNC, sync.Modifiers.Single().Kind());
            Assert.Equal("Lock", sync.Identifier.Text);
        }

        /// <summary>The file-level method takes the full XSharp.g4 signature (type parameters, constraints, calling convention, '=&gt;' body).</summary>
        [Fact]
        public void XppMethod_FullSignature()
        {
            var src = "METHOD Foo:Map<T>(a AS T) AS T WHERE T IS NEW() STRICT\r\nRETURN a\r\n"
                + "METHOD Foo:Twice(a AS INT) AS INT => a * 2\r\n";
            var tree = ParseClean(src);
            var map = Assert.IsType<XppMethodSyntax>(tree.Root.Members[0]);
            Assert.Single(map.TypeParameterList!.Parameters);
            Assert.Single(map.ConstraintClauses);
            Assert.Equal(XsSyntaxKind.STRICT, map.CallingConvention.Kind());
            Assert.Null(map.ExpressionBody);
            var twice = Assert.IsType<XppMethodSyntax>(tree.Root.Members[1]);
            Assert.Equal("Twice", twice.Identifier.Text);
            Assert.NotNull(twice.ExpressionBody);
            Assert.Empty(twice.Body.Statements);
        }

        /// <summary>Outside XPP nothing changes: the VO METHOD ... CLASS Foo is a MethodDeclarationSyntax (XSharp.g4 {!IsXPP}? method).</summary>
        [Fact]
        public void VoDialect_MethodClassClause_Unchanged()
        {
            foreach (var options in new[] { TestParser.VO, XSharpParseOptions.Default })
            {
                var tree = ParseClean("METHOD Init() CLASS Foo\r\nRETURN SELF\r\nACCESS Name CLASS Foo\r\nRETURN 1\r\n", options);
                Assert.Equal(new[] { XsSyntaxKind.MethodDeclaration, XsSyntaxKind.AccessDeclaration }, tree.Root.Members.Select(m => m.Kind()));
                var init = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members[0]);
                Assert.Equal("Init", init.Identifier.Text);
                Assert.Equal("Foo", init.ClassName.Text);
            }
        }

        /// <summary>Entities after ENDCLASS are file-level members again.</summary>
        [Fact]
        public void XppClass_EndsAtEndClass()
        {
            var tree = ParseClean("CLASS Foo\r\nEXPORTED:\r\n    VAR x\r\nENDCLASS\r\n\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n");
            Assert.Equal(new[] { XsSyntaxKind.XppClassDeclaration, XsSyntaxKind.FunctionDeclaration }, tree.Root.Members.Select(m => m.Kind()));
        }

        /// <summary>
        /// Stop rule: an XBase++ class without ENDCLASS ends in front of a file-level method line (METHOD ClassName:Name)
        /// and in front of a FUNCTION; both follow at top level. Ide mode reports nothing, Compiler mode the missing ENDCLASS with the
        /// code and message of a missing END CLASS.
        /// </summary>
        [Fact]
        public void XppClass_MissingEndClass_EndsAtNextEntity()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    VAR x\r\n    METHOD Bar\r\n\r\n"
                + "METHOD Foo:Bar()\r\n    RETURN x\r\n\r\n"
                + "FUNCTION F() AS INT\r\nRETURN 1\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, XppOptions, mode);
                Assert.Equal(new[] { XsSyntaxKind.XppClassDeclaration, XsSyntaxKind.XppMethod, XsSyntaxKind.FunctionDeclaration },
                    tree.Root.Members.Select(m => m.Kind()));
                var cls = Assert.IsType<XppClassDeclarationSyntax>(tree.Root.Members[0]);
                Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppClassVars, XsSyntaxKind.XppMethodDeclaration },
                    cls.Members.Select(m => m.Kind()));
                var method = Assert.IsType<XppMethodSyntax>(tree.Root.Members[1]);
                Assert.Equal("Foo", method.ClassName.Text);
                Assert.Single(method.Body.Statements);
                AssertMissingEndClass(tree, cls, mode);
            }
        }

        /// <summary>Stop rule: without ENDCLASS the class runs to the end of the input.</summary>
        [Fact]
        public void XppClass_MissingEndClass_AtEof()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    VAR x\r\n    INLINE METHOD Bar()\r\n        RETURN x\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, XppOptions, mode);
                var cls = Assert.IsType<XppClassDeclarationSyntax>(tree.Root.Members.Single());
                Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppClassVars, XsSyntaxKind.XppInlineMethod },
                    cls.Members.Select(m => m.Kind()));
                AssertMissingEndClass(tree, cls, mode);
            }
        }

        /// <summary>
        /// Stop rule: without ENDCLASS a type keyword line (no XBase++ class member, XSharp.g4 xppclassMember) ends the class, as
        /// it ends a VO class without END CLASS; CLASS VAR and CLASS METHOD lines are members and open nothing.
        /// </summary>
        [Theory]
        [InlineData("CLASS Bar\r\nEXPORTED:\r\n    VAR y\r\nENDCLASS\r\n", "XppClassDeclaration")]
        [InlineData("STRUCTURE S\r\n    EXPORT y AS INT\r\nEND STRUCTURE\r\n", "StructureDeclaration")]
        [InlineData("INTERFACE I\r\nEND INTERFACE\r\n", "InterfaceDeclaration")]
        [InlineData("ENUM E\r\n    A\r\nEND ENUM\r\n", "EnumDeclaration")]
        public void XppClass_MissingEndClass_EndsAtTypeKeyword(string next, string kind)
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    CLASS VAR x\r\n    CLASS METHOD Make\r\n" + next;
            var tree = Parse(src, XppOptions, XsParseMode.Ide);
            Assert.Equal(new[] { XsSyntaxKind.XppClassDeclaration, Enum.Parse<XsSyntaxKind>(kind) }, tree.Root.Members.Select(m => m.Kind()));
            var cls = Assert.IsType<XppClassDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(3, cls.Members.Count);
            Assert.Equal(XsSyntaxKind.None, cls.EndKeyword.Kind());
            Assert.Empty(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// With its ENDCLASS the class keeps every line up to it: CLASS VAR / CLASS METHOD lines open no nested type for the
        /// nested-type scan, so a STRUCTURE line stays a nested type, as before.
        /// </summary>
        [Fact]
        public void XppClass_WithEndClass_KeepsTypeKeywordLines()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    CLASS VAR x\r\n    CLASS METHOD Make\r\nSTRUCTURE S\r\nEND STRUCTURE\r\n    VAR y\r\nENDCLASS\r\n";
            var cls = SingleXppClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppClassVars, XsSyntaxKind.XppMethodDeclaration,
                XsSyntaxKind.StructureDeclaration, XsSyntaxKind.XppClassVars }, cls.Members.Select(m => m.Kind()));
            Assert.Equal(XsSyntaxKind.ENDCLASS, cls.EndKeyword.Kind());
        }

        /// <summary>
        /// A METHOD line without ClassName ':' prefix can be a class-body declaration (xppdeclareMethod), so it does not
        /// end a class without ENDCLASS (XsParser, too, keeps such lines in the open XBase++ class as declarations).
        /// </summary>
        [Fact]
        public void XppClass_MissingEndClass_BareMethodLineStaysInside()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    METHOD Bar\r\n\r\nMETHOD Baz\r\n";
            var cls = Assert.IsType<XppClassDeclarationSyntax>(Parse(src, XppOptions, XsParseMode.Ide).Root.Members.Single());
            Assert.Equal(new[] { XsSyntaxKind.XppVisibilitySection, XsSyntaxKind.XppMethodDeclaration, XsSyntaxKind.XppMethodDeclaration },
                cls.Members.Select(m => m.Kind()));
        }

        /// <summary>With its ENDCLASS a METHOD ClassName:Name line in the body stays inside the class (the stop rule is for a missing ENDCLASS).</summary>
        [Fact]
        public void XppClass_WithEndClass_PrefixedMethodLineStaysInside()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    METHOD Foo:Bar\r\nENDCLASS\r\n";
            var tree = Parse(src, XppOptions, XsParseMode.Ide);
            var cls = Assert.IsType<XppClassDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.ENDCLASS, cls.EndKeyword.Kind());
        }

        /// <summary>
        /// Now that the class takes part in the nested-type scan: a file-wide MEMVAR line among the members of a class
        /// with ENDCLASS is an error in Compiler mode (XSharp.g4 xppclassMember has no filewidevar), as in a class with END CLASS.
        /// </summary>
        [Fact]
        public void XppClass_FileWideVariableMember_ReportedInCompilerMode()
        {
            var src = "CLASS Foo\r\nEXPORTED:\r\n    MEMVAR m\r\nENDCLASS\r\n";
            Assert.Empty(Parse(src, XppOptions, XsParseMode.Ide).GetParseDiagnostics());
            Assert.Equal(new[] { "XS9002" }, Parse(src, XppOptions, XsParseMode.Compiler).GetParseDiagnostics().Select(d => d.Id));
        }

        private static void AssertMissingEndClass(XsSyntaxTree tree, XppClassDeclarationSyntax cls, XsParseMode mode)
        {
            if (mode == XsParseMode.Ide)
            {
                Assert.Equal(XsSyntaxKind.None, cls.EndKeyword.Kind());
                Assert.Empty(tree.GetParseDiagnostics());
                return;
            }
            Assert.True(cls.EndKeyword.IsMissing);
            Assert.Equal(XsSyntaxKind.ENDCLASS, cls.EndKeyword.Kind());
            // the same diagnostic as a VO class without END CLASS
            var vo = Parse("CLASS Foo\r\nEXPORT x\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n", TestParser.VO, XsParseMode.Compiler);
            var expected = vo.GetParseDiagnostics().Single();
            var actual = tree.GetParseDiagnostics().Single();
            Assert.Equal(expected.Id, actual.Id);
            Assert.Equal(expected.GetMessage(), actual.GetMessage());
        }

        /// <summary>
        /// In XPP a VO style CLASS clause behind a METHOD is no part of XSharp.g4 xppmethod: the line is an XppMethod and
        /// CLASS Foo are skipped tokens on its Eos, reported in Compiler mode.
        /// </summary>
        [Fact]
        public void XppMethod_VoClassClause_IsSkipped()
        {
            var src = "METHOD a() CLASS Foo\r\nRETURN 1\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, XppOptions, mode);
                var method = Assert.IsType<XppMethodSyntax>(tree.Root.Members.Single());
                Assert.Equal("a", method.Identifier.Text);
                Assert.Equal(XsSyntaxKind.None, method.ClassName.Kind());
                var skipped = method.Eos.LeadingTrivia.Single(t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
                Assert.Equal("CLASS Foo", skipped.ToFullString().Trim());
                Assert.Single(method.Body.Statements);
                if (mode == XsParseMode.Compiler)
                {
                    Assert.Equal("XS1073", tree.GetParseDiagnostics().Single().Id);
                }
            }
        }

        /// <summary>
        /// In XPP a FUNCTION body ends in front of a SYNC METHOD / DEFERRED METHOD line (an XBase++ method line, no
        /// statement); in Core the word is a name and <c>sync := 1</c> stays a statement.
        /// </summary>
        [Theory]
        [InlineData("SYNC METHOD x\r\nRETURN SELF\r\n")]
        [InlineData("DEFERRED METHOD x\r\nRETURN SELF\r\n")]
        public void XppFunction_BodyEndsAtXppMethodLine(string method)
        {
            var tree = ParseClean("FUNCTION F() AS INT\r\nLOCAL a := 1\r\nRETURN a\r\n" + method);
            Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.XppMethod }, tree.Root.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]).Body.Statements.Count);

            var core = ParseClean("FUNCTION F() AS INT\r\nLOCAL sync\r\nsync := 1\r\nRETURN sync\r\n", XSharpParseOptions.Default);
            var function = Assert.IsType<FunctionDeclarationSyntax>(core.Root.Members.Single());
            Assert.Equal(3, function.Body.Statements.Count);
            Assert.IsType<ExpressionStatementSyntax>(function.Body.Statements[1]);
        }

        [Fact]
        public void XppClass_TruncatedInputs_Terminate()
        {
            string[] samples =
            {
                "CLASS Foo\r\nEXPORTED", "CLASS Foo\r\nEXPORTED:", "CLASS Foo FROM\r\nEXPORTED:", "CLASS Foo FROM Bar,\r\nHIDDEN:",
                "CLASS Foo SHARING\r\nENDCLASS", "FINAL CLASS\r\nENDCLASS", "CLASS Foo\r\nVAR", "CLASS Foo\r\nVAR a,", "CLASS Foo\r\nVAR a AS",
                "CLASS Foo\r\nVAR a IS", "CLASS Foo\r\nVAR a IS b IN", "CLASS Foo\r\nCLASS VAR", "CLASS Foo\r\nVAR a ASSIGNMENT",
                "CLASS Foo\r\nVAR a SHARED READONLY ASSIGNMENT EXPORTED NOSAVE x\r\nENDCLASS", "CLASS Foo\r\nEXPORTED: x\r\nENDCLASS",
                "CLASS Foo\r\nEXPORTED:\r\nFUNCTION F()\r\nENDCLASS",
                "CLASS Foo\r\nMETHOD", "CLASS Foo\r\nMETHOD a,", "CLASS Foo\r\nMETHOD a(", "CLASS Foo\r\nMETHOD a(b,", "CLASS Foo\r\nMETHOD a(b c)\r\nENDCLASS",
                "CLASS Foo\r\nMETHOD a IS", "CLASS Foo\r\nMETHOD a IS b IN", "CLASS Foo\r\nDEFERRED CLASS", "CLASS Foo\r\nACCESS", "CLASS Foo\r\nACCESS METHOD",
                "CLASS Foo\r\nACCESS ASSIGN METHOD a VAR", "CLASS Foo\r\nACCESS METHOD a AS", "CLASS Foo\r\nINLINE", "CLASS Foo\r\nINLINE METHOD",
                "CLASS Foo\r\nINLINE METHOD a(", "CLASS Foo\r\nINLINE METHOD a() AS", "CLASS Foo\r\nINLINE METHOD a()\r\nRETURN 1\r\nEND",
                "CLASS Foo\r\nINLINE METHOD a()\r\nIF x\r\nENDCLASS", "CLASS Foo\r\nINLINE ACCESS CLASS METHOD a x y\r\nENDCLASS",
                "METHOD", "METHOD Foo:", "METHOD Foo:Bar(", "METHOD Foo:Bar<", "METHOD :Bar", "ACCESS METHOD", "ASSIGN CLASS METHOD",
                "CLASS METHOD", "SYNC METHOD a\r\nRETURN", "METHOD a() =>", "METHOD a() AS", "METHOD a() CLASS Foo\r\nRETURN 1",
                "METHOD a()\r\nIF x\r\nMETHOD b()", "METHOD a()\r\nRETURN 1\r\nEND", "[A] METHOD Foo:a()\r\nRETURN 1",
                "CLASS Foo\r\nEXPORTED:\r\nMETHOD Foo:", "CLASS Foo\r\nEXPORTED:\r\nMETHOD Foo:Bar\r\nENDCLASS", "CLASS Foo\r\nEXPORTED:\r\nSTRUCTURE",
                "CLASS Foo\r\nEXPORTED:\r\nCLASS", "CLASS Foo\r\nEXPORTED:\r\nCLASS Bar", "CLASS Foo\r\nEXPORTED:\r\n[A] ACCESS METHOD Foo:x",
                "CLASS Foo\r\nHIDDEN:\r\nENUM E\r\nA\r\nENDCLASS", "CLASS Foo\r\nEXPORTED:\r\nMEMVAR", "CLASS Foo\r\nINLINE METHOD a()\r\nMETHOD Foo:a()",
            };
            foreach (var src in samples)
            {
                Parse(src, XppOptions, XsParseMode.Ide);        // round trip checked by Parse
                Parse(src, XppOptions, XsParseMode.Compiler);
            }
        }
    }
}
