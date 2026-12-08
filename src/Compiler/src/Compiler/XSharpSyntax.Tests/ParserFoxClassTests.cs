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
    /// The FoxPro class declaration (XSharp.g4 foxclass, foxclasslib, foxclassvars, foxfield, foxfieldinitializer, foxpemcomattrib):
    /// <c>IsFoxClassAt</c>, <c>ParseFoxClass</c>, <c>ParseFoxMember</c>; its methods, IMPLEMENTS, ADD OBJECT,
    /// constructors and destructors and the member boundary (foxmethod, foximplementsclause, foxaddobjectclause; <c>IsAtFoxMemberBoundary</c>).
    /// </summary>
    public class ParserFoxClassTests
    {
        /// <summary>FoxPro with the memvar option (/memvar), as the FoxPro projects of the corpus and the fixture project set it.</summary>
        internal static readonly XSharpParseOptions FoxOptions = XSharpParseOptions.Default.WithXSharpSpecificOptions(
            new XSharpSpecificCompilationOptions { Dialect = XSharpDialect.FoxPro, MemVars = true });

        private static XsSyntaxTree ParseClean(string src, XSharpParseOptions? options = null)
        {
            var tree = Parse(src, options ?? FoxOptions, XsParseMode.Ide);
            Assert.Empty(tree.GetParseDiagnostics());
            return tree;
        }

        private static FoxClassDeclarationSyntax SingleFoxClass(XsSyntaxTree tree) => Assert.IsType<FoxClassDeclarationSyntax>(tree.Root.Members.Single());

        [Theory]
        [InlineData("DEFINE CLASS Foo AS Custom", "", "Foo", "Custom", "", false)]
        [InlineData("DEFINE CLASS Foo AS Custom OF mylib OLEPUBLIC", "", "Foo", "Custom", "mylib", true)]
        [InlineData("DEFINE CLASS N.Foo AS Bar", "N", "Foo", "Bar", "", false)]
        public void FoxClass_HeaderForms(string header, string prefix, string name, string baseType, string classLib, bool olePublic)
        {
            foreach (var endLine in new[] { "ENDDEFINE", "END DEFINE" })
            {
                foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
                {
                    var tree = Parse(header + "\r\n" + endLine + "\r\n", FoxOptions, mode);
                    Assert.Empty(tree.GetParseDiagnostics());
                    var cls = SingleFoxClass(tree);
                    Assert.Equal(XsSyntaxKind.FoxClassDeclaration, cls.Kind());
                    Assert.Empty(cls.AttributeLists);
                    Assert.Equal(XsSyntaxKind.DEFINE, cls.DefineKeyword.Kind());
                    Assert.Empty(cls.Modifiers);
                    Assert.Equal(XsSyntaxKind.CLASS, cls.ClassKeyword.Kind());
                    Assert.Equal(prefix, cls.NamePrefix?.ToString() ?? "");
                    Assert.Equal(prefix.Length > 0 ? XsSyntaxKind.DOT : XsSyntaxKind.None, cls.NamePrefixDot.Kind());
                    Assert.Equal(name, cls.Identifier.Text);
                    Assert.Null(cls.TypeParameterList);
                    Assert.Equal(XsSyntaxKind.AS, cls.AsKeyword.Kind());
                    Assert.Equal(baseType, cls.BaseType!.ToString());
                    Assert.Equal(classLib.Length > 0 ? XsSyntaxKind.OF : XsSyntaxKind.None, cls.OfKeyword.Kind());
                    Assert.Equal(classLib, cls.ClassLib.Kind() == XsSyntaxKind.None ? "" : cls.ClassLib.Text);
                    Assert.Empty(cls.ConstraintClauses);
                    Assert.Equal(olePublic ? XsSyntaxKind.OLEPUBLIC : XsSyntaxKind.None, cls.OlePublicKeyword.Kind());
                    Assert.Equal(XsSyntaxKind.EOS, cls.Eos.Kind());
                    Assert.Empty(cls.Members);
                    if (endLine == "ENDDEFINE")
                    {
                        Assert.Equal(XsSyntaxKind.ENDDEFINE, cls.EndKeyword.Kind());
                        Assert.Equal(XsSyntaxKind.None, cls.EndDefineKeyword.Kind());
                    }
                    else
                    {
                        Assert.Equal(XsSyntaxKind.END, cls.EndKeyword.Kind());
                        Assert.Equal(XsSyntaxKind.DEFINE, cls.EndDefineKeyword.Kind());
                    }
                    Assert.False(cls.EndKeyword.IsMissing);
                    Assert.Equal(XsSyntaxKind.EOS, cls.EndEos.Kind());
                }
            }
        }

        /// <summary>
        /// The whole foxclass header: attributes, a class modifier, a dotted name prefix, type parameters and constraints; a class without
        /// base type. STATIC is the class modifier that reaches the parser behind DEFINE: the lexer makes every other word behind DEFINE an
        /// ID (XSharpLexerCode fixPositionalKeyword, STATIC is always a keyword), see <see cref="FoxDefine_NonClassForms_Unchanged"/>.
        /// </summary>
        [Fact]
        public void FoxClass_FullHeader()
        {
            var src = "[Serializable] DEFINE STATIC CLASS Ns.Sub.Box<T> AS Holder<T> OF boxlib WHERE T IS NEW() OLEPUBLIC\r\nENDDEFINE\r\n"
                + "DEFINE CLASS Plain\r\nENDDEFINE\r\n";
            var tree = ParseClean(src);
            Assert.Equal(new[] { XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.FoxClassDeclaration }, tree.Root.Members.Select(m => m.Kind()));
            var box = Assert.IsType<FoxClassDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal("Serializable", box.AttributeLists.Single().Attributes.Single().Name.ToString());
            Assert.Equal(XsSyntaxKind.STATIC, box.Modifiers.Single().Kind());
            Assert.Equal("Ns.Sub", box.NamePrefix!.ToString());
            Assert.Equal("Box", box.Identifier.Text);
            Assert.Single(box.TypeParameterList!.Parameters);
            Assert.Equal("Holder<T>", box.BaseType!.ToString());
            Assert.Equal("boxlib", box.ClassLib.Text);
            Assert.Single(box.ConstraintClauses);
            Assert.Equal(XsSyntaxKind.OLEPUBLIC, box.OlePublicKeyword.Kind());

            var plain = Assert.IsType<FoxClassDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal(XsSyntaxKind.None, plain.AsKeyword.Kind());
            Assert.Null(plain.BaseType);
            Assert.Equal(XsSyntaxKind.None, plain.OfKeyword.Kind());
        }

        [Fact]
        public void FoxClassVars_And_Fields()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    HIDDEN nA, nB AS INT\r\n    PROTECTED FIELD cName = \"x\" AS STRING\r\n    nCount = 0\r\n"
                + "    cOne\r\n    oChild.Name := \"child\"\r\n    [Obsolete] FIELD cTwo, cThree\r\nENDDEFINE\r\n";
            var cls = SingleFoxClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.FoxClassVars, XsSyntaxKind.FoxField, XsSyntaxKind.FoxField, XsSyntaxKind.FoxClassVars, XsSyntaxKind.FoxField,
                XsSyntaxKind.FoxClassVars }, cls.Members.Select(m => m.Kind()));

            var vars = Assert.IsType<FoxClassVarsSyntax>(cls.Members[0]);
            Assert.Empty(vars.AttributeLists);
            Assert.Equal(XsSyntaxKind.HIDDEN, vars.Modifiers.Single().Kind());
            Assert.Equal(XsSyntaxKind.None, vars.FieldKeyword.Kind());
            Assert.Equal(new[] { "nA", "nB" }, vars.Identifiers.Select(i => i.Identifier.Text));
            Assert.Equal(XsSyntaxKind.AS, vars.AsKeyword.Kind());
            Assert.Equal("INT", vars.Type!.ToString());
            Assert.Equal(XsSyntaxKind.EOS, vars.Eos.Kind());

            var field = Assert.IsType<FoxFieldSyntax>(cls.Members[1]);
            Assert.Empty(field.AttributeLists);
            Assert.Equal(XsSyntaxKind.PROTECTED, field.Modifiers.Single().Kind());
            Assert.Equal(XsSyntaxKind.FIELD, field.FieldKeyword.Kind());
            Assert.Equal("cName", field.Initializer.Name.ToString());
            Assert.Equal(XsSyntaxKind.EQ, field.Initializer.Operator.Kind());
            Assert.Equal("\"x\"", field.Initializer.Value.ToString());
            Assert.Equal(XsSyntaxKind.AS, field.AsKeyword.Kind());
            Assert.Equal("STRING", field.Type!.ToString());

            var count = Assert.IsType<FoxFieldSyntax>(cls.Members[2]);
            Assert.Empty(count.Modifiers);
            Assert.Equal(XsSyntaxKind.None, count.FieldKeyword.Kind());
            Assert.Equal("nCount", Assert.IsType<IdentifierNameSyntax>(count.Initializer.Name).Identifier.Text);
            Assert.Equal("0", count.Initializer.Value.ToString());
            Assert.Equal(XsSyntaxKind.None, count.AsKeyword.Kind());
            Assert.Null(count.Type);

            var bare = Assert.IsType<FoxClassVarsSyntax>(cls.Members[3]);
            Assert.Empty(bare.Modifiers);
            Assert.Equal("cOne", bare.Identifiers.Single().Identifier.Text);
            Assert.Null(bare.Type);

            var qualified = Assert.IsType<FoxFieldSyntax>(cls.Members[4]);
            Assert.Equal("oChild.Name", Assert.IsType<QualifiedNameSyntax>(qualified.Initializer.Name).ToString());
            Assert.Equal(XsSyntaxKind.ASSIGN_OP, qualified.Initializer.Operator.Kind());

            var attributed = Assert.IsType<FoxClassVarsSyntax>(cls.Members[5]);
            Assert.Equal("Obsolete", attributed.AttributeLists.Single().Attributes.Single().Name.ToString());
            Assert.Equal(XsSyntaxKind.FIELD, attributed.FieldKeyword.Kind());
            Assert.Equal(new[] { "cTwo", "cThree" }, attributed.Identifiers.Select(i => i.Identifier.Text));
        }

        [Fact]
        public void FoxPemComAttrib_ThreeForms()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    DIMENSION aRows[10]\r\n    DIMENSION aRows(10, 2)\r\n    aRows[1] = 5\r\nENDDEFINE\r\n";
            var cls = SingleFoxClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.FoxPemComAttrib, XsSyntaxKind.FoxPemComAttrib, XsSyntaxKind.FoxPemComAttrib }, cls.Members.Select(m => m.Kind()));

            var brackets = Assert.IsType<FoxPemComAttribSyntax>(cls.Members[0]);
            Assert.Equal(XsSyntaxKind.DIMENSION, brackets.DimensionKeyword.Kind());
            Assert.Equal("aRows", brackets.Identifier.Text);
            Assert.Equal(XsSyntaxKind.LBRKT, brackets.Open.Kind());
            Assert.Equal("10", brackets.Expressions.Single().ToString());
            Assert.Equal(XsSyntaxKind.RBRKT, brackets.Close.Kind());
            Assert.Equal(XsSyntaxKind.None, brackets.Operator.Kind());
            Assert.Null(brackets.Value);
            Assert.Equal(XsSyntaxKind.EOS, brackets.Eos.Kind());

            var parens = Assert.IsType<FoxPemComAttribSyntax>(cls.Members[1]);
            Assert.Equal(XsSyntaxKind.DIMENSION, parens.DimensionKeyword.Kind());
            Assert.Equal(XsSyntaxKind.LPAREN, parens.Open.Kind());
            Assert.Equal(new[] { "10", "2" }, parens.Expressions.Select(e => e.ToString()));
            Assert.Equal(XsSyntaxKind.RPAREN, parens.Close.Kind());

            var element = Assert.IsType<FoxPemComAttribSyntax>(cls.Members[2]);
            Assert.Equal(XsSyntaxKind.None, element.DimensionKeyword.Kind());
            Assert.Equal("aRows", element.Identifier.Text);
            Assert.Equal(XsSyntaxKind.LBRKT, element.Open.Kind());
            Assert.Equal("1", element.Expressions.Single().ToString());
            Assert.Equal(XsSyntaxKind.EQ, element.Operator.Kind());
            Assert.Equal("5", element.Value!.ToString());
        }

        /// <summary>
        /// Only DEFINE [modifiers] CLASS in FoxPro is a FoxPro class. In FoxPro a DEFINE of a constant and a DEFINE
        /// WINDOW line (no rule of the standard header) keep their trees, and so do DEFINE PUBLIC CLASS and DEFINE SEALED CLASS: the lexer
        /// makes the word behind DEFINE an ID (only STATIC stays a keyword), so they are DEFINE PUBLIC with a syntax error, as for ANTLR.
        /// PUBLIC DEFINE CLASS (modifiers in front of DEFINE: no foxclass) stays a skipped entity. In VO DEFINE x := 1 and DEFINE Class := 1
        /// stay VO defines and a DEFINE CLASS line (the lexer makes CLASS an ID there) stays a skipped entity.
        /// </summary>
        [Fact]
        public void FoxDefine_NonClassForms_Unchanged()
        {
            var constant = ParseClean("DEFINE nMax := 10\r\n");
            Assert.Equal("nMax", Assert.IsType<DefineDeclarationSyntax>(constant.Root.Members.Single()).Identifier.Text);

            var window = Parse("DEFINE WINDOW w FROM 1,1 TO 10,10\r\n", FoxOptions, XsParseMode.Ide);
            AssertDefineShape(Assert.IsType<DefineDeclarationSyntax>(window.Root.Members.Single()), "WINDOW", "w FROM 1,1 TO 10,10");

            foreach (var modifier in new[] { "PUBLIC", "SEALED" })
            {
                var lexedAsName = Parse("DEFINE " + modifier + " CLASS Foo AS Custom\r\nENDDEFINE\r\n", FoxOptions, XsParseMode.Ide);
                AssertDefineShape(Assert.IsType<DefineDeclarationSyntax>(lexedAsName.Root.Members[0]), modifier, "CLASS Foo AS Custom");
                Assert.NotEmpty(lexedAsName.GetParseDiagnostics());
            }
            var modifierFirst = Parse("PUBLIC DEFINE CLASS Foo AS Custom\r\nENDDEFINE\r\n", FoxOptions, XsParseMode.Ide);
            Assert.IsType<SkippedEntitySyntax>(modifierFirst.Root.Members[0]);

            foreach (var options in new[] { TestParser.VO, XSharpParseOptions.Default })
            {
                var defines = ParseClean("DEFINE x := 1\r\nDEFINE Class := 2\r\n", options);
                Assert.Equal(new[] { "x", "Class" }, defines.Root.Members.Select(m => Assert.IsType<DefineDeclarationSyntax>(m).Identifier.Text));

                var defineClass = Parse("DEFINE CLASS Foo AS Custom\r\nENDDEFINE\r\n", options, XsParseMode.Ide);
                Assert.IsType<SkippedEntitySyntax>(defineClass.Root.Members[0]);
                Assert.DoesNotContain(defineClass.Root.Members, m => m is FoxClassDeclarationSyntax);
            }
        }

        /// <summary>
        /// The shape of a DEFINE line that is no FoxPro class: the name, a missing ':=' and value (TreeDump.Shape) and the rest of the line as
        /// skipped tokens on the Eos.
        /// </summary>
        private static void AssertDefineShape(DefineDeclarationSyntax define, string name, string skipped)
        {
            Assert.Equal(name, define.Identifier.Text);
            Assert.True(define.AssignToken.IsMissing);
            Assert.Equal("Name", TreeDump.Shape(define.Value));
            Assert.Equal("", define.Value.ToString());          // the missing name expression
            Assert.Equal(XsSyntaxKind.None, define.AsKeyword.Kind());
            var trivia = define.Eos.LeadingTrivia.Single(t => t.Kind() == XsSyntaxKind.SkippedTokensTrivia);
            Assert.Equal(skipped, trivia.ToFullString().Trim());
        }

        /// <summary>FoxPro words are names in a Core file (the lexer gives ID outside FoxPro); the tree is unchanged.</summary>
        [Fact]
        public void CoreDialect_FoxWordsAreNames()
        {
            var src = "FUNCTION F() AS VOID\r\nLOCAL lparameters, enddefine, dimension\r\nRETURN\r\n\r\nMETHOD Do() CLASS Foo\r\nRETURN NIL\r\n";
            var tree = ParseClean(src, XSharpParseOptions.Default);
            Assert.Equal(new[] { XsSyntaxKind.FunctionDeclaration, XsSyntaxKind.MethodDeclaration }, tree.Root.Members.Select(m => m.Kind()));
            var function = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            var local = Assert.IsType<LocalDeclarationStatementSyntax>(function.Body.Statements[0]);
            Assert.Equal("LOCAL lparameters, enddefine, dimension", TreeDump.Shape(local));
            Assert.All(local.Declarators, d => Assert.Equal(XsSyntaxKind.ID, d.Identifier.Kind()));
            var method = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal("Do", method.Identifier.Text);
            Assert.Equal("Foo", method.ClassName.Text);
        }

        /// <summary>Entities after ENDDEFINE are file-level members again; END CLASS types in a FoxPro file stay ordinary types.</summary>
        [Fact]
        public void FoxClass_EndsAtEndDefine()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\nENDDEFINE\r\n\r\nCLASS Bar\r\n    EXPORT x AS INT\r\nEND CLASS\r\n\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n";
            var tree = ParseClean(src);
            Assert.Equal(new[] { XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.ClassDeclaration, XsSyntaxKind.FunctionDeclaration },
                tree.Root.Members.Select(m => m.Kind()));
        }

        /// <summary>
        /// Minimal stop rule: without ENDDEFINE the class ends in front of a top-level-only entity (another
        /// DEFINE CLASS, a _DLL FUNCTION, ...) or at the end of the input. FUNCTION and PROCEDURE lines are FoxPro methods inside the class
        /// as for XsParser (InFoxClass: ParseFoxMethod). Ide mode reports nothing, Compiler mode the missing ENDDEFINE.
        /// </summary>
        [Fact]
        public void FoxClass_MissingEndDefine_MinimalStop()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\n\r\nFUNCTION F() AS INT\r\nRETURN 1\r\n\r\nDEFINE CLASS Bar AS Custom\r\n    nX = 1\r\n";
            var ide = Parse(src, FoxOptions, XsParseMode.Ide);
            Assert.Empty(ide.GetParseDiagnostics());
            Assert.Equal(new[] { XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.FoxClassDeclaration }, ide.Root.Members.Select(m => m.Kind()));
            Assert.Equal(new[] { XsSyntaxKind.FoxField, XsSyntaxKind.FoxMethod }, Assert.IsType<FoxClassDeclarationSyntax>(ide.Root.Members[0]).Members.Select(m => m.Kind()));
            foreach (var cls in ide.Root.Members.OfType<FoxClassDeclarationSyntax>())
            {
                Assert.IsType<FoxFieldSyntax>(cls.Members[0]);
                Assert.Equal(XsSyntaxKind.None, cls.EndKeyword.Kind());
                Assert.Equal(XsSyntaxKind.None, cls.EndEos.Kind());
            }

            var compiler = Parse(src, FoxOptions, XsParseMode.Compiler);
            var classes = compiler.Root.Members.OfType<FoxClassDeclarationSyntax>().ToArray();
            Assert.Equal(2, classes.Length);
            Assert.All(classes, c => Assert.True(c.EndKeyword.IsMissing));
            Assert.All(classes, c => Assert.Equal(XsSyntaxKind.ENDDEFINE, c.EndKeyword.Kind()));
            Assert.Equal(2, compiler.GetParseDiagnostics().Count());
        }

        /// <summary>
        /// XSharp.g4 foxmethod: a method without an end line (its body ends at the next method), with ENDPROC, with END PROCEDURE, with
        /// HELPSTRING and with THIS_ACCESS (the lexer word for THISACCESS); attributes and member modifiers in front. Ide and Compiler
        /// mode agree and report nothing.
        /// </summary>
        [Fact]
        public void FoxMethod_EndForms_HelpString_ThisAccess()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    FUNCTION NoEnd\r\n        RETURN 1\r\n    PROCEDURE WithEndProc(a, b)\r\n        RETURN\r\n    ENDPROC\r\n"
                + "    [Obsolete] PROTECTED PROCEDURE Typed(x AS INT) AS VOID\r\n        x := 2\r\n    END PROCEDURE\r\n"
                + "    FUNCTION Helped() HELPSTRING \"x\"\r\n        RETURN .T.\r\n    ENDFUNC\r\n"
                + "    FUNCTION Value_Access() THIS_ACCESS(cName)\r\n        RETURN 1\r\n    ENDFUNC\r\nENDDEFINE\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, FoxOptions, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var cls = SingleFoxClass(tree);
                Assert.Equal(XsSyntaxKind.ENDDEFINE, cls.EndKeyword.Kind());
                var methods = cls.Members.Select(m => Assert.IsType<FoxMethodSyntax>(m)).ToArray();
                Assert.Equal(new[] { "NoEnd", "WithEndProc", "Typed", "Helped", "Value_Access" }, methods.Select(m => m.Identifier.Text));
                Assert.All(methods, m => Assert.Equal(XsSyntaxKind.FoxMethod, m.Kind()));

                var noEnd = methods[0];
                Assert.Empty(noEnd.AttributeLists);
                Assert.Empty(noEnd.Modifiers);
                Assert.Equal(XsSyntaxKind.FUNCTION, noEnd.Keyword.Kind());
                Assert.Null(noEnd.ParameterList);
                Assert.Single(noEnd.Body.Statements);
                Assert.Equal(XsSyntaxKind.None, noEnd.EndKeyword.Kind());
                Assert.Equal(XsSyntaxKind.None, noEnd.EndKind.Kind());
                Assert.Equal(XsSyntaxKind.None, noEnd.EndEos.Kind());

                var endProc = methods[1];
                Assert.Equal(XsSyntaxKind.PROCEDURE, endProc.Keyword.Kind());
                Assert.Equal(2, endProc.ParameterList!.Parameters.Count);
                Assert.Equal(XsSyntaxKind.ENDPROC, endProc.EndKeyword.Kind());
                Assert.Equal(XsSyntaxKind.None, endProc.EndKind.Kind());
                Assert.Equal(XsSyntaxKind.EOS, endProc.EndEos.Kind());

                var typed = methods[2];
                Assert.Equal("Obsolete", typed.AttributeLists.Single().Attributes.Single().Name.ToString());
                Assert.Equal(XsSyntaxKind.PROTECTED, typed.Modifiers.Single().Kind());
                Assert.Equal(XsSyntaxKind.AS, typed.AsKeyword.Kind());
                Assert.Equal("VOID", typed.ReturnType!.ToString());
                Assert.Equal(XsSyntaxKind.END, typed.EndKeyword.Kind());
                Assert.Equal(XsSyntaxKind.PROCEDURE, typed.EndKind.Kind());
                Assert.Equal(XsSyntaxKind.EOS, typed.EndEos.Kind());

                var helped = methods[3];
                Assert.Equal(XsSyntaxKind.HELPSTRING, helped.HelpStringKeyword.Kind());
                Assert.Equal("\"x\"", helped.HelpText!.ToString());
                Assert.Equal(XsSyntaxKind.None, helped.ThisAccessKeyword.Kind());
                Assert.Equal(XsSyntaxKind.ENDFUNC, helped.EndKeyword.Kind());

                var access = methods[4];
                Assert.Equal(XsSyntaxKind.None, access.HelpStringKeyword.Kind());
                Assert.Null(access.HelpText);
                Assert.Equal(XsSyntaxKind.THISACCESS, access.ThisAccessKeyword.Kind());
                Assert.Equal("THIS_ACCESS", access.ThisAccessKeyword.Text);
                Assert.Equal(XsSyntaxKind.LPAREN, access.ThisAccessOpen.Kind());
                Assert.Equal("cName", access.ThisAccessId.Text);
                Assert.Equal(XsSyntaxKind.RPAREN, access.ThisAccessClose.Kind());
                Assert.Equal(XsSyntaxKind.EOS, access.Eos.Kind());
            }
        }

        /// <summary>XSharp.g4 foximplementsclause and foxaddobjectclause (with foxfieldinitializer), short and full forms.</summary>
        [Fact]
        public void FoxClass_ImplementsAndAddObject()
        {
            var src = "DEFINE CLASS Foo AS Form\r\n    IMPLEMENTS IBar\r\n    IMPLEMENTS IFoo EXCLUDE IN \"lib.dll\"\r\n    ADD OBJECT oLbl AS Label\r\n"
                + "    ADD OBJECT PROTECTED oBtn AS CommandButton NOINIT WITH Caption = \"OK\", Width = 80\r\nENDDEFINE\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, FoxOptions, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var cls = SingleFoxClass(tree);
                Assert.Equal(new[] { XsSyntaxKind.FoxImplements, XsSyntaxKind.FoxImplements, XsSyntaxKind.FoxAddObject, XsSyntaxKind.FoxAddObject },
                    cls.Members.Select(m => m.Kind()));

                var plain = Assert.IsType<FoxImplementsSyntax>(cls.Members[0]);
                Assert.Equal(XsSyntaxKind.IMPLEMENTS, plain.ImplementsKeyword.Kind());
                Assert.Equal("IBar", plain.Type.ToString());
                Assert.Equal(XsSyntaxKind.None, plain.ExcludeKeyword.Kind());
                Assert.Equal(XsSyntaxKind.None, plain.InKeyword.Kind());
                Assert.Null(plain.Library);

                var full = Assert.IsType<FoxImplementsSyntax>(cls.Members[1]);
                Assert.Equal("IFoo", full.Type.ToString());
                Assert.Equal(XsSyntaxKind.EXCLUDE, full.ExcludeKeyword.Kind());
                Assert.Equal(XsSyntaxKind.IN, full.InKeyword.Kind());
                Assert.Equal("\"lib.dll\"", full.Library!.ToString());
                Assert.Equal(XsSyntaxKind.EOS, full.Eos.Kind());

                var label = Assert.IsType<FoxAddObjectSyntax>(cls.Members[2]);
                Assert.Equal(XsSyntaxKind.ADD, label.AddKeyword.Kind());
                Assert.Equal(XsSyntaxKind.OBJECT, label.ObjectKeyword.Kind());
                Assert.Empty(label.Modifiers);
                Assert.Equal("oLbl", label.Identifier.Text);
                Assert.Equal("Label", label.Type.ToString());
                Assert.Equal(XsSyntaxKind.None, label.NoInitKeyword.Kind());
                Assert.Equal(XsSyntaxKind.None, label.WithKeyword.Kind());
                Assert.Empty(label.Initializers);

                var button = Assert.IsType<FoxAddObjectSyntax>(cls.Members[3]);
                Assert.Equal(XsSyntaxKind.PROTECTED, button.Modifiers.Single().Kind());
                Assert.Equal("oBtn", button.Identifier.Text);
                Assert.Equal(XsSyntaxKind.AS, button.AsKeyword.Kind());
                Assert.Equal("CommandButton", button.Type.ToString());
                Assert.Equal(XsSyntaxKind.NOINIT, button.NoInitKeyword.Kind());
                Assert.Equal(XsSyntaxKind.WITH, button.WithKeyword.Kind());
                Assert.Equal(new[] { "Caption", "Width" }, button.Initializers.Select(i => i.Name.ToString()));
                Assert.All(button.Initializers, i => Assert.Equal(XsSyntaxKind.FoxFieldInitializer, i.Kind()));
                Assert.All(button.Initializers, i => Assert.Equal(XsSyntaxKind.EQ, i.Operator.Kind()));
                Assert.Equal(new[] { "\"OK\"", "80" }, button.Initializers.Select(i => i.Value.ToString()));
                Assert.Equal(XsSyntaxKind.EOS, button.Eos.Kind());
            }
        }

        /// <summary>
        /// XSharp.g4 foxclassmember #foxclsctor / #foxclsdtor: the existing constructor and destructor nodes, with their END lines, and
        /// without them (the constructor body ends at DESTRUCTOR, the destructor body at ENDDEFINE).
        /// </summary>
        [Fact]
        public void FoxClass_ConstructorDestructor()
        {
            var src = "DEFINE CLASS Life AS Custom\r\n    nValue = 0\r\n    CONSTRUCTOR(a)\r\n        This.nValue = a\r\n    END CONSTRUCTOR\r\n"
                + "    DESTRUCTOR\r\n        This.nValue = 0\r\n    END DESTRUCTOR\r\nENDDEFINE\r\n"
                + "DEFINE CLASS Short AS Custom\r\n    CONSTRUCTOR()\r\n        This.nValue = 1\r\n    DESTRUCTOR()\r\n        This.nValue = 2\r\nENDDEFINE\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                var tree = Parse(src, FoxOptions, mode);
                Assert.Empty(tree.GetParseDiagnostics());
                var classes = tree.Root.Members.Select(m => Assert.IsType<FoxClassDeclarationSyntax>(m)).ToArray();
                Assert.Equal(2, classes.Length);
                Assert.Equal(new[] { XsSyntaxKind.FoxField, XsSyntaxKind.ConstructorDeclaration, XsSyntaxKind.DestructorDeclaration },
                    classes[0].Members.Select(m => m.Kind()));
                var ctor = Assert.IsType<ConstructorDeclarationSyntax>(classes[0].Members[1]);
                Assert.Single(ctor.ParameterList!.Parameters);
                Assert.Single(ctor.Body.Statements);
                Assert.NotNull(ctor.End);
                var dtor = Assert.IsType<DestructorDeclarationSyntax>(classes[0].Members[2]);
                Assert.Single(dtor.Body.Statements);
                Assert.NotNull(dtor.End);

                Assert.Equal(new[] { XsSyntaxKind.ConstructorDeclaration, XsSyntaxKind.DestructorDeclaration }, classes[1].Members.Select(m => m.Kind()));
                Assert.All(classes[1].Members, m => Assert.Null(m is ConstructorDeclarationSyntax c ? c.End : ((DestructorDeclarationSyntax)m).End));
                Assert.Single(Assert.IsType<ConstructorDeclarationSyntax>(classes[1].Members[0]).Body.Statements);
                Assert.Single(Assert.IsType<DestructorDeclarationSyntax>(classes[1].Members[1]).Body.Statements);
                Assert.All(classes, c => Assert.Equal(XsSyntaxKind.ENDDEFINE, c.EndKeyword.Kind()));
            }
        }

        /// <summary>
        /// The member boundary: at class level name = expr is a field (foxfield); inside a method body the same line is a
        /// statement, and so are FIELD name (fielddecl), DIMENSION (foxdimvardecl) and PRIVATE name with the memvar option (foxmemvardecl).
        /// A modifier-led field line, ADD OBJECT, IMPLEMENTS, the next method and ENDDEFINE end the body.
        /// </summary>
        [Fact]
        public void FoxClass_FieldLineVsBodyStatement()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\n    PROCEDURE Bump\r\n        nCount = 5\r\n        FIELD fx\r\n        PRIVATE pv\r\n"
                + "    PROTECTED nHidden = 1\r\n    nAfter = 2\r\n    PROCEDURE Two\r\n        nCount = 6\r\n    ADD OBJECT oLbl AS Label\r\n"
                + "    PROCEDURE Three\r\n        nCount = 7\r\n    IMPLEMENTS IFoo\r\n    PROCEDURE Last\r\n        nCount = 8\r\nENDDEFINE\r\n";
            var cls = SingleFoxClass(ParseClean(src));
            Assert.Equal(new[] { XsSyntaxKind.FoxField, XsSyntaxKind.FoxMethod, XsSyntaxKind.FoxField, XsSyntaxKind.FoxField, XsSyntaxKind.FoxMethod,
                XsSyntaxKind.FoxAddObject, XsSyntaxKind.FoxMethod, XsSyntaxKind.FoxImplements, XsSyntaxKind.FoxMethod }, cls.Members.Select(m => m.Kind()));
            var bump = Assert.IsType<FoxMethodSyntax>(cls.Members[1]);
            Assert.Equal(3, bump.Body.Statements.Count);
            Assert.IsType<ExpressionStatementSyntax>(bump.Body.Statements[0]);
            Assert.IsType<FieldStatementSyntax>(bump.Body.Statements[1]);
            Assert.IsType<FoxMemvarDeclarationStatementSyntax>(bump.Body.Statements[2]);     // the FoxPro memvar statement
            Assert.Equal("nHidden", Assert.IsType<FoxFieldSyntax>(cls.Members[2]).Initializer.Name.ToString());
            Assert.Equal("nAfter", Assert.IsType<FoxFieldSyntax>(cls.Members[3]).Initializer.Name.ToString());
            foreach (int i in new[] { 4, 6, 8 })
            {
                Assert.IsType<ExpressionStatementSyntax>(Assert.IsType<FoxMethodSyntax>(cls.Members[i]).Body.Statements.Single());
            }
            Assert.Equal(XsSyntaxKind.ENDDEFINE, cls.EndKeyword.Kind());

            // a DIMENSION line inside a body is a statement (XSharp.g4 foxdimvardecl), at class level a member (foxpemcomattrib)
            var dim = SingleFoxClass(Parse("DEFINE CLASS Foo AS Custom\r\n    PROCEDURE P\r\n        DIMENSION aRows[10]\r\n    DIMENSION aCols[2]\r\nENDDEFINE\r\n",
                FoxOptions, XsParseMode.Ide));
            Assert.Equal(new[] { XsSyntaxKind.FoxMethod }, dim.Members.Select(m => m.Kind()));
            Assert.Equal(2, Assert.IsType<FoxMethodSyntax>(dim.Members[0]).Body.Statements.Count);
            Assert.Equal(XsSyntaxKind.ENDDEFINE, dim.EndKeyword.Kind());

            // Following ANTLR: a line without modifiers that no statement takes ends the body and is the member (foxclassvars,
            // foxfield): a type clause, or FIELD with an assignment; a plain FIELD a, b IN alias stays the fielddecl statement
            var memberOnly = new (string Line, XsSyntaxKind Kind)[]
            {
                ("cTyped AS STRING", XsSyntaxKind.FoxClassVars), ("cA, cB AS INT", XsSyntaxKind.FoxClassVars),
                ("FIELD fTyped AS INT", XsSyntaxKind.FoxClassVars), ("FIELD fInit = 1", XsSyntaxKind.FoxField),
                ("nInit = 1 AS INT", XsSyntaxKind.FoxField),
            };
            foreach (var (line, kind) in memberOnly)
            {
                var typed = SingleFoxClass(ParseClean("DEFINE CLASS Foo AS Custom\r\n    PROCEDURE P\r\n        nCount = 1\r\n        " + line
                    + "\r\nENDDEFINE\r\n"));
                Assert.Equal(new[] { XsSyntaxKind.FoxMethod, kind }, typed.Members.Select(m => m.Kind()));
                Assert.Single(Assert.IsType<FoxMethodSyntax>(typed.Members[0]).Body.Statements);
            }
            var fieldStatement = SingleFoxClass(ParseClean("DEFINE CLASS Foo AS Custom\r\n    PROCEDURE P\r\n        FIELD fa, fb IN cur\r\nENDDEFINE\r\n"));
            Assert.IsType<FieldStatementSyntax>(Assert.IsType<FoxMethodSyntax>(fieldStatement.Members.Single()).Body.Statements.Single());
        }

        /// <summary>
        /// A line that is no FoxPro member (a skipped member) ends at the next member line and in front of ENDDEFINE: it no longer swallows
        /// the end of the class.
        /// </summary>
        [Fact]
        public void FoxClass_SkippedMember_EndsAtMemberLines()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    x y z\r\n    nCount = 0\r\n    x y z\r\n    PROCEDURE P\r\n    x y z\r\nENDDEFINE\r\n";
            var cls = SingleFoxClass(Parse(src, FoxOptions, XsParseMode.Ide));
            Assert.Equal(new[] { XsSyntaxKind.SkippedEntity, XsSyntaxKind.FoxField, XsSyntaxKind.SkippedEntity, XsSyntaxKind.FoxMethod },
                cls.Members.Select(m => m.Kind()));
            Assert.Equal(XsSyntaxKind.ENDDEFINE, cls.EndKeyword.Kind());

            var swallowed = SingleFoxClass(Parse("DEFINE CLASS Foo AS Custom\r\n    x y z\r\nEND DEFINE\r\n", FoxOptions, XsParseMode.Ide));
            Assert.Equal(XsSyntaxKind.SkippedEntity, swallowed.Members.Single().Kind());
            Assert.Equal(XsSyntaxKind.DEFINE, swallowed.EndDefineKeyword.Kind());
        }

        /// <summary>
        /// Stop rule: a class without ENDDEFINE keeps its members and a following file-level PROCEDURE (a FoxPro
        /// method, as for XsParser) and ends in front of the next DEFINE CLASS. Ide mode reports nothing, Compiler mode the missing
        /// ENDDEFINE of the first class only.
        /// </summary>
        [Fact]
        public void FoxClass_MissingEndDefine_EndsAtNextEntity()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\n    PROCEDURE Init\r\n        RETURN\r\n\r\n" +
                "PROCEDURE Helper\r\n    RETURN\r\n\r\nDEFINE CLASS Bar AS Custom\r\n    nX = 1\r\nENDDEFINE\r\n";
            var ide = Parse(src, FoxOptions, XsParseMode.Ide);
            Assert.Empty(ide.GetParseDiagnostics());
            Assert.Equal(new[] { XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.FoxClassDeclaration }, ide.Root.Members.Select(m => m.Kind()));
            var foo = Assert.IsType<FoxClassDeclarationSyntax>(ide.Root.Members[0]);
            Assert.Equal(new[] { XsSyntaxKind.FoxField, XsSyntaxKind.FoxMethod, XsSyntaxKind.FoxMethod }, foo.Members.Select(m => m.Kind()));
            Assert.Equal("Helper", ((FoxMethodSyntax)foo.Members[2]).Identifier.Text);
            Assert.Equal(XsSyntaxKind.None, foo.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.ENDDEFINE, ((FoxClassDeclarationSyntax)ide.Root.Members[1]).EndKeyword.Kind());

            var compiler = Parse(src, FoxOptions, XsParseMode.Compiler);
            var classes = compiler.Root.Members.OfType<FoxClassDeclarationSyntax>().ToArray();
            Assert.Equal(2, classes.Length);
            Assert.True(classes[0].EndKeyword.IsMissing);
            Assert.Equal(XsSyntaxKind.ENDDEFINE, classes[0].EndKeyword.Kind());
            Assert.False(classes[1].EndKeyword.IsMissing);
            Assert.Single(compiler.GetParseDiagnostics());
        }

        /// <summary>Stop rule: a class without ENDDEFINE runs to the end of the input; Compiler mode reports the missing ENDDEFINE, Ide mode nothing.</summary>
        [Fact]
        public void FoxClass_MissingEndDefine_AtEof()
        {
            var src = "DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\n    PROCEDURE Init\r\n        RETURN\r\n";
            var ide = SingleFoxClass(Parse(src, FoxOptions, XsParseMode.Ide));
            Assert.Equal(new[] { XsSyntaxKind.FoxField, XsSyntaxKind.FoxMethod }, ide.Members.Select(m => m.Kind()));
            Assert.Equal(XsSyntaxKind.None, ide.EndKeyword.Kind());
            Assert.Equal(XsSyntaxKind.None, ide.EndEos.Kind());
            Assert.Empty(Parse(src, FoxOptions, XsParseMode.Ide).GetParseDiagnostics());

            var tree = Parse(src, FoxOptions, XsParseMode.Compiler);
            var compiler = SingleFoxClass(tree);
            Assert.True(compiler.EndKeyword.IsMissing);
            Assert.Equal(XsSyntaxKind.ENDDEFINE, compiler.EndKeyword.Kind());
            Assert.Single(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// Stop rule, the rest: without ENDDEFINE the class ends in front of a type keyword line (as an XBase++ class
        /// without ENDCLASS) and of a top-level-only entity other than a method (GLOBAL); with its ENDDEFINE a type keyword line is a
        /// nested type (decided by the nested-type scan, which knows FoxPro classes now). ENDDEFINE ends a nested type without END line
        /// and every body (it closes the FoxPro class), and a stray END FUNCTION / END PROCEDURE is a skipped member that does not end the
        /// class (as ENDFUNC and ENDPROC), so the scan can read every method end line alike.
        /// </summary>
        [Fact]
        public void FoxClass_MissingEndDefine_TypeKeywordAndOtherStops()
        {
            var endless = ParseClean("DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\nCLASS Bar\r\nEND CLASS\r\n");
            Assert.Equal(new[] { XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.ClassDeclaration }, endless.Root.Members.Select(m => m.Kind()));

            var closed = SingleFoxClass(ParseClean("DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\nCLASS Bar\r\nEND CLASS\r\nENDDEFINE\r\n"));
            Assert.Equal(new[] { XsSyntaxKind.FoxField, XsSyntaxKind.ClassDeclaration }, closed.Members.Select(m => m.Kind()));
            Assert.Equal(XsSyntaxKind.ENDDEFINE, closed.EndKeyword.Kind());

            var global = Parse("DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\nGLOBAL g AS INT\r\n", FoxOptions, XsParseMode.Ide);
            Assert.Equal(new[] { XsSyntaxKind.FoxClassDeclaration, XsSyntaxKind.GlobalDeclaration }, global.Root.Members.Select(m => m.Kind()));

            var nested = SingleFoxClass(Parse("DEFINE CLASS Foo AS Custom\r\nCLASS Bar\r\n    EXPORT x AS INT\r\n    METHOD M() AS VOID\r\n        RETURN\r\nENDDEFINE\r\n",
                FoxOptions, XsParseMode.Ide));
            var bar = Assert.IsType<TypeDeclarationSyntax>(nested.Members.Single());
            Assert.Equal(2, bar.Members.Count);
            Assert.Equal(XsSyntaxKind.ENDDEFINE, nested.EndKeyword.Kind());

            var stray = SingleFoxClass(Parse("DEFINE CLASS Foo AS Custom\r\n    nCount = 0\r\nEND FUNCTION\r\n    nX = 1\r\nENDDEFINE\r\n", FoxOptions, XsParseMode.Ide));
            Assert.Equal(new[] { XsSyntaxKind.FoxField, XsSyntaxKind.SkippedEntity, XsSyntaxKind.FoxField }, stray.Members.Select(m => m.Kind()));
            Assert.Equal(XsSyntaxKind.ENDDEFINE, stray.EndKeyword.Kind());
        }

        [Fact]
        public void FoxClass_TruncatedInputs_Terminate()
        {
            string[] samples =
            {
                "DEFINE", "DEFINE CLASS", "DEFINE PUBLIC CLASS", "DEFINE CLASS Foo AS", "DEFINE CLASS Foo OF", "DEFINE CLASS N.", "DEFINE CLASS Foo<",
                "DEFINE CLASS Foo WHERE", "DEFINE CLASS Foo AS Bar OF x OLEPUBLIC y\r\nENDDEFINE", "DEFINE CLASS Foo\r\nEND", "DEFINE CLASS Foo\r\nEND DEFINE x",
                "DEFINE CLASS Foo\r\nHIDDEN", "DEFINE CLASS Foo\r\nHIDDEN a,", "DEFINE CLASS Foo\r\na AS", "DEFINE CLASS Foo\r\nFIELD", "DEFINE CLASS Foo\r\na =",
                "DEFINE CLASS Foo\r\na.b =", "DEFINE CLASS Foo\r\nPROTECTED FIELD a = 1 AS", "DEFINE CLASS Foo\r\nDIMENSION", "DEFINE CLASS Foo\r\nDIMENSION a[",
                "DEFINE CLASS Foo\r\nDIMENSION a(1,", "DEFINE CLASS Foo\r\nDIMENSION a(1, 2, 3)\r\nENDDEFINE", "DEFINE CLASS Foo\r\na[1] =", "DEFINE CLASS Foo\r\na[1",
                "DEFINE CLASS Foo\r\n[A]", "DEFINE CLASS Foo\r\n[A] a = 1\r\nENDDEFINE", "DEFINE CLASS Foo\r\nx y z\r\nENDDEFINE", "DEFINE CLASS Foo\r\nENDDEFINE x\r\n",
                "DEFINE CLASS Foo\r\nFUNCTION", "DEFINE CLASS Foo\r\nPROTECTED PROCEDURE p(", "DEFINE CLASS Foo\r\nFUNCTION f HELPSTRING",
                "DEFINE CLASS Foo\r\nFUNCTION f THIS_ACCESS", "DEFINE CLASS Foo\r\nFUNCTION f THIS_ACCESS(", "DEFINE CLASS Foo\r\nFUNCTION f THIS_ACCESS(x",
                "DEFINE CLASS Foo\r\nFUNCTION f\r\nRETURN 1\r\nEND", "DEFINE CLASS Foo\r\nFUNCTION f\r\nEND FUNCTION x\r\nENDDEFINE",
                "DEFINE CLASS Foo\r\nFUNCTION f\r\nIF .T.\r\nENDDEFINE", "DEFINE CLASS Foo\r\nENDFUNC\r\nEND PROCEDURE\r\nENDDEFINE", "DEFINE CLASS Foo\r\nIMPLEMENTS",
                "DEFINE CLASS Foo\r\nIMPLEMENTS I EXCLUDE IN", "DEFINE CLASS Foo\r\n[A] IMPLEMENTS I\r\nENDDEFINE", "DEFINE CLASS Foo\r\nADD OBJECT",
                "DEFINE CLASS Foo\r\nADD OBJECT o", "DEFINE CLASS Foo\r\nADD OBJECT o AS", "DEFINE CLASS Foo\r\nADD OBJECT o AS T NOINIT WITH",
                "DEFINE CLASS Foo\r\nADD OBJECT o AS T WITH a =", "DEFINE CLASS Foo\r\nADD OBJECT o AS T WITH a = 1,", "DEFINE CLASS Foo\r\nADD OBJECT o AS T WITH a.b",
                "DEFINE CLASS Foo\r\nCONSTRUCTOR\r\nDESTRUCTOR\r\n", "DEFINE CLASS Foo\r\nPROCEDURE p\r\nx y z\r\nEND DEFINE",
            };
            foreach (var src in samples)
            {
                Parse(src, FoxOptions, XsParseMode.Ide);        // round trip checked by Parse
                Parse(src, FoxOptions, XsParseMode.Compiler);
            }
        }
    }
}
