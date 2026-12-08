//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>Entity level parsing (XsLanguageParser.Declarations.cs) through <see cref="XsSyntaxTree.ParseText"/>.</summary>
    public class ParserDeclarationTests : IClassFixture<UnsupportedConstructsFixture>
    {
        private readonly UnsupportedConstructsFixture _stats;

        public ParserDeclarationTests(UnsupportedConstructsFixture stats)
        {
            _stats = stats;
        }

        internal static XsSyntaxTree Parse(string src, XSharpParseOptions? options = null, XsParseMode mode = XsParseMode.Ide)
        {
            var tree = XsSyntaxTree.ParseText(SourceText.From(src), options ?? XSharpParseOptions.Default, mode);
            Assert.Equal(src, tree.Root.ToFullString());
            return tree;
        }

        /// <summary>
        /// C910, issue #1485: the compiler stops at a DOS end-of-file marker (Ctrl-Z) and ignores the rest without
        /// an error; the tail is kept as skipped text on the end-of-file token (lossless) but reports no diagnostic.
        /// </summary>
        [Fact]
        public void Parse_DosEndOfFileMarker_NoDiagnostic()
        {
            var src = "FUNCTION Start() AS VOID\r\n? 123\r\nRETURN\r\n\u001a\r\n";
            var tree = Parse(src);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Empty(tree.GetParseDiagnostics());
            var broken = Parse("FUNCTION Start() AS VOID\r\nRETURN )\r\n\u001a\r\n");
            Assert.NotEmpty(broken.GetParseDiagnostics());   // a real error in front of the marker is still reported
        }

        [Fact]
        public void Parse_ClassWithMembers()
        {
            var src = "CLASS Foo INHERIT Bar\r\nMETHOD M(a AS INT) AS VOID\r\nPROPERTY P AS STRING AUTO\r\nCONSTRUCTOR()\r\nEND CLASS\r\n";
            var tree = Parse(src);
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal("Foo", cls.Identifier.Text);
            Assert.Equal("Id(Bar)", TreeDump.Shape(cls.BaseTypes.Single()));
            Assert.Equal(3, cls.Members.Count);
            var method = Assert.IsType<MethodDeclarationSyntax>(cls.Members[0]);
            Assert.Equal(XsSyntaxKind.MethodDeclaration, method.Kind());
            Assert.Equal("M", method.Identifier.Text);
            var parameter = method.ParameterList!.Parameters.Single();
            Assert.Equal("a", parameter.Identifier.Text);
            Assert.Equal("INT", TreeDump.Shape(parameter.Type));
            Assert.Equal("VOID", TreeDump.Shape(method.ReturnType));
            var property = Assert.IsType<PropertyDeclarationSyntax>(cls.Members[1]);
            Assert.Equal("P", property.Identifier.Text);
            Assert.Equal(XsSyntaxKind.AUTO, property.AutoKeyword.Kind());
            Assert.Empty(property.LineAccessors);
            Assert.Empty(property.Accessors);
            Assert.Null(property.End);
            Assert.Equal(XsSyntaxKind.ConstructorDeclaration, cls.Members[2].Kind());
            Assert.NotNull(cls.End);
            Assert.False(cls.End!.EndKeyword.IsMissing);
            Assert.Equal(src, tree.Root.ToFullString());
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Parse_VoAbbreviations_ProduceEntities()
        {
            var func = Parse("FUNC Foo() AS INT\r\nRETU 1\r\n", TestParser.VO);
            var function = Assert.IsType<FunctionDeclarationSyntax>(func.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.FunctionDeclaration, function.Kind());
            Assert.Equal("Foo", function.Identifier.Text);
            Assert.IsType<ReturnStatementSyntax>(function.Body.Statements.Single());
            Assert.Empty(func.GetParseDiagnostics());

            var cls = Parse("CLASS Foo\r\nEXPORT class AS INT\r\n", TestParser.VO);
            var classDecl = Assert.IsType<TypeDeclarationSyntax>(cls.Root.Members.Single());
            var field = Assert.IsType<FieldDeclarationSyntax>(classDecl.Members.Single());
            Assert.Equal(XsSyntaxKind.EXPORT, field.Modifiers.Single().Kind());
            var declarator = field.Declarators.Single();
            Assert.Equal("class", declarator.Identifier.Text);
            Assert.Equal("INT", TreeDump.Shape(declarator.Type));
        }

        [Fact]
        public void Parse_VoAccessAssign_SeparateMethods()
        {
            var src = "ACCESS Name CLASS Foo\r\nRETURN 1\r\nASSIGN Name(v) CLASS Foo\r\nRETURN\r\n";
            var tree = Parse(src, TestParser.VO);
            Assert.Equal(2, tree.Root.Members.Count);
            var access = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members[0]);
            var assign = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal(XsSyntaxKind.AccessDeclaration, access.Kind());
            Assert.Equal(XsSyntaxKind.AssignDeclaration, assign.Kind());
            Assert.Equal("Name", access.Identifier.Text);
            Assert.Equal("Name", assign.Identifier.Text);
            Assert.Null(access.ParameterList);
            Assert.Equal("v", assign.ParameterList!.Parameters.Single().Identifier.Text);
            Assert.Equal("Foo", access.ClassName.Text);
            Assert.Equal("Foo", assign.ClassName.Text);
            Assert.Single(access.Body.Statements);
            Assert.Single(assign.Body.Statements);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Parse_FunctionsAndProcedures_WithModifiersAndEnd()
        {
            var src = "STATIC FUNCTION A(x := 1 AS INT, y REF STRING) AS LOGIC STRICT\r\n  LOCAL n AS INT\r\n  RETURN TRUE\r\nEND FUNCTION\r\n" +
                      "PROCEDURE B\r\n  ? 1\r\nEND PROCEDURE\r\nFUNCTION C() CLIPPER\r\nRETURN NIL\r\n";
            var tree = Parse(src);
            Assert.Equal(3, tree.Root.Members.Count);
            var a = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(XsSyntaxKind.STATIC, a.Modifiers.Single().Kind());
            Assert.Equal(2, a.ParameterList!.Parameters.Count);
            Assert.Equal("Literal", TreeDump.Shape(a.ParameterList.Parameters[0].DefaultValue));
            Assert.Equal(XsSyntaxKind.REF, a.ParameterList.Parameters[1].AsKeyword.Kind());
            Assert.Equal(XsSyntaxKind.STRICT, a.CallingConvention.Kind());
            Assert.Equal(2, a.Body.Statements.Count);
            Assert.Equal(XsSyntaxKind.FUNCTION, a.End!.TrailingToken.Kind());
            var b = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal(XsSyntaxKind.ProcedureDeclaration, b.Kind());
            Assert.Null(b.ParameterList);
            Assert.Equal(XsSyntaxKind.PROCEDURE, b.End!.TrailingToken.Kind());
            var c = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[2]);
            Assert.Equal(XsSyntaxKind.CLIPPER, c.CallingConvention.Kind());
            Assert.Null(c.End);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Parse_CoreClass_ModifiersFieldsPropertiesEndMethod()
        {
            var src = "PUBLIC CLASS Foo\r\n" +
                      "   PROTECT b, c AS INT\r\n" +
                      "   PRIVATE _name AS STRING\r\n" +
                      "   PRIVATE METHOD X() AS VOID\r\n" +
                      "      IF b > 0\r\n" +
                      "         c := 1\r\n" +
                      "      ENDIF\r\n" +
                      "   END METHOD\r\n" +
                      "   PROPERTY Name AS STRING GET _name SET _name := value\r\n" +
                      "   STATIC METHOD Y() AS INT\r\n" +
                      "      RETURN 1\r\n" +
                      "END CLASS\r\n";
            var tree = Parse(src);
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(XsSyntaxKind.PUBLIC, cls.Modifiers.Single().Kind());
            Assert.Equal(5, cls.Members.Count);
            var fields = Assert.IsType<FieldDeclarationSyntax>(cls.Members[0]);
            Assert.Equal(2, fields.Declarators.Count);
            Assert.IsType<FieldDeclarationSyntax>(cls.Members[1]);
            var x = Assert.IsType<MethodDeclarationSyntax>(cls.Members[2]);
            Assert.Equal(XsSyntaxKind.PRIVATE, x.Modifiers.Single().Kind());
            Assert.IsType<IfStatementSyntax>(x.Body.Statements.Single());
            Assert.Equal(XsSyntaxKind.METHOD, x.End!.TrailingToken.Kind());
            var p = Assert.IsType<PropertyDeclarationSyntax>(cls.Members[3]);
            Assert.Equal(new[] { XsSyntaxKind.GetAccessorDeclaration, XsSyntaxKind.SetAccessorDeclaration }, p.LineAccessors.Select(a => a.Kind()));
            Assert.Equal("Name", TreeDump.Shape(p.LineAccessors[0].Expressions.Single()));
            Assert.Equal("Assignment[Name, Name]", TreeDump.Shape(p.LineAccessors[1].Expressions.Single()));
            Assert.Empty(p.Accessors);
            var y = Assert.IsType<MethodDeclarationSyntax>(cls.Members[4]);
            Assert.Single(y.Body.Statements);
            Assert.Null(y.End);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Parse_VoClassAndMethodsWithClassClause()
        {
            var src = "CLASS Foo INHERIT Bar\r\n  EXPORT a\r\n  INSTANCE b AS INT\r\n  HIDDEN c\r\nEND CLASS\r\n" +
                      "METHOD Init(x) CLASS Foo\r\n  SUPER:Init()\r\n  RETURN SELF\r\n" +
                      "CONSTRUCTOR(x) CLASS Foo\r\n  RETURN\r\n";
            var tree = Parse(src, TestParser.VO);
            Assert.Equal(3, tree.Root.Members.Count);
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal(3, cls.Members.Count);
            Assert.All(cls.Members, m => Assert.IsType<FieldDeclarationSyntax>(m));
            var init = Assert.IsType<MethodDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal("Foo", init.ClassName.Text);
            Assert.Equal(2, init.Body.Statements.Count);
            var ctor = Assert.IsType<ConstructorDeclarationSyntax>(tree.Root.Members[2]);
            Assert.Equal("Foo", ctor.ClassName.Text);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void Parse_UnsupportedEntities_AreSkippedPerLine()
        {
            // DEFINE and GLOBAL are parsed (ParserVoEntityTests); INTERNAL name at file level and the FoxPro
            // DEFINE CLASS stay skipped entities
            var src = "INTERNAL x AS INT\r\nINTERNAL y AS INT\r\nDEFINE CLASS Foo AS Custom\r\nFUNCTION F() AS INT\r\nRETURN x\r\n";
            var tree = Parse(src);
            Assert.Equal(4, tree.Root.Members.Count);
            Assert.All(tree.Root.Members.Take(3), m => Assert.IsType<SkippedEntitySyntax>(m));
            Assert.Equal("INTERNAL x AS INT\r\n", tree.Root.Members[0].ToFullString());
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[3]);
            Assert.Equal(3, tree.GetParseDiagnostics().Length);
        }

        [Fact]
        public void Parse_MultiLineProperty_IsOnePropertyMember()
        {
            var src = "CLASS Foo\r\n  PROPERTY P AS INT\r\n    GET\r\n      RETURN 1\r\n    END GET\r\n  END PROPERTY\r\n  METHOD M() AS VOID\r\nEND CLASS\r\n";
            var tree = Parse(src);
            var cls = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Equal(2, cls.Members.Count);
            var property = Assert.IsType<PropertyDeclarationSyntax>(cls.Members[0]);
            Assert.EndsWith("END PROPERTY\r\n", property.ToFullString());
            Assert.Empty(property.LineAccessors);
            Assert.Single(property.Accessors);
            Assert.IsType<MethodDeclarationSyntax>(cls.Members[1]);
            Assert.False(cls.End!.EndKeyword.IsMissing);
            Assert.Empty(tree.GetParseDiagnostics());
        }

        /// <summary>
        /// A continued attribute ([A];, the ';' is trivia) is an attribute list of the entity; an attribute line of its own
        /// (XSharp.g4 has no rule attributes eos) stays skipped-tokens trivia on the entity (one diagnostic).
        /// </summary>
        [Fact]
        public void Parse_Attributes_ContinuedIsList_OwnLineIsSkippedTrivia()
        {
            var src = "[Serializable];\r\nCLASS X\r\nEND CLASS\r\n[Foo]\r\nFUNCTION B\r\n";
            var tree = Parse(src);
            Assert.Equal(2, tree.Root.Members.Count);
            var x = Assert.IsType<TypeDeclarationSyntax>(tree.Root.Members[0]);
            Assert.Equal("[Serializable]", TreeDump.Shape(x.AttributeLists.Single()));
            var b = Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members[1]);
            Assert.Equal("B", b.Identifier.Text);
            Assert.Empty(b.AttributeLists);
            Assert.Equal(src.IndexOf("[Foo]", StringComparison.Ordinal), tree.GetParseDiagnostics().Single().Location.SourceSpan.Start);
        }

        [Fact]
        public void Parse_BlankLinesAndComments_AtTopLevel_NoDiagnostics()
        {
            var src = "\r\n\r\n// comment\r\n\r\nFUNCTION A()\r\n\r\n\r\nRETURN 1\r\n\r\n\r\n";
            var tree = Parse(src);
            Assert.IsType<FunctionDeclarationSyntax>(tree.Root.Members.Single());
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void ParseText_EmptyAndWhitespace()
        {
            Assert.Empty(Parse("").Root.Members);
            Assert.Empty(Parse("  \r\n// x\r\n").Root.Members);
        }

        [Fact]
        public void ParseText_QuestionMark_IsQoutInBothModes()
        {
            var src = "FUNCTION F()\r\n? a, b\r\n?? c\r\n";
            var ide = Parse(src);
            var ideBody = ((FunctionDeclarationSyntax)ide.Root.Members.Single()).Body.Statements;
            Assert.All(ideBody, s => Assert.IsType<QoutStatementSyntax>(s));
            Assert.Empty(ide.GetParseDiagnostics());

            var compiler = Parse(src, mode: XsParseMode.Compiler);
            var body = ((FunctionDeclarationSyntax)compiler.Root.Members.Single()).Body.Statements;
            var q = Assert.IsType<QoutStatementSyntax>(body[0]);
            Assert.Equal(2, q.Expressions.Count);
            var qq = Assert.IsType<QoutStatementSyntax>(body[1]);
            Assert.Equal(XsSyntaxKind.QQMARK, qq.QuestionToken.Kind());
            Assert.Empty(compiler.GetParseDiagnostics());
        }

        [Fact]
        public void ParseText_NonStatementToken_IsUdcInIde_SkippedWithDiagnosticInCompilerMode()
        {
            var src = "FUNCTION F()\r\n) x\r\nRETURN 1\r\n";
            var ide = Parse(src);
            var ideBody = ((FunctionDeclarationSyntax)ide.Root.Members.Single()).Body.Statements;
            Assert.IsType<UdcStatementSyntax>(ideBody[0]);
            // No rule word accounts for the line, the Ide mode "unknown command" XS9002 on its first token
            var unknown = Assert.Single(ide.GetParseDiagnostics());
            Assert.Equal(9002, unknown.Code);
            Assert.Equal(src.IndexOf(") x", StringComparison.Ordinal), unknown.Location.SourceSpan.Start);

            var compiler = Parse(src, mode: XsParseMode.Compiler);
            var body = ((FunctionDeclarationSyntax)compiler.Root.Members.Single()).Body.Statements;
            Assert.Equal(2, body.Count);
            Assert.IsNotType<UdcStatementSyntax>(body[0]);
            Assert.IsType<ReturnStatementSyntax>(body[1]);
            var diagnostic = compiler.GetParseDiagnostics().Single(d => d.Code == 1073);
            Assert.Equal(src.IndexOf(") x", StringComparison.Ordinal), diagnostic.Location.SourceSpan.Start);
        }

        [Fact]
        public void Parse_PseudoConstants_AreLiterals()
        {
            var tree = Parse("FUNCTION F()\r\nError(__FUNCTION__, __LINE__)\r\nRETURN __ENTITY__\r\n");
            var body = ((FunctionDeclarationSyntax)tree.Root.Members.Single()).Body.Statements;
            Assert.Equal("Invocation[Name, Args(2)]", TreeDump.Shape(((ExpressionStatementSyntax)body[0]).Expressions.Single()));
            Assert.Equal("Literal", TreeDump.Shape(((ReturnStatementSyntax)body[1]).Expression));
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Theory, MemberData(nameof(Corpus.AllFiles), MemberType = typeof(Corpus))]
        public void Parse_CorpusFile_RoundTrips(string path)
        {
            var text = File.ReadAllText(Corpus.ToAbsolute(path));
            var tree = XsSyntaxTree.ParseText(SourceText.From(text), Corpus.OptionsFor(path));
            Assert.Equal(text, tree.Root.ToFullString());
            _stats.Record(path, tree);
        }
    }
}
