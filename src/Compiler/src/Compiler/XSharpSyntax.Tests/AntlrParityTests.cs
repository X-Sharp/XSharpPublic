//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// Valid code that the corpus does not contain: both parsers accept it, the bridged tree equals ANTLR's, the transformed trees and
    /// their diagnostics are the same, and every fact of a side object equals its context's.
    /// </summary>
    [Collection(nameof(CompilerLexerEnvironmentCollection))]
    public class AntlrParityTests
    {
        /// <summary>Checks <paramref name="source"/> in both parsers; returns the bridged tree.</summary>
        private static XSharpParserRuleContext AssertSameAsAntlr(string source, string dialect, params string[] options)
        {
            var where = dialect + ": " + source;
            var fe = FrontEnd.Run(source, "parity.prg", LexParity.OptionsFor(dialect, options, noStdDef: false));
            Assert.False(fe.AntlrError, "ANTLR rejects " + where);
            Assert.False(fe.NewError, "the new parser rejects " + where + "\n" + string.Join("\n", fe.NewTree!.GetParseDiagnostics()));
            var bridged = CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out var reason, out _);
            Assert.True(bridged != null, where + ": " + reason);
            Assert.True(CompilerBridge.Verify(fe.AntlrTree!, bridged!) is not { } difference, where + ": " + CompilerBridge.Verify(fe.AntlrTree!, bridged!));
            foreach (var xsnode in XsFactsCheck.SideObjects(bridged!))
            {
                Assert.True(XsFactsCheck.Compare(xsnode) is not { } fact, where + ": " + xsnode.Context.GetType().Name + ": " + XsFactsCheck.Compare(xsnode));
            }
            Assert.Equal(Transformed(source, dialect, "antlr", options), Transformed(source, dialect, "xs", options));
            return bridged!;
        }

        /// <summary>The transformed tree (normalized text) and its diagnostics.</summary>
        private static string Transformed(string source, string dialect, string parserMode, string[] options)
        {
            var values = options.Concat(new[] { "parser:" + parserMode, "lexer:" + (parserMode == "antlr" ? "antlr" : "native") });
            if (dialect != "Core")
            {
                values = values.Concat(new[] { "r:XSharp.Core.dll", "r:XSharp.RT.dll" });
            }
            var tree = SyntaxFactory.ParseSyntaxTree(source, LexParity.OptionsFor(dialect, values.ToList(), noStdDef: true), "parity.prg");
            return tree.GetRoot().NormalizeWhitespace().ToFullString() + "\n" + string.Join("\n", tree.GetDiagnostics().Select(d => d.ToString()));
        }

        // ---------------------------------------------------------------- the end of an input without a final line break

        private const string Body = "FUNCTION F() AS INT\r\nLOCAL x := 0 AS INT\r\n{0}\r\nx := x + 1\r\nRETURN x\r\n";
        private const string Members = "CLASS C\r\nMETHOD One() AS INT\r\nRETURN 1\r\n{0}\r\nMETHOD Three() AS INT\r\nRETURN 3\r\nEND CLASS\r\n";
        private const string Entities = "FUNCTION A() AS INT\r\nRETURN 1\r\n{0}\r\nFUNCTION Z() AS INT\r\nRETURN 3\r\n";

        /// <summary>
        /// An include file that ends without a line break: its last end of statement has no text and lies at the position of the token
        /// behind the #include line.
        /// </summary>
        [Theory]
        [InlineData(Body, "x := 5")]
        [InlineData(Body, "x := 5\r\nx += 1 // note")]
        [InlineData(Body, "x := 5\r\n/* note */")]
        [InlineData(Body, "x := 5 ;")]
        [InlineData(Body, "IF x > 0\r\nx := 0\r\nENDIF")]
        [InlineData(Body, "LOCAL y := 3 AS INT")]
        [InlineData(Body, "#ifndef NEVER\r\nx := 9\r\n#endif")]
        [InlineData(Body, "#define NEVER 1")]
        [InlineData(Body, "")]
        [InlineData("FUNCTION F() AS INT\r\nLOCAL x := 0 AS INT\r\n{0}\r\n{0}\r\nRETURN x\r\n", "x := 5")]
        [InlineData("FUNCTION F() AS INT\r\n{0}\r\nFUNCTION G() AS INT\r\nRETURN 2\r\n", "RETURN 1")]
        [InlineData("FUNCTION F() AS VOID\r\nLOCAL x AS INT\r\nIF TRUE\r\n{0}\r\nELSEIF FALSE\r\n{0}\r\nELSE\r\n{0}\r\nENDIF\r\nRETURN\r\n", "x := 5")]
        [InlineData("FUNCTION F() AS VOID\r\nLOCAL x AS INT\r\nDO CASE\r\nCASE TRUE\r\n{0}\r\nOTHERWISE\r\n{0}\r\nENDCASE\r\nRETURN\r\n", "x := 5")]
        [InlineData("FUNCTION F() AS VOID\r\nLOCAL x AS INT\r\nTRY\r\n{0}\r\nCATCH\r\n{0}\r\nFINALLY\r\n{0}\r\nEND TRY\r\nRETURN\r\n", "x := 5")]
        [InlineData("FUNCTION F() AS VOID\r\nLOCAL x AS INT\r\nDO WHILE FALSE\r\n{0}\r\nENDDO\r\nFOR x := 1 TO 2\r\n{0}\r\nNEXT\r\nRETURN\r\n", "x := 5")]
        [InlineData(Members, "METHOD Two() AS INT\r\nRETURN 2")]
        [InlineData(Members, "METHOD Two() AS INT => 2")]
        [InlineData(Members, "EXPORT f AS INT")]
        [InlineData(Members, "PROPERTY P AS INT AUTO")]
        [InlineData("{0}\r\nMETHOD One() AS INT\r\nRETURN 1\r\nEND CLASS\r\n", "CLASS C")]
        [InlineData(Entities, "FUNCTION G() AS INT\r\nRETURN 7")]
        [InlineData(Entities, "FUNCTION G() AS INT => 7")]
        [InlineData(Entities, "CLASS C\r\nEND CLASS")]
        [InlineData(Entities, "DEFINE D := 1")]
        [InlineData(Entities, "USING System")]
        [InlineData("{0}", "FUNCTION G() AS INT\r\nRETURN 7")]
        public void IncludeWithoutFinalLineBreak_SameAsAntlr(string source, string include)
        {
            var dir = Path.Combine(Path.GetTempPath(), "xs-include-" + System.Guid.NewGuid().ToString("N"));
            Directory.CreateDirectory(dir);
            try
            {
                var inner = Path.Combine(dir, "inner.xh");
                var outer = Path.Combine(dir, "outer.xh");
                File.WriteAllText(inner, include);
                File.WriteAllText(outer, "#include \"" + inner + "\"");
                foreach (var dialect in new[] { "Core", "VO", "FoxPro", "XPP" })
                {
                    AssertSameAsAntlr(source.Replace("{0}", "#include \"" + inner + "\""), dialect);
                    AssertSameAsAntlr(source.Replace("{0}", "#include \"" + outer + "\""), dialect);
                }
            }
            finally
            {
                Directory.Delete(dir, recursive: true);
            }
        }

        [Theory]
        [InlineData("FUNCTION A() AS INT => 1")]
        [InlineData("FUNCTION A() AS INT ;\r\n => 1")]
        [InlineData("FUNCTION A() AS INT")]
        [InlineData("PROCEDURE Last()")]
        [InlineData("PROCEDURE Last() AS VOID")]
        [InlineData("PROCEDURE Last() // note")]
        [InlineData("PROCEDURE Last()\r\nRETURN")]
        [InlineData("PROCEDURE Last()\r\nLOCAL x AS INT")]
        [InlineData("FUNCTION A() AS INT\r\nIF TRUE\r\nRETURN 1\r\nENDIF\r\nRETURN 2")]
        [InlineData("CLASS C\r\nMETHOD M() AS INT => 1\r\nEND CLASS")]
        [InlineData("DEFINE D := 1")]
        [InlineData("GLOBAL g AS INT")]
        [InlineData("DELEGATE D() AS VOID")]
        [InlineData("USING System")]
        public void FileWithoutFinalLineBreak_SameAsAntlr(string source)
        {
            foreach (var dialect in new[] { "Core", "VO", "FoxPro", "XPP" })
            {
                AssertSameAsAntlr(source, dialect);
            }
        }

        // ---------------------------------------------------------------- IF(cond, a, b) as a statement

        /// <summary>
        /// a &lt; b, c &gt; (d) is a generic call or two comparisons: an IF line is a call when one of the readings has three arguments.
        /// </summary>
        private static readonly string[] s_ambiguousConditionalCalls =
        {
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, c > (d), x)~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, c > (d + 1) .AND. y(), x)~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(x, a < b, c > (d))~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, c > (d), x)~y()~ENDIF~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, c > (d))~y()~ENDIF~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, c > (d + 1) .AND. y())~y()~ENDIF~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF x~IF(a < b, c > (d), x)~ENDIF~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, c > (d), a < b, c > (d))~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(x, G<b, c>(d), a < b)~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, c > (d), G<INT,STRING>(1))~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(G<INT,STRING>(1), a < b, c > (d))~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(IF(a < b, c > (d), x), a < b, c > (d))~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, c, d > (c))~RETURN",
            "PROCEDURE F(a, b, c, d, x)~WITH d~IF(a < b, c > :P, x)~END WITH~RETURN",
            "PROCEDURE F(a, b, c, d, x)~WITH d~IF(x, a < b, c > .P)~END WITH~RETURN",
            "PROCEDURE F(a, b, c, d, x)~WITH d~IF(a < b, c > :P)~y()~ENDIF~END WITH~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(T<INT,STRING>.P)~y()~ENDIF~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(x, a < b, c > {d})~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, T<INT, STRING>.P > (d), x)~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, T<INT, STRING>.P > (d), x)~y()~ENDIF~RETURN",
            "PROCEDURE F(a, b, c, d, x)~IF(a < b, T<INT, STRING>.P > (d))~y()~ENDIF~RETURN",
        };

        /// <summary>
        /// Sources in one line: '~' is a line break, '¬' a tilde. IF(cond, a, b) is an expression, or the statement when an END line is
        /// there for it.
        /// </summary>
        private static readonly string[] s_conditionalCalls =
        {
            "PROCEDURE F(c)~IF(c, a(), b())~RETURN",
            "PROCEDURE F(c)~IF (c, a(), b())~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())",
            "PROCEDURE F(c)~IF(c, a(), )~RETURN",
            "PROCEDURE F(c)~IF(c, , b())~RETURN",
            "PROCEDURE F(c)~IF(c, , )~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())~x()~ENDIF~RETURN",
            // commas of generic arguments and of an ORDERBY separate no arguments
            "PROCEDURE F(c)~IF(c, G<INT,STRING>(1), a())~RETURN",
            "PROCEDURE F(c)~IF(c, a(), G<INT,STRING>(1))~RETURN",
            "PROCEDURE F(c)~IF(G<INT,STRING>(1), a(), b())~RETURN",
            "PROCEDURE F(c)~IF(c, G<INT,STRING>(1), a())~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(G<INT,STRING>(1))~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, T<INT,STRING>{}, NULL)~RETURN",
            "PROCEDURE F(c)~IF(c, T<INT,T<INT,STRING>>{}, T<INT[,],STRING>{}{P := 1, Q := 2})~RETURN",
            "PROCEDURE F(c)~IF(c, N.T<INT,STRING>.X, N.T<INT,STRING>.M(1))~RETURN",
            "PROCEDURE F(c)~IF(c, c:G<INT,STRING>(1), 1 + G<INT,STRING>(1))~RETURN",
            "PROCEDURE F(c)~IF(c, T<INT,STRING>[]{2}, <T<INT,STRING>>{NULL,NULL})~RETURN",
            "PROCEDURE F(c)~IF(c, T<INT,STRING>, b())~RETURN",
            "PROCEDURE F(c)~IF(c, c ASTYPE T<INT,STRING>, c IS T<INT,STRING>)~RETURN",
            "PROCEDURE F(c)~IF(c IS T<INT,STRING> VAR w, c ASTYPE T<INT,STRING> == NULL, b())~RETURN",
            "PROCEDURE F(c)~IF(c IS T<INT,STRING>)~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, (T<INT,STRING>) c, TYPEOF(T<INT,STRING>))~RETURN",
            "PROCEDURE F(c)~IF(c, FROM q IN c ORDERBY q, c SELECT q, b())~RETURN",
            "PROCEDURE F(c)~IF(c, FROM q IN c ORDERBY q, c SELECT q, b())~x()~ENDIF~RETURN",
            "PROCEDURE F(c, orderby)~IF(c, orderby, b())~RETURN",
            "PROCEDURE F(c, orderby)~IF(c, orderby + 1, b())~RETURN",
            "PROCEDURE F(c, d)~IF(c < d, a(), b())~RETURN",
            "PROCEDURE F(c, d)~IF(c < d, a(), d > c)~RETURN",
            "PROCEDURE F(c, d)~IF(c < d, d > c, b())~x()~ENDIF~RETURN",
            "PROCEDURE F(c, d)~IF(c < d)~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()):G<INT,STRING>(1)~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()) == G<INT,STRING>(1)~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a())~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b(), d())~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF c~IF(c, a(), b())~ENDIF~RETURN",
            "PROCEDURE F(c)~IF c~IF(c, a(), b())~x()~ELSE~IF(c, a(), b())~ENDIF~RETURN",
            "PROCEDURE F(c)~IF c~IF(c, a(), b())~x()~ENDIF~ENDIF~RETURN",
            "PROCEDURE F(c)~IF c~IF(c, a(), b())~x()~END~RETURN",
            "PROCEDURE F(c)~DO WHILE c~IF(c, a(), b())~x()~END~RETURN",
            "PROCEDURE F(c)~DO WHILE c~IF(c, a(), b())~x()~ENDDO~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())~IF c~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())~IF(c, a(), b())~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())~ELSE~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()), d()~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()):Foo()~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()).Foo()~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()) := 3~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()) .AND. c~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()) .AND. c~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()) == 3~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c)~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c) .AND. (c)~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c) .OR. IF(c, 1, 2) == 1~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF (c) ;~ .OR. c~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF ;~ (c)~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, ;~ a(), ;~ b())~RETURN",
            "PROCEDURE F(c)~IF ;~(c, a(), b())~RETURN",
            "PROCEDURE F(c)~IF c~IF ;~(c, a(), b())~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, IF(c, a(), b()), IF(c, a(), b()))~RETURN",
            "PROCEDURE F(c)~IF(c, {1,2}, G(1,2,3))~RETURN",
            "PROCEDURE F(c)~IF(G(1,2,3))~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(G(1) < b, c > {d}, x)~RETURN",
            "PROCEDURE F(c)~IF(a[1] < b, c > {d}, x)~RETURN",
            "PROCEDURE F(c)~IF(1 < b, c > {d}, x)~RETURN",
            "PROCEDURE F(c)~IF(c, <INT>{d}, x)~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b()); x()~RETURN",
            "PROCEDURE F(c)~x(); IF(c, a(), b())~RETURN",
            "PROCEDURE F(c)~DO CASE~CASE c~IF(c, a(), b())~ENDCASE~RETURN",
            "PROCEDURE F(c)~IF IF(c, a(), b())~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF IF(c, a(), b()) == 3~IF(c, a(), b())~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, x := 1, x := 2)~RETURN",
            "PROCEDURE F(c)~IF(c, x := 1, x := 2)~y()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, (a(), d()), b())~RETURN",
            "PROCEDURE F(c)~IIF(c, a(), b())~RETURN",
            "PROCEDURE F(c)~TRY~IF(c, a(), b())~CATCH~IF(c, a(), b())~END TRY~RETURN",
            "PROCEDURE F(c)~LOCAL b~b := {|| IF(c, a(), b())}~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())++~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())[1]~x()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF c~IF(c, a(), )~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())~RETURN~PROCEDURE G(c)~IF c~ENDIF~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())~END~RETURN",
            "PROCEDURE F(c)~IF(c, a(), b())~x()~ELSEIF c~y()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF c~IF(c, a(), b())~x()~ELSEIF c~y()~ENDIF~RETURN",
            "PROCEDURE F(c)~IF c~IF(c, a(), b())~IF(c, a(), b())~ENDIF~ENDIF~RETURN",
            "PROCEDURE F(c)~BEGIN SEQUENCE~IF(c, a(), b())~RECOVER~x()~END SEQUENCE~RETURN",
            "PROCEDURE F(c)~BEGIN SEQUENCE~IF(c, a(), b())~END~RETURN",
            "PROCEDURE F(c)~BEGIN SEQUENCE~IF(c, a(), b())~END~END~RETURN",
            "FUNCTION F(c)~IF(c, a(), b())~BEGIN SEQUENCE~IF(c, a(), b())~x()~ENDIF~END~RETURN 1",
            "FUNCTION F(c)~IF(c, a(), b())~BEGIN SEQUENCE~IF(c, a(), b())~x()~ENDIF~END~END~RETURN 1",
            "FUNCTION F(c)~IF(c, a(), b())~DO CASE~CASE c~IF(c, a(), b())~CASE d~IF(c, a(), b())~x()~ENDIF~ENDCASE~RETURN 1",
            "FUNCTION F(c)~IF(c, a(), b())~IF(c, a(), b())~IF(c, a(), b())~IF(c, a(), b())~ENDIF~IF(c, a(), b())~ENDIF~RETURN 1",
            "FUNCTION F(c)~LOCAL FUNCTION G() AS INT~IF(c, a(), b())~RETURN 1~END FUNCTION~IF(c, a(), b())~RETURN 1",
            "CLASS X~METHOD F(c)~IF(c, a(), b())~RETURN 1~METHOD G(c)~IF(c, a(), b())~x()~ENDIF~RETURN 1~END CLASS",
            "CLASS X~PROPERTY P AS INT~GET~IF(c, a(), b())~RETURN 1~END GET~SET~IF(c, a(), b())~x()~END~END SET~END PROPERTY~END CLASS",
            "CLASS X~PROPERTY P AS INT~GET~IF(c, a(), b())~RETURN 1~END~END PROPERTY~END CLASS",
        };

        /// <summary>
        /// Shapes with two readings of which only one is valid code: a parenthesized delegate or a cast, a nested initializer or an array with
        /// omitted elements, two comparisons or generic arguments, the operand of a cast or the direction of an ordering.
        /// </summary>
        private static readonly string[] s_oneValidReading =
        {
            // '()' is no operand of a cast
            "FUNCTION F(f)~x := (f)()~RETURN 1",
            "FUNCTION F(f)~(f)()~RETURN 1",
            "FUNCTION F(f)~x := (f)():ToString() + (f)()~RETURN 1",
            "FUNCTION F(f)~x := (f)()()~RETURN 1",
            "FUNCTION F(f)~x := G((f)(), (a.b)(), 1)~RETURN 1",
            "FUNCTION F(f)~IF (f)()~x := 1~ENDIF~RETURN 1",
            "FUNCTION F(f)~x := (f)(1)~RETURN 1",
            "FUNCTION F(f)~x := (f)((1))~RETURN 1",
            // an array with omitted elements is no nested initializer
            "FUNCTION F(c)~x := List<OBJECT>{}{{1, , 2}}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{, 1}}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{1, }}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{,}}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{1, 2}, {1, , 2}, 3}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{{1, , 2}, 3}}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{{1, 2}, , 3}}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{G(1, , 2), 3}}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{typeof(Dictionary<,>), 3}}~RETURN 1",
            "FUNCTION F(c)~x := List<OBJECT>{}{{{||~G(1, 2)~RETURN 1~}, , 2}}~RETURN 1",
            "FUNCTION F(c)~x := OBJECT[]{1}{{1, , 2}}~RETURN 1",
            "FUNCTION F(c)~x := Foo{}{A := {{1, , 2}}}~RETURN 1",
            "FUNCTION F(c)~x := Foo{}{A := {1, 2}, B := 3}~RETURN 1",
            // a cast behind the '>' ends the reading as generic arguments
            "FUNCTION F(c)~x := IIF(a < b, c > (INT) d, x)~RETURN 1",
            "FUNCTION F(c)~x := IF(a < b, c > (INT) d, x)~RETURN 1",
            "FUNCTION F(c)~IF(a < b, c > (INT) d, x)~RETURN 1",
            "FUNCTION F(c)~IF(a < b, c > (INT) d, x)~x := 1~ENDIF~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (List<INT>) d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (REAL8) 3)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) SELF:d)~RETURN 1",
            "FUNCTION F(c)~x := {a < b, c > (INT) d}~RETURN 1",
            "FUNCTION F(c)~x := Foo{}{A := a < b, C := c > (INT) d}~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) -d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) !d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) (d))~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) {d})~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) record)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) record)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) @d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) !d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) (d))~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) -d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) SELF)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) ::d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) ::d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) .d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) IIF(c, 1, 2))~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) typeof(INT))~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) record:d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) &c)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT) d + 1)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT PTR) d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (INT[]) d)~RETURN 1",
            "FUNCTION F(c)~x := G(a < b, c > (T) .NOT. d)~RETURN 1",
            // these stay generic calls
            "FUNCTION F(c)~SWITCH c~CASE a<b, c>(d) WHEN (x)~x := 1~END SWITCH~RETURN 1",
            "FUNCTION F(c)~x := G(a<b, c>(d) .AND. x)~RETURN 1",
            "FUNCTION F(c)~x := FROM y IN c ORDERBY a<b, c>(d) DESCENDING, y SELECT y~RETURN 1",
            "FUNCTION F(c)~x := FROM y IN c GROUP a<b, c>(d) BY a<b, c>(d) INTO g SELECT g~RETURN 1",
            "FUNCTION F(c)~x := a<b, c>(d)~RETURN 1",
            "FUNCTION F(c)~x := G(a<b, c>(d):e, 1)~RETURN 1",
            "FUNCTION F(c)~x := G(a<b, c>(d) + 1)~RETURN 1",
            "FUNCTION F(c)~x := G(a<b, c>(d) - 1)~RETURN 1",
            "FUNCTION F(c)~x := a<INT>(d) + 1~RETURN 1",
            "FUNCTION F(c)~FOR VAR i := a<b, c>(d) TO a<b, c>(d) STEP 2~NEXT~RETURN 1",
            "FUNCTION F(c)~x := FROM y IN a<b, c>(d) WHERE a<b, c>(y) SELECT y~RETURN 1",
            "FUNCTION F(c)~x := a<b, c>(d) IS INT~RETURN 1",
            // the direction is the operand of a cast to a type keyword
            "FUNCTION F(c)~x := FROM z IN c ORDERBY (INT) descending SELECT z~RETURN 1",
            "FUNCTION F(c)~x := FROM z IN c ORDERBY (INT) ascending SELECT z~RETURN 1",
            "FUNCTION F(c)~x := FROM z IN c ORDERBY (INT) descending DESCENDING SELECT z~RETURN 1",
            "FUNCTION F(c)~x := FROM z IN c ORDERBY (INT) descending, z SELECT z~RETURN 1",
            "FUNCTION F(c)~x := FROM z IN c ORDERBY (INT) z DESCENDING SELECT z~RETURN 1",
            "FUNCTION F(c)~x := FROM z IN c ORDERBY (z + 1) DESCENDING SELECT z~RETURN 1",
            "FUNCTION F(c)~x := FROM z IN c ORDERBY z DESCENDING, (z:a) ASCENDING SELECT z~RETURN 1",
        };

        /// <summary>AWAIT in front of an implicit member, a prefix operator, a macro ... is the operator; else a name.</summary>
        private static readonly string[] s_awaits =
        {
            "FUNCTION F(c)~WITH c~AWAIT :Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~AWAIT .Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~x := AWAIT :Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~x := AWAIT .Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~x := AWAIT:Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~x := AWAIT.Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~AWAIT:Run()~RETURN 1",
            "FUNCTION F(c)~AWAIT.Run()~RETURN 1",
            "FUNCTION F(c)~AWAIT :Run()~RETURN 1",
            "FUNCTION F(c)~x := AWAIT:Run()~RETURN 1",
            "FUNCTION F(c)~LOCAL await~await:Run()~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ::Run()~RETURN 1",
            "FUNCTION F(c)~x := AWAIT -1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT - 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT + 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ^ 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT * 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ++c~RETURN 1",
            "FUNCTION F(c)~AWAIT++~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ~c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT @c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT & c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT [1]~RETURN 1",
            "FUNCTION F(c)~x := AWAIT .t.~RETURN 1",
            "FUNCTION F(c)~x := AWAIT .not. c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT !c~RETURN 1",
            "FUNCTION F(c)~AWAIT := 1~RETURN 1",
            "FUNCTION F(c)~AWAIT = 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT~RETURN 1",
            "FUNCTION F(c)~WITH c~AWAIT :Run():ConfigureAwait(FALSE)~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~AWAIT .Run().ConfigureAwait(.f.)~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~AWAIT .a.Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~x := (AWAIT .Run())~G(AWAIT .Run(), AWAIT :Run())~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~x := AWAIT .Run() + AWAIT .Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~RETURN AWAIT :Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~AWAIT AWAIT :Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~AWAIT AWAIT:Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~AWAIT AWAIT~RETURN 1",
            "FUNCTION F(c)~WITH c~FOREACH AWAIT x IN :Run()~NEXT~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~BEGIN USING AWAIT :Run()~END USING~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH c~BEGIN USING AWAIT .Run()~END USING~END WITH~RETURN 1",
            "FUNCTION F(c)~WITH AWAIT :Run()~END WITH~RETURN 1",
            "FUNCTION F(c)~x := IIF(c, AWAIT :Run(), 1)~RETURN 1",
            "FUNCTION F(c)~x := {AWAIT :Run()}~RETURN 1",
            "FUNCTION F(c)~x := (INT) AWAIT :Run()~RETURN 1",
            "FUNCTION F(c)~x := (await) :Run()~RETURN 1",
            "FUNCTION F(c)~x := AWAIT->Run~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ?: Run~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ?.Run()~RETURN 1",
            "FUNCTION F(c)~x := AWAIT:y:Run()~RETURN 1",
            "FUNCTION F(c)~AWAIT:y := 3~RETURN 1",
            "FUNCTION F(c)~AWAIT .y := 3~RETURN 1",
            "FUNCTION F(c)~x := AWAIT:y + 3~RETURN 1",
            "FUNCTION F(c)~x := nameof(AWAIT:y)~RETURN 1",
            "FUNCTION F(c)~x := AWAIT <INT>{1}~RETURN 1",
            "FUNCTION F(c)~x := AWAIT < c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ¬c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ¬ 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT & 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT &(c)~RETURN 1",
            "FUNCTION F(c)~x := AWAIT++ + 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT++ (c)~RETURN 1",
            "FUNCTION F(c)~x := AWAIT++ - c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT -- + c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ++SELF:x~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ++:x~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ++(c)~RETURN 1",
            "FUNCTION F(c)~x := AWAIT + + 1~RETURN 1",
            "FUNCTION F(c)~x := AWAIT - 1 + c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT :&c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT :&(c)()~RETURN 1",
            "FUNCTION F(c)~x := AWAIT :INT~RETURN 1",
            "FUNCTION F(c)~x := AWAIT:END~RETURN 1",
            "FUNCTION F(c)~x := AWAIT:NAME~RETURN 1",
            "FUNCTION F(c)~x := AWAIT:(c)~RETURN 1",
            "FUNCTION F(c)~FOR AWAIT := 1 TO 3~x := AWAIT~NEXT~RETURN 1",
            "FUNCTION F(c)~FOR c := AWAIT TO 3~NEXT~RETURN 1",
            "FUNCTION F(c)~FOR c := AWAIT + 1 TO 3~NEXT~RETURN 1",
            "FUNCTION F(c)~x := FROM y IN c WHERE AWAIT :b SELECT y~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT:x~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT[1]~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT + 1~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT * 1~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT < 1~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT AWAIT c~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT (c)~END USING~RETURN 1",
            "FUNCTION F(c)~x := AWAIT .AND. c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT .c .AND. c~RETURN 1",
            "FUNCTION F(c)~x := c + AWAIT + c~RETURN 1",
            "FUNCTION F(c)~x := c + AWAIT~RETURN 1",
            "FUNCTION F(c)~x := AWAIT + AWAIT~RETURN 1",
            "FUNCTION F(c)~WITH AWAIT~END WITH~RETURN 1",
            "FUNCTION F(c)~x := AWAIT ++AWAIT ++c~RETURN 1",
            "FUNCTION F(c)~x := AWAIT:&c:Foo()~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT VAR x := c~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT LOCAL x := c AS OBJECT~END USING~RETURN 1",
            "FUNCTION F(c)~BEGIN USING AWAIT VAR~END USING~RETURN 1",
        };

        /// <summary>A ';' in front of a statement, a middle or END line, a member or an entity ends nothing.</summary>
        private static readonly string[] s_leadingSemicolons =
        {
            "FUNCTION F(a)~; a := 1~RETURN 1",
            "FUNCTION F(a)~;a := 1~RETURN 1",
            "FUNCTION F(a)~;; a := 1~RETURN 1",
            "FUNCTION F(a)~a := 1;;~RETURN 1",
            "FUNCTION F(a)~a := 1;; a := 2~RETURN 1",
            "FUNCTION F(a)~a := 1; ; a := 2~RETURN 1",
            "FUNCTION F(a)~;;~RETURN 1",
            "FUNCTION F(a)~;~RETURN 1",
            "FUNCTION F(a)~; // note~RETURN 1",
            "FUNCTION F(a)~;/* x */~RETURN 1",
            "FUNCTION F(a)~ ; ; ;~RETURN 1",
            "FUNCTION F(a)~IF a~; a := 1~ENDIF~RETURN 1",
            "FUNCTION F(a)~IF a; a := 1; ENDIF~RETURN 1",
            "FUNCTION F(a)~IF a;; a := 1;; ENDIF~RETURN 1",
            "FUNCTION F(a)~IF a~a := 1~; ENDIF~RETURN 1",
            "FUNCTION F(a)~IF a~a := 1~;ELSE~a := 2~;ENDIF~RETURN 1",
            "FUNCTION F(a)~DO CASE~; CASE a~a := 1~ENDCASE~RETURN 1",
            "FUNCTION F(a)~DO CASE~CASE a~; a := 1~; OTHERWISE~a := 1~; ENDCASE~RETURN 1",
            "FUNCTION F(a)~SWITCH a~; CASE 1~a := 1~END SWITCH~RETURN 1",
            "FUNCTION F(a)~SWITCH a~CASE 1~; a := 1~; CASE 2~a := 1~; END SWITCH~RETURN 1",
            "FUNCTION F(a)~TRY~; a := 1~; CATCH e AS Exception~; a := 1~; FINALLY~; a := 1~; END TRY~RETURN 1",
            "FUNCTION F(a)~; LOCAL b := 1 AS INT~RETURN 1",
            "FUNCTION F(a)~a := 1~;RETURN 1",
            "FUNCTION F(a);;~RETURN 1",
            "FUNCTION F(a); RETURN 1",
            "FUNCTION F(a)~RETURN 1~;FUNCTION G(a)~RETURN 1",
            ";FUNCTION F(a)~RETURN 1",
            "; FUNCTION F(a)~RETURN 1",
            "FUNCTION F(a)~RETURN 1;; FUNCTION G(a)~RETURN 1",
            "CLASS A~; EXPORT b AS INT~END CLASS",
            "CLASS A~EXPORT b AS INT;; EXPORT c AS INT~END CLASS",
            "CLASS A~EXPORT b AS INT~;METHOD M() AS INT~; RETURN 1~;END CLASS",
            "CLASS A~PROPERTY P AS INT~; GET~; RETURN 1~; END GET~; END PROPERTY~END CLASS",
            "CLASS A;; END CLASS",
            "FUNCTION F(a)~LOCAL b~b := {||~; a := 1~; RETURN 1~}~RETURN 1",
            "FUNCTION F(a)~FOR a := 1 TO 3;; NEXT~RETURN 1",
            "FUNCTION F(a)~BEGIN SEQUENCE~; RECOVER~; END SEQUENCE~RETURN 1",
            "FUNCTION F(a)~REPEAT~; a := 1~; UNTIL a~RETURN 1",
            "FUNCTION F(a)~WITH a~; :b := 1~; END WITH~RETURN 1",
            "FUNCTION F(a)~? 1; ; ? 2~RETURN 1",
            "FUNCTION F(a)~a := 1 ;~~RETURN 1",
            "FUNCTION F(a)~a := 1 ;~ ; a := 2~RETURN 1",
            "FUNCTION F(a)~;~;~a := 2~RETURN 1",
            "FUNCTION F(a)~~; a := 2~RETURN 1",
            "ENUM E~; A~; B~END ENUM",
            "DEFINE X := 1;; DEFINE Y := 2",
            "GLOBAL g AS INT~;GLOBAL h AS INT",
            "USING System~; USING System.IO~FUNCTION F(a)~RETURN 1",
            "STRUCTURE S~; EXPORT a AS INT~END STRUCTURE",
            "VOSTRUCT S~; MEMBER a AS INT~;; MEMBER b AS INT",
            "UNION S~; MEMBER a AS INT",
            "INTERFACE I~; METHOD M() AS INT~END INTERFACE",
            "BEGIN NAMESPACE N~; CLASS A~END CLASS~; END NAMESPACE",
            "FUNCTION F(a)~LOCAL FUNCTION G() AS INT~; RETURN 1~; END FUNCTION~RETURN 1",
        };

        public static TheoryData<string> Dialects() => new TheoryData<string> { "Core", "VO", "Vulcan", "FoxPro", "XPP", "Harbour" };

        [Theory]
        [MemberData(nameof(Dialects))]
        public void ConditionalCallAsStatement_SameAsAntlr(string dialect) => AssertAllSameAsAntlr(s_conditionalCalls, dialect);

        /// <summary>
        /// The tree has the generic call. An IF(cond, a, b) that has fewer than three arguments with it is compiled with ANTLR's tree.
        /// </summary>
        [Theory]
        [MemberData(nameof(Dialects))]
        public void AmbiguousConditionalCallAsStatement_SameAsAntlr(string dialect)
        {
            foreach (var line in s_ambiguousConditionalCalls)
            {
                var source = line.Replace("~", "\r\n") + "\r\n";
                var fe = FrontEnd.Run(source, "parity.prg", LexParity.OptionsFor(dialect, new[] { "memvar+" }, noStdDef: false));
                Assert.False(fe.AntlrError, "ANTLR rejects " + source);
                Assert.False(fe.NewError, "the new parser rejects " + source + "\n" + string.Join("\n", fe.NewTree!.GetParseDiagnostics()));
                if (CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out var reason, out _) is { } bridged)
                {
                    Assert.True(CompilerBridge.Verify(fe.AntlrTree!, bridged) is not { } difference, source + ": " + CompilerBridge.Verify(fe.AntlrTree!, bridged));
                }
                else
                {
                    Assert.Contains("iif (argument count", reason);
                }
                Assert.Equal(Transformed(source, dialect, "antlr", new[] { "memvar+" }), Transformed(source, dialect, "xs", new[] { "memvar+" }));
            }
        }

        [Theory]
        [MemberData(nameof(Dialects))]
        public void OneValidReading_SameAsAntlr(string dialect) => AssertAllSameAsAntlr(s_oneValidReading, dialect);

        [Theory]
        [MemberData(nameof(Dialects))]
        public void Await_SameAsAntlr(string dialect) => AssertAllSameAsAntlr(s_awaits, dialect);

        [Theory]
        [MemberData(nameof(Dialects))]
        public void LeadingSemicolon_SameAsAntlr(string dialect) => AssertAllSameAsAntlr(s_leadingSemicolons, dialect);

        private static void AssertAllSameAsAntlr(string[] sources, string dialect)
        {
            var failures = new List<string>();
            foreach (var source in sources)
            {
                try
                {
                    AssertSameAsAntlr(source.Replace("~", "\r\n").Replace('¬', '~') + "\r\n", dialect, "memvar+");
                }
                catch (Xunit.Sdk.XunitException e)
                {
                    failures.Add(source + "\n    " + e.Message);
                }
            }
            Assert.True(failures.Count == 0, failures.Count + " of " + sources.Length + ":\n" + string.Join("\n", failures));
        }

        /// <summary>Both modes read an IF line alike, so the editor shows the blocks the compiler sees.</summary>
        [Fact]
        public void ConditionalCallAsStatement_SameInIdeMode()
        {
            foreach (var source in s_conditionalCalls.Concat(s_ambiguousConditionalCalls).Concat(s_oneValidReading))
            {
                var text = SourceText.From(source.Replace("~", "\r\n") + "\r\n");
                int Ifs(XsParseMode mode) => XsSyntaxTree.ParseText(text, XSharpParseOptions.Default, mode).Root.DescendantNodes().OfType<IfStatementSyntax>().Count();
                Assert.True(Ifs(XsParseMode.Compiler) == Ifs(XsParseMode.Ide), source);
            }
        }

        /// <summary>Many IF(cond, a, b) lines in one body, some of them blocks: the scan for their END lines stays cheap.</summary>
        [Fact]
        public void ConditionalCallAsStatement_ManyInOneBody()
        {
            const int Lines = 1000;
            var plain = "FUNCTION F(c)\r\n" + string.Concat(Enumerable.Repeat("IF(c, a(), b())\r\n", Lines)) + "RETURN 1\r\n";
            var blocks = "FUNCTION F(c)\r\n" + string.Concat(Enumerable.Repeat("IF(c, a(), b())\r\nIF c\r\nIF(c, a(), b())\r\nENDIF\r\n", Lines / 4)) + "RETURN 1\r\n";
            foreach (var (source, ifs) in new[] { (plain, 0), (blocks, Lines / 4) })
            {
                var watch = System.Diagnostics.Stopwatch.StartNew();
                var tree = XsSyntaxTree.ParseText(SourceText.From(source), XSharpParseOptions.Default, XsParseMode.Compiler);
                watch.Stop();
                Assert.Empty(tree.GetParseDiagnostics());
                Assert.Equal(ifs, tree.Root.DescendantNodes().OfType<IfStatementSyntax>().Count());
                Assert.True(watch.Elapsed.TotalSeconds < 10, watch.Elapsed.ToString());
            }
        }

        // ---------------------------------------------------------------- deep nesting

        /// <summary>
        /// The kinds of nesting: what opens a nest, the innermost text and what closes a nest. Generated code nests like this, and a
        /// file that is one entity (a script, a FoxPro main program) has no smaller member that could be left out.
        /// </summary>
        private static readonly Dictionary<string, (string Open, string Inner, string Close)> s_nests = new()
        {
            ["parentheses"] = ("(", "x", ")"),
            ["parentheses with operator"] = ("(x + ", "x", ")"),
            ["IIF"] = ("IIF(c, x, ", "x", ")"),
            ["call"] = ("F(c, ", "x", ")"),
            ["assignment"] = ("x := ", "x", ""),
            ["unary"] = ("- ", "x", ""),
            ["cast"] = ("(INT) ", "x", ""),
            ["array"] = ("<OBJECT>{", "x", "}"),
            ["codeblock"] = ("{|| ", "x", "}"),
            ["lambda"] = ("{ => ", "x", "}"),
            ["block lambda"] = ("{ => \r\nRETURN ", "x", "\r\n}"),
            ["lambda in arguments"] = ("F(c, { => ", "x", "})"),
            ["query"] = ("(FROM q IN x SELECT ", "x", ")"),
            ["constructor"] = ("Foo{", "x", "}"),
            ["IF"] = ("IF c\r\n", "x := 1\r\n", "ENDIF\r\n"),
            ["IF ELSE"] = ("IF c\r\nx := 2\r\nELSE\r\n", "x := 1\r\n", "ENDIF\r\n"),
            ["DO WHILE"] = ("DO WHILE c\r\n", "x := 1\r\n", "ENDDO\r\n"),
            ["FOR"] = ("FOR x := 1 TO 2\r\n", "x := 1\r\n", "NEXT\r\n"),
            ["DO CASE"] = ("DO CASE\r\nCASE c\r\n", "x := 1\r\n", "ENDCASE\r\n"),
            ["TRY"] = ("TRY\r\n", "x := 1\r\n", "CATCH\r\nx := 2\r\nEND TRY\r\n"),
            ["BEGIN SEQUENCE"] = ("BEGIN SEQUENCE\r\n", "x := 1\r\n", "RECOVER\r\nx := 2\r\nEND SEQUENCE\r\n"),
        };

        /// <summary>Code nested deeper than people write it, but not beyond the limit, is accepted and gives ANTLR's tree.</summary>
        [Theory]
        [InlineData("parentheses", 110, 500)]
        [InlineData("parentheses with operator", 110, 350)]
        [InlineData("IIF", 110, 200)]
        [InlineData("call", 110, 200)]
        [InlineData("assignment", 110, 500)]
        [InlineData("unary", 110, 500)]
        [InlineData("cast", 110)]
        [InlineData("array", 110, 150)]
        [InlineData("codeblock", 110)]
        [InlineData("lambda", 110)]
        [InlineData("block lambda", 90)]
        [InlineData("lambda in arguments", 45)]
        [InlineData("query", 45)]
        [InlineData("constructor", 110)]
        [InlineData("IF", 110, 350)]
        [InlineData("IF ELSE", 110)]
        [InlineData("DO WHILE", 110)]
        [InlineData("FOR", 110)]
        [InlineData("DO CASE", 110)]
        [InlineData("TRY", 110)]
        [InlineData("BEGIN SEQUENCE", 110)]
        public void DeepNesting_SameAsAntlr(string kind, params int[] depths)
        {
            var (open, inner, close) = s_nests[kind];
            bool statement = open.EndsWith("\r\n") && !open.StartsWith("{");
            // the comparison itself recurses, so it gets a large stack; that a compile at the limit needs none is NestingLimitTests
            Exception? failure = null;
            var thread = new System.Threading.Thread(() =>
            {
                try
                {
                    foreach (int depth in depths)
                    {
                        var nest = string.Concat(Enumerable.Repeat(open, depth)) + inner + string.Concat(Enumerable.Repeat(close, depth));
                        // the comparison of the large nests takes seconds: one dialect
                        foreach (var dialect in depth > 110 ? new[] { "VO" } : new[] { "VO", "FoxPro" })
                        {
                            AssertSameAsAntlr("FUNCTION F(c, x)\r\n" + (statement ? nest : "x := " + nest + "\r\n") + "RETURN x\r\n", dialect);
                        }
                    }
                }
                catch (Exception e)
                {
                    failure = e;
                }
            }, 256 * 1024 * 1024);
            thread.Start();
            thread.Join();
            Assert.True(failure == null, kind + ": " + failure);
        }

        /// <summary>
        /// Beyond the limit there is one XS9002, and the file does not go to ANTLR, which has no limit and overflows the stack for many
        /// kinds from some hundred nests on. The compiler steps on such a tree are not reached, so an ordinary 1 MB stack is enough.
        /// </summary>
        [Theory]
        [InlineData("parentheses", 700)]
        [InlineData("array", 500)]
        [InlineData("codeblock", 200)]
        [InlineData("lambda", 200)]
        [InlineData("lambda in arguments", 60)]
        [InlineData("query", 100)]
        [InlineData("IF", 700)]
        [InlineData("parentheses", 10000)]
        [InlineData("codeblock", 10000)]
        [InlineData("IF", 10000)]
        public void NestingBeyondTheLimit_ErrorWithoutAntlr(string kind, int depth)
        {
            var (open, inner, close) = s_nests[kind];
            var nest = string.Concat(Enumerable.Repeat(open, depth)) + inner + string.Concat(Enumerable.Repeat(close, depth));
            var error = Assert.Single(CompileErrors("FUNCTION F(c, x)\r\n" + (kind == "IF" ? nest : "x := " + nest + "\r\n") + "RETURN x\r\n", 1024 * 1024));
            Assert.Contains("the code is nested too deeply", error);
            Assert.Contains("split the expression or move code to another function", error);
        }

        /// <summary>The XS9002 is at the token at which the limit was hit, not at the start of the member.</summary>
        [Fact]
        public void NestingBeyondTheLimit_ErrorAtTheDeepCode()
        {
            const string Head = "FUNCTION F(c, x)\r\nLOCAL y\r\n// note\r\ny := 1\r\n";
            var parentheses = Head + "x := " + new string('(', 700) + "x" + new string(')', 700) + "\r\nRETURN x\r\n";
            var ifs = Head + string.Concat(Enumerable.Repeat("IF c\r\n", 700)) + string.Concat(Enumerable.Repeat("ENDIF\r\n", 700)) + "RETURN x\r\n";
            foreach (var mode in new[] { XsParseMode.Ide, XsParseMode.Compiler })
            {
                LinePosition At(string source)
                {
                    var tree = XsSyntaxTree.ParseText(SourceText.From(source), XSharpParseOptions.Default, mode);
                    return Assert.Single(tree.GetParseDiagnostics()).Location.GetLineSpan().StartLinePosition;
                }
                var inParentheses = At(parentheses);
                Assert.Equal(4, inParentheses.Line);
                Assert.InRange(inParentheses.Character, 505, 560);      // near the 545th parenthesis
                Assert.InRange(At(ifs).Line, 350, 380);
                Assert.InRange(At("DEFINE D := 1\r\nGLOBAL g := " + new string('(', 700) + "1" + new string(')', 700) + " AS INT\r\n").Character, 505, 570);
            }
            // the compiler reports the same place
            var errors = CompileErrors(parentheses, 1024 * 1024, d => d.Location.GetLineSpan().StartLinePosition.ToString());
            Assert.StartsWith("4,5", Assert.Single(errors));
        }

        /// <summary>A chain of binary operators is no nesting: thousands of them compile on an ordinary stack.</summary>
        [Theory]
        [InlineData("x := x", " + x")]
        [InlineData("x := c", " .AND. c")]
        [InlineData("x := \"\"", " + \"text\"")]
        public void LongOperatorChain_NoError(string start, string next)
            => Assert.Empty(CompileErrors("FUNCTION F(c AS LOGIC, x AS STRING) AS STRING\r\n" + start + string.Concat(Enumerable.Repeat(next, 5000)) + "\r\nRETURN x\r\n", 1024 * 1024));

        /// <summary>
        /// The work for a chain or for nested code grows with its length, not with the square of it: the tokens of an inner node are
        /// not counted again for every node around it. Measured by the allocated memory, which does not depend on the load of the machine.
        /// </summary>
        [Theory]
        [InlineData("x := x", " + x", "", 1000)]
        [InlineData("x := c", " .AND. c", "", 1000)]
        [InlineData("", "x := ", "x", 200)]
        [InlineData("x := ", "(", "x", 200, ")")]
        [InlineData("", "IF c\r\n", "x := x\r\n", 150, "ENDIF\r\n")]
        public void LongChain_WorkGrowsWithItsLength(string start, string next, string middle, int count, string close = "")
        {
            var options = LexParity.OptionsFor("VO", new[] { "parser:xs", "lexer:native", "r:XSharp.Core.dll", "r:XSharp.RT.dll" }, noStdDef: true);
            long Allocated(int n)
            {
                var source = "FUNCTION F(c AS LOGIC, x AS STRING) AS STRING\r\n" + start + string.Concat(Enumerable.Repeat(next, n)) + middle
                    + string.Concat(Enumerable.Repeat(close, n)) + "\r\nRETURN x\r\n";
                long before = GC.GetAllocatedBytesForCurrentThread();
                var tree = SyntaxFactory.ParseSyntaxTree(source, options, "chain.prg");
                long after = GC.GetAllocatedBytesForCurrentThread();
                Assert.Empty(tree.GetDiagnostics());
                return after - before;
            }
            long one = 0, two = 0;
            Exception? failure = null;
            var thread = new System.Threading.Thread(() =>
            {
                try
                {
                    Allocated(count);       // what is allocated only once
                    long empty = Allocated(1);
                    one = Allocated(count) - empty;
                    two = Allocated(2 * count) - empty;
                }
                catch (Exception e)
                {
                    failure = e;
                }
            }, 16 * 1024 * 1024);       // a Debug build needs more stack for the nested code
            thread.Start();
            thread.Join();
            Assert.True(failure == null, failure?.ToString());
            Assert.True(two < 2.6 * one, $"{count}: {one / 1024} KB, {2 * count}: {two / 1024} KB, factor {(double)two / one:n2}");
        }

        /// <summary>
        /// Nesting within the limit on a thread with less stack than the limit is made for: an error as well, no fallback to ANTLR
        /// and no end of the process.
        /// </summary>
        [Fact]
        public void NestingBeyondTheStack_ErrorWithoutAntlr()
        {
            var nest = new string('(', 500) + "x" + new string(')', 500);
            var error = Assert.Single(CompileErrors("FUNCTION F(c, x)\r\nx := " + nest + "\r\nRETURN x\r\n", 256 * 1024));
            Assert.Contains("too deeply for the stack", error);
        }

        /// <summary>The errors of a parse as the compiler does it (default parser), on a thread with <paramref name="stackSize"/>.</summary>
        private static List<string> CompileErrors(string source, int stackSize, Func<Diagnostic, string>? format = null)
        {
            List<string>? errors = null;
            Exception? failure = null;
            var options = LexParity.OptionsFor("VO", new[] { "parser:xs", "lexer:native", "r:XSharp.Core.dll", "r:XSharp.RT.dll" }, noStdDef: true);
            SyntaxFactory.ParseSyntaxTree("FUNCTION A() AS INT\r\nRETURN 1\r\n", options, "warm.prg").GetRoot();
            var thread = new System.Threading.Thread(() =>
            {
                try
                {
                    errors = SyntaxFactory.ParseSyntaxTree(source, options, "deep.prg").GetDiagnostics().Select(format ?? (d => d.Id + " " + d.GetMessage())).ToList();
                }
                catch (Exception e)
                {
                    failure = e;
                }
            }, stackSize);
            thread.Start();
            thread.Join();
            Assert.True(failure == null, failure?.ToString());
            return errors!;
        }

        // ---------------------------------------------------------------- TYPE(x)

        /// <summary>INT(x) in FoxPro, run: the call of the runtime's Int(), not a cast, which loses the upper digits.</summary>
        [Theory]
        [InlineData("/parser:xs")]
        [InlineData("/parser:antlr")]
        public void FoxTypeKeywordCall_LargeNumber_KeepsItsValue(string parser)
        {
            var errors = TestCompiler.Compile("FUNCTION F() AS STRING\r\nLOCAL x := 12345678901.5 AS USUAL\r\nLOCAL y := INT(x) AS USUAL\r\nRETURN y:ToString()\r\n", "FoxPro", out var assembly, parser);
            Assert.Empty(errors);
            Assert.Equal("12345678901", TestCompiler.Run(assembly!, "F"));
        }

        /// <summary>
        /// XSharp.g4 1220 identifier: a type keyword is a name in the dialects without AllowTypeAsNumber, so TYPE(x) is a call there
        /// (#nameExpression comes before #voConversionExpression in the primary rule). TYPE(_CAST, x) and __CASTCLASS(TYPE, x) stay casts:
        /// _CAST and __CASTCLASS are no names.
        /// </summary>
        [Theory]
        [InlineData("x := INT(x)")]
        [InlineData("x := INT(NULL)")]
        [InlineData("x := INT(\"3\")")]
        [InlineData("x := INT(12345678901.5) + 1")]
        [InlineData("x := INT(x + 1):ToString()")]
        [InlineData("x := INT(INT(x))")]
        [InlineData("INT(x)")]
        [InlineData("x := LONG(x) + LONGINT(x) + SHORT(x) + SHORTINT(x)")]
        [InlineData("x := WORD(x) + DWORD(x) + BYTE(x) + INT64(x) + UINT64(x)")]
        [InlineData("x := STRING(x) + LOGIC(x) + OBJECT(x) + REAL4(x) + REAL8(x)")]
        [InlineData("x := FLOAT(x) + SYMBOL(x) + PSZ(x) + USUAL(x) + CODEBLOCK(x)")]
        [InlineData("x := ARRAY(x) + DATE(x) + DATETIME(x)")]
        [InlineData("x := INT(_CAST, x) + DATE(_CAST, x) + FLOAT(_CAST, INT(x))")]
        [InlineData("x := __CASTCLASS(INT, x) + __CASTCLASS(USUAL, INT(x))")]
        [InlineData("x := PTR(_CAST, x)")]
        [InlineData("x := PTR(x)")]
        [InlineData("x := PTR(INT, x)")]
        [InlineData("x := PTR(System.Int32, x)")]
        [InlineData("x := (INT) x + (INT) INT(x)")]
        [InlineData("IF INT(x) > 1\r\nENDIF")]
        public void TypeKeywordWithArguments_SameAsAntlr(string statement)
        {
            foreach (var dialect in new[] { "VO", "Vulcan", "FoxPro", "XPP", "Harbour" })
            {
                AssertSameAsAntlr("FUNCTION F(x)\r\n" + statement + "\r\nRETURN x\r\n", dialect);
            }
        }

        /// <summary>More calls of a type keyword in the dialects where it is a name.</summary>
        [Theory]
        [InlineData("x := INT()")]
        [InlineData("x := INT(x, 1)")]
        [InlineData("x := INT(,1)")]
        [InlineData("x := INT(REF x)")]
        [InlineData("x := PTR(x, 1, 2)")]
        [InlineData("x := CHAR(x) + DECIMAL(x) + DYNAMIC(x) + BINARY(x) + CURRENCY(x)")]
        [InlineData("x := PTR(global::System.Int32, x)")]
        [InlineData("x := PTR(REF x, x)")]
        [InlineData("x := INT")]
        public void TypeKeywordAsFunction_SameAsAntlr(string statement)
        {
            foreach (var dialect in new[] { "FoxPro", "XPP", "Harbour" })
            {
                AssertSameAsAntlr("FUNCTION F(x)\r\n" + statement + "\r\nRETURN x\r\n", dialect);
            }
        }

        [Theory]
        [InlineData("Core", true)]
        [InlineData("VO", true)]
        [InlineData("Vulcan", true)]
        [InlineData("FoxPro", false)]
        [InlineData("XPP", false)]
        [InlineData("Harbour", false)]
        public void TypeKeywordWithArgument_ConversionOnlyWhereTypeIsNoName(string dialect, bool conversion)
        {
            var bridged = AssertSameAsAntlr("FUNCTION F() AS VOID\r\nLOCAL x := 1 AS INT\r\nx := INT(x)\r\nRETURN\r\n", dialect);
            Assert.Equal(conversion ? 1 : 0, Count<XSharpParser.VoConversionExpressionContext>(bridged));
            Assert.Equal(conversion ? 0 : 1, Count<XSharpParser.MethodCallContext>(bridged));
        }

        /// <summary>A function of the source with the name of a type, called by it.</summary>
        [Theory]
        [InlineData("LONG")]
        [InlineData("WORD")]
        [InlineData("INT")]
        [InlineData("STRING")]
        [InlineData("USUAL")]
        public void OwnFunctionWithTypeName_IsCalled(string name)
        {
            foreach (var dialect in new[] { "FoxPro", "XPP", "Harbour" })
            {
                var bridged = AssertSameAsAntlr($"FUNCTION {name}(a)\r\nRETURN a\r\nFUNCTION F(x)\r\nRETURN {name}(x)\r\n", dialect);
                Assert.Equal(1, Count<XSharpParser.MethodCallContext>(bridged));
                Assert.Equal(0, Count<XSharpParser.VoConversionExpressionContext>(bridged));
            }
        }

        private static int Count<T>(LanguageService.SyntaxTree.Tree.IParseTree tree)
        {
            int count = tree is T ? 1 : 0;
            for (int i = 0; i < tree.ChildCount; i++)
            {
                count += Count<T>(tree.GetChild(i));
            }
            return count;
        }

        // ---------------------------------------------------------------- FoxPro: classes with initial values, CATCH TO, EXIT in TRY, [] calls

        /// <summary>FoxPro forms that the transformation handles itself: both parsers give the same tree and the same diagnostics.</summary>
        [Theory]
        [InlineData("DEFINE CLASS C AS Custom\r\nPROTECTED P\r\nP = 1\r\nQ = 2\r\nPUBLIC Q\r\nPROTECTED A, B\r\nA = 3\r\na = 4\r\nPROTECTED T AS INT\r\nT = 5\r\nENDDEFINE")]
        [InlineData("DEFINE CLASS C AS Custom\r\nPROTECTED FIELD F\r\nF = 1\r\nHIDDEN H\r\nH = 2\r\nN = 3\r\nENDDEFINE")]
        [InlineData("DEFINE CLASS C AS Custom\r\nN = 3\r\nPROCEDURE N_ASSIGN(v)\r\nENDPROC\r\nM = {|x| x + 1}\r\nENDDEFINE")]
        [InlineData("DEFINE CLASS C AS Custom\r\nN = 3\r\nPROTECTED PROCEDURE _InitProperties() AS VOID\r\nENDPROC\r\nENDDEFINE")]
        [InlineData("FUNCTION F() AS VOID\r\nLOCAL oErr\r\nTRY\r\nNOP\r\nCATCH TO oErr\r\n? oErr.Message\r\nENDTRY\r\nRETURN")]
        [InlineData("FUNCTION F() AS VOID\r\nTRY\r\nNOP\r\nCATCH TO oNew WHEN oNew.ErrorNo == 1\r\nTHROW\r\nCATCH TO oNew\r\nNOP\r\nFINALLY\r\nNOP\r\nENDTRY\r\nRETURN")]
        [InlineData("FUNCTION F() AS VOID\r\nPRIVATE pErr\r\nTRY\r\nNOP\r\nCATCH TO pErr WHEN pErr.ErrorNo == 1\r\nNOP\r\nENDTRY\r\nRETURN")]
        [InlineData("FUNCTION F() AS VOID\r\nLOCAL i AS INT\r\nFOR i := 1 TO 3\r\nTRY\r\nEXIT\r\nCATCH\r\nEXIT\r\nEND TRY\r\nNEXT\r\nRETURN")]
        [InlineData("FUNCTION F() AS VOID\r\nTRY\r\nEXIT\r\nCATCH\r\nNOP\r\nEND TRY\r\nRETURN")]
        [InlineData("FUNCTION F() AS VOID\r\nLOCAL o, n, u\r\nn = o.Item[1]\r\nu = o.M2[1, m.n] + o.Sub.Item[\"a\"]\r\no.ByRef[@n]\r\n=o.M1[5]\r\no.Remove[2]\r\nRETURN")]
        [InlineData("FUNCTION F() AS VOID\r\nVAR t := Custom{}\r\nt.Name = \"x\"\r\n? t.Name\r\nRETURN")]
        public void FoxTransformations_SameAsAntlr(string source)
        {
            foreach (var fox in new[] { "-", "+" })
            {
                var options = new[] { "memvar+", "allowdot+", "allowoldstyleassignments+", "vo15+", "lb+", "fox1" + fox, "fox2" + fox, "fox3" + fox };
                var antlr = Transformed(source + "\r\n", "FoxPro", "antlr", options);
                Assert.DoesNotContain("error XS", antlr);
                Assert.Equal(antlr, Transformed(source + "\r\n", "FoxPro", "xs", options));
            }
        }
    }
}
