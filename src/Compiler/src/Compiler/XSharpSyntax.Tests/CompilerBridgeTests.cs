//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Bridge;
using XSharp.Syntax.Shared;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The compiler's entry into the new parser: the green-tree bridge against ANTLR's tree for the
    /// same preprocessed tokens, the per-file fallback and the mode switch. Gate 2 (Bench --bridge-trees --gate) covers the corpora;
    /// these tests cover what the corpora no longer reach (a unit the bridge gives up on).
    /// </summary>
    public class CompilerBridgeTests
    {
        private static FrontEnd Run(string source)
        {
            var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor("VO", null, noStdDef: false));
            return fe;
        }

        private static XSharpParserRuleContext? TryParse(FrontEnd fe, out string? reason)
            => CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out reason, out _);

        private static List<ParseErrorData> SyntaxErrors(FrontEnd fe)
        {
            Assert.Null(CompilerBridge.TryParse(fe.Tokens, fe.Options, new List<PragmaOption>(), out _, out var errors));
            Assert.NotNull(errors);
            return errors!;
        }

        private static string Describe(ParseErrorData error)
        {
            var token = ((XTerminalNodeImpl)error.Node).Symbol;
            return error.Code + " " + token.Line + ":" + token.Column + " '" + token.Text + "' " + string.Join("|", error.Args);
        }

        [Fact]
        public void MergedTokens_BridgedTreeEqualsAntlr()
        {
            // '>' '>' merged into RSHIFT (generic close and shift), ']' '[' merged into one RBRKT (VO dimensions)
            var fe = Run("CLASS C\r\nEXPORT x AS List<List<INT>>\r\nEXPORT y := a[1][2] AS USUAL\r\nEND CLASS\r\nFUNCTION F() AS INT\r\nRETURN 1 >> 2\r\n");
            Assert.False(fe.AntlrError);
            Assert.False(fe.NewError);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        /// <summary>
        /// The operand of TYPEOF, SIZEOF, DEFAULT and NULL is a datatype (XSharp.g4 947, 948, 949, 933), also in the forms that no
        /// expression has: T?, T PTR, ARRAY OF T, (T1, T2) and the ranks behind generic arguments (one bracketed string in VO).
        /// </summary>
        [Theory]
        [InlineData("INT")]
        [InlineData("PTR")]
        [InlineData("INT[]")]
        [InlineData("STRING[][,]")]
        [InlineData("System.String[]")]
        [InlineData("global::System.String")]
        [InlineData("List<INT>")]
        [InlineData("List<INT>[]")]
        [InlineData("List<INT>[,]")]
        [InlineData("List<INT>[ ]")]
        [InlineData("List<INT>[][,]")]
        [InlineData("List<List<INT>[]>[]")]
        [InlineData("Dictionary<STRING, INT[]>[]")]
        [InlineData("System.Collections.Generic.List<INT>[]")]
        [InlineData("global::System.Collections.Generic.List<INT>[]")]
        [InlineData("List<INT>.Enumerator")]
        [InlineData("List<INT>.Enumerator[]")]
        [InlineData("List<INT>.Enumerator?")]
        [InlineData("INT?")]
        [InlineData("System.Int32?")]
        [InlineData("KeyValuePair<INT, INT>?")]
        [InlineData("INT PTR")]
        [InlineData("System.Int32 PTR")]
        [InlineData("ARRAY OF INT")]
        [InlineData("(INT, STRING)")]
        [InlineData("(A AS INT, B AS STRING[])")]
        [InlineData("TUPLE(INT, STRING)")]
        public void TypeOperand_BridgedTreeEqualsAntlr(string type)
        {
            foreach (var dialect in new[] { "Core", "VO" })
            {
                foreach (var op in new[] { "TYPEOF", "SIZEOF", "DEFAULT", "NULL" })
                {
                    // alone, with a member behind it, and as an argument in front of another one
                    var source = $"FUNCTION F() AS VOID\r\nx := {op}({type})\r\nG({op}({type}):Name, a[1])\r\nRETURN\r\n";
                    var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
                    Assert.False(fe.AntlrError, dialect + " " + source);
                    var bridged = TryParse(fe, out var reason);
                    Assert.True(bridged != null, dialect + " " + source + reason);
                    Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
                }
            }
        }

        [Theory]
        [InlineData("x := NULL()")]
        [InlineData("x := DEFAULT()")]
        [InlineData("x := NULL")]
        [InlineData("x := TYPEOF(Foo)")]
        [InlineData("x := Foo(a < b, c)")]
        [InlineData("x := Foo(a[1], b[2, 3])")]
        public void NoTypeOperand_BridgedTreeEqualsAntlr(string statement)
        {
            var fe = Run("FUNCTION F() AS VOID\r\n" + statement + "\r\nRETURN\r\n");
            Assert.False(fe.AntlrError);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        [Fact]
        public void NoFinalLineBreak_Bridged()
        {
            // the missing EOS at the end of the file leaves an error mark that reports nothing: no fallback
            var fe = Run("FUNCTION F() AS INT\r\nRETURN 1");
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        /// <summary>
        /// A member name in parentheses (XSharp.g4 #accessMemberWith: expr:(expr), the member of a late-bound access whose name the
        /// expression gives) and a late-bound member in parentheses followed by a call (#accessMemberLate: expr:&amp;(expr)()).
        /// </summary>
        [Theory]
        [InlineData("a:(b)")]
        [InlineData("a:(&b)")]
        [InlineData("a:(&b)()")]
        [InlineData("a:(&b[1])()")]
        [InlineData("a:(b)()")]
        [InlineData("a.(b)")]
        [InlineData("a:&(b)()")]
        [InlineData("a:&(b)[1]")]
        [InlineData("&(b)()")]
        [InlineData("x := a:(b)")]
        public void MemberNameInParentheses_BridgedTreeEqualsAntlr(string expression)
        {
            var fe = Run("FUNCTION F(a, b, x) AS USUAL\r\nRETURN " + expression + "\r\n");
            Assert.False(fe.AntlrError);
            Assert.False(fe.NewError);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        /// <summary>A macro of the full macro compiler (XSharp.g4 macroScript): the bridged context equals ANTLR's.</summary>
        [Theory]
        [InlineData("{|a, b| a + b}")]
        [InlineData("{ x => x * 2 }")]
        [InlineData("1 + 2")]
        [InlineData("a := 1, b := 2, a + b")]
        [InlineData("{|| 1} + 2")]
        [InlineData("1 // note")]
        [InlineData("CUSTOMER->NAME")]
        [InlineData("&cVar")]
        [InlineData("{|| M->x := 1}")]
        public void MacroScript_BridgedTreeEqualsAntlr(string macro)
        {
            var fe = FrontEnd.Run(macro, "macro.prg", ParserMacroScriptTests.MacroOptions());
            Assert.False(fe.AntlrError);
            Assert.False(fe.NewError);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, reason);
            Assert.IsType<XSharpParser.MacroScriptContext>(bridged);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        /// <summary>A codeblock with a statement block in a macro: the macro lexer has no statement keywords, so both parsers report
        /// a syntax error and the bridge does not take it.</summary>
        [Theory]
        [InlineData("{||\r\nLOCAL x := 1 AS INT\r\nRETURN x\r\n}")]
        [InlineData("{|a| \r\n ? a\r\n RETURN a + 1\r\n}")]
        [InlineData("{|a| \r\n QOut(a)\r\n RETURN a + 1\r\n}")]
        public void MacroScript_StatementBlock_ErrorWithBothParsers(string macro)
        {
            var fe = FrontEnd.Run(macro, "macro.prg", ParserMacroScriptTests.MacroOptions());
            Assert.True(fe.AntlrError);
            Assert.True(fe.NewError);
            Assert.Null(TryParse(fe, out _));
        }

        [Fact]
        public void SyntaxError_FallsBack()
        {
            var fe = Run("FUNCTION F() AS INT\r\nRETURN (1\r\n");
            Assert.Null(TryParse(fe, out var reason));
            Assert.Equal("the new parser reports a syntax error", reason);
        }

        [Fact]
        public void SyntaxErrors_AtTheCompilersTokens()
        {
            // a missing token is reported at the token where it was expected, skipped tokens at their first token, both with the
            // new parser's text (columns are 0-based, as the lexer counts them)
            var fe = Run("FUNCTION F() AS INT\r\nLOCAL x := (1 AS INT\r\nRETURN x\r\nFUNCTION G() AS INT\r\nRETURN 1 1\r\n");
            Assert.Equal(new[]
            {
                "ERR_SyntaxError 2:14 'AS' )",
                "ERR_UnexpectedToken 5:9 '1' 1",
            }, SyntaxErrors(fe).Select(Describe));
        }

        [Fact]
        public void SyntaxErrors_UnexpectedText_CodeOfTheFirstLineWithoutComments()
        {
            var fe = Run("FUNCTION F() AS INT\r\nRETURN 1 1  +2 // a comment\r\nFUNCTION G() AS INT\r\nRETURN 1 aaaaaaaaaa bbbbbbbbbb cccccccccc dddddddddd eeeeeeeeee\r\n");
            Assert.Equal(new[]
            {
                "ERR_UnexpectedToken 2:9 '1' 1 +2",
                "ERR_UnexpectedToken 4:9 'aaaaaaaaaa' aaaaaaaaaa bbbbbbbbbb cccccccccc dddddddddd ...",
            }, SyntaxErrors(fe).Select(Describe));
        }

        [Fact]
        public void SyntaxErrors_MissingAndUnexpectedAtOneToken_ReportedOnce()
        {
            // a line that is only a comma: the statement misses its start where the comma stands, and the comma is skipped
            var fe = Run("FUNCTION F() AS VOID\r\n,\r\nRETURN\r\n");
            Assert.Equal(new[] { "ERR_UnexpectedToken 2:0 ',' ," }, SyntaxErrors(fe).Select(Describe));
        }

        [Fact]
        public void SyntaxErrors_BehindTheLastToken_AtEndOfFile()
        {
            var fe = Run("FUNCTION F() AS INT\r\nRETURN (1");
            var errors = SyntaxErrors(fe);
            Assert.Single(errors);
            // the end of statement that the lexer adds at the end of the file: line 2, behind the 1, as the end-of-file token
            var token = ((XTerminalNodeImpl)errors[0].Node).Symbol;
            Assert.Equal((XSharpLexer.EOS, 2, 9), (token.Type, token.Line, token.Column));
        }

        [Fact]
        public void NotBridgedUnit_FallsBack_NextUnitIdentical()
        {
            // the bridge has no builder for attributes on a later type parameter: the class becomes a marker, and the cursor
            // moves over its tokens (two of them merged) to the function, which is identical again
            var source = "CLASS C<T, [Obsolete] U>\r\nEXPORT x AS List<List<INT>>\r\nEXPORT y := a[1][2] AS USUAL\r\nEND CLASS\r\nFUNCTION F() AS INT\r\nRETURN 1 >> 2\r\n";
            var fe = Run(source);
            Assert.False(fe.AntlrError);
            Assert.False(fe.NewError);
            Assert.Null(TryParse(fe, out var reason));
            Assert.StartsWith("not bridged: typeparameters", reason);

            var bridge = new ContextBridge(StreamTokens.From(fe.Tokens, out _)!, fe.Options);
            var bridged = (XSharpParser.SourceContext)bridge.BuildSource(fe.GreenRoot);
            Assert.Single(bridge.NotBridged);
            var antlr = (XSharpParser.SourceContext)fe.AntlrTree!;
            Assert.Equal(2, bridged._Entities.Count);
            Assert.IsAssignableFrom<INotBridgedUnit>(bridged._Entities[0]);
            Assert.Null(TreeCompare.CompareUnit(antlr._Entities[1], bridged._Entities[1]));
            Assert.Same(antlr.Stop, bridged.Stop);
        }

        /// <summary>
        /// An unbound generic type (XSharp.g4 genericArgumentList with only commas), and a cast to a tuple type without the keyword:
        /// the same tree as ANTLR in Core and VO.
        /// </summary>
        [Theory]
        [InlineData("x := TYPEOF(Dictionary<,>)")]
        [InlineData("x := TYPEOF(Func<,,>):Name")]
        [InlineData("x := TYPEOF(List< >)")]
        [InlineData("x := TYPEOF(System.Collections.Generic.Dictionary<,>)")]
        [InlineData("x := TYPEOF(global::System.Collections.Generic.Dictionary< , >)")]
        [InlineData("x := TYPEOF(Dictionary<,>.Enumerator)")]
        [InlineData("x := G(TYPEOF(Dictionary<,>), a < b, c)")]
        [InlineData("LOCAL y AS Dictionary<,>")]
        [InlineData("x := ((INT, STRING)) y")]
        [InlineData("x := ((INT, STRING)) y:Item")]
        [InlineData("x := ((INT, STRING)) y + 1")]
        [InlineData("x := ((INT, STRING)) (y)")]
        [InlineData("x := ((A AS INT, B AS STRING[])) G(1)")]
        [InlineData("x := ((INT, (List<INT>, STRING))) y")]
        [InlineData("x := (((INT, INT), STRING)) y")]
        [InlineData("G(((INT, STRING)) y, 1)")]
        [InlineData("x := ((INT, STRING)) (OBJECT) y")]
        [InlineData("x := ((INT, STRING)) NULL")]
        [InlineData("x := ((a, b))")]
        [InlineData("x := ((a, b)) + 1")]
        [InlineData("x := ((a, b)):ToString()")]
        [InlineData("x := ((a + b) * c)")]
        [InlineData("x := (((a)))")]
        public void UnboundGenericAndTupleCast_BridgedTreeEqualsAntlr(string statement)
        {
            foreach (var dialect in new[] { "Core", "VO" })
            {
                var source = "FUNCTION F() AS VOID\r\n" + statement + "\r\nRETURN\r\n";
                var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
                Assert.False(fe.AntlrError, dialect + " " + statement);
                var bridged = TryParse(fe, out var reason);
                Assert.True(bridged != null, dialect + " " + statement + ": " + reason);
                Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
            }
        }

        /// <summary>
        /// XSharp.g4 parameter, identifier: a type keyword is a parameter name in the dialects without TYPE(value) conversions, also
        /// without a type behind it (INT in F(INT) is the name). In the other dialects both parsers reject it.
        /// </summary>
        [Theory]
        [InlineData("FUNCTION F(date AS INT) AS INT\r\nRETURN date\r\n")]
        [InlineData("FUNCTION F(string AS INT, long REF INT) AS INT\r\nRETURN string + long\r\n")]
        [InlineData("FUNCTION F(array) AS USUAL\r\nRETURN array\r\n")]
        [InlineData("FUNCTION F(x AS INT, usual := 1 AS INT) AS INT\r\nRETURN usual\r\n")]
        [InlineData("FUNCTION F(code AS INT) AS INT\r\nRETURN code\r\n")]
        [InlineData("DELEGATE D(INT, x AS INT) AS VOID\r\n")]
        [InlineData("_DLL FUNCTION F(INT, STRING) AS INT PASCAL:USER32.F\r\n")]
        [InlineData("CLASS C\r\nMETHOD M(date AS INT) AS INT\r\nRETURN date\r\nEND CLASS\r\n")]
        public void TypeKeywordAsParameterName_SameAsAntlr(string source)
        {
            foreach (var dialect in new[] { "FoxPro", "XPP", "Harbour" })
            {
                var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
                Assert.False(fe.AntlrError, dialect + " " + source);
                var bridged = TryParse(fe, out var reason);
                Assert.True(bridged != null, dialect + " " + source + reason);
                Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
            }
            foreach (var dialect in new[] { "Core", "VO", "Vulcan" })
            {
                var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
                Assert.Equal(fe.AntlrError, fe.NewError);
                // CODE, short for CODEBLOCK, is a keyword only in the dialects that abbreviate keywords
                Assert.True(fe.AntlrError || source.Contains("(code AS"), dialect + " " + source);
            }
        }

        /// <summary>
        /// XSharp.g4 identifier: the names of codeblock, lambda and anonymous method parameters, variables, fields, type parameters
        /// and Windows API declarations follow the same rule as a parameter's (<see cref="TypeKeywordAsParameterName_SameAsAntlr"/>).
        /// A row runs in the dialects without TYPE(value) conversions, <paramref name="foxOnly"/> in FoxPro only, and the other
        /// dialects must agree about the error, unless the new parser accepts the row there (<paramref name="acceptedElsewhere"/>).
        /// </summary>
        [Theory]
        [InlineData("x := {|date| date}")]
        [InlineData("x := {|a, array| ALen(array)}")]
        [InlineData("x := {|string AS STRING| string}")]
        [InlineData("x := {|a AS INT, date REF INT| date}")]
        [InlineData("x := {date => date}")]
        [InlineData("x := {a, date => date}")]
        [InlineData("x := {date AS INT => date}")]
        [InlineData("x := {date, 1}")]
        [InlineData("x := DELEGATE(date AS INT) { date := 1 }")]
        [InlineData("x := DELEGATE(a AS INT, date REF INT) { date := 1 }")]
        [InlineData("FOREACH date AS INT IN y\r\nNEXT")]
        [InlineData("FOREACH date IN y\r\nNEXT")]
        [InlineData("FOREACH VAR date IN y\r\nNEXT")]
        [InlineData("FOR EACH date AS INT IN y\r\nNEXT", true)]
        [InlineData("FOR LOCAL date := 1 AS INT UPTO 3\r\nNEXT")]
        [InlineData("FOR LOCAL array := 1 AS INT UPTO 3\r\nNEXT")]
        [InlineData("STATIC LOCAL array AS INT")]
        [InlineData("BEGIN USING LOCAL array := y AS C\r\nEND USING")]
        [InlineData("LOCAL ARRAY array[3]", true)]
        [InlineData("VAR (date, b) := y", false, true)]                 // a call of a function named var
        [InlineData("LOCAL (a AS INT, date AS INT) := y")]
        [InlineData("LOCAL a, date AS INT")]
        [InlineData("LOCAL CONST date := 1 AS INT")]
        [InlineData("FIELD a, date IN string")]
        [InlineData("TRY\r\nx()\r\nCATCH date AS Exception\r\nEND TRY")]
        [InlineData("TRY\r\nx()\r\nCATCH date\r\nEND TRY")]
        [InlineData("TRY\r\nx()\r\nCATCH TO date\r\nEND TRY")]
        [InlineData("BEGIN SEQUENCE\r\nx()\r\nRECOVER USING date\r\nEND SEQUENCE")]
        [InlineData("SWITCH y\r\nCASE date AS C\r\nx()\r\nCASE string AS C WHEN TRUE\r\nx()\r\nEND SWITCH")]
        [InlineData("x := f(a, OUT date AS INT)")]
        [InlineData("x := FROM date IN y LET string := 1 SELECT date")]
        [InlineData("x := &date")]
        [InlineData("x := y:&date")]
        [InlineData("x := date::a")]
        // an alias (the lexer makes a name of a keyword in front of '->') and a work area in parentheses
        [InlineData("x := date->name")]
        [InlineData("x := date->(RecNo())")]
        [InlineData("x := date->&name")]
        [InlineData("date->name := 1")]
        [InlineData("x := FIELD->date")]
        [InlineData("x := FIELD->date->string")]
        [InlineData("x := M->date")]
        [InlineData("x := (date)->name")]
        [InlineData("x := (date)->&name")]
        [InlineData("x := cust->(date)->name")]
        [InlineData("x := (date)->(RecNo())")]
        [InlineData("x := (date)->name(1)")]
        [InlineData("x := (date)->a->b")]
        [InlineData("(date)->name := 1")]
        [InlineData("(date)->string += 1")]
        public void TypeKeywordAsName_SameAsAntlr(string statement, bool foxOnly = false, bool acceptedElsewhere = false)
            => TypeKeywordAsName("FUNCTION F() AS VOID\r\n" + statement + "\r\nRETURN\r\n", foxOnly, acceptedElsewhere);

        /// <summary><see cref="TypeKeywordAsName_SameAsAntlr"/> for the names outside a body.</summary>
        [Theory]
        [InlineData("CLASS C<date>\r\nEND CLASS")]
        [InlineData("CLASS C<T> WHERE date IS CLASS\r\nEND CLASS")]
        [InlineData("[A(date := 1)] CLASS C\r\nEND CLASS")]
        [InlineData("VOSTRUCT S\r\nMEMBER date AS INT\r\nMEMBER DIM string[3] AS INT")]
        [InlineData("DECLARE INTEGER date IN user32", true)]
        [InlineData("DECLARE date IN user32", true)]
        [InlineData("DECLARE INTEGER F IN date AS string INTEGER array, STRING @date", true)]
        [InlineData("CLASS C<[Attr] date>\r\nEND CLASS")]
        [InlineData("CLASS C\r\nMETHOD M([Attr] date AS INT) AS INT\r\nRETURN date\r\nEND CLASS")]
        [InlineData("CLASS C\r\nMETHOD M<[Attr] date>([A(1)] [B] string AS date, [Attr] array) AS INT\r\nRETURN 1\r\nEND CLASS")]
        [InlineData("STATIC date AS INT", false, true)]
        public void TypeKeywordAsEntityName_SameAsAntlr(string source, bool foxOnly = false, bool acceptedElsewhere = false)
            => TypeKeywordAsName(source + "\r\n", foxOnly, acceptedElsewhere);

        private static void TypeKeywordAsName(string source, bool foxOnly, bool acceptedElsewhere)
        {
            foreach (var dialect in foxOnly ? new[] { "FoxPro" } : new[] { "FoxPro", "XPP", "Harbour" })
            {
                var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
                Assert.False(fe.AntlrError, dialect + " " + source);
                var bridged = TryParse(fe, out var reason);
                Assert.True(bridged != null, dialect + " " + source + reason);
                Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
            }
            foreach (var dialect in new[] { "Core", "VO", "Vulcan" })
            {
                var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
                Assert.True(acceptedElsewhere ? fe.AntlrError && !fe.NewError : fe.AntlrError == fe.NewError, dialect + " " + source);
            }
        }

        /// <summary>
        /// XSharp.g4 namedArgument, varidentifier: the variable that an OUT argument declares can have the FoxPro M. prefix. Cast(OUT m.y
        /// AS INT) is a call, no cast.
        /// </summary>
        [Theory]
        [InlineData("x = f(OUT m.y AS INT)")]
        [InlineData("x = f(OUT VAR m.y)")]
        [InlineData("x = f(1, OUT m.date AS INT, OUT VAR M.string)")]
        [InlineData("x = o.f(OUT m.y AS INT, OUT VAR z)")]
        [InlineData("x = C{OUT m.y AS INT}")]
        [InlineData("x = Cast(x, OUT m.y AS INT) + CAST(x AS N)")]
        [InlineData("x = Cast(OUT VAR m.y)")]
        [InlineData("x = CAST(m.y AS C)")]
        // no declaration
        [InlineData("x = f(OUT m.y)")]
        [InlineData("x = f(OUT m.y.z)")]
        [InlineData("x = f(OUT m)")]
        [InlineData("x = f(OUT VAR m)")]
        [InlineData("x = f(OUT m AS INT)")]
        public void FoxOutArgumentWithMPrefix_BridgedTreeEqualsAntlr(string statement)
        {
            var source = "FUNCTION F(o, x)\r\n" + statement + "\r\nRETURN x\r\n";
            var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor("FoxPro", null, noStdDef: false));
            Assert.False(fe.AntlrError, statement);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, statement + ": " + reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        /// <summary>
        /// FoxPro: AND, OR and XOR behind (name) are the operator, not a variable of that name behind a cast (CanFollowCast in
        /// XSharpParserCode.cs). Behind a single type keyword the cast stays.
        /// </summary>
        [Theory]
        [InlineData("IF (o.Prop) AND (x)\r\nENDIF")]
        [InlineData("IF (o.Prop) OR (x)\r\nENDIF")]
        [InlineData("IF (o.Prop) XOR (x)\r\nENDIF")]
        [InlineData("x = (o.Prop) AND x OR (x) AND NOT (o.Prop)")]
        [InlineData("x = (o.Prop) .AND. (x)")]
        [InlineData("x = (INT) AND")]
        [InlineData("x = (INT) OR (1)")]
        public void FoxLogicalOperatorBehindParentheses_BridgedTreeEqualsAntlr(string statement)
        {
            var source = "FUNCTION F(o, x)\r\n" + statement + "\r\nRETURN x\r\n";
            var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor("FoxPro", null, noStdDef: false));
            Assert.False(fe.AntlrError, statement);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, statement + ": " + reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        /// <summary>
        /// The FoxPro CAST (XSharp.g4 primary #foxCastExpression), and what stays a name or a call: CAST is a soft keyword, only
        /// CAST(expr AS ...) is the cast.
        /// </summary>
        [Theory]
        // the type: a name or one of the type keywords, with a width and decimals
        [InlineData("x = CAST(x AS C)")]
        [InlineData("x = CAST(x AS C(10))")]
        [InlineData("x = cast(x as n(10, 2))")]
        [InlineData("x = CAST(x AS N(o.Width, 1 + 1))")]
        [InlineData("x = CAST(x AS CHAR(3)) + CAST(x AS CHARACTER) + CAST(x AS VARCHAR(5))")]
        [InlineData("x = CAST(x AS CURRENCY) + CAST(x AS FLOAT) + CAST(x AS INT) + CAST(x AS INTEGER) + CAST(x AS DOUBLE)")]
        [InlineData("x = CAST(x AS DATE) = CAST(x AS DATETIME)")]
        [InlineData("x = CAST(x AS M) + CAST(x AS MEMO)")]
        [InlineData("x = CAST(x AS FOO)")]
        // NULL and NOT NULL
        [InlineData("x = CAST(x AS I NULL)")]
        [InlineData("x = CAST(x AS I NOT NULL)")]
        [InlineData("x = CAST(x AS N(10, 2) NOT NULL)")]
        // the type from an expression
        [InlineData("x = CAST(x AS (cType))")]
        [InlineData("x = CAST(x AS (\"N(\" + o.Width + \")\") NULL)")]
        // the value
        [InlineData("x = CAST(CAST(x AS C(5)) AS N(5))")]
        [InlineData("x = CAST(Cast(x, 1) AS N(5))")]
        [InlineData("x = CAST(F({|a AS INT| a}, x) AS I)")]
        [InlineData("x = CAST({|a AS INT| a} AS C)")]
        [InlineData("x = CAST((x) AS C)")]
        [InlineData("x = CAST(x + 1 AS B) + 1")]
        [InlineData("x = CAST(x AS C).Length")]
        [InlineData("x = (INT) CAST(x AS N)")]
        [InlineData("x = o.Items[CAST(x AS I)]")]
        // the comma of a type argument list does not end the value
        [InlineData("x = CAST(Dictionary<INT, STRING>{} AS C)")]
        [InlineData("x = CAST(o:Get<INT, STRING>(1) AS I)")]
        [InlineData("x = CAST(f(OUT y AS INT) AS C)")]
        [InlineData("x = CAST(FROM i AS INT IN x SELECT i AS C)")]
        [InlineData("x = CAST(x ;\r\n AS N(10, ;\r\n 2) ;\r\n NOT NULL)")]
        [InlineData("CAST(x AS C)")]
        [InlineData("IF CAST(x AS L)\r\nENDIF")]
        // a name or a call
        [InlineData("x = Cast(1, 2)")]
        [InlineData("x = Cast(x)")]
        [InlineData("x = Cast()")]
        [InlineData("x = Cast(FROM i AS INT IN x SELECT i)")]
        [InlineData("x = Cast(FROM i IN x JOIN j AS INT IN o ON i EQUALS j SELECT i)")]
        [InlineData("x = Cast(x, FROM i AS INT IN x SELECT i)")]
        [InlineData("x = Cast(OUT y AS INT)")]
        [InlineData("x = Cast(OUT m.y AS INT)")]
        [InlineData("x = Cast(x, OUT y AS INT)")]
        [InlineData("x = Cast(OUT y AS INT, OUT z AS INT) + CAST(x AS N)")]
        [InlineData("x = Cast(x < 1, x > 2)")]
        [InlineData("x = o.Cast(x)")]
        [InlineData("x = o.Cast")]
        [InlineData("LOCAL cast\r\ncast = 1\r\nx = cast + cast.Value")]
        [InlineData("LOCAL cast AS INT\r\ncast := 1\r\ncast++")]
        [InlineData("x = {|cast| cast}")]
        [InlineData("x = Cast(x)\r\nLOCAL y AS INT")]
        public void FoxCast_BridgedTreeEqualsAntlr(string statement)
        {
            var source = "FUNCTION F(o, x)\r\n" + statement + "\r\nRETURN x\r\nFUNCTION Cast(cast)\r\nRETURN cast\r\n";
            var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor("FoxPro", null, noStdDef: false));
            Assert.False(fe.AntlrError, statement);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, statement + ": " + reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        [Theory]
        [InlineData("x = CAST(x AS)")]
        [InlineData("x = CAST(x AS C(")]
        [InlineData("x = CAST(x AS C()")]
        [InlineData("x = CAST(x AS C())")]
        [InlineData("x = CAST(x AS N(1, 2, 3))")]
        [InlineData("x = CAST(x AS ())")]
        [InlineData("x = CAST(x AS (c, d))")]
        [InlineData("x = CAST(x AS LOGIC)")]
        [InlineData("x = CAST(x AS System.String)")]
        [InlineData("x = CAST(x AS C NOT)")]
        [InlineData("x = CAST(x AS C, 1)")]
        [InlineData("x = CAST(x, 1 AS C)")]
        [InlineData("x = CAST(AS C)")]
        [InlineData("x = o.Cast(x AS C)")]
        public void FoxCast_SyntaxErrors(string statement)
        {
            var source = "FUNCTION F(o, x)\r\n" + statement + "\r\nRETURN x\r\n";
            var fe = FrontEnd.Run(source, "bridge.prg", LexParity.OptionsFor("FoxPro", null, noStdDef: false));
            Assert.True(fe.AntlrError, statement);
            Assert.True(fe.NewError, statement);
        }

        [Fact]
        public void FoxCast_OtherDialects_SyntaxError()
        {
            foreach (var dialect in new[] { "Core", "VO", "Vulcan", "XPP", "Harbour" })
            {
                var fe = FrontEnd.Run("FUNCTION F(x AS OBJECT) AS VOID\r\n? CAST(x AS C)\r\n", "bridge.prg", LexParity.OptionsFor(dialect, null, noStdDef: false));
                Assert.True(fe.AntlrError, dialect);
                Assert.True(fe.NewError, dialect);
            }
        }

        [Theory]
        [InlineData("x := TYPEOF(Dictionary<INT,>)")]
        [InlineData("x := TYPEOF(Dictionary<,INT>)")]
        [InlineData("x := ((INT)) ,")]
        public void UnboundGenericAndTupleCast_SyntaxErrors(string statement)
        {
            var fe = Run("FUNCTION F() AS VOID\r\n" + statement + "\r\nRETURN\r\n");
            Assert.True(fe.AntlrError);
            Assert.True(fe.NewError);
        }

        [Theory]
        [InlineData("CUSTOMER->NAME->CITY")]
        [InlineData("CUSTOMER->(nArea)->NAME")]
        [InlineData("CUSTOMER->(NAME)->(RecNo()) + 1")]
        [InlineData("(nArea)->(x)->(RecNo())")]
        [InlineData("(nArea)->A->B->C")]
        [InlineData("(nArea + 1)->A->B")]
        [InlineData("A->(B(1, (2)))->C")]
        [InlineData("FIELD->A->B->C")]
        [InlineData("FIELD->A->(RecNo())")]
        // FIELD in front: the field is read, the call applies to it
        [InlineData("FIELD->A()")]
        [InlineData("_FIELD->A(1) + 1")]
        [InlineData("FIELD->A->B()")]
        [InlineData("FIELD->A->B(1):ToString()")]
        [InlineData("FIELD->A->B(1)[2] := x")]
        [InlineData("FIELD->A->B(FIELD->C(1)) := 2")]
        [InlineData("FIELD->A->(B())")]
        [InlineData("FIELD->A->B->C()")]
        // a work area in front: the call is made in it
        [InlineData("A->B(1) + 1")]
        [InlineData("(A)->B(1)")]
        [InlineData("A->FIELD->B(1)")]
        [InlineData("M->A(1)")]
        [InlineData("MEMVAR->A(1)")]
        [InlineData("FIELD->&fld")]
        [InlineData("FIELD->A->&fld")]
        [InlineData("CUSTOMER->&fld")]
        [InlineData("CUSTOMER->&(fld)")]
        [InlineData("CUSTOMER->&fld[1]")]
        [InlineData("CUSTOMER->&fld:ToString()")]
        [InlineData("(nArea)->&fld")]
        [InlineData("(o:Area)->&fld + 1")]
        public void Alias_BridgedTreeEqualsAntlr(string expression)
        {
            var fe = Run("FUNCTION F(nArea, fld, x, o) AS USUAL\r\nRETURN " + expression + "\r\n");
            Assert.False(fe.AntlrError);
            Assert.False(fe.NewError);
            var bridged = TryParse(fe, out var reason);
            Assert.True(bridged != null, reason);
            Assert.Null(CompilerBridge.Verify(fe.AntlrTree!, bridged!));
        }

        [Fact]
        public void Alias_BehindACall_SyntaxError()
        {
            // the left side of '->' is an identifier or an expression in parentheses
            var fe = Run("FUNCTION F() AS USUAL\r\nRETURN A->B(1)->C\r\n");
            Assert.True(fe.AntlrError);
            Assert.Equal(new[] { "ERR_UnexpectedToken 2:14 '->' ->C" }, SyntaxErrors(fe).Select(Describe));
        }

        [Theory]
        [InlineData("xs", "Xs")]
        [InlineData("XS-Verify", "XsVerify")]
        [InlineData(" xs-facts ", "XsFacts")]
        [InlineData("antlr", "Antlr")]
        [InlineData("other", "Antlr")]
        [InlineData("", "Antlr")]
        public void ModeFor_Option(string value, string expected)
        {
            var options = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { ParserMode = value });
            Assert.Equal(expected, CompilerBridge.ModeFor(options).ToString());
        }

        [Theory]
        [InlineData("", null, "xs")]
        [InlineData("", "antlr", "antlr")]
        [InlineData("", "XS-Verify", "xs-verify")]
        [InlineData("xs-facts", "antlr", "xs-facts")]
        [InlineData("", "XS-Facts", "xs-facts")]
        [InlineData("antlr", "xs", "antlr")]
        [InlineData("xs", "antlr", "xs")]
        [InlineData("other", "antlr", "antlr")]
        [InlineData("other", "other", "xs")]
        public void Resolve_OptionThenEnvironmentThenXs(string option, string? environment, string expected)
        {
            Assert.Equal(expected, CompilerBridge.Resolve(option, n => n == "XSHARP_PARSER" ? environment : null));
        }

        /// <summary>The parser of the full macro compiler: XSHARP_MACRO_PARSER antlr, else the new parser (xs-verify too).</summary>
        [Theory]
        [InlineData(null, "xs")]
        [InlineData("antlr", "antlr")]
        [InlineData(" ANTLR ", "antlr")]
        [InlineData("xs", "xs")]
        [InlineData("xs-verify", "xs")]
        [InlineData("xs-facts", "xs")]
        [InlineData("foo", "xs")]
        public void ResolveMacro_FromEnvironment(string? environment, string expected)
        {
            Assert.Equal(expected, CompilerBridge.ResolveMacro(n => n == "XSHARP_MACRO_PARSER" ? environment : "antlr-wrong-variable"));
        }
    }
}
