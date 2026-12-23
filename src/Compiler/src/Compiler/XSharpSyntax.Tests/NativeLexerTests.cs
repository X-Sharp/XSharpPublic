//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The native lexer (<see cref="XsNativeLexer"/>) produces the token stream of <see cref="XSharpLexer"/>
    /// (type, channel, start and stop of every token without EOF) and the preprocessor flags the lexer sets, in every dialect.
    /// </summary>
    public class NativeLexerTests
    {
        private static readonly XSharpDialect[] s_dialects =
        {
            XSharpDialect.Core, XSharpDialect.VO, XSharpDialect.Vulcan, XSharpDialect.Harbour, XSharpDialect.XPP, XSharpDialect.FoxPro,
        };

        /// <summary>The parse options of a dialect as the IDE maps them; Vulcan (not an IDE dialect) by its X# option alone.</summary>
        private static XSharpParseOptions OptionsFor(XSharpDialect dialect)
        {
            var options = dialect == XSharpDialect.Vulcan
                ? XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = dialect })
                : XsIdeDocument.MapOptions(new IdeParseOptions { Dialect = dialect.ToString() });
            Assert.Equal(dialect, options.Dialect);
            return options;
        }

        private static IEnumerable<object[]> InEveryDialect(params string[] texts)
            => from text in texts from dialect in s_dialects select new object[] { dialect, text };

        /// <summary>The native tokens equal the non-EOF tokens of XSharpLexer, and the flags its HasPreprocessorTokens / HasPPIfdefs.</summary>
        private static void AssertSameAsAntlr(string text, XSharpParseOptions options)
        {
            var lexer = XSharpLexer.Create(text, "", options);
            var expected = lexer.GetTokenStream().GetTokens().Where(t => t.Type != XSharpLexer.Eof).ToList();
            var native = XsNativeLexer.LexThread(text, options);
            var actual = Enumerable.Range(0, native.Count)
                .Select(i => (native.Type[i], native.Channel[i], native.Start[i], native.Stop[i])).ToList();
            Assert.Equal(expected.Select(t => (t.Type, t.Channel, t.StartIndex, t.StopIndex)).ToList(), actual);
            Assert.Equal(lexer.HasPreprocessorTokens, (native.Flags & XsPpFlags.Any) != 0);
            var conditional = lexer.HasPPIfdefs || expected.Any(t => t.Type == XSharpLexer.PP_IF);
            Assert.Equal(conditional, (native.Flags & XsPpFlags.Conditional) != 0);
        }

        [Fact]
        public void Lex_Simple_Kinds()
        {
            var options = OptionsFor(XSharpDialect.Core);
            const string text = "x := 1\r\n";
            AssertSameAsAntlr(text, options);
            var tokens = XsNativeLexer.LexThread(text, options);
            var visible = Enumerable.Range(0, tokens.Count).Where(i => tokens.Channel[i] == 0)
                .Select(i => (tokens.Type[i], tokens.Start[i], tokens.Stop[i])).ToList();
            Assert.Equal(new[]
            {
                (XSharpLexer.ID, 0, 0),
                (XSharpLexer.ASSIGN_OP, 2, 3),
                (XSharpLexer.INT_CONST, 5, 5),
                (XSharpLexer.EOS, 6, 7),
            }, visible);
            Assert.Equal(XsPpFlags.None, tokens.Flags);
        }

        public static IEnumerable<object[]> Keywords() => InEveryDialect(
            "PROPERTY Get AS INT GET", "x := GET", "CLASS Foo INHERIT Bar\r\nEND CLASS\r\nENDCLASS\r\n", "o:Class := 1", "SELF.Value");

        [Theory, MemberData(nameof(Keywords))]
        public void Keywords_Positional_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        public static IEnumerable<object[]> Abbreviations() => InEveryDialect("FUNC f()\r\nRETU 1\r\n", "PROC p\r\n", "#comm X => Y\r\n");

        [Theory, MemberData(nameof(Abbreviations))]
        public void Abbreviations_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        public static IEnumerable<object[]> Numbers() => InEveryDialect(
            "1_000", "0x1F", "0b101", "1.5e3", "$12.5", "1.", "2020.12.31", "{^2020-01-01}");

        [Theory, MemberData(nameof(Numbers))]
        public void Numbers_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        /// <summary>Date and datetime literals {^...}, also malformed ones: the lexer decides where they end and which of the two they are.</summary>
        public static IEnumerable<object[]> DateLiterals() => InEveryDialect(
            // dates
            "{^2019-01-04}", "{^2019/01/04}", "{^2019.01.04}", "{^2019-1-4}", "{^2019-01/04}", "{^2019-01-04 }", "{^2019-01-04 \t }",
            // datetimes
            "{^2019-01-04 10:11:12}", "{^2019/01/04,10:11}", "{^2019/01/04, 10:11}", "{^2019-01-04T10:11:12}", "{^2019.01.04t10}",
            "{^2019-01-04\t10:11}", "{^2019-01-04 10:11 pm}", "{^2019-01-04 10:11PM}", "{^2019-01-04 10 am }", "{^2019-01-04 10:11:12.123}",
            // malformed
            "{^2019-01-04", "{^2019-01-04 10:11", "{^2019-01-04 10:11 pm", "{^2019-01-04\r\n}", "{^2019-01-04 x}", "{^2019-01-04, }",
            "{^2019-01-04T}", "{^2019-01-04 pm}", "{^2019 01 04}", "{^2019-01 04}", "{^2019-01-04-05}", "{^2019.01.04.05}", "{^2019/01/04/05}",
            "{^20190104}", "{^201901040506070809}", "{^2019-010405060708}", "{^2019-01-0405060708}", "{^2019--01}", "{^2019-01-04 10/11}",
            "{^2019-01-04 10:11 pm 12}", "{^2019-01-04 10:11, 12}", "{^2019-01-04 10-11}", "{^2019}", "{^-1}", "{^ 2019-01-04}", "{^x}",
            // in an expression
            "x = {^2019/01/04} + 1", "y = {{^2019-01-04 10:11}, {^2019.01.04}}", "{^2019-01-04 10:11} - {^2019-01-04}");

        [Theory, MemberData(nameof(DateLiterals))]
        public void DateLiterals_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        public static IEnumerable<object[]> Strings() => InEveryDialect(
            "\"a\"\"b\"", "'x'", "e\"\\n\"", "i\"{x}\"", "[bracket]", "c\"x\"", "\"open");

        [Theory, MemberData(nameof(Strings))]
        public void Strings_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        /// <summary>A '[' starts a string or an index: the value of a #define, behind STORE and a blank, and the neighbouring cases.</summary>
        public static IEnumerable<object[]> Brackets() => InEveryDialect(
            // #define
            "#define X [?*<>|]\r\n", "#define X[1]\r\n", "#define X \"a\" + [,] + [b]\r\n", "#define X [Done: ] + ;\r\n  [b ] + ;\r\n  [\"%\"]\r\n",
            "#define X a[1]\r\n", "#define X a [1]\r\n", "#define X(a) a[1]\r\n", "#define X {[a], [b]}[1]\r\n", "#define X [open\r\n", "#define [a]\r\n",
            "#define X RETURN [a]\r\n", "#undef X [a]\r\n", "#define X [a]\r\ny := x[1]\r\n", "x #define X [a]\r\n",
            // the other directives keep '[' as the bracket of an optional group
            "#command X [<a>] => Y([b], <a>)\r\n", "#define X [a]\r\n#xtranslate X [<a>] => Y\r\n", "#ifdef X [a]\r\n#endif\r\n",
            // STORE
            "STORE [\"] TO x\r\n", "store [x y] TO z\r\n", "Store\t['] TO x\r\n", "STORE[1] := 7\r\n", "STORE[1] = 7\r\n", "@@STORE [a] TO x\r\n",
            "x := STORE [1]\r\n", "o.STORE [1]\r\n", "y := 1\r\nSTORE [a] TO x\r\n", "y := 1 ; STORE [a] TO x\r\n", "IF x\r\nSTORE [a] TO y\r\nENDIF\r\n",
            "STORE ;\r\n[a] TO x\r\n", "STORES [1]\r\n", "STORE [open\r\n", "#command X => STORE [a] TO b\r\n",
            "\uFEFFSTORE [a] TO x\r\n");

        [Theory, MemberData(nameof(Brackets))]
        public void Brackets_SameAsAntlr(XSharpDialect dialect, string text)
        {
            var options = OptionsFor(dialect);
            AssertSameAsAntlr(text, options);
            AssertSameAsAntlr(text, (XSharpParseOptions)options.WithMacroScript(true));
            AssertSameAsAntlr(text, XSharpParseOptions.Default.WithXSharpSpecificOptions(
                new XSharpSpecificCompilationOptions { Dialect = dialect, ModernSyntax = true }));
        }

        public static IEnumerable<object[]> Comments() => InEveryDialect(
            "// x", "&& x", "* x\r\n", "NOTE x\r\n", "/* a\r\n b */ y", "/// doc\r\n");

        [Theory, MemberData(nameof(Comments))]
        public void Comments_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        public static IEnumerable<object[]> Continuations() => InEveryDialect("x := 1 ;\r\n  + 2\r\n", "; ;\r\n", ";\r\nx\r\n");

        [Theory, MemberData(nameof(Continuations))]
        public void Continuation_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        public static IEnumerable<object[]> DialectTexts() => InEveryDialect(
            "TEXT TO x\r\nabc\r\nENDTEXT\r\n", "m.x := THIS.y\r\n", "CLASS c\r\nEXPORTED:\r\nVAR y\r\n::y := 1\r\n");

        [Theory, MemberData(nameof(DialectTexts))]
        public void Dialect_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        public static IEnumerable<object[]> Directives() => InEveryDialect(
            "#ifdef X\r\n#endif\r\n", "  #define X 1\r\n", "x #define\r\n", "#xtranslate a => b\r\n",
            "#pragma options(\"memvar\", on)\r\n", "#pragma warnings(165, off)\r\n", "x := __VO2__\r\n");

        [Theory, MemberData(nameof(Directives))]
        public void Directives_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        public static IEnumerable<object[]> CtrlZ() => InEveryDialect("x := 1\r\n\x1Arest");

        [Theory, MemberData(nameof(CtrlZ))]
        public void CtrlZ_SameAsAntlr(XSharpDialect dialect, string text) => AssertSameAsAntlr(text, OptionsFor(dialect));

        [Fact]
        public void Flags_PragmaOptionsVsOther()
        {
            var options = OptionsFor(XSharpDialect.Core);
            var flags = XsNativeLexer.LexThread("#pragma options(\"az\", on)\r\n", options).Flags;
            Assert.True((flags & XsPpFlags.PragmaOptions) != 0);
            Assert.True((flags & XsPpFlags.PragmaOther) == 0);
            flags = XsNativeLexer.LexThread("#pragma warnings(165, off)\r\n", options).Flags;
            Assert.True((flags & XsPpFlags.PragmaOther) != 0);
            Assert.True((flags & XsPpFlags.PragmaOptions) == 0);
        }

        public static IEnumerable<object[]> DirectiveKinds()
            => from entry in new (string Text, XsPpFlags Flag)[]
               {
                   ("#command X => Y\r\n", XsPpFlags.Udc),
                   ("#xtranslate a => b\r\n", XsPpFlags.Udc),
                   ("#include \"x.vh\"\r\n", XsPpFlags.Include),
                   ("#undef X\r\n", XsPpFlags.Undef),
                   ("#text x\r\n", XsPpFlags.Text),
                   ("#error x\r\n", XsPpFlags.Message),
                   ("#warning x\r\n", XsPpFlags.Message),
                   ("#stdout x\r\n", XsPpFlags.Message),
                   ("#line 10\r\n", XsPpFlags.Line),
                   ("#nullable enable\r\n", XsPpFlags.Nullable),
                   ("#define X 1\r\n", XsPpFlags.Define),
                   ("#region r\r\n", XsPpFlags.Region),
                   ("#endregion\r\n", XsPpFlags.Region),
                   ("x := __VO2__\r\n", XsPpFlags.Macro),
               }
               from dialect in s_dialects
               select new object[] { dialect, entry.Text, (int)entry.Flag };

        /// <summary>Each directive kind sets <see cref="XsPpFlags.Any"/> and exactly its own flag.</summary>
        [Theory, MemberData(nameof(DirectiveKinds))]
        public void Flags_PerDirectiveKind(XSharpDialect dialect, string text, int flag)
        {
            var options = OptionsFor(dialect);
            AssertSameAsAntlr(text, options);
            Assert.Equal(XsPpFlags.Any | (XsPpFlags)flag, XsNativeLexer.LexThread(text, options).Flags);
        }

        public static IEnumerable<object[]> AllDialects() => s_dialects.Select(d => new object[] { d });

        [Theory, MemberData(nameof(AllDialects))]
        public void Keywords_ReadFromLexerTables(XSharpDialect dialect)
        {
            var options = OptionsFor(dialect);
            var lexer = XSharpLexer.Create("", "", options);
            var keywords = XsNativeKeywords.For(options);
            foreach (var entry in lexer.KwIds)
            {
                foreach (var key in new[] { entry.Key, entry.Key.ToUpperInvariant(), entry.Key.ToLowerInvariant() })
                {
                    var source = " " + key + " ";
                    Assert.True(keywords.TryKeyword(source, 1, key.Length, out var type), key);
                    Assert.Equal(entry.Value, type);
                }
            }
            foreach (var entry in lexer.SymPPIds)
            {
                foreach (var key in new[] { entry.Key, entry.Key.ToLowerInvariant() })
                {
                    Assert.True(keywords.TryDirective(key, 0, key.Length, out var type), key);
                    Assert.Equal(entry.Value, type);
                }
            }
            Assert.False(keywords.TryKeyword("notakeyword", 0, "notakeyword".Length, out _));
            Assert.False(keywords.TryKeyword("xx", 0, 1, out _));
        }
    }
}
