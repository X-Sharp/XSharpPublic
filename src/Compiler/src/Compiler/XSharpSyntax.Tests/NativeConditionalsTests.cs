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
    /// The native conditionals pass (<see cref="XsNativeConditionals"/>) marks the same tokens DEFOUT as
    /// <c>XSharpPreprocessor</c> in ConditionalsOnly mode (<c>XsTokenAdapter.LexFileTokens</c>), or names the reason it stops.
    /// </summary>
    public class NativeConditionalsTests
    {
        private static readonly string[] s_dialects = { "Core", "VO", "XPP", "Harbour", "FoxPro" };

        private static XSharpParseOptions Options(string dialect, params string[] values)
            => XsIdeAdapter.ParseOptionsFor(dialect, new[] { "nostddefs+" }.Concat(values).ToList());

        /// <summary>Runs the native pass (no include handler) over the native tokens of <paramref name="text"/>.</summary>
        private static (XsLexRoute Route, int[] Channels, XsNativeTokens Tokens) RunNative(string text, XSharpParseOptions options)
        {
            var tokens = XsNativeLexer.LexThread(text, options);
            var state = XsDefineState.Initial(options, XsTokenAdapter.PreprocessorFileName(""));
            var route = XsNativeConditionals.Run(text, tokens, state, includes: null);
            return (route, tokens.Channel.Take(tokens.Count).ToArray(), tokens);
        }

        /// <summary>The channels of today's path (the adapter's ConditionalsOnly preprocessor run), EOF excluded.</summary>
        private static (int[] Channels, bool Failed) AntlrChannels(string text, XSharpParseOptions options)
        {
            var tokens = XsTokenAdapter.LexFileTokens(text, options, "", conditionalsOnly: true, out _, out var failed);
            return (tokens.Where(t => t.Type != XSharpLexer.Eof).Select(t => t.Channel).ToArray(), failed);
        }

        /// <summary>The native pass runs to the end and its channels equal the adapter's.</summary>
        private static XsNativeTokens AssertChannelsEqualAntlr(string text, XSharpParseOptions options)
        {
            var (expected, failed) = AntlrChannels(text, options);
            Assert.False(failed);
            var native = RunNative(text, options);
            Assert.Equal(XsLexRoute.Native, native.Route);
            Assert.Equal(expected, native.Channels);
            return native.Tokens;
        }

        /// <summary>
        /// Either as <see cref="AssertChannelsEqualAntlr"/>, or the pass stops with <see cref="XsLexRoute.AntlrIfExpression"/>
        /// exactly where today's preprocessor fails (an #if that reads a macro name lexed as an identifier throws there).
        /// </summary>
        private static void AssertChannelsEqualAntlrOrFailure(string text, XSharpParseOptions options)
        {
            var (expected, failed) = AntlrChannels(text, options);
            var native = RunNative(text, options);
            if (failed)
            {
                Assert.Equal(XsLexRoute.AntlrIfExpression, native.Route);
            }
            else
            {
                Assert.Equal(XsLexRoute.Native, native.Route);
                Assert.Equal(expected, native.Channels);
            }
        }

        private static int ChannelOf(XsNativeTokens tokens, string text, string tokenText, int occurrence = 0)
        {
            int seen = 0;
            for (int i = 0; i < tokens.Count; i++)
            {
                if (string.CompareOrdinal(text, tokens.Start[i], tokenText, 0, tokenText.Length) == 0
                    && tokens.Stop[i] - tokens.Start[i] + 1 == tokenText.Length && seen++ == occurrence)
                {
                    return tokens.Channel[i];
                }
            }
            throw new ArgumentException("token not found: " + tokenText);
        }

        public static IEnumerable<object[]> IfdefElseEndif() => new[]
        {
            "#ifdef A\r\nx\r\n#endif\r\ny\r\n",
            "#ifndef A\r\nx\r\n#endif\r\ny\r\n",
            "#ifdef A\r\nx := 1 // c\r\n#else\r\ny\r\n#endif\r\n",
            "#ifndef A\r\nx\r\n#else\r\n/* c */ y ; z\r\n#endif\r\n",
            "  #ifdef A\r\nx /* a\r\nb */ y\r\n  #else\r\nz\r\n  #endif\r\n",
            "#ifdef A\r\nx ;\r\n  y\r\n#endif\r\n\r\nz\r\n",
            "#define A\r\n#ifdef A\r\nx\r\n#else\r\ny\r\n#endif\r\n",
            "#ifdef A // comment\r\n/// <summary>doc</summary>\r\nx\r\n#endif\r\n#region R\r\ny\r\n#endregion\r\n",
        }.Select(s => new object[] { s });

        [Theory, MemberData(nameof(IfdefElseEndif))]
        public void Conditionals_IfdefElseEndif_SameAsAntlr(string text)
        {
            foreach (var dialect in s_dialects)
            {
                AssertChannelsEqualAntlr(text, Options(dialect));
            }
        }

        public static IEnumerable<object[]> NestedInactiveParent() => new[]
        {
            "#ifdef U\r\n#ifdef V\r\nx\r\n#endif\r\ny\r\n#endif\r\nz\r\n",
            "#ifdef U\r\n#ifndef V\r\nx\r\n#else\r\ny\r\n#endif\r\n#endif\r\n",
            // the preprocessor evaluates #if under an inactive parent and pushes its value: x stays active
            "#ifdef U\r\n#if 1\r\nx\r\n#endif\r\n#endif\r\n",
            "#ifdef U\r\n#if 1\r\nx\r\n#else\r\ny\r\n#endif\r\nz\r\n#endif\r\n",
            "#ifndef U\r\n#ifdef V\r\nx\r\n#else\r\ny\r\n#endif\r\n#else\r\nz\r\n#endif\r\n",
            "#ifdef U\r\n#define A\r\n#endif\r\n#ifdef A\r\nx\r\n#endif\r\n",
            "#define A\r\n#ifdef U\r\n#undef A\r\n#endif\r\n#ifdef A\r\nx\r\n#endif\r\n",
            "#ifdef U\r\n#include \"nothere.xh\"\r\n#command FOO => BAR\r\n#pragma options(\"memvar\", on)\r\n=> x\r\ny\r\n#endif\r\n",
        }.Select(s => new object[] { s });

        [Theory, MemberData(nameof(NestedInactiveParent))]
        public void Conditionals_Nested_InactiveParent_SameAsAntlr(string text)
        {
            foreach (var dialect in s_dialects)
            {
                AssertChannelsEqualAntlr(text, Options(dialect));
            }
        }

        [Fact]
        public void Conditionals_DefineUndef_SameAsAntlr()
        {
            const string text = "#define A\r\n#ifdef A\r\nx\r\n#endif\r\n#undef A\r\n#ifdef A\r\ny\r\n#endif\r\n";
            foreach (var dialect in s_dialects)
            {
                var tokens = AssertChannelsEqualAntlr(text, Options(dialect));
                Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(tokens, text, "x"));
                Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(tokens, text, "y"));
                Assert.Equal(XSharpLexer.PREPROCESSORCHANNEL, ChannelOf(tokens, text, "#endif", 0));
                Assert.Equal(XSharpLexer.PREPROCESSORCHANNEL, ChannelOf(tokens, text, "#endif", 1));
            }
        }

        [Theory]
        [InlineData("#endif\r\nx\r\n")]
        [InlineData("#ifdef A\r\nx\r\n")]
        [InlineData("#ifdef A\r\n#else\r\n#else\r\nx\r\n#endif\r\n")]
        [InlineData("#ifdef\r\nx\r\n#endif\r\n")]
        [InlineData("#ifdef 1\r\nx\r\n#endif\r\n")]
        [InlineData("#else\r\nx\r\n#endif\r\ny\r\n")]
        [InlineData("#ifdef \"A\"\r\nx\r\n#endif\r\ny\r\n")]
        [InlineData("#ifdef A B\r\nx\r\n#endif\r\n")]
        [InlineData("#elif 1\r\nx\r\n")]
        public void Conditionals_Unbalanced_SameAsAntlr(string text)
        {
            foreach (var dialect in s_dialects)
            {
                AssertChannelsEqualAntlr(text, Options(dialect));
            }
        }

        [Theory]
        [InlineData("1")]
        [InlineData("0")]
        [InlineData("A")]
        [InlineData("!A")]
        [InlineData("A .AND. B")]
        [InlineData("A || C")]
        [InlineData("__VO2__")]
        [InlineData("__DIALECT_VO__")]
        [InlineData("2 > 1")]
        [InlineData("(A)")]
        [InlineData("A == 1")]
        public void Conditionals_IfExpressions_SameAsAntlr(string expression)
        {
            var text = "#define A 1\r\n#define B\r\n#if " + expression + "\r\nx\r\n#else\r\ny\r\n#endif\r\n";
            AssertChannelsEqualAntlr(text, Options("Core"));
            AssertChannelsEqualAntlr(text, Options("VO"));
        }

        /// <summary>Forms the evaluator reproduces beyond the plain subset, each checked against the preprocessor.</summary>
        [Theory]
        [InlineData("")]                        // no expression: false
        [InlineData("B")]                       // empty define: no expression
        [InlineData("1 .AND.")]                 // a missing operand at the end: false
        [InlineData("1 .OR. 1 .AND.")]
        [InlineData("1 +")]
        [InlineData("!B")]
        [InlineData("1 .AND. __VO2__")]         // macros are invisible to the expression parser
        [InlineData("A B")]                     // a literal after the expression: false
        [InlineData("1 1 .OR. 1")]
        [InlineData("-1")]                      // unary minus does not negate
        [InlineData("-1 == 1")]
        [InlineData("0 - 1")]
        [InlineData("-0")]
        [InlineData("!A == 1")]                 // ! binds below the relational operators
        [InlineData("!0 .AND. 0")]
        [InlineData("!1 .OR. 1")]
        [InlineData("1 .AND. 0 .OR. 1")]
        [InlineData("1 .XOR. 1")]
        [InlineData("1 .and. .not. 0")]
        [InlineData("2 - 3 * 0")]
        [InlineData("7 / 2 == 3")]
        [InlineData("5 % 3 == 2")]
        [InlineData("1/0")]                     // division by zero: false
        [InlineData("1 % 0 .OR. 1")]
        [InlineData("0x0A == 10")]
        [InlineData("1L")]
        [InlineData("1 < 2 < 3")]
        [InlineData("0 == 0 == 1")]
        [InlineData(".F. == .F.")]
        [InlineData(".T. = 1")]
        [InlineData("1 # 2")]
        [InlineData("1 <> 2")]
        [InlineData("1 != 2")]
        [InlineData("1 && 0")]
        [InlineData("0 || 1")]
        [InlineData("\"abc\"")]
        [InlineData("\"\"")]
        [InlineData("\"a\" < \"b\"")]
        [InlineData("\"a\" = \"a\"")]
        [InlineData("1 == \"1\"")]
        [InlineData("(1 .AND. 0) .OR. 1")]
        [InlineData("((0))")]
        [InlineData("1 // comment")]
        [InlineData("A * A == 1")]
        [InlineData(".T. + .T.")]
        public void Conditionals_ExpressionForms_SameAsAntlr(string expression)
        {
            var text = "#define A 1\r\n#define B\r\n#if " + expression + "\r\nx\r\n#else\r\ny\r\n#endif\r\n";
            foreach (var dialect in s_dialects)
            {
                AssertChannelsEqualAntlr(text, Options(dialect));
            }
        }

        [Theory]
        [InlineData("#if(1)\r\nx\r\n#endif\r\n")]                       // no white space after #if: no expression
        [InlineData("#if\t0\r\nx\r\n#else\r\ny\r\n#endif\r\n")]
        [InlineData("#define A 1 + 1\r\n#if A * 2 == 4\r\nx\r\n#endif\r\n")]
        [InlineData("#define A 2\r\n#if A * A == 4\r\nx\r\n#endif\r\n")]
        [InlineData("#define A\r\n#undef A\r\n#if A\r\nx\r\n#endif\r\n")]
        // a define whose value is another define
        [InlineData("#define RAW 0\r\n#define MODE RAW\r\n#if MODE\r\nx\r\n#else\r\ny\r\n#endif\r\n")]
        [InlineData("#define MODE RAW\r\n#define RAW COOKED + 1\r\n#define COOKED 1\r\n#if MODE == 2\r\nx\r\n#else\r\ny\r\n#endif\r\n")]
        [InlineData("#define B 1\r\n#define A B + B\r\n#if A == 2\r\nx\r\n#endif\r\n")]
        [InlineData("#define EMPTY\r\n#define A EMPTY\r\n#if A\r\nx\r\n#endif\r\n")]
        public void Conditionals_IfLines_SameAsAntlr(string text)
        {
            foreach (var dialect in s_dialects)
            {
                AssertChannelsEqualAntlr(text, Options(dialect));
            }
        }

        [Theory]
        [InlineData("__LINE__ > 1", (int)XsLexRoute.AntlrVolatileMacro)]
        [InlineData("__FILE__", (int)XsLexRoute.AntlrVolatileMacro)]
        [InlineData("__ENTITY__ == \"\"", (int)XsLexRoute.AntlrVolatileMacro)]
        [InlineData("Foo(1)", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("__VO2__ .OR. 1", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData(".AND. 1", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("1U", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("0xFFFFFFFF", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("3000000000 > 1", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("1.5", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("(1, 0)", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("1 & 1", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("2 ^ 2", (int)XsLexRoute.AntlrIfExpression)]
        [InlineData("C", (int)XsLexRoute.Native)]
        public void Conditionals_IfUnsupported_Routes(string expression, int routeValue)
        {
            var route = (XsLexRoute)routeValue;
            var text = "#define A FOO\r\n#if " + expression + "\r\nx\r\n#endif\r\n";
            Assert.Equal(route, RunNative(text, Options("Core")).Route);
            if (route == XsLexRoute.Native)
            {
                AssertChannelsEqualAntlr(text, Options("Core"));
            }
            // an unsupported #if under an inactive parent still stops the pass: the preprocessor evaluates it
            Assert.Equal(route, RunNative("#ifdef U\r\n" + text + "#endif\r\n", Options("Core")).Route);
            // a define whose value is an undefined name: the name stays in the expression
            Assert.Equal(XsLexRoute.AntlrIfExpression, RunNative("#define A FOO\r\n#if A\r\nx\r\n#endif\r\n", Options("Core")).Route);
        }

        [Theory]
        [InlineData("#define A A\r\n#if A\r\nx\r\n#endif\r\n", "")]
        [InlineData("#define A B\r\n#define B A\r\n#if A\r\nx\r\n#endif\r\n", "")]
        [InlineData("#define A b\r\n#define B a\r\n#if A\r\nx\r\n#endif\r\n", "vo8+")]      // case insensitive defines
        public void Conditionals_IfRecursiveDefine_Ends(string text, string option)
        {
            var options = option == "" ? Options("VO") : Options("VO", option);
            Assert.Equal(XsLexRoute.AntlrIfExpression, RunNative(text, options).Route);
        }

        public static IEnumerable<object[]> MacroOptions()
            => from dialect in s_dialects from memvar in new[] { false, true } select new object[] { dialect, memvar };

        [Theory, MemberData(nameof(MacroOptions))]
        public void Macros_SameAsPreprocessor(string dialect, bool memvar)
        {
            var options = memvar ? Options(dialect, "memvar+") : Options(dialect);
            var macros = XsNativeMacros.For(options, XsTokenAdapter.PreprocessorFileName(""));
            Assert.NotEmpty(macros);
            foreach (var name in macros.Keys.Where(n => !XsNativeMacros.IsVolatile(n)))
            {
                AssertChannelsEqualAntlr("#ifdef " + name + "\r\nx\r\n#else\r\ny\r\n#endif\r\n", options);
                AssertChannelsEqualAntlr("#ifndef " + name + "\r\nx\r\n#else\r\ny\r\n#endif\r\n", options);
                AssertChannelsEqualAntlrOrFailure("#if " + name + "\r\nx\r\n#else\r\ny\r\n#endif\r\n", options);
                AssertChannelsEqualAntlrOrFailure("#if .NOT. " + name + "\r\nx\r\n#else\r\ny\r\n#endif\r\n", options);
            }
            // with the VO compatible preprocessor (vo8) #ifdef reads the macro's value
            var vo8 = memvar ? Options(dialect, "memvar+", "vo8+") : Options(dialect, "vo8+");
            foreach (var name in XsNativeMacros.For(vo8, XsTokenAdapter.PreprocessorFileName("")).Keys)
            {
                AssertChannelsEqualAntlr("#ifdef " + name + "\r\nx\r\n#else\r\ny\r\n#endif\r\n", vo8);
            }
        }

        [Fact]
        public void Macros_Volatile()
        {
            foreach (var name in new[] { "__FILE__", "__MODULE__", "__SRCLOC__", "__LINE__", "__DATE__", "__DATETIME__", "__TIME__", "__UTCTIME__",
                "__ENTITY__", "__FUNCTION__", "__FUNCTIONS__", "__SIG__", "__line__" })
            {
                Assert.True(XsNativeMacros.IsVolatile(name), name);
            }
            Assert.False(XsNativeMacros.IsVolatile("__VO2__"));
            Assert.False(XsNativeMacros.IsVolatile("__DIALECT__"));
        }

        [Theory]
        [InlineData("Core")]
        [InlineData("VO")]
        public void Conditionals_DefineCase_SameAsAntlr(string dialect)
        {
            const string text = "#define abc\r\n#ifdef ABC\r\nx\r\n#endif\r\n";
            var tokens = AssertChannelsEqualAntlr(text, Options(dialect));
            Assert.Equal(XSharpLexer.DEFOUTCHANNEL, ChannelOf(tokens, text, "x"));
            // vo8: the defines compare as /cs does (case insensitive without it)
            tokens = AssertChannelsEqualAntlr(text, Options(dialect, "vo8+"));
            Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(tokens, text, "x"));
        }

        [Theory]
        [InlineData("#define F FALSE\r\n#ifdef F\r\nx\r\n#endif\r\n")]
        [InlineData("#define Z 0\r\n#ifdef Z\r\nx\r\n#endif\r\n#ifndef Z\r\ny\r\n#endif\r\n")]
        [InlineData("#define N 2\r\n#ifdef N\r\nx\r\n#endif\r\n")]
        [InlineData("#define N 0 1\r\n#ifdef N\r\nx\r\n#endif\r\n")]
        public void Conditionals_Vo8Ifdef_SameAsAntlr(string text)
        {
            AssertChannelsEqualAntlr(text, Options("VO", "vo8+"));
            AssertChannelsEqualAntlr(text, Options("VO"));
        }

        [Fact]
        public void Conditionals_Vo8IfdefSuffixedInt_Routes()
        {
            // the preprocessor throws on Convert.ToInt64("1L"): today's path fails, the native pass names the reason
            const string text = "#define N 1L\r\n#ifdef N\r\nx\r\n#endif\r\n";
            Assert.True(AntlrChannels(text, Options("VO", "vo8+")).Failed);
            Assert.Equal(XsLexRoute.AntlrIfExpression, RunNative(text, Options("VO", "vo8+")).Route);
        }

        [Theory]
        [InlineData("#text\r\nx\r\n#endtext\r\n", (int)XsLexRoute.AntlrText)]
        [InlineData("#include \"a.xh\"\r\nx\r\n", (int)XsLexRoute.AntlrInclude)]
        [InlineData("#ifdef U\r\n#include \"a.xh\"\r\n#endif\r\nx\r\n", (int)XsLexRoute.Native)]
        [InlineData("#include\r\nx\r\n", (int)XsLexRoute.Native)]
        [InlineData("#include A\r\nx\r\n", (int)XsLexRoute.Native)]
        public void Conditionals_OtherDirectives_Routes(string text, int route)
            => Assert.Equal((XsLexRoute)route, RunNative(text, Options("Core")).Route);

        private sealed class RecordingIncludes : IXsIncludeHandler
        {
            internal readonly List<(string Name, int Index)> Calls = new List<(string, int)>();
            internal XsLexRoute Result = XsLexRoute.Native;

            public XsLexRoute Include(string includeName, int tokenIndex, XsDefineState state, XsPpConditions conditions)
            {
                Calls.Add((includeName, tokenIndex));
                state.Define("FROMINCLUDE", Array.Empty<XsPpValue>());
                return Result;
            }

            public void Pragma(string source, XsNativeTokens tokens, List<int> line)
            {
            }

            public XsDirectiveSink? Directives => null;
        }

        [Fact]
        public void Conditionals_IncludeHandler_CalledForActiveIncludes()
        {
            const string text = "#ifdef U\r\n#include \"skipped.xh\"\r\n#endif\r\n#include \"a.xh\"\r\n#ifdef FROMINCLUDE\r\nx\r\n#endif\r\n";
            var options = Options("Core");
            var tokens = XsNativeLexer.LexThread(text, options);
            var handler = new RecordingIncludes();
            var route = XsNativeConditionals.Run(text, tokens, XsDefineState.Initial(options, "x.prg"), handler);
            Assert.Equal(XsLexRoute.Native, route);
            var call = Assert.Single(handler.Calls);
            Assert.Equal("a.xh", call.Name);
            Assert.Equal("\"a.xh\"", text.Substring(tokens.Start[call.Index], tokens.Stop[call.Index] - tokens.Start[call.Index] + 1));
            Assert.Equal(XSharpLexer.DefaultTokenChannel, ChannelOf(tokens, text, "x"));

            handler = new RecordingIncludes { Result = XsLexRoute.AntlrIncludeText };
            tokens = XsNativeLexer.LexThread(text, options);
            Assert.Equal(XsLexRoute.AntlrIncludeText, XsNativeConditionals.Run(text, tokens, XsDefineState.Initial(options, "x.prg"), handler));
        }

        [Fact]
        public void DefineState_CloneAndFingerprint()
        {
            var options = Options("Core").WithPreprocessorSymbols("DEBUG", "X");
            var state = XsDefineState.Initial(options, "x.prg");
            Assert.True(state.IsDefined("DEBUG"));
            Assert.True(state.IsDefined("X"));
            Assert.False(state.IsDefined("x"));
            Assert.True(state.TryGetValue("X", out var value));
            Assert.Empty(value);
            var clone = state.Clone();
            Assert.Equal(state.Fingerprint(), clone.Fingerprint());
            clone.Define("Y", new[] { new XsPpValue(XSharpLexer.INT_CONST, "1") });
            clone.Undefine("X");
            Assert.False(state.IsDefined("Y"));
            Assert.True(state.IsDefined("X"));
            Assert.NotEqual(state.Fingerprint(), clone.Fingerprint());
            var other = XsDefineState.Initial(options, "x.prg");
            other.Undefine("X");
            other.Define("Y", new[] { new XsPpValue(XSharpLexer.INT_CONST, "1") });
            Assert.Equal(clone.Fingerprint(), other.Fingerprint());
            // __DEBUG__ follows the DEBUG symbol
            Assert.True(XsNativeMacros.For(options, "x.prg").ContainsKey("__DEBUG__"));
            Assert.False(XsNativeMacros.For(Options("Core"), "x.prg").ContainsKey("__DEBUG__"));
            // vo8: case insensitive defines
            var vo8 = XsDefineState.Initial(Options("VO", "vo8+"), "x.prg");
            vo8.Define("abc", Array.Empty<XsPpValue>());
            Assert.True(vo8.IsDefined("ABC"));
        }
    }
}
