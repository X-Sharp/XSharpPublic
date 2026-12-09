//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.Ide;
using XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The ANTLR tokens produced from the native lexer (<see cref="XsAntlrTokens"/>) equal those of
    /// <see cref="XSharpLexer"/> with its token factory: every property of every token, the three preprocessor flags, in every
    /// dialect.
    /// </summary>
    public class AntlrTokenProducerTests
    {
        private static readonly XSharpDialect[] s_dialects =
        {
            XSharpDialect.Core, XSharpDialect.VO, XSharpDialect.Vulcan, XSharpDialect.Harbour, XSharpDialect.XPP, XSharpDialect.FoxPro,
        };

        private static XSharpParseOptions OptionsFor(XSharpDialect dialect)
        {
            var options = dialect == XSharpDialect.Vulcan
                ? XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = dialect })
                : XsIdeDocument.MapOptions(new IdeParseOptions { Dialect = dialect.ToString() });
            Assert.Equal(dialect, options.Dialect);
            return options;
        }

        private static string FileNameOf(string? path) => XsTokenAdapter.PreprocessorFileName(path);

        public static IEnumerable<object[]> FixtureNames() => IdeGoldenTests.Fixtures();

        public static IEnumerable<object[]> FixturesInEveryDialect()
            => from f in IdeGoldenTests.Fixtures() from d in s_dialects select new object[] { f[0], d };

        private static string Describe(XSharpToken t)
            => string.Join("|", t.Type, t.Channel, t.StartIndex, t.StopIndex, t.Line, t.Column, t.TokenIndex, t.TokenSource?.SourceName, t.Text)
                + (t.HasTrivia ? "|trivia " + string.Join(",", t.Trivia.Select(v => v.TokenIndex)) : "");    // XSharpLexer.handleTrivia

        /// <summary>One line per token with every property the brief names.</summary>
        private static List<string> Describe(System.Collections.IEnumerable tokens) => tokens.Cast<XSharpToken>().Select(Describe).ToList();

        /// <summary>Equal lists; the message names the first different token (the default message cuts the lists).</summary>
        private static void AssertSameTokens(List<string> expected, List<string> actual)
        {
            for (int i = 0; i < Math.Min(expected.Count, actual.Count); i++)
            {
                Assert.True(expected[i] == actual[i], $"token {i} (after {(i > 0 ? Escape(expected[i - 1]) : "")}): expected {Escape(expected[i])} but was {Escape(actual[i])}");
            }
            Assert.Equal(expected.Count, actual.Count);
        }

        private static string Escape(string s) => System.Text.RegularExpressions.Regex.Replace(s.Replace(Path.GetDirectoryName(IdeGoldenTests.FixtureDir)!, ""), "[^\\u0020-\\u007e]", m => "\\u" + ((int)m.Value[0]).ToString("x4"));

        private static void AssertSameAsLexer(string text, string fileName, XSharpParseOptions options)
        {
            var lexer = XSharpLexer.Create(text, fileName, options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var expected = stream.GetTokens();
            var actual = XsAntlrTokens.Produce(text, fileName, options);
            AssertSameTokens(Describe(expected), Describe(actual.Tokens));
            AssertSameTokens(Describe(expected), Describe(actual.Stream.GetTokens()));
            Assert.Equal(lexer.HasPreprocessorTokens, actual.HasPreprocessorTokens);
            Assert.Equal(lexer.HasPPIfdefs, actual.HasPPIfdefs);
            Assert.Equal(lexer.MustBeProcessed, actual.MustBeProcessed);
            Assert.All(actual.Tokens, t => Assert.IsType<XSharpToken>(t));
            Assert.Same(actual.Source, actual.Tokens[0].TokenSource);
            Assert.Equal(fileName, actual.Source.SourceName);
            Assert.Same(XSharpTokenFactory.Instance, actual.Source.TokenFactory);
        }

        [Theory]
        [MemberData(nameof(FixturesInEveryDialect))]
        public void Produce_Fixtures_SameAsXSharpLexer(string name, XSharpDialect dialect)
        {
            var path = Path.Combine(IdeGoldenTests.FixtureDir, name + ".prg");
            AssertSameAsLexer(File.ReadAllText(path), FileNameOf(path), OptionsFor(dialect));
        }

        [Theory]
        [InlineData("x := 1_000_000\r\n")]
        [InlineData("x := 0x_FF_FF + 0b1_0 + 1_0.5_0\r\n")]
        public void Produce_NumberWithUnderscores_TextAsLexer(string text)
        {
            var options = OptionsFor(XSharpDialect.Core);
            AssertSameAsLexer(text, FileNameOf(null), options);
            var number = XsAntlrTokens.Produce(text, FileNameOf(null), options).Tokens.First(t => t.Type == XSharpLexer.INT_CONST || t.Type == XSharpLexer.HEX_CONST);
            Assert.DoesNotContain("_", number.Text);
        }

        [Theory]
        [InlineData("#ifdef A\r\nx := 1\r\n#else\r\nx := 2\r\n#endif\r\n")]
        [InlineData("#if A\r\nx := 1\r\n#endif\r\n")]
        [InlineData("#error boom\r\n")]
        [InlineData("#command X => Y\r\n")]
        [InlineData("#include \"a.vh\"\r\n")]
        [InlineData("#define A 1\r\n#region R\r\n#endregion\r\n")]
        [InlineData("x := __VO2__\r\n")]
        [InlineData("// plain\r\nx := 1")]
        [InlineData("x := \"a\r\nb\" /* multi\r\nline */ y\n\n\tz")]
        public void Produce_Directives_FlagsAsLexer(string text)
        {
            foreach (var dialect in s_dialects)
            {
                AssertSameAsLexer(text, FileNameOf(null), OptionsFor(dialect));
            }
        }

        [Fact]
        public void Produce_ParallelFiles_SameAsSerial()
        {
            var options = OptionsFor(XSharpDialect.VO);
            var files = IdeGoldenTests.Fixtures().Select(f => Path.Combine(IdeGoldenTests.FixtureDir, (string)f[0] + ".prg"))
                .Select(p => (Name: FileNameOf(p), Text: File.ReadAllText(p))).ToList();
            var serial = files.Select(f => Describe(XsAntlrTokens.Produce(f.Text, f.Name, options).Tokens)).ToList();
            var results = new List<string>[8][];
            Parallel.For(0, 8, new ParallelOptions { MaxDegreeOfParallelism = 8 }, t =>
            {
                results[t] = files.Select(f => Describe(XsAntlrTokens.Produce(f.Text, f.Name, options).Tokens)).ToArray();
            });
            for (int t = 0; t < 8; t++)
            {
                for (int i = 0; i < files.Count; i++)
                {
                    Assert.Equal(serial[i], results[t][i]);
                }
            }
        }

        [Fact]
        public void Produce_TokensAreNotSharedBetweenCalls()
        {
            var options = OptionsFor(XSharpDialect.Core);
            var first = XsAntlrTokens.Produce("x := 1\r\n", "a.prg", options);
            var second = XsAntlrTokens.Produce("yy := 22\r\n", "b.prg", options);
            Assert.Equal("x", first.Tokens[0].Text);
            Assert.Equal("yy", second.Tokens[0].Text);
            Assert.DoesNotContain(first.Tokens, t => second.Tokens.Contains(t));
        }

        [Fact]
        public void Produce_EmptyText_OnlyEof()
        {
            var options = OptionsFor(XSharpDialect.Core);
            AssertSameAsLexer("", FileNameOf(null), options);
            var result = XsAntlrTokens.Produce("", FileNameOf(null), options);
            var eof = Assert.Single(result.Tokens);
            Assert.Equal(XSharpLexer.Eof, eof.Type);
            Assert.False(result.HasPreprocessorTokens);
            Assert.False(result.HasPPIfdefs);
            Assert.False(result.MustBeProcessed);
        }

        /// <summary>
        /// The stream takes the produced list as its buffer instead of reading it token by token. Its state is that of a
        /// filled stream of <c>XSharpLexer</c>: every token at its index, positioned at the first token, the source at its end
        /// (it keeps returning the EOF token, and its position is the EOF token's).
        /// </summary>
        [Theory]
        [InlineData("")]
        [InlineData("x := 1\r\n")]
        [InlineData("#ifdef A\r\n  /* c */ // d\r\n  x := 1 ; y := 2\r\n#endif\r\nfunction f()\r\nreturn nil\r\n")]
        public void Produce_Stream_IsFilledLikeTheLexerStream(string text)
        {
            var options = OptionsFor(XSharpDialect.VO);
            var lexer = XSharpLexer.Create(text, "a.prg", options);
            var expected = lexer.GetTokenStream();
            expected.Fill();
            var result = XsAntlrTokens.Produce(text, "a.prg", options);
            var stream = result.Stream;
            Assert.Equal(expected.Size, stream.Size);
            Assert.Equal(expected.Index, stream.Index);
            Assert.Equal(-1, stream.LastRead);
            for (int i = 0; i < stream.Size; i++)
            {
                Assert.Same(result.Tokens[i], stream.Get(i));
                Assert.Equal(i, result.Tokens[i].TokenIndex);
                Assert.Equal(i, ((XSharpToken)result.Tokens[i]).OriginalTokenIndex);
            }
            Assert.Equal(stream.Size - 1, stream.LastRead);
            Assert.Equal(expected.Lt(1).Type, stream.Lt(1).Type);
            Assert.Equal(expected.La(1), stream.La(1));
            // filling again changes nothing: the EOF token was fetched
            stream.Fill();
            Assert.Equal(expected.Size, stream.Size);
            var eof = result.Tokens[result.Tokens.Count - 1];
            Assert.Same(eof, result.Source.NextToken());
            Assert.Same(eof, result.Source.NextToken());
            Assert.Equal(eof.Line, result.Source.Line);
            Assert.Equal(eof.Column, result.Source.Column);
            Assert.Equal(lexer.Line, result.Source.Line);
        }

        /// <summary>The character stream over the source string answers as <c>AntlrInputStream</c> (which copies the text) does.</summary>
        [Theory]
        [InlineData("", "a.prg")]
        [InlineData("x := 1 \t ; y\r\n", "a.prg")]
        [InlineData("abc", "")]
        public void Produce_CharStream_SameAsAntlrInputStream(string text, string name)
        {
            var expected = new LanguageService.SyntaxTree.AntlrInputStream(text) { name = name };
            LanguageService.SyntaxTree.ICharStream actual = new XsStringCharStream(text, name);
            Assert.Equal(expected.SourceName, actual.SourceName);
            Assert.Equal(expected.Size, actual.Size);
            Assert.Equal(expected.ToString(), actual.ToString());
            Assert.Equal(expected.Mark(), actual.Mark());
            for (int start = 0; start <= text.Length + 1; start++)
            {
                for (int stop = start; stop <= text.Length + 1; stop++)
                {
                    var interval = new LanguageService.SyntaxTree.Misc.Interval(start, stop);
                    Assert.Equal(expected.GetText(interval), actual.GetText(interval));
                }
            }
            for (int step = 0; step <= text.Length; step++)
            {
                Assert.Equal(expected.Index, actual.Index);
                for (int k = -2; k <= 2; k++)
                {
                    Assert.Equal(expected.La(k), actual.La(k));
                }
                if (step < text.Length)
                {
                    expected.Consume();
                    actual.Consume();
                }
            }
            Assert.Throws<InvalidOperationException>(() => actual.Consume());
            foreach (int index in new[] { 0, 1, text.Length + 5, 0 })
            {
                expected.Seek(index);
                actual.Seek(index);
                Assert.Equal(expected.Index, actual.Index);
            }
            // the stream of a produced token is this one, and reads the text behind the token (XSharpPPTokenExtensions.TrailingWs)
            var result = XsAntlrTokens.Produce(text, name, OptionsFor(XSharpDialect.Core));
            Assert.IsType<XsStringCharStream>(result.Tokens[0].InputStream);
            Assert.Equal(text.Length, result.Tokens[0].InputStream.Size);
        }

        /// <summary>A token takes every hidden token before it as its trivia, in order (one, several, and those before the end of the file).</summary>
        [Fact]
        public void Produce_Trivia_OneAndSeveral()
        {
            var text = "x  /* a */ /* b */\t// c\r\n  y /* d */ ";
            var options = OptionsFor(XSharpDialect.Core);
            AssertSameAsLexer(text, "a.prg", options);
            var tokens = XsAntlrTokens.Produce(text, "a.prg", options).Tokens.Cast<XSharpToken>().ToList();
            var eos = tokens.First(t => t.Type == XSharpLexer.EOS);
            Assert.True(eos.Trivia.Count > 1);
            Assert.Equal(Enumerable.Range(1, eos.Trivia.Count), eos.Trivia.Select(t => t.TokenIndex));
            var y = tokens.First(t => t.Text == "y");
            Assert.Equal(new[] { y.TokenIndex - 1 }, y.Trivia.Select(t => t.TokenIndex));
            // the hidden tokens behind y belong to the next token that can have trivia (the end of the statement or of the file)
            var last = tokens.Last(t => t.HasTrivia);
            Assert.True(last.TokenIndex > y.TokenIndex + 1);
            Assert.Equal(Enumerable.Range(y.TokenIndex + 1, last.TokenIndex - y.TokenIndex - 1), last.Trivia.Select(t => t.TokenIndex));
            // the list type the lexer stores (the preprocessor reads it through IList)
            Assert.All(tokens, t => Assert.True(t.Trivia == null || t.Trivia is System.Collections.Immutable.ImmutableArray<XSharpToken>));
        }

        [Theory]
        [InlineData("x := e\"a\"\"b\\\"\"c\" + \"q\"\"r\" + 'it''s' + c'\\''' + [a]]b] + ie\"{x}\"\"\"\r\n")]
        [InlineData("x := \"unterminated\r\ny := 'also\r\n")]
        [InlineData("a := 1; b := 2\r\nc;  // x\r\nd := 3;/* m */ e;\r\nf := 4 ; g \r\n")]
        [InlineData("a := 1 ; // t\r\n  b := 2 /* two\r\nlines */ + 3; ;\r\n;\r\n")]
        [InlineData("x := 1\n\ry := 2\rz := \"s\" ; /* c */\r\n")]
        [InlineData("\uFEFFCLASS A\r\n\uFEFFEND CLASS\r\n")]
        [InlineData("x := \"abc; // c\r\ndef\" + \"g;\r\nh\"\r\n")]
        public void Produce_StringsSemicolonsAndBreaks_SameAsLexer(string text)
        {
            foreach (var dialect in s_dialects)
            {
                AssertSameAsLexer(text, FileNameOf(null), OptionsFor(dialect));
            }
        }

        public static IEnumerable<object[]> RepoCorpusFiles() => Corpus.Files().Select(p => new object[] { p });

        [Theory]
        [MemberData(nameof(RepoCorpusFiles))]
        public void Produce_RepoCorpus_SameAsXSharpLexer(string path)
        {
            AssertSameAsLexer(File.ReadAllText(path), FileNameOf(path), Corpus.OptionsFor(path));
        }

        [Theory]
        [InlineData("x := __VO2__.ToString()\r\n")]
        [InlineData("* a ;\r\n b ;\r\n c\r\nx := 1\r\n")]
        [InlineData("* a ;\r\n b\r\nx := 1\r\n")]
        [InlineData("a := 1 ; /* multi\r\nline */ b := 2\r\n")]
        [InlineData("a := 1 ; /* m\r\n*/   \r\nb\r\n")]
        [InlineData("a := 1 ; /* m */ /* n\r\no */ ;\r\nb")]
        [InlineData("x := 1 ; * hm\r\ny\r\n")]
        [InlineData("a := 1 ; * c ;\r\n d\r\ne\r\n")]
        [InlineData("a := 1 ; /* a *//* b */\r\nb\r\n")]
        [InlineData("a := 1 ; /* a *//* b\r\nc */ d\r\ne\r\n")]
        [InlineData("a := 1 ; /* a */ /* b */ // c\r\nb\r\n")]
        [InlineData("a := 1 ; /* a */// c\r\nb\r\n")]
        [InlineData("a := 1 ; ~\"ONLYEARLY+\"\r\nb\r\n")]
        [InlineData("a := ~\"x\r\ny\" 1\r\nb := 2\r\n")]
        [InlineData("a := 1 ; /* a */~\"x\" /* b */\r\nb\r\n")]
        public void Produce_ReviewExamples_SameAsLexer(string text)
        {
            foreach (var dialect in s_dialects)
            {
                AssertSameAsLexer(text, FileNameOf(null), OptionsFor(dialect));
            }
        }

        /// <summary>Semicolons, every kind of comment, multi-line and continued comments and strings, combined.</summary>
        public static IEnumerable<object[]> Combinations()
        {
            var heads = new[] { "a := 1 ", "a := 1", "" };
            var semis = new[] { ";", " ; ", ";  ", ";;" };
            var queued = new[] { "/* a *//* b */", "/* a *//* b\r\nc */ ", "/* a */ /* b */ ", "/* a */// c", "~\"x\" ", "~\"x\r\ny\" ", "", "/* m */", "/* m\r\nn */", "/* m\r\nn\r\no */ ", "// c", "&& c", "* c", "* c ;\r\n d", "* c ;\r\n d ;\r\n e", "\"s\" ", "\"s;\r\n" };
            var tails = new[] { "\r\n", "\r\nb := 2\r\n", " b := 2\r\n", "\n\n", "" };
            foreach (var head in heads)
            {
                foreach (var semi in semis)
                {
                    foreach (var q in queued)
                    {
                        foreach (var tail in tails)
                        {
                            yield return new object[] { head + semi + q + tail };
                        }
                    }
                }
            }
            yield return new object[] { "* a ;\r\n b ;\r\n c\r\nx := 1\r\n/* m\r\nn */ y;\r\nz := \"a\"\r\n" };
        }

        [Theory]
        [MemberData(nameof(Combinations))]
        public void Produce_Combinations_SameAsLexer(string text)
        {
            foreach (var dialect in s_dialects)
            {
                AssertSameAsLexer(text, FileNameOf(null), OptionsFor(dialect));
            }
        }
    }
}
