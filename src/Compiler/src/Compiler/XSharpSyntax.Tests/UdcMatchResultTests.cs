//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// The compiler preprocessor's rule match hands back the tokens it matched
    /// (<c>PPRule.Matches</c> with <c>matchedTokens</c>), the rule dictionary can be limited to the rules up to a directive
    /// ordinal and cloned; the compiler build changes no token type.
    /// </summary>
    public class UdcMatchResultTests
    {
        private const string SetExact = "#command SET EXACT <x:ON,OFF> => SetExact(<(x)>)";

        /// <summary>A rule as the preprocessor's doUDCDirective builds it: the directive line lexed, whitespace stripped.</summary>
        private static PPRule Rule(string directive)
        {
            var options = XSharpParseOptions.Default;
            var tokens = Lex(directive);
            var rule = new PPRule(tokens[0], tokens, out _, options);
            Assert.NotEqual(PPUDCType.None, rule.Type);
            return rule;
        }

        /// <summary>The default- and preprocessor-channel tokens of a line, without EOS and EOF.</summary>
        private static List<XSharpToken> Lex(string text)
        {
            var lexer = XSharpLexer.Create(text, "", XSharpParseOptions.Default);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            return stream.GetTokens().Cast<XSharpToken>()
                .Where(t => (t.Channel == XSharpLexer.DefaultTokenChannel || t.Channel == XSharpLexer.PREPROCESSORCHANNEL) &&
                            t.Type != XSharpLexer.EOS && t.Type != XSharpLexer.EOF)
                .ToList();
        }

        [Fact]
        public void Matches_ReturnsMatchedTokens_LiteralAndRestricted()
        {
            var rule = Rule(SetExact);
            var source = Lex("SET EXACT ON");

            Assert.True(rule.Matches(source, out var matchInfo, out var matchedTokens));

            Assert.NotNull(matchInfo);
            Assert.Equal(new[] { "SET", "EXACT", "ON" }, matchedTokens.Select(t => t.Text));
            Assert.Same(source[0], matchedTokens[0]);
            Assert.Same(source[2], matchedTokens[2]);
        }

        [Fact]
        public void Matches_NoMatch_NullTokens()
        {
            var rule = Rule(SetExact);

            Assert.False(rule.Matches(Lex("SET EXACT MAYBE"), out _, out var matchedTokens));

            Assert.Null(matchedTokens);
        }

        /// <summary>
        /// A list marker whose stop token comes at once matches nothing. That must not count as progress while the optional markers are
        /// matched again: TO PRIX matches no marker, and the match ends instead of trying the list there forever. The same holds for a
        /// repeated group whose list matches nothing and whose last optional part is not there. Null: the rule does not match.
        /// </summary>
        [Theory]
        [InlineData("#command LIST [<list,...>] [<p: TO PRINTER>] [WHILE <while>] => X( <{while}>, <.p.> )", "LIST A, B TO PRIX WHILE C", null)]
        [InlineData("#command LIST [<list,...>] [<p: TO PRINTER>] [WHILE <while>] => X( <{while}>, <.p.> )", "LIST A, B WHILE C TO PRINTER", "X({||C},.T.)")]
        [InlineData("#command LIST [<list,...>] [<p: TO PRINTER>] [WHILE <while>] => X( <{while}>, <.p.> )", "LIST TO PRINTER WHILE C", "X({||C},.T.)")]
        [InlineData("#command LIST [<list,...>] [<p: TO PRINTER>] [WHILE <while>] => X( <{while}>, <.p.> )", "LIST WHILE C", "X({||C},.F.)")]
        [InlineData("#command SHOW <v1> [<vn,...>] [<p: TO PRINTER>] => X( <v1> [, <vn>], <.p.> )", "SHOW A TO PRIX", null)]
        [InlineData("#command SHOW <v1> [<vn,...>] [<p: TO PRINTER>] => X( <v1> [, <vn>], <.p.> )", "SHOW A TO PRINTER", "X(A,.T.)")]
        [InlineData("#command SHOW <v1> [<vn,...>] [<p: TO PRINTER>] => X( <v1> [, <vn>], <.p.> )", "SHOW A B TO PRINTER", "X(A,B,.T.)")]
        [InlineData("#command SHOW <v1> [<vn,...> [FOO <xn>]] [<p: TO PRINTER>] => X( <v1> [, <vn>], <.p.> )", "SHOW A TO PRIX", null)]
        [InlineData("#command SHOW <v1> [<vn,...> [FOO <xn>]] [<p: TO PRINTER>] => X( <v1> [, <vn>], <.p.> )", "SHOW A TO PRINTER", "X(A,.T.)")]
        [InlineData("#command SHOW <v1> [<vn,...> [FOO <xn>]] [<p: TO PRINTER>] => X( <v1> [, <vn>], <.p.> )", "SHOW A B TO PRINTER", "X(A,B,.T.)")]
        [InlineData("#command SHOW <v1> [<vn,...> [FOO <xn>]] [<p: TO PRINTER>] => X( <v1> [, <vn>], <.p.> )", "SHOW A B FOO C TO PRINTER", "X(A,B,.T.)")]
        public void Matches_ListMarkerMatchesNothing_Ends(string directive, string line, string expected)
        {
            var rule = Rule(directive);
            var source = Lex(line);

            var match = Task.Run(() => rule.Matches(source, out var matchInfo) ? rule.Replace(source, matchInfo) : null);

            Assert.True(match.Wait(TimeSpan.FromSeconds(20)), "the match does not end");
            Assert.Equal(expected, match.Result == null ? null : string.Concat(match.Result.Select(t => t.Text.Trim())));
        }

        [Fact]
        public void FindMatchingRule_MaxOrdinal_SkipsLaterRules()
        {
            var first = Rule(SetExact);
            first.Ordinal = 1;
            var later = Rule("#command SET EXACT <x:ON,OFF> => SetExactLater(<(x)>)");
            later.Ordinal = 3;
            var rules = new PPRuleDictionary();
            rules.Add(first);
            rules.Add(later);
            var source = Lex("SET EXACT ON");

            Assert.Same(first, rules.FindMatchingRule(source, out _, out var tokensAt2, 2));
            Assert.Equal(3, tokensAt2.Count);
            Assert.Same(later, rules.FindMatchingRule(source, out _, out _, int.MaxValue));
            Assert.Null(rules.FindMatchingRule(source, out _, out var tokensAt0, 0));
            Assert.Null(tokensAt0);
            // the old overload sees every rule
            Assert.Same(later, rules.FindMatchingRule(source, out _));
        }

        [Fact]
        public void Clone_IsIndependent()
        {
            var rules = new PPRuleDictionary();
            rules.Add(Rule(SetExact));

            var clone = rules.Clone();
            clone.Add(Rule("#command SET EXACT <x:ON,OFF> => SetExactLater(<(x)>)"));
            clone.Add(Rule("#command CLEAR SCREEN => ClearScreen()"));

            Assert.Equal(1, rules.Count);
            Assert.Equal(3, clone.Count);
        }

        [Fact]
        public void Matches_DoesNotChangeTokenTypes_InCompilerBuild()
        {
            var rule = Rule(SetExact);
            var source = Lex("SET EXACT ON");
            var types = source.Select(t => t.Type).ToList();

            Assert.True(rule.Matches(source, out _, out _));

            Assert.Equal(types, source.Select(t => t.Type));
            Assert.All(source, t => Assert.NotEqual(XSharpLexer.UDC_KEYWORD, t.Type));
        }

        /// <summary>
        /// The VSParser marking loop (shared with the match mode's observer): every token that is not an operator becomes
        /// UDC_KEYWORD with a copy of itself as Original, and the callback sees each marked token once; an operator is left alone.
        /// </summary>
        [Fact]
        public void MarkUdcKeywords_SkipsOperators_CopiesOriginal_CallsBack()
        {
            var rule = Rule("#command FOO <x> TO <y> => <y> := <x>");
            var source = Lex("FOO ? TO a");
            var foo = source[0];
            var question = source[1];
            var to = source[2];
            var marked = new List<XSharpToken>();

            rule.MarkUdcKeywords(new List<XSharpToken> { foo, question, to }, marked.Add);

            Assert.Equal(new[] { foo, to }, marked);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, foo.Type);
            Assert.NotSame(foo, foo.Original);
            Assert.Equal(XSharpLexer.ID, foo.Original.Type);
            Assert.Equal("FOO", foo.Original.Text);
            Assert.Equal(foo.StartIndex, foo.Original.StartIndex);
            Assert.Equal(XSharpLexer.UDC_KEYWORD, to.Type);
            Assert.Equal(XSharpLexer.TO, to.Original.Type);
            Assert.Equal(XSharpLexer.QMARK, question.Type);
            Assert.Same(question, question.Original);
            // a second mark copies the marked token: Original then has the UDC_KEYWORD kind (the VSParser behavior)
            rule.MarkUdcKeywords(new List<XSharpToken> { foo });
            Assert.Equal(XSharpLexer.UDC_KEYWORD, foo.Original.Type);
        }
    }
}
