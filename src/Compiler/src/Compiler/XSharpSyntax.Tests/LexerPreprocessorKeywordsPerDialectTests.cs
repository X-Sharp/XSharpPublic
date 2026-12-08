//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// <see cref="XSharpLexer.SymPPIds"/> (the preprocessor keywords of the lexer) was one static table per process,
    /// built for the dialect and kind of the first lexer. Now it is one table per dialect and macro lexer, so lexers of
    /// several dialects in one process (the shared compiler server, the IDE, the runtime macro compiler) each get the keywords
    /// of their own dialect. Every test lexes in one process in an order that the old table got wrong.
    /// </summary>
    public class LexerPreprocessorKeywordsPerDialectTests
    {
        private static XSharpParseOptions OptionsFor(XSharpDialect dialect, bool macroScript = false)
        {
            var options = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { Dialect = dialect });
            return macroScript ? (XSharpParseOptions)options.WithMacroScript(true) : options;
        }

        private static int FirstTokenType(string text, XSharpParseOptions options)
        {
            var lexer = XSharpLexer.Create(text, "", options);
            var tokens = lexer.GetTokenStream();
            return tokens.Get(0).Type;
        }

        [Fact]
        public void AMacroLexer_DoesNotEmptyTheTableOfLaterLexers()
        {
            // the macro lexer has no preprocessor keywords; before the fix a macro lexer created first left that empty table
            // to every lexer of the process
            Assert.NotEqual(XSharpLexer.PP_DEFINE, FirstTokenType("#define X 1\r\n", OptionsFor(XSharpDialect.VO, macroScript: true)));
            Assert.Equal(XSharpLexer.PP_DEFINE, FirstTokenType("#define X 1\r\n", OptionsFor(XSharpDialect.VO)));
            Assert.Equal(XSharpLexer.PP_DEFINE, FirstTokenType("#define X 1\r\n", OptionsFor(XSharpDialect.Core)));
            Assert.NotEqual(XSharpLexer.PP_DEFINE, FirstTokenType("#define X 1\r\n", OptionsFor(XSharpDialect.Core, macroScript: true)));
        }

        [Fact]
        public void TheFourLetterAbbreviation_FollowsTheLexersOwnDialect()
        {
            // VO, Harbour and FoxPro accept "#comm" for "#command", Core does not; before the fix the first lexer decided for all
            foreach (var first in new[] { XSharpDialect.Core, XSharpDialect.VO })
            {
                FirstTokenType("#comm X => Y\r\n", OptionsFor(first));
                Assert.Equal(XSharpLexer.PP_COMMAND, FirstTokenType("#comm X => Y\r\n", OptionsFor(XSharpDialect.VO)));
                Assert.Equal(XSharpLexer.PP_COMMAND, FirstTokenType("#comm X => Y\r\n", OptionsFor(XSharpDialect.Harbour)));
                Assert.NotEqual(XSharpLexer.PP_COMMAND, FirstTokenType("#comm X => Y\r\n", OptionsFor(XSharpDialect.Core)));
            }
        }

        [Fact]
        public void XppTranslateShortForms_OnlyInXpp()
        {
            // "#xtrans" and "#trans" are XBase++ only; before the fix they followed the first lexer's dialect
            foreach (var first in new[] { XSharpDialect.XPP, XSharpDialect.Core })
            {
                FirstTokenType("#xtrans A => B\r\n", OptionsFor(first));
                Assert.Equal(XSharpLexer.PP_TRANSLATE, FirstTokenType("#xtrans A => B\r\n", OptionsFor(XSharpDialect.XPP)));
                Assert.Equal(XSharpLexer.PP_TRANSLATE, FirstTokenType("#trans A => B\r\n", OptionsFor(XSharpDialect.XPP)));
                Assert.NotEqual(XSharpLexer.PP_TRANSLATE, FirstTokenType("#xtrans A => B\r\n", OptionsFor(XSharpDialect.Core)));
            }
        }
    }
}
