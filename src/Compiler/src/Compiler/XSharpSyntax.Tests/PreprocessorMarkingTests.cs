//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System.Collections.Generic;
using System.Linq;
using System.Text;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using Xunit;

namespace XSharp.Syntax.Tests
{
    public class PreprocessorMarkingTests
    {
        private const string Source = "#ifdef NOTDEFINED\nFUNCTION A() AS INT\n#endif\nFUNCTION B() AS INT\n";

        /// <summary>Lexes <see cref="Source"/>, runs the preprocessor and returns the lexer tokens before and after (channels as the preprocessor left them).</summary>
        private static (List<(int Type, int Line, int Channel)> Before, List<(int Type, int Line, int Channel)> After) Run(bool mark)
        {
            var options = XSharpParseOptions.Default;
            var lexer = XSharpLexer.Create(Source, "", options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var before = stream.GetTokens().Select(t => (t.Type, t.Line, t.Channel)).ToList();
            var errors = new List<ParseErrorData>();
            var pp = new XSharpPreprocessor(lexer, stream, options, "", Encoding.Unicode, SourceHashAlgorithm.None, errors);
            if (mark)
            {
                pp.MarkInactiveCode = true;
            }
            pp.PreProcess();
            var after = stream.GetTokens().Select(t => (t.Type, t.Line, t.Channel)).ToList();
            return (before, after);
        }

        [Fact]
        public void MarkInactiveCode_ExcludedLine_IsOnDefOutChannel()
        {
            var (before, after) = Run(true);
            // The EOS token that ends the line is not part of the preprocessor's line (ReadLine stops in front of it), so it keeps its channel, as in the VSParser build.
            var line2 = Enumerable.Range(0, before.Count).Where(i => before[i].Line == 2 && before[i].Channel == XSharpLexer.DefaultTokenChannel && before[i].Type != XSharpLexer.EOS).ToList();
            Assert.NotEmpty(line2);
            foreach (var i in line2)
            {
                Assert.Equal(XSharpLexer.DEFOUTCHANNEL, after[i].Channel);
            }
            var func = Enumerable.Range(0, after.Count).First(i => after[i].Line == 4 && after[i].Type == XSharpLexer.FUNCTION);
            Assert.Equal(XSharpLexer.DefaultTokenChannel, after[func].Channel);
        }

        [Fact]
        public void MarkInactiveCode_Off_LeavesChannels()
        {
            var (before, after) = Run(false);
            Assert.Equal(before.Select(t => (t.Type, t.Channel)), after.Select(t => (t.Type, t.Channel)));
        }
    }
}
