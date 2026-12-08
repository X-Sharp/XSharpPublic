//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Xunit;

namespace XSharp.Syntax.Tests
{
    /// <summary>
    /// IDE mode evaluates #if/#ifdef as XsParser does (VsParser.LexerHelper): the preprocessor runs over the lexer tokens,
    /// excluded code becomes DisabledTextTrivia, file and include #defines count (XsTokenAdapter.LexFile).
    /// </summary>
    public class IfRegionTests
    {
        private static XsSyntaxTree Parse(string source, string path, XSharpParseOptions? options = null)
        {
            var tree = XsSyntaxTree.ParseText(SourceText.From(source), options ?? XSharpParseOptions.Default, XsParseMode.Ide, path);
            Assert.Equal(source, tree.Root.ToFullString());
            return tree;
        }

        private static List<string> DisabledText(XsSyntaxTree tree)
        {
            var result = new List<string>();
            foreach (var token in tree.Root.DescendantTokens())
            {
                foreach (var trivia in token.LeadingTrivia.Concat(token.TrailingTrivia))
                {
                    if (trivia.Kind() == XsSyntaxKind.DisabledTextTrivia)
                    {
                        result.Add(trivia.ToFullString());
                    }
                }
            }
            return result;
        }

        private static List<FunctionDeclarationSyntax> Functions(XsSyntaxTree tree)
            => tree.Root.DescendantNodes().OfType<FunctionDeclarationSyntax>().ToList();

        /// <summary>A temporary folder with the files of one test; deleted on dispose.</summary>
        private sealed class TempFolder : IDisposable
        {
            public string Path { get; } = System.IO.Path.Combine(System.IO.Path.GetTempPath(), "xs-if-region-" + Guid.NewGuid().ToString("N"));

            public TempFolder() => Directory.CreateDirectory(Path);

            public string Write(string name, string text)
            {
                var file = System.IO.Path.Combine(Path, name);
                File.WriteAllText(file, text);
                return file;
            }

            public void Dispose() => Directory.Delete(Path, true);
        }

        private const string IncludeMain = "#include \"inc.vh\"\n#ifdef FROMINC\nFUNCTION A() AS INT\n#endif\n";

        [Fact]
        public void IfdefElse_AlternativeHeaders_OneFunction()
        {
            var source = "#ifdef NOTDEFINED\nFUNCTION F(a AS INT) AS INT\n#else\nFUNCTION F() AS INT\n#endif\n    RETURN 1\n";
            var tree = Parse(source, "");
            var function = Assert.Single(Functions(tree));
            Assert.Empty(function.ParameterList!.Parameters);
            Assert.Empty(tree.GetParseDiagnostics());
            Assert.Contains(DisabledText(tree), t => t.Contains("F(a AS INT)"));
        }

        /// <summary>
        /// The EOS token that ends an excluded line stays on the default channel (the preprocessor's line stops in front of it);
        /// the adapter makes it part of the disabled text, so excluded lines, line breaks and hidden tokens between them are one trivia.
        /// </summary>
        [Fact]
        public void DisabledLines_OneTriviaWithLineBreaks()
        {
            var source = "#ifdef X\nFUNCTION A() AS INT // gone\n\n    RETURN 1\n#endif\nFUNCTION B() AS INT\n";
            var tree = Parse(source, "");
            Assert.Equal(new[] { "FUNCTION A() AS INT // gone\n\n    RETURN 1\n" }, DisabledText(tree));
            Assert.Equal("B", Assert.Single(Functions(tree)).Identifier.Text);
            Assert.Equal(XsSyntaxKind.FUNCTION, tree.Root.DescendantTokens().First().Kind());
            Assert.Empty(tree.GetParseDiagnostics());
        }

        [Fact]
        public void FileDefine_ActivatesBranch()
        {
            var tree = Parse("#define ON\n#ifdef ON\nFUNCTION A() AS INT\n#endif\n", "");
            Assert.Equal("A", Assert.Single(Functions(tree)).Identifier.Text);
            Assert.Empty(DisabledText(tree));
        }

        [Fact]
        public void IncludeDefine_ActivatesBranch()
        {
            using var folder = new TempFolder();
            var include = folder.Write("inc.vh", "#define FROMINC\n");
            var main = folder.Write("main.prg", IncludeMain);
            var tree = Parse(IncludeMain, main);
            Assert.Equal("A", Assert.Single(Functions(tree)).Identifier.Text);
            Assert.Empty(DisabledText(tree));
            Assert.Contains(include, tree.IncludeFiles, StringComparer.OrdinalIgnoreCase);
            Assert.Equal(main, tree.FilePath);
        }

        [Fact]
        public void MissingInclude_NoThrow_BranchInactive()
        {
            using var folder = new TempFolder();
            var main = folder.Write("main.prg", IncludeMain);
            var tree = Parse(IncludeMain, main);
            Assert.Empty(Functions(tree));
            Assert.Contains(DisabledText(tree), t => t.Contains("A()"));
        }

        [Fact]
        public void NoPath_NoThrow()
        {
            foreach (var path in new[] { "", Path.Combine(Path.GetTempPath(), "xs-if-region-" + Guid.NewGuid().ToString("N"), "main.prg") })
            {
                Parse(IncludeMain, path);
                InternalSyntax.XsTokenAdapter.LexFile(IncludeMain, XSharpParseOptions.Default, path, out _, out var failed);
                Assert.False(failed, "the preprocessor failed for '" + path + "'");
            }
        }

        /// <summary>
        /// Without a path the lexer and the preprocessor get a bare file name, never "": the preprocessor calls
        /// Path.GetDirectoryName on it, which throws for "" on .NET Framework (the IDE host). Checked on the name itself, so the
        /// test does not depend on the runtime the suite runs on.
        /// </summary>
        [Theory]
        [InlineData(null)]
        [InlineData("")]
        public void NoPath_PreprocessorGetsBareFileName(string? path)
        {
            var name = InternalSyntax.XsTokenAdapter.PreprocessorFileName(path);
            Assert.Equal(InternalSyntax.XsTokenAdapter.NoFileName, name);
            Assert.False(string.IsNullOrEmpty(name));
            Assert.True(name.IndexOfAny(new[] { '\\', '/', ':' }) < 0, name + " has a folder part");
            Assert.Equal(@"C:\x\main.prg", InternalSyntax.XsTokenAdapter.PreprocessorFileName(@"C:\x\main.prg"));
        }

        /// <summary>A path-less parse evaluates #if: the preprocessor runs to the end (no exception caught) and marks the excluded line.</summary>
        [Fact]
        public void NoPath_PreprocessorDoesNotFail()
        {
            var source = "#include \"missing.vh\"\n#ifdef X\nFUNCTION A() AS INT\n#endif\nFUNCTION B() AS INT\n";
            InternalSyntax.XsTokenAdapter.LexFile(source, XSharpParseOptions.Default, "", out var includeFiles, out var failed);
            Assert.False(failed);
            Assert.Contains(includeFiles, f => f.EndsWith("XSharpDefs.xh", StringComparison.OrdinalIgnoreCase));
            var tree = Parse(source, "");
            Assert.Equal("B", Assert.Single(Functions(tree)).Identifier.Text);
            Assert.Contains(DisabledText(tree), t => t.Contains("A()"));
        }

        /// <summary>
        /// A forced preprocessor failure (the thread-static test hook throws) is caught: the parse does not throw,
        /// the tree is lossless, no code is marked inactive, and the tree says so (<see cref="XsSyntaxTree.PreprocessorFailed"/>);
        /// a normal parse of the same text does not set the flag. An incremental reparse keeps the flag.
        /// </summary>
        [Fact]
        public void PreprocessorFailure_SetsFlag()
        {
            const string source = "#ifdef NOTDEFINED\nFUNCTION A() AS INT\n#endif\nFUNCTION B() AS INT\n";
            Assert.False(Parse(source, "").PreprocessorFailed);
            try
            {
                InternalSyntax.XsTokenAdapter.TestFailureHook = _ => throw new InvalidOperationException("forced");
                var tree = Parse(source, "");
                Assert.True(tree.PreprocessorFailed);
                Assert.Empty(DisabledText(tree));
                Assert.True(tree.IncludeFiles.IsEmpty);
                Assert.Equal(2, Functions(tree).Count);
                var edited = tree.ParseIncremental(tree.Text.WithChanges(new TextChange(new TextSpan(source.Length, 0), "\n")));
                Assert.Equal(source + "\n", edited.Root.ToFullString());
                Assert.True(edited.PreprocessorFailed);
            }
            finally
            {
                InternalSyntax.XsTokenAdapter.TestFailureHook = null;
            }
            Assert.False(Parse(source, "").PreprocessorFailed);
        }

        /// <summary>
        /// The preprocessor changes token types and channels for TEXT/ENDTEXT; the IDE lex gives every token its type and channel
        /// back: each (Type, Channel) equals that of the raw lex (DEFOUT is the only channel the marking may add).
        /// An ENDTEXT behind a line continuation is the form the preprocessor rewrites (ID to PP_ENDTEXT); a bare #text/ENDTEXT
        /// pair changes nothing. With the type/channel restore loop of MarkInactiveTokens disabled this test fails.
        /// </summary>
        [Theory]
        [InlineData(true)]
        [InlineData(false)]
        public void TextEndText_ChannelsRestored(bool conditionalsOnly)
        {
            const string source = "FUNCTION F()\n#text := cText\nabc ;\nENDTEXT\nRETURN\n";
            var options = XSharpParseOptions.Default;
            var lexer = XSharpLexer.Create(source, InternalSyntax.XsTokenAdapter.NoFileName, options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            var raw = stream.GetTokens().Select(t => (t.Type, t.Channel)).ToList();

            var ide = InternalSyntax.XsTokenAdapter.LexFileTokens(source, options, "", conditionalsOnly, out _, out var failed)
                .Select(t => (t.Type, t.Channel)).ToList();

            Assert.False(failed);
            Assert.Equal(raw.Count, ide.Count);
            for (int i = 0; i < raw.Count; i++)
            {
                if (ide[i].Channel != XSharpLexer.DEFOUTCHANNEL)
                {
                    Assert.Equal(raw[i], ide[i]);
                }
            }
            Assert.DoesNotContain(ide, t => t.Channel == XSharpLexer.DEFOUTCHANNEL);
        }

        [Fact]
        public void UnterminatedIfdef_NoThrow()
        {
            const string source = "#ifdef X\nFUNCTION A() AS INT\n";
            Parse(source, "");
            InternalSyntax.XsTokenAdapter.LexFile(source, XSharpParseOptions.Default, "", out _, out var failed);
            Assert.False(failed);
        }

        [Fact]
        public void NoDirectives_NoStdDef_PreprocessorSkipped()
        {
            var options = XSharpParseOptions.Default.WithXSharpSpecificOptions(new XSharpSpecificCompilationOptions { NoStdDef = true });
            var tree = Parse("FUNCTION A() AS INT\n    RETURN 1\n", "", options);
            Assert.True(tree.IncludeFiles.IsEmpty);
        }

        /// <summary>The standard header is included when NoStdDef is off (as in VsParser.LexerHelper).</summary>
        [Fact]
        public void NoDirectives_StdDef_PreprocessorRuns()
        {
            var tree = Parse("FUNCTION A() AS INT\n    RETURN 1\n", "");
            Assert.Contains(tree.IncludeFiles, f => f.EndsWith("XSharpDefs.xh", StringComparison.OrdinalIgnoreCase));
        }

        /// <summary>
        /// The compiler build of the preprocessor deletes a stale &lt;file&gt;.ppo when it preprocesses &lt;file&gt;; an IDE parse
        /// must not (the VSParser build never does).
        /// </summary>
        [Fact]
        public void IdeParse_KeepsPpoFile()
        {
            using var folder = new TempFolder();
            var main = folder.Write("main.prg", IncludeMain);
            var ppo = folder.Write("main.ppo", "output of a compiler run\n");
            Parse(IncludeMain, main);
            Assert.True(File.Exists(ppo));
        }

        /// <summary>UDC and TEXT handling of the preprocessor change token types and channels; the tree must not see that.</summary>
        [Fact]
        public void Udc_TokensRestored()
        {
            var source = "#command MYCMD <x> => QOut(<x>)\nFUNCTION A() AS INT\n    MYCMD 1\n    RETURN 1\n";
            var raw = XsSyntaxTree.ParseText(SourceText.From("FUNCTION A() AS INT\n    MYCMD 1\n    RETURN 1\n"), XSharpParseOptions.Default, XsParseMode.Ide);
            var tree = Parse(source, "");
            Assert.Equal(Structure(Assert.Single(Functions(raw))), Structure(Assert.Single(Functions(tree))));
        }

        /// <summary>Node kinds and token kinds/texts of a subtree, without positions.</summary>
        private static string Structure(XsSyntaxNode node)
            => string.Join(" ", node.DescendantNodesAndTokens().Select(n => n.IsNode ? ((XsSyntaxKind)n.RawKind).ToString() : (XsSyntaxKind)n.RawKind + ":" + n.AsToken().Text));
    }
}
