//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Diagnostics;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using LanguageService.SyntaxTree.Misc;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Shared
{
    /// <summary>
    /// The two front ends of one file on one preprocessed token stream, as <c>XsOracle.Check</c> runs them,
    /// but keeping ANTLR's parse tree and the new parser's tree and timing both parses. Compiled into XSharp.Syntax.Bench (the bridge
    /// tools) and XSharp.Syntax.Tests (CompilerBridgeTests) as a linked file.
    /// </summary>
    internal sealed class FrontEnd
    {
        public IList<IToken> Tokens = Array.Empty<IToken>();
        public XSharpParserRuleContext? AntlrTree;
        public bool AntlrError;
        public bool AntlrLL;
        public XsSyntaxTree? NewTree;
        public bool NewError;
        public double AntlrMs;
        public double NewMs;
        public XSharpParseOptions Options = null!;

        public static FrontEnd Run(string text, string sourcePath, XSharpParseOptions options)
        {
            var result = new FrontEnd { Options = options };
            var fileName = XsTokenAdapter.PreprocessorFileName(sourcePath);
            var ppStream = Preprocess(text, fileName, options, out var pragmaOptions);
            result.Tokens = ppStream.GetTokens();

            var watch = Stopwatch.StartNew();
            result.AntlrTree = ParseAntlr(ppStream, fileName, options, pragmaOptions, out result.AntlrError, out result.AntlrLL);
            result.AntlrMs = watch.Elapsed.TotalMilliseconds;

            watch.Restart();
            result.NewTree = XsSyntaxTree.ParseTokens(result.Tokens, options, XsParseMode.Compiler, pragmaOptions);
            result.NewMs = watch.Elapsed.TotalMilliseconds;
            result.NewError = result.NewTree.GetParseDiagnostics().Length > 0;
            return result;
        }

        /// <summary>The green root of the new tree, the one the bridge walks.</summary>
        public XSharp.Syntax.InternalSyntax.CompilationUnitSyntax GreenRoot => (XSharp.Syntax.InternalSyntax.CompilationUnitSyntax)NewTree!.GetRoot().Green;

        /// <summary>Copy of XsOracle.Preprocess (lex once, preprocess once; lexer and preprocessor errors ignored).</summary>
        private static CommonTokenStream Preprocess(string text, string fileName, XSharpParseOptions options, out List<PragmaOption> pragmaOptions)
        {
            pragmaOptions = new List<PragmaOption>();
            var ignored = new List<ParseErrorData>();
            var lexer = XSharpLexer.Create(text, fileName, options);
            lexer.Options = options;
            lexer.ForceOldEngine = true;
            var stream = lexer.GetTokenStream();
            stream.Fill();
            CommonTokenStream ppStream;
            if (lexer.HasPreprocessorTokens || !options.NoStdDef)
            {
                var pp = new XSharpPreprocessor(lexer, stream, options, fileName, null, SourceHashAlgorithm.Sha1, ignored, noPpoFile: true);
                var ppTokens = pp.PreProcess();
                ppStream = new CommonTokenStream(new XSharpListTokenSource(lexer, ppTokens));
                if (pp.Pragmas != null)
                {
                    foreach (var pragma in pp.Pragmas)
                    {
                        if (pragma is PragmaOption option)
                        {
                            pragmaOptions.Add(option);
                        }
                    }
                }
            }
            else
            {
                ppStream = new CommonTokenStream(new XSharpListTokenSource(lexer, stream.GetTokens()));
            }
            ppStream.Fill();
            return ppStream;
        }

        /// <summary>The compiler's ANTLR run (SLL, LL after a ParseCanceledException), keeping the tree.</summary>
        private static XSharpParserRuleContext? ParseAntlr(CommonTokenStream ppStream, string fileName, XSharpParseOptions options, List<PragmaOption> pragmaOptions,
            out bool error, out bool usedLL)
        {
            error = false;
            usedLL = false;
            var parser = new XSharpParser(ppStream) { Options = options, PragmaOptions = pragmaOptions };
            parser.SetSllMode();
            try
            {
                return ParseStart(parser, options);
            }
            catch (ParseCanceledException)
            {
            }
            usedLL = true;
            var parserErrors = new List<ParseErrorData>();
            parser.SetLLMode(fileName, parserErrors);
            ppStream.Reset();
            XSharpParserRuleContext? tree = null;
            try
            {
                tree = ParseStart(parser, options);
            }
            catch (Exception) when (parserErrors.Count > 0)
            {
            }
            error = parserErrors.Count > 0;
            return tree;
        }

        /// <summary>The start rule of the compiler (XSharpLanguageParser buildTree): macroScript for a macro script.</summary>
        private static XSharpParserRuleContext ParseStart(XSharpParser parser, XSharpParseOptions options)
            => options.Kind == LanguageService.CodeAnalysis.SourceCodeKind.Script && options.MacroScript ? parser.macroScript()
                : options.Dialect == XSharpDialect.FoxPro ? parser.foxsource() : parser.source();
    }
}
