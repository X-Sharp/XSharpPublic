//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using LanguageService.SyntaxTree.Misc;
using LanguageService.SyntaxTree.Tree;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Ide
{
    /// <summary>The judgement of one parser in the oracle: the token stream has a syntax error or not.</summary>
    public enum OracleVerdict
    {
        Ok,
        Error,
    }

    /// <summary>
    /// The oracle verdicts for one file. The first-error ordinals are the index, in the list of default-channel non-EOF tokens
    /// of the preprocessed stream, of the token where each parser reports its first error (null without an error). They are
    /// reported only; the gate compares the verdicts.
    /// </summary>
    public sealed class OracleResult
    {
        public OracleVerdict Antlr { get; set; }
        public OracleVerdict New { get; set; }
        public int? AntlrFirstError { get; set; }
        public int? NewFirstError { get; set; }
        /// <summary>"XS&lt;code&gt; &lt;message&gt;" of the new parser's first diagnostic (minimum start); null without an error.</summary>
        public string NewFirstDiagnostic { get; set; }
        public bool Agree => Antlr == New;
    }

    /// <summary>
    /// Oracle C1: the ANTLR parser and the new parser judge one identical preprocessed token stream. The file is
    /// lexed and preprocessed once, with the compiler's full preprocessor (UDC expansion, #if exclusion, the standard header
    /// and includes resolved against <c>sourcePath</c>); both parsers read that output. Thread-safe: every call creates its
    /// own lexer, preprocessor and parsers (the ANTLR DFA caches are shared and designed for concurrent use).
    /// </summary>
    public static class XsOracle
    {
        /// <param name="text">The file text.</param>
        /// <param name="sourcePath">
        /// The file the text belongs to (relative includes resolve against its folder), or empty. The preprocessor neither
        /// writes nor deletes its .ppo file.
        /// </param>
        /// <param name="dialect">Core, VO, XPP, Harbour or FoxPro (<see cref="XsIdeAdapter.ParseOptionsFor(string)"/>).</param>
        public static OracleResult Check(string text, string sourcePath, string dialect)
            => Check(text, sourcePath, dialect, null);

        /// <summary>
        /// <see cref="Check(string, string, string)"/> with the project's parse option values (<paramref name="vsValues"/>, null or
        /// empty: the dialect alone; <see cref="XsIdeAdapter.ParseOptionsFor(string, IReadOnlyList{string})"/>), which both parsers
        /// read: the differential runner passes those of the FoxPro corpus files.
        /// </summary>
        public static OracleResult Check(string text, string sourcePath, string dialect, IReadOnlyList<string> vsValues)
        {
            var options = XsIdeAdapter.ParseOptionsFor(dialect, vsValues);
            var fileName = XsTokenAdapter.PreprocessorFileName(sourcePath);
            var ppStream = Preprocess(text ?? string.Empty, fileName, options, out var pragmaOptions);
            var tokens = ppStream.GetTokens();
            var defaultTokens = DefaultChannelTokens(tokens);

            var result = new OracleResult();
            var antlrError = ParseAntlr(ppStream, fileName, options, pragmaOptions, defaultTokens);
            result.Antlr = antlrError.HasValue ? OracleVerdict.Error : OracleVerdict.Ok;
            result.AntlrFirstError = antlrError;

            // the pragma options of the same preprocessor run: memvar statements are decided as ANTLR's HasMemVars
            var tree = XsSyntaxTree.ParseTokens(tokens, options, XsParseMode.Compiler, pragmaOptions);
            var diagnostics = tree.GetParseDiagnostics();
            if (diagnostics.Length > 0)
            {
                result.New = OracleVerdict.Error;
                // the diagnostics are in source order by construction, but the first error is defined by position: take the minimum start
                var first = FirstDiagnostic(diagnostics);
                result.NewFirstError = TokensBefore(tree, first.Location.SourceSpan.Start);
                result.NewFirstDiagnostic = first.Id + " " + first.GetMessage();
            }
            return result;
        }

        /// <summary>The oracle's lexer: always the old engine, whatever the lexer mode of <paramref name="options"/> is.</summary>
        internal static XSharpLexer OldLexer(string text, string fileName, XSharpParseOptions options)
        {
            var lexer = XSharpLexer.Create(text, fileName, options);
            lexer.Options = options;
            lexer.ForceOldEngine = true;
            return lexer;
        }

        /// <summary>
        /// Lexes once and preprocesses once, as VsParser.LexerHelper and the compiler (XSharpLanguageParser) do. Lexer and
        /// preprocessor errors go into a bag that is ignored: the oracle judges the parsers.
        /// </summary>
        private static CommonTokenStream Preprocess(string text, string fileName, XSharpParseOptions options, out List<PragmaOption> pragmaOptions)
        {
            pragmaOptions = new List<PragmaOption>();
            var ignored = new List<ParseErrorData>();
            var lexer = OldLexer(text, fileName, options);
            var stream = lexer.GetTokenStream();
            stream.Fill();
            CommonTokenStream ppStream;
            if (lexer.HasPreprocessorTokens || !options.NoStdDef)
            {
                // noPpoFile: the compiler's preprocessor deletes a stale <file>.ppo next to an existing source file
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

        /// <summary>
        /// The ANTLR parser as the compiler runs it: SLL first; when that is canceled, LL with the error listener over the reset
        /// stream. Returns the first-error ordinal when the SLL pass threw and the LL pass reported errors, otherwise null.
        /// </summary>
        private static int? ParseAntlr(CommonTokenStream ppStream, string fileName, XSharpParseOptions options, List<PragmaOption> pragmaOptions, List<IToken> defaultTokens)
        {
            var parser = new XSharpParser(ppStream) { Options = options, PragmaOptions = pragmaOptions };
            parser.SetSllMode();
            try
            {
                ParseStart(parser, options);
                return null;
            }
            catch (ParseCanceledException)
            {
                // SLL bails out on the first problem (BailErrorStrategy); LL decides and records the errors. Only this exception,
                // as in the compiler (XSharpLanguageParser): any other exception is a parser crash and reaches the caller.
            }
            var parserErrors = new List<ParseErrorData>();
            parser.SetLLMode(fileName, parserErrors);
            ppStream.Reset();
            try
            {
                ParseStart(parser, options);
            }
            catch (Exception) when (parserErrors.Count > 0)
            {
                // cannot parse again after recorded syntax errors: a syntax error (the errors are in the list), as in the
                // compiler. Without a recorded error the exception is a parser crash and reaches the caller.
            }
            if (parserErrors.Count == 0)
            {
                return null;
            }
            return OrdinalOf((parserErrors[0].Node as ITerminalNode)?.Symbol, defaultTokens);
        }

        /// <summary>
        /// The start rule the compiler parses a file with (XSharpLanguageParser.buildTree): foxsource for FoxPro (file-wide PUBLIC lines and a
        /// leading statement block, the main program, in front of the entities), source for every other dialect.
        /// </summary>
        private static void ParseStart(XSharpParser parser, XSharpParseOptions options)
        {
            if (options.Dialect == XSharpDialect.FoxPro)
            {
                parser.foxsource();
            }
            else
            {
                parser.source();
            }
        }

        private static List<IToken> DefaultChannelTokens(IList<IToken> tokens)
        {
            var result = new List<IToken>(tokens.Count);
            foreach (var t in tokens)
            {
                if (t.Channel == TokenConstants.DefaultChannel && t.Type != TokenConstants.Eof)
                {
                    result.Add(t);
                }
            }
            return result;
        }

        /// <summary>
        /// The index of the offending token in the default-channel token list; EOF (and a token that is not in the stream, such
        /// as the empty token of a file-level error) counts as the end of the list.
        /// </summary>
        private static int OrdinalOf(IToken symbol, List<IToken> defaultTokens)
        {
            if (symbol == null || symbol.Type == TokenConstants.Eof)
            {
                return defaultTokens.Count;
            }
            int index = defaultTokens.IndexOf(symbol);
            if (index >= 0)
            {
                return index;
            }
            // ParseErrorData copies a token that is not an XSharpToken; its stream index still locates it
            if (symbol.TokenIndex >= 0)
            {
                int count = 0;
                foreach (var t in defaultTokens)
                {
                    if (t.TokenIndex >= symbol.TokenIndex)
                    {
                        break;
                    }
                    count++;
                }
                return count;
            }
            return defaultTokens.Count;
        }

        /// <summary>The diagnostic with the minimum start (the first of them when several start at the same position).</summary>
        internal static Diagnostic FirstDiagnostic(IReadOnlyList<Diagnostic> diagnostics)
        {
            var first = diagnostics[0];
            foreach (var d in diagnostics)
            {
                if (d.Location.SourceSpan.Start < first.Location.SourceSpan.Start)
                {
                    first = d;
                }
            }
            return first;
        }

        /// <summary>The number of real (not missing) tokens of the tree that start before <paramref name="position"/>.</summary>
        private static int TokensBefore(XsSyntaxTree tree, int position)
        {
            int count = 0;
            foreach (var token in tree.Root.DescendantTokens())
            {
                if (token.SpanStart >= position)
                {
                    break;
                }
                if (!token.IsMissing && (XsSyntaxKind)token.RawKind != XsSyntaxKind.EndOfFileToken)
                {
                    count++;
                }
            }
            return count;
        }
    }
}
