//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.IO;
using System.Threading.Tasks;
using LanguageService.CodeAnalysis.XSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;
using XSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.Shared
{
    /// <summary>
    /// The token parity check: the <c>XSharpToken</c>s <see cref="XsAntlrTokens.Produce(string, string, XSharpParseOptions)"/>
    /// makes from the native lexer against those of <c>XSharpLexer.Create(...).GetTokenStream()</c>, field by field (Type, Channel,
    /// Text, StartIndex, StopIndex, Line, Column, TokenIndex, SourceName), and the lexer's three flags (HasPreprocessorTokens,
    /// HasPPIfdefs, MustBeProcessed). Compiled into XSharp.Syntax.Tests and XSharp.Syntax.Bench (linked file).
    /// </summary>
    internal static class TokenParity
    {
        /// <summary>The outcome of <see cref="CheckFile"/> for one file.</summary>
        internal sealed class FileResult
        {
            /// <summary>The tokens of today's lexer (EOF included).</summary>
            internal int Tokens;

            /// <summary>The first difference: the token index and both tokens, or the flag; null when everything is equal.</summary>
            internal string? Difference;

            /// <summary><see cref="CheckFiles"/>: the type name of the exception the check threw, null when it did not.</summary>
            internal string? Crash;
        }

        /// <summary>The reference lexer of <see cref="CheckFile"/>: always the old engine, whatever the lexer mode of <paramref name="options"/> is.</summary>
        internal static XSharpLexer OldLexer(string text, XSharpParseOptions options, string fileName)
        {
            var lexer = XSharpLexer.Create(text, fileName, options);
            lexer.ForceOldEngine = true;
            return lexer;
        }

        /// <summary>
        /// The token parity of one file: <paramref name="fileName"/> is the name both lexers get (the preprocessor's file name,
        /// <c>XsTokenAdapter.PreprocessorFileName</c>). Today's lexer is constructed directly (the reference side; not a site of the new
        /// path, so not counted in <c>antlrlex=</c>).
        /// </summary>
        internal static FileResult CheckFile(string text, XSharpParseOptions options, string fileName)
        {
            var lexer = OldLexer(text, options, fileName);
            var expected = lexer.GetTokenStream().GetTokens();
            var actual = XsAntlrTokens.Produce(text, fileName, options);
            var result = new FileResult { Tokens = expected.Count };
            result.Difference = Compare(expected, actual.Tokens)
                ?? Flag("HasPreprocessorTokens", lexer.HasPreprocessorTokens, actual.HasPreprocessorTokens)
                ?? Flag("HasPPIfdefs", lexer.HasPPIfdefs, actual.HasPPIfdefs)
                ?? Flag("MustBeProcessed", lexer.MustBeProcessed, actual.MustBeProcessed);
            return result;
        }

        /// <summary><see cref="CheckFile"/> for every file (read from its path), in parallel; the results in the order of <paramref name="files"/>.</summary>
        internal static FileResult[] CheckFiles(IReadOnlyList<(string Path, XSharpParseOptions Options)> files)
        {
            var results = new FileResult[files.Count];
            Parallel.For(0, files.Count, i =>
            {
                try
                {
                    results[i] = CheckFile(File.ReadAllText(files[i].Path), files[i].Options, XsTokenAdapter.PreprocessorFileName(files[i].Path));
                }
                catch (Exception e)
                {
                    results[i] = new FileResult { Crash = e.GetType().Name };
                }
            });
            return results;
        }

        /// <summary>The first token that differs in a field ("token i: antlr ... native ..."), or the counts; null when equal.</summary>
        internal static string? Compare(IList<IToken> expected, IList<IToken> actual)
        {
            for (int i = 0; i < Math.Min(expected.Count, actual.Count); i++)
            {
                var a = UdcParity.Describe(expected[i]);
                var n = UdcParity.Describe(actual[i]);
                if (!string.Equals(a, n, StringComparison.Ordinal))
                {
                    return "token " + i + ": antlr " + a + " native " + n;
                }
            }
            return expected.Count == actual.Count ? null : "count " + expected.Count + "/" + actual.Count;
        }

        private static string? Flag(string name, bool expected, bool actual)
            => expected == actual ? null : name + " " + expected + "/" + actual;
    }
}
