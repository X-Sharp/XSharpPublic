//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using Microsoft.CodeAnalysis.CSharp;

namespace XSharp.Syntax.Bridge
{
    /// <summary>The engine that produces the compiler's tokens (the native lexer as the compiler's engine).</summary>
    internal enum CompilerLexerMode
    {
        /// <summary>The generated ANTLR lexer (the default).</summary>
        Antlr,
        /// <summary>The native lexer.</summary>
        Native,
        /// <summary>As <see cref="Native"/>, with the ANTLR lexer run alongside and a difference reported.</summary>
        NativeVerify,
    }

    /// <summary>
    /// The lexer mode. It is resolved once, where the compiler parses its command line (<see cref="Resolve"/>), and stored in the
    /// parse options; everything else reads it from there (<see cref="ModeFor"/>), never from the environment.
    /// </summary>
    internal static class CompilerLexer
    {
        /// <summary>
        /// The mode as "antlr", "native" or "native-verify": the <c>/lexer:</c> value, else <c>XSHARP_LEXER</c>, else the one the
        /// parser mode implies (<c>xs</c> and <c>xs-verify</c> use the native lexer; the parser option, else <c>XSHARP_PARSER</c>).
        /// Empty or unknown is "antlr".
        /// </summary>
        public static string Resolve(string? lexerOption, string? parserOption, Func<string, string?> environment)
        {
            var value = Normalize(lexerOption);
            if (value.Length == 0)
            {
                value = Normalize(environment("XSHARP_LEXER"));
            }
            if (value.Length == 0)
            {
                var parser = Normalize(parserOption);
                if (parser.Length == 0)
                {
                    parser = Normalize(environment("XSHARP_PARSER"));
                }
                if (parser == "xs" || parser == "xs-verify")
                {
                    return "native";
                }
            }
            switch (value)
            {
                case "native":
                    return "native";
                case "native-verify":
                    return "native-verify";
                default:
                    return "antlr";
            }
        }

        private static string Normalize(string? value) => (value ?? string.Empty).Trim().ToLowerInvariant();

        /// <summary>The mode stored in the options; empty (options not made by the command line) or unknown is <see cref="CompilerLexerMode.Antlr"/>.</summary>
        public static CompilerLexerMode ModeFor(CSharpParseOptions options)
        {
            switch (Normalize(options.LexerMode))
            {
                case "native":
                    return CompilerLexerMode.Native;
                case "native-verify":
                    return CompilerLexerMode.NativeVerify;
                default:
                    return CompilerLexerMode.Antlr;
            }
        }
    }
}
