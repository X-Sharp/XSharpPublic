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
        /// <summary>The generated ANTLR lexer (with <c>/parser:antlr</c>; also every lexer whose options do not come from the command line).</summary>
        Antlr,
        /// <summary>The native lexer (the compiler's default, with the new parser).</summary>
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
        /// parser mode implies (<see cref="CompilerBridge.Resolve"/>: <c>xs</c>, the default, and <c>xs-verify</c> use the native
        /// lexer, <c>antlr</c> the old engine). An unknown value counts as not given.
        /// </summary>
        public static string Resolve(string? lexerOption, string? parserOption, Func<string, string?> environment)
        {
            var value = Known(lexerOption);
            if (value.Length == 0)
            {
                value = Known(environment("XSHARP_LEXER"));
            }
            if (value.Length == 0)
            {
                value = CompilerBridge.Resolve(parserOption, environment) == "antlr" ? "antlr" : "native";
            }
            return value;
        }

        private static string Known(string? value)
        {
            var normalized = Normalize(value);
            return normalized == "antlr" || normalized == "native" || normalized == "native-verify" ? normalized : string.Empty;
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
