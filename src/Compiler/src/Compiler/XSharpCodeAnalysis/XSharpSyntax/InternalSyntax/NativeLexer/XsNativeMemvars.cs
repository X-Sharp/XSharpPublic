//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System.Collections.Generic;
using Microsoft.CodeAnalysis.CSharp;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The compiler's HasMemVars per green token from the native token arrays: the line-based port of
    /// <c>XsTokenAdapter.MemvarStates</c> / <c>XSharpParseOptions.CheckOption</c>.
    /// </summary>
    internal static class XsNativeMemvars
    {
        /// <summary>
        /// <see cref="States(string, XsNativeTokens, List{int}, CSharpParseOptions, IReadOnlyList{XsPragmaOption})"/> with the
        /// preprocessor's pragma options (tests).
        /// </summary>
        internal static bool[]? States(string source, XsNativeTokens tokens, List<int> sourceIndex, CSharpParseOptions options,
            IList<PragmaOption>? pragmaOptions)
        {
            if (pragmaOptions == null)
                return null;
            var pragmas = new List<XsPragmaOption>(pragmaOptions.Count);
            foreach (var p in pragmaOptions)
            {
                pragmas.Add(new XsPragmaOption(p.Line, p.State, p.Option));
            }
            return States(source, tokens, sourceIndex, options, pragmas);
        }

        /// <summary>
        /// Per green token whether <c>#pragma options("memvar", ...)</c> lines above it switch memvars on; null when no pragma option
        /// names MemVars (or All): then the option value alone decides.
        /// </summary>
        /// <param name="sourceIndex">Per green token the native token index it was made from (<c>XsGreenBuilder.Build</c>), -1 for the
        /// synthesized end-of-file token (it gets the option value alone, as in the adapter).</param>
        /// <param name="pragmas">The pragma options in the preprocessor's order (the standard header's first); CheckOption stops at
        /// the first one whose line is below the token's line, also when a later one would be above it.</param>
        internal static bool[]? States(string source, XsNativeTokens tokens, List<int> sourceIndex, CSharpParseOptions options,
            IReadOnlyList<XsPragmaOption>? pragmas)
        {
            if (!XsNativePragmas.SwitchesMemvars(pragmas))
                return null;
            bool defaultValue = options.HasOption2(CompilerOption.MemVars, null!, null!);
            var result = new bool[sourceIndex.Count];
            // ANTLR's line of a token: 1 + the line feeds before its start; the green tokens come in source order
            int line = 1;
            int scanned = 0;
            for (int i = 0; i < result.Length; i++)
            {
                int index = sourceIndex[i];
                if (index < 0)
                {
                    // the synthesized end-of-file token has no lexer token: the adapter gives it the option value alone
                    result[i] = defaultValue;
                    continue;
                }
                int start = tokens.Start[index];
                for (; scanned < start && scanned < source.Length; scanned++)
                {
                    if (source[scanned] == '\n')
                        line++;
                }
                result[i] = StateAt(line, defaultValue, pragmas!);
            }
            return result;
        }

        private static bool StateAt(int line, bool defaultValue, IReadOnlyList<XsPragmaOption> pragmas)
        {
            bool result = defaultValue;
            foreach (var pragma in pragmas)
            {
                if (pragma.Line > line)
                    break;
                if (pragma.Option == CompilerOption.MemVars || pragma.Option == CompilerOption.All)
                {
                    switch (pragma.State)
                    {
                        case Pragmastate.On:
                            result = true;
                            break;
                        case Pragmastate.Off:
                            result = false;
                            break;
                        case Pragmastate.Default:
                            result = defaultValue;
                            break;
                    }
                }
            }
            return result;
        }
    }
}
