//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System.Collections.Generic;
using Microsoft.CodeAnalysis.CSharp;
using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// A <c>#pragma options</c> the preprocessor collects (its <c>PragmaOption</c>): the line of the <c>#pragma</c> token in the
    /// file that holds it (<c>PragmaBase.Line</c>, 1-based), the state and the option.
    /// </summary>
    internal readonly struct XsPragmaOption
    {
        internal readonly int Line;
        internal readonly Pragmastate State;
        internal readonly CompilerOption Option;

        internal XsPragmaOption(int line, Pragmastate state, CompilerOption option)
        {
            Line = line;
            State = state;
            Option = option;
        }
    }

    /// <summary>
    /// The <c>#pragma options</c> of the native token arrays: <c>XSharpPreprocessor.doPragmaDirective</c>, which
    /// runs for every <c>#pragma</c> line, active or not (it does not check IsActive).
    /// </summary>
    internal static class XsNativePragmas
    {
        /// <summary>
        /// The pragma options of <paramref name="tokens"/> (the native lexer's tokens of <paramref name="source"/>) in source order:
        /// every line (as the preprocessor's ReadLine splits them) whose first token on the default or the preprocessor channel is
        /// <c>#pragma</c>, parsed as <see cref="TryParse"/>. A shape on which the preprocessor throws gives none: the conditionals
        /// pass drops that line), the file's other pragmas count.
        /// </summary>
        internal static List<XsPragmaOption> Collect(string source, XsNativeTokens tokens, CSharpParseOptions options)
        {
            var result = new List<XsPragmaOption>();
            var line = new List<int>();
            int count = tokens.Count;
            int i = 0;
            while (i < count)
            {
                int end = i;
                while (end < count && !XsNativeConditionals.IsLineEnd(source, tokens, end))
                {
                    end++;
                }
                line.Clear();
                for (int k = i; k < end; k++)
                {
                    if (XsNativeConditionals.IsDirectiveChannel(tokens.Channel[k]))
                    {
                        line.Add(k);
                    }
                }
                if (line.Count > 0 && tokens.Type[line[0]] == PP_PRAGMA && TryParse(source, tokens, line, options.Dialect, out var pragma))
                {
                    result.Add(pragma);
                }
                i = end + 1;
            }
            return result;
        }

        /// <summary>
        /// <c>doPragmaDirective</c> for one <c>#pragma</c> line: <paramref name="line"/> are the indices of its tokens on the default
        /// or the preprocessor channel (stripWs), the first one the <c>#pragma</c> token. True with the pragma option the
        /// preprocessor collects; false for a <c>warning(s)</c> pragma, a line it reports as an error, and the shapes on which it
        /// throws (<c>#pragma x (</c> with exactly 4 tokens, or 6 with a comma as the fifth).
        /// </summary>
        /// <remarks>
        /// The rules: <c>#pragma name ( option , state )</c> (the 7th token a <c>)</c>), <c>#pragma name ( state )</c> (the 5th a
        /// <c>)</c>), else <c>#pragma name state option...</c>; the name is <c>options</c> (<c>warning(s)</c> collects no option);
        /// the state is <c>on</c> / <c>true</c> / <c>enable</c>, <c>off</c> / <c>false</c> / <c>disable</c>, or
        /// <c>default</c> / <c>restore</c> / <c>pop</c> (case-insensitive); without an option only <c>pop</c> is valid (All,
        /// Default); the option is the first token after the state position (a string literal without its quotes), decoded by
        /// <c>CompilerOptionDecoder.Decode</c> and accepted only from the preprocessor's list (<c>xpp1</c> only for XPP,
        /// <c>fox1</c>..<c>fox3</c> only for FoxPro).
        /// </remarks>
        internal static bool TryParse(string source, XsNativeTokens tokens, List<int> line, XSharpDialect dialect, out XsPragmaOption pragma)
        {
            pragma = default;
            int n = line.Count;
            if (n <= 2)
            {
                return false;
            }
            int state = line[2];
            int option = -1;
            if (tokens.Type[state] == LPAREN)
            {
                // 0       1        2 3   4 5   6
                // #pragma options  ( opt , on  )
                // #pragma options  ( pop )
                if (n >= 6 && tokens.Type[line[4]] == COMMA)
                {
                    if (n == 6)
                    {
                        return false;       // the preprocessor reads tokens[6]: throws
                    }
                    if (tokens.Type[line[6]] == RPAREN)
                    {
                        state = line[5];
                        option = line[3];
                    }
                    // otherwise the state stays the '(' (an error): the fifth token is a comma, not a ')'
                }
                else if (n >= 4)
                {
                    if (n == 4)
                    {
                        return false;       // the preprocessor reads tokens[4]: throws
                    }
                    if (tokens.Type[line[4]] == RPAREN)
                    {
                        state = line[3];
                    }
                }
            }
            else
            {
                // #pragma options on 1 , 2: the first non-comma token after the state
                if (n <= 3)
                {
                    return false;
                }
                for (int k = 3; k < n; k++)
                {
                    if (tokens.Type[line[k]] != COMMA)
                    {
                        option = line[k];
                        break;
                    }
                }
            }
            if (Text(source, tokens, line[1]).ToLowerInvariant() != "options")
            {
                // warning / warnings: a PragmaWarning; anything else: an error
                return false;
            }
            Pragmastate value;
            var stateText = Text(source, tokens, state).ToLowerInvariant();
            switch (stateText)
            {
                case "enable":
                case "true":
                case "on":
                    value = Pragmastate.On;
                    break;
                case "disable":
                case "false":
                case "off":
                    value = Pragmastate.Off;
                    break;
                case "restore":
                case "default":
                case "pop":
                    value = Pragmastate.Default;
                    break;
                default:
                    return false;
            }
            int lineNumber = tokens.LineAt(source, tokens.Start[line[0]]);
            if (option < 0)
            {
                // options pop
                if (stateText != "pop")
                {
                    return false;
                }
                pragma = new XsPragmaOption(lineNumber, Pragmastate.Default, CompilerOption.All);
                return true;
            }
            var opt = Text(source, tokens, option).ToLowerInvariant();
            if (tokens.Type[option] == STRING_CONST && opt.StartsWith("\"") && opt.EndsWith("\"") && opt.Length > 2)
            {
                opt = opt.Substring(1, opt.Length - 2);
            }
            if (opt.Length == 0)
            {
                return false;
            }
            var decoded = CompilerOptionDecoder.Decode(opt);
            switch (decoded)
            {
                case CompilerOption.AllowDotForInstanceMembers:
                case CompilerOption.AllowOldStyleAssignments:
                case CompilerOption.ArrayZero:
                case CompilerOption.EnforceOverride:
                case CompilerOption.EnforceSelf:
                case CompilerOption.InitLocals:
                case CompilerOption.LateBinding:
                case CompilerOption.MemVars:
                case CompilerOption.Overflow:
                case CompilerOption.UndeclaredMemVars:
                case CompilerOption.Vo2:
                case CompilerOption.Vo3:
                case CompilerOption.Vo4:
                case CompilerOption.Vo5:
                case CompilerOption.Vo6:
                case CompilerOption.Vo7:
                case CompilerOption.Vo9:
                case CompilerOption.Vo10:
                case CompilerOption.Vo11:
                case CompilerOption.Vo12:
                case CompilerOption.Vo13:
                case CompilerOption.Vo14:
                case CompilerOption.Vo15:
                case CompilerOption.Vo16:
                case CompilerOption.Vo17:
                    break;
                case CompilerOption.Xpp1:
                    if (dialect != XSharpDialect.XPP)
                    {
                        return false;
                    }
                    break;
                case CompilerOption.Fox1:
                case CompilerOption.Fox2:
                case CompilerOption.Fox3:
                    if (dialect != XSharpDialect.FoxPro)
                    {
                        return false;
                    }
                    break;
                default:
                    return false;
            }
            pragma = new XsPragmaOption(lineNumber, value, decoded);
            return true;
        }

        /// <summary>A pragma option names MemVars or All (<c>XsTokenAdapter.HasMemvarPragma</c>): it can switch memvars.</summary>
        internal static bool SwitchesMemvars(IReadOnlyList<XsPragmaOption>? pragmas)
        {
            if (pragmas == null)
            {
                return false;
            }
            foreach (var p in pragmas)
            {
                if (p.Option == CompilerOption.MemVars || p.Option == CompilerOption.All)
                {
                    return true;
                }
            }
            return false;
        }

        private static string Text(string source, XsNativeTokens tokens, int i)
            => source.Substring(tokens.Start[i], tokens.Stop[i] - tokens.Start[i] + 1);
    }
}
