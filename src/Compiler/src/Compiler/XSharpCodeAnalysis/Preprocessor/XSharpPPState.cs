//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable disable
using System.Collections.Generic;
#if !MACROCOMPILER
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
#endif

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    /// <summary>What a run of <see cref="XSharpPreprocessor"/> is for.</summary>
    internal enum PPMode : byte
    {
        /// <summary>The compiler and the VSParser build (the old constructor): directives, defines, macros and UDCs as always.</summary>
        Compiler,

        /// <summary>
        /// The IDE's UDC rule set: directives are processed as the compiler processes them (rules built, #if branches honored,
        /// includes read), every rule built is stamped with <see cref="XSharpPreprocessor.DirectiveOrdinal"/>, no active line is
        /// substituted and nothing is written.
        /// </summary>
        RulesOnly,

        /// <summary>
        /// The IDE's UDC match of one statement against a rule set (its start state is read, never changed): a directive line, also one a
        /// rule produces, is never run; the tokens keep their positions (the compiler's position rewrite is skipped, as in the VSParser
        /// build); <see cref="XSharpPreprocessor.MatchObserver"/> sees every rule match up to <see cref="XSharpPreprocessor.MaxRuleOrdinal"/>.
        /// </summary>
        Match,
    }

    /// <summary>The rules and the #define symbols a preprocessor run starts from or ends with.</summary>
    internal sealed class PPState
    {
        internal PPState(PPRuleDictionary commands, PPRuleDictionary translates, IDictionary<string, IList<XSharpToken>> defines)
        {
            Commands = commands;
            Translates = translates;
            Defines = defines;
        }

        /// <summary>The #command / #xcommand / #ycommand rules.</summary>
        internal PPRuleDictionary Commands { get; }

        /// <summary>The #translate / #xtranslate / #ytranslate rules and the pseudo function #defines.</summary>
        internal PPRuleDictionary Translates { get; }

        /// <summary>The #define symbols and their values.</summary>
        internal IDictionary<string, IList<XSharpToken>> Defines { get; }
    }
}
