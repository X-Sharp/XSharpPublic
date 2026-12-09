//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Threading;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>The places of the new IDE parser path that construct an <see cref="XSharpLexer"/>; the key of <see cref="XsAntlrLexCounters"/>.</summary>
    internal enum XsAntlrLexSite : byte
    {
        /// <summary>The whole-file lex of the switch-off path (<c>XsTokenAdapter.LexFileTokens</c>; the header cache's first run is native).</summary>
        FileLex,
        /// <summary>The slice lex of the incremental parser (<c>XsTokenAdapter.LexSlice</c>).</summary>
        SliceLex,
        /// <summary>The plain string lex (<c>XsTokenAdapter.Lex</c>).</summary>
        PlainLex,
        /// <summary>The include-name lex of the header cache (native; counted only by the parity checks' today side).</summary>
        HeaderIncludeNames,
        /// <summary>The statement lex of the UDC matcher (this and the next four: switch off only).</summary>
        UdcMatch,
        /// <summary>The standard-header rule build.</summary>
        UdcHeaderRules,
        /// <summary>The file rule build.</summary>
        UdcFileRules,
        /// <summary>The open-comment check before a rule build.</summary>
        UdcCommentClose,
        /// <summary>The directive lex of the UDC directive list.</summary>
        UdcDirectives,
        /// <summary>The IDE's lexer-only token view (<c>SourceLexer</c>), switch off.</summary>
        SourceLexer,
    }

    /// <summary>
    /// The process-wide count of <see cref="XSharpLexer"/> constructions on the new IDE path, per <see cref="XsAntlrLexSite"/>:
    /// every such construction goes through <see cref="Create"/>, so the log field <c>antlrlex=</c> (<see cref="Total"/>)
    /// shows that no lexer is left on the switch-on path. The count is attributed here at the call sites; <see cref="XSharpLexer"/>
    /// itself holds no counter.
    /// </summary>
    internal static class XsAntlrLexCounters
    {
        private static readonly int[] s_counts = new int[Enum.GetValues(typeof(XsAntlrLexSite)).Length];

        /// <summary>Counts the construction for <paramref name="site"/> and calls <see cref="XSharpLexer.Create(string, string, CSharpParseOptions)"/>.</summary>
        internal static XSharpLexer Create(XsAntlrLexSite site, string text, string fileName, CSharpParseOptions options)
        {
            Interlocked.Increment(ref s_counts[(int)site]);
            var lexer = XSharpLexer.Create(text, fileName, options);
            // the new IDE path and the comparison tools want today's tokens whatever the lexer mode of the options is
            lexer.ForceOldEngine = true;
            return lexer;
        }

        internal static int Get(XsAntlrLexSite site) => Volatile.Read(ref s_counts[(int)site]);

        /// <summary>The constructions of every site.</summary>
        internal static int Total
        {
            get
            {
                int sum = 0;
                for (int i = 0; i < s_counts.Length; i++)
                {
                    sum += Volatile.Read(ref s_counts[i]);
                }
                return sum;
            }
        }

        internal static void Reset()
        {
            for (int i = 0; i < s_counts.Length; i++)
            {
                Interlocked.Exchange(ref s_counts[i], 0);
            }
        }
    }
}
