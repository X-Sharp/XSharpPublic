//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Runtime.CompilerServices;
using XSharp.LanguageService.Colorizer;

namespace XSharp.LanguageService
{
    /// <summary>
    /// The broken directive lines of the new parser's tree as the editor's error tags. The span is the
    /// directive line (an error of an include file is on the <c>#include</c> line) and the message is the text of the parse
    /// diagnostic (the one source of those texts is XsParseDiagnostics: nothing here depends on the diagnostic's code, which is 0 for
    /// XS9150-9152). No other parse diagnostic becomes a tag (XS9002 and the like stay invisible as before).
    /// <para>The ONLY type of the Errors folder that touches XSharp.Syntax.Ide: call <see cref="For"/> only when the new parser is
    /// on (a source is installed), so that the assembly stays unloaded with the option off (see TreeTokenSource).</para>
    /// </summary>
    internal static class DirectiveErrorTags
    {
        private static readonly IReadOnlyList<(int Start, int Length, string Message)> None = Array.Empty<(int Start, int Length, string Message)>();

        /// <summary>
        /// The tags of the tree behind <paramref name="source"/>: positions in the text of the source's version, in source order. Empty
        /// for null, for a source that is not a tree (the old lexer's, a lexer-only source of a failed version) and when the
        /// native lexer switch is off (the lex records no directive error then).
        /// </summary>
        [MethodImpl(MethodImplOptions.NoInlining)]
        internal static IReadOnlyList<(int Start, int Length, string Message)> For(IXsTokenSource source)
        {
            if (!(source is TreeTokenSource tree) || tree.IsLexOnly)
            {
                return None;
            }
            var diagnostics = tree.View.DirectiveDiagnostics();
            if (diagnostics.Count == 0)
            {
                return None;
            }
            var result = new List<(int Start, int Length, string Message)>(diagnostics.Count);
            foreach (var diagnostic in diagnostics)
            {
                result.Add((diagnostic.Start, diagnostic.Length, diagnostic.Message));
            }
            return result;
        }
    }
}
