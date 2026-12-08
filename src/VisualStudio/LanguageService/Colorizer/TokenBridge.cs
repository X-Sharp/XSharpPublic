//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;
using LanguageService.SyntaxTree;
using XSharp.Settings;
using XSharpModel;

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>
    /// The token bridge: the token lists of the new path for the consumers that still read the old whole-file lex
    /// (XDocument.Tokens: Find All References, signature help, lookup). No XSharp.Syntax.Ide type here: the new path is
    /// reached through the NoInlining statics of <see cref="TreeTokenSource"/>, so that with the new-parser option off nothing
    /// loads that assembly. Not linked into the color seam tool (it reads the code model).
    /// </summary>
    internal static class TokenBridge
    {
        /// <summary>
        /// The bridge replaces the old lex of <paramref name="file"/>: the new-parser option is on (XSettings.UseNewParser) and
        /// the new parser supports the dialect of the file's project. False without a file or project options.
        /// </summary>
        internal static bool AppliesTo(XFile file)
        {
            if (!XSettings.UseNewParser || file == null)
                return false;
            var options = file.Project?.ParseOptions;
            return options != null && Supports(options.Dialect.ToString());
        }

        /// <summary>
        /// A brake is set (Disable Entity Parsing or Disable Syntax Colorization): where the bridge
        /// applies, a consumer lexes with <see cref="LexOnly"/> then, never with <see cref="Lex(XFile, string)"/>, which parses. Read
        /// per call (the boxes can change). Names no XSharp.Syntax.Ide type.
        /// </summary>
        internal static bool BrakeSet() => NewPathSources.BrakeSet(XSettings.DisableEntityParsing, XEditorSettings.DisableSyntaxHighlighting);

        /// <summary>
        /// The token list of <paramref name="text"/> from the new lexer's lexer-only view (no parse), with
        /// the dialect, option values and path of <paramref name="file"/> as <see cref="Lex(XFile, string)"/> maps them; the shape
        /// of the bridge's list (every line, the end of file token last). For a brake (<see cref="BrakeSet"/>). Not counted (lexonly
        /// counts versions, a text such as signature help's arguments is none; NewPathSources.LexOnlyLines), not
        /// bridgelex either. Callers check <see cref="AppliesTo"/> first.
        /// </summary>
        internal static IList<IToken> LexOnly(XFile file, string text)
        {
            if (file == null)
                throw new ArgumentNullException(nameof(file));
            var options = file.Project?.ParseOptions ?? XParseOptions.Default;
            var values = options.VsValues == null ? Array.Empty<string>() : options.VsValues.ToArray();
            // both NoInlining: the XSharp.Syntax.Ide types stay behind them
            return NewPathSources.LexOnlyTokens(NewPathSources.LexOnlyLines(text, file.FullPath, options.Dialect.ToString(), values, 0, null, null));
        }

        /// <summary>Kept out of AppliesTo: its JIT never touches TreeTokenSource, whose fields name XSharp.Syntax.Ide types.</summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private static bool Supports(string dialect) => TreeTokenSource.Supports(dialect);

        /// <summary>
        /// The whole-file token list of <paramref name="text"/> on the new path (<see cref="TreeTokenSource.WholeFile"/>), with the
        /// dialect, option values and path of <paramref name="file"/> as SourceWalker.NewDocument maps them (the project's parse
        /// options; XParseOptions.Default without them). Counted (<see cref="TokenSeamCounters.BridgeLex"/>). Callers check
        /// <see cref="AppliesTo"/> first. On the UI thread (signature help) inside XsIdeDocument.CachedUdcRulesOnly:
        /// no UDC rule build there, an uncached rule set leaves the UDC words unmarked; off it (Find All References) the parse
        /// may build the rules. A parse that fails gives the lexer-only list (counted as lexonly, logged once per
        /// file), no exception.
        /// </summary>
        internal static IList<IToken> Lex(XFile file, string text)
            => Lex(file, text, false, out _);

        /// <summary>
        /// <see cref="Lex(XFile, string)"/> that also returns the parse of the text: the IdeParseResult, with the
        /// comments collected, as an object (no XSharp.Syntax.Ide type here), for SourceWalker.Parse(text, FALSE, parse) of the
        /// same file and text; Find All References parses each file once this way.
        /// </summary>
        internal static IList<IToken> Lex(XFile file, string text, out object parse)
            => Lex(file, text, true, out parse);

        private static IList<IToken> Lex(XFile file, string text, bool comments, out object parse)
        {
            if (file == null)
                throw new ArgumentNullException(nameof(file));
            var options = file.Project?.ParseOptions ?? XParseOptions.Default;
            var values = options.VsValues == null ? Array.Empty<string>() : options.VsValues.ToArray();
            TokenSeamCounters.CountBridgeLex();
            return WholeFile(text, file.FullPath, options.Dialect.ToString(), values, comments, out parse);
        }

        /// <summary>
        /// The whole-file token list of an installed <paramref name="source"/> (<see cref="TreeTokenSource.WholeFileTokens"/>:
        /// the shape of <see cref="Lex(XFile, string)"/>, new tokens per call) without a parse or a lex, not counted; null for any
        /// other source (the old path's LexerTokenSource, a seam) and for null. NoInlining: the cast names TreeTokenSource.
        /// </summary>
        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        internal static IList<IToken> WholeFileTokensOf(IXsTokenSource source)
            => (source as TreeTokenSource)?.WholeFileTokens();

        [System.Runtime.CompilerServices.MethodImpl(System.Runtime.CompilerServices.MethodImplOptions.NoInlining)]
        private static IList<IToken> WholeFile(string text, string path, string dialect, string[] values, bool comments, out object parse)
        {
            using (Microsoft.VisualStudio.Shell.ThreadHelper.CheckAccess() ? TreeTokenSource.CachedUdcRulesOnly() : null)
            {
                return TreeTokenSource.WholeFile(text, path, dialect, values, comments, out parse, XSharp.Support.Logger.Information);
            }
        }

        /// <summary>
        /// The tokens of the statement around <paramref name="position"/> in <paramref name="s"/>: back from its line while the
        /// line is a continuation of the line before (<see cref="LineFlags.IsContinued"/>), then the tokens of that first line with
        /// its continuation lines (<see cref="IXsTokenSource.LineTokens"/> with continuation).
        /// </summary>
        internal static IList<IToken> StatementTokens(IXsTokenSource s, int position)
        {
            if (s == null)
                throw new ArgumentNullException(nameof(s));
            int line = s.LineOf(position);
            while (line > 0 && ColorCore.FlagsOf(s, line).HasFlag(LineFlags.IsContinued))
                line--;
            return s.LineTokens(line, true);
        }
    }
}
