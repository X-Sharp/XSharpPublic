//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// No Microsoft.VisualStudio types in this folder: the files are linked into
// the color seam tool.
using System;
using System.Collections.Concurrent;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using LanguageService.SyntaxTree;

namespace XSharp.LanguageService.Colorizer
{
    /// <summary>
    /// Builds XSharpToken objects for pieces of the new path (the IToken lines of the consumers that still read ITokens, B3).
    /// Every call makes new objects, so a consumer that changes a token (the tokenizer does) never touches shared state.
    /// Coordinates as the old path's per-line lists (whole-file lex): buffer start and stop indexes, Line 1 based, Column 0 based.
    /// A UDC keyword gets an Original of the word's lexer kind and the rule location and type its caller passes.
    /// No XSharp.Syntax.Ide type here (B2): the caller passes plain values.
    /// </summary>
    internal static class SyntheticTokens
    {
        // XSharpToken's constructors are internal to XSharp.VSParser: the tokens come from the lexer's public factory
        private static readonly ITokenFactory s_factory = XSharpLexer.Create(string.Empty, string.Empty).TokenFactory;

        /// <summary>A new token for <paramref name="piece"/> of <paramref name="s"/>: text, line and column from the source.</summary>
        internal static IToken Create(IXsTokenSource s, XsToken piece)
        {
            int line = s.LineOf(piece.Start);
            return Create(piece, s.TextOf(piece), line, piece.Start - s.LineStart(line));
        }

        /// <summary>A new token for <paramref name="piece"/> with the given text, 0 based line and column.</summary>
        internal static IToken Create(XsToken piece, string text, int line, int column) => Create(piece, text, line, column, null, 0);

        /// <summary>
        /// A new token for <paramref name="piece"/> with the given text, 0 based line and column; a UDC keyword gets the rule
        /// location <paramref name="udcLocation"/> (<see cref="RuleToken"/>, null: none) and the rule type
        /// <paramref name="udcType"/> (the VSParser UDCType) as the old lexer's token.
        /// </summary>
        internal static IToken Create(XsToken piece, string text, int line, int column, XSharpToken udcLocation, byte udcType)
        {
            var token = Make(piece.Kind, text, piece, line, column);
            if (piece.IsUdcKeyword)
            {
                token.Original = Make(piece.OriginalKind, text, piece, line, column);
                token.UDCLocation = udcLocation;
                token.UDCType = udcType;
            }
            return token;
        }

        // the token source of a rule token per file name: an empty lexer whose input stream carries the name (SourceName)
        private static readonly ConcurrentDictionary<string, Tuple<ITokenSource, ICharStream>> s_ruleSources =
            new ConcurrentDictionary<string, Tuple<ITokenSource, ICharStream>>(StringComparer.Ordinal);

        /// <summary>
        /// A new token for the location of a UDC rule, as the VSParser build's UDCLocation (the rule's first match token):
        /// type ID, <paramref name="text"/>, SourceName <paramref name="fileName"/>, Line 1 based, Column 0 based. No offset in
        /// the file (StartIndex and StopIndex -1): the rule set does not keep it.
        /// </summary>
        internal static XSharpToken RuleToken(string fileName, int line, int column, string text)
        {
            var source = s_ruleSources.GetOrAdd(fileName ?? string.Empty, name =>
            {
                ITokenSource lexer = XSharpLexer.Create(string.Empty, name);
                return Tuple.Create(lexer, lexer.InputStream);
            });
            return (XSharpToken)s_factory.Create(source, XSharpLexer.ID, text ?? string.Empty, XSharpLexer.DefaultTokenChannel, -1, -1, line, column);
        }

        /// <summary>
        /// A new token with the members of <paramref name="token"/> the consumers read (type, text, channel, indexes, line, column,
        /// a UDC keyword's Original as a copy too, UDCLocation and UDCType); for a shared token of the old path that is moved
        /// to a newer snapshot (SnapshotTokenSource).
        /// </summary>
        internal static XSharpToken Copy(IToken token)
        {
            var copy = CopyOne(token);
            if (token is XSharpToken xt)
            {
                var original = xt.Original;
                if (!ReferenceEquals(original, xt))
                    copy.Original = CopyOne(original);
                copy.UDCLocation = xt.UDCLocation;
                copy.UDCType = xt.UDCType;
            }
            return copy;
        }

        /// <summary>
        /// Moves <paramref name="token"/> (and a separate Original) by <paramref name="delta"/> to the 0 based
        /// <paramref name="line"/>; with <paramref name="clippedStop"/> &gt;= 0 the token ends there and gets
        /// <paramref name="clippedText"/>. Changes the token: only for fresh tokens and copies.
        /// </summary>
        internal static void Move(XSharpToken token, int delta, int line, int clippedStop, string clippedText)
        {
            var original = token.Original;
            MoveOne(token, delta, line, clippedStop, clippedText);
            if (!ReferenceEquals(original, token))
                MoveOne(original, delta, line, clippedStop, clippedText);
        }

        private static void MoveOne(XSharpToken token, int delta, int line, int clippedStop, string clippedText)
        {
            token.StartIndex += delta;
            token.StopIndex = clippedStop >= 0 ? clippedStop : token.StopIndex + delta;
            token.Line = line + 1;
            if (clippedText != null)
                token.Text = clippedText;
        }

        private static XSharpToken CopyOne(IToken token)
        {
            var copy = (XSharpToken)s_factory.Create(token.Type, token.Text);
            copy.Channel = token.Channel;
            copy.StartIndex = token.StartIndex;
            copy.StopIndex = token.StopIndex;
            copy.Line = token.Line;
            copy.Column = token.Column;
            return copy;
        }

        /// <summary>The lexer channel of a role: the reverse of LexerTokenSource's table.</summary>
        internal static int ChannelOf(XsTokenRole role)
        {
            switch (role)
            {
                case XsTokenRole.Code:
                    return XSharpLexer.DefaultTokenChannel;
                case XsTokenRole.Whitespace:
                case XsTokenRole.Comment:
                case XsTokenRole.LineContinuation:
                case XsTokenRole.EndOfLine:
                    return XSharpLexer.Hidden;
                case XsTokenRole.DocComment:
                    return XSharpLexer.XMLDOCCHANNEL;
                case XsTokenRole.Preprocessor:
                    return XSharpLexer.PREPROCESSORCHANNEL;
                case XsTokenRole.Excluded:
                    return XSharpLexer.DEFOUTCHANNEL;
                default:
                    throw new ArgumentOutOfRangeException(nameof(role), role, null);
            }
        }

        private static XSharpToken Make(int kind, string text, XsToken piece, int line, int column)
        {
            var token = (XSharpToken)s_factory.Create(kind, text);
            token.Channel = ChannelOf(piece.Role);
            token.StartIndex = piece.Start;
            token.StopIndex = piece.End - 1;
            token.Line = line + 1;
            token.Column = column;
            return token;
        }
    }
}
