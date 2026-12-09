//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using Antlr4.Runtime;

namespace XSharp.Syntax.Bridge
{
    /// <summary>
    /// The tokens the bridge matches: the default-channel, non-EOF tokens of the preprocessed
    /// stream and its EOF. The bridge walks the green tree in token order, so the ordinal of a tree token is the bridge's cursor
    /// (<c>ContextBridge._pos</c>); there is no map from tree tokens to stream tokens. A tree token whose kind differs from the
    /// stream token at the cursor is a <see cref="TokenMismatchException"/>.
    /// </summary>
    internal sealed class StreamTokens
    {
        private StreamTokens(List<IToken> tokens, IToken eof)
        {
            Tokens = tokens;
            Eof = eof;
        }

        /// <summary>The default-channel, non-EOF tokens of the preprocessed stream.</summary>
        public IReadOnlyList<IToken> Tokens { get; }

        /// <summary>The EOF token of the stream (ANTLR's <c>source</c> rule matches it).</summary>
        public IToken Eof { get; }

        /// <summary>The default-channel tokens of <paramref name="streamTokens"/>, or null with <paramref name="failure"/> set when the stream has no EOF.</summary>
        public static StreamTokens? From(IList<IToken> streamTokens, out string? failure)
        {
            failure = null;
            var tokens = new List<IToken>(streamTokens.Count);
            IToken? eof = null;
            foreach (var t in streamTokens)
            {
                if (t.Type == TokenConstants.Eof)
                {
                    eof = t;
                }
                else if (t.Channel == TokenConstants.DefaultChannel)
                {
                    tokens.Add(t);
                }
            }
            if (eof == null)
            {
                failure = "the stream has no EOF token";
                return null;
            }
            return new StreamTokens(tokens, eof);
        }
    }

    /// <summary>A construct the bridge does not cover yet: counted as not bridged, never as a difference.</summary>
    internal sealed class NotBridgedException : Exception
    {
        public NotBridgedException(string kind, string reason) : base(kind + ": " + reason)
        {
            Kind = kind;
            Reason = reason;
        }

        /// <summary>The node kind (or construct name) that stopped the bridge.</summary>
        public string Kind { get; }

        public string Reason { get; }
    }

    /// <summary>
    /// The tree's tokens and the stream's tokens differ (a token the parser synthesized or dropped, a merge the bridge does not
    /// know, or the bridge visiting tokens out of order): the whole file is not bridged, no unit marker can resynchronize the cursor.
    /// </summary>
    internal sealed class TokenMismatchException : Exception
    {
        public TokenMismatchException(string message) : base(message)
        {
        }
    }
}
