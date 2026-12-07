//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
// The macro compiler's part of the shared preprocessor: what the compiler does with ANTLR or Roslyn.
using System.Collections.Generic;
using System.Text;

namespace Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax
{
    /// <summary>A token that the preprocessor creates (a define value, a rule result), with the token it came from.</summary>
    internal class XSharpPPToken : Token
    {
        readonly XSharpToken sourceSymbol;

        internal XSharpPPToken(TokenType type, string text, XSharpToken token, bool defaultChannel = false) : base(token, type, text)
        {
            this.sourceSymbol = token;
            if (defaultChannel)
                Channel = Channel.Default;
        }

        internal XSharpPPToken(XSharpToken token, XSharpToken source, bool defaultChannel = false) : base(token)
        {
            this.sourceSymbol = source;
            if (defaultChannel)
                Channel = Channel.Default;
        }

        internal override XSharpToken SourceSymbol => sourceSymbol;
    }

    /// <summary>The lexer hook of the shared preprocessor, implemented by the macro compiler's own lexer.</summary>
    internal sealed class MacroLexerServices : IPPLexerServices
    {
        readonly Lexer _lexer;

        internal MacroLexerServices(Lexer lexer)
        {
            _lexer = lexer;
        }

        public bool HasPPIfdefs => _lexer.HasPPIfdefs;

        /// <summary>The include tokens of the macro lexer are never shared with those of the compiler's lexer.</summary>
        public string IncludeCachePartition => "macro-lexer";

        public ITokenSource IncludeTokenSource(IList<IToken> tokens, string sourceName)
        {
            var tokenSource = new TokenSource(null);
            tokenSource.Tokens.AddRange(tokens);
            tokenSource.SourceName = sourceName;
            return tokenSource;
        }

        public IList<XSharpToken> ReclassifyTokens(IList<XSharpToken> tokens) => _lexer.ReclassifyTokens(tokens);

        /// <summary>Lexes an include file; the macro lexer throws its errors itself, so the error list stays empty.</summary>
        public PPIncludeLex LexInclude(string text, string resolvedFileName, CSharpParseOptions options)
        {
            var lexer = new Lexer(text, options);
            var tokens = lexer.AllTokens();
            return new PPIncludeLex(tokens, lexer.MustBeProcessed, new List<ParseErrorData>());
        }
    }

    internal partial class XSharpPreprocessor
    {
        /// <summary>The preprocessor of a macro script.</summary>
        internal XSharpPreprocessor(Lexer lexer, CSharpParseOptions options, string fileName, Encoding encoding)
            : this(new MacroLexerServices(lexer), lexer.TokenSource, options, fileName, encoding, SourceHashAlgorithm.None, null)
        {
        }

        /// <summary>
        /// The copy of a define value that the conditionals-only include cache keeps; the IDE runs that mode, the macro compiler
        /// never does. Macro tokens hold no lexer, so a plain copy is enough.
        /// </summary>
        static IList<XSharpToken> DetachDefine(IList<XSharpToken> tokens, Dictionary<string, ITokenSource> sources)
        {
            if (tokens == null)
            {
                return null;
            }
            var result = new List<XSharpToken>(tokens.Count);
            foreach (var token in tokens)
            {
                result.Add(new XSharpToken(token));
            }
            return result;
        }
    }
}
