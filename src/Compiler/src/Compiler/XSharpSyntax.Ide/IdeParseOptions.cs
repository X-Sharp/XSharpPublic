//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections.Generic;
using System.Linq;

namespace XSharp.Syntax.Ide
{
    /// <summary>What <see cref="XsIdeDocument"/> parses with and what it builds.</summary>
    public sealed class IdeParseOptions
    {
        /// <summary>"Core", "VO", "XPP", "Harbour" or "FoxPro" (<see cref="XsIdeDocument.Supports"/>); the dialect name of the built <see cref="IdeFile"/>.</summary>
        public string Dialect { get; set; } = "Core";

        /// <summary>
        /// The project's option values, as the code model passes them to XParseOptions.FromVsValues ("dialect:VO", "d:A;B",
        /// "nostddefs+", "i:folder", ...). Without a "dialect:" value the facade adds one from <see cref="Dialect"/>.
        /// </summary>
        public IReadOnlyList<string> VsValues { get; set; } = Array.Empty<string>();

        /// <summary>The absolute path of the source file; relative #include files resolve against its folder. Null or empty: no file.</summary>
        public string SourcePath { get; set; }

        /// <summary>Fill <see cref="IdeFile.Blocks"/>.</summary>
        public bool Blocks { get; set; }

        /// <summary>Fill <see cref="IdeFile.LocalsByEntity"/>.</summary>
        public bool Locals { get; set; }

        /// <summary>Fill <see cref="IdeFile.Unsupported"/> (the parse diagnostics and the opaque UDC statements).</summary>
        public bool Unsupported { get; set; } = true;

        /// <summary>Fill <see cref="IdeParseResult.Comments"/>.</summary>
        public bool Comments { get; set; }

        /// <summary>
        /// Skim the entity bodies instead of parsing them: the parser keeps their tokens in one unparsed node and the model
        /// is built from the declarations only (the walker's cold parse). Valid only with
        /// <see cref="Blocks"/>, <see cref="Locals"/> and <see cref="Unsupported"/> off, which read the bodies;
        /// <see cref="XsIdeDocument.Parse"/> throws an <see cref="ArgumentException"/> for any other combination. An
        /// <see cref="XsIdeDocument.Update"/> of such a document parses the new text in full again, skimming again.
        /// </summary>
        public bool SkipBodies { get; set; }

        /// <summary>Build every reused result in full as well and fail on a difference (tests only).</summary>
        public bool VerifyReuse { get; set; }

        /// <summary>
        /// Lex with the native lexer: files it covers take the native path, the rest today's path
        /// (<see cref="IdeParseResult.LexRoute"/> says which); the document's reparses keep the choice. Off: today's lexer for
        /// every file. Default on.
        /// </summary>
        public bool NativeLexer { get; set; } = true;

        /// <summary>
        /// A copy of every option, <see cref="VsValues"/> included, that the caller cannot change any more: the document
        /// keeps the copy, so changing the caller's options after <see cref="XsIdeDocument.Parse"/> cannot get around its checks.
        /// </summary>
        internal IdeParseOptions Clone() => new IdeParseOptions
        {
            Dialect = Dialect,
            VsValues = VsValues == null ? null : VsValues.ToArray(),
            SourcePath = SourcePath,
            Blocks = Blocks,
            Locals = Locals,
            Unsupported = Unsupported,
            Comments = Comments,
            SkipBodies = SkipBodies,
            VerifyReuse = VerifyReuse,
            NativeLexer = NativeLexer,
        };

        /// <summary>The lexer of <see cref="NativeLexer"/>.</summary>
        internal InternalSyntax.XsLexerKind Lexer => NativeLexer ? InternalSyntax.XsLexerKind.Native : InternalSyntax.XsLexerKind.Antlr;
    }
}
