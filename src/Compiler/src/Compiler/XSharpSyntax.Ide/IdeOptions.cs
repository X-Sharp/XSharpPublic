namespace XSharp.Syntax.Ide
{
    /// <summary>What <see cref="XsIdeAdapter"/> builds, and for which dialect.</summary>
    public sealed class IdeOptions
    {
        /// <summary>
        /// "Core" or "VO". It selects the lexer options. Entities and parameters without a type are USUAL in every dialect, as
        /// in XsParser (XSourceEntity.TypeName); the dialect-dependent default for untyped locals (OBJECT in Core, USUAL
        /// otherwise) applies to <see cref="Locals"/> only.
        /// </summary>
        public string Dialect { get; set; } = "Core";

        /// <summary>
        /// The project's parse option values (XsIdeAdapter.ParseOptionsFor(dialect, values): "memvar+", ...); null or empty: the
        /// dialect alone, as before. The differential runner passes those of the FoxPro corpus files (CorpusFiles.OptionValuesFor).
        /// </summary>
        public System.Collections.Generic.IReadOnlyList<string> VsValues { get; set; }

        /// <summary>
        /// The absolute path of the source file. The preprocessor resolves relative #include files against its folder (an
        /// #ifdef can depend on a #define from an include, as in XsParser). Null: no file, only the include paths count.
        /// </summary>
        public string SourcePath { get; set; }

        /// <summary>Fill <see cref="IdeFile.Blocks"/>.</summary>
        public bool Blocks { get; set; }

        /// <summary>Fill <see cref="IdeFile.LocalsByEntity"/>.</summary>
        public bool Locals { get; set; }

        /// <summary>Fill <see cref="IdeFile.Unsupported"/> (the parse diagnostics and the opaque UDC statements).</summary>
        public bool Unsupported { get; set; } = true;

        /// <summary>Lex with the native lexer (see <see cref="IdeParseOptions.NativeLexer"/>). Default on.</summary>
        public bool NativeLexer { get; set; } = true;

        /// <summary>The lexer of <see cref="NativeLexer"/>.</summary>
        internal InternalSyntax.XsLexerKind Lexer => NativeLexer ? InternalSyntax.XsLexerKind.Native : InternalSyntax.XsLexerKind.Antlr;
    }
}
