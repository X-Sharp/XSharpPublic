//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using System.Diagnostics.CodeAnalysis;
using System.Text;
using System.Threading;
using System.Threading.Tasks;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Text;

namespace XSharp.Syntax
{
    /// <summary>
    /// Syntax tree of the Roslyn-style X# parser. Holds the red root, the source text and the parse options.
    /// Core members that the parser does not need throw <see cref="NotSupportedException"/>
    /// (listed in src/Compiler/src/Tools/XsSyntaxGenerator/FORK-NOTES.md).
    /// </summary>
    internal sealed class XsSyntaxTree : SyntaxTree
    {
        private readonly CompilationUnitSyntax _root;
        private readonly SourceText _text;
        private readonly CSharpParseOptions _options;
        private readonly string _path;
        private readonly XsParseMode _mode;
        private readonly InternalSyntax.XsReparseOutcome _outcome;
        private readonly InternalSyntax.XsLexerKind _lexer;
        private ImmutableArray<Diagnostic> _parseDiagnostics;
        private SourceText? _lineText;

        private XsSyntaxTree(CompilationUnitSyntax root, SourceText text, CSharpParseOptions options, string path, XsParseMode mode,
            InternalSyntax.XsReparseOutcome outcome = InternalSyntax.XsReparseOutcome.FullParse, InternalSyntax.XsLexerKind lexer = InternalSyntax.XsLexerKind.Antlr)
        {
            _root = root;
            _text = text;
            _options = options;
            _path = path;
            _mode = mode;
            _outcome = outcome;
            _lexer = lexer;
        }

        /// <summary>Creates a tree for a green root. The red root node is created here and owned by the tree.</summary>
        /// <param name="lexer">The lexer the tree's parses run on: a reparse passes it on.</param>
        internal static XsSyntaxTree Create(InternalSyntax.CompilationUnitSyntax green, SourceText text, CSharpParseOptions options, string path = "", XsParseMode mode = XsParseMode.Ide,
            InternalSyntax.XsReparseOutcome outcome = InternalSyntax.XsReparseOutcome.FullParse, InternalSyntax.XsLexerKind lexer = InternalSyntax.XsLexerKind.Antlr)
        {
            var root = (CompilationUnitSyntax)green.CreateRed();
            var tree = new XsSyntaxTree(root, text, options, path, mode, outcome, lexer);
            root._syntaxTree = tree;
            return tree;
        }

        /// <summary>
        /// The lexer this tree's parses run on: the full lex (<see cref="InternalSyntax.XsLex.File"/>), the slice
        /// lexes of an incremental reparse and the fallback full parse; <see cref="InternalSyntax.XsLexerKind.Antlr"/> unless an entry point
        /// asked for the native lexer.
        /// </summary>
        internal InternalSyntax.XsLexerKind Lexer => _lexer;

        /// <summary>
        /// The route of this tree's last full lex (<see cref="InternalSyntax.XsLex.File"/>; an incremental reparse keeps it):
        /// <see cref="InternalSyntax.XsLexRoute.Native"/>, or today's path with the reason; <see cref="InternalSyntax.XsLexRoute.AntlrOff"/>
        /// for a tree without a file lex (ParseTokens).
        /// </summary>
        internal InternalSyntax.XsLexRoute LexRoute => _lex?.Route ?? InternalSyntax.XsLexRoute.AntlrOff;

        /// <summary>
        /// The reason of <see cref="LexRoute"/> (<see cref="InternalSyntax.XsFileLex.Reason"/>): for
        /// <see cref="InternalSyntax.XsLexRoute.NativePreprocessor"/> the former today's-path route, else the route itself.
        /// </summary>
        internal InternalSyntax.XsLexRoute LexReason => _lex?.Reason ?? InternalSyntax.XsLexRoute.AntlrOff;

        /// <summary>Tree for a red root that was created without a tree (see <see cref="XsSyntaxNode"/>.SyntaxTreeCore).</summary>
        internal static XsSyntaxTree CreateForDetachedRoot(CompilationUnitSyntax root)
            => new XsSyntaxTree(root, root.GetText(), CSharpParseOptions.Default, string.Empty, XsParseMode.Ide);

        /// <summary>
        /// Lexes (XsTokenAdapter.LexFile, without a file path) and parses <paramref name="text"/> into a full-fidelity tree:
        /// <c>Root.ToFullString()</c> is always the text. Syntax errors do not throw; they are reported by
        /// <see cref="GetParseDiagnostics"/>. <paramref name="mode"/> selects the UDC fallback (see <see cref="XsParseMode"/>).
        /// </summary>
        public static XsSyntaxTree ParseText(SourceText text, CSharpParseOptions options, XsParseMode mode = XsParseMode.Ide)
            => ParseText(text, options, mode, string.Empty);

        /// <summary>
        /// <see cref="ParseText(SourceText, CSharpParseOptions, XsParseMode)"/> for the file <paramref name="path"/>: the
        /// preprocessor resolves relative #include files against it, and it is the tree's <see cref="FilePath"/>.
        /// The preprocessor runs as in XsParser (XsTokenAdapter.LexFile): code that #if/#ifdef excludes is
        /// <see cref="XsSyntaxKind.DisabledTextTrivia"/>.
        /// </summary>
        public static XsSyntaxTree ParseText(SourceText text, CSharpParseOptions options, XsParseMode mode, string path)
            => ParseText(text, options, mode, path, skipBodies: false);

        /// <summary>
        /// <see cref="ParseText(SourceText, CSharpParseOptions, XsParseMode, string)"/> for the walker parse: with
        /// <paramref name="skipBodies"/> an Ide mode parse skims the entity bodies (<see cref="SkipsBodies"/>, <see cref="SkippedBodies"/>,
        /// <see cref="FullBodies"/>); Compiler mode ignores it.
        /// </summary>
        internal static XsSyntaxTree ParseText(SourceText text, CSharpParseOptions options, XsParseMode mode, string path, bool skipBodies)
            => ParseText(text, options, mode, path, skipBodies, InternalSyntax.XsUdcRulesMode.Build);

        /// <summary>
        /// <see cref="ParseText(SourceText, CSharpParseOptions, XsParseMode, string, bool)"/> with the way an Ide mode parse gets the
        /// document's UDC rule set: <see cref="InternalSyntax.XsUdcRulesMode.Build"/> builds it when it is not
        /// cached, <see cref="InternalSyntax.XsUdcRulesMode.CachedOnly"/> (a parse on the UI thread) takes a cached one only and leaves
        /// the rules pending otherwise (<see cref="UdcRulesPending"/>: nothing claimed, no XS9002).
        /// </summary>
        internal static XsSyntaxTree ParseText(SourceText text, CSharpParseOptions options, XsParseMode mode, string path, bool skipBodies, InternalSyntax.XsUdcRulesMode udcMode)
            => ParseText(text, options, mode, path, skipBodies, udcMode, InternalSyntax.XsLexerKind.Antlr);

        /// <summary>
        /// <see cref="ParseText(SourceText, CSharpParseOptions, XsParseMode, string, bool, InternalSyntax.XsUdcRulesMode)"/> on the lexer
        /// <paramref name="lexer"/>: the file is lexed by <see cref="InternalSyntax.XsLex.File"/>, and the tree carries
        /// the lexer (<see cref="Lexer"/>) to its reparses and the route of the lex (<see cref="LexRoute"/>).
        /// </summary>
        internal static XsSyntaxTree ParseText(SourceText text, CSharpParseOptions options, XsParseMode mode, string path, bool skipBodies, InternalSyntax.XsUdcRulesMode udcMode,
            InternalSyntax.XsLexerKind lexer)
        {
            path ??= string.Empty;
            var green = ParseGreen(text, options, mode, path, skipBodies, udcMode, lexer, out var lex, out var skippedBodies, out var fullBodies);
            var tree = Create(green, text, options, path, mode, lexer: lexer);
            tree.SetLex(lex);
            tree.SetSkim(skipBodies, skippedBodies, fullBodies);
            return tree;
        }

        /// <summary>
        /// The tree was parsed with <c>skipBodies</c> in Ide mode: the bodies of its entities are <see cref="UnparsedStatementsSyntax"/>
        /// (except those that <see cref="FullBodies"/> counts). Such a tree is never reparsed incrementally (<see cref="ParseIncremental(SourceText)"/>:
        /// the incremental parser reuses green nodes and cannot take unparsed ones); a reparse skims again. The parse
        /// diagnostics of the skimmed bodies are not produced: <see cref="GetParseDiagnostics"/> reports nothing inside them.
        /// </summary>
        internal bool SkipsBodies { get; private set; }

        /// <summary>The entity bodies of this tree that were skimmed (empty ones included); 0 for a tree that does not skim.</summary>
        internal int SkippedBodies { get; private set; }

        /// <summary>The entity bodies of this skimming tree that were parsed in full (a local function in them); 0 for a tree that does not skim.</summary>
        internal int FullBodies { get; private set; }

        private void SetSkim(bool skipBodies, int skippedBodies, int fullBodies)
        {
            SkipsBodies = skipBodies && _mode == XsParseMode.Ide;       // Compiler mode ignores the flag
            SkippedBodies = skippedBodies;
            FullBodies = fullBodies;
        }

        /// <summary>The tokens per token container of a <see cref="LexOnly(SourceText, CSharpParseOptions, string)"/> tree (keeps the descent to a line short).</summary>
        private const int LexOnlyContainerSize = 256;

        /// <summary>
        /// No old-lexer fallback: a token-only tree of <paramref name="text"/>, for the IDE's colors when
        /// the parser fails on the file. The text is lexed as <see cref="ParseText(SourceText, CSharpParseOptions, XsParseMode, string)"/>
        /// lexes it (XsTokenAdapter.LexFile: the preprocessor marks the inactive code, which becomes
        /// <see cref="XsSyntaxKind.DisabledTextTrivia"/>), and no parser runs: the compilation unit holds the lexer's green tokens in
        /// <see cref="SkippedEntitySyntax"/> containers of at most <see cref="LexOnlyContainerSize"/> tokens, without the error mark,
        /// so <see cref="GetParseDiagnostics"/> is empty. <c>Root.ToFullString()</c> is the text. Ide mode, with the include files and
        /// directive starts of the lex; no UDC rule set (<see cref="UdcRuleSet"/> null). Never reparsed (<see cref="IsLexOnly"/>).
        /// Exceptions of today's lexer propagate; a failure of the native lexer gives a tree without tokens
        /// (<see cref="NoTokens"/>, <see cref="LexRoute"/> <see cref="InternalSyntax.XsLexRoute.AntlrInternalFailure"/>, no include
        /// files, no directive starts).
        /// </summary>
        internal static XsSyntaxTree LexOnly(SourceText text, CSharpParseOptions options, string path)
            => LexOnly(text, options, path, InternalSyntax.XsLexerKind.Antlr);

        /// <summary><see cref="LexOnly(SourceText, CSharpParseOptions, string)"/> on the lexer <paramref name="lexer"/> (<see cref="InternalSyntax.XsLex.File"/>).</summary>
        internal static XsSyntaxTree LexOnly(SourceText text, CSharpParseOptions options, string path, InternalSyntax.XsLexerKind lexer)
        {
            if (text == null)
            {
                throw new ArgumentNullException(nameof(text));
            }
            path ??= string.Empty;
            ImmutableArray<InternalSyntax.XsGreenToken> tokens;
            InternalSyntax.XsFileLex fileLex;
            try
            {
                tokens = InternalSyntax.XsLex.File(text.ToString(), options, path, lexer, collectDirectives: true, out fileLex);
            }
            catch (Exception) when (lexer == InternalSyntax.XsLexerKind.Native)
            {
                // this tree is the fallback of the token paths, so a native-lexer failure (traced and counted
                // by XsLex.File) gives a tree without tokens, never today's lexer and never an exception
                tokens = NoTokens(text);
                fileLex = new InternalSyntax.XsFileLex
                {
                    IncludeFiles = ImmutableArray<string>.Empty,
                    Route = InternalSyntax.XsLexRoute.AntlrInternalFailure,
                    Reason = InternalSyntax.XsLexRoute.AntlrInternalFailure,
                };
            }
            var lex = LexStateOf(fileLex);
            int count = tokens.Length;
            InternalSyntax.XsGreenToken endOfFile;
            if (count > 0 && tokens[count - 1].Kind == XsSyntaxKind.EndOfFileToken)
            {
                endOfFile = tokens[--count];
            }
            else
            {
                endOfFile = new InternalSyntax.XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, null, null);
            }
            var members = new Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxListBuilder<InternalSyntax.MemberDeclarationSyntax>((count + LexOnlyContainerSize - 1) / LexOnlyContainerSize);
            for (int start = 0; start < count; start += LexOnlyContainerSize)
            {
                int end = Math.Min(count, start + LexOnlyContainerSize);
                var list = new Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxListBuilder<InternalSyntax.XsGreenToken>(end - start);
                for (int i = start; i < end; i++)
                {
                    list.Add(tokens[i]);
                }
                // not via XsSyntaxFactory (its green-node cache), as XsLanguageParser.ParseSkippedEntity; no error mark: nothing is reported
                members.Add(new InternalSyntax.SkippedEntitySyntax(XsSyntaxKind.SkippedEntity, list.ToList().Node));
            }
            var green = InternalSyntax.XsSyntaxFactory.CompilationUnit(members.ToList(), endOfFile);
            var tree = Create(green, text, options, path, XsParseMode.Ide, lexer: lexer);
            tree.SetLex(lex);
            tree.IsLexOnly = true;
            return tree;
        }

        /// <summary>
        /// The tokens of a lexer-only tree whose native lex failed: only the end-of-file token, its leading trivia the text,
        /// each line as one whitespace trivia and its line break as an end-of-line trivia, so the tree stays lossless and no lexer runs
        /// over the text again (the token view has no code pieces, only whitespace and line breaks).
        /// </summary>
        private static ImmutableArray<InternalSyntax.XsGreenToken> NoTokens(SourceText text)
        {
            var trivia = new List<InternalSyntax.XsGreenTrivia>();
            foreach (var line in text.Lines)
            {
                if (line.Span.Length > 0)
                {
                    trivia.Add(new InternalSyntax.XsGreenTrivia(XsSyntaxKind.WhitespaceTrivia, text.ToString(line.Span)));
                }
                if (line.EndIncludingLineBreak > line.End)
                {
                    trivia.Add(new InternalSyntax.XsGreenTrivia(XsSyntaxKind.EndOfLineTrivia, text.ToString(TextSpan.FromBounds(line.End, line.EndIncludingLineBreak))));
                }
            }
            GreenNode? leading = trivia.Count switch
            {
                0 => null,
                1 => trivia[0],
                _ => Microsoft.CodeAnalysis.Syntax.InternalSyntax.SyntaxList.List(trivia.ToArray()),
            };
            return ImmutableArray.Create(new InternalSyntax.XsGreenToken(XsSyntaxKind.EndOfFileToken, string.Empty, leading, null));
        }

        /// <summary>The tree is a token-only tree of <see cref="LexOnly(SourceText, CSharpParseOptions, string)"/> (no parse ran); it is never reparsed incrementally.</summary>
        internal bool IsLexOnly { get; private set; }

        /// <summary>
        /// Parses an already lexed (and preprocessed) token stream, all channels: the oracle (XsOracle) hands it the
        /// preprocessor output that the ANTLR parser reads. The tree's text is the green root's <c>ToFullString()</c>, the text
        /// of the tokens, not of a source file; the tree has no path and no include files.
        /// </summary>
        internal static XsSyntaxTree ParseTokens(IList<Antlr4.Runtime.IToken> tokens, CSharpParseOptions options, XsParseMode mode)
            => ParseTokens(tokens, options, mode, null);

        /// <param name="pragmaOptions">
        /// The <c>#pragma options</c> the preprocessor collected for these tokens (the list the compiler hands the ANTLR parser,
        /// XSharpParser.PragmaOptions); a Compiler mode parse decides memvar statements with them as HasMemVars does.
        /// </param>
        internal static XsSyntaxTree ParseTokens(IList<Antlr4.Runtime.IToken> tokens, CSharpParseOptions options, XsParseMode mode, IList<PragmaOption>? pragmaOptions)
        {
            var green = ParseTokensGreen(tokens, options, mode, pragmaOptions, out var memvarPragmas);
            return FromParsedTokens(green, options, mode, memvarPragmas);
        }

        /// <summary>
        /// The green root of <see cref="ParseTokens(IList{Antlr4.Runtime.IToken}, CSharpParseOptions, XsParseMode, IList{PragmaOption})"/>
        /// without the tree (compiler bridge phase 4 part C: the compiler walks the green tree and needs neither the red root nor the text).
        /// </summary>
        internal static InternalSyntax.CompilationUnitSyntax ParseTokensGreen(IList<Antlr4.Runtime.IToken> tokens, CSharpParseOptions options, XsParseMode mode,
            IList<PragmaOption>? pragmaOptions, out bool memvarPragmas)
        {
            if (tokens == null)
            {
                throw new ArgumentNullException(nameof(tokens));
            }
            var greenTokens = InternalSyntax.XsTokenAdapter.Convert(tokens, options, pragmaOptions, out var memvarsAt);
            var parser = new InternalSyntax.XsLanguageParser(greenTokens, options, mode, memvarsAt);
            memvarPragmas = memvarsAt != null;
            return parser.ParseCompilationUnit();
        }

        /// <summary>The tree of a green root of <see cref="ParseTokensGreen"/>: its text is the root's <c>ToFullString()</c>.</summary>
        internal static XsSyntaxTree FromParsedTokens(InternalSyntax.CompilationUnitSyntax green, CSharpParseOptions options, XsParseMode mode, bool memvarPragmas)
        {
            var tree = Create(green, SourceText.From(green.ToFullString()), options, string.Empty, mode);
            tree._memvarPragmas = memvarPragmas;
            return tree;
        }

        /// <summary>
        /// The file has <c>#pragma options</c> that switch memvars (XsTokenAdapter.MemvarStates is not null). A Compiler mode
        /// tree then does not reparse incrementally: the parser of a slice does not see the pragma lines above it.
        /// </summary>
        private bool _memvarPragmas;

        private ImmutableArray<string> _includeFiles = ImmutableArray<string>.Empty;

        /// <summary>
        /// The files the preprocessor included (the standard header and #include files, full paths as the preprocessor resolved
        /// them, ordinal order); empty when it did not run. The IDE reparses the file when one of them changes.
        /// </summary>
        public ImmutableArray<string> IncludeFiles => _includeFiles;

        private bool _preprocessorFailed;

        /// <summary>
        /// True when the preprocessor threw while this tree was lexed (the exception is caught and traced; an IDE parse never
        /// throws): no code is marked inactive and <see cref="IncludeFiles"/> is empty. After an incremental reparse the value
        /// is that of this tree's last full lex.
        /// </summary>
        public bool PreprocessorFailed => _preprocessorFailed;

        /// <summary>What a full lex of the file gives the tree besides its tokens; an incremental reparse hands it on (the directive starts shifted).</summary>
        private sealed class LexState
        {
            public ImmutableArray<string> IncludeFiles = ImmutableArray<string>.Empty;
            public bool PreprocessorFailed;
            public bool MemvarPragmas;
            /// <summary>Ide mode: the directive starts of the text (XsTokenAdapter.LexFile); null in Compiler mode and when the preprocessor failed.</summary>
            public IReadOnlyList<int>? DirectiveStarts;
            /// <summary>Ide mode: the rule set the parser decided UDC statements with (or why there is none); null in Compiler mode and when the preprocessor failed.</summary>
            public InternalSyntax.XsUdcRulesState? Rules;
            /// <summary>The route of the full lex (<see cref="InternalSyntax.XsLex.File"/>).</summary>
            public InternalSyntax.XsLexRoute Route = InternalSyntax.XsLexRoute.AntlrOff;
            /// <summary>The reason of the route (<see cref="InternalSyntax.XsFileLex.Reason"/>).</summary>
            public InternalSyntax.XsLexRoute Reason = InternalSyntax.XsLexRoute.AntlrOff;
            /// <summary>The broken directive lines of the text (<see cref="InternalSyntax.XsFileLex.DirectiveErrors"/>; shifted through an incremental edit).</summary>
            public ImmutableArray<InternalSyntax.XsDirectiveError> DirectiveErrors = ImmutableArray<InternalSyntax.XsDirectiveError>.Empty;

            /// <summary>A copy with <paramref name="directiveErrors"/>.</summary>
            public LexState With(ImmutableArray<InternalSyntax.XsDirectiveError> directiveErrors)
            {
                var copy = (LexState)MemberwiseClone();
                copy.DirectiveErrors = directiveErrors;
                return copy;
            }
        }

        /// <summary>The lex state of a whole-file lex; the memvar table itself goes to the parser.</summary>
        private static LexState LexStateOf(in InternalSyntax.XsFileLex fileLex) => new LexState
        {
            IncludeFiles = fileLex.IncludeFiles,
            PreprocessorFailed = fileLex.PreprocessorFailed,
            MemvarPragmas = fileLex.MemvarsAt != null,
            DirectiveStarts = fileLex.DirectiveStarts,
            Route = fileLex.Route,
            Reason = fileLex.Reason,
            DirectiveErrors = fileLex.DirectiveErrors.IsDefault ? ImmutableArray<InternalSyntax.XsDirectiveError>.Empty : fileLex.DirectiveErrors,
        };

        /// <summary>
        /// The broken directive lines of this text (<see cref="InternalSyntax.XsFileLex.DirectiveErrors"/> of the
        /// last full lex, moved through incremental edits); <see cref="GetParseDiagnostics"/> reports each one. Empty on today's path and
        /// for a tree of ParseTokens.
        /// </summary>
        internal ImmutableArray<InternalSyntax.XsDirectiveError> DirectiveErrors => _lex?.DirectiveErrors ?? ImmutableArray<InternalSyntax.XsDirectiveError>.Empty;

        private static InternalSyntax.CompilationUnitSyntax ParseGreen(SourceText text, CSharpParseOptions options, XsParseMode mode, string path, bool skipBodies,
            InternalSyntax.XsUdcRulesMode udcMode, InternalSyntax.XsLexerKind lexer, out LexState lex, out int skippedBodies, out int fullBodies)
        {
            var tokens = InternalSyntax.XsLex.File(text.ToString(), options, path, lexer, collectDirectives: mode == XsParseMode.Ide, out var fileLex);
            var memvarsAt = fileLex.MemvarsAt;
            lex = LexStateOf(fileLex);
            // the rule set before the parse; without directive starts (Compiler mode, a failed preprocessor) there is
            // none, and the parser claims nothing
            if (lex.DirectiveStarts != null)
            {
                lex.Rules = InternalSyntax.XsUdcOracle.Resolve(text, options, path, lex.DirectiveStarts, udcMode, lexer);
            }
            var parser = new InternalSyntax.XsLanguageParser(tokens, options, mode, memvarsAt, lex.Rules?.Oracle, skipBodies);
            var green = parser.ParseCompilationUnit();
            skippedBodies = parser.SkippedBodies;
            fullBodies = parser.FullBodies;
            return green;
        }

        private void SetLex(LexState lex)
        {
            _lex = lex;
            _includeFiles = lex.IncludeFiles;
            _preprocessorFailed = lex.PreprocessorFailed;
            _memvarPragmas = lex.MemvarPragmas;
        }

        /// <summary>The lex state of the tree's last full lex (directive starts of this text, the rule set); null for a tree of ParseTokens.</summary>
        private LexState? _lex;

        /// <summary>
        /// Ide mode: the document's UDC rule set the parser decided UDC statements with; null in Compiler mode, when
        /// the rules are pending (<see cref="UdcRulesPending"/>), when the build failed (<see cref="UdcRulesFailure"/>) and when the
        /// preprocessor failed.
        /// </summary>
        internal InternalSyntax.XsUdcRuleSet? UdcRuleSet => _lex?.Rules?.Set;

        /// <summary>Ide mode: the rule set was not cached and a parse that must not build it (CachedOnly, spec C3) left it pending.</summary>
        internal bool UdcRulesPending => _lex?.Rules?.Pending ?? false;

        /// <summary>Ide mode: the exception of the rule-set build (latched per key by XsUdcRuleSets); null when none.</summary>
        internal Exception? UdcRulesFailure => _lex?.Rules?.Failure;

        /// <summary>Ide mode: the oracle the parser asked (over this tree's text); null in Compiler mode, pending or failed.</summary>
        internal InternalSyntax.IXsUdcOracle? UdcOracle => _lex?.Rules?.Oracle;

        /// <summary>
        /// Ide mode: the starts of the file's directive lines in this text (XsTokenAdapter.LexFile, shifted through an incremental edit),
        /// in document order, as XsUdcDirectives.Walk defines them; empty in Compiler mode and when the preprocessor failed.
        /// </summary>
        internal IReadOnlyList<int> DirectiveStarts => _lex?.DirectiveStarts ?? Array.Empty<int>();

        /// <summary>The parse mode the tree was created with (the mode an incremental reparse must use).</summary>
        public XsParseMode Mode => _mode;

        /// <summary>
        /// Syntax errors of the tree, in source order. They are derived from the tree shape (see
        /// <see cref="XsParseDiagnostics"/>): missing tokens, skipped-tokens trivia and skipped entities.
        /// </summary>
        public ImmutableArray<Diagnostic> GetParseDiagnostics()
        {
            if (_parseDiagnostics.IsDefault)
            {
                ImmutableInterlocked.InterlockedInitialize(ref _parseDiagnostics, XsParseDiagnostics.Collect(this));
            }
            return _parseDiagnostics;
        }

        /// <summary>
        /// True when this tree was created by <see cref="WithChangedText"/> / <see cref="ParseIncremental(SourceText)"/> without a full
        /// parse (one top-level entity or one class member re-parsed, or no change); false after a full parse or a fallback
        /// to one.
        /// </summary>
        public bool LastParseWasIncremental
            => InternalSyntax.XsReparseOutcomeExtensions.IsIncremental(_outcome);

        /// <summary>How this tree was parsed: full parse, incremental, or the reason of the fallback to a full parse (tests, benchmarks).</summary>
        internal InternalSyntax.XsReparseOutcome LastReparseOutcome => _outcome;

        /// <summary>
        /// Typed form of <see cref="WithChangedText"/>: the tree for <paramref name="newText"/>, an edited version of
        /// <see cref="Text"/>. A tree that <see cref="SkipsBodies"/> is parsed in full again (skimming again, same flag);
        /// otherwise, when the text differs in a single range inside one member of a namespace, type or enum (at any
        /// nesting depth) or one top-level entity, only that entity is lexed and parsed again and all other green entities are
        /// reused (see InternalSyntax.XsIncrementalParser);
        /// otherwise the text is parsed in full. The result is structurally equal to <see cref="ParseText(SourceText, CSharpParseOptions, XsParseMode)"/> of the new
        /// text (IncrementalTests compares them) and keeps the options, mode and path of this tree. <see cref="IncludeFiles"/>
        /// are those of this tree after an incremental reparse, those of the new parse after a fallback.
        /// </summary>
        public XsSyntaxTree ParseIncremental(SourceText newText)
            => ParseIncremental(newText, InternalSyntax.XsUdcRulesMode.Build);

        /// <summary>
        /// <see cref="ParseIncremental(SourceText)"/> with the way an Ide mode reparse gets the UDC rule set (see
        /// <see cref="ParseText(SourceText, CSharpParseOptions, XsParseMode, string, bool, InternalSyntax.XsUdcRulesMode)"/>). The rule set
        /// is resolved for the new text first; when it is not this tree's (a changed header or include, spec C2), the reparse is a full one
        /// (<see cref="InternalSyntax.XsReparseOutcome.UdcRulesChanged"/>).
        /// </summary>
        internal XsSyntaxTree ParseIncremental(SourceText newText, InternalSyntax.XsUdcRulesMode udcMode)
        {
            if (newText == null)
            {
                throw new ArgumentNullException(nameof(newText));
            }
            if (IsLexOnly)
            {
                // its skipped entities are token containers, not entities: the incremental parser must not reuse them
                throw new InvalidOperationException("A lexer-only tree is not reparsed.");
            }
            var oldGreen = (InternalSyntax.CompilationUnitSyntax)_root.Green;
            InternalSyntax.CompilationUnitSyntax? green;
            InternalSyntax.XsReparseOutcome outcome;
            InternalSyntax.XsReparseOutcome? memberOutcome = null;
            LexState? next = null;
            if (SkipsBodies)
            {
                green = null;       // a skimming tree holds unparsed bodies: the reparse is a full one that skims again
                outcome = InternalSyntax.XsReparseOutcome.FullParse;
            }
            else if (_mode == XsParseMode.Compiler && _memvarPragmas)
            {
                green = null;       // the slice parser cannot see the #pragma options("memvar", ...) lines above the change
                outcome = InternalSyntax.XsReparseOutcome.MemvarPragmas;
            }
            else
            {
                green = TryReparse(oldGreen, newText, udcMode, out outcome, out memberOutcome, out next);
            }
            // an incremental reparse never changes directive text (XsIncrementalParser falls back first), so the includes, the
            // pragma options, the command words and the rule set stay (the directive starts shifted); the fallback parses with the
            // path (relative #include files) and captures the new include list and rule set
            int skippedBodies = 0, fullBodies = 0;
            if (green == null)
            {
                green = ParseGreen(newText, _options, _mode, _path, SkipsBodies, udcMode, _lexer, out next, out skippedBodies, out fullBodies);
            }
            var tree = Create(green, newText, _options, _path, _mode, outcome, _lexer);
            tree.SetSkim(SkipsBodies, skippedBodies, fullBodies);
            tree._memberOutcome = memberOutcome;
            tree.SetLex(next!);
            return tree;
        }

        /// <summary>
        /// The incremental attempt of <see cref="ParseIncremental(SourceText, InternalSyntax.XsUdcRulesMode)"/>; null when a full parse is
        /// needed (<paramref name="outcome"/> says why). Ide mode: the slice parser asks an oracle over the new text
        /// with the directive starts shifted through the change; the rule set must be the old tree's object (and pending or failed as
        /// before), otherwise the reused nodes could hold stale decisions: <see cref="InternalSyntax.XsReparseOutcome.UdcRulesChanged"/>.
        /// <paramref name="next"/> is the lex state of the new tree when the attempt succeeds.
        /// </summary>
        private InternalSyntax.CompilationUnitSyntax? TryReparse(InternalSyntax.CompilationUnitSyntax oldGreen, SourceText newText, InternalSyntax.XsUdcRulesMode udcMode,
            out InternalSyntax.XsReparseOutcome outcome, out InternalSyntax.XsReparseOutcome? memberOutcome, out LexState? next)
        {
            var old = _lex ?? new LexState
            {
                IncludeFiles = _includeFiles,
                PreprocessorFailed = _preprocessorFailed,
                MemvarPragmas = _memvarPragmas,
            };
            next = old;
            var changes = newText.GetChangeRanges(_text);
            var directiveErrors = old.DirectiveErrors;
            if (!directiveErrors.IsDefaultOrEmpty && changes.Count > 0)
            {
                // the broken directive lines move with the text; an edit that touches one (it edits a directive line) parses in full
                directiveErrors = changes.Count == 1 ? InternalSyntax.XsDirectiveError.Shift(directiveErrors, changes[0]) : default;
                if (directiveErrors.IsDefault)
                {
                    return FullParseWithReason(oldGreen, newText, InternalSyntax.XsReparseOutcome.DirectiveLinesChanged, out outcome, out memberOutcome);
                }
                next = old.With(directiveErrors);
            }
            if (_mode != XsParseMode.Ide || old.DirectiveStarts == null)
            {
                return InternalSyntax.XsIncrementalParser.TryReparse(oldGreen, _text, newText, _options, _mode, out outcome, out memberOutcome, lexer: _lexer);
            }
            var starts = changes.Count == 0 ? old.DirectiveStarts
                : changes.Count == 1 ? InternalSyntax.XsUdcDirectives.Shift(old.DirectiveStarts, changes[0])
                : null;
            if (starts == null)
            {
                // the change touches a directive start (or there are several changes): a full parse
                return FullParseWithReason(oldGreen, newText, InternalSyntax.XsReparseOutcome.DirectiveLinesChanged, out outcome, out memberOutcome);
            }
            var rules = InternalSyntax.XsUdcOracle.Resolve(newText, _options, _path, starts, udcMode, _lexer);
            var oldRules = old.Rules;
            if (oldRules == null || !ReferenceEquals(rules.Set, oldRules.Set) || rules.Pending != oldRules.Pending
                || (rules.Failure == null) != (oldRules.Failure == null))
            {
                // another rule set (an edited directive, a changed header or include, a cleared table): a full parse
                return FullParseWithReason(oldGreen, newText, InternalSyntax.XsReparseOutcome.UdcRulesChanged, out outcome, out memberOutcome);
            }
            next = new LexState
            {
                IncludeFiles = old.IncludeFiles,
                PreprocessorFailed = old.PreprocessorFailed,
                MemvarPragmas = old.MemvarPragmas,
                DirectiveStarts = starts,
                Rules = rules,
                Route = old.Route,
                Reason = old.Reason,
                DirectiveErrors = directiveErrors,
            };
            return InternalSyntax.XsIncrementalParser.TryReparse(oldGreen, _text, newText, _options, _mode, out outcome, out memberOutcome, rules.Oracle, _lexer);
        }

        /// <summary>
        /// Always null (a full parse): the reason is the incremental parser's own when it falls back too (an edit in a directive line
        /// stays <see cref="InternalSyntax.XsReparseOutcome.PreprocessorTrivia"/>), else <paramref name="reason"/>. The attempt runs without
        /// an oracle and its tree is never taken.
        /// </summary>
        private InternalSyntax.CompilationUnitSyntax? FullParseWithReason(InternalSyntax.CompilationUnitSyntax oldGreen, SourceText newText,
            InternalSyntax.XsReparseOutcome reason, out InternalSyntax.XsReparseOutcome outcome, out InternalSyntax.XsReparseOutcome? memberOutcome)
        {
            if (InternalSyntax.XsIncrementalParser.TryReparse(oldGreen, _text, newText, _options, _mode, out outcome, out memberOutcome, lexer: _lexer) != null)
            {
                outcome = reason;
                memberOutcome = null;
            }
            return null;
        }

        private InternalSyntax.XsReparseOutcome? _memberOutcome;

        /// <summary>
        /// When the last change lay in a container (namespace, type, enum): the outcome of the member attempt in the innermost
        /// one (IncrementalMember, or the reason why that container, an outer one or the file was re-parsed instead); null
        /// otherwise (tests, benchmarks).
        /// </summary>
        internal InternalSyntax.XsReparseOutcome? LastMemberOutcome => _memberOutcome;

        /// <summary>Incremental reparse (Core contract); returns an <see cref="XsSyntaxTree"/>, see <see cref="ParseIncremental(SourceText)"/>.</summary>
        public override SyntaxTree WithChangedText(SourceText newText) => ParseIncremental(newText);

        public CompilationUnitSyntax Root => _root;

        public SourceText Text => _text;

        public new CSharpParseOptions Options => _options;

        protected override ParseOptions OptionsCore => _options;

        public override string FilePath => _path;

        public override bool HasCompilationUnitRoot => true;

        public override int Length => _root.FullSpan.Length;

        public override Encoding? Encoding => _text.Encoding;

        public override bool TryGetText([NotNullWhen(true)] out SourceText? text)
        {
            text = _text;
            return true;
        }

        public override SourceText GetText(CancellationToken cancellationToken = default) => _text;

        public new CompilationUnitSyntax GetRoot(CancellationToken cancellationToken = default) => _root;

        protected override bool TryGetRootCore([NotNullWhen(true)] out SyntaxNode? root)
        {
            root = _root;
            return true;
        }

        protected override SyntaxNode GetRootCore(CancellationToken cancellationToken) => _root;

        protected override Task<SyntaxNode> GetRootAsyncCore(CancellationToken cancellationToken) => Task.FromResult<SyntaxNode>(_root);

        public override FileLinePositionSpan GetLineSpan(TextSpan span, CancellationToken cancellationToken = default)
            => new FileLinePositionSpan(_path, LineText.Lines.GetLinePositionSpan(span));

        /// <summary>
        /// The text whose line table answers the line lookups by position: the tree's text, or for a text of segments (a Roslyn
        /// CompositeText, also inside the ChangedText of SourceText.WithChanges: an incremental tree) a flat copy of it, made on the
        /// first lookup. Behind a CRLF that a change splits ("STRING" + CRLF to "STR" + LF) CompositeTextLineInfo.IndexOf answers the
        /// next line, and GetLinePosition throws. The IDE's texts are flat (XsIdeDocument.ApplyChange) and are not copied.
        /// </summary>
        private SourceText LineText
            => _lineText ??= _text.Segments.IsDefaultOrEmpty ? _text : SourceText.From(_text.ToString(), _text.Encoding, _text.ChecksumAlgorithm);

        public override FileLinePositionSpan GetMappedLineSpan(TextSpan span, CancellationToken cancellationToken = default)
            => GetLineSpan(span, cancellationToken);

        public override Location GetLocation(TextSpan span) => new SourceLocation(this, span);

        public override IEnumerable<Diagnostic> GetDiagnostics(CancellationToken cancellationToken = default) => GetParseDiagnostics();

        // ---- Not supported ----

        public override IEnumerable<Diagnostic> GetDiagnostics(SyntaxNode node) => throw new NotSupportedException();

        public override IEnumerable<Diagnostic> GetDiagnostics(SyntaxToken token) => throw new NotSupportedException();

        public override IEnumerable<Diagnostic> GetDiagnostics(SyntaxTrivia trivia) => throw new NotSupportedException();

        public override IEnumerable<Diagnostic> GetDiagnostics(SyntaxNodeOrToken nodeOrToken) => throw new NotSupportedException();

        public override IEnumerable<LineMapping> GetLineMappings(CancellationToken cancellationToken = default) => throw new NotSupportedException();

        public override bool HasHiddenRegions() => throw new NotSupportedException();

        public override IList<TextSpan> GetChangedSpans(SyntaxTree syntaxTree) => throw new NotSupportedException();

        public override bool IsEquivalentTo(SyntaxTree tree, bool topLevel = false) => throw new NotSupportedException();

        public override SyntaxReference GetReference(SyntaxNode node) => throw new NotSupportedException();

        public override IList<TextChange> GetChanges(SyntaxTree oldTree) => throw new NotSupportedException();

        public override SyntaxTree WithRootAndOptions(SyntaxNode root, ParseOptions options) => throw new NotSupportedException();

        public override SyntaxTree WithFilePath(string path) => throw new NotSupportedException();
    }
}
