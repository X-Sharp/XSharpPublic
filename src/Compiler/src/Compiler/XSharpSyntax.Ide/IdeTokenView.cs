//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
using System;
using System.Collections;
using System.Collections.Concurrent;
using System.Collections.Generic;
using System.Threading;
using LanguageService.CodeAnalysis;
using LanguageService.CodeAnalysis.Text;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using XSharp.Syntax.InternalSyntax;
using UdcType = LanguageService.CodeAnalysis.XSharp.Syntax.InternalSyntax.PPUDCType;

namespace XSharp.Syntax.Ide
{
    /// <summary>
    /// The role of a token or trivia piece; the same members as the LanguageService's XsTokenRole, whose
    /// LexerTokenSource gives the old lexer's tokens these roles.
    /// </summary>
    public enum IdeTokenRole : byte
    {
        Code,
        Whitespace,
        Comment,
        DocComment,
        Preprocessor,
        Excluded,
        LineContinuation,
        EndOfLine,
    }

    /// <summary>
    /// How the tree's UdcStatement decision (the parser's, from the rule set's oracle) and the
    /// UDC marking of a matcher view (<see cref="IdeTokenView.WithUdcRules"/>) compare on a line (<see cref="IdeTokenView.UdcAgreement"/>).
    /// </summary>
    public enum IdeUdcAgreement
    {
        /// <summary>No disagreement on the line.</summary>
        Agree,
        /// <summary>A UdcStatement the parser claimed (its oracle's answer) starts on the line, and the matcher view does not mark its
        /// first token by a #command-type rule.</summary>
        TreeOnly,
        /// <summary>The matcher view marks the first code piece of a statement's first line by a #command-type rule, and that piece is
        /// no token of a UdcStatement.</summary>
        MatcherOnly,
    }

    /// <summary>
    /// One token or trivia piece of an <see cref="IdeTokenView"/>. <see cref="Kind"/> is the XSharpLexer token type the old
    /// lexer (with the VSParser preprocessor) gives the piece, for trivia too (WS, NL, SL_COMMENT, ...); see the mapping table on
    /// <see cref="IdeTokenView"/>.
    /// </summary>
    public readonly struct IdeTokenPiece : IEquatable<IdeTokenPiece>
    {
        public IdeTokenPiece(int kind, int start, int length, IdeTokenRole role, bool isUdcKeyword)
            : this(kind, start, length, role, isUdcKeyword, kind)
        {
        }

        /// <param name="originalKind">The lexer kind of a UDC word (<paramref name="kind"/> is then UDC_KEYWORD); else <paramref name="kind"/>.</param>
        public IdeTokenPiece(int kind, int start, int length, IdeTokenRole role, bool isUdcKeyword, int originalKind)
        {
            Kind = kind;
            Start = start;
            Length = length;
            Role = role;
            IsUdcKeyword = isUdcKeyword;
            OriginalKind = originalKind;
        }

        public int Kind { get; }
        public int Start { get; }
        public int Length { get; }
        public IdeTokenRole Role { get; }

        /// <summary>A word the preprocessor's command or translate rules account for (Kind is then UDC_KEYWORD).</summary>
        public bool IsUdcKeyword { get; }

        /// <summary>
        /// <see cref="Kind"/>, except for a UDC word (<see cref="IsUdcKeyword"/>): the kind the lexer gives the word (the green
        /// token's RawKind), which the UDC_KEYWORD marking replaces.
        /// </summary>
        public int OriginalKind { get; }

        /// <summary>The position after the last character.</summary>
        public int End => Start + Length;

        public bool Equals(IdeTokenPiece other)
            => Kind == other.Kind && Start == other.Start && Length == other.Length && Role == other.Role && IsUdcKeyword == other.IsUdcKeyword
                && OriginalKind == other.OriginalKind;

        public override bool Equals(object obj) => obj is IdeTokenPiece other && Equals(other);

        public override int GetHashCode() => ((((Start * 397) ^ Length) * 397 ^ Kind) * 397 ^ OriginalKind) * 31 + (int)Role * 2 + (IsUdcKeyword ? 1 : 0);

        public override string ToString()
            => "(" + Start + "," + Length + " " + (XsSyntaxKind)Kind + " " + Role + (IsUdcKeyword ? " udc" : "")
                + (OriginalKind != Kind ? " original " + (XsSyntaxKind)OriginalKind : "") + ")";
    }

    /// <summary>A lexer token of a trivia, relative to the trivia's start (so that it can be cached with the green trivia).</summary>
    internal readonly struct TriviaToken
    {
        public TriviaToken(int type, int channel, int offset, int length, bool lineBreakOnly)
        {
            Type = type;
            Channel = channel;
            Offset = offset;
            Length = length;
            LineBreakOnly = lineBreakOnly;
        }

        /// <summary>XSharpLexer token type.</summary>
        public int Type { get; }
        public int Channel { get; }
        /// <summary>Start relative to the trivia's start.</summary>
        public int Offset { get; }
        public int Length { get; }
        /// <summary>The text holds only CR and LF characters.</summary>
        public bool LineBreakOnly { get; }
    }

    /// <summary>Re-lexes parts of the source into lexer tokens (the native lexer can replace it).</summary>
    internal interface ITriviaLexer
    {
        /// <summary>
        /// The lexer tokens of [<paramref name="start"/>, <paramref name="end"/>) with the types and channels the lexing of the whole
        /// file gives them (every channel, no end of file), lexed with the text around the range on its lines (skipped tokens, the
        /// trivia of "][").
        /// </summary>
        List<LexedToken> Lex(XsSyntaxTree tree, int start, int end);

        /// <summary>
        /// The lexer tokens of a whole trivia that starts a line or follows white space only and ends with its line break (a
        /// preprocessor line, disabled text) at <paramref name="start"/>, lexed on its own, in order, without empty tokens. The result
        /// depends on the trivia's text only, so it may be cached with the green trivia (an unchanged #ifdef branch is lexed once).
        /// </summary>
        TriviaToken[] LexTrivia(XsSyntaxTree tree, GreenNode trivia, int start);

        /// <summary>
        /// <see cref="Lex"/> of a whole skipped-token or command-text trivia at <paramref name="start"/>, as tokens relative to
        /// its start, without empty tokens. The result depends on the trivia's text and on the text around it on its lines, so it
        /// may be cached with the green trivia as long as that text and the lexer options are the same.
        /// </summary>
        TriviaToken[] LexInLine(XsSyntaxTree tree, GreenNode trivia, int start);
    }

    /// <summary>The <see cref="ITriviaLexer"/> over XSharpLexer (<see cref="SourceLexer"/>), caching whole trivia by green node.</summary>
    internal sealed class SourceTriviaLexer : ITriviaLexer
    {
        public static readonly SourceTriviaLexer Instance = new SourceTriviaLexer();

        // green trivia are immutable and shared between the trees of consecutive versions; the table holds them weakly
        private readonly System.Runtime.CompilerServices.ConditionalWeakTable<GreenNode, TriviaToken[]> _cache =
            new System.Runtime.CompilerServices.ConditionalWeakTable<GreenNode, TriviaToken[]>();

        public List<LexedToken> Lex(XsSyntaxTree tree, int start, int end)
        {
            Interlocked.Increment(ref _inLineLexed);
            return SourceLexer.LexInLine(tree, start, end);
        }

        private int _lexed;
        private int _inLineLexed;

        /// <summary>The trivia lexed so far (cache misses); tests.</summary>
        internal int LexedCount => Volatile.Read(ref _lexed);

        /// <summary>The in-line lexes so far (<see cref="Lex"/>, so the cache misses of <see cref="LexInLine"/>); tests.</summary>
        internal int InLineLexedCount => Volatile.Read(ref _inLineLexed);

        /// <summary>A cached <see cref="LexInLine"/> result with what it depends on besides the trivia's own text.</summary>
        private sealed class InLineEntry
        {
            internal InLineEntry(object options, string before, string after, TriviaToken[] tokens)
            {
                Options = options;
                Before = before;
                After = after;
                Tokens = tokens;
            }

            internal readonly object Options;
            internal readonly string Before;    // the text from the start of the trivia's first line to the trivia
            internal readonly string After;     // the text from the end of the trivia to the end of its last line
            internal readonly TriviaToken[] Tokens;
        }

        // one holder per green trivia (immutable, shared between the trees of consecutive versions, held weakly); the
        // holder keeps the latest result, replaced when the text around the trivia or the options differ
        private readonly System.Runtime.CompilerServices.ConditionalWeakTable<GreenNode, System.Runtime.CompilerServices.StrongBox<InLineEntry>> _inLineCache =
            new System.Runtime.CompilerServices.ConditionalWeakTable<GreenNode, System.Runtime.CompilerServices.StrongBox<InLineEntry>>();

        public TriviaToken[] LexInLine(XsSyntaxTree tree, GreenNode trivia, int start)
        {
            int end = start + trivia.FullWidth;
            if (end <= start)
            {
                return Array.Empty<TriviaToken>();
            }
            // the range SourceLexer.LexInLine lexes
            var text = tree.Text;
            var lines = text.Lines;
            int from = lines.GetLineFromPosition(start).Start;
            int to = Math.Max(end, lines.GetLineFromPosition(end - 1).EndIncludingLineBreak);
            var holder = _inLineCache.GetValue(trivia, _ => new System.Runtime.CompilerServices.StrongBox<InLineEntry>());
            var entry = Volatile.Read(ref holder.Value);
            if (entry != null && ReferenceEquals(entry.Options, tree.Options) && entry.Before.Length == start - from && entry.After.Length == to - end
                && SameText(text, from, entry.Before) && SameText(text, end, entry.After))
            {
                return entry.Tokens;
            }
            var lexed = Lex(tree, start, end);
            var tokens = new List<TriviaToken>(lexed.Count);
            foreach (var t in lexed)
            {
                int length = t.Stop - t.Start + 1;
                if (length > 0)
                {
                    tokens.Add(new TriviaToken(t.Type, t.Channel, t.Start - start, length, IsLineBreakOnly(t.Text)));
                }
            }
            var result = tokens.ToArray();
            // a race lexes twice and keeps the last result (equal for the same text)
            Volatile.Write(ref holder.Value, new InLineEntry(tree.Options, text.ToString(TextSpan.FromBounds(from, start)), text.ToString(TextSpan.FromBounds(end, to)), result));
            return result;
        }

        /// <summary>True when <paramref name="text"/> holds <paramref name="expected"/> at <paramref name="position"/>.</summary>
        private static bool SameText(SourceText text, int position, string expected)
        {
            if (position + expected.Length > text.Length)
            {
                return false;
            }
            for (int i = 0; i < expected.Length; i++)
            {
                if (text[position + i] != expected[i])
                {
                    return false;
                }
            }
            return true;
        }

        public TriviaToken[] LexTrivia(XsSyntaxTree tree, GreenNode trivia, int start)
        {
            if (_cache.TryGetValue(trivia, out var tokens))
            {
                return tokens;
            }
            Interlocked.Increment(ref _lexed);
            tokens = Lex(tree, trivia, start);
            // a race lexes twice and keeps one result (equal)
            return _cache.GetValue(trivia, _ => tokens);
        }

        private static TriviaToken[] Lex(XsSyntaxTree tree, GreenNode trivia, int start)
        {
            var lexed = SourceLexer.Lex(tree, start, start + trivia.FullWidth);
            var result = new List<TriviaToken>(lexed.Count);
            foreach (var t in lexed)
            {
                int length = t.Stop - t.Start + 1;
                if (length > 0)
                {
                    result.Add(new TriviaToken(t.Type, t.Channel, t.Start - start, length, IsLineBreakOnly(t.Text)));
                }
            }
            return result.ToArray();
        }

        private static bool IsLineBreakOnly(string text)
        {
            if (string.IsNullOrEmpty(text))
            {
                return false;
            }
            foreach (var ch in text)
            {
                if (ch != '\r' && ch != '\n')
                {
                    return false;
                }
            }
            return true;
        }
    }

    /// <summary>
    /// A read-only view of the tokens of one parse result: the green tokens of the
    /// tree and their trivia as pieces with the role and kind that LexerTokenSource (LanguageService, old path) gives the old
    /// lexer's tokens of the same text, so that the colorizer core computes the same colors, line flags and regions from either.
    /// Immutable; the per-line pieces are computed on first request and cached (thread-safe: a race computes equal pieces).
    /// No walk over the file on construction: a line's pieces cost a descent from the root to the line's first token, the
    /// line's tokens and trivia, and the re-lex of skipped tokens on it. A preprocessor line and the excluded text of an #if
    /// branch are lexed as a whole trivia on the first request for one of their lines and cached with the green
    /// trivia (<see cref="SourceTriviaLexer"/>), so an unchanged branch is not lexed again for the next version.
    /// <para>Mapping (rulings P4 and P4a; LexerTokenSource's table applied to what the old lexer gives for the same text):</para>
    /// <code>
    /// tree piece                               Kind                           Role
    /// ---------------------------------------  -----------------------------  ------------------------------------------------
    /// token (kinds 1..363 = lexer types)       its kind                       Code
    ///   (no UDC_KEYWORD on this view: a view WithUdcRules marks the words its matches mark)
    ///   token of a text line of a text block   TEXT_STRING_CONST             Code (the EOS of the line stays EOS)
    ///   its whitespace, comment, line          TEXT_STRING_CONST              Whitespace (a doc comment: DocComment), as the
    ///   continuation and line break trivia                                    VSParser retypes hidden tokens of a text line
    ///   an ENDTEXT behind a line continuation  PP_ENDTEXT                     Code; the piece right before it and the pieces
    ///   in a text line (the preprocessor                                      behind it keep the types outside a text line
    ///   splits the line there)
    ///   "][" (one RBRKT)                       RBRKT, re-lexed trivia, LBRKT  Code, by the table, Code
    ///   missing token                          (no piece)
    ///   EndOfFileToken                         EndOfFileKind (-1, EOF), empty Code (the old token list ends with EOF; the
    ///                                                                         core's run scan counts it)
    /// WhitespaceTrivia (900)                   WS                             Whitespace
    /// SingleLineCommentTrivia (901)            SL_COMMENT                     Comment
    /// MultiLineCommentTrivia (902)             ML_COMMENT                     Comment
    /// DocCommentTrivia (903)                   DOC_COMMENT                    DocComment (the lexer's XMLDOC channel)
    /// LineContinuationTrivia (904)             LINE_CONT                      LineContinuation
    /// EndOfLineTrivia (905)                    WS behind a line continuation, EndOfLine
    ///                                          else NL
    /// PreprocessorLineTrivia (906)             re-lexed: the token types      by channel: PREPROCESSOR -> Preprocessor,
    /// SkippedTokensTrivia (908)                                                Hidden -> by type as LexerTokenSource, Default
    /// CommandTextTrivia (909)                                                  -> Code
    /// DisabledTextTrivia (907), re-lexed as a  the token types                Excluded (the old preprocessor's DEFOUT channel),
    ///   whole trivia (P9)                                                      except an EOS on the default channel: Code (the
    ///                                                                          preprocessor leaves the EOS of an excluded line),
    ///                                                                          and NL: EndOfLine (it stays hidden)
    /// </code>
    /// The excluded pieces are the old lexer's tokens (a block comment over several lines is one piece), so line flags, lexer
    /// regions and identifiers in excluded code come out as on the old path. Known differences from the old lexer: this view marks
    /// no UDC word (L2: no word list; a view <see cref="WithUdcRules"/> marks them from the rules); where the parser's text block
    /// ends elsewhere than the preprocessor's text mode (an ENDTEXT behind a continuation but not right after it ends the text
    /// for the preprocessor only), the lines in between differ.
    /// </summary>
    public sealed class IdeTokenView
    {
        /// <summary>The kind of the end of file piece: the old lexer's EOF token type (-1).</summary>
        public const int EndOfFileKind = -1;

        private const int ChunkBits = 8;
        private const int ChunkSize = 1 << ChunkBits;

        private readonly XsSyntaxTree _tree;
        private readonly SourceText _text;
        private readonly ITriviaLexer _lexer;
        private PieceList[][] _chunks;      // the pieces per line, chunks of ChunkSize lines, created on first use

        // a view WithUdcRules: the plain view whose pieces it marks (null for the plain view itself), the rules, the fallback
        // callback, and the match per statement (by its first line; a null value: no match, the statement keeps the plain pieces)
        private readonly IdeTokenView _plain;
        private readonly UdcDocumentRules _rules;
        private readonly Action<Exception> _onFallback;
        private readonly ConcurrentDictionary<int, IReadOnlyList<UdcMatch>> _statementMatches;

        internal IdeTokenView(XsSyntaxTree tree, ITriviaLexer lexer = null)
        {
            _tree = tree ?? throw new ArgumentNullException(nameof(tree));
            _text = tree.Text;
            _lexer = lexer ?? SourceTriviaLexer.Instance;
        }

        /// <summary>The view over the same tree with UDC rules (<see cref="WithUdcRules"/>).</summary>
        private IdeTokenView(IdeTokenView plain, UdcDocumentRules rules, Action<Exception> onFallback)
        {
            _tree = plain._tree;
            _text = plain._text;
            _lexer = plain._lexer;
            _plain = plain;
            _rules = rules;
            _onFallback = onFallback;
            _statementMatches = new ConcurrentDictionary<int, IReadOnlyList<UdcMatch>>();
        }

        /// <summary>The tree of this view (its text, options and path): UdcDocumentRules.</summary>
        internal XsSyntaxTree Tree => _tree;

        /// <summary>
        /// The broken directive lines of the tree's text with the texts of their parse diagnostics
        /// (<c>XsParseDiagnostics</c> is the one source of those), in source order; empty for a lexer-only tree. The positions are
        /// those of the text this view was built from. For the editor's squiggles: no other parse diagnostic is listed.
        /// </summary>
        public IReadOnlyList<IdeDirectiveDiagnostic> DirectiveDiagnostics()
        {
            var diagnostics = XsParseDiagnostics.CollectDirectives(_tree);
            if (diagnostics.IsEmpty)
            {
                return Array.Empty<IdeDirectiveDiagnostic>();
            }
            var result = new List<IdeDirectiveDiagnostic>(diagnostics.Length);
            foreach (var diagnostic in diagnostics)
            {
                var span = diagnostic.Location.SourceSpan;
                result.Add(new IdeDirectiveDiagnostic(span.Start, span.Length, diagnostic.GetMessage()));
            }
            return result;
        }

        /// <summary>
        /// A view over the same tree whose UDC pieces come from <paramref name="rules"/>, the match of each
        /// statement (<see cref="TryGetUdcStatement"/>) against the rules above its first line, as the VSParser build marks them:
        /// a code piece of a matched statement is a UDC keyword (UDC_KEYWORD, the match's original kind) exactly where a match has
        /// its start and length, else its own kind (the plain view marks no UDC keyword). A skipped statement (text and excluded
        /// lines, directives, comment lines) keeps the pieces of this view. A match that throws: the statement keeps the unmarked
        /// pieces of this view and <paramref name="onFallback"/> is called once for it. Rules not built yet: the unmarked pieces too,
        /// but neither kept nor reported (no fault), so the statement is matched once the rules are built. The new view
        /// has its own piece cache and a cache of the match per statement (its first line); the pieces of this view are shared.
        /// </summary>
        public IdeTokenView WithUdcRules(UdcDocumentRules rules, Action<Exception> onFallback = null)
        {
            if (rules == null)
            {
                throw new ArgumentNullException(nameof(rules));
            }
            return new IdeTokenView(_plain ?? this, rules, onFallback);
        }

        /// <summary>The UDC pieces of this view come from the UDC rules (<see cref="WithUdcRules"/>).</summary>
        public bool HasUdcRules => _rules != null;

        /// <summary>
        /// The rule that marked the UDC piece starting at <paramref name="start"/> (Goto Definition, quick info); null on
        /// a view without UDC rules and when no UDC piece starts there.
        /// </summary>
        public UdcRuleLocation UdcRuleAt(int start)
        {
            if (_rules == null || start < 0 || start > _text.Length)
            {
                return null;
            }
            var piece = PieceAt(start);
            if (piece.Start != start || !piece.IsUdcKeyword)
            {
                return null;
            }
            var matches = StatementMatches(LineOf(start));
            return matches != null && TryMatchAt(matches, piece.Start, piece.Length, out var match) ? match.Rule : null;
        }

        /// <summary>
        /// The matches of the statement that holds <paramref name="line"/>, cached per first line; null for a skipped statement and
        /// when the match threw (<see cref="_onFallback"/> called). A race computes and reports twice, equal results.
        /// </summary>
        private IReadOnlyList<UdcMatch> StatementMatches(int line) => StatementMatches(line, out _);

        /// <param name="notBuilt">The rules are not built yet: null (no marking) that is not cached and is no fault (no
        /// <see cref="_onFallback"/>), so that the statement is matched once they are built.</param>
        private IReadOnlyList<UdcMatch> StatementMatches(int line, out bool notBuilt)
        {
            notBuilt = false;
            if (!TryGetUdcStatement(line, out int firstLine, out _, out int start, out string text))
            {
                return null;
            }
            if (_statementMatches.TryGetValue(firstLine, out var matches))
            {
                return matches;
            }
            if (!_rules.IsBuilt)
            {
                notBuilt = true;
                return null;
            }
            try
            {
                matches = _rules.Match(text, start, firstLine);
            }
            catch (Exception e)
            {
                // no marking for this statement
                matches = null;
                _onFallback?.Invoke(e);
            }
            return _statementMatches.GetOrAdd(firstLine, matches);
        }

        /// <summary>The pieces of the plain view's <paramref name="line"/> with the UDC marking of the statement's match.</summary>
        /// <param name="notBuilt">The rules are not built yet: the plain view's pieces, not to be cached.</param>
        private IdeTokenPiece[] MatchedLine(int line, out bool notBuilt)
        {
            var pieces = _plain.Line(line).Pieces;
            var matches = StatementMatches(line, out notBuilt);
            if (matches == null)
            {
                return pieces;
            }
            IdeTokenPiece[] result = null;
            for (int i = 0; i < pieces.Length; i++)
            {
                var piece = pieces[i];
                if (piece.Role != IdeTokenRole.Code)
                {
                    continue;
                }
                // the plain view marks no UDC keyword: only the matches mark
                if (!TryMatchAt(matches, piece.Start, piece.Length, out var match))
                {
                    continue;
                }
                result = result ?? (IdeTokenPiece[])pieces.Clone();
                result[i] = new IdeTokenPiece(XSharpLexer.UDC_KEYWORD, piece.Start, piece.Length, piece.Role, true, match.OriginalKind);
            }
            return result ?? pieces;
        }

        /// <summary>Number of lines of the text (an empty last line after a final line break counts).</summary>
        public int LineCount => _text.Lines.Count;

        /// <summary>The 0 based line that holds <paramref name="position"/> (clamped to the text).</summary>
        public int LineOf(int position)
        {
            if (position < 0)
            {
                position = 0;
            }
            else if (position > _text.Length)
            {
                position = _text.Length;
            }
            return _text.Lines.IndexOf(position);
        }

        /// <summary>The position of the first character of the 0 based <paramref name="line"/> (in range).</summary>
        public int LineStart(int line) => _text.Lines[line].Start;

        /// <summary>
        /// The pieces of <paramref name="lineText"/> lexed alone, for a line typed after this view's
        /// parse: the lexer and parse options of this view's tree (no preprocessor run), positions offset by
        /// <paramref name="lineStart"/>, roles by the channel and type table (<see cref="RoleOf(int, int, string)"/>), no piece marked
        /// as a UDC word (no word list). No end of file piece, no empty piece; empty for an empty text.
        /// </summary>
        public IReadOnlyList<IdeTokenPiece> LexLine(string lineText, int lineStart) => LexLine(lineText, lineStart, 0, null);

        /// <summary>
        /// <see cref="LexLine(string, int)"/> with the UDC marking of <paramref name="rules"/>: the match of the
        /// line alone (<see cref="UdcDocumentRules.Match"/> with <paramref name="line"/>, the caller's 0 based line, for the rule state
        /// above it); a code piece is a UDC keyword with the match's original kind exactly where a match has its start and length.
        /// <paramref name="rules"/> null: no piece is marked (L2: no word list). An exception of the match (e.g. rules not
        /// built): no marking for this line, and <paramref name="onFallback"/> is called with it.
        /// </summary>
        public IReadOnlyList<IdeTokenPiece> LexLine(string lineText, int lineStart, int line, UdcDocumentRules rules, Action<Exception> onFallback = null)
            => LexLine(lineText, lineStart, line, rules, onFallback, out _);

        /// <summary>
        /// <see cref="LexLine(string, int, int, UdcDocumentRules, Action{Exception})"/>, and the matches of the line
        /// (<paramref name="matches"/>, with the rule of each UDC piece: Goto Definition and quick info on a line typed after the
        /// parse); null when no piece is marked by a match (no rules, the match threw, an empty text).
        /// </summary>
        public IReadOnlyList<IdeTokenPiece> LexLine(string lineText, int lineStart, int line, UdcDocumentRules rules, Action<Exception> onFallback,
            out IReadOnlyList<UdcMatch> matches)
        {
            matches = null;
            if (string.IsNullOrEmpty(lineText))
            {
                return PieceList.Empty;
            }
            if (rules != null)
            {
                try
                {
                    matches = rules.Match(lineText, lineStart, line);
                }
                catch (Exception e)
                {
                    // no marking for this line
                    matches = null;
                    onFallback?.Invoke(e);
                }
            }
            var pieces = new List<IdeTokenPiece>();
            foreach (var t in SourceLexer.LexText(lineText, lineStart, _tree.Options, _tree.Lexer))
            {
                int length = t.Stop - t.Start + 1;
                if (length <= 0)
                {
                    continue;
                }
                var role = RoleOf(t.Channel, t.Type, t.Text);
                bool udc = false;
                int originalKind = t.Type;
                if (matches != null && role == IdeTokenRole.Code && TryMatchAt(matches, t.Start, length, out var match))
                {
                    udc = true;
                    originalKind = match.OriginalKind;
                }
                pieces.Add(new IdeTokenPiece(udc ? XSharpLexer.UDC_KEYWORD : t.Type, t.Start, length, role, udc, originalKind));
            }
            return pieces.Count == 0 ? PieceList.Empty : new PieceList(pieces.ToArray());
        }

        /// <summary>The match with exactly this start and length (the matches are few, in start order).</summary>
        private static bool TryMatchAt(IReadOnlyList<UdcMatch> matches, int start, int length, out UdcMatch match)
        {
            for (int i = 0; i < matches.Count; i++)
            {
                var m = matches[i];
                if (m.Start == start && m.Length == length)
                {
                    match = m;
                    return true;
                }
                if (m.Start > start)
                {
                    break;
                }
            }
            match = default;
            return false;
        }

        /// <summary>
        /// The piece that contains <paramref name="position"/>; at a gap or past the end the last piece that starts before it;
        /// default when there is none.
        /// </summary>
        public IdeTokenPiece PieceAt(int position)
        {
            for (int line = LineOf(position); line >= 0; line--)
            {
                var pieces = Line(line).Pieces;
                for (int i = pieces.Length - 1; i >= 0; i--)
                {
                    if (pieces[i].Start <= position)
                    {
                        return pieces[i];
                    }
                }
            }
            return default;
        }

        /// <summary>
        /// All pieces that intersect <paramref name="line"/>, in order, whitespace and comments included; a piece that spans
        /// several lines is in the list of every line it touches. With <paramref name="withContinuation"/> the following lines that
        /// are joined by line continuations are included (each piece once). Empty for a line out of range.
        /// </summary>
        public IReadOnlyList<IdeTokenPiece> PiecesOnLine(int line, bool withContinuation)
        {
            if (line < 0 || line >= LineCount)
            {
                return PieceList.Empty;
            }
            var first = Line(line);
            if (!withContinuation || first.Count == 0)
            {
                return first;
            }
            int end = line;
            while (end + 1 < LineCount && EndsWithContinuation(Line(end)) && Line(end + 1).Count > 0)
            {
                end++;
            }
            if (end == line)
            {
                return first;
            }
            var joined = new List<IdeTokenPiece>(first.Pieces);
            for (int l = line + 1; l <= end; l++)
            {
                var pieces = Line(l).Pieces;
                int k = pieces.Length > 0 && pieces[0].Equals(joined[joined.Count - 1]) ? 1 : 0;
                for (; k < pieces.Length; k++)
                {
                    joined.Add(pieces[k]);
                }
            }
            return new PieceList(joined.ToArray());
        }

        /// <summary>
        /// The statement that holds the 0 based <paramref name="line"/>, as the UDC matcher reads it
        /// (UdcDocumentRules.Match): back while the line before ends with a line continuation, forward while the line does.
        /// <paramref name="text"/> is the source from the start of <paramref name="firstLine"/> (<paramref name="start"/>) to the
        /// end of <paramref name="lastLine"/> without its line break; every character of a piece that starts before
        /// <paramref name="start"/> (the end of a block comment) is a space, line breaks kept, so that the statement lexes as the
        /// whole-file preprocessor sees it. The range is set also when the statement is skipped.
        /// </summary>
        /// <returns>
        /// False for a line out of range and for a skipped statement: its first line has no code piece other than an end of
        /// statement or of file, is a text line (a TEXT_STRING_CONST piece) or ends one (a PP_ENDTEXT piece: an ENDTEXT behind a
        /// continuation of a text line), or its first piece that is not whitespace is a preprocessor or excluded one.
        /// </returns>
        public bool TryGetUdcStatement(int line, out int firstLine, out int lastLine, out int start, out string text)
        {
            firstLine = lastLine = line;
            start = 0;
            text = null;
            if (line < 0 || line >= LineCount)
            {
                return false;
            }
            // the plain view's pieces: the UDC marking (WithUdcRules) changes no role, and a matcher view's lines need the statement
            var plain = _plain ?? this;
            while (firstLine > 0 && EndsWithContinuation(plain.Line(firstLine - 1)))
            {
                firstLine--;
            }
            while (lastLine + 1 < LineCount && EndsWithContinuation(plain.Line(lastLine)))
            {
                lastLine++;
            }
            var lines = _text.Lines;
            start = lines[firstLine].Start;
            var pieces = plain.Line(firstLine).Pieces;
            if (!IsUdcStatementLine(pieces))
            {
                return false;
            }
            // the pieces that start before the line (the end of a block comment) are blanked: one text builder with the parser's
            // UDC oracle (XsUdcOracle.StatementText), so both hit the same match cache entry
            int blankEnd = start;
            foreach (var piece in pieces)
            {
                if (piece.Start >= start)
                {
                    break;
                }
                blankEnd = Math.Max(blankEnd, piece.End);
            }
            text = XsUdcOracle.StatementText(_text, firstLine, lastLine, blankEnd);
            return true;
        }

        /// <summary>
        /// The colorseam class udc-tree-matcher: whether the tree's UdcStatement decision (the parser's, from the
        /// rule set's oracle) and this matcher view (<see cref="WithUdcRules"/>) agree on the 0 based <paramref name="line"/>.
        /// <see cref="IdeUdcAgreement.TreeOnly"/>: a code piece that starts on the line is the first token of a UdcStatement the parser
        /// claimed (the tree's oracle, asked as the parser asks it, answers Claimed: a #command-type rule marks the first token), and this
        /// view does not mark that piece by a #command-type rule. A statement the parser only re-read (an error re-read that a #translate
        /// or any rule made known) is no claim and is not counted.
        /// <see cref="IdeUdcAgreement.MatcherOnly"/>: the line is the first line of a statement the matcher reads
        /// (<see cref="TryGetUdcStatement"/>), this view marks its first code piece by a #command-type rule (a #translate or a pseudo
        /// function #define at the start of a statement does not change its shape), and that piece is no token of a
        /// UdcStatement (the ENDTEXT of a text block is one of its TEXT statement). An opaque statement no rule accounts for (PRIVATE,
        /// an unknown command) is not counted: neither side marks it. Agree on a plain view (no rules), on a line out of range and on
        /// every other line.
        /// </summary>
        public IdeUdcAgreement UdcAgreement(int line)
        {
            if (_plain == null || line < 0 || line >= LineCount)
            {
                return IdeUdcAgreement.Agree;
            }
            int lineStart = LineStart(line);
            var pieces = Line(line).Pieces;     // the plain view's pieces with the marking of the match: the same spans
            foreach (var piece in pieces)
            {
                if (piece.Role == IdeTokenRole.Code && piece.Start >= lineStart && piece.Length > 0
                    && !(piece.IsUdcKeyword && IsCommandRule(UdcRuleAt(piece.Start)))
                    && UdcStatementStart(piece.Start, out var statement) && XsIdeAdapter.AskStatement(_tree, statement)?.Claimed == true)
                {
                    return IdeUdcAgreement.TreeOnly;
                }
            }
            if (TryGetUdcStatement(line, out int firstLine, out _, out _, out _) && firstLine == line)
            {
                foreach (var piece in pieces)
                {
                    if (piece.Role != IdeTokenRole.Code || piece.Start < lineStart || piece.Length == 0
                        || piece.Kind == XSharpLexer.EOS || piece.Kind == EndOfFileKind)
                    {
                        continue;
                    }
                    return piece.IsUdcKeyword && IsCommandRule(UdcRuleAt(piece.Start)) && !InUdcStatement(piece.Start)
                        ? IdeUdcAgreement.MatcherOnly : IdeUdcAgreement.Agree;
                }
            }
            return IdeUdcAgreement.Agree;
        }

        /// <summary>A #command-type rule (#command, #xcommand, #ycommand), the rules that claim a statement.</summary>
        private static bool IsCommandRule(UdcRuleLocation rule)
            => rule != null && (rule.UdcType == (int)UdcType.Command || rule.UdcType == (int)UdcType.XCommand || rule.UdcType == (int)UdcType.YCommand);

        /// <summary>The token that starts at <paramref name="position"/> is the first token of a UdcStatement of the tree.</summary>
        private bool UdcStatementStart(int position, out UdcStatementSyntax statement)
        {
            var token = _tree.Root.FindToken(position);
            statement = token.Parent as UdcStatementSyntax;
            return token.SpanStart == position && statement != null && statement.Tokens.Count > 0 && statement.Tokens[0] == token;
        }

        /// <summary>The token that starts at <paramref name="position"/> is a token of a UdcStatement of the tree (the ENDTEXT of a
        /// text block is a token of its TEXT statement).</summary>
        private bool InUdcStatement(int position)
        {
            var token = _tree.Root.FindToken(position);
            return token.SpanStart == position && token.Parent is UdcStatementSyntax statement && statement.Tokens.Count > 0;
        }

        /// <summary>
        /// Colorseam class <c>tree-only.invalid-code</c>: the UdcStatement whose first token starts on the 0 based
        /// <paramref name="line"/> spans lines that hold a parse diagnostic other than XS9002 ("unknown command"); false when no
        /// UdcStatement starts on the line.
        /// </summary>
        public bool UdcStatementInInvalidCode(int line)
        {
            if (line < 0 || line >= LineCount)
            {
                return false;
            }
            var lines = _text.Lines;
            int lineStart = lines[line].Start;
            int lineEnd = lines[line].End;
            foreach (var piece in Line(line).Pieces)
            {
                if (piece.Role != IdeTokenRole.Code || piece.Start < lineStart || piece.Start > lineEnd)
                {
                    continue;
                }
                var token = _tree.Root.FindToken(piece.Start);
                if (token.SpanStart != piece.Start || !(token.Parent is UdcStatementSyntax statement) || statement.Tokens.Count == 0
                    || statement.Tokens[0] != token)
                {
                    continue;
                }
                int from = lineStart;
                int to = lines.GetLineFromPosition(statement.Span.End).End;
                foreach (var diagnostic in ParseDiagnostics())
                {
                    var span = diagnostic.Location.SourceSpan;
                    if (diagnostic.Code != 9002 && span.Start <= to && span.End >= from)
                    {
                        return true;
                    }
                }
                return false;
            }
            return false;
        }

        /// <summary>
        /// Colorseam class <c>matcher-only.keyword-first</c> (L5): the first code piece that starts on the 0 based
        /// <paramref name="line"/> (other than an end of statement or of file) is a keyword of the language that the parser never
        /// asks the UDC oracle about (not an identifier, not a soft keyword); its lexer kind (the original kind of a UDC piece).
        /// </summary>
        public bool FirstCodePieceIsHardKeyword(int line)
        {
            if (line < 0 || line >= LineCount)
            {
                return false;
            }
            int lineStart = LineStart(line);
            foreach (var piece in Line(line).Pieces)
            {
                if (piece.Role != IdeTokenRole.Code || piece.Start < lineStart || piece.Length == 0
                    || piece.Kind == XSharpLexer.EOS || piece.Kind == EndOfFileKind)
                {
                    continue;
                }
                var kind = (XsSyntaxKind)piece.OriginalKind;
                return XsLanguageParser.IsKeyword(kind) && !XsLanguageParser.IsIdentifierLike(kind);
            }
            return false;
        }

        private System.Collections.Immutable.ImmutableArray<Diagnostic> _parseDiagnostics;

        /// <summary>The tree's parse diagnostics, read once per view.</summary>
        private System.Collections.Immutable.ImmutableArray<Diagnostic> ParseDiagnostics()
        {
            if (_parseDiagnostics.IsDefault)
            {
                _parseDiagnostics = _tree.GetParseDiagnostics();
            }
            return _parseDiagnostics;
        }

        /// <summary>The first line of a statement the UDC matcher reads (see <see cref="TryGetUdcStatement"/>).</summary>
        private static bool IsUdcStatementLine(IdeTokenPiece[] pieces)
        {
            bool code = false;
            bool first = true;
            foreach (var piece in pieces)
            {
                // a text line, and the line of an ENDTEXT behind a continuation of a text line (PP_ENDTEXT: the preprocessor's text
                // mode ends there and the line is never matched, C947/R934)
                if (piece.Kind == XSharpLexer.TEXT_STRING_CONST || piece.Kind == XSharpLexer.PP_ENDTEXT)
                {
                    return false;
                }
                if (first && piece.Role != IdeTokenRole.Whitespace && piece.Role != IdeTokenRole.EndOfLine)
                {
                    if (piece.Role == IdeTokenRole.Preprocessor || piece.Role == IdeTokenRole.Excluded)
                    {
                        return false;
                    }
                    first = false;
                }
                if (piece.Role == IdeTokenRole.Code && piece.Kind != XSharpLexer.EOS && piece.Kind != EndOfFileKind)
                {
                    code = true;
                }
            }
            return code;
        }

        private static bool EndsWithContinuation(PieceList line)
        {
            foreach (var piece in line.Pieces)
            {
                if (piece.Role == IdeTokenRole.LineContinuation)
                {
                    return true;
                }
            }
            return false;
        }

        /// <summary>The cached pieces of <paramref name="line"/> (in range), computed on first use.</summary>
        private PieceList Line(int line)
        {
            var chunks = Volatile.Read(ref _chunks);
            if (chunks == null)
            {
                Interlocked.CompareExchange(ref _chunks, new PieceList[(LineCount + ChunkSize - 1) >> ChunkBits][], null);
                chunks = _chunks;
            }
            int c = line >> ChunkBits;
            var chunk = Volatile.Read(ref chunks[c]);
            if (chunk == null)
            {
                Interlocked.CompareExchange(ref chunks[c], new PieceList[ChunkSize], null);
                chunk = chunks[c];
            }
            int i = line & (ChunkSize - 1);
            var pieces = Volatile.Read(ref chunk[i]);
            if (pieces == null)
            {
                bool notBuilt = false;
                pieces = _plain == null ? new PieceList(new LineBuilder(this, line).Build()) : new PieceList(MatchedLine(line, out notBuilt));
                if (!notBuilt)
                {
                    // the unmarked pieces of rules not built yet are not kept: the line is matched once they are
                    Volatile.Write(ref chunk[i], pieces);
                }
            }
            return pieces;
        }

        /// <summary>The role LexerTokenSource gives a lexer token of <paramref name="channel"/> and <paramref name="type"/> (its table).</summary>
        internal static IdeTokenRole RoleOf(int channel, int type, string text) => RoleOf(channel, type, IsLineBreakOnly(text));

        /// <param name="lineBreakOnly">The token's text holds only CR and LF characters.</param>
        internal static IdeTokenRole RoleOf(int channel, int type, bool lineBreakOnly)
        {
            switch (channel)
            {
                case XSharpLexer.PREPROCESSORCHANNEL:
                    return IdeTokenRole.Preprocessor;
                case XSharpLexer.DEFOUTCHANNEL:
                    return IdeTokenRole.Excluded;
                case XSharpLexer.XMLDOCCHANNEL:
                    return IdeTokenRole.DocComment;
            }
            switch (type)
            {
                case XSharpLexer.LINE_CONT:
                case XSharpLexer.LINE_CONT_OLD:
                    return IdeTokenRole.LineContinuation;
                case XSharpLexer.WS:
                case XSharpLexer.NL:
                    return lineBreakOnly ? IdeTokenRole.EndOfLine : IdeTokenRole.Whitespace;
            }
            if (channel == XSharpLexer.Hidden)
            {
                return XSharpLexer.IsComment(type) ? IdeTokenRole.Comment : IdeTokenRole.Whitespace;
            }
            return IdeTokenRole.Code;
        }

        private static bool IsLineBreakOnly(string text)
        {
            if (string.IsNullOrEmpty(text))
            {
                return false;
            }
            foreach (var ch in text)
            {
                if (ch != '\r' && ch != '\n')
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>An immutable list of pieces (the array is never handed out).</summary>
        private sealed class PieceList : IReadOnlyList<IdeTokenPiece>
        {
            internal static readonly PieceList Empty = new PieceList(Array.Empty<IdeTokenPiece>());

            internal PieceList(IdeTokenPiece[] pieces)
            {
                Pieces = pieces;
            }

            internal IdeTokenPiece[] Pieces { get; }

            public IdeTokenPiece this[int index] => Pieces[index];

            public int Count => Pieces.Length;

            public IEnumerator<IdeTokenPiece> GetEnumerator() => ((IEnumerable<IdeTokenPiece>)Pieces).GetEnumerator();

            IEnumerator IEnumerable.GetEnumerator() => Pieces.GetEnumerator();
        }

        /// <summary>A position in the green tree: a node, the slot of the child being visited and that child's full start.</summary>
        private struct Frame
        {
            internal GreenNode Node;
            internal int Slot;
            internal int ChildStart;
        }

        /// <summary>
        /// Collects the pieces of one line: descends from the root to the token whose full span holds the line start and walks the
        /// tokens forward (an explicit stack of green nodes: no red nodes, and an operator chain nests deeply) until a
        /// piece starts on the next line.
        /// </summary>
        private sealed class LineBuilder
        {
            private readonly IdeTokenView _view;
            private readonly SourceText _text;
            private readonly int _line;
            private readonly int _lineStart;
            private readonly int _nextLineStart;      // int.MaxValue for the last line
            private readonly List<IdeTokenPiece> _pieces = new List<IdeTokenPiece>();
            private Frame[] _frames = new Frame[32];
            private int _depth;
            private XsGreenToken _token;
            private int _tokenFullStart;
            private bool _done;

            // the UdcStatement of the current token: its node, whether it is a text block, the slot of its first EOS in the token list
            private GreenNode _udcNode;
            private bool _udcIsText;
            private int _udcFirstEos;

            // the current token is on a text line of a text block: its whitespace and comment trivia are TEXT_STRING_CONST
            private bool _textLine;
            // pieces of the current token that start at or after this position are not text (an ENDTEXT behind a continuation
            // follows); int.MaxValue when the whole text line is text
            private int _textCut;

            // the text line last scanned for an ENDTEXT behind a line continuation (ScanTextLine): its token list and first slot,
            // the full start of that ENDTEXT (-1 for none) and the start of the piece right before it
            private GreenNode _tlList;
            private int _tlFirst = -1;
            private int _tlEndText = -1;
            private int _tlCut = int.MaxValue;

            internal LineBuilder(IdeTokenView view, int line)
            {
                _view = view;
                _text = view._text;
                _line = line;
                var lines = _text.Lines;
                _lineStart = lines[line].Start;
                _nextLineStart = line + 1 < lines.Count ? lines[line + 1].Start : int.MaxValue;
            }

            internal IdeTokenPiece[] Build()
            {
                var root = _view._tree.Root;
                if (!FindToken(root.Green, root.Position, _lineStart))
                {
                    // an empty text: the old lexer's token list is the end of file only
                    return new[] { new IdeTokenPiece(EndOfFileKind, 0, 0, IdeTokenRole.Code, false) };
                }
                do
                {
                    AddToken();
                }
                while (!_done && NextToken());
                return _pieces.ToArray();
            }

            /// <summary>Adds a piece if it intersects the line (as LexerTokenSource assigns tokens to lines); ends the walk at the next line.</summary>
            /// <param name="udcOriginal">For a UDC word (<paramref name="udc"/>): the lexer kind of the word.</param>
            private void Add(int kind, int start, int length, IdeTokenRole role, bool udc = false, int udcOriginal = 0)
            {
                if (start >= _nextLineStart)
                {
                    _done = true;
                    return;
                }
                int last = length > 0 ? start + length - 1 : start;
                if (last < _lineStart)
                {
                    return;
                }
                _pieces.Add(new IdeTokenPiece(kind, start, length, role, udc, udc ? udcOriginal : kind));
            }

            // ---- the token walk ---------------------------------------------------------------------------------------

            private void Push(GreenNode node, int slot, int childStart)
            {
                if (_depth == _frames.Length)
                {
                    Array.Resize(ref _frames, _depth * 2);
                }
                _frames[_depth++] = new Frame { Node = node, Slot = slot, ChildStart = childStart };
            }

            /// <summary>Descends to the token whose full span holds <paramref name="position"/> (the last token at the end of the text).</summary>
            private bool FindToken(GreenNode node, int nodeStart, int position)
            {
                _depth = 0;
                while (!node.IsToken)
                {
                    int count = node.SlotCount;
                    int childStart = nodeStart;
                    int chosen = -1, chosenStart = 0, last = -1, lastStart = 0;
                    for (int i = 0; i < count; i++)
                    {
                        var child = node.GetSlot(i);
                        if (child == null)
                        {
                            continue;
                        }
                        int width = child.FullWidth;
                        if (width > 0)
                        {
                            if (position < childStart + width)
                            {
                                chosen = i;
                                chosenStart = childStart;
                                break;
                            }
                            last = i;
                            lastStart = childStart;
                        }
                        childStart += width;
                    }
                    if (chosen < 0)
                    {
                        if (last < 0)
                        {
                            return false;       // nothing but zero width nodes (an empty text)
                        }
                        chosen = last;
                        chosenStart = lastStart;
                    }
                    Push(node, chosen, chosenStart);
                    node = node.GetSlot(chosen);
                    nodeStart = chosenStart;
                }
                _token = (XsGreenToken)node;
                _tokenFullStart = nodeStart;
                return true;
            }

            /// <summary>Moves to the next token in text order (zero width tokens included); false at the end.</summary>
            private bool NextToken()
            {
                while (_depth > 0)
                {
                    ref var frame = ref _frames[_depth - 1];
                    frame.ChildStart += frame.Node.GetSlot(frame.Slot).FullWidth;
                    int count = frame.Node.SlotCount;
                    int next = frame.Slot + 1;
                    while (next < count && frame.Node.GetSlot(next) == null)
                    {
                        next++;
                    }
                    if (next >= count)
                    {
                        _depth--;           // the parent's current child is done: advance the parent
                        continue;
                    }
                    frame.Slot = next;
                    if (DescendLeftmost())
                    {
                        return true;
                    }
                    // an empty node: the loop moves past it
                }
                return false;
            }

            /// <summary>
            /// From the current child of the top frame down to its first token. False at a node without tokens: the frames down to
            /// it stay, so that NextToken continues with that node's next sibling (an empty first argument is such a node; resetting
            /// to the starting depth skipped the rest of its parent).
            /// </summary>
            private bool DescendLeftmost()
            {
                while (true)
                {
                    ref var frame = ref _frames[_depth - 1];
                    var child = frame.Node.GetSlot(frame.Slot);
                    if (child.IsToken)
                    {
                        _token = (XsGreenToken)child;
                        _tokenFullStart = frame.ChildStart;
                        return true;
                    }
                    int count = child.SlotCount;
                    int k = 0;
                    while (k < count && child.GetSlot(k) == null)
                    {
                        k++;
                    }
                    if (k == count)
                    {
                        return false;
                    }
                    Push(child, k, frame.ChildStart);
                }
            }

            // ---- pieces of a token --------------------------------------------------------------------------------------

            private void AddToken()
            {
                var token = _token;
                int position = _tokenFullStart;
                int kind = token.RawKind;
                // a token of a text line of a text block: its whitespace and comments are text too
                _textLine = false;
                _textCut = int.MaxValue;
                bool present = !token.IsMissing && kind != (int)XsSyntaxKind.EndOfFileToken;
                if (present)
                {
                    var udcFrame = UdcFrame();
                    if (udcFrame >= 0)
                    {
                        Classify(udcFrame, token, ref kind);
                    }
                }
                var leading = token.GetLeadingTriviaCore();
                if (leading != null)
                {
                    position = AddTrivia(leading, position);
                    if (_done)
                    {
                        return;
                    }
                }
                int width = token.Width;
                if (present)
                {
                    if (kind == (int)XsSyntaxKind.RBRKT && width >= 2)
                    {
                        AddBracketPair(position, width);
                    }
                    else
                    {
                        Add(kind, position, width, IdeTokenRole.Code);
                    }
                    if (_done)
                    {
                        return;
                    }
                }
                else if (kind == (int)XsSyntaxKind.EndOfFileToken)
                {
                    Add(EndOfFileKind, position, 0, IdeTokenRole.Code);
                    return;
                }
                position += width;
                var trailing = token.GetTrailingTriviaCore();
                if (trailing != null)
                {
                    AddTrivia(trailing, position);
                }
            }

            /// <summary>The "][" separator of an x][y dimension list: "]", the trivia between the brackets, "[".</summary>
            private void AddBracketPair(int start, int width)
            {
                Add(XSharpLexer.RBRKT, start, 1, IdeTokenRole.Code);
                if (width > 2)
                {
                    AddLexed(start + 1, start + width - 1);
                }
                Add(XSharpLexer.LBRKT, start + width - 1, 1, IdeTokenRole.Code);
            }

            /// <summary>The index of the frame of the UdcStatement that holds the current token, -1 when there is none.</summary>
            private int UdcFrame()
            {
                for (int i = _depth - 1; i >= 0; i--)
                {
                    if (_frames[i].Node.RawKind == (int)XsSyntaxKind.UdcStatement)
                    {
                        return i;
                    }
                }
                return -1;
            }

            /// <summary>
            /// A token of a UdcStatement in a text block (F4: the parser's decision, read from the node: only XsLanguageParser.ParseTextBlock
            /// puts the EOS of a text line into a statement's tokens): the tokens of its text lines (TEXT_STRING_CONST; an EOS keeps
            /// its kind, but <see cref="_textLine"/> is set for its trivia too) and the PP_ENDTEXT that ends the text behind a
            /// continuation. The plain view marks no UDC keyword (no word list); a view <see cref="WithUdcRules"/> marks them.
            /// </summary>
            private void Classify(int udcFrame, XsGreenToken token, ref int kind)
            {
                bool eos = kind == (int)XsSyntaxKind.EOS;
                var frame = _frames[udcFrame];
                if (frame.Slot != 0)
                {
                    return;                 // the statement's own EOS
                }
                var node = frame.Node;
                var list = node.GetSlot(0);
                if (!ReferenceEquals(node, _udcNode))
                {
                    _udcNode = node;
                    _udcIsText = false;
                    _udcFirstEos = -1;
                    if (list.IsList)
                    {
                        for (int i = 0; i < list.SlotCount; i++)
                        {
                            if (list.GetSlot(i) is XsGreenToken t && t.Kind == XsSyntaxKind.EOS)
                            {
                                _udcFirstEos = i;
                                _udcIsText = true;
                                break;
                            }
                        }
                    }
                }
                // the token's index in the statement's token list
                int index = list.IsToken ? 0 : _frames[udcFrame + 1].Slot;
                if (_udcIsText && index > _udcFirstEos)
                {
                    // a text line; the line that starts with ENDTEXT ends the block (XsLanguageParser.ParseTextBlock)
                    int lineFirst = index;
                    while (lineFirst > 0 && !(list.GetSlot(lineFirst - 1) is XsGreenToken p && p.Kind == XsSyntaxKind.EOS))
                    {
                        lineFirst--;
                    }
                    var firstOfLine = (XsGreenToken)list.GetSlot(lineFirst);
                    if (!firstOfLine.Text.StartsWith("ENDTEXT", StringComparison.OrdinalIgnoreCase))
                    {
                        ScanTextLine(list, lineFirst, index, _frames[udcFrame + 1].ChildStart);
                        if (_tlEndText >= 0 && _tokenFullStart > _tlEndText)
                        {
                            return;         // behind the ENDTEXT that ends the text: the token's own types
                        }
                        _textLine = true;
                        _textCut = _tlCut;
                        if (_tokenFullStart == _tlEndText)
                        {
                            kind = XSharpLexer.PP_ENDTEXT;
                        }
                        else if (!eos && _tokenFullStart + (token.GetLeadingTriviaCore()?.FullWidth ?? 0) < _tlCut)
                        {
                            kind = XSharpLexer.TEXT_STRING_CONST;
                        }
                        return;
                    }
                }
            }

            /// <summary>
            /// Finds the ENDTEXT that ends the text in the middle of a text line (C947/R934), as XSharpPreprocessor
            /// does for a line in text mode: an ID "ENDTEXT" behind a line continuation splits the line there; of several, the first
            /// one behind the last continuation that has one. That ENDTEXT becomes PP_ENDTEXT (default channel), the token right before
            /// it is cut off the text line (keeps its type) and so are the tokens behind it. Sets _tlEndText (full start of the
            /// ENDTEXT, -1 for none) and _tlCut (start of the piece right before it); cached per text line.
            /// </summary>
            /// <param name="currentFullStart">The full start of the slot <paramref name="index"/> (the current token).</param>
            private void ScanTextLine(GreenNode list, int lineFirst, int index, int currentFullStart)
            {
                if (ReferenceEquals(list, _tlList) && lineFirst == _tlFirst)
                {
                    return;
                }
                _tlList = list;
                _tlFirst = lineFirst;
                _tlEndText = -1;
                _tlCut = int.MaxValue;
                int position = currentFullStart;
                for (int i = lineFirst; i < index; i++)
                {
                    position -= list.GetSlot(i).FullWidth;
                }
                bool pending = false;           // a continuation without an ENDTEXT behind it yet
                int previousPiece = -1;         // the start of the last piece (token or trivia) before the current position
                for (int i = lineFirst; i < list.SlotCount; i++)
                {
                    var token = (XsGreenToken)list.GetSlot(i);
                    if (token.Kind == XsSyntaxKind.EOS)
                    {
                        break;
                    }
                    int p = ScanTrivia(token.GetLeadingTriviaCore(), position, ref pending, ref previousPiece);
                    if (pending && token.RawKind == XSharpLexer.ID && string.Equals(token.Text, "ENDTEXT", StringComparison.OrdinalIgnoreCase))
                    {
                        pending = false;
                        _tlEndText = position;
                        _tlCut = previousPiece;
                    }
                    previousPiece = p;
                    ScanTrivia(token.GetTrailingTriviaCore(), p + token.Width, ref pending, ref previousPiece);
                    position += token.FullWidth;
                }
            }

            /// <summary>Walks a trivia list (or single trivia) at <paramref name="start"/> for <see cref="ScanTextLine"/>; returns its end.</summary>
            private static int ScanTrivia(GreenNode trivia, int start, ref bool pending, ref int previousPiece)
            {
                if (trivia == null)
                {
                    return start;
                }
                int count = trivia.IsList ? trivia.SlotCount : 1;
                for (int k = 0; k < count; k++)
                {
                    var item = trivia.IsList ? trivia.GetSlot(k) : trivia;
                    if (item == null)
                    {
                        continue;
                    }
                    if (item.RawKind == (int)XsSyntaxKind.LineContinuationTrivia)
                    {
                        pending = true;
                    }
                    previousPiece = start;
                    start += item.FullWidth;
                }
                return start;
            }

            private static GreenNode FirstToken(GreenNode list)
            {
                for (int i = 0; i < list.SlotCount; i++)
                {
                    var item = list.GetSlot(i);
                    if (item != null)
                    {
                        return item.IsToken ? item : null;
                    }
                }
                return null;
            }

            // ---- pieces of trivia ---------------------------------------------------------------------------------------

            /// <summary>Adds the pieces of a trivia list (or of a single trivia) at <paramref name="position"/>; returns its end.</summary>
            private int AddTrivia(GreenNode trivia, int position)
            {
                bool afterContinuation = false;
                if (!trivia.IsList)
                {
                    return AddTriviaItem(trivia, position, ref afterContinuation);
                }
                int count = trivia.SlotCount;
                for (int i = 0; i < count && !_done; i++)
                {
                    var item = trivia.GetSlot(i);
                    if (item != null)
                    {
                        position = AddTriviaItem(item, position, ref afterContinuation);
                    }
                }
                return position;
            }

            /// <summary>Follows whether a line continuation precedes the next line break (for a trivia before the line).</summary>
            private static void Track(GreenNode item, ref bool afterContinuation)
            {
                switch ((XsSyntaxKind)item.RawKind)
                {
                    case XsSyntaxKind.LineContinuationTrivia:
                        afterContinuation = true;
                        break;
                    case XsSyntaxKind.EndOfLineTrivia:
                        afterContinuation = false;
                        break;
                }
            }

            /// <summary>Adds the pieces of one trivia at <paramref name="start"/> (none when it ends before the line); returns its end.</summary>
            private int AddTriviaItem(GreenNode item, int start, ref bool afterContinuation)
            {
                int width = item.FullWidth;
                if (start + width <= _lineStart)
                {
                    Track(item, ref afterContinuation);     // before the line: no re-lex
                    return start + width;
                }
                if (start >= _nextLineStart)
                {
                    _done = true;                           // on the next line: not lexed
                    return start + width;
                }
                var triviaKind = (XsSyntaxKind)item.RawKind;
                if (_textLine && start < _textCut)
                {
                    // the VSParser preprocessor retypes every token of a text line, hidden and XML doc ones too, to
                    // TEXT_STRING_CONST on its channel; LexerTokenSource then gives a hidden one Whitespace. A line continuation
                    // and the line break behind it are hidden tokens of the (joined) text line too (C947).
                    switch (triviaKind)
                    {
                        case XsSyntaxKind.WhitespaceTrivia:
                        case XsSyntaxKind.SingleLineCommentTrivia:
                        case XsSyntaxKind.MultiLineCommentTrivia:
                            Add(XSharpLexer.TEXT_STRING_CONST, start, width, IdeTokenRole.Whitespace);
                            return start + width;
                        case XsSyntaxKind.LineContinuationTrivia:
                        case XsSyntaxKind.EndOfLineTrivia:
                            Add(XSharpLexer.TEXT_STRING_CONST, start, width, IdeTokenRole.Whitespace);
                            Track(item, ref afterContinuation);
                            return start + width;
                        case XsSyntaxKind.DocCommentTrivia:
                            Add(XSharpLexer.TEXT_STRING_CONST, start, width, IdeTokenRole.DocComment);
                            return start + width;
                    }
                }
                switch (triviaKind)
                {
                    case XsSyntaxKind.WhitespaceTrivia:
                        Add(XSharpLexer.WS, start, width, IdeTokenRole.Whitespace);
                        break;
                    case XsSyntaxKind.SingleLineCommentTrivia:
                        Add(XSharpLexer.SL_COMMENT, start, width, IdeTokenRole.Comment);
                        break;
                    case XsSyntaxKind.MultiLineCommentTrivia:
                        Add(XSharpLexer.ML_COMMENT, start, width, IdeTokenRole.Comment);
                        break;
                    case XsSyntaxKind.DocCommentTrivia:
                        Add(XSharpLexer.DOC_COMMENT, start, width, IdeTokenRole.DocComment);
                        break;
                    case XsSyntaxKind.LineContinuationTrivia:
                        Add(XSharpLexer.LINE_CONT, start, width, IdeTokenRole.LineContinuation);
                        afterContinuation = true;
                        break;
                    case XsSyntaxKind.EndOfLineTrivia:
                        // the lexer makes the line break of a continuation WS, any other hidden line break NL
                        Add(afterContinuation ? XSharpLexer.WS : XSharpLexer.NL, start, width, IdeTokenRole.EndOfLine);
                        afterContinuation = false;
                        break;
                    case XsSyntaxKind.DisabledTextTrivia:
                        AddDisabledText(item, start);
                        break;
                    case XsSyntaxKind.PreprocessorLineTrivia:
                        AddPreprocessorLine(item, start);
                        break;
                    default:
                        // SkippedTokensTrivia, NestingTooDeepTrivia, CommandTextTrivia: the lexer's tokens, lexed with the rest of
                        // their lines (cached per green trivia)
                        AddLexedTrivia(item, start);
                        break;
                }
                return start + width;
            }

            /// <summary>The first token of <paramref name="tokens"/> that ends on or after the line start (binary search by offset).</summary>
            private int FirstOnLine(TriviaToken[] tokens, int start)
            {
                int lo = 0, hi = tokens.Length;
                while (lo < hi)
                {
                    int mid = (lo + hi) >> 1;
                    if (start + tokens[mid].Offset + tokens[mid].Length <= _lineStart)
                    {
                        lo = mid + 1;
                    }
                    else
                    {
                        hi = mid;
                    }
                }
                return lo;
            }

            /// <summary>A preprocessor line (with its continuation lines): its tokens, lexed once per green trivia, by the table.</summary>
            private void AddPreprocessorLine(GreenNode trivia, int start)
            {
                var tokens = _view._lexer.LexTrivia(_view._tree, trivia, start);
                for (int i = FirstOnLine(tokens, start); i < tokens.Length && !_done; i++)
                {
                    var t = tokens[i];
                    Add(t.Type, start + t.Offset, t.Length, RoleOf(t.Channel, t.Type, t.LineBreakOnly));
                }
            }

            /// <summary>
            /// The excluded text of an #if branch: the lexer's tokens of the whole trivia (lexed once per green trivia,
            /// so a block comment over several lines is one token as for the old lexer), as the old preprocessor's channels have them:
            /// every token on the DEFOUT channel (Excluded) except the EOS that ends an excluded line (a line break), which stays on the
            /// default channel (Code; a `;` separator in the middle of the line is Excluded), and the NL of a line without code, which stays hidden (EndOfLine).
            /// </summary>
            private void AddDisabledText(GreenNode trivia, int start)
            {
                var tokens = _view._lexer.LexTrivia(_view._tree, trivia, start);
                for (int i = FirstOnLine(tokens, start); i < tokens.Length && !_done; i++)
                {
                    var t = tokens[i];
                    IdeTokenRole role;
                    // the default channel, and the line end only: a `;` in the middle of the line is on DEFOUT
                    if (t.Type == XSharpLexer.EOS && t.Channel == 0 && t.LineBreakOnly)
                    {
                        role = IdeTokenRole.Code;
                    }
                    else if (t.Type == XSharpLexer.NL)
                    {
                        role = t.LineBreakOnly ? IdeTokenRole.EndOfLine : IdeTokenRole.Whitespace;
                    }
                    else
                    {
                        role = IdeTokenRole.Excluded;
                    }
                    Add(t.Type, start + t.Offset, t.Length, role);
                }
            }

            /// <summary>
            /// A skipped-token or command-text trivia: its tokens, lexed with the rest of their lines once per green trivia while the
            /// text around it on those lines stays the same (<see cref="ITriviaLexer.LexInLine"/>), mapped as
            /// <see cref="AddLexed"/> maps them.
            /// </summary>
            private void AddLexedTrivia(GreenNode trivia, int start)
            {
                var tokens = _view._lexer.LexInLine(_view._tree, trivia, start);
                for (int i = FirstOnLine(tokens, start); i < tokens.Length && !_done; i++)
                {
                    var t = tokens[i];
                    Add(t.Type, start + t.Offset, t.Length, RoleOf(t.Channel, t.Type, t.LineBreakOnly));
                }
            }

            /// <summary>The tokens of [start, end) re-lexed (<see cref="ITriviaLexer"/>) and mapped by LexerTokenSource's table.</summary>
            private void AddLexed(int start, int end)
            {
                // the whole trivia (a #command line with continuations runs over several lines, a token may cross a line end);
                // Add keeps the pieces on the line
                foreach (var t in _view._lexer.Lex(_view._tree, start, end))
                {
                    int length = t.Stop - t.Start + 1;
                    if (length <= 0)
                    {
                        continue;
                    }
                    Add(t.Type, t.Start, length, RoleOf(t.Channel, t.Type, t.Text));
                    if (_done)
                    {
                        return;
                    }
                }
            }
        }
    }
}
