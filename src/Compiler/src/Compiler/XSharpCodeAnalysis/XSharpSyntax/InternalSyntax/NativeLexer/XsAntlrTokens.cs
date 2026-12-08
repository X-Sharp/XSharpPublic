//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Collections.Immutable;
using Antlr4.Runtime;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.CSharp.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The result of <see cref="XsAntlrTokens.Produce(string, string, CSharpParseOptions)"/>: the ANTLR tokens of a source as
    /// <c>XSharpLexer</c> with <c>XSharpTokenFactory</c> would produce them, in a filled token stream, and what the lexer
    /// knows about the preprocessor directives in them.
    /// </summary>
    internal sealed class XsAntlrInput
    {
        internal XsAntlrInput(IList<IToken> tokens, XsTrackedTokenStream stream, XsNativeTokenSource source, XsPpFlags flags,
            bool hasPPIfdefs, bool mustBeProcessed)
        {
            Tokens = tokens;
            Stream = stream;
            Source = source;
            Flags = flags;
            HasPPIfdefs = hasPPIfdefs;
            MustBeProcessed = mustBeProcessed;
        }

        /// <summary>All tokens, hidden and preprocessor channels included, the EOF token last.</summary>
        internal IList<IToken> Tokens { get; }

        /// <summary>The token stream over <see cref="Source"/>, already filled; its tokens have their <c>TokenIndex</c>.</summary>
        internal XsTrackedTokenStream Stream { get; }

        internal XsNativeTokenSource Source { get; }

        /// <summary>The flags of the native lexer.</summary>
        internal XsPpFlags Flags { get; }

        /// <summary><c>XSharpLexer.HasPreprocessorTokens</c>.</summary>
        internal bool HasPreprocessorTokens => (Flags & XsPpFlags.Any) != 0;

        /// <summary><c>XSharpLexer.HasPPIfdefs</c>: a PP_IFDEF, PP_IFNDEF, PP_ELSE or PP_ENDIF (not PP_IF).</summary>
        internal bool HasPPIfdefs { get; }

        /// <summary><c>XSharpLexer.MustBeProcessed</c>: messages, UDCs, includes, macros or ifdefs.</summary>
        internal bool MustBeProcessed { get; }

        // the other flags and the errors of XSharpLexer, the compiler's lexer in native mode reads them

        /// <summary><c>XSharpLexer.HasPPDefines</c>: a PP_DEFINE, PP_UNDEF, PP_TEXT, PP_ENDTEXT or PP_PRAGMA.</summary>
        internal bool HasPPDefines { get; set; }

        /// <summary><c>XSharpLexer.HasPPIncludes</c>: a PP_INCLUDE.</summary>
        internal bool HasPPIncludes { get; set; }

        /// <summary><c>XSharpLexer.HasPPRegions</c>: a PP_REGION or PP_ENDREGION.</summary>
        internal bool HasPPRegions { get; set; }

        /// <summary><c>XSharpLexer.HasPPMessages</c>: a PP_ERROR or PP_WARNING (not PP_STDOUT).</summary>
        internal bool HasPPMessages { get; set; }

        /// <summary><c>XSharpLexer.HasPPUDCs</c>: a PP_COMMAND or PP_TRANSLATE.</summary>
        internal bool HasPPUDCs { get; set; }

        /// <summary><c>XSharpLexer.HasPPMacros</c>: a keyword that became a MACRO (<see cref="XsPpFlags.Macro"/>).</summary>
        internal bool HasPPMacros { get; set; }

        /// <summary><c>XSharpLexer.HasDocComments</c>: a DOC_COMMENT.</summary>
        internal bool HasDocComments { get; set; }

        /// <summary>
        /// <c>XSharpLexer.LexErrors</c>: an <c>ERR_OpenEndedComment</c> on every ML_COMMENT token of the lexer's main loop whose text does
        /// not end with <c>*/</c> (a comment queued behind a semicolon is not checked), in token order.
        /// </summary>
        internal IList<ParseErrorData> LexErrors { get; set; } = Array.Empty<ParseErrorData>();
    }

    /// <summary>
    /// The settings of an <c>XSharpLexer</c> that <see cref="XsAntlrTokens.Produce(string, string, CSharpParseOptions, in XsAntlrSettings)"/>
    /// mirrors: <c>IsScript</c>, <c>IsMacroLexer</c> (<see cref="MacroScript"/>), <c>OffSet</c>, and the token source and char
    /// stream the tokens reference (the lexer and its input; null: the producer's own, as today). Set through the constructor.
    /// </summary>
    internal readonly struct XsAntlrSettings
    {
        internal XsAntlrSettings(bool isScript, bool macroScript, int offSet = 0, ITokenSource? tokenSource = null, ICharStream? charStream = null)
        {
            IsScript = isScript;
            MacroScript = macroScript;
            OffSet = offSet;
            TokenSource = tokenSource;
            CharStream = charStream;
        }

        internal readonly bool IsScript;
        internal readonly bool MacroScript;
        internal readonly int OffSet;
        internal readonly ITokenSource? TokenSource;
        internal readonly ICharStream? CharStream;
    }

    /// <summary>
    /// The token stream of <see cref="XsAntlrInput"/>: a <see cref="BufferedTokenStream"/> that remembers the highest token index read
    /// through <see cref="Get(int)"/>. The preprocessor reads its input only through <c>Get</c> (its own index, one line at a time, the
    /// end of the line consumed before the line is processed), so while it processes an <c>#include</c> of this input
    /// <see cref="LastRead"/> is the index of that line's end: <see cref="XsNativeLexerServices"/> finds the document's <c>#include</c>
    /// line of an include file this way (a broken line in an include is reported on that line).
    /// </summary>
    internal sealed class XsTrackedTokenStream : BufferedTokenStream
    {
        internal XsTrackedTokenStream(ITokenSource tokenSource) : base(tokenSource)
        {
        }

        /// <summary>The highest token index read through <see cref="Get(int)"/> since the last <see cref="ResetLastRead"/>; -1 before.</summary>
        internal int LastRead { get; private set; } = -1;

        internal void ResetLastRead() => LastRead = -1;

        /// <summary>
        /// Makes <paramref name="filled"/> (every token of the source up to and including the EOF token, each with its
        /// <c>TokenIndex</c>) the buffer of the stream: the state after <see cref="BufferedTokenStream.Fill"/>, without
        /// reading the tokens one by one into a second list. The list is the stream's from now on, as the list of
        /// <see cref="BufferedTokenStream.GetTokens()"/> is on today's path.
        /// </summary>
        internal void Adopt(IList<IToken> filled)
        {
            tokens = filled;
            fetchedEOF = true;
            p = 0;
        }

        public override IToken Get(int i)
        {
            if (i > LastRead)
            {
                LastRead = i;
            }
            return base.Get(i);
        }
    }

    /// <summary>
    /// Produces the ANTLR <see cref="XSharpToken"/> list of a source from the arrays of the native lexer, the input of
    /// the compiler's preprocessor without running <c>XSharpLexer</c>. Every call creates its own tokens; nothing is shared
    /// between calls or threads.
    /// </summary>
    internal static class XsAntlrTokens
    {
        // the native lexer and arrays of Produce(string, string, options), per thread: not those of XsNativeLexer.LexThread, whose
        // tokens XsLex.File still holds while the header cache produces the include names of the standard header
        [ThreadStatic] private static XsNativeLexer? t_lexer;
        [ThreadStatic] private static XsNativeTokens? t_tokens;

        /// <summary>
        /// Lexes <paramref name="source"/> natively and produces its ANTLR tokens. The lexer and arrays are this class's own per
        /// thread (not <see cref="XsNativeLexer.LexThread"/>'s) and are consumed before the call returns, so a caller that holds the
        /// tokens of <see cref="XsNativeLexer.LexThread"/> can call it.
        /// </summary>
        internal static XsAntlrInput Produce(string source, string fileName, CSharpParseOptions options)
        {
            var lexer = t_lexer ??= new XsNativeLexer();
            var tokens = t_tokens ??= new XsNativeTokens();
            lexer.Lex(source, options, tokens);
            return Produce(source, tokens, fileName, options);
        }

        /// <summary>
        /// <see cref="Produce(string, string, CSharpParseOptions)"/> with the settings of an <c>XSharpLexer</c> (the compiler's
        /// native mode): lexes with the script / macro flags of <paramref name="settings"/> (not those of the options), shifts the token
        /// starts by its <see cref="XsAntlrSettings.OffSet"/> as the lexer does, and makes the tokens reference its token source and
        /// char stream when they are set.
        /// </summary>
        internal static XsAntlrInput Produce(string source, string fileName, CSharpParseOptions options, in XsAntlrSettings settings)
        {
            var lexer = t_lexer ??= new XsNativeLexer();
            var tokens = t_tokens ??= new XsNativeTokens();
            lexer.Lex(source, options, tokens, settings.IsScript, settings.MacroScript, settings.OffSet);
            return Produce(source, tokens, fileName, options, settings.OffSet, settings.TokenSource, settings.CharStream, openCommentColumn: true);
        }

        /// <summary>
        /// The tokens (all channels, the EOF token last) of <paramref name="text"/> for a site of the new path that reads tokens
        /// without running the preprocessor: for <see cref="XsLexerKind.Antlr"/> those of an <c>XSharpLexer</c> counted at
        /// <paramref name="site"/> (today's code), for <see cref="XsLexerKind.Native"/> those of <see cref="Produce(string, string, CSharpParseOptions)"/>,
        /// equal field by field, without a lexer.
        /// </summary>
        internal static IList<IToken> Tokens(XsLexerKind lexer, XsAntlrLexSite site, string text, string fileName, CSharpParseOptions options)
        {
            if (lexer == XsLexerKind.Native)
            {
                return Produce(text, fileName, options).Tokens;
            }
            return XsAntlrLexCounters.Create(site, text, fileName, options).GetTokenStream().GetTokens();
        }

        /// <summary>
        /// A preprocessor of the mode <paramref name="mode"/> over <paramref name="text"/> at a site of the new path and its filled
        /// input <paramref name="stream"/>: for <see cref="XsLexerKind.Antlr"/> an <c>XSharpLexer</c> of the text, counted at
        /// <paramref name="site"/>, its stream and the preprocessor constructor that takes the lexer (today's code); for
        /// <see cref="XsLexerKind.Native"/> the stream of <see cref="Produce(string, string, CSharpParseOptions)"/> and the constructor
        /// that takes the native lexer services (<see cref="XsNativeLexerServices"/>: the include files are lexed natively, no
        /// <c>XSharpLexer</c> is constructed). The preprocessor's errors go to a list of its own.
        /// </summary>
        internal static XSharpPreprocessor Preprocessor(XsLexerKind lexer, XsAntlrLexSite site, string text, string fileName, CSharpParseOptions options,
            PPMode mode, PPState? start, out BufferedTokenStream stream)
        {
            var errors = new List<ParseErrorData>();
            if (lexer == XsLexerKind.Native)
            {
                var input = Produce(text, fileName, options);
                stream = input.Stream;
                return new XSharpPreprocessor(new XsNativeLexerServices(input, options, errors), stream, options, fileName, mode, start!, errors);
            }
            var preprocessorLexer = XsAntlrLexCounters.Create(site, text, fileName, options);
            stream = preprocessorLexer.GetTokenStream();
            return new XSharpPreprocessor(preprocessorLexer, stream, options, fileName, mode, start!, errors);
        }

        /// <summary>
        /// Produces the ANTLR tokens of <paramref name="source"/> from <paramref name="tokens"/>, which are not kept: the arrays
        /// may be reused afterwards. <paramref name="options"/> are the options the tokens were lexed with; the dialect decides the text of a few string tokens. Without them the text is that
        /// of a dialect with single quoted strings and without FoxPro line continuations.
        /// </summary>
        internal static XsAntlrInput Produce(string source, XsNativeTokens tokens, string fileName, CSharpParseOptions? options)
            => Produce(source, tokens, fileName, options, 0, null, null, openCommentColumn: false);

        /// <summary>
        /// <see cref="Produce(string, XsNativeTokens, string, CSharpParseOptions)"/> with the settings of an <c>XSharpLexer</c>:
        /// <paramref name="offSet"/> is its <c>OffSet</c> (the lexer adds it to the start of every token, not to the stop, and moves
        /// its column by the token length minus the offset); <paramref name="tokenSourceOfTokens"/> and <paramref name="charStreamOfTokens"/>,
        /// when set, are the token source and char stream the tokens reference (else the producer's own). <paramref name="openCommentColumn"/>:
        /// the column after an open-ended comment that ends with a line break is the lexer's (its length), not 0; false on the existing
        /// overloads, which keep their output (it differs from the lexer only in the EOF token's column after such a comment).
        /// </summary>
        private static XsAntlrInput Produce(string source, XsNativeTokens tokens, string fileName, CSharpParseOptions? options,
            int offSet, ITokenSource? tokenSourceOfTokens, ICharStream? charStreamOfTokens, bool openCommentColumn)
        {
            bool singleQuotedStrings = options == null || options.Dialect.AllowStringsWithSingleQuotes();
            bool foxPro = options != null && options.Dialect == XSharpDialect.FoxPro;
            var factory = XSharpTokenFactory.Instance;
            // the stream reads the source string itself (AntlrInputStream copies it into a character array)
            var stream = new XsStringCharStream(source, fileName);
            var list = new List<IToken>(tokens.Count + 1);
            var tokenSource = new XsNativeTokenSource(list, stream, fileName, factory) { Building = true };
            var pair = new Tuple<ITokenSource, ICharStream>(tokenSourceOfTokens ?? tokenSource, charStreamOfTokens ?? stream);
            bool ifdefs = false, other = false;
            // the other flags of XSharpLexer (set on the directive types in its NextToken, HasDocComments in parseDocComment)
            bool defines = false, includes = false, regions = false, messages = false, udcs = false, docComments = false;
            List<ParseErrorData>? lexErrors = null;
            // the line and column the way XSharpLexer counts them (see Advance)
            int line = 1;
            int column = 0;
            bool afterSemicolon = false;
            int lastQueued = -1;
            // the pending trivia tokens: an array and a count (most tokens have one white space token before them, so the
            // trivia array of a token is made from the buffer directly, not through a list and its enumeration)
            XSharpToken[]? trivia = null;
            int triviaCount = 0;
            for (int i = 0; i < tokens.Count; i++)
            {
                int type = tokens.Type[i];
                int start = tokens.Start[i];
                int stop = tokens.Stop[i];
                bool isString = false;
                // the lexer skips a byte order mark at the start of a token: it is in the range, not in the text
                string text = stop < start ? string.Empty : source[start] == '\uFEFF' ? source.Substring(start + 1, stop - start) : source.Substring(start, stop - start + 1);
                switch (type)
                {
                    case XSharpLexer.STRING_CONST:
                    case XSharpLexer.CHAR_CONST:
                    case XSharpLexer.ESCAPED_STRING_CONST:
                    case XSharpLexer.INTERPOLATED_STRING_CONST:
                    case XSharpLexer.BRACKETED_STRING_CONST:
                    case XSharpLexer.INCOMPLETE_STRING_CONST:
                        text = StringText(source, start, stop, singleQuotedStrings, foxPro);
                        isString = true;
                        break;
                    case XSharpLexer.REAL_CONST:
                    case XSharpLexer.INT_CONST:
                    case XSharpLexer.HEX_CONST:
                    case XSharpLexer.BIN_CONST:
                        text = text.Replace("_", "");
                        break;
                    case XSharpLexer.PP_IFDEF:
                    case XSharpLexer.PP_IFNDEF:
                    case XSharpLexer.PP_ELSE:
                    case XSharpLexer.PP_ENDIF:
                        ifdefs = true;
                        break;
                    case XSharpLexer.PP_ERROR:
                    case XSharpLexer.PP_WARNING:
                        other = true;
                        messages = true;
                        break;
                    case XSharpLexer.PP_COMMAND:
                    case XSharpLexer.PP_TRANSLATE:
                        other = true;
                        udcs = true;
                        break;
                    case XSharpLexer.PP_INCLUDE:
                        other = true;
                        includes = true;
                        break;
                    case XSharpLexer.PP_REGION:
                    case XSharpLexer.PP_ENDREGION:
                        regions = true;
                        break;
                    case XSharpLexer.PP_DEFINE:
                    case XSharpLexer.PP_UNDEF:
                    case XSharpLexer.PP_TEXT:
                    case XSharpLexer.PP_ENDTEXT:
                    case XSharpLexer.PP_PRAGMA:
                        defines = true;
                        break;
                    case XSharpLexer.DOC_COMMENT:
                        docComments = true;
                        break;
                }
                // XSharpLexer.OffSet moves the start only: the stop is the lexer's char index
                var token = (XSharpToken)factory.Create(pair, type, text, tokens.Channel[i], start + offSet, stop, line, column);
                // the index the token stream gives a token it reads (BufferedTokenStream.Fetch); the stream takes the list as it is
                token.TokenIndex = i;
                list.Add(token);
                // XSharpLexer.handleTrivia: the hidden and XML doc tokens before a default or preprocessor channel token are its
                // Trivia (PPRule keeps the trivia of a result token); a token of a FoxPro text line (parseTextLine) does not take part
                if (type != XSharpLexer.TEXT_STRING_CONST)
                {
                    if (token.IsTrivia)
                    {
                        if (trivia == null)
                        {
                            trivia = new XSharpToken[8];
                        }
                        else if (triviaCount == trivia.Length)
                        {
                            Array.Resize(ref trivia, triviaCount * 2);
                        }
                        trivia[triviaCount++] = token;
                    }
                    else if (token.CanHaveTrivia && triviaCount > 0)
                    {
                        token.Trivia = TriviaOf(trivia!, triviaCount);
                        triviaCount = 0;
                    }
                }
                bool semicolon = start == stop && source[start] == ';'
                    && (type == XSharpLexer.SEMI || type == XSharpLexer.EOS || type == XSharpLexer.LINE_CONT);
                if (semicolon)
                {
                    // parseSemiColon: neither the semicolon nor the tokens it queues move the column; the queue are the white
                    // space, the /* */ and // (&&) comments behind it and, for a continuation, the line break
                    afterSemicolon = true;
                    lastQueued = -1;
                }
                else if (afterSemicolon && IsQueued(source, type, start, lastQueued))
                {
                    // a queued token (pushToken) is not checked for an open-ended comment
                    lastQueued = type;
                    int breaks = CountBreaks(source, start, stop);
                    line += breaks;
                    if (breaks > 0)
                    {
                        // parseMlComment resets the column at every line break; the line break of a continuation ends the queue
                        column = 0;
                        afterSemicolon = type == XSharpLexer.ML_COMMENT;
                    }
                }
                else
                {
                    afterSemicolon = false;
                    // deliberately without StringComparison.Ordinal: the same (culture-sensitive) call as the old engine's check
                    if (type == XSharpLexer.ML_COMMENT && !text.EndsWith("*/"))
                    {
                        // XSharpLexer.NextToken: an open-ended comment of its main loop (XSharpLexerCode.cs, after Emit)
                        (lexErrors ??= new List<ParseErrorData>()).Add(new ParseErrorData(token, ErrorCode.ERR_OpenEndedComment));
                    }
                    if (isString || (type == XSharpLexer.WS && source[start] == '~'))
                    {
                        // a string and an old-style pragma ~"..." (a WS token) have no line break the lexer counts (FoxPro skips
                        // continuations in a string)
                        column += stop - start + 1 - offSet;
                    }
                    else if (type == XSharpLexer.SL_COMMENT && CountBreaks(source, start, stop) > 0)
                    {
                        // a FoxPro * comment continued with a semicolon: parseSlComment sets the line break flag without handling it, so
                        // the lexer counts one line for the whole comment
                        line++;
                        column = 0;
                    }
                    else if (openCommentColumn && type == XSharpLexer.ML_COMMENT && EndsWithBreak(source, start, stop))
                    {
                        // an open-ended comment that runs to the end of the source over a line break: parseMlComment handles its line
                        // breaks itself (HandleNewLine), so after the token no line break is pending and the column keeps the length
                        line += CountBreaks(source, start, stop);
                        column = stop - start + 1 - offSet;
                    }
                    else
                    {
                        Advance(source, start, stop, offSet, ref line, ref column);
                    }
                }
            }
            // the lexer ends at a Ctrl-Z and gives it as the text of the EOF token; the rest of the source is not lexed
            int end = tokens.Count > 0 ? tokens.Stop[tokens.Count - 1] + 1 : 0;
            var eof = end < source.Length && source[end] == '\u001a'
                ? (XSharpToken)factory.Create(pair, XSharpLexer.Eof, "\u001a", TokenConstants.DefaultChannel, end + offSet, end, line, column)
                : (XSharpToken)factory.Create(pair, XSharpLexer.Eof, string.Empty, TokenConstants.DefaultChannel, source.Length + offSet, source.Length - 1, line, column);
            if (triviaCount > 0)
            {
                eof.Trivia = TriviaOf(trivia!, triviaCount);
            }
            eof.TokenIndex = list.Count;
            list.Add(eof);
            tokenSource.EndBuild();
            var tokenStream = new XsTrackedTokenStream(tokenSource);
            tokenStream.Adopt(list);
            bool macros = (tokens.Flags & XsPpFlags.Macro) != 0;
            return new XsAntlrInput(list, tokenStream, tokenSource, tokens.Flags, ifdefs, ifdefs || other || macros)
            {
                HasPPDefines = defines,
                HasPPIncludes = includes,
                HasPPRegions = regions,
                HasPPMessages = messages,
                HasPPUDCs = udcs,
                HasPPMacros = macros,
                HasDocComments = docComments,
                LexErrors = (IList<ParseErrorData>?)lexErrors ?? Array.Empty<ParseErrorData>(),
            };
        }

        /// <summary>
        /// The first <paramref name="count"/> tokens of <paramref name="buffer"/> as the trivia of a token: an immutable array, the
        /// list type the lexer stores in <c>XSharpToken.Trivia</c> (a copy: the buffer is reused). A plain array would save the box of
        /// the immutable array, but it is not the lexer's type and showed no gain in the UDC file measurements.
        /// </summary>
        private static ImmutableArray<XSharpToken> TriviaOf(XSharpToken[] buffer, int count)
            => count == 1 ? ImmutableArray.Create(buffer[0]) : ImmutableArray.Create(buffer, 0, count);

        /// <summary>
        /// Moves <paramref name="line"/> and <paramref name="column"/> over the token [start, stop] as <c>XSharpLexer</c> does:
        /// every line break inside the token resets the column and counts a line; then the token length is added to the column
        /// (so a token that spans lines leaves its whole length, not its last line, in the column); a token that ends with a
        /// line break ends at column 0.
        /// </summary>
        private static void Advance(string source, int start, int stop, int offSet, ref int line, ref int column)
        {
            // the length the lexer adds is its char index minus its start, which XSharpLexer.OffSet shifted: the offset is subtracted
            int breaks = CountBreaks(source, start, stop);
            line += breaks;
            if (breaks > 0)
            {
                // the line breaks inside the token reset the column first
                column = EndsWithBreak(source, start, stop) ? 0 : stop - start + 1 - offSet;
            }
            else
            {
                column += stop - start + 1 - offSet;
            }
        }

        /// <summary>The line breaks in [start, stop]: CR LF, LF and a lone CR each count once.</summary>
        private static int CountBreaks(string source, int start, int stop)
        {
            int breaks = 0;
            for (int k = start; k <= stop; k++)
            {
                char c = source[k];
                if (c == '\r' && k < stop && source[k + 1] == '\n')
                {
                    k++;
                    c = '\n';
                }
                if (c == '\n' || c == '\r')
                {
                    breaks++;
                }
            }
            return breaks;
        }

        /// <summary>
        /// Whether parseSemiColon queues the token (without moving the column) behind the semicolon or the queued token of type
        /// <paramref name="last"/> (-1: the semicolon). Its loop takes blanks and, behind them or the semicolon, a /* */ comment,
        /// and goes on only when blanks follow; then a // or &amp;&amp; comment; then the line break of a continuation. So a /* */
        /// right behind another /* */ is not queued, and the ~"..." old-style pragma (a WS token) never is.
        /// </summary>
        private static bool IsQueued(string source, int type, int start, int last)
        {
            switch (type)
            {
                case XSharpLexer.WS:
                    return source[start] != '~';
                case XSharpLexer.ML_COMMENT:
                    return last == -1 || last == XSharpLexer.WS;
                case XSharpLexer.SL_COMMENT:
                    return start + 1 < source.Length && (source[start] == '/' || source[start] == '&') && source[start + 1] == source[start];
            }
            return false;
        }
        private static bool EndsWithBreak(string source, int start, int stop)
            => stop >= start && (source[stop] == '\n' || source[stop] == '\r');

        /// <summary>
        /// The text <c>XSharpLexer</c> gives the string token [start, stop] (<c>parseString</c>): a doubled quote inside the string is
        /// one quote in the text, and FoxPro drops a semicolon line continuation inside a string. <see cref="Produce(string, XsNativeTokens, string, CSharpParseOptions)"/>
        /// and the include names of the header cache (<c>XsHeaderCache.AddIncludeNames</c>) read it.
        /// </summary>
        internal static string StringText(string source, int start, int stop, bool singleQuotedStrings, bool foxPro)
        {
            int j = start;
            while (j <= stop && "cCeEiI".IndexOf(source[j]) >= 0)
            {
                j++;
            }
            if (j >= stop)
            {
                return source.Substring(start, stop - start + 1);
            }
            char quote = source[j];
            char q = quote == '[' ? ']' : quote;
            // CHAR_CONST ('c' prefix, or a quote when single quotes are no strings), ESCAPED_STRING_CONST ('e') and the 'ie' of
            // INTERPOLATED_STRING_CONST allow a backslash to escape the closing quote
            bool allowEsc = false;
            if (j > start)
            {
                char first = char.ToLowerInvariant(source[start]);
                allowEsc = first == 'c' || first == 'e' || (first == 'i' && j > start + 1 && char.ToLowerInvariant(source[start + 1]) == 'e');
            }
            else if (quote == '\'' && !singleQuotedStrings)
            {
                allowEsc = true;
            }
            var sb = new System.Text.StringBuilder(stop - start + 1);
            sb.Append(source, start, j - start + 1);
            j++;
            bool esc = false;
            bool eos = false;
            int len = source.Length;
            while (!eos)
            {
                char c = j < len ? source[j] : '\uffff';
                if (j >= len || c == '\n' || c == '\r')
                {
                    break;
                }
                if (c == ';' && foxPro)
                {
                    int next = j + 1;
                    while (next < len && (source[next] == ' ' || source[next] == '\t'))
                    {
                        next++;
                    }
                    if (next + 1 < len && ((source[next] == '&' && source[next + 1] == '&') || (source[next] == '/' && source[next + 1] == '/')))
                    {
                        while (next < len && source[next] != '\n' && source[next] != '\r')
                        {
                            next++;
                        }
                    }
                    if (next < len && (source[next] == '\n' || source[next] == '\r'))
                    {
                        while (j < len && source[j] != '\n' && source[j] != '\r')
                        {
                            j++;
                        }
                        if (j < len && source[j] == '\r')
                        {
                            j++;
                        }
                        if (j < len && source[j] == '\n')
                        {
                            j++;
                        }
                        continue;
                    }
                }
                bool eat2 = false;
                if (c == q && !esc)
                {
                    if (j + 1 < len && source[j + 1] == q)
                    {
                        eat2 = true;
                    }
                    else
                    {
                        eos = true;
                    }
                }
                if (allowEsc)
                {
                    esc = !esc && c == '\\';
                }
                sb.Append(c);
                j++;
                if (eat2)
                {
                    j++;
                }
            }
            return sb.ToString();
        }
    }
}
