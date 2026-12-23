//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// A port of <c>XSharpLexer.NextToken</c> (XSharpLexerCode.cs) that writes (type, channel, start, stop) into the arrays of
    /// <see cref="XsNativeTokens"/> instead of creating ANTLR tokens with strings. The token stream equals the one of
    /// <c>XSharpLexer.Create(source, "", options).GetTokenStream()</c> without its EOF token; keywords and directives come from
    /// the lexer's own tables (<see cref="XsNativeKeywords"/>). The preprocessor is not run.
    /// </summary>
    internal sealed class XsNativeLexer
    {
        private const int EOFC = -1;
        private const int DefaultCh = 0;
        private const int HiddenCh = 1;

        [ThreadStatic] private static XsNativeLexer? t_lexer;
        [ThreadStatic] private static XsNativeTokens? t_tokens;

        private XsNativeTokens _t = null!;
        private string _s = "";
        private int _len;
        private int _pos;

        private XSharpDialect _dialect;
        private bool _modern, _oldComments, _singleQuoted, _xbaseVars, _supportsMemvars, _macroScript, _isScript;
        private XsNativeKeywords _kw = null!;
        private int _offSet;            // XSharpLexer.OffSet (see Lex)

        private int _start, _textStart, _tokenType, _tokenChannel;
        private int _last;              // index of the last default-channel token, -1: none yet (the lexer starts after an NL)
        private int _previous;          // index of the default-channel token before _last, -1: none
        private bool _inDotted, _ppLine, _begin, _onTextLine;
        private int _ppDirective;       // the directive of the current line, valid while _ppLine

        /// <summary>
        /// Lexes <paramref name="source"/> with the lexer and token buffer of the current thread; the result is valid until the
        /// next call on the same thread.
        /// </summary>
        internal static XsNativeTokens LexThread(string source, CSharpParseOptions options)
        {
            var lexer = t_lexer ??= new XsNativeLexer();
            var tokens = t_tokens ??= new XsNativeTokens();
            lexer.Lex(source, options, tokens);
            return tokens;
        }

        /// <summary>Lexes <paramref name="source"/> into <paramref name="tokens"/> (cleared first), script and macro mode from the options.</summary>
        internal void Lex(string source, CSharpParseOptions options, XsNativeTokens tokens)
            => Lex(source, options, tokens, options.Kind == SourceCodeKind.Script, options.MacroScript);

        /// <summary>
        /// Lexes <paramref name="source"/> into <paramref name="tokens"/> (cleared first) as an <c>XSharpLexer</c> with
        /// <c>Options</c> = <paramref name="options"/>, <c>IsScript</c> = <paramref name="isScript"/>, <c>IsMacroLexer</c> =
        /// <paramref name="macroScript"/> and <c>OffSet</c> = <paramref name="offSet"/> (the compiler's include lexer leaves
        /// <c>IsScript</c> / <c>IsMacroLexer</c> false whatever the options say). As there, <paramref name="macroScript"/> selects the
        /// keyword and directive tables (a macro lexer knows no directives) and <c>options.MacroScript</c> still decides the
        /// bracketed strings. The offset is not added to the positions in <paramref name="tokens"/> (the producer adds it); it only
        /// takes part where <c>XSharpLexer</c> compares a shifted start with an unshifted stop (<see cref="ParseSymbol"/>).
        /// </summary>
        internal void Lex(string source, CSharpParseOptions options, XsNativeTokens tokens, bool isScript, bool macroScript, int offSet = 0)
        {
            tokens.Clear();
            _t = tokens;
            _s = source;
            _len = source.Length;
            _pos = 0;
            _dialect = options.Dialect;
            _modern = options.ModernSyntax;
            _oldComments = _dialect.AllowOldStyleComments() && !_modern;
            _singleQuoted = _dialect.AllowStringsWithSingleQuotes();
            _xbaseVars = _dialect.SupportsMemvars();
            _supportsMemvars = options.SupportsMemvars;
            _macroScript = options.MacroScript;
            _isScript = isScript;
            _offSet = offSet;
            _kw = XsNativeKeywords.For(macroScript == options.MacroScript ? options : options.WithMacroScript(macroScript));
            _last = -1;
            _previous = -1;
            _inDotted = false;
            _ppLine = false;
            _begin = true;
            _onTextLine = false;
            try
            {
                while (NextToken())
                {
                }
            }
            finally
            {
                // do not keep the source and the buffer alive in the cached lexer
                _s = "";
                _t = null!;
            }
        }

        private int LastToken => _last < 0 ? NL : _t.Type[_last];
        private int PreviousToken => _previous < 0 ? NL : _t.Type[_previous];
        private void SetLastToken(int idx)
        {
            _previous = _last;
            _last = idx;
        }

        #region helpers
        private int La(int n)
        {
            int i = _pos + n - 1;
            return (uint)i < (uint)_len ? _s[i] : EOFC;
        }
        private bool Eof() => _pos >= _len;
        private bool Expect(char c) => La(1) == c;
        private bool Expect(char c1, char c2) => La(1) == c1 && La(2) == c2;
        private static bool InRange(int c, int first, int last) => c >= first && c <= last;
        private bool ExpectRange(char c1, char c2) => InRange(La(1), c1, c2);
        private bool ExpectAny(char c1, char c2) { var c = La(1); return c == c1 || c == c2; }
        private bool ExpectAny(char c1, char c2, char c3) { var c = La(1); return c == c1 || c == c2 || c == c3; }
        private bool ExpectAny(char c1, char c2, char c3, char c4) { var c = La(1); return c == c1 || c == c2 || c == c3 || c == c4; }
        private bool ExpectDelimited(string s)
        {
            if (La(1) == s[0])
            {
                var j = 2;
                for (var i = 1; i < s.Length; i++)
                {
                    var c = La(j);
                    while (c == ' ' || c == '\t')
                    {
                        j += 1;
                        c = La(j);
                    }
                    if (c != s[i])
                        return false;
                    j += 1;
                }
                return true;
            }
            return false;
        }
        private bool Expect(string s)
        {
            if (La(1) == s[0])
            {
                for (var i = 1; i < s.Length; i++)
                {
                    if (La(i + 1) != s[i])
                        return false;
                }
                return true;
            }
            return false;
        }
        private bool ExpectLower(string s, bool skipWs = false)
        {
            var j = 1;
            if (skipWs)
            {
                var c = La(j);
                while (c != EOFC && (c == 32 || c == 9))
                {
                    j++;
                    c = La(j);
                }
            }
            if (char.ToLower((char)La(j)) == s[0])
            {
                for (var i = 1; i < s.Length; i++)
                {
                    var c = La(i + j);
                    if (c == EOFC)
                        return false;
                    if (char.ToLower((char)c) != s[i])
                        return false;
                }
                return true;
            }
            return false;
        }

        private static bool IsIdStart(char c)
        {
            if (c < 128)
                return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_';
            return Roslyn.Utilities.UnicodeCharacterUtilities.IsIdentifierStartCharacter(c);
        }
        private static bool IsIdPart(char c)
        {
            if (c < 128)
                return (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') || c == '_' || (c >= '0' && c <= '9');
            return Roslyn.Utilities.UnicodeCharacterUtilities.IsIdentifierPartCharacter(c);
        }

        private void ParseInit()
        {
            _start = _pos;
            _textStart = _pos;
            _tokenType = -2;
            _tokenChannel = DefaultCh;
        }
        private bool ParsingFailed() => _tokenType == -2;
        private void ParseType(int type) => _tokenType = type;
        private void ParseOne(int type) { _tokenType = type; ParseOne(); }
        private void ParseOne() { if (_pos < _len) _pos++; }
        private void ParseTwo() { ParseOne(); ParseOne(); }
        private void ParseType(int type, int count) { _tokenType = type; for (var i = 0; i < count; i++) ParseOne(); }
        private int TextLength => _pos - _textStart;
        private char LastChar => _s[_pos - 1];
        #endregion

        #region sub-lexers (ports of XSharpLexerCode.cs)
        private void ParseFoxProDate()
        {
            // {^yyyy-mm-dd}, also with / or . and with a time: {^yyyy-mm-dd[,][hh[:mm[:ss]][am|pm]]}
            ParseType(DATE_CONST);
            ParseOne();
            ParseOne();
            int dateSeparators = 0;
            bool done = false;
            while (!done)
            {
                if (ExpectRange('0', '9'))
                    ParseOne();
                else if (_tokenType == DATE_CONST && dateSeparators < 2 && ExpectAny('-', '/', '.'))
                {
                    dateSeparators += 1;
                    ParseOne();
                }
                else if (Expect('-'))
                    ParseOne();
                else if (ExpectAny('.', ':'))
                    ParseType(DATETIME_CONST, 1);
                else if (_tokenType == DATE_CONST && dateSeparators == 2 && (ExpectAny(' ', '\t', ',') || ExpectAny('T', 't')) && FoxDateNextIsDigit())
                {
                    // the time part follows the date
                    ParseType(DATETIME_CONST, 1);
                    ParseBlanks();
                }
                else if (ExpectLower("am", true) || ExpectLower("pm", true))
                {
                    ParseBlanks();
                    ParseType(DATETIME_CONST, 2);
                }
                else if (ExpectAny(' ', '\t') && FoxDateNextNonBlank() == '}')
                    ParseBlanks();
                else if (Expect('}'))
                {
                    ParseOne();
                    done = true;
                }
                else
                    done = true;
                if (TextLength > 13 && _tokenType == DATE_CONST && dateSeparators < 2)
                    done = true;
            }
        }

        /// <summary>The first character after the current one and the blanks that follow it.</summary>
        private int FoxDateNextNonBlank()
        {
            var j = 2;
            while (La(j) == ' ' || La(j) == '\t')
                j++;
            return La(j);
        }

        private bool FoxDateNextIsDigit() => InRange(FoxDateNextNonBlank(), '0', '9');

        private void ParseBlanks()
        {
            while (ExpectAny(' ', '\t'))
                ParseOne();
        }

        private bool ParseToEol()
        {
            bool endsWithSemicolon = false;
            var la1 = La(1);
            while (la1 != EOFC && la1 != '\r' && la1 != '\n')
            {
                if (la1 == ' ' || la1 == '\t')
                {
                }
                else if (la1 == ';')
                    endsWithSemicolon = true;
                else if (endsWithSemicolon)
                    endsWithSemicolon = false;
                ParseOne();
                la1 = La(1);
            }
            return endsWithSemicolon;
        }

        private bool TryParseNewLine()
        {
            var c = La(1);
            if (c == '\n' || c == '\r')
            {
                if (c == '\r' && La(2) == '\n')
                {
                    ParseType(NL);
                    ParseOne();
                }
                ParseOne();
                return true;
            }
            if (c == EOFC)
            {
                ParseType(EOF);
                return true;
            }
            return false;
        }

        private void ParseWhitespace()
        {
            ParseOne(WS);
            _tokenChannel = HiddenCh;
            while (ExpectAny(' ', '\t'))
                ParseOne();
        }

        private void ParseSlComment(bool allowSemicolonContinue = false)
        {
            ParseType(SL_COMMENT);
            _tokenChannel = HiddenCh;
            var endsWithSemicolon = ParseToEol();
            if (_dialect == XSharpDialect.FoxPro && endsWithSemicolon && allowSemicolonContinue)
            {
                while (endsWithSemicolon)
                {
                    TryParseNewLine();
                    ParseType(SL_COMMENT);
                    endsWithSemicolon = ParseToEol();
                }
            }
        }

        private void ParseDocComment()
        {
            ParseType(DOC_COMMENT);
            _tokenChannel = XMLDOCCHANNEL;
            ParseToEol();
        }

        private void ParseMlComment()
        {
            _tokenChannel = HiddenCh;
            while (!Eof())
            {
                if (Expect('*', '/'))
                    break;
                if (!TryParseNewLine())
                    ParseOne();
            }
            ParseType(ML_COMMENT);
            if (!Eof())
                ParseTwo();
        }

        private void ParseId()
        {
            bool allowDot = false;
            if (_supportsMemvars && _last >= 0 && _t.Type[_last] == AMP && _t.Start[_last] == _start - 1)
                allowDot = true;
            ParseType(ID);
            if (Expect('@', '@'))
                ParseTwo();
            ParseOne();
            var c = La(1);
            while (c > 0 && (IsIdPart((char)c) || (c == '.' && allowDot)))
            {
                ParseOne();
                if (c == '.')
                    allowDot = false;
                c = La(1);
            }
        }

        private void ParseSymbol()
        {
            if (_last >= 0)
            {
                switch (_t.Type[_last])
                {
                    case ID:
                    case RPAREN:
                    case RCURLY:
                    case RBRKT:
                        // XSharpLexer compares the last token's stop (not shifted) with its own start shifted by OffSet
                        if (_t.Stop[_last] == _start + _offSet - 1)
                            return;
                        break;
                }
            }
            var c = La(1);
            if (c > 0 && IsIdStart((char)c))
            {
                ParseOne(SYMBOL_CONST);
                c = La(1);
                while (c > 0 && IsIdPart((char)c))
                {
                    ParseOne();
                    c = La(1);
                }
                int start = _textStart + 1;
                int length = _pos - start;
                if (length == 5 && string.Compare(_s, start, "USING", 0, 5, StringComparison.OrdinalIgnoreCase) == 0
                    && _kw.TryKeyword(_s, start, length, out _))
                {
                    ParseType(USING);
                }
            }
        }

        private void ParseNumber()
        {
            ParseType(La(1) == '.' ? REAL_CONST : INT_CONST);
            bool invalid = false;
            bool currency = false;
            if (Expect('$'))
            {
                ParseOne();
                currency = true;
            }
            if (ExpectAny('.', '$'))
                ParseOne();
            else if (Expect('0'))
            {
                ParseOne();
                if (ExpectAny('X', 'x'))
                {
                    ParseOne(HEX_CONST);
                    while (ExpectRange('0', '9') || ExpectRange('A', 'F') || ExpectRange('a', 'f') || Expect('_'))
                        ParseOne();
                    if (LastChar == '_')
                        invalid = true;
                    if (ExpectAny('U', 'L', 'u', 'l'))
                        ParseOne();
                    if (invalid)
                        ParseType(INVALID_NUMBER);
                    return;
                }
                else if (ExpectAny('b', 'B'))
                {
                    ParseOne(BIN_CONST);
                    while (ExpectAny('0', '1', '_'))
                        ParseOne();
                    if (ExpectAny('U', 'u'))
                        ParseOne();
                    if (invalid)
                        ParseType(INVALID_NUMBER);
                    return;
                }
                else if (ExpectAny('h', 'H'))
                {
                    ParseOne(BINARY_CONST);
                    while (ExpectRange('0', '9') || ExpectRange('A', 'F') || ExpectRange('a', 'f'))
                        ParseOne();
                    return;
                }
            }
            while (ExpectRange('0', '9') || Expect('_'))
                ParseOne();
            if (LastChar == '_')
                invalid = true;
            if (_tokenType == INT_CONST)
            {
                if (ExpectAny('U', 'u', 'L', 'l'))
                {
                    ParseOne();
                    if (invalid)
                        ParseType(INVALID_NUMBER);
                    return;
                }
                if (Expect('.') && (!ExpectLower(".and.") && !ExpectLower(".or.")))
                {
                    ParseOne(REAL_CONST);
                    if (ExpectRange('0', '9'))
                    {
                        while (ExpectRange('0', '9') || Expect('_'))
                            ParseOne();
                        if (LastChar == '_')
                            invalid = true;
                    }
                }
            }
            if (_tokenType == REAL_CONST)
            {
                if (Expect('.') && InRange(La(2), '0', '9') &&
                    (!InRange(La(3), '0', '9') || !InRange(La(4), '0', '9')))
                {
                    int length = _pos - _textStart;
                    int z0 = _s.IndexOf('.', _textStart, length) - _textStart;
                    if (z0 > 0 && z0 <= 4 && length > z0 + 1 && length <= z0 + 3 && _s.IndexOf('_', _textStart, length) < 0)
                    {
                        ParseOne(DATE_CONST);
                        if (ExpectRange('0', '9'))
                            ParseOne();
                        if (ExpectRange('0', '9'))
                            ParseOne();
                        return;
                    }
                }
            }
            if (ExpectAny('M', 'm'))
                ParseOne(REAL_CONST);
            if (ExpectAny('E', 'e'))
            {
                var c2 = La(2);
                if (((c2 == '+' || c2 == '-') && InRange(La(3), '0', '9')) || InRange(c2, '0', '9'))
                {
                    ParseOne(REAL_CONST);
                    ParseOne();
                    while (ExpectRange('0', '9') || Expect('_'))
                        ParseOne();
                    if (LastChar == '_')
                        invalid = true;
                }
            }
            if (ExpectAny('S', 'D', 's', 'd'))
                ParseOne(REAL_CONST);
            if (invalid)
                ParseType(INVALID_NUMBER);
            if (currency)
                ParseType(REAL_CONST);
        }

        private void ParseString()
        {
            bool allowEsc = false;
            ParseType(STRING_CONST);
            if (!_singleQuoted && Expect('\''))
            {
                ParseType(CHAR_CONST);
                allowEsc = true;
            }
            else if (ExpectAny('C', 'c'))
            {
                ParseOne(CHAR_CONST);
                allowEsc = true;
            }
            else if (Expect('['))
                ParseType(BRACKETED_STRING_CONST);
            else
            {
                if (ExpectAny('E', 'e'))
                {
                    ParseOne(ESCAPED_STRING_CONST);
                    allowEsc = true;
                }
                if (ExpectAny('I', 'i'))
                {
                    ParseOne(INTERPOLATED_STRING_CONST);
                    if (ExpectAny('E', 'e'))
                    {
                        allowEsc = true;
                        ParseOne();
                    }
                }
            }
            int q = La(1);
            if (_tokenType == BRACKETED_STRING_CONST)
                q = ']';
            ParseOne();
            bool esc = false;
            bool eos = false;
            while (!eos)
            {
                int la1 = La(1);
                switch (la1)
                {
                    case EOFC:
                    case 10:
                    case 13:
                        eos = true;
                        ParseType(INCOMPLETE_STRING_CONST);
                        break;
                    case ';' when _dialect == XSharpDialect.FoxPro:
                        {
                            int next = 2;
                            while (La(next) == ' ' || La(next) == '\t')
                                next++;
                            if (La(next) == '&' && La(next + 1) == '&')
                            {
                                while (La(next) != 10 && La(next) != 13 && La(next) != EOFC)
                                    next++;
                            }
                            else if (La(next) == '/' && La(next + 1) == '/')
                            {
                                while (La(next) != 10 && La(next) != 13 && La(next) != EOFC && !(La(1) == q && !esc))
                                    next++;
                            }
                            if (La(next) == 10 || La(next) == 13)
                            {
                                while (La(1) != 10 && La(1) != 13)
                                    _pos++;
                                if (La(1) == 13)
                                    _pos++;
                                if (La(1) == 10)
                                    _pos++;
                            }
                            else
                                goto default;
                            break;
                        }
                    default:
                        {
                            bool eat2 = false;
                            if (La(1) == q && !esc)
                            {
                                if (La(2) == q)
                                    eat2 = true;
                                else
                                    eos = true;
                            }
                            if (allowEsc)
                                esc = !esc && La(1) == '\\';
                            ParseOne();
                            if (eat2)
                                _pos++;
                            break;
                        }
                }
            }
        }

        private static bool StartOfLine(int iToken)
        {
            switch (iToken)
            {
                case EOS:
                case -1:
                case NL:
                case SEMI:
                case UDCSEP:
                    return true;
            }
            return false;
        }

        private void PushToken(int type, int channel)
        {
            if (_pos > _start)
            {
                _t.Add(type, channel, _start, _pos - 1);
                ParseInit();
            }
        }

        private int ParseSemiColon()
        {
            ParseOne(SEMI);
            int semi = _t.Add(SEMI, DefaultCh, _start, _pos - 1);
            ParseInit();
            do
            {
                while (ExpectAny(' ', '\t'))
                    ParseOne();
                PushToken(WS, HiddenCh);
                if (Expect("/*"))
                {
                    ParseTwo();
                    ParseMlComment();
                    PushToken(ML_COMMENT, HiddenCh);
                }
            } while (ExpectAny(' ', '\t'));
            if (Expect("//"))
            {
                ParseToEol();
                PushToken(SL_COMMENT, HiddenCh);
            }
            else if (_oldComments && Expect("&&"))
            {
                ParseToEol();
                PushToken(SL_COMMENT, HiddenCh);
            }
            if (TryParseNewLine())
            {
                PushToken(WS, HiddenCh);
                _t.Type[semi] = LINE_CONT;
                _t.Channel[semi] = HiddenCh;
                return semi;
            }
            if (_begin)
                _t.Channel[semi] = HiddenCh;
            else
            {
                _begin = true;
                _t.Type[semi] = EOS;
            }
            _inDotted = false;
            return semi;
        }

        private void HandleSpecialFunctions()
        {
            if (_last < 0)
                return;
            switch (_t.Type[_last])
            {
                case FOR:
                case FIELD:
                    if (_dialect == XSharpDialect.FoxPro)
                        _t.Type[_last] = ID;
                    break;
                case DATETIME:
                case ARRAY:
                    _t.Type[_last] = ID;
                    break;
            }
        }

        /// <summary>The flags of a directive (XSharpLexerCode.cs, the SymPPIds switch in NextToken).</summary>
        private XsPpFlags DirectiveFlags(int symtype)
        {
            switch (symtype)
            {
                case PP_IF:
                case PP_IFDEF:
                case PP_IFNDEF:
                case PP_ELSE:
                case PP_ENDIF:
                    return XsPpFlags.Conditional;
                case PP_UNDEF:
                    return XsPpFlags.Undef;
                case PP_INCLUDE:
                    return XsPpFlags.Include;
                case PP_COMMAND:
                case PP_TRANSLATE:
                    return XsPpFlags.Udc;
                case PP_TEXT:
                case PP_ENDTEXT:
                    return XsPpFlags.Text;
                case PP_PRAGMA:
                    return IsPragmaWarnings() ? XsPpFlags.PragmaOther : XsPpFlags.PragmaOptions;
                case PP_ERROR:
                case PP_WARNING:
                case PP_STDOUT:
                    return XsPpFlags.Message;
                case PP_LINE:
                    return XsPpFlags.Line;
                case PP_NULLABLE:
                    return XsPpFlags.Nullable;
                case PP_DEFINE:
                    return XsPpFlags.Define;
                case PP_REGION:
                case PP_ENDREGION:
                    return XsPpFlags.Region;
            }
            return XsPpFlags.None;
        }

        /// <summary>The next word after the #pragma at the current position is <c>warning</c> or <c>warnings</c>.</summary>
        private bool IsPragmaWarnings()
        {
            int i = _pos;
            while (i < _len && (_s[i] == ' ' || _s[i] == '\t'))
                i++;
            int start = i;
            while (i < _len && IsIdPart(_s[i]))
                i++;
            int length = i - start;
            return (length == 7 || length == 8)
                && string.Compare(_s, start, "warnings", 0, length, StringComparison.OrdinalIgnoreCase) == 0;
        }
        #endregion

        private bool NextToken()
        {
            ParseInit();
            if (_onTextLine)
            {
                while (!Eof() && !ExpectAny('\r', '\n'))
                    ParseOne();
                _t.Add(TEXT_STRING_CONST, DefaultCh, _start, _pos - 1);
                _onTextLine = false;
                return true;
            }
            if (La(1) == '\uFEFF')
            {
                _pos++;
                _textStart = _pos;
            }
            int c1 = La(1);
            switch (c1)
            {
                case '(':
                    ParseOne(LPAREN);
                    HandleSpecialFunctions();
                    break;
                case ')':
                    ParseOne(RPAREN);
                    break;
                case '{':
                    if (_dialect == XSharpDialect.FoxPro)
                    {
                        if (ExpectDelimited("{//}") || ExpectDelimited("{--}") || ExpectDelimited("{..}"))
                        {
                            ParseType(NULL_DATE);
                            while (!Expect('}'))
                                ParseOne();
                            ParseOne();
                            break;
                        }
                    }
                    if (La(2) == '^' && La(3) >= '0' && La(3) <= '9')
                        ParseFoxProDate();
                    else
                        ParseOne(LCURLY);
                    break;
                case '\u001a':
                    ParseOne(EOF);
                    break;
                case '}':
                    ParseOne(RCURLY);
                    break;
                case '[':
                    if (_dialect == XSharpDialect.Core)
                    {
                        ParseOne(LBRKT);
                        break;
                    }
                    switch (LastToken)
                    {
                        case ID when _ppLine && PreviousToken == PP_DEFINE && !_modern:
                            // #define CHARS [?*<>|] : the value of the define is a string, not an index
                            ParseString();
                            break;
                        case ID when !_modern && StartOfLine(PreviousToken) && IsStoreAndBlank():
                            // STORE ["] TO x : the value is a string, not an index (STORE[1] without a space stays an index)
                            ParseString();
                            break;
                        case ID:
                        case RPAREN:
                        case RCURLY:
                        case RBRKT:
                            ParseOne(LBRKT);
                            break;
                        case RETURN:
                        case GET:
                            if (_modern)
                                goto default;
                            ParseString();
                            break;
                        default:
                            if (_macroScript)
                                ParseString();
                            else if (StartOfLine(LastToken) || IsKeyword(LastToken) || (_ppLine && _ppDirective != PP_DEFINE))
                                ParseOne(LBRKT);
                            else if (!_modern)
                                ParseString();
                            else
                                ParseOne(LBRKT);
                            break;
                    }
                    break;
                case ']':
                    ParseOne(RBRKT);
                    break;
                case ':':
                    ParseOne(COLON);
                    if (Expect(':'))
                        ParseOne(COLONCOLON);
                    else if (Expect('='))
                        ParseOne(ASSIGN_OP);
                    break;
                case ',':
                    ParseOne(COMMA);
                    break;
                case '\\':
                    ParseOne(BACKSLASH);
                    if (StartOfLine(LastToken) && _dialect == XSharpDialect.FoxPro)
                    {
                        if (Expect('\\'))
                            ParseOne(BACKBACKSLASH);
                        _onTextLine = true;
                    }
                    break;
                case '|':
                    ParseOne(PIPE);
                    if (Expect('|'))
                        ParseOne(OR);
                    else if (Expect('='))
                        ParseOne(ASSIGN_BITOR);
                    break;
                case '&':
                    ParseOne(AMP);
                    if (_oldComments && Expect('&'))
                        ParseSlComment();
                    else if (Expect('&'))
                        ParseOne(AND);
                    else if (Expect('='))
                        ParseOne(ASSIGN_BITAND);
                    break;
                case '@':
                    if (La(2) == '@')
                        goto default;
                    ParseOne(ADDROF);
                    break;
                case '-':
                    ParseOne(MINUS);
                    if (Expect('>'))
                        ParseOne(ALIAS);
                    else if (Expect('-'))
                        ParseOne(DEC);
                    else if (Expect('='))
                        ParseOne(ASSIGN_SUB);
                    break;
                case '+':
                    ParseOne(PLUS);
                    if (Expect('+'))
                        ParseOne(INC);
                    else if (Expect('='))
                        ParseOne(ASSIGN_ADD);
                    break;
                case '/':
                    ParseOne(DIV);
                    if (Expect('/'))
                    {
                        ParseOne(SL_COMMENT);
                        if (Expect('/'))
                            ParseDocComment();
                        else
                            ParseSlComment();
                    }
                    else if (Expect('*'))
                    {
                        ParseOne(ML_COMMENT);
                        ParseMlComment();
                        break;
                    }
                    else if (Expect('='))
                        ParseOne(ASSIGN_DIV);
                    break;
                case '%':
                    ParseOne(MOD);
                    if (Expect('='))
                        ParseOne(ASSIGN_MOD);
                    break;
                case '^':
                    ParseOne(EXP);
                    if (Expect('='))
                        ParseOne(ASSIGN_EXP);
                    break;
                case '<':
                    ParseOne(LT);
                    if (Expect('<'))
                    {
                        ParseOne(LSHIFT);
                        if (Expect('='))
                            ParseOne(ASSIGN_LSHIFT);
                    }
                    else if (Expect('='))
                        ParseOne(LTE);
                    else if (Expect('>'))
                        ParseOne(NEQ);
                    break;
                case '>':
                    ParseOne(GT);
                    if (Expect(">="))
                    {
                        ParseOne();
                        ParseOne(ASSIGN_RSHIFT);
                    }
                    else if (Expect('='))
                        ParseOne(GTE);
                    break;
                case '~':
                    ParseOne(TILDE);
                    if (Expect('='))
                        ParseOne(ASSIGN_XOR);
                    else if (Expect('"'))
                    {
                        ParseOne(WS);
                        _tokenChannel = HiddenCh;
                        while (!Eof() && !Expect('"'))
                            ParseOne();
                        if (!Eof())
                            ParseOne();
                    }
                    break;
                case '*':
                    ParseOne(MULT);
                    if (_oldComments && StartOfLine(LastToken))
                        ParseSlComment(allowSemicolonContinue: true);
                    else if (Expect('='))
                        ParseOne(ASSIGN_MUL);
                    else if (Expect('*'))
                    {
                        ParseOne(EXP);
                        if (Expect('='))
                            ParseOne(ASSIGN_EXP);
                    }
                    break;
                case '?':
                    ParseOne(QMARK);
                    if (Expect('?'))
                    {
                        ParseOne(QQMARK);
                        if (Expect('='))
                            ParseOne(ASSIGN_QQMARK);
                    }
                    break;
                case '=':
                    ParseOne(EQ);
                    if (Expect('='))
                        ParseOne(EEQ);
                    else if (Expect('>'))
                        ParseOne(UDCSEP);
                    break;
                case '$':
                    switch (La(2))
                    {
                        case '0':
                        case '1':
                        case '2':
                        case '3':
                        case '4':
                        case '5':
                        case '6':
                        case '7':
                        case '8':
                        case '9':
                        case '.':
                            ParseNumber();
                            break;
                        default:
                            ParseOne(SUBSTR);
                            break;
                    }
                    break;
                case '!':
                    ParseOne(NOT);
                    if (Expect('='))
                        ParseOne(NEQ);
                    break;
                case ';':
                    {
                        int semi = ParseSemiColon();
                        if (_t.Channel[semi] == DefaultCh)
                            SetLastToken(semi);
                        return true;
                    }
                case '.':
                    if (InRange(La(2), '0', '9'))
                    {
                        ParseNumber();
                        break;
                    }
                    ParseOne(DOT);
                    if (La(2) == '.' && !_inDotted)
                    {
                        if (ExpectAny('F', 'f', 'N', 'n'))
                            ParseType(FALSE_CONST, 2);
                        else if (ExpectAny('T', 't', 'Y', 'y'))
                            ParseType(TRUE_CONST, 2);
                        else if (Expect('.'))
                            ParseType(ELLIPSIS, 2);
                    }
                    else if (Expect('.'))
                        ParseOne(DOTDOT);
                    else if (Expect(':'))
                        ParseOne(DOTCOLON);
                    else if (La(3) == '.')
                    {
                        if (ExpectLower("or"))
                        {
                            ParseType(LOGIC_OR, 3);
                            _inDotted = false;
                        }
                    }
                    else if (La(4) == '.')
                    {
                        if (ExpectLower("and"))
                        {
                            ParseType(LOGIC_AND, 4);
                            _inDotted = false;
                        }
                        else if (ExpectLower("not"))
                        {
                            ParseType(LOGIC_NOT, 4);
                            _inDotted = false;
                        }
                        else if (ExpectLower("xor"))
                        {
                            ParseType(LOGIC_XOR, 4);
                            _inDotted = false;
                        }
                    }
                    else if (La(5) == '.' && !_inDotted && _dialect == XSharpDialect.FoxPro)
                    {
                        if (ExpectLower("null"))
                        {
                            ParseType(NULL_FOX, 5);
                            _inDotted = false;
                        }
                    }
                    break;
                case '\r':
                case '\n':
                    if (TryParseNewLine())
                        ParseType(NL);
                    break;
                case '\t':
                case ' ':
                    ParseWhitespace();
                    break;
                case 'c':
                case 'C':
                    if (La(2) == '"' || La(2) == '\'')
                        ParseString();
                    else
                        ParseId();
                    break;
                case 'e':
                case 'E':
                    if (La(2) == '"' || ExpectLower("ei\""))
                        ParseString();
                    else
                        ParseId();
                    break;
                case 'i':
                case 'I':
                    if (La(2) == '"' || ExpectLower("ie\""))
                        ParseString();
                    else
                        ParseId();
                    break;
                case '#':
                    ParseOne(NEQ2);
                    ParseSymbol();
                    break;
                case '0':
                case '1':
                case '2':
                case '3':
                case '4':
                case '5':
                case '6':
                case '7':
                case '8':
                case '9':
                    ParseNumber();
                    break;
                case '\'':
                case '"':
                    ParseString();
                    break;
                default:
                    {
                        if ((c1 >= 'a' && c1 <= 'z') || (c1 >= 'A' && c1 <= 'Z') || c1 == '_')
                        {
                            ParseId();
                            break;
                        }
                        var c = c1;
                        if (c == '@')
                            c = La(3);
                        if (c > 0 && IsIdStart((char)c))
                            ParseId();
                    }
                    break;
            }
            if (ParsingFailed())
            {
                if (Eof())
                    ParseType(EOF);
                else
                    ParseOne(UNRECOGNIZED);
            }
            int idx = _t.Add(_tokenType, _tokenChannel, _start, _pos - 1);
            int lastToken = LastToken;
            int type = _tokenType;
            if (FindKeyWord(idx, lastToken))
            {
                type = _t.Type[idx];
            }
            else if (type == SYMBOL_CONST && (StartOfLine(lastToken) || lastToken == UDCSEP))
            {
                if (_kw.TryDirective(_s, _textStart, _pos - _textStart, out var symtype))
                {
                    _t.Type[idx] = symtype;
                    _ppLine = true;
                    _ppDirective = symtype;
                    _t.Flags |= XsPpFlags.Any | DirectiveFlags(symtype);
                }
                else if (_isScript)
                {
                    if (TextEquals("#R"))
                        _t.Type[idx] = SCRIPT_REF;
                    else if (TextEquals("#LOAD"))
                        _t.Type[idx] = SCRIPT_LOAD;
                }
            }
            if (type != EOF)
            {
                if (!_inDotted)
                {
                    if (IsValidIdentifier(idx) && Expect('.'))
                    {
                        int tt = _t.Type[idx];
                        if (tt != SELF && tt != SUPER && tt != FOX_M && tt != THISFORM)
                            _t.Type[idx] = ID;
                        _inDotted = true;
                    }
                    else if (type == ID)
                        _inDotted = true;
                }
                else
                {
                    if (IsValidIdentifier(idx))
                        _t.Type[idx] = ID;
                    else if (type != DOT && type != ID)
                        _inDotted = false;
                }
            }
            if (type == NL)
            {
                if (_begin)
                    _t.Channel[idx] = HiddenCh;
                else
                {
                    _t.Type[idx] = EOS;
                    _begin = true;
                }
            }
            else if (_begin && _t.Channel[idx] == DefaultCh)
                _begin = false;
            else if (!_begin && type == EOF)
            {
                _t.Type[idx] = EOS;
                _begin = true;
            }
            if (_t.Type[idx] == ALIAS)
            {
                if (IsKeyword(lastToken) && lastToken != FIELD && lastToken != MEMVAR && _last >= 0)
                    _t.Type[_last] = ID;
            }
            if (_t.Channel[idx] == DefaultCh)
                SetLastToken(idx);
            if (_ppLine && _t.Channel[idx] == DefaultCh)
            {
                _t.Channel[idx] = PREPROCESSORCHANNEL;
                if (type == NL || type == EOF)
                    _ppLine = false;
            }
            if (_t.Type[idx] == EOF)
            {
                _t.Count--;
                return false;
            }
            return true;
        }

        /// <summary>The text of the current token equals <paramref name="text"/> (<see cref="CaseInsensitiveComparison"/>).</summary>
        private bool TextEquals(string text)
        {
            int length = _pos - _textStart;
            if (length != text.Length)
                return false;
            for (int i = 0; i < length; i++)
            {
                if (CaseInsensitiveComparison.ToLower(_s[_textStart + i]) != CaseInsensitiveComparison.ToLower(text[i]))
                    return false;
            }
            return true;
        }

        /// <summary>The last token is the word STORE and something (a blank) is between it and the current position.</summary>
        private bool IsStoreAndBlank()
        {
            // the stop is not shifted, the start is (as in ParseSymbol)
            int start = _t.Start[_last], stop = _t.Stop[_last];
            if (_s[start] == '\uFEFF')
                start++;            // the first token of the text includes the byte order mark
            return stop < _start + _offSet - 1 && stop - start + 1 == "STORE".Length
                && string.Compare(_s, start, "STORE", 0, "STORE".Length, StringComparison.OrdinalIgnoreCase) == 0;
        }

        private bool IsValidIdentifier(int idx)
        {
            if (_pos - _textStart == 0 || _t.Type[idx] == EOF)
                return false;
            switch (_t.Channel[idx])
            {
                case HiddenCh:
                case XMLDOCCHANNEL:
                case DEFOUTCHANNEL:
                    return false;
                default:
                    char fc = _s[_textStart];
                    return fc == '_' || InRange(fc, 'A', 'Z') || InRange(fc, 'a', 'z');
            }
        }

        private bool FindKeyWord(int idx, int lastToken)
        {
            if (_t.Type[idx] == ID && _t.Channel[idx] == DefaultCh)
            {
                if (_kw.TryKeyword(_s, _textStart, _pos - _textStart, out var kwtype))
                {
                    if (IsPositionalKeyword(kwtype) && (lastToken == COLON || lastToken == DOT))
                    {
                        // no new keywords after a colon or a dot
                    }
                    else
                    {
                        kwtype = FixPositionalKeyword(kwtype, lastToken, _pos - _textStart);
                        _t.Type[idx] = kwtype;
                        if (kwtype == MACRO)
                            _t.Flags |= XsPpFlags.Any | XsPpFlags.Macro;
                        return true;
                    }
                }
            }
            return false;
        }

        private int FixPositionalKeyword(int keyword, int lastToken, int textLength)
        {
            if (IsMemberOperator(lastToken))
                return ID;
            switch (keyword)
            {
                case SELF:
                case SUPER:
                case STATIC:
                case DIM:
                case CONST:
                case AS:
                    return keyword;
                case EXPLICIT:
                case IMPLICIT:
                    if (lastToken != OPERATOR)
                        return ID;
                    break;
                case CATCH:
                case FOREACH:
                case FINALLY:
                case NOP:
                case REPEAT:
                case UNTIL:
                case YIELD:
                case ENDCLASS:
                case ENDSEQUENCE:
                case ENDSCAN:
                case ENDDEFINE:
                case ENDFOR:
                case ENDFUNC:
                case ENDPROC:
                case ENDTRY:
                case ENDWITH:
                case DIMENSION:
                case DECLARE:
                case LPARAMETERS:
                    if (!StartOfLine(lastToken))
                        return ID;
                    break;
                case FUNCTION:
                case PROCEDURE:
                    if (textLength == 4)
                    {
                        if (!StartOfLine(lastToken) && !IsModifier(lastToken)
                            && lastToken != RBRKT && lastToken != END
                            && lastToken != LOCAL && lastToken != DLL)
                            return ID;
                    }
                    break;
                case ENUM:
                    if (!StartOfLine(lastToken) && !IsModifier(lastToken)
                        && lastToken != RBRKT && lastToken != LBRKT && lastToken != END)
                        return ID;
                    break;
                case DEFAULT:
                    if (StartOfLine(lastToken))
                        return ID;
                    break;
                case DEFINE:
                    if (!StartOfLine(lastToken) && !IsModifier(lastToken) && lastToken != END && lastToken != RBRKT)
                        return ID;
                    break;
                case SWITCH:
                    if (!StartOfLine(lastToken) && lastToken != BEGIN && lastToken != DO && lastToken != END)
                        return ID;
                    break;
                case TRY:
                case SCAN:
                    if (!StartOfLine(lastToken) && lastToken != END)
                        return ID;
                    break;
                case IMPLIED:
                    switch (lastToken)
                    {
                        case EOS:
                        case SEMI:
                        case LOCAL:
                        case STATIC:
                        case FOR:
                        case FOREACH:
                        case USING:
                            return IMPLIED;
                    }
                    return ID;
                case NAMESPACE:
                case SCOPE:
                case LOCK:
                    if (lastToken != BEGIN && lastToken != END && !StartOfLine(lastToken))
                        return ID;
                    break;
                case EACH:
                    if (lastToken != FOR)
                        return ID;
                    break;
                case PARAMETERS:
                    if (!_xbaseVars)
                        return ID;
                    if (!StartOfLine(lastToken))
                        return ID;
                    break;
                case CONSTRUCTOR:
                case DESTRUCTOR:
                case EVENT:
                case PROPERTY:
                case INTERFACE:
                case VOSTRUCT:
                case UNION:
                case OPERATOR:
                    if (!StartOfLine(lastToken) && !IsModifier(lastToken) && lastToken != DLL && lastToken != LBRKT && lastToken != RBRKT && lastToken != END)
                        return ID;
                    break;
                case INITONLY:
                case PARTIAL:
                case SEALED:
                case ABSTRACT:
                case FREEZE:
                case FINAL:
                case INTRODUCE:
                case SYNC:
                case DEFERRED:
                case INLINE:
                    if (!StartOfLine(lastToken) && !IsModifier(lastToken) && lastToken != RBRKT)
                        return ID;
                    break;
                case UNSAFE:
                    if (!StartOfLine(lastToken) && !IsModifier(lastToken) && lastToken != RBRKT && lastToken != BEGIN && lastToken != END)
                        return ID;
                    break;
                case FOX_M:
                    return keyword;
            }
            switch (lastToken)
            {
                case CLASS:
                    return _dialect == XSharpDialect.XPP ? keyword : ID;
                case ACCESS:
                case ASSIGN:
                    return _dialect == XSharpDialect.XPP ? keyword : ID;
                case DEFINE:
                    return _dialect == XSharpDialect.FoxPro && keyword == CLASS ? keyword : ID;
                case LOCAL:
                    if (keyword == FUNCTION || keyword == PROCEDURE || keyword == ARRAY || keyword == CLASS)
                        return keyword;
                    return ID;
                case GLOBAL:
                    if (keyword == CONST || keyword == USING)
                        return keyword;
                    return ID;
                case STRUCTURE when keyword == WHERE:
                    return WHERE;
                case METHOD:
                case PROCEDURE:
                case FUNCTION:
                case INTERFACE:
                case STRUCTURE:
                case VOSTRUCT:
                case UNION:
                case DELEGATE:
                case PROPERTY:
                case EVENT:
                case ENUM:
                case MEMBER:
                case DIM:
                case VAR:
                case IMPLIED:
                case FROM:
                case LET:
                case JOIN:
                case INTO:
                    return ID;
                case USING:
                    if (keyword != LOCAL && keyword != VAR && keyword != AWAIT)
                        return ID;
                    break;
                case MEMVAR:
                case PARAMETERS:
                    return ID;
            }
            return keyword;
        }
    }
}
