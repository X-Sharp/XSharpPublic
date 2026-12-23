//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using System.Globalization;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using static LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpLexer;

namespace XSharp.Syntax.InternalSyntax
{
    /// <summary>
    /// The <c>#if</c> evaluation of <c>XSharpPreprocessor.doIfDirective</c> (expansion) and <c>EvaluateTokens</c> /
    /// <c>XSharpPPExpressionEvaluator</c> (parse and value) for a subset of expressions; anything else is not
    /// evaluated and names the route that keeps the file on today's path.
    /// </summary>
    /// <remarks>
    /// The preprocessor's behaviour, reproduced as found (checked against it in NativeConditionalsTests):
    /// <list type="bullet">
    /// <item>A macro token on the <c>#if</c> line keeps the preprocessor channel when it is substituted, so the expression parser
    /// never sees it: <c>#if __DIALECT_VO__</c> is an empty expression (false).</item>
    /// <item>An identifier or keyword that is a define expands to the define's tokens, and a define among them again
    /// (<see cref="Expand"/>); an undefined one is FALSE; one that is a macro name (lexed as an identifier, e.g. <c>__XSHARP3__</c>) makes the preprocessor throw.</item>
    /// <item>Unary <c>-</c> and <c>+</c> only convert to an integer (<c>-1</c> is 1).</item>
    /// <item>An empty expression, an operand missing at the end, a literal after a complete expression and a division by zero
    /// all give false.</item>
    /// <item>Precedence is the parser's: unary +/- binds tightest, then <c>* / %</c>, <c>+ -</c>, the relational operators, the
    /// prefix <c>!</c> / <c>.NOT.</c> (so <c>!A == 1</c> is <c>!(A == 1)</c>), <c>.AND.</c>, <c>.XOR.</c>, <c>.OR.</c>.</item>
    /// <item>Values are logic, integer (int and long; uint / ulong literals are not reproduced) and string; the comparison and
    /// arithmetic rules are those of <c>doCompare</c> / <c>doCalc</c> / <c>doLogical</c>.</item>
    /// </list>
    /// </remarks>
    internal static class XsPpExpression
    {
        // binding powers (higher binds tighter), as the alternatives of the parser's expression rule
        private const int PrecOr = 1, PrecXor = 2, PrecAnd = 3, PrecNot = 4, PrecRelational = 5, PrecAdditive = 6, PrecMultiplicative = 7, PrecUnary = 8;

        private enum Kind : byte { Logic, Integer, Text }

        private readonly struct Value
        {
            internal readonly Kind Kind;
            internal readonly long Integer;
            internal readonly string? Text;

            private Value(Kind kind, long integer, string? text)
            {
                Kind = kind;
                Integer = integer;
                Text = text;
            }

            internal static Value Logic(bool b) => new Value(Kind.Logic, b ? 1 : 0, null);
            internal static Value Int(long i) => new Value(Kind.Integer, i, null);
            internal static Value Str(string s) => new Value(Kind.Text, 0, s);

            internal bool AsLogic => Kind == Kind.Text ? !string.IsNullOrEmpty(Text) : Integer != 0;

            /// <summary>AsInt of the evaluator for logic and integer values.</summary>
            internal long AsInt => Integer;

            /// <summary>The ToString() the evaluator's string comparison uses (bool: "True" / "False").</summary>
            internal string AsString => Kind switch
            {
                Kind.Text => Text!,
                Kind.Logic => Integer != 0 ? bool.TrueString : bool.FalseString,
                _ => Integer.ToString(CultureInfo.CurrentCulture),
            };
        }

        /// <summary>
        /// Evaluates the tokens of an <c>#if</c> line after the white space that follows <c>#if</c> (hidden tokens excluded, as
        /// doIfDirective collects them). True with <paramref name="value"/> when the preprocessor's result is reproduced; false
        /// with the reason otherwise (<see cref="XsLexRoute.AntlrVolatileMacro"/> for a volatile macro,
        /// <see cref="XsLexRoute.AntlrIfExpression"/> for anything else).
        /// </summary>
        internal static bool TryEvaluate(IReadOnlyList<XsPpValue> tokens, XsDefineState state, out bool value, out XsLexRoute unsupported)
        {
            value = false;
            unsupported = XsLexRoute.Native;
            var visible = new List<XsPpValue>(tokens.Count);
            foreach (var token in tokens)
            {
                if ((token.Type == MACRO || token.Type == ID) && XsNativeMacros.IsVolatile(token.Text))
                {
                    unsupported = XsLexRoute.AntlrVolatileMacro;
                    return false;
                }
            }
            foreach (var token in tokens)
            {
                if (IsName(token.Type))
                {
                    if (state.IsDefined(token.Text))
                    {
                        Expand(token.Text, state, visible, new HashSet<string>(state.Comparer));
                    }
                    else if (state.Macros.ContainsKey(token.Text))
                    {
                        // doIfDirective reads the symbol table for a macro name: KeyNotFoundException, the preprocessor fails
                        unsupported = XsLexRoute.AntlrIfExpression;
                        return false;
                    }
                    else
                    {
                        visible.Add(new XsPpValue(FALSE_CONST, token.Text));
                    }
                }
                else if (token.Type != MACRO)
                {
                    // a macro's substitute stays on the preprocessor channel: the parser does not see it
                    visible.Add(token);
                }
            }
            var parser = new Parser(visible);
            if (!parser.Run(out value))
            {
                unsupported = XsLexRoute.AntlrIfExpression;
                return false;
            }
            return true;
        }

        /// <summary>
        /// Adds the value of a define, as <c>XSharpPreprocessor.expandIfDefine</c>: a define in the value is expanded too, except one
        /// that is being expanded (<paramref name="active"/>); any other token stays as it is, also an undefined name.
        /// </summary>
        private static void Expand(string name, XsDefineState state, List<XsPpValue> expanded, HashSet<string> active)
        {
            active.Add(name);
            state.TryGetValue(name, out var value);
            foreach (var token in value)
            {
                if (IsName(token.Type) && state.IsDefined(token.Text) && !active.Contains(token.Text))
                {
                    Expand(token.Text, state, expanded, active);
                }
                else
                {
                    expanded.Add(token);
                }
            }
            active.Remove(name);
        }

        /// <summary>IsIdentifier() || IsKeyword() of the preprocessor's token extensions.</summary>
        internal static bool IsName(int type)
            => type == ID || (type > FIRST_KEYWORD && type < LAST_KEYWORD) || (type > FIRST_NULL && type < LAST_NULL);

        private static bool IsLiteral(int type)
            => type == TRUE_CONST || type == FALSE_CONST || type == INT_CONST || type == HEX_CONST || type == STRING_CONST;

        private sealed class Parser
        {
            private readonly List<XsPpValue> _tokens;
            private int _pos;
            private int _depth;
            private bool _unsupported;
            private bool _missingOperand;
            private bool _divideByZero;

            internal Parser(List<XsPpValue> tokens) => _tokens = tokens;

            /// <summary>False when the expression is not reproduced.</summary>
            internal bool Run(out bool result)
            {
                result = false;
                if (_tokens.Count == 0)
                {
                    // nothing to parse: false
                    return true;
                }
                var ok = ParseExpression(0, out var v);
                if (_unsupported)
                {
                    return false;
                }
                if (!ok)
                {
                    // an operand missing at the end: false
                    return _missingOperand;
                }
                if (_pos < _tokens.Count)
                {
                    // EvaluateTokens: "Unexpected Token" after the expression gives false; only a literal is known not to
                    // continue the expression in the parser's error recovery
                    return IsLiteral(_tokens[_pos].Type);
                }
                result = !_divideByZero && v.AsLogic;
                return true;
            }

            private bool Unsupported()
            {
                _unsupported = true;
                return false;
            }

            private bool ParseExpression(int minPrecedence, out Value result)
            {
                if (!ParseUnary(out result))
                {
                    return false;
                }
                while (_pos < _tokens.Count)
                {
                    int type = _tokens[_pos].Type;
                    int precedence = BinaryPrecedence(type);
                    if (precedence < 0 || precedence < minPrecedence)
                    {
                        break;
                    }
                    if (type == GT && _pos + 1 < _tokens.Count && _tokens[_pos + 1].Type == GT)
                    {
                        // expr > > expr is a shift
                        return Unsupported();
                    }
                    _pos++;
                    if (!ParseExpression(precedence + 1, out var right))
                    {
                        return false;
                    }
                    if (!Apply(type, result, right, out result))
                    {
                        return Unsupported();
                    }
                }
                return true;
            }

            private bool ParseUnary(out Value result)
            {
                result = default;
                if (_pos >= _tokens.Count)
                {
                    if (_depth > 0)
                    {
                        return Unsupported();
                    }
                    _missingOperand = true;
                    return false;
                }
                var token = _tokens[_pos];
                switch (token.Type)
                {
                    case PLUS:
                    case MINUS:
                        _pos++;
                        if (!ParseExpression(PrecUnary, out var operand))
                        {
                            return false;
                        }
                        if (operand.Kind == Kind.Text)
                        {
                            return Unsupported();
                        }
                        // ExitPrefixExpression pushes AsInt() for both
                        result = Value.Int(operand.AsInt);
                        return true;
                    case NOT:
                    case LOGIC_NOT:
                    case FOX_NOT:
                        _pos++;
                        if (!ParseExpression(PrecNot, out operand))
                        {
                            return false;
                        }
                        result = Value.Logic(!operand.AsLogic);
                        return true;
                    case LPAREN:
                        _pos++;
                        _depth++;
                        if (!ParseExpression(0, out result))
                        {
                            return false;
                        }
                        _depth--;
                        if (_pos < _tokens.Count && _tokens[_pos].Type == RPAREN)
                        {
                            _pos++;
                            return true;
                        }
                        return Unsupported();
                    default:
                        if (!TryLiteral(token, out result))
                        {
                            return Unsupported();
                        }
                        _pos++;
                        return true;
                }
            }

            private static int BinaryPrecedence(int type)
            {
                switch (type)
                {
                    case MULT:
                    case DIV:
                    case MOD:
                        return PrecMultiplicative;
                    case PLUS:
                    case MINUS:
                        return PrecAdditive;
                    case LT:
                    case LTE:
                    case GT:
                    case GTE:
                    case EQ:
                    case EEQ:
                    case NEQ:
                    case NEQ2:
                        return PrecRelational;
                    case LOGIC_AND:
                    case AND:
                    case FOX_AND:
                        return PrecAnd;
                    case LOGIC_XOR:
                    case FOX_XOR:
                        return PrecXor;
                    case LOGIC_OR:
                    case OR:
                    case FOX_OR:
                        return PrecOr;
                    default:
                        return -1;
                }
            }

            /// <summary>ExitBinaryExpression: doCompare, doCalc and doLogical for the values of the subset; false: not reproduced.</summary>
            private bool Apply(int op, Value lhs, Value rhs, out Value result)
            {
                result = default;
                switch (op)
                {
                    case LT:
                    case LTE:
                    case GT:
                    case GTE:
                    case EQ:
                    case EEQ:
                    case NEQ:
                    case NEQ2:
                        result = Compare(op, lhs, rhs);
                        return true;
                    case LOGIC_AND:
                    case AND:
                    case FOX_AND:
                        result = Value.Logic(lhs.AsLogic && rhs.AsLogic);
                        return true;
                    case LOGIC_XOR:
                    case FOX_XOR:
                        result = Value.Logic(lhs.AsLogic ^ rhs.AsLogic);
                        return true;
                    case LOGIC_OR:
                    case OR:
                    case FOX_OR:
                        result = Value.Logic(lhs.AsLogic || rhs.AsLogic);
                        return true;
                    default:
                        return Calc(op, lhs, rhs, out result);
                }
            }

            private static Value Compare(int op, Value lhs, Value rhs)
            {
                if (lhs.Kind == Kind.Text || rhs.Kind == Kind.Text)
                {
                    int c = string.CompareOrdinal(lhs.AsString, rhs.AsString);
                    switch (op)
                    {
                        case GT: return Value.Logic(c > 0);
                        case GTE: return Value.Logic(c >= 0);
                        case LT: return Value.Logic(c < 0);
                        case LTE: return Value.Logic(c <= 0);
                        case EEQ: return Value.Logic(c == 0);
                        case NEQ:
                        case NEQ2: return Value.Logic(c != 0);
                        default: return Value.Logic(false);    // = on strings: not handled, false
                    }
                }
                if (lhs.Kind == Kind.Integer || rhs.Kind == Kind.Integer)
                {
                    long l = lhs.AsInt, r = rhs.AsInt;
                    switch (op)
                    {
                        case GT: return Value.Logic(l > r);
                        case GTE: return Value.Logic(l >= r);
                        case LT: return Value.Logic(l < r);
                        case LTE: return Value.Logic(l <= r);
                        case EEQ:
                        case EQ: return Value.Logic(l == r);
                        default: return Value.Logic(l != r);   // NEQ, NEQ2
                    }
                }
                bool bl = lhs.AsLogic, br = rhs.AsLogic;
                switch (op)
                {
                    case EEQ:
                    case EQ: return Value.Logic(bl == br);
                    case NEQ:
                    case NEQ2: return Value.Logic(bl != br);
                    default: return Value.Logic(false);        // < > on logic values: not handled, false
                }
            }

            private bool Calc(int op, Value lhs, Value rhs, out Value result)
            {
                result = default;
                if (lhs.Kind == Kind.Text || rhs.Kind == Kind.Text)
                {
                    return false;
                }
                if (lhs.Kind == Kind.Logic && rhs.Kind == Kind.Logic)
                {
                    // doCalc: not handled, pushes the integer 0
                    result = Value.Int(0);
                    return true;
                }
                long l = lhs.AsInt, r = rhs.AsInt;
                try
                {
                    switch (op)
                    {
                        case PLUS:
                            result = Value.Int(checked(l + r));
                            return true;
                        case MINUS:
                            result = Value.Int(checked(l - r));
                            return true;
                        case MULT:
                            result = Value.Int(checked(l * r));
                            return true;
                        case DIV:
                        case MOD:
                            if (r == 0)
                            {
                                // DivideByZeroException: EvaluateTokens catches it, the result is false
                                _divideByZero = true;
                                result = Value.Int(0);
                                return true;
                            }
                            result = Value.Int(op == DIV ? checked(l / r) : l % r);
                            return true;
                        default:
                            return false;
                    }
                }
                catch (OverflowException)
                {
                    return false;
                }
            }

            /// <summary>TokenExtensions.GetValue for the literals of the subset; false for any other token or value type.</summary>
            private static bool TryLiteral(XsPpValue token, out Value value)
            {
                value = default;
                var text = token.Text;
                switch (token.Type)
                {
                    case TRUE_CONST:
                        value = Value.Logic(true);
                        return true;
                    case FALSE_CONST:
                        value = Value.Logic(false);
                        return true;
                    case STRING_CONST:
                        value = Value.Str(text.Length >= 1 ? text.Substring(1, text.Length > 2 ? text.Length - 2 : 0) : "");
                        return true;
                    case INT_CONST:
                        return TryInt(text, out value);
                    case HEX_CONST:
                        return TryHex(text, out value);
                    default:
                        return false;
                }
            }

            private static bool TryInt(string text, out Value value)
            {
                value = default;
                if (text.Length == 0)
                {
                    return false;
                }
                char last = text[text.Length - 1];
                if (last == 'U' || last == 'u')
                {
                    // uint / ulong: the evaluator treats them as neither integer nor logic
                    return false;
                }
                bool longSuffix = last == 'L' || last == 'l';
                var digits = longSuffix ? text.Substring(0, text.Length - 1) : text;
                if (!AllDigits(digits))
                {
                    return false;
                }
                if (longSuffix)
                {
                    // long.Parse; an overflow gives 0
                    value = Value.Int(long.TryParse(digits, NumberStyles.None, CultureInfo.InvariantCulture, out var l) ? l : 0);
                    return true;
                }
                if (!ulong.TryParse(digits, NumberStyles.None, CultureInfo.InvariantCulture, out var un))
                {
                    // OverflowException: 0
                    value = Value.Int(0);
                    return true;
                }
                if (un > long.MaxValue || (un > int.MaxValue && un <= uint.MaxValue))
                {
                    // ulong or uint
                    return false;
                }
                value = Value.Int((long)un);
                return true;
            }

            private static bool TryHex(string text, out Value value)
            {
                value = default;
                if (text.Length < 2)
                {
                    return false;
                }
                char last = text[text.Length - 1];
                bool longSuffix = last == 'L' || last == 'l';
                if (last == 'U' || last == 'u')
                {
                    return false;
                }
                int end = longSuffix ? text.Length - 1 : text.Length;
                long r = 0;
                for (int i = 2; i < end; i++)
                {
                    int digit = HexDigit(text[i]);
                    if (digit < 0)
                    {
                        return false;
                    }
                    r = unchecked((r << 4) | (long)digit);
                }
                if (longSuffix)
                {
                    value = Value.Int(text.Length > 8 + 3 ? r : unchecked((int)r));
                    return true;
                }
                if (r < 0 || (r > int.MaxValue && r <= uint.MaxValue))
                {
                    // ulong or uint
                    return false;
                }
                value = Value.Int(r);
                return true;
            }

            private static int HexDigit(char c)
            {
                if (c >= '0' && c <= '9')
                {
                    return c - '0';
                }
                char u = char.ToUpperInvariant(c);
                return u >= 'A' && u <= 'F' ? u - 'A' + 10 : -1;
            }

            private static bool AllDigits(string text)
            {
                if (text.Length == 0)
                {
                    return false;
                }
                foreach (var c in text)
                {
                    if (c < '0' || c > '9')
                    {
                        return false;
                    }
                }
                return true;
            }
        }
    }
}
