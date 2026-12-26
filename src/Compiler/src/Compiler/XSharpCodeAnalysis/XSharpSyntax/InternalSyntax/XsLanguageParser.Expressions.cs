//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using Microsoft.CodeAnalysis.CSharp;
using Microsoft.CodeAnalysis.Syntax.InternalSyntax;

namespace XSharp.Syntax.InternalSyntax
{
    // Expressions: precedence climbing over the alternatives of the XSharp.g4 'expression' rule
    // (src/Compiler/src/Compiler/XSharpCodeAnalysis/Parser/XSharp.g4, lines 879..927, primary at 931..967).
    // In ANTLR the order of the alternatives is the precedence: earlier binds tighter. A prefix alternative parses its
    // operand at its own level, so "-a ^ 2" is "(-a) ^ 2" and "!a == b" is "!(a == b)", exactly as the ANTLR parser does.
    internal sealed partial class XsLanguageParser
    {
        /// <summary>Binding strength of binary and prefix operators; higher binds tighter. The comments give the .g4 line.</summary>
        private enum Precedence
        {
            None = 0,
            Assignment = 1,         // XSharp.g4 920: <assoc=right> expr (:= += -= ^= *= /= %= &= |= <<= >>= ~= ??=) expr
            Range = 2,              // XSharp.g4 919: expr .. expr      (918, prefix '..', is not supported)
            Coalesce = 3,           // XSharp.g4 917: expr (DEFAULT | ??) expr
            LogicalOr = 4,          // XSharp.g4 916: expr (.OR. | || | FOX_OR) expr
            LogicalXor = 5,         // XSharp.g4 915: expr (.XOR. | FOX_XOR) expr
            LogicalAnd = 6,         // XSharp.g4 914: expr (.AND. | && | FOX_AND) expr
            LogicalNot = 7,         // XSharp.g4 913: (.NOT. | ! | FOX_NOT) expr        (prefix)
            BitwiseOr = 8,          // XSharp.g4 912: expr | expr
            BitwiseXor = 9,         // XSharp.g4 911: expr ~ expr
            BitwiseAnd = 10,        // XSharp.g4 910: expr & expr
            Relational = 11,        // XSharp.g4 908: expr (< <= > >= = == $ <> # !=) expr
            ShiftRight = 12,        // XSharp.g4 907: expr > > expr     (two adjacent GT tokens)
            ShiftLeft = 13,         // XSharp.g4 906: expr << expr
            Additive = 14,          // XSharp.g4 905: expr (+ | -) expr
            Multiplicative = 15,    // XSharp.g4 904: expr (* | / | %) expr
            Exponent = 16,          // XSharp.g4 903: expr ^ expr
            TypeCheck = 17,         // XSharp.g4 900..902: expr IS type, expr ASTYPE type
            Unary = 18,             // XSharp.g4 899: (+ | - | ~ | @ | ++ | -- | ^) expr  (prefix)
            Await = 19,             // XSharp.g4 896: AWAIT expr  (prefix, IsAwaitOperatorAt)
            // Tighter than all of these and handled in ParsePostfixExpression:
            //   XSharp.g4 895 expr ++/--, 890 expr[...], 888 expr(...), 879 expr.name / expr:name
        }

        /// <summary>Parses one expression (any precedence, including assignment).</summary>
        public ExpressionSyntax ParseExpression() => ParseSubExpression(Precedence.Assignment);

        /// <summary>One expression or operand of at least <paramref name="minPrecedence"/>; takes <paramref name="levels"/> nesting levels (<see cref="MaxNestingDepth"/>).</summary>
        private ExpressionSyntax ParseSubExpression(Precedence minPrecedence, int levels = ExpressionLevels)
        {
            EnsureStack();
            EnterLevel(levels);
            try
            {
                return ParseSubExpressionCore(minPrecedence);
            }
            finally
            {
                LeaveLevel(levels);
            }
        }

        /// <summary>Runs <paramref name="parse"/> with <paramref name="levels"/> more nesting levels (<see cref="MaxNestingDepth"/>).</summary>
        private ExpressionSyntax Nested(int levels, System.Func<XsLanguageParser, ExpressionSyntax> parse)
        {
            EnterLevel(levels);
            try
            {
                return parse(this);
            }
            finally
            {
                LeaveLevel(levels);
            }
        }

        /// <summary>
        /// A codeblock, lambda or anonymous method with its nesting levels: <see cref="ArgumentLambdaLevels"/> more inside the arguments of
        /// a call (<see cref="_inArguments"/>).
        /// </summary>
        private ExpressionSyntax NestedLambda(System.Func<XsLanguageParser, ExpressionSyntax> parse)
        {
            bool outer = _inArguments;
            _inArguments = false;
            var lambda = Nested(outer ? LambdaLevels + ArgumentLambdaLevels : LambdaLevels, parse);
            _inArguments = outer;       // not in a finally: NestingTooDeepException restores it (ParserState)
            return lambda;
        }

        /// <summary>
        /// The cursor is inside the arguments of a call or constructor call and not inside a codeblock or lambda in them: the binder
        /// binds such a lambda while it resolves the call, which takes much more stack for each nest than a lambda of a known type.
        /// </summary>
        private bool _inArguments;

        private ExpressionSyntax ParseSubExpressionCore(Precedence minPrecedence)
        {
            ExpressionSyntax left;
            var kind = CurrentKind;
            var prefix = GetPrefixPrecedence(kind);
            if (kind == XsSyntaxKind.AWAIT && IsAwaitOperatorAt(0))
            {
                left = ParseAwaitExpression();
            }
            else if (prefix != Precedence.None && !IsFoxNotNameAt(0))
            {
                // the operand is parsed at the level of the prefix alternative (899 or 913), independent of minPrecedence
                var op = EatToken();
                var operand = ParseSubExpression(prefix);
                left = XsSyntaxFactory.UnaryExpression(op, operand);
            }
            else
            {
                left = ParseTerm();
            }
            return ParseBinaryTail(left, minPrecedence);
        }

        /// <summary>
        /// The binary, assignment and IS / ASTYPE operators of precedence <paramref name="minPrecedence"/> or tighter that continue
        /// <paramref name="left"/> (the loop of <see cref="ParseSubExpression"/>); <paramref name="left"/> when none follows.
        /// </summary>
        private ExpressionSyntax ParseBinaryTail(ExpressionSyntax left, Precedence minPrecedence)
        {
            while (true)
            {
                var precedence = GetBinaryPrecedence();
                if (precedence == Precedence.None || precedence < minPrecedence)
                {
                    break;
                }
                var op = EatBinaryOperator(precedence);
                if (precedence == Precedence.Assignment)
                {
                    // XSharp.g4 920: right associative
                    var right = ParseSubExpression(Precedence.Assignment);
                    left = XsSyntaxFactory.AssignmentExpression(left, op, right);
                }
                else if (precedence == Precedence.TypeCheck)
                {
                    // XSharp.g4 900..902: the right side is a type (or NULL)
                    left = op.Kind == XsSyntaxKind.ASTYPE ? XsSyntaxFactory.AsTypeExpression(left, op, ParseType()) : ParseIsPattern(left, op);
                }
                else
                {
                    // all other binary alternatives are left associative
                    var right = ParseSubExpression(precedence + 1, OperandLevels);
                    left = XsSyntaxFactory.BinaryExpression(left, op, right);
                }
            }
            return left;
        }

        /// <summary>
        /// XSharp.g4 expression #typeCheckExpression (900, 901): expr IS [NOT] NULL | expr IS [NOT] datatype [VAR varidentifier],
        /// after the IS (<paramref name="isKeyword"/>). NOT is the FOX_NOT token, which the lexer gives NOT in every dialect (.NOT.
        /// stays the prefix operator). VAR after the type is always the designation keyword (no expression continues with it); a
        /// missing name behind it is a missing identifier.
        /// </summary>
        private IsPatternExpressionSyntax ParseIsPattern(ExpressionSyntax left, XsGreenToken isKeyword)
        {
            var notKeyword = TryEatToken(XsSyntaxKind.FOX_NOT);
            if (CurrentKind == XsSyntaxKind.NULL)
            {
                return XsSyntaxFactory.IsPatternExpression(left, isKeyword, notKeyword, null, EatToken(), null, null);
            }
            var type = ParseType();
            XsGreenToken? varKeyword = null;
            XsGreenToken? designation = null;
            if (CurrentKind == XsSyntaxKind.VAR)
            {
                varKeyword = EatToken();
                designation = EatIdentifier();
            }
            return XsSyntaxFactory.IsPatternExpression(left, isKeyword, notKeyword, type, null, varKeyword, designation);
        }

        /// <summary>
        /// The AWAIT at <paramref name="offset"/> is the operator of XSharp.g4 #awaitExpression (AWAIT expr), not the name 'await' (a
        /// soft keyword). It is the operator when the token behind it starts the operand, as ANTLR prefers the operator wherever both
        /// readings parse:
        /// <list type="bullet">
        /// <item>'(' and '{' (AWAIT(t), AWAIT {=> 1});</item>
        /// <item>':', '.' and '::' in front of a member name: the implicit member of a WITH or of SELF (AWAIT :Run(), AWAIT .Run(); the
        /// lexer makes the AWAIT of await.Run() a name);</item>
        /// <item>a prefix operator in front of an operand (AWAIT -1, AWAIT ++n; await++ alone is a name);</item>
        /// <item>'&amp;' in front of a macro (AWAIT &amp;c) and '&lt;' in front of a typed literal array (AWAIT &lt;INT&gt;{1});</item>
        /// <item>any other expression start that cannot follow an operand (<see cref="CanFollowOperand"/>), with
        /// the soft-keyword rule of a cast operand (<see cref="IsCastOperandAt"/>: AWAIT nInt + 1 awaits nInt, a FOR's TO and a query
        /// clause keyword are never the operand).</item>
        /// </list>
        /// Every other token keeps AWAIT a name: := and the other assignments, the binary operators, '[', '->' and the end of the
        /// expression (await := 1, await[1], x := await).
        /// </summary>
        private bool IsAwaitOperatorAt(int offset)
        {
            EnsureStack();
            var next = PeekKind(offset + 1);
            var second = PeekKind(offset + 2);
            switch (next)
            {
                case XsSyntaxKind.LPAREN:
                case XsSyntaxKind.LCURLY:
                    return true;
                case XsSyntaxKind.COLON:
                case XsSyntaxKind.DOT:
                    return IsIdentifierLike(second) || IsTypeKeyword(second) || second == XsSyntaxKind.AMP;     // await:(c) is a name
                case XsSyntaxKind.AMP:
                    return IsIdentifierLike(second) || IsTypeKeyword(second) || second == XsSyntaxKind.LPAREN;
                case XsSyntaxKind.PLUS:
                case XsSyntaxKind.MINUS:
                case XsSyntaxKind.TILDE:
                case XsSyntaxKind.EXP:
                    return CanStartExpression(second);
                case XsSyntaxKind.LT:
                    return IsTypedLiteralArrayAt(offset + 1);
            }
            // AWAIT AWAIT x: the look-ahead recurses once per AWAIT (IsCastOperandAt), nesting levels for each (MaxNestingDepth)
            EnterLevel(ExpressionLevels);
            try
            {
                return next is XsSyntaxKind.INC or XsSyntaxKind.DEC ? IsCastOperandAt(offset + 2)
                    : !CanFollowOperandHere(next) && IsCastOperandAt(offset + 1);
            }
            finally
            {
                LeaveLevel(ExpressionLevels);
            }
        }

        /// <summary>
        /// XSharp.g4 expression #awaitExpression (896): AWAIT expr, the caller checked <see cref="IsAwaitOperatorAt"/>. The operand is
        /// parsed at the level of the alternative, like a prefix operator: postfix ++/-- (895), member accesses and calls belong to it,
        /// a binary operator, IS and ASTYPE apply to the await (AWAIT t + 1, AWAIT t IS INT), as ANTLR reads them (probes a05..a16).
        /// </summary>
        private AwaitExpressionSyntax ParseAwaitExpression()
        {
            // XSharp.g4: expression #awaitExpression
            CheckSuspendLevels();
            var awaitKeyword = EatToken();
            return XsSyntaxFactory.AwaitExpression(awaitKeyword, ParseSubExpression(Precedence.Await));
        }

        /// <summary>
        /// FoxPro (R682): the NOT at <paramref name="offset"/> is a name (XSharp.g4 keywordsoft FOX_NOT), not the prefix
        /// operator, because no operand follows it (<c>not := a</c>, <c>RETURN a and not not</c>). FoxPro only: the token is NOT in every
        /// dialect, and the other dialects keep it the operator.
        /// </summary>
        private bool IsFoxNotNameAt(int offset)
            => _options.Dialect == XSharpDialect.FoxPro && PeekKind(offset) == XsSyntaxKind.FOX_NOT && !CanStartExpression(PeekKind(offset + 1));

        private static Precedence GetPrefixPrecedence(XsSyntaxKind kind)
        {
            switch (kind)
            {
                // XSharp.g4 899
                case XsSyntaxKind.PLUS:
                case XsSyntaxKind.MINUS:
                case XsSyntaxKind.TILDE:
                case XsSyntaxKind.ADDROF:
                case XsSyntaxKind.INC:
                case XsSyntaxKind.DEC:
                case XsSyntaxKind.EXP:
                    return Precedence.Unary;
                // XSharp.g4 913
                case XsSyntaxKind.LOGIC_NOT:
                case XsSyntaxKind.NOT:
                case XsSyntaxKind.FOX_NOT:
                    return Precedence.LogicalNot;
                default:
                    return Precedence.None;
            }
        }

        private Precedence GetBinaryPrecedence()
        {
            switch (CurrentKind)
            {
                case XsSyntaxKind.IS:
                case XsSyntaxKind.ASTYPE:
                    return Precedence.TypeCheck;
                case XsSyntaxKind.EXP:
                    return Precedence.Exponent;
                case XsSyntaxKind.MULT:
                case XsSyntaxKind.DIV:
                case XsSyntaxKind.MOD:
                    return Precedence.Multiplicative;
                case XsSyntaxKind.PLUS:
                case XsSyntaxKind.MINUS:
                    return Precedence.Additive;
                case XsSyntaxKind.LSHIFT:
                    return Precedence.ShiftLeft;
                case XsSyntaxKind.GT:
                    return IsShiftRight() ? Precedence.ShiftRight : Precedence.Relational;
                case XsSyntaxKind.LT:
                case XsSyntaxKind.LTE:
                case XsSyntaxKind.GTE:
                case XsSyntaxKind.EQ:
                case XsSyntaxKind.EEQ:
                case XsSyntaxKind.SUBSTR:
                case XsSyntaxKind.NEQ:
                case XsSyntaxKind.NEQ2:
                    return Precedence.Relational;
                case XsSyntaxKind.AMP:
                    return Precedence.BitwiseAnd;
                case XsSyntaxKind.TILDE:
                    return Precedence.BitwiseXor;
                case XsSyntaxKind.PIPE:
                    return Precedence.BitwiseOr;
                case XsSyntaxKind.LOGIC_AND:
                case XsSyntaxKind.AND:
                case XsSyntaxKind.FOX_AND:
                    return Precedence.LogicalAnd;
                case XsSyntaxKind.LOGIC_XOR:
                case XsSyntaxKind.FOX_XOR:
                    return Precedence.LogicalXor;
                case XsSyntaxKind.LOGIC_OR:
                case XsSyntaxKind.OR:
                case XsSyntaxKind.FOX_OR:
                    return Precedence.LogicalOr;
                case XsSyntaxKind.DEFAULT:
                case XsSyntaxKind.QQMARK:
                    return Precedence.Coalesce;
                case XsSyntaxKind.DOTDOT:
                    return Precedence.Range;
                case XsSyntaxKind.ASSIGN_OP:
                case XsSyntaxKind.ASSIGN_ADD:
                case XsSyntaxKind.ASSIGN_SUB:
                case XsSyntaxKind.ASSIGN_EXP:
                case XsSyntaxKind.ASSIGN_MUL:
                case XsSyntaxKind.ASSIGN_DIV:
                case XsSyntaxKind.ASSIGN_MOD:
                case XsSyntaxKind.ASSIGN_BITAND:
                case XsSyntaxKind.ASSIGN_BITOR:
                case XsSyntaxKind.ASSIGN_LSHIFT:
                case XsSyntaxKind.ASSIGN_RSHIFT:
                case XsSyntaxKind.ASSIGN_XOR:
                case XsSyntaxKind.ASSIGN_QQMARK:
                    return Precedence.Assignment;
                default:
                    return Precedence.None;
            }
        }

        /// <summary>XSharp.g4 907: '>' '>' with nothing in between is a right shift.</summary>
        private bool IsShiftRight()
        {
            var first = CurrentToken;
            var second = PeekToken(1);
            return second.Kind == XsSyntaxKind.GT && first.TrailingTrivia == null && second.LeadingTrivia == null;
        }

        /// <summary>Consumes a binary operator; the two GT tokens of a right shift become one RSHIFT token.</summary>
        private XsGreenToken EatBinaryOperator(Precedence precedence)
        {
            if (precedence != Precedence.ShiftRight)
            {
                return EatToken();
            }
            var first = EatToken();
            var second = EatToken();
            return new XsGreenToken(XsSyntaxKind.RSHIFT, first.Text + second.Text, first.LeadingTrivia, second.TrailingTrivia);
        }

        /// <summary>A primary expression followed by its postfix operators (member access, calls, indexes, ++/--, ->).</summary>
        private ExpressionSyntax ParseTerm() => ParsePostfixExpression(ParsePrimaryExpression());

        /// <summary>XSharp.g4 931..967 (primary). Returns a missing name without consuming anything when no primary starts here.</summary>
        private ExpressionSyntax ParsePrimaryExpression()
        {
            EnsureStack();
            var kind = CurrentKind;
            if (IsParserLiteralAt(0))
            {
                return ParseParserLiteral();                                                // 935 parserLiteralExpression
            }
            if (IsLiteral(kind) || kind == XsSyntaxKind.MACRO)
            {
                // 934 literalValue; MACRO is a pseudo constant (__ENTITY__, __FUNCTION__, __LINE__, ...) that the
                // preprocessor replaces by a literal; without the preprocessor (Ide mode) it is still in the token stream
                return XsSyntaxFactory.LiteralExpression(EatToken());
            }
            if (kind == XsSyntaxKind.FROM && IsQueryStartAt(0))
            {
                return ParseQueryExpression();                                              // XSharp.g4: primary #queryExpression
            }
            if (kind == XsSyntaxKind.STACKALLOC && IsStackAllocOperandAt(1))
            {
                // XSharp.g4: expression #stackAllocExpression (897), the operand at the level of its alternative, like a prefix operator
                var stackAllocKeyword = EatToken();
                return XsSyntaxFactory.StackAllocExpression(stackAllocKeyword, ParseSubExpression(Precedence.Unary));
            }
            if (kind == XsSyntaxKind.TUPLE && IsTupleExpressionAt(0))
            {
                return ParseTupleExpression();                                              // XSharp.g4: primary #tupleExpression
            }
            if (kind == XsSyntaxKind.FOX_CAST && IsFoxCastAt(0))
            {
                return ParseFoxCast();                                                      // XSharp.g4: primary #foxCastExpression
            }
            if (kind is XsSyntaxKind.DELEGATE or XsSyntaxKind.ASYNC && IsAnonymousMethodAt(0))
            {
                return NestedLambda(static p => p.ParseAnonymousMethod());    // XSharp.g4: primary #codeblockExpression (anonymousMethodExpression)
            }
            if (kind == XsSyntaxKind.ARRAY && PeekKind(1) == XsSyntaxKind.OF && IsArrayCreationAt(0))
            {
                // XSharp.g4: primary #ctorCall with datatype #arrayOfType: ARRAY OF INT {5} [initializer]
                return ParseObjectCreation(ParseType());
            }
            if (IsIdentifierAt(0) && PeekKind(1) == XsSyntaxKind.COLONCOLON)
            {
                // XSharp.g4: primary #typeExpression with aliasedName #globalQualifiedName / #aliasQualifiedName: GLOBAL::Name,
                // alias::Name. GLOBAL is the alias here, never the GLOBAL entity (IsEntityKeywordAt wants a name
                // behind it). The dots behind it are member accesses (GLOBAL::System.Console.WriteLine()).
                var alias = EatToken();
                var colonColon = EatToken();
                return XsSyntaxFactory.AliasQualifiedName(alias, colonColon, ParseSimpleNameInExpression());
            }
            if (IsIdentifierLike(kind) && PeekKind(1) == XsSyntaxKind.LT)
            {
                var identifier = EatToken();
                if (IsAtGenericArgumentsInExpression())
                {
                    return XsSyntaxFactory.GenericName(identifier, ParseTypeArgumentList());   // 950 simpleName with genericArgumentList
                }
                return XsSyntaxFactory.NameExpression(identifier);
            }
            if (IsIdentifierLike(kind) || IsTypeKeyword(kind) || IsFoxNotNameAt(0))
            {
                return XsSyntaxFactory.NameExpression(EatToken());                       // 950 simpleName, 958/959 type names
            }
            switch (kind)
            {
                case XsSyntaxKind.SELF:                                                     // 931
                case XsSyntaxKind.SUPER:                                                    // 932
                case XsSyntaxKind.IIF:                                                      // 960 iif: IIF(...) is parsed as an invocation
                case XsSyntaxKind.IF:
                case XsSyntaxKind.TYPEOF:                                                   // 947 typeof(type)
                case XsSyntaxKind.SIZEOF:                                                   // 948 sizeof(type)
                case XsSyntaxKind.CASTCLASS:                                                // 955 __CastClass(type, expr)
                case XsSyntaxKind.BIT_AND:                                                  // 961 _AND(...), _OR(...), _XOR(...), _NOT(...)
                case XsSyntaxKind.BIT_OR:
                case XsSyntaxKind.BIT_XOR:
                case XsSyntaxKind.BIT_NOT:
                    return XsSyntaxFactory.NameExpression(EatToken());
                case XsSyntaxKind.CAST when PeekKind(1) == XsSyntaxKind.COMMA:              // 953 nativetype(_CAST, expr)
                    return XsSyntaxFactory.NameExpression(EatToken());
                case XsSyntaxKind.LPAREN:
                    if (TryParseCast() is { } cast)
                    {
                        return cast;                                                        // 894 typeCast
                    }
                    return ParseParenthesizedExpression();                                  // 966 parenExpression
                case XsSyntaxKind.LCURLY:
                    if (PeekKind(1) is XsSyntaxKind.PIPE or XsSyntaxKind.OR)
                    {
                        return NestedLambda(static p => p.ParseCodeblock());    // 939 codeblock (alternatives 1, 2)
                    }
                    if (ScanLambdaHead(0, out _))
                    {
                        return NestedLambda(static p => p.ParseLambda());    // 939 codeblock alternative 3 (also a block lambda)
                    }
                    return Nested(LiteralArrayLevels, static p => p.ParseLiteralArray());    // 936 literalArray
                case XsSyntaxKind.LT when IsTypedLiteralArrayAt(0):                         // 936 literalArray with LT datatype GT
                    return Nested(LiteralArrayLevels, static p => p.ParseLiteralArray());
                case XsSyntaxKind.CLASS when PeekKind(1) == XsSyntaxKind.LCURLY:            // 937 #anonTypeExpression: CLASS { ... }
                    return ParseAnonymousType();
                case XsSyntaxKind.AMP:                                                      // 964 / 965 macro: &(expr), &name
                    return ParseMacro();
                case XsSyntaxKind.COLON:                                                    // 880 #accessMember, second alternative: :Name / .Name / ::Name
                case XsSyntaxKind.DOT:                                                      // without an expression in front (the WITH expression's member,
                case XsSyntaxKind.COLONCOLON:                                               // ::Name the XPP / Harbour SELF member); 885 #accessMemberLate,
                    {                                                                       // second alternative: .&Name, :&Name, ::&Name
                        var op = EatToken();
                        return XsSyntaxFactory.ImplicitMemberAccessExpression(op, ParseMemberName());
                    }
                default:
                    return CreateMissingName();
            }
        }

        private static NameExpressionSyntax CreateMissingName() => XsSyntaxFactory.NameExpression(XsGreenToken.Missing(XsSyntaxKind.ID));

        /// <summary>
        /// Greater than 0 while the clauses of a query are parsed at the current bracket level (<see cref="ParseQueryExpression"/>): the
        /// query clause keywords end a clause expression there (<see cref="IsCastOperandAt"/>, <see cref="CanFollowOperandHere"/>). Inside
        /// parentheses, brackets, argument lists, literal arrays, tuples, object and collection initializers, anonymous types and
        /// codeblock or lambda bodies no clause can end, so each of them starts a new context (<see cref="EnterBracketContext"/>):
        /// Foo((T) select), { y =&gt; (T) where }, CLASS { A := (INT) select } are casts as outside a query.
        /// </summary>
        private int _queryDepth;

        /// <summary>
        /// Greater than 0 while the start, final and step values of a FOR header are parsed at the current bracket level
        /// (<see cref="ParseFor"/>): TO, UPTO, DOWNTO and STEP can stand behind an operand there (<see cref="CanFollowOperandHere"/>,
        /// FOR VAR i := (INT) record TO 10). Reset inside brackets as <see cref="_queryDepth"/>.
        /// </summary>
        private int _forHeaderDepth;

        /// <summary>
        /// Starts a bracket context: inside a bracket pair no query clause and no FOR header clause ends an expression
        /// (<see cref="_queryDepth"/>, <see cref="_forHeaderDepth"/>). Returns the outer context for <see cref="LeaveBracketContext"/>.
        /// </summary>
        private (int QueryDepth, int ForHeaderDepth) EnterBracketContext()
        {
            var outer = (_queryDepth, _forHeaderDepth);
            _queryDepth = 0;
            _forHeaderDepth = 0;
            return outer;
        }

        /// <summary>Restores the context <see cref="EnterBracketContext"/> returned (the parser never throws, so no try/finally is needed).</summary>
        private void LeaveBracketContext((int QueryDepth, int ForHeaderDepth) outer)
        {
            _queryDepth = outer.QueryDepth;
            _forHeaderDepth = outer.ForHeaderDepth;
        }

        /// <summary>
        /// The FROM at <paramref name="offset"/> starts a query (XSharp.g4 primary #queryExpression, fromClause: FROM identifier
        /// [AS typeName] IN expression): an identifier follows, then IN or AS with a type name and IN. Any other FROM is a name
        /// (keywordsoft: from := 1, Foo(from), from:Foo()). Speculative, nothing is consumed.
        /// </summary>
        private bool IsQueryStartAt(int offset)
        {
            if (PeekKind(offset) != XsSyntaxKind.FROM || !IsIdentifierLike(PeekKind(offset + 1)))
            {
                return false;
            }
            int i = offset + 2;
            if (PeekKind(i) == XsSyntaxKind.AS)
            {
                i++;
                if (!ScanTypeName(ref i))
                {
                    return false;
                }
            }
            return PeekKind(i) == XsSyntaxKind.IN;
        }

        /// <summary>
        /// The keywords that start or continue a query clause (XSharp.g4 queryBodyClause, ordering, selectOrGroupclause, joinIntoClause,
        /// queryContinuation). ON, EQUALS and BY are never a cast operand anyway (<see cref="IsCastOperandAt"/>).
        /// </summary>
        private static bool IsQueryClauseKeyword(XsSyntaxKind kind)
            => kind is XsSyntaxKind.FROM or XsSyntaxKind.LET or XsSyntaxKind.WHERE or XsSyntaxKind.JOIN or XsSyntaxKind.ORDERBY
                or XsSyntaxKind.SELECT or XsSyntaxKind.GROUP or XsSyntaxKind.INTO or XsSyntaxKind.ASCENDING or XsSyntaxKind.DESCENDING;

        /// <summary>
        /// XSharp.g4 1181 linqQuery: fromClause queryBody, the primary #queryExpression; the caller checked <see cref="IsQueryStartAt"/>.
        /// The clause expressions are full expressions; a query clause keyword behind one ends it (it is no operator, and never the
        /// operand of a cast, <see cref="_queryDepth"/>). Resync: none, a missing part is a missing token or name.
        /// </summary>
        private QueryExpressionSyntax ParseQueryExpression()
        {
            // XSharp.g4: primary #queryExpression (linqQuery)
            EnterLevel(QueryLevels);
            _queryDepth++;
            try
            {
                var fromClause = ParseFromClause();
                return XsSyntaxFactory.QueryExpression(fromClause, ParseQueryBody());
            }
            finally
            {
                _queryDepth--;
                LeaveLevel(QueryLevels);
            }
        }

        /// <summary>XSharp.g4 1184 fromClause: FROM identifier [AS typeName] IN expression, at the FROM (also #fromBodyClause).</summary>
        private FromClauseSyntax ParseFromClause()
        {
            // XSharp.g4: fromClause
            var fromKeyword = EatToken();
            var identifier = EatIdentifier();
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (CurrentKind == XsSyntaxKind.AS)
            {
                asKeyword = EatToken();
                type = ParseTypeName();
            }
            var inKeyword = EatToken(XsSyntaxKind.IN);
            return XsSyntaxFactory.FromClause(fromKeyword, identifier, asKeyword, type, inKeyword, ParseExpression());
        }

        /// <summary>
        /// XSharp.g4 1187 queryBody: {queryBodyClause} selectOrGroupclause [queryContinuation]; 1190 queryBodyClause: fromClause
        /// (#fromBodyClause) | LET (#letClause) | WHERE (#whereClause) | JOIN (#joinClause) | ORDERBY (#orderbyClause). A body without
        /// SELECT or GROUP gets a SelectClause with a missing SELECT and a missing expression (ANTLR reports it too).
        /// </summary>
        private QueryBodySyntax ParseQueryBody()
        {
            EnsureStack();
            // XSharp.g4: queryBody
            var clauses = _pool.Allocate<QueryClauseSyntax>();
            while (true)
            {
                QueryClauseSyntax? clause = CurrentKind switch
                {
                    XsSyntaxKind.FROM => ParseFromClause(),
                    XsSyntaxKind.LET => ParseLetClause(),
                    XsSyntaxKind.WHERE => XsSyntaxFactory.WhereClause(EatToken(), ParseExpression()),     // #whereClause
                    XsSyntaxKind.JOIN => ParseJoinClause(),
                    XsSyntaxKind.ORDERBY => ParseOrderByClause(),
                    _ => null,
                };
                if (clause == null)
                {
                    break;
                }
                clauses.Add(clause);
            }
            SelectOrGroupClauseSyntax selectOrGroup;
            if (CurrentKind == XsSyntaxKind.GROUP)
            {
                // XSharp.g4: selectOrGroupclause #groupClause: GROUP expression BY expression
                var groupKeyword = EatToken();
                var groupExpression = ParseExpression();
                var byKeyword = EatToken(XsSyntaxKind.BY);
                selectOrGroup = XsSyntaxFactory.GroupClause(groupKeyword, groupExpression, byKeyword, ParseExpression());
            }
            else if (CurrentKind == XsSyntaxKind.SELECT)
            {
                // XSharp.g4: selectOrGroupclause #selectClause: SELECT expression
                var selectKeyword = EatToken();
                selectOrGroup = XsSyntaxFactory.SelectClause(selectKeyword, ParseExpression());
            }
            else
            {
                selectOrGroup = XsSyntaxFactory.SelectClause(XsGreenToken.Missing(XsSyntaxKind.SELECT), CreateMissingName());
            }
            QueryContinuationSyntax? continuation = null;
            if (CurrentKind == XsSyntaxKind.INTO)
            {
                // XSharp.g4: queryContinuation: INTO identifier queryBody
                var intoKeyword = EatToken();
                var identifier = EatIdentifier();
                EnterLevel(ExpressionLevels);       // a continuation nests a query body (MaxNestingDepth)
                try
                {
                    continuation = XsSyntaxFactory.QueryContinuation(intoKeyword, identifier, ParseQueryBody());
                }
                finally
                {
                    LeaveLevel(ExpressionLevels);
                }
            }
            return XsSyntaxFactory.QueryBody(_pool.ToListAndFree(clauses), selectOrGroup, continuation);
        }

        /// <summary>XSharp.g4 queryBodyClause #letClause: LET identifier assignoperator expression (:= or =).</summary>
        private LetClauseSyntax ParseLetClause()
        {
            // XSharp.g4: queryBodyClause #letClause
            var letKeyword = EatToken();
            var identifier = EatIdentifier();
            var assign = CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ASSIGN_OP);
            return XsSyntaxFactory.LetClause(letKeyword, identifier, assign, ParseExpression());
        }

        /// <summary>
        /// XSharp.g4 queryBodyClause #joinClause: JOIN identifier [AS typeName] IN expression ON expression EQUALS expression
        /// [joinIntoClause: INTO identifier].
        /// </summary>
        private JoinClauseSyntax ParseJoinClause()
        {
            // XSharp.g4: queryBodyClause #joinClause
            var joinKeyword = EatToken();
            var identifier = EatIdentifier();
            XsGreenToken? asKeyword = null;
            TypeSyntax? type = null;
            if (CurrentKind == XsSyntaxKind.AS)
            {
                asKeyword = EatToken();
                type = ParseTypeName();
            }
            var inKeyword = EatToken(XsSyntaxKind.IN);
            var inExpression = ParseExpression();
            var onKeyword = EatToken(XsSyntaxKind.ON);
            var leftExpression = ParseExpression();
            var equalsKeyword = EatToken(XsSyntaxKind.EQUALS);
            var rightExpression = ParseExpression();
            XsGreenToken? intoKeyword = null;
            XsGreenToken? intoIdentifier = null;
            if (CurrentKind == XsSyntaxKind.INTO)
            {
                intoKeyword = EatToken();
                intoIdentifier = EatIdentifier();
            }
            return XsSyntaxFactory.JoinClause(joinKeyword, identifier, asKeyword, type, inKeyword, inExpression, onKeyword, leftExpression,
                equalsKeyword, rightExpression, intoKeyword, intoIdentifier);
        }

        /// <summary>XSharp.g4 queryBodyClause #orderbyClause: ORDERBY ordering {, ordering}; ordering: expression [ASCENDING | DESCENDING].</summary>
        private OrderByClauseSyntax ParseOrderByClause()
        {
            // XSharp.g4: queryBodyClause #orderbyClause
            var orderByKeyword = EatToken();
            var orderings = _pool.AllocateSeparated<OrderingSyntax>();
            while (true)
            {
                var expression = ParseExpression();
                var direction = CurrentKind is XsSyntaxKind.ASCENDING or XsSyntaxKind.DESCENDING ? EatToken() : null;
                orderings.Add(XsSyntaxFactory.Ordering(expression, direction));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                orderings.AddSeparator(EatToken());
            }
            return XsSyntaxFactory.OrderByClause(orderByKeyword, _pool.ToListAndFree(orderings));
        }

        /// <summary>
        /// XSharp.g4 primary #parenExpression: '(' expression {',' expression} ')', at the '(' (the caller has ruled out a cast). A list's
        /// value is its last expression ((a := b, c)); on the left of := it is a deconstruction ((n, c) := t). A missing element is a
        /// missing name. Resync: the closing ')'.
        /// </summary>
        private ParenthesizedExpressionSyntax ParseParenthesizedExpression()
        {
            // XSharp.g4: primary #parenExpression
            var open = EatToken();
            var expressions = _pool.AllocateSeparated<ExpressionSyntax>();
            var context = EnterBracketContext();     // inside the parentheses no query clause ends (see _queryDepth)
            while (true)
            {
                expressions.Add(CurrentKind is XsSyntaxKind.COMMA or XsSyntaxKind.RPAREN || IsEndOfStatement ? CreateMissingName() : ParseExpression());
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                expressions.AddSeparator(EatToken());
            }
            LeaveBracketContext(context);
            var close = EatToken(XsSyntaxKind.RPAREN);
            return XsSyntaxFactory.ParenthesizedExpression(open, _pool.ToListAndFree(expressions), close);
        }

        /// <summary>
        /// The TUPLE at <paramref name="offset"/> starts a tuple expression (XSharp.g4 primary #tupleExpression, before #ctorCall and
        /// #nameExpression): '{' or '(' follows with at least one element (tupleExpr: Args+=tupleExprArgument (COMMA ...)*). Tuple{} is a
        /// constructor call, Tuple() a call, and Tuple.Create / Tuple&lt;INT&gt; / tuple := 1 keep TUPLE a name.
        /// </summary>
        private bool IsTupleExpressionAt(int offset)
            => PeekKind(offset) == XsSyntaxKind.TUPLE
                && (PeekKind(offset + 1) == XsSyntaxKind.LCURLY && PeekKind(offset + 2) != XsSyntaxKind.RCURLY
                    || PeekKind(offset + 1) == XsSyntaxKind.LPAREN && PeekKind(offset + 2) != XsSyntaxKind.RPAREN);

        /// <summary>
        /// XSharp.g4 1128 tupleExpr: TUPLE '{' tupleExprArgument {',' tupleExprArgument} '}' | TUPLE '(' ... ')'; 1132
        /// tupleExprArgument: identifierName assignoperator expression | expression (the named form first, as ANTLR tries it first).
        /// The caller checked <see cref="IsTupleExpressionAt"/>. Resync: the closing '}' or ')'.
        /// </summary>
        private TupleExpressionSyntax ParseTupleExpression()
        {
            // XSharp.g4: primary #tupleExpression (tupleExpr)
            var tupleKeyword = EatToken();
            var open = EatToken();
            var closeKind = open.Kind == XsSyntaxKind.LCURLY ? XsSyntaxKind.RCURLY : XsSyntaxKind.RPAREN;
            var arguments = _pool.AllocateSeparated<AnonymousMemberSyntax>();
            var context = EnterBracketContext();     // inside the braces no query clause ends: SELECT TUPLE{ (INT) select, 1 }
            while (true)
            {
                IdentifierNameSyntax? name = null;
                XsGreenToken? assign = null;
                if (IsNamedMemberAt(0))
                {
                    name = XsSyntaxFactory.IdentifierName(EatToken());
                    assign = EatToken();
                }
                var value = name == null && (CurrentKind == XsSyntaxKind.COMMA || CurrentKind == closeKind || IsEndOfStatement) ? CreateMissingName() : ParseExpression();
                arguments.Add(XsSyntaxFactory.AnonymousMember(name, assign, value));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                arguments.AddSeparator(EatToken());
            }
            LeaveBracketContext(context);
            var close = EatToken(closeKind);
            return XsSyntaxFactory.TupleExpression(tupleKeyword, open, _pool.ToListAndFree(arguments), close);
        }

        /// <summary>
        /// The CAST at <paramref name="offset"/> (a keyword in FoxPro only, the lexer decides) starts XSharp.g4 primary
        /// #foxCastExpression: an AS follows the expression between its parentheses. Without it CAST is a name: Cast(a, b),
        /// Cast(x), cast := 1. The AS of a query source (Cast(FROM i AS INT IN x SELECT i)) belongs to the query, the AS of an OUT
        /// argument (Cast(OUT y AS INT)) to the declaration. A comma does not end the search, it can be in a type argument list:
        /// CAST(Dictionary&lt;INT, STRING&gt;{} AS C).
        /// </summary>
        private bool IsFoxCastAt(int offset)
        {
            if (PeekKind(offset + 1) != XsSyntaxKind.LPAREN)
            {
                return false;
            }
            int depth = 0;
            int braces = 0;
            for (int i = offset + 1; ; i++)
            {
                switch (PeekKind(i))
                {
                    case XsSyntaxKind.LCURLY:
                        braces++;
                        depth++;
                        break;
                    case XsSyntaxKind.LPAREN:
                    case XsSyntaxKind.LBRKT:
                        depth++;
                        break;
                    case XsSyntaxKind.RCURLY:
                        braces--;
                        depth--;
                        break;
                    case XsSyntaxKind.RPAREN:
                    case XsSyntaxKind.RBRKT:
                        if (--depth == 0)
                        {
                            return false;
                        }
                        break;
                    case XsSyntaxKind.AS when depth == 1 && PeekKind(i - 2) is not (XsSyntaxKind.FROM or XsSyntaxKind.JOIN or XsSyntaxKind.OUT) &&
                        !(IsFoxMPrefixAt(i - 3) && PeekKind(i - 4) == XsSyntaxKind.OUT):     // OUT m.y AS type
                        return true;
                    case XsSyntaxKind.EOS when braces <= 0 || IsEntityKeywordAt(i + 1):     // a codeblock may have several lines
                    case XsSyntaxKind.EndOfFileToken:
                        return false;
                }
            }
        }

        /// <summary>
        /// XSharp.g4 primary #foxCastExpression: CAST '(' expression AS (type ['(' width [',' decimals] ')'] | '(' expression ')')
        /// [[NOT] NULL] ')'. The caller checked <see cref="IsFoxCastAt"/>. An unknown type name is an error of
        /// XSharpParseErrorAnalysis, not of the parser. Resync: none, a missing part is a missing token or name.
        /// </summary>
        private FoxCastExpressionSyntax ParseFoxCast()
        {
            // XSharp.g4: primary #foxCastExpression
            var castKeyword = EatToken();
            var open = EatToken();
            var context = EnterBracketContext();
            var value = ParseExpression();
            var asKeyword = EatToken(XsSyntaxKind.AS);
            XsGreenToken? type = null, typeOpen = null, comma = null, typeClose = null;
            ExpressionSyntax? target = null, width = null, decimals = null;
            if (CurrentKind != XsSyntaxKind.LPAREN)
            {
                type = IsFoxCastType(CurrentKind) ? EatToken() : EatToken(XsSyntaxKind.ID);
            }
            if (CurrentKind == XsSyntaxKind.LPAREN)
            {
                typeOpen = EatToken();
                if (type == null)
                {
                    target = ParseExpression();
                }
                else
                {
                    width = ParseExpression();
                    comma = TryEatToken(XsSyntaxKind.COMMA);
                    decimals = comma != null ? ParseExpression() : null;
                }
                typeClose = EatToken(XsSyntaxKind.RPAREN);
            }
            var notKeyword = TryEatToken(XsSyntaxKind.FOX_NOT);
            var nullKeyword = notKeyword != null ? EatToken(XsSyntaxKind.NULL) : TryEatToken(XsSyntaxKind.NULL);
            LeaveBracketContext(context);
            var close = EatToken(XsSyntaxKind.RPAREN);
            return XsSyntaxFactory.FoxCastExpression(castKeyword, open, value, asKeyword, type, typeOpen, target, width, comma, decimals,
                typeClose, notKeyword, nullKeyword, close);
        }

        /// <summary>The Type tokens of XSharp.g4 #foxCastExpression: the names (C, N, LOGICAL, ...) and the types that are keywords in FoxPro.</summary>
        private static bool IsFoxCastType(XsSyntaxKind kind)
            => kind is XsSyntaxKind.ID or XsSyntaxKind.CHAR or XsSyntaxKind.CURRENCY or XsSyntaxKind.DATE or XsSyntaxKind.DATETIME
                or XsSyntaxKind.FLOAT or XsSyntaxKind.FOX_M or XsSyntaxKind.INT;

        /// <summary>XSharp.g4 primary #macro / #macroName: '&amp;' followed by '(' expression ')' or a name, at the '&amp;'.</summary>
        private UnaryExpressionSyntax ParseMacro()
        {
            var op = EatToken();
            // '&' '(' expression ')': the parentheses only; (b)() is no cast, a call or an index behind it applies to the macro
            EnterLevel(MacroLevels);
            ExpressionSyntax operand = CurrentKind == XsSyntaxKind.LPAREN ? ParseParenthesizedExpression() : XsSyntaxFactory.NameExpression(EatIdentifier());
            LeaveLevel(MacroLevels);     // not in a finally: NestingTooDeepException restores the depth (ParserState)
            return XsSyntaxFactory.UnaryExpression(op, operand);
        }

        /// <summary>
        /// The member behind '.', ':' or '::' (XSharp.g4 expression #accessMember: Name=simpleName, an identifier with optional generic
        /// arguments, o:OfType&lt;STRING&gt;()), or the late-bound member of #accessMemberLate: '&amp;' identifierName or '&amp;' '(' expression ')'
        /// (o:&amp;cName, o.&amp;(cExpr)), which is the macro <see cref="UnaryExpressionSyntax"/>. A '&lt;' starts generic arguments only as
        /// <see cref="IsAtGenericArgumentsInExpression"/> decides (o:a &lt; b stays a comparison).
        /// </summary>
        private ExpressionSyntax ParseMemberName() => CurrentKind == XsSyntaxKind.AMP ? ParseMacro() : ParseSimpleMemberName();

        /// <summary>
        /// The member behind '.', ':' or '.:' after an expression: <see cref="ParseMemberName"/>, or '(' expression ')' (XSharp.g4
        /// #accessMemberWith: o:(cExpr), the expression evaluated with o as the receiver, o:(&amp;cName)()), a
        /// <see cref="ParenthesizedExpressionSyntax"/>.
        /// </summary>
        private ExpressionSyntax ParseMemberNameAfterExpression()
            => CurrentKind == XsSyntaxKind.LPAREN ? Nested(MacroLevels, static p => p.ParseParenthesizedExpression()) : ParseMemberName();

        /// <summary>
        /// The simpleName behind '.', ':' or '::' (XSharp.g4 simpleName: identifier [genericArgumentList]), also in a boundExpression
        /// (a?:OfType&lt;STRING&gt;()): a name, or a generic name when <see cref="IsAtGenericArgumentsInExpression"/> says so.
        /// </summary>
        private ExpressionSyntax ParseSimpleMemberName()
        {
            var name = EatMemberName();
            return !name.IsMissing && IsAtGenericArgumentsInExpression()
                ? XsSyntaxFactory.GenericName(name, ParseTypeArgumentList())
                : XsSyntaxFactory.NameExpression(name);
        }

        /// <summary>
        /// The simple name behind GLOBAL:: or alias:: in an expression (XSharp.g4 aliasedName: Right=simpleName), with generic arguments
        /// as <see cref="IsAtGenericArgumentsInExpression"/> decides (GLOBAL::List&lt;INT&gt;{}); a missing name when none follows.
        /// </summary>
        private NameSyntax ParseSimpleNameInExpression()
        {
            if (!IsIdentifierLike(CurrentKind) && !IsTypeKeyword(CurrentKind))
            {
                return CreateMissingIdentifierName();
            }
            var identifier = EatToken();
            return IsAtGenericArgumentsInExpression()
                ? XsSyntaxFactory.GenericName(identifier, ParseTypeArgumentList())
                : XsSyntaxFactory.IdentifierName(identifier);
        }

        /// <summary>
        /// XSharp.g4 894 expression #typeCast: {IsTypeCastAllowed()}? '(' datatype ')' expression, before #parenExpression (ANTLR
        /// takes the cast when both readings parse). The shapes follow the ANTLR parser's reading, probed with the oracle.
        /// IsTypeCastAllowed (XSharpParserCode.cs) has a quick check: '(' type-keyword ')' (one
        /// token) is always a cast, also of :y, .y and a soft keyword ((DWORD) nInt * n, (INT) SELECT(), (INT):y). Any other type
        /// ((T) element, (_winSIZE PTR) @r, (INT PTR) x) is a cast only when the token behind ')' is not one that CanFollowCast
        /// rejects: an operator ((a) - b, (a) + b, (a) &amp; b, (a) * b), ':' / '.' / '[' ((n):ToString(), (a)[1]), DEFAULT, '++' / '--'
        /// and '&lt;'. A tuple type without the keyword follows the same rule (((INT, STRING)) x). Every other expression start makes the cast: (a)(b), (a) @b, (a) !b, (a) {1}, (a) ^ 2, (a)::b, IIF, typeof. A
        /// soft keyword as the operand (<see cref="IsCastOperandAt"/>) approximates ANTLR's full-context prediction. The operand is
        /// <see cref="ParseCastOperand"/>. Returns null and consumes nothing when this is not a cast.
        /// </summary>
        private CastExpressionSyntax? TryParseCast()
        {
            var first = PeekKind(1);
            if (!IsTypeKeyword(first) && !IsIdentifierLike(first) && first != XsSyntaxKind.LPAREN)      // '(' : ((INT, STRING)) x
            {
                return null;
            }
            // the type must be complete up to ')': (a < b) is a comparison, not an unclosed generic name
            int typeEnd = 1;
            if (!ScanType(ref typeEnd) || PeekKind(typeEnd) != XsSyntaxKind.RPAREN)
            {
                return null;
            }
            if (PeekKind(typeEnd + 1) == XsSyntaxKind.LPAREN && PeekKind(typeEnd + 2) == XsSyntaxKind.RPAREN)
            {
                return null;        // (f)(): '()' is no operand, the delegate f is called
            }
            // IsTypeCastAllowed's quick check: InputStream.La(3) == RPAREN && XSharpLexer.IsType(InputStream.La(2))
            bool quickCheck = IsTypeKeyword(first) && typeEnd == 2;
            int operandAt = typeEnd + 1;
            bool isCast = quickCheck
                ? IsCastOperandAt(operandAt) || IsTypedLiteralArrayAt(operandAt)                   // (OBJECT) <INT>{1, 2}
                : !IsRejectedCastFollower(PeekKind(operandAt)) && IsCastOperandAt(operandAt);
            if (!isCast)
            {
                return null;
            }
            int start = _index;
            var open = EatToken();
            var type = ParseType();
            if (CurrentKind != XsSyntaxKind.RPAREN)
            {
                // the scan and the parse of the type disagree: no cast
                Reset(start);
                return null;
            }
            var close = EatToken();
            EnterLevel(CastLevels);       // (INT)(INT) x: the operand recurses through the primary, not ParseSubExpression (MaxNestingDepth)
            try
            {
                return XsSyntaxFactory.CastExpression(open, type, close, ParseCastOperand());
            }
            finally
            {
                LeaveLevel(CastLevels);
            }
        }

        /// <summary>
        /// The tokens behind the ')' of a cast whose type is not a single type keyword that CanFollowCast (XSharpParserCode.cs, from
        /// Roslyn's LanguageParser) rejects and that can start an expression (operators, openers, the soft keywords DEFAULT, SWITCH
        /// and ASTYPE, and the FoxPro operators AND, OR and XOR, which can also be names); the other tokens of its list (')', ',', EOS,
        /// the assignment and comparison operators, ...) cannot start the operand anyway.
        /// </summary>
        private static bool IsRejectedCastFollower(XsSyntaxKind kind)
            => kind is XsSyntaxKind.PLUS or XsSyntaxKind.MINUS or XsSyntaxKind.TILDE or XsSyntaxKind.AMP or XsSyntaxKind.INC or XsSyntaxKind.DEC
                or XsSyntaxKind.COLON or XsSyntaxKind.DOT or XsSyntaxKind.LT or XsSyntaxKind.DEFAULT or XsSyntaxKind.SWITCH or XsSyntaxKind.ASTYPE
                or XsSyntaxKind.IS or XsSyntaxKind.FOX_AND or XsSyntaxKind.FOX_OR or XsSyntaxKind.FOX_XOR;

        /// <summary>
        /// The token at <paramref name="offset"/> starts the operand of a cast: an expression start, and for a soft keyword (NINT,
        /// SELECT, STEP, ...) only when the token behind it can follow an operand (<see cref="CanFollowOperand"/>). This stands in for
        /// ANTLR's full-context prediction, which takes the cast only when the rest of the statement still parses: (DWORD) nInt * n and
        /// (a) STEP - 1 are casts, TO (n) STEP 2 keeps the parenthesized value. The clause keywords that their statement or clause
        /// requires behind an expression (TO, DOWNTO, UPTO of a FOR, ON, EQUALS, BY of a query) are never the operand: a cast would
        /// take them away, so ANTLR always reads FOR i := (a) TO (b) with the parenthesized start value. Inside a query the clause
        /// keywords (<see cref="IsQueryClauseKeyword"/>) end a clause expression and are never the operand either (WHERE (c)
        /// SELECT (a), ORDERBY (x) DESCENDING; where the rest of the query still parses ANTLR casts them, IN (l) WHERE (c) SELECT x),
        /// except where no clause can start behind them because the expression ends there (SELECT (INT)
        /// group, SELECT (c) into, BY (INT) into followed by the end of the statement, ')', ']', '}' or ','; ASCENDING and DESCENDING
        /// end an ordering without anything behind them and are the operand only of a cast to a type keyword). Which tokens can follow the soft-keyword operand
        /// depends on the clause around it (<see cref="CanFollowOperandHere"/>: WHERE (LOGIC) record SELECT c, FOR VAR i := (INT)
        /// record TO 10). AWAIT is the operand when it is the operator (<see cref="IsAwaitOperatorAt"/>: (INT) AWAIT t), ASYNC when it
        /// starts an anonymous method (<see cref="IsAnonymousMethodAt"/>: (Func&lt;Task&gt;) ASYNC DELEGATE() {...}), FROM when it
        /// starts a query (<see cref="IsQueryStartAt"/>, outside a query only: inside one it is the next clause), STACKALLOC in front
        /// of its operand (<see cref="IsStackAllocOperandAt"/>) and GLOBAL in front of '::'. A plain ID is
        /// always the operand, also VALUE inside SET, INIT, ADD and REMOVE accessors (<see cref="_valueIsName"/>).
        /// </summary>
        private bool IsCastOperandAt(int offset)
        {
            var kind = PeekKind(offset);
            if (!CanStartExpression(kind))
            {
                return false;
            }
            if (kind == XsSyntaxKind.ID || (kind == XsSyntaxKind.VALUE && _valueIsName > 0) || !IsIdentifierLike(kind))
            {
                return true;
            }
            if (kind is XsSyntaxKind.TO or XsSyntaxKind.DOWNTO or XsSyntaxKind.UPTO or XsSyntaxKind.ON or XsSyntaxKind.EQUALS or XsSyntaxKind.BY)
            {
                return false;
            }
            if (_queryDepth > 0 && IsQueryClauseKeyword(kind))
            {
                // a clause keyword starts the next clause, unless the expression ends right behind it (no clause has nothing behind its keyword)
                if (kind is XsSyntaxKind.ASCENDING or XsSyntaxKind.DESCENDING)
                {
                    // (INT) is no value that could be ordered: ORDERBY (INT) descending SELECT z orders by the variable
                    return PeekKind(offset - 1) == XsSyntaxKind.RPAREN && IsTypeKeyword(PeekKind(offset - 2)) && PeekKind(offset - 3) == XsSyntaxKind.LPAREN;
                }
                return IsExpressionEndKind(PeekKind(offset + 1));
            }
            // the soft keyword starts an expression of several tokens, it is no name. Only GLOBAL in front of '::' is an alias here:
            // behind any other keyword ::Name can be the member of SELF (TO (n) STEP ::nStep, CASE (c) WHEN ::lOk)
            bool startsExpression = kind switch
            {
                XsSyntaxKind.AWAIT => IsAwaitOperatorAt(offset),
                XsSyntaxKind.ASYNC => IsAnonymousMethodAt(offset),
                XsSyntaxKind.FROM => IsQueryStartAt(offset),
                XsSyntaxKind.STACKALLOC => IsStackAllocOperandAt(offset + 1),
                XsSyntaxKind.GLOBAL => PeekKind(offset + 1) == XsSyntaxKind.COLONCOLON,
                _ => false,
            };
            return startsExpression || CanFollowOperandHere(PeekKind(offset + 1));
        }

        /// <summary>A token that ends an expression in any context: EOS, the end of the file, ')', ']', '}' or ','.</summary>
        private static bool IsExpressionEndKind(XsSyntaxKind kind)
            => kind is XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken or XsSyntaxKind.RPAREN or XsSyntaxKind.RBRKT or XsSyntaxKind.RCURLY
                or XsSyntaxKind.COMMA;

        /// <summary>
        /// <see cref="CanFollowOperand"/> in the clause around the cursor: inside a query (<see cref="_queryDepth"/>) also the query
        /// clause keywords and ON, EQUALS and BY (WHERE (LOGIC) record SELECT c, ON (INT) record EQUALS d, ORDERBY (INT) value
        /// DESCENDING), inside a FOR header (<see cref="_forHeaderDepth"/>) also TO, UPTO, DOWNTO and STEP (FOR VAR i := (INT) record
        /// TO 10): there these keywords end the operand, so a soft keyword in front of them is a complete cast operand (probes k01..k07, m01..m05: ANTLR casts all of them).
        /// </summary>
        private bool CanFollowOperandHere(XsSyntaxKind kind)
        {
            if (CanFollowOperand(kind))
            {
                return true;
            }
            if (_queryDepth > 0 && (IsQueryClauseKeyword(kind) || kind is XsSyntaxKind.ON or XsSyntaxKind.EQUALS or XsSyntaxKind.BY))
            {
                return true;
            }
            return _forHeaderDepth > 0 && kind is XsSyntaxKind.TO or XsSyntaxKind.UPTO or XsSyntaxKind.DOWNTO or XsSyntaxKind.STEP;
        }

        /// <summary>
        /// A token that can stand behind a complete operand: anything that cannot start an expression (an operator, ')', ',', EOS,
        /// a clause keyword such as AS) and the expression starts that are also binary or postfix operators (+ - ~ &amp; ^ ++ -- and the
        /// openers ( { : .). Any other expression start (a name, a literal, '@', '!') would be a second operand right behind it.
        /// </summary>
        private static bool CanFollowOperand(XsSyntaxKind kind)
            => !CanStartExpression(kind)
                || kind is XsSyntaxKind.PLUS or XsSyntaxKind.MINUS or XsSyntaxKind.TILDE or XsSyntaxKind.AMP or XsSyntaxKind.EXP
                    or XsSyntaxKind.INC or XsSyntaxKind.DEC or XsSyntaxKind.LPAREN or XsSyntaxKind.LCURLY or XsSyntaxKind.COLON or XsSyntaxKind.DOT;

        /// <summary>
        /// The operand of a cast, at the level of XSharp.g4 #typeCast (894): a prefix expression (899/913, whose own operand includes
        /// the postfix operators: (INT) -n++ is (INT) (-(n++))), or a primary with the postfix alternatives above 894 (member access,
        /// call, element access, conditional access). A postfix ++/-- (895, below 894) is not part of it and applies to the cast:
        /// (INT) n++ is ((INT) n)++, as ANTLR reads it.
        /// </summary>
        private ExpressionSyntax ParseCastOperand()
        {
            if (CurrentKind == XsSyntaxKind.AWAIT && IsAwaitOperatorAt(0))
            {
                return ParseAwaitExpression();                                              // (INT) AWAIT t: a prefix alternative (896) as the operand (probe a15)
            }
            var prefix = GetPrefixPrecedence(CurrentKind);
            if (prefix != Precedence.None && !IsFoxNotNameAt(0))
            {
                var op = EatToken();
                return XsSyntaxFactory.UnaryExpression(op, ParseSubExpression(prefix));
            }
            return ParsePostfixExpression(ParsePrimaryExpression(), stopAtIncrement: true);
        }

        /// <summary>Tokens that can start an expression (used by the statement dispatcher).</summary>
        internal static bool CanStartExpression(XsSyntaxKind kind)
        {
            if (IsLiteral(kind) || IsIdentifierLike(kind) || IsTypeKeyword(kind) || GetPrefixPrecedence(kind) != Precedence.None)
            {
                return true;
            }
            switch (kind)
            {
                case XsSyntaxKind.SELF:
                case XsSyntaxKind.SUPER:
                case XsSyntaxKind.IIF:
                case XsSyntaxKind.LPAREN:
                case XsSyntaxKind.LCURLY:
                case XsSyntaxKind.AMP:
                case XsSyntaxKind.TYPEOF:
                case XsSyntaxKind.SIZEOF:
                case XsSyntaxKind.CASTCLASS:
                case XsSyntaxKind.BIT_AND:
                case XsSyntaxKind.BIT_OR:
                case XsSyntaxKind.BIT_XOR:
                case XsSyntaxKind.BIT_NOT:
                case XsSyntaxKind.MACRO:
                case XsSyntaxKind.COLON:                // :Name / .Name / ::Name (ImplicitMemberAccessExpression)
                case XsSyntaxKind.DOT:
                case XsSyntaxKind.COLONCOLON:
                    return true;
                default:
                    return false;
            }
        }

        /// <summary>
        /// Postfix alternatives of XSharp.g4: 879 member access (885 late-bound), 888 call, 890 index, 891 conditional access, 895 ++/--,
        /// plus ALIAS and Type{...}. With <paramref name="stopAtIncrement"/> (the operand of a cast, <see cref="ParseCastOperand"/>) a
        /// ++/-- ends the expression: 895 binds below #typeCast (894).
        /// </summary>
        private ExpressionSyntax ParsePostfixExpression(ExpressionSyntax expression, bool stopAtIncrement = false)
        {
            EnsureStack();
            while (true)
            {
                switch (CurrentKind)
                {
                    case XsSyntaxKind.DOT:                                                  // 879 expr.name, 885 expr.&name
                    case XsSyntaxKind.COLON:                                                // 879 expr:name, 885 expr:&name
                        {
                            var memberKind = CurrentKind == XsSyntaxKind.DOT ? XsSyntaxKind.DotMemberAccessExpression : XsSyntaxKind.ColonMemberAccessExpression;
                            var op = EatToken();
                            var name = ParseMemberNameAfterExpression();
                            if (memberKind == XsSyntaxKind.DotMemberAccessExpression && name is GenericNameSyntax genericName && AsName(expression) is { } left)
                            {
                                // Ns.List<INT>{...}: a qualified generic name (XSharp.g4 name: name '.' simpleName)
                                expression = XsSyntaxFactory.QualifiedName(left, op, genericName);
                                break;
                            }
                            // o:OfType<STRING>(): the member is a generic name; o:&cName: the macro (#accessMemberLate)
                            expression = XsSyntaxFactory.MemberAccessExpression(memberKind, expression, op, name);
                            break;
                        }
                    case XsSyntaxKind.DOTCOLON:                                             // 879 Type.:Member, 883 Type.:&name
                        {
                            // the static member access the compiler binds as '.' (XSharpTreeTransformationRT: staticCall); every dialect,
                            // as the grammar. Never a qualified name, so a generic member stays a member access
                            var op = EatToken();
                            expression = XsSyntaxFactory.MemberAccessExpression(XsSyntaxKind.DotMemberAccessExpression, expression, op, ParseMemberNameAfterExpression());
                            break;
                        }
                    case XsSyntaxKind.QMARK when IsBindingStartAt(1):
                        {
                            // 891 #condAccessExpr: expr '?' boundExpression. Only a '?' followed by ':', '.' or '[' is taken;
                            // a '?' at the start of a statement is the QOUT keyword (ParseStatement) and one behind a type the nullable type
                            var question = EatToken();
                            expression = XsSyntaxFactory.ConditionalAccessExpression(expression, question, Nested(ExpressionLevels, static p => p.ParseBoundExpression()));
                            break;
                        }
                    case XsSyntaxKind.LPAREN:                                               // 888 methodCall
                        {
                            var open = EatToken();
                            // typeof(T[]), sizeof(T[]), default(T[]), NULL(T[]): the operand is a datatype (g4 947, 948, 949, 933), read
                            // here as an expression, so '[]' and '[,]' in it are array ranks, no element access with omitted arguments
                            // (__CastClass takes a nativeType or xbaseType, g4 955/956, without ranks: ANTLR rejects __CastClass(OBJECT[], o), probe)
                            bool typeOperand = expression switch
                            {
                                NameExpressionSyntax typeOperator => typeOperator.Identifier.Kind is XsSyntaxKind.TYPEOF or XsSyntaxKind.SIZEOF or XsSyntaxKind.DEFAULT,
                                LiteralExpressionSyntax literal => literal.Token.Kind == XsSyntaxKind.NULL,
                                _ => false,
                            };
                            // the arguments of any other call are expressions again (typeof(Foo(a[])) has the omitted argument)
                            int outerTypeOperand = _typeOperandDepth;
                            _typeOperandDepth = typeOperand ? 1 : 0;
                            var arguments = ParseArguments(XsSyntaxKind.RPAREN, allowRefOut: true);
                            _typeOperandDepth = outerTypeOperand;
                            var close = EatToken(XsSyntaxKind.RPAREN);
                            expression = XsSyntaxFactory.InvocationExpression(expression, open, arguments, close);
                            break;
                        }
                    case XsSyntaxKind.LBRKT or XsSyntaxKind.BRACKETED_STRING_CONST
                        when IsArrayRanksBeforeBraceAt(0) && IsTypeLike(expression) && AsElementType(expression) is { } elementType:
                        {
                            // 944 ctorCall with datatype #arrayDatatype: Type[]{args} [initializer], DWORD[]{10}, List<INT>[]{2}
                            // (in VO the ranks behind '>' are one bracketed string, IsBracketedStringRank)
                            var ranks = _pool.Allocate<ArrayRankSpecifierSyntax>();
                            while (IsAtArrayRank())
                            {
                                ranks.Add(ParseArrayRankSpecifier());
                            }
                            expression = ParseObjectCreation(XsSyntaxFactory.ArrayType(elementType, _pool.ToListAndFree(ranks)));
                            break;
                        }
                    case XsSyntaxKind.LBRKT:                                                // 890 arrayAccess
                        {
                            var open = EatToken();
                            var arguments = ParseArguments(XsSyntaxKind.RBRKT, allowRefOut: false);
                            var close = EatToken(XsSyntaxKind.RBRKT);
                            expression = XsSyntaxFactory.ElementAccessExpression(expression, open, arguments, close);
                            break;
                        }
                    case XsSyntaxKind.INC when !stopAtIncrement:                           // 895 postfixExpression
                    case XsSyntaxKind.DEC when !stopAtIncrement:
                        expression = XsSyntaxFactory.PostfixUnaryExpression(expression, EatToken());
                        break;
                    case XsSyntaxKind.ALIAS when IsAliasLeft(expression) && !IsFieldOfTypeKeywordArea(expression):
                        {
                            // 978..995 aliasExpression, a BinaryExpression with '->' (as ANTLR reads it):
                            // - #aliasedField (CUSTOMER->NAME, (nArea)->NAME, FIELD->NAME, FIELD->a->NAME): an identifier, '(identifier)'
                            //   or FIELD on the left and a name on the right, not followed by '(' unless FIELD, or MEMVAR with the memvar
                            //   option, is on the left (CUSTOMER->NAME(1) is a call in the work area, FIELD->a->NAME(1) a call or element
                            //   of the field); the right side is the name alone, so what follows (.Length, :Redim(), ++) applies to the whole alias expression;
                            // - #aliasedFieldLate, '&' on the right behind the same left sides (CUSTOMER->&cField, FIELD->a->&cField): the
                            //   '&' takes an operand with its calls, indices and members (&aFields[1], as the macro compiler does), but
                            //   no operator. ANTLR takes the whole rest, so that CUSTOMER->&cField := 1 assigns to cField;
                            // - #aliasedExpr otherwise: '( expr )' when the right side starts with '(' (CUSTOMER->(Eof())), else the
                            //   whole rest of the expression, assignment included (alias->RecNo() == 1 is alias->(RecNo() == 1),
                            //   (e)->row := 1 is (e)->(row := 1), (c)-> ++n + 1 is (c)->(++n + 1)). A further '->' behind the name or
                            //   the ')' belongs to the right side: a->b->c is a->(b->c), a->(b)->c is a->((b)->c).
                            var op = EatToken();
                            ExpressionSyntax right;
                            EnterLevel(AliasLevels);   // a->b->c: the right side recurses through ParseTerm (MaxNestingDepth)
                            try
                            {
                                if (IsAliasFieldLeft(expression) && IsIdentifierLike(CurrentKind) && PeekKind(1) != XsSyntaxKind.ALIAS &&
                                    (PeekKind(1) != XsSyntaxKind.LPAREN || IsFieldName(expression) || (IsMemvarName(expression) && HasMemvarsAt(0))))
                                {
                                    right = XsSyntaxFactory.NameExpression(EatToken());
                                }
                                else if (IsFieldName(expression) && IsIdentifierLike(CurrentKind) && PeekKind(1) == XsSyntaxKind.ALIAS &&
                                    (PeekKind(2) == XsSyntaxKind.AMP ||
                                     (IsIdentifierLike(PeekKind(2)) && PeekKind(3) != XsSyntaxKind.ALIAS)))
                                {
                                    // FIELD ALIAS Alias=identifier ALIAS Field=identifier: one aliasedField (or aliasedFieldLate)
                                    var alias = XsSyntaxFactory.NameExpression(EatToken());
                                    var op2 = EatToken();
                                    right = XsSyntaxFactory.BinaryExpression(alias, op2,
                                        CurrentKind == XsSyntaxKind.AMP ? ParseLateField() : XsSyntaxFactory.NameExpression(EatToken()));
                                }
                                else if (CurrentKind == XsSyntaxKind.AMP && IsAliasFieldLeft(expression))
                                {
                                    right = ParseLateField();
                                }
                                else if (CurrentKind == XsSyntaxKind.LPAREN && !IsAliasBehindParentheses())
                                {
                                    right = ParseParenthesizedExpression();
                                }
                                else
                                {
                                    right = ParseExpression();
                                }
                            }
                            finally
                            {
                                LeaveLevel(AliasLevels);
                            }
                            expression = XsSyntaxFactory.BinaryExpression(expression, op, right);
                            break;
                        }
                    case XsSyntaxKind.LCURLY when IsTypeLike(expression):                  // 944 ctorCall: Type{args} [initializer]
                        expression = ParseObjectCreation(expression);
                        break;
                    default:
                        return expression;
                }
            }
        }

        /// <summary>
        /// XSharp.g4 1304 parserLiteralValue, the date literal a preprocessor rule builds: INT_CONST DOT INT_CONST DOT INT_CONST,
        /// or LCURLY EXP INT_CONST MINUS INT_CONST MINUS INT_CONST ... RCURLY. The first form cannot be anything else in ANTLR (an
        /// INT_CONST is no name behind a dot); the second is no literal array as '^' cannot start an element.
        /// </summary>
        private bool IsParserLiteralAt(int offset)
            => PeekKind(offset) switch
            {
                XsSyntaxKind.INT_CONST => PeekKind(offset + 1) == XsSyntaxKind.DOT && PeekKind(offset + 2) == XsSyntaxKind.INT_CONST
                    && PeekKind(offset + 3) == XsSyntaxKind.DOT && PeekKind(offset + 4) == XsSyntaxKind.INT_CONST,
                XsSyntaxKind.LCURLY => PeekKind(offset + 1) == XsSyntaxKind.EXP && PeekKind(offset + 2) == XsSyntaxKind.INT_CONST
                    && PeekKind(offset + 3) == XsSyntaxKind.MINUS && PeekKind(offset + 4) == XsSyntaxKind.INT_CONST
                    && PeekKind(offset + 5) == XsSyntaxKind.MINUS && PeekKind(offset + 6) == XsSyntaxKind.INT_CONST,
                _ => false,
            };

        /// <summary>
        /// Parses <see cref="IsParserLiteralAt"/>: the five tokens of the dotted form, or the brace form up to the first '}' (XSharp.g4
        /// <c>.*? RCURLY</c>; an EOS or the end of the file ends it without one: a missing '}').
        /// </summary>
        private ParserLiteralExpressionSyntax ParseParserLiteral()
        {
            var tokens = _pool.Allocate<XsGreenToken>();
            if (CurrentKind == XsSyntaxKind.INT_CONST)
            {
                for (int i = 0; i < 5; i++)
                {
                    tokens.Add(EatToken());
                }
            }
            else
            {
                while (CurrentKind is not (XsSyntaxKind.RCURLY or XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken))
                {
                    tokens.Add(EatToken());
                }
                tokens.Add(EatToken(XsSyntaxKind.RCURLY));
            }
            return XsSyntaxFactory.ParserLiteralExpression(_pool.ToListAndFree(tokens));
        }

        /// <summary>
        /// The left side of '->' that XSharp.g4 #aliasedField / #aliasedMemvar accept: an identifier (FIELD and MEMVAR included, both
        /// soft keywords) or an identifier in parentheses ((nArea)->NAME).
        /// </summary>
        private bool IsAliasFieldLeft(ExpressionSyntax expression) => expression switch
        {
            NameExpressionSyntax name => IsIdentifier(name.Identifier.Kind),
            ParenthesizedExpressionSyntax paren => paren.Expressions.Count == 1 && paren.Expressions[0] is NameExpressionSyntax inner && IsIdentifier(inner.Identifier.Kind),
            _ => false,
        };

        /// <summary>The left side XSharp.g4 aliasExpression accepts at all: an identifier or '( expr )'. Behind anything else a '->' is unexpected.</summary>
        private bool IsAliasLeft(ExpressionSyntax expression)
            => IsAliasFieldLeft(expression) || expression is ParenthesizedExpressionSyntax { Expressions.Count: 1 };

        /// <summary>
        /// At the '->' of (DATE)->NAME or (DATE)->&amp;cField where a type keyword is no name (<see cref="TypeKeywordIsName"/>): the forms
        /// that XSharp.g4 aliasExpression has for '(' identifier ')', so ANTLR rejects the keyword. (DATE)->(expr) and (DATE)->NAME(1)
        /// have an expression in the parentheses.
        /// </summary>
        private bool IsFieldOfTypeKeywordArea(ExpressionSyntax left)
            => !TypeKeywordIsName && left is ParenthesizedExpressionSyntax { Expressions.Count: 1 } paren &&
                paren.Expressions[0] is NameExpressionSyntax area && IsTypeKeyword(area.Identifier.Kind) &&
                (PeekKind(1) == XsSyntaxKind.AMP ||
                 (IsIdentifierLike(PeekKind(1)) && PeekKind(2) is not (XsSyntaxKind.LPAREN or XsSyntaxKind.ALIAS)));

        /// <summary>
        /// The field of XSharp.g4 #aliasedFieldLate, at the '&amp;': a name or '( expr )' with the calls, indices and members behind it. A
        /// '++' or '--' applies to the field.
        /// </summary>
        private UnaryExpressionSyntax ParseLateField()
        {
            var macro = ParseMacro();
            return XsSyntaxFactory.UnaryExpression(macro.OperatorToken, ParsePostfixExpression(macro.Operand, stopAtIncrement: true));
        }

        /// <summary>At a '(': a '->' follows the matching ')'.</summary>
        private bool IsAliasBehindParentheses()
        {
            int depth = 0;
            for (int i = 0; ; i++)
            {
                switch (PeekKind(i))
                {
                    case XsSyntaxKind.LPAREN:
                        depth++;
                        break;
                    case XsSyntaxKind.RPAREN:
                        if (--depth == 0)
                        {
                            return PeekKind(i + 1) == XsSyntaxKind.ALIAS;
                        }
                        break;
                    case XsSyntaxKind.EOS:
                    case XsSyntaxKind.EndOfFileToken:
                        return false;
                }
            }
        }

        /// <summary>The left side is FIELD (XSharp.g4 #aliasedField: FIELD ALIAS (Alias=identifier ALIAS)? Field=identifier).</summary>
        private static bool IsFieldName(ExpressionSyntax expression) => expression is NameExpressionSyntax name && name.Identifier.Kind == XsSyntaxKind.FIELD;

        /// <summary>The left side is MEMVAR (XSharp.g4 {HasMemVars}? #aliasedMemvar: MEMVAR ALIAS VarName=identifier).</summary>
        private static bool IsMemvarName(ExpressionSyntax expression) => expression is NameExpressionSyntax name && name.Identifier.Kind == XsSyntaxKind.MEMVAR;

        /// <summary>
        /// The token at <paramref name="offset"/> starts a boundExpression behind '?' (XSharp.g4 #bindMemberAccess: '.' or ':',
        /// #bindArrayAccess: '['). In VO the lexer makes '[...]' behind '?' a bracketed string, which is no binding (ANTLR rejects it).
        /// </summary>
        private bool IsBindingStartAt(int offset) => PeekKind(offset) is XsSyntaxKind.COLON or XsSyntaxKind.DOT or XsSyntaxKind.LBRKT;

        /// <summary>
        /// XSharp.g4 970..976 boundExpression, behind the '?' of a conditional access: a binding (#bindMemberAccess ':Name' / '.Name' with
        /// a simpleName, #bindArrayAccess '[args]') followed by member accesses (#boundAccessMember), calls (#boundMethodCall) and element
        /// accesses (#boundArrayAccess). A further '?' with a binding behind it nests (#boundCondAccessExpr, right associative):
        /// a?:B?:C is CondAccess(a, CondAccess(Bind(B), Bind(C))). A late-bound member (':&amp;x') is no part of it: it ends the bound
        /// expression and applies to the whole conditional access in <see cref="ParsePostfixExpression"/>.
        /// </summary>
        private ExpressionSyntax ParseBoundExpression()
        {
            EnsureStack();
            // XSharp.g4: boundExpression
            ExpressionSyntax bound;
            if (CurrentKind == XsSyntaxKind.LBRKT)
            {
                var open = EatToken();                                                      // #bindArrayAccess
                var arguments = ParseArguments(XsSyntaxKind.RBRKT, allowRefOut: false);
                bound = XsSyntaxFactory.ElementBindingExpression(open, arguments, EatToken(XsSyntaxKind.RBRKT));
            }
            else
            {
                var op = EatToken();                                                        // #bindMemberAccess
                bound = XsSyntaxFactory.MemberBindingExpression(op, ParseSimpleMemberName());
            }
            while (true)
            {
                switch (CurrentKind)
                {
                    case XsSyntaxKind.DOT when PeekKind(1) != XsSyntaxKind.AMP:              // #boundAccessMember
                    case XsSyntaxKind.COLON when PeekKind(1) != XsSyntaxKind.AMP:
                        {
                            var memberKind = CurrentKind == XsSyntaxKind.DOT ? XsSyntaxKind.DotMemberAccessExpression : XsSyntaxKind.ColonMemberAccessExpression;
                            var op = EatToken();
                            bound = XsSyntaxFactory.MemberAccessExpression(memberKind, bound, op, ParseSimpleMemberName());
                            break;
                        }
                    case XsSyntaxKind.LPAREN:                                               // #boundMethodCall
                        {
                            var open = EatToken();
                            var arguments = ParseArguments(XsSyntaxKind.RPAREN, allowRefOut: true);
                            bound = XsSyntaxFactory.InvocationExpression(bound, open, arguments, EatToken(XsSyntaxKind.RPAREN));
                            break;
                        }
                    case XsSyntaxKind.LBRKT:                                                // #boundArrayAccess
                        {
                            var open = EatToken();
                            var arguments = ParseArguments(XsSyntaxKind.RBRKT, allowRefOut: false);
                            bound = XsSyntaxFactory.ElementAccessExpression(bound, open, arguments, EatToken(XsSyntaxKind.RBRKT));
                            break;
                        }
                    case XsSyntaxKind.QMARK when IsBindingStartAt(1):                      // #boundCondAccessExpr (right associative)
                        {
                            var question = EatToken();
                            EnterLevel(ExpressionLevels);   // for each nested bound expression (MaxNestingDepth)
                            try
                            {
                                return XsSyntaxFactory.ConditionalAccessExpression(bound, question, ParseBoundExpression());
                            }
                            finally
                            {
                                LeaveLevel(ExpressionLevels);
                            }
                        }
                    default:
                        return bound;
                }
            }
        }

        /// <summary>
        /// A name, a dotted name, a generic name (List&lt;INT&gt;, Ns.List&lt;INT&gt;) or an array type (name[] / name[,]):
        /// the expressions that can be the type of a constructor call.
        /// </summary>
        private static bool IsTypeLike(ExpressionSyntax expression)
        {
            // A loop down the left side, not a recursion (a dotted name of thousands of parts adds no nesting level)
            while (true)
            {
                switch (expression)
                {
                    case NameExpressionSyntax:
                    case NameSyntax:
                        return true;
                    case MemberAccessExpressionSyntax member:
                        // a late-bound member (o.&cProp) is no type, nor a static member Type.:Member
                        if (!(member.Kind == XsSyntaxKind.DotMemberAccessExpression && member.OperatorToken.Kind == XsSyntaxKind.DOT
                            && member.Name is NameExpressionSyntax or GenericNameSyntax))
                        {
                            return false;
                        }
                        expression = member.Expression;
                        break;
                    case ElementAccessExpressionSyntax element:
                        // name[] / name[,]: every argument omitted (the missing name of an omitted bracketed argument counts as omitted)
                        var arguments = element.Arguments;
                        for (int i = 0; i < arguments.Count; i++)
                        {
                            var argument = arguments[i]!.Expression;
                            if (argument != null && !(argument is NameExpressionSyntax missing && missing.Identifier.IsMissing))
                            {
                                return false;
                            }
                        }
                        expression = element.Expression;
                        break;
                    default:
                        return false;
                }
            }
        }

        /// <summary>The name after '.' or ':': the lexer turns most keywords into ID there, any other keyword is accepted too.</summary>
        private XsGreenToken EatMemberName()
        {
            var kind = CurrentKind;
            return kind == XsSyntaxKind.ID || IsKeyword(kind) ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ID);
        }

        /// <summary>
        /// 1 while the arguments of typeof / sizeof / default / NULL are parsed (0 again inside the arguments of a call within them): their operand is a datatype that the parser
        /// reads as an expression, where T[] and T[,] are array ranks (no omitted bracketed arguments, <see cref="ParseArguments"/>).
        /// </summary>
        private int _typeOperandDepth;

        /// <summary>
        /// The operand of typeof / sizeof / default / NULL at the current token is a datatype that cannot be read as an expression:
        /// T?, T PTR, ARRAY OF T, (T1, T2), and the ranks behind generic arguments (List&lt;INT&gt;[]: '&lt;' is a comparison in an
        /// expression, <see cref="IsGenericNameFollower"/>) or in one bracketed string (<see cref="IsBracketedStringRank"/>). Names
        /// and T[] stay expressions.
        /// </summary>
        private bool IsTypeWithoutExpressionForm()
        {
            int end = 0;
            if (!ScanType(ref end) || PeekKind(end) != XsSyntaxKind.RPAREN)
            {
                return false;
            }
            if (CurrentKind == XsSyntaxKind.LPAREN || (CurrentKind == XsSyntaxKind.ARRAY && PeekKind(1) == XsSyntaxKind.OF))
            {
                return true;
            }
            int last = end - 1;
            switch (PeekKind(last))
            {
                case XsSyntaxKind.QMARK:
                    return true;
                case XsSyntaxKind.PTR:                                                      // not the type PTR itself or a name that ends with it
                    return last > 0 && PeekKind(last - 1) is not (XsSyntaxKind.DOT or XsSyntaxKind.COLONCOLON);
                case XsSyntaxKind.BRACKETED_STRING_CONST:
                    return true;
                case XsSyntaxKind.RBRKT:
                    while (PeekKind(last) is XsSyntaxKind.LBRKT or XsSyntaxKind.COMMA or XsSyntaxKind.RBRKT)
                    {
                        last--;
                    }
                    return PeekKind(last) is XsSyntaxKind.GT or XsSyntaxKind.BRACKETED_STRING_CONST;
                default:
                    return false;
            }
        }

        /// <summary>
        /// Arguments up to (not including) <paramref name="closeKind"/>. XSharp.g4 1037..1041 (namedArgument): an argument is
        /// [REF|OUT] [expression], OUT VAR name, OUT name AS type or OUT NULL (an expression: the NULL literal); an omitted argument
        /// (Foo(1,,3)) is kept as an empty <see cref="ArgumentSyntax"/>. OUT VAR is the declaration only when a name follows
        /// (Foo(OUT var) passes the variable 'var'). Named arguments (name := expr) parse as assignment expressions. Between '[' and
        /// ']' (<paramref name="closeKind"/> RBRKT: element access, element binding) every argument is an expression (XSharp.g4 1025
        /// bracketedArgumentList, 1029 unnamedArgument): an omitted one before ',' or ']' (a[], a?[], a[1,], a[,1]) is a missing name,
        /// a syntax error as for ANTLR; an array rank ('[]' in a type) is no argument list (ParseArrayRankSpecifier),
        /// nor is '[]' in the operand of typeof / sizeof / default / NULL, which the parser reads as an expression (<see cref="_typeOperandDepth"/>).
        /// </summary>
        private SeparatedSyntaxList<ArgumentSyntax> ParseArguments(XsSyntaxKind closeKind, bool allowRefOut)
        {
            EnterLevel(ArgumentsLevels);
            var builder = _pool.AllocateSeparated<ArgumentSyntax>();
            var context = EnterBracketContext();     // inside the brackets no query clause ends (see _queryDepth)
            bool inArguments = _inArguments;
            _inArguments |= allowRefOut;             // not for the elements of a literal array and an index
            bool bracketed = closeKind == XsSyntaxKind.RBRKT;
            if (CurrentKind != closeKind || bracketed)
            {
                while (true)
                {
                    XsGreenToken? refKind = null;
                    if (allowRefOut && CurrentKind is XsSyntaxKind.REF or XsSyntaxKind.OUT && CanStartExpression(PeekKind(1)))
                    {
                        refKind = EatToken();
                    }
                    XsGreenToken? varKeyword = null;
                    XsGreenToken? mKeyword = null;
                    XsGreenToken? mDot = null;
                    XsGreenToken? identifier = null;
                    XsGreenToken? asKeyword = null;
                    TypeSyntax? type = null;
                    if (refKind?.Kind == XsSyntaxKind.OUT)
                    {
                        int nameAt = IsFoxMPrefixAt(0) ? 2 : 0;
                        if (CurrentKind == XsSyntaxKind.VAR && (IsFoxMPrefixAt(1) || IsIdentifierAt(1)))
                        {
                            varKeyword = EatToken();                                        // OUT VAR [M.]name
                            (mKeyword, mDot) = TryEatFoxMPrefix();
                            identifier = EatToken();
                        }
                        else if (IsIdentifierAt(nameAt) && PeekKind(nameAt + 1) == XsSyntaxKind.AS)
                        {
                            (mKeyword, mDot) = TryEatFoxMPrefix();
                            identifier = EatToken();                                        // OUT [M.]name AS type
                            asKeyword = EatToken();
                            type = ParseType();
                        }
                    }
                    ExpressionSyntax? expression = null;
                    if (identifier == null && _typeOperandDepth == 1 && CurrentKind == XsSyntaxKind.TUPLE && PeekKind(1) is XsSyntaxKind.LPAREN or XsSyntaxKind.LCURLY)
                    {
                        expression = ParseType();                                           // default(tuple(A AS INT, B AS STRING)): a datatype
                    }
                    else if (identifier == null && refKind == null && !bracketed && _typeOperandDepth == 1 && IsTypeWithoutExpressionForm())
                    {
                        expression = ParseType();                                           // typeof(INT?), typeof(List<INT>[]): a datatype
                    }
                    else if (identifier == null && CurrentKind != XsSyntaxKind.COMMA && CurrentKind != closeKind && !IsEndOfStatement)
                    {
                        expression = ParseExpression();
                    }
                    else if (bracketed && _typeOperandDepth == 0 && identifier == null && CurrentKind is XsSyntaxKind.COMMA or XsSyntaxKind.RBRKT)
                    {
                        expression = CreateMissingName();                                   // g4 1029 unnamedArgument: an expression
                    }
                    builder.Add(XsSyntaxFactory.Argument(refKind, varKeyword, mKeyword, mDot, identifier, asKeyword, type, expression));
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    builder.AddSeparator(EatToken());
                }
            }
            LeaveBracketContext(context);
            _inArguments = inArguments;
            LeaveLevel(ArgumentsLevels);             // not in a finally: NestingTooDeepException restores the depth (ParserState)
            return _pool.ToListAndFree(builder);
        }

        /// <summary>
        /// Speculative scan (nothing is consumed) of the head of a lambda, XSharp.g4 1149 codeblock alternative 3 with
        /// 1157 lambdaParameterList: the '{' at <paramref name="offset"/> (relative to the current token) followed by
        /// nothing, or by identifiers (each optionally followed by parameterDeclMods and a type: AS, REF, OUT, IN, PARAMS or IS,
        /// optionally CONST) separated by commas, then '=&gt;'. True only then; <paramref name="arrowOffset"/> is the offset of the
        /// '=&gt;'. Literal arrays ({ a, b }), codeblocks and object initializers never match: an element that is not a lone name,
        /// or a missing '=&gt;', ends the scan.
        /// </summary>
        private bool ScanLambdaHead(int offset, out int arrowOffset)
        {
            arrowOffset = offset;
            if (PeekKind(offset) != XsSyntaxKind.LCURLY)
            {
                return false;
            }
            int i = offset + 1;
            if (PeekKind(i) != XsSyntaxKind.UDCSEP)
            {
                while (true)
                {
                    if (!IsIdentifierAt(i))
                    {
                        return false;
                    }
                    i++;
                    if (IsParameterDeclMod(PeekKind(i)))
                    {
                        i++;
                        if (PeekKind(i) == XsSyntaxKind.CONST)
                        {
                            i++;
                        }
                        if (!ScanType(ref i))
                        {
                            return false;
                        }
                    }
                    if (PeekKind(i) != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    i++;
                }
                if (PeekKind(i) != XsSyntaxKind.UDCSEP)
                {
                    return false;
                }
            }
            arrowOffset = i;
            return true;
        }

        /// <summary>
        /// XSharp.g4 1149 codeblock alternative 3: '{' [lambdaParameterList] '=&gt;' codeblockCode '}'; the caller has checked
        /// the head with <see cref="ScanLambdaHead"/>. Parameters: <see cref="ParseLambdaParameters"/>. The body is empty, one
        /// expression (codeblockCode: Expr=expression?) or a comma list (codeblockCode: ExprList=codeblockExprList,
        /// <see cref="ParseCodeblockExpressions"/>), or, when the line ends after the '=&gt;', a statement block (codeblockCode: eos
        /// statementBlock, <see cref="ParseCodeblockBlock"/>). Resync: the closing '}' (missing when the body does not end there).
        /// </summary>
        private LambdaExpressionSyntax ParseLambda()
        {
            // XSharp.g4: codeblock (alternative 3)
            var openBrace = EatToken();
            var parameters = _pool.AllocateSeparated<LambdaParameterSyntax>();
            if (CurrentKind != XsSyntaxKind.UDCSEP)
            {
                ParseLambdaParameters(parameters);
            }
            var arrow = EatToken(XsSyntaxKind.UDCSEP);
            if (CurrentKind == XsSyntaxKind.EOS)
            {
                var eos = EatToken();
                var block = ParseCodeblockBlock(out var blockClose);
                return XsSyntaxFactory.LambdaExpression(openBrace, _pool.ToListAndFree(parameters), arrow, default, eos, block, blockClose);
            }
            var body = _pool.AllocateSeparated<ExpressionSyntax>();
            if (CurrentKind != XsSyntaxKind.RCURLY)
            {
                ParseCodeblockExpressions(body);
            }
            var closeBrace = EatToken(XsSyntaxKind.RCURLY);
            return XsSyntaxFactory.LambdaExpression(openBrace, _pool.ToListAndFree(parameters), arrow, _pool.ToListAndFree(body), null, null, closeBrace);
        }

        /// <summary>
        /// The tokens at <paramref name="offset"/> start an anonymous method (XSharp.g4 1168 anonymousMethodExpression): [ASYNC]
        /// DELEGATE followed by '{', by '()' and '{', or by '(' and a typed parameter (explicitAnonymousFunctionParameter: a name and
        /// parameterDeclMods). Anything else keeps DELEGATE a name (keywordsoft: delegate(x) calls a function named delegate).
        /// Speculative, nothing is consumed.
        /// </summary>
        private bool IsAnonymousMethodAt(int offset)
        {
            int i = PeekKind(offset) == XsSyntaxKind.ASYNC ? offset + 1 : offset;
            if (PeekKind(i) != XsSyntaxKind.DELEGATE)
            {
                return false;
            }
            switch (PeekKind(i + 1))
            {
                case XsSyntaxKind.LCURLY:
                    return true;
                case XsSyntaxKind.LPAREN:
                    return PeekKind(i + 2) == XsSyntaxKind.RPAREN ? PeekKind(i + 3) == XsSyntaxKind.LCURLY
                        : IsIdentifierAt(i + 2) && IsParameterDeclMod(PeekKind(i + 3));
                default:
                    return false;
            }
        }

        /// <summary>
        /// XSharp.g4 1168 anonymousMethodExpression: [ASYNC] DELEGATE [( [explicitAnonymousFunctionParamList] )] '{' codeblockCode
        /// '}'; the caller has checked the head with <see cref="IsAnonymousMethodAt"/>. Parameters and body as in a lambda
        /// (<see cref="ParseLambdaParameters"/>, typed: a later untyped one gets a missing AS): one expression, none or a comma list
        /// (<see cref="ParseCodeblockExpressions"/>), or, when the line ends after the '{', a statement block up to the closing '}'
        /// at the start of a line (<see cref="ParseCodeblockBlock"/>).
        /// </summary>
        private AnonymousMethodExpressionSyntax ParseAnonymousMethod()
        {
            var asyncKeyword = TryEatToken(XsSyntaxKind.ASYNC);
            var delegateKeyword = EatToken();
            XsGreenToken? openParen = null;
            XsGreenToken? closeParen = null;
            var parameters = _pool.AllocateSeparated<LambdaParameterSyntax>();
            if (CurrentKind == XsSyntaxKind.LPAREN)
            {
                openParen = EatToken();
                if (CurrentKind != XsSyntaxKind.RPAREN)
                {
                    ParseLambdaParameters(parameters);
                }
                closeParen = EatToken(XsSyntaxKind.RPAREN);
            }
            var openBrace = EatToken(XsSyntaxKind.LCURLY);
            if (CurrentKind == XsSyntaxKind.EOS && !openBrace.IsMissing)
            {
                var eos = EatToken();
                var block = ParseCodeblockBlock(out var blockClose);
                return XsSyntaxFactory.AnonymousMethodExpression(asyncKeyword, delegateKeyword, openParen, _pool.ToListAndFree(parameters), closeParen,
                    openBrace, default, eos, block, blockClose);
            }
            var body = _pool.AllocateSeparated<ExpressionSyntax>();
            if (CurrentKind != XsSyntaxKind.RCURLY && !IsEndOfStatement)
            {
                ParseCodeblockExpressions(body);
            }
            var closeBrace = EatToken(XsSyntaxKind.RCURLY);
            return XsSyntaxFactory.AnonymousMethodExpression(asyncKeyword, delegateKeyword, openParen, _pool.ToListAndFree(parameters), closeParen,
                openBrace, _pool.ToListAndFree(body), null, null, closeBrace);
        }

        /// <summary>
        /// XSharp.g4 1164 codeblockExprList: (expression? ',')+ expression, or a single expression (codeblockCode: Expr=expression?):
        /// the body of a codeblock or lambda up to the '}'. An element left out in front of a ',' is an <see cref="OmittedExpressionSyntax"/>
        /// (C507: {|x|, x[1] == 1}); the last one cannot be left out: a missing name ({ a => f(a), }, an error in ANTLR too).
        /// </summary>
        private void ParseCodeblockExpressions(SeparatedSyntaxListBuilder<ExpressionSyntax> expressions)
        {
            var context = EnterBracketContext();     // inside the braces no query clause ends: { y => (T) select } casts as outside a query
            while (true)
            {
                expressions.Add(CurrentKind == XsSyntaxKind.COMMA ? XsSyntaxFactory.OmittedExpression(s_omittedExpressionToken)
                    : CurrentKind == XsSyntaxKind.RCURLY ? CreateMissingName() : ParseExpression());
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                expressions.AddSeparator(EatToken());
            }
            LeaveBracketContext(context);
        }

        /// <summary>
        /// The token of an <see cref="OmittedExpressionSyntax"/> and an <see cref="OmittedTypeArgumentSyntax"/>: zero width and not missing (Roslyn's OmittedArraySizeExpressionToken),
        /// so the omitted element is no missing node and reports nothing. Green tokens are immutable: one instance serves all.
        /// </summary>
        private static readonly XsGreenToken s_omittedExpressionToken = new XsGreenToken(XsSyntaxKind.OmittedExpressionToken, string.Empty, null, null);

        /// <summary>XSharp.g4 166 parameterDeclMods: the token in front of a parameter's type (AS, REF, OUT, IS, PARAMS, IN).</summary>
        private static bool IsParameterDeclMod(XsSyntaxKind kind)
            => kind is XsSyntaxKind.AS or XsSyntaxKind.REF or XsSyntaxKind.OUT or XsSyntaxKind.IS or XsSyntaxKind.PARAMS or XsSyntaxKind.IN;

        /// <summary>
        /// XSharp.g4 1157 lambdaParameterList: codeblockParamList (1161, names) | explicitAnonymousFunctionParamList (1172,
        /// explicitAnonymousFunctionParameter: identifier parameterDeclMods datatype, parameterDeclMods: (AS | REF | OUT | IS | PARAMS |
        /// IN) [CONST]), at the first parameter's name; stops in front of the token after the last parameter ('|' or '=&gt;'). The first
        /// parameter decides the form, as ANTLR's choice between the two lists: a later untyped parameter of a typed list gets a missing
        /// AS (reported at the token behind its name, where ANTLR reports it), a later typed parameter of an untyped list keeps its
        /// parameterDeclMods token marked unexpected (reported at that token). A name missing behind a ',' is a missing identifier.
        /// </summary>
        private void ParseLambdaParameters(SeparatedSyntaxListBuilder<LambdaParameterSyntax> parameters)
        {
            bool? typed = null;
            while (true)
            {
                var identifier = EatIdentifier();
                XsGreenToken? asKeyword = null;
                XsGreenToken? modifier = null;
                XsGreenToken? constKeyword = null;
                TypeSyntax? type = null;
                if (!identifier.IsMissing && IsParameterDeclMod(CurrentKind))
                {
                    var mod = EatToken();
                    if (typed == false)
                    {
                        mod = mod.AsUnexpected();                                           // {|a, b AS INT|: ANTLR's error at the AS
                    }
                    if (mod.Kind == XsSyntaxKind.AS)
                    {
                        asKeyword = mod;
                    }
                    else
                    {
                        modifier = mod;
                    }
                    constKeyword = TryEatToken(XsSyntaxKind.CONST);
                    type = ParseType();
                }
                else if (typed == true && !identifier.IsMissing)
                {
                    asKeyword = XsGreenToken.Missing(XsSyntaxKind.AS);                      // {|a AS INT, b|: ANTLR's error behind b
                }
                typed ??= type != null;
                parameters.Add(XsSyntaxFactory.LambdaParameter(identifier, asKeyword, modifier, constKeyword, type));
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                parameters.AddSeparator(EatToken());
            }
        }

        /// <summary>
        /// XSharp.g4 1153 codeblockCode: eos statementBlock, after its EOS: the statements of a block lambda or multi-line codeblock
        /// up to the closing '}' at the start of a line (the block terminator, <paramref name="closeBrace"/>). The terminators of the
        /// blocks around it stay active and a member boundary ends it too (also in a field initializer, where no body is open), so
        /// a missing '}' never swallows the next member or the end line of an enclosing block. The closing brace is then missing
        /// and the statement around the lambda ends there (<see cref="EndStatementAtUnclosedBlock"/>).
        /// </summary>
        private StatementBlockSyntax ParseCodeblockBlock(out XsGreenToken closeBrace)
        {
            // XSharp.g4: codeblockCode (eos statementBlock)
            bool inTypeMember = _inTypeMember;
            var context = EnterBracketContext();     // the statements of a block lambda inside a query or a FOR header are no clause expressions
            var block = ParseBodyBlock(BodyKind.Lambda, kind => kind == XsSyntaxKind.RCURLY || IsAtMemberBoundary(inBody: true, inTypeMember));
            LeaveBracketContext(context);
            if (CurrentKind == XsSyntaxKind.RCURLY)
            {
                closeBrace = EatToken();
            }
            else
            {
                closeBrace = XsGreenToken.Missing(XsSyntaxKind.RCURLY);
                EndStatementAtUnclosedBlock();
            }
            return block;
        }

        /// <summary>
        /// XSharp.g4 1147..1164 codeblock alternatives 1 and 2: {|a, b| expr, expr}, {|| expr} and the same with '=&gt;'
        /// after the parameters ({|a| =&gt; a}, {|| =&gt; x}). When the line ends after the closing pipe or the '=&gt;' the codeblock is
        /// multi-line (codeblockCode: eos statementBlock, <see cref="ParseCodeblockBlock"/>): no expressions, Eos and Block. A head
        /// whose closing pipe is missing is not multi-line: it ends at the EOS with a missing '|' and '}'.
        /// </summary>
        private CodeblockExpressionSyntax ParseCodeblock()
        {
            // XSharp.g4: codeblock (alternatives 1 and 2)
            var openBrace = EatToken();
            var openPipe = EatToken();          // PIPE, or OR for {||
            var parameters = _pool.AllocateSeparated<LambdaParameterSyntax>();
            XsGreenToken? closePipe = null;
            if (openPipe.Kind == XsSyntaxKind.PIPE)
            {
                if (IsIdentifierAt(0))
                {
                    ParseLambdaParameters(parameters);                                     // lambdaParameterList: {|a, b|, {|a AS INT|, {|a REF INT|
                }
                closePipe = EatToken(XsSyntaxKind.PIPE);
            }
            // UDCSEP after the parameters (also after the single OR token of {||)
            var arrow = TryEatToken(XsSyntaxKind.UDCSEP);
            // multi-line only behind a complete head: a head without its closing pipe ('{|a' or '{|' at the end of the line) is a
            // truncated codeblock that ends at the EOS (missing '|' and '}'), not a block that takes the following lines
            if (CurrentKind == XsSyntaxKind.EOS && (openPipe.Kind == XsSyntaxKind.OR || closePipe is { IsMissing: false }))
            {
                var eos = EatToken();
                var block = ParseCodeblockBlock(out var blockClose);
                return XsSyntaxFactory.CodeblockExpression(openBrace, openPipe, _pool.ToListAndFree(parameters), closePipe, arrow, default, eos, block, blockClose);
            }
            var expressions = _pool.AllocateSeparated<ExpressionSyntax>();
            if (CurrentKind != XsSyntaxKind.RCURLY && !IsEndOfStatement)
            {
                ParseCodeblockExpressions(expressions);                                     // codeblockExprList (1164)
            }
            var closeBrace = EatToken(XsSyntaxKind.RCURLY);
            return XsSyntaxFactory.CodeblockExpression(openBrace, openPipe, _pool.ToListAndFree(parameters), closePipe, arrow, _pool.ToListAndFree(expressions), null, null, closeBrace);
        }

        /// <summary>
        /// XSharp.g4 1102..1106 literalArray: [&lt; datatype &gt;] { [e] [, [e]]* } with optional elements. At a '&lt;' the caller has
        /// checked the typed form with <see cref="IsTypedLiteralArrayAt"/>.
        /// </summary>
        private LiteralArrayExpressionSyntax ParseLiteralArray()
        {
            // XSharp.g4: literalArray
            XsGreenToken? lessThan = null;
            TypeSyntax? elementType = null;
            XsGreenToken? greaterThan = null;
            if (CurrentKind == XsSyntaxKind.LT)
            {
                lessThan = EatToken();
                elementType = ParseType();
                greaterThan = EatToken(XsSyntaxKind.GT);
            }
            var open = EatToken(XsSyntaxKind.LCURLY);
            var elements = ParseArguments(XsSyntaxKind.RCURLY, allowRefOut: false);
            var close = EatToken(XsSyntaxKind.RCURLY);
            return XsSyntaxFactory.LiteralArrayExpression(lessThan, elementType, greaterThan, open, elements, close);
        }

        /// <summary>
        /// The '&lt;' at <paramref name="offset"/> starts a typed literal array (XSharp.g4 literalArray: LT datatype GT
        /// LCURLY) only when a complete type, '&gt;' and '{' follow; otherwise it is the comparison operator. Speculative, nothing is
        /// consumed. '&gt;&gt;' is two GT tokens, so &lt;List&lt;INT&gt;&gt;{...} closes the generic arguments and then the element type.
        /// </summary>
        private bool IsTypedLiteralArrayAt(int offset)
        {
            if (PeekKind(offset) != XsSyntaxKind.LT)
            {
                return false;
            }
            int i = offset + 1;
            return ScanType(ref i) && PeekKind(i) == XsSyntaxKind.GT && PeekKind(i + 1) == XsSyntaxKind.LCURLY;
        }

        /// <summary>
        /// XSharp.g4 897 #stackAllocExpression ({InputStream.La(2) != LPAREN}? STACKALLOC expression): STACKALLOC (a soft keyword) is
        /// the operator when the token at <paramref name="offset"/> starts its operand: a typed literal array, a name (ID), a type
        /// keyword (DWORD[]{10}, ARRAY OF ...), a literal, '{', SELF or SUPER. Followed by '(' it is a call, at the end of the
        /// expression or before an operator it stays a name (R883.prg: LOCAL STACKALLOC := ..., ? STACKALLOC). A soft keyword
        /// after it is not taken as the operand, as in <see cref="TryParseCast"/>, because it usually continues the expression.
        /// </summary>
        private bool IsStackAllocOperandAt(int offset)
        {
            var next = PeekKind(offset);
            return next is XsSyntaxKind.ID or XsSyntaxKind.LCURLY or XsSyntaxKind.SELF or XsSyntaxKind.SUPER
                || IsTypeKeyword(next) || IsLiteral(next) || IsTypedLiteralArrayAt(offset);
        }

        /// <summary>
        /// The datatype at <paramref name="offset"/> is followed by '{': an array creation (XSharp.g4 primary #ctorCall with datatype
        /// #arrayOfType, ARRAY OF INT {5}). Speculative, nothing is consumed.
        /// </summary>
        private bool IsArrayCreationAt(int offset)
        {
            int i = offset;
            return ScanType(ref i) && PeekKind(i) == XsSyntaxKind.LCURLY;
        }

        /// <summary>
        /// The '[' at <paramref name="offset"/> starts one or more array ranks ('[' {','} ']') that are followed by '{': behind a
        /// type-like expression this is an array creation (XSharp.g4 primary #ctorCall with datatype #arrayDatatype: DWORD[]{10},
        /// List&lt;INT&gt;[]{2}).
        /// </summary>
        private bool IsArrayRanksBeforeBraceAt(int offset)
        {
            int i = offset;
            while (ScanArrayRank(ref i))
            {
            }
            return i > offset && PeekKind(i) == XsSyntaxKind.LCURLY;
        }

        /// <summary>
        /// The type form of a type-like expression in front of array ranks (see <see cref="IsTypeLike"/>): a name, a type keyword
        /// (a predefined type, as <see cref="ParseTypeName"/> makes it) or a dotted name; null for anything else (an element access).
        /// </summary>
        private static TypeSyntax? AsElementType(ExpressionSyntax expression)
            => expression is NameExpressionSyntax nameExpression && IsTypeKeyword(nameExpression.Identifier.Kind)
                ? XsSyntaxFactory.PredefinedType(nameExpression.Identifier)
                : AsName(expression);

        /// <summary>
        /// XSharp.g4 944 #ctorCall: datatype '{' argumentList '}' objectOrCollectioninitializer?, at the '{' behind the type. The
        /// initializer is taken only for a '{' directly behind the argument braces, on the same line.
        /// </summary>
        private ObjectCreationExpressionSyntax ParseObjectCreation(ExpressionSyntax type)
        {
            var open = EatToken(XsSyntaxKind.LCURLY);
            var arguments = ParseArguments(XsSyntaxKind.RCURLY, allowRefOut: true);
            var close = EatToken(XsSyntaxKind.RCURLY);
            // Init=objectOrCollectioninitializer?: only a '{' directly behind the argument braces, on the same line
            var initializer = CurrentKind == XsSyntaxKind.LCURLY && !close.IsMissing && !IsCodeblockOrLambdaAt(0)
                ? ParseObjectOrCollectionInitializer()
                : null;
            return XsSyntaxFactory.ObjectCreationExpression(type, open, arguments, close, initializer);
        }

        /// <summary>The '{' at <paramref name="offset"/> starts a codeblock ({|...|, {||) or a lambda ({ [params] =&gt;).</summary>
        private bool IsCodeblockOrLambdaAt(int offset)
            => PeekKind(offset + 1) is XsSyntaxKind.PIPE or XsSyntaxKind.OR || ScanLambdaHead(offset, out _);

        /// <summary>The name of a member initializer or anonymous type member (XSharp.g4 identifierName) followed by := or =.</summary>
        private bool IsNamedMemberAt(int offset)
            => (IsIdentifierLike(PeekKind(offset)) || IsTypeKeyword(PeekKind(offset))) && PeekKind(offset + 1) is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ;

        /// <summary>
        /// XSharp.g4 1004 objectOrCollectioninitializer: objectinitializer | collectioninitializer, at a '{'. As ANTLR tries
        /// objectinitializer first and takes it when it parses, the initializer is an object initializer when it is empty ({}) or
        /// every member is name := (or name =) (<see cref="AreAllNamedMembersAt"/>: decided from all members, not
        /// the first one); otherwise it is a collection initializer, whose elements may be assignments (Foo{}{ a := 1, 2 }: the
        /// collection initializer with the assignment a := 1, as ANTLR reads it, probe a02).
        /// </summary>
        private InitializerExpressionSyntax ParseObjectOrCollectionInitializer()
            => PeekKind(1) == XsSyntaxKind.RCURLY || AreAllNamedMembersAt(1) ? ParseObjectInitializer() : ParseCollectionInitializer();

        /// <summary>
        /// Speculative scan (nothing is consumed) of the members of an initializer whose first member starts at <paramref name="offset"/>
        /// (behind the '{'): every member at the top level of the braces is name := (or name =) (<see cref="IsNamedMemberAt"/>). The
        /// scan ends at the matching '}'; at an EOS or the end of the file (an unclosed initializer, or a block lambda inside it) it
        /// decides from the members seen so far.
        /// </summary>
        private bool AreAllNamedMembersAt(int offset)
        {
            if (!IsNamedMemberAt(offset))
            {
                return false;
            }
            int depth = 0;
            for (int i = offset; ; i++)
            {
                switch (PeekKind(i))
                {
                    case XsSyntaxKind.EOS:
                    case XsSyntaxKind.EndOfFileToken:
                        return true;
                    case XsSyntaxKind.LPAREN:
                    case XsSyntaxKind.LBRKT:
                    case XsSyntaxKind.LCURLY:
                        depth++;
                        break;
                    case XsSyntaxKind.RPAREN:
                    case XsSyntaxKind.RBRKT:
                        if (depth > 0)
                        {
                            depth--;
                        }
                        break;
                    case XsSyntaxKind.RCURLY:
                        if (depth == 0)
                        {
                            return true;
                        }
                        depth--;
                        break;
                    case XsSyntaxKind.COMMA:
                        if (depth == 0 && !IsNamedMemberAt(i + 1))
                        {
                            return false;
                        }
                        break;
                    case XsSyntaxKind.LT:
                        // The generic arguments of a name in a member value (B := Dictionary<ValueTuple<a, b>, c>{}) are skipped
                        // whole, by the rule that makes a name in an expression generic (IsAtGenericArgumentsInExpression); their
                        // commas are no member separators. A comparison (A := x < y, B := 1) is no generic argument list.
                        if (i > offset && IsIdentifierLike(PeekKind(i - 1)) && ScanTypeArgumentList(i, out int end) && IsGenericNameEndAt(end))
                        {
                            i = end - 1;
                        }
                        break;
                }
            }
        }

        /// <summary>
        /// XSharp.g4 1008 objectinitializer: '{' [memberinitializer {',' memberinitializer}] '}'; 1011 memberinitializer: identifierName
        /// assignoperator initializervalue. A member without its name or := gets missing tokens. Resync: the closing '}'.
        /// </summary>
        private ObjectInitializerExpressionSyntax ParseObjectInitializer()
        {
            EnsureStack();
            EnterLevel(InitializerLevels);       // nested initializers recurse without ParseSubExpression (MaxNestingDepth)
            try
            {
                return ParseObjectInitializerCore();
            }
            finally
            {
                LeaveLevel(InitializerLevels);
            }
        }

        private ObjectInitializerExpressionSyntax ParseObjectInitializerCore()
        {
            // XSharp.g4: objectinitializer
            var open = EatToken();
            var members = _pool.AllocateSeparated<MemberInitializerSyntax>();
            var context = EnterBracketContext();     // inside the braces no query clause ends: SELECT Foo{}{ A := (INT) select }
            if (CurrentKind != XsSyntaxKind.RCURLY && !IsEndOfStatement)
            {
                while (true)
                {
                    var name = IsTypeKeyword(CurrentKind) ? EatToken() : EatIdentifier();
                    var assign = CurrentKind is XsSyntaxKind.ASSIGN_OP or XsSyntaxKind.EQ ? EatToken() : XsGreenToken.Missing(XsSyntaxKind.ASSIGN_OP);
                    members.Add(XsSyntaxFactory.MemberInitializer(XsSyntaxFactory.IdentifierName(name), assign, ParseInitializerValue()));
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    members.AddSeparator(EatToken());
                }
            }
            LeaveBracketContext(context);
            var close = EatToken(XsSyntaxKind.RCURLY);
            return XsSyntaxFactory.ObjectInitializerExpression(open, _pool.ToListAndFree(members), close);
        }

        /// <summary>
        /// XSharp.g4 1014 initializervalue: objectOrCollectioninitializer | expression. A '{' starts a nested initializer unless it
        /// starts a codeblock or lambda (which the initializer alternatives cannot match).
        /// </summary>
        private ExpressionSyntax ParseInitializerValue()
            => CurrentKind == XsSyntaxKind.LCURLY && !IsCodeblockOrLambdaAt(0) ? ParseObjectOrCollectionInitializer() : ParseExpression();

        /// <summary>
        /// XSharp.g4 1025 collectioninitializer and 1018 complexInitExpr: '{' initializerMember {',' initializerMember} '}';
        /// 1021 initializerMember: complexInitExpr | expression. An element that starts with '{' is a nested collection initializer
        /// unless it is empty ({}, a literal array: complexInitExpr needs a member), has an omitted element ({1, , 2}, a literal array as
        /// well: <see cref="HasOmittedElementAt"/>) or is a codeblock or lambda. A missing element is a missing name. Resync: the closing '}'.
        /// </summary>
        private CollectionInitializerExpressionSyntax ParseCollectionInitializer()
        {
            EnsureStack();
            EnterLevel(InitializerLevels);       // nested initializers recurse without ParseSubExpression (MaxNestingDepth)
            try
            {
                return ParseCollectionInitializerCore();
            }
            finally
            {
                LeaveLevel(InitializerLevels);
            }
        }

        private CollectionInitializerExpressionSyntax ParseCollectionInitializerCore()
        {
            // XSharp.g4: collectioninitializer / complexInitExpr
            var open = EatToken();
            var elements = _pool.AllocateSeparated<ExpressionSyntax>();
            var context = EnterBracketContext();     // inside the braces no query clause ends: SELECT Foo{}{ (INT) select }
            while (true)
            {
                if (CurrentKind is XsSyntaxKind.COMMA or XsSyntaxKind.RCURLY || IsEndOfStatement)
                {
                    elements.Add(CreateMissingName());
                }
                else if (CurrentKind == XsSyntaxKind.LCURLY && PeekKind(1) != XsSyntaxKind.RCURLY && !IsCodeblockOrLambdaAt(0) && !HasOmittedElementAt(0))
                {
                    elements.Add(ParseCollectionInitializer());
                }
                else
                {
                    elements.Add(ParseExpression());
                }
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    break;
                }
                elements.AddSeparator(EatToken());
            }
            LeaveBracketContext(context);
            var close = EatToken(XsSyntaxKind.RCURLY);
            return XsSyntaxFactory.CollectionInitializerExpression(open, _pool.ToListAndFree(elements), close);
        }

        /// <summary>
        /// Speculative scan (nothing is consumed): the braces that open at <paramref name="offset"/> have an omitted element ({1, , 2},
        /// {, 1}, {1, }), which only XSharp.g4 literalArray allows. False for braces that are not closed.
        /// </summary>
        private bool HasOmittedElementAt(int offset)
        {
            int depth = 0;
            bool omitted = false;
            for (int i = offset; ; i++)
            {
                switch (PeekKind(i))
                {
                    case XsSyntaxKind.LCURLY:
                    case XsSyntaxKind.LPAREN:
                    case XsSyntaxKind.LBRKT:
                        depth++;
                        omitted |= depth == 1 && PeekKind(i + 1) == XsSyntaxKind.COMMA;
                        break;
                    case XsSyntaxKind.RCURLY:
                    case XsSyntaxKind.RPAREN:
                    case XsSyntaxKind.RBRKT:
                        if (--depth == 0)
                        {
                            return omitted;
                        }
                        break;
                    case XsSyntaxKind.COMMA when depth == 1:
                        omitted |= PeekKind(i + 1) is XsSyntaxKind.COMMA or XsSyntaxKind.RCURLY;
                        break;
                    case XsSyntaxKind.EOS when depth == 1 || IsEntityKeywordAt(i + 1):      // a block lambda has several lines
                    case XsSyntaxKind.EndOfFileToken:
                        return false;
                }
            }
        }

        /// <summary>
        /// XSharp.g4 1111 anonType: CLASS '{' [anonMember {',' anonMember}] '}'; 1114 anonMember: identifierName assignoperator
        /// expression | expression (the named form first, as ANTLR tries it first). Resync: the closing '}'.
        /// </summary>
        private AnonymousObjectCreationExpressionSyntax ParseAnonymousType()
        {
            // XSharp.g4: primary #anonTypeExpression (anonType)
            var classKeyword = EatToken();
            var open = EatToken();
            var members = _pool.AllocateSeparated<AnonymousMemberSyntax>();
            var context = EnterBracketContext();     // inside the braces no query clause ends: SELECT CLASS { A := (INT) select }
            if (CurrentKind != XsSyntaxKind.RCURLY && !IsEndOfStatement)
            {
                while (true)
                {
                    IdentifierNameSyntax? name = null;
                    XsGreenToken? assign = null;
                    if (IsNamedMemberAt(0))
                    {
                        name = XsSyntaxFactory.IdentifierName(EatToken());
                        assign = EatToken();
                    }
                    members.Add(XsSyntaxFactory.AnonymousMember(name, assign, ParseExpression()));
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    members.AddSeparator(EatToken());
                }
            }
            LeaveBracketContext(context);
            var close = EatToken(XsSyntaxKind.RCURLY);
            return XsSyntaxFactory.AnonymousObjectCreationExpression(classKeyword, open, _pool.ToListAndFree(members), close);
        }

        /// <summary>
        /// XSharp.g4 1079 (datatype): ARRAY OF typeName, a tuple type (#tupleDatatype, <see cref="ParseTupleType"/>), or typeName
        /// followed by at most one suffix (PTR, one or more ranks, or ?). Returns a missing name when no type starts here.
        /// </summary>
        internal TypeSyntax ParseType()
        {
            EnsureStack();
            if (IsTupleTypeStart(0))
            {
                return ParseTupleType();
            }
            if (CurrentKind == XsSyntaxKind.ARRAY && PeekKind(1) == XsSyntaxKind.OF)
            {
                // #arrayOfType: no suffix after the element type
                var arrayKeyword = EatToken();
                var ofKeyword = EatToken();
                return XsSyntaxFactory.ArrayOfType(arrayKeyword, ofKeyword, ParseTypeName());
            }
            var type = ParseTypeName();
            switch (CurrentKind)
            {
                case XsSyntaxKind.PTR:                                                      // #ptrDatatype
                    return XsSyntaxFactory.PointerType(type, EatToken());
                case XsSyntaxKind.QMARK:                                                    // #nullableDatatype
                    return XsSyntaxFactory.NullableType(type, EatToken());
                case XsSyntaxKind.LBRKT or XsSyntaxKind.BRACKETED_STRING_CONST when IsAtArrayRank():   // #arrayDatatype
                    {
                        var ranks = _pool.Allocate<ArrayRankSpecifierSyntax>();
                        while (IsAtArrayRank())
                        {
                            ranks.Add(ParseArrayRankSpecifier());
                        }
                        return XsSyntaxFactory.ArrayType(type, _pool.ToListAndFree(ranks));
                    }
                default:
                    return type;
            }
        }

        /// <summary>
        /// A tuple type starts at <paramref name="offset"/> (XSharp.g4 tupleType): TUPLE followed by '(' or '{', or '(' (the form
        /// without the keyword). TUPLE followed by anything else is a name (Tuple&lt;INT, STRING&gt;, System.Tuple).
        /// </summary>
        private bool IsTupleTypeStart(int offset)
            => PeekKind(offset) == XsSyntaxKind.LPAREN
                || (PeekKind(offset) == XsSyntaxKind.TUPLE && PeekKind(offset + 1) is XsSyntaxKind.LPAREN or XsSyntaxKind.LCURLY);

        /// <summary>
        /// XSharp.g4 1120 tupleType: TUPLE '(' tupleTypeElement {',' tupleTypeElement} ')' | TUPLE '{' ... '}' | '(' tupleTypeElement ','
        /// tupleTypeElement {',' tupleTypeElement} ')'; 1125 tupleTypeElement: [identifierName AS] datatype. The form without the keyword
        /// needs two elements: behind a single one the ',' is missing (ANTLR reports it too). No suffix follows (datatype #tupleDatatype
        /// has none). The caller checked <see cref="IsTupleTypeStart"/>. Resync: the closing ')' or '}'.
        /// </summary>
        private TupleTypeSyntax ParseTupleType()
        {
            EnterLevel(TupleTypeLevels);       // for each tuple type (MaxNestingDepth)
            try
            {
                return ParseTupleTypeCore();
            }
            finally
            {
                LeaveLevel(TupleTypeLevels);
            }
        }

        private TupleTypeSyntax ParseTupleTypeCore()
        {
            // XSharp.g4: datatype #tupleDatatype (tupleType)
            var tupleKeyword = CurrentKind == XsSyntaxKind.TUPLE ? EatToken() : null;
            var open = EatToken();
            var closeKind = open.Kind == XsSyntaxKind.LCURLY ? XsSyntaxKind.RCURLY : XsSyntaxKind.RPAREN;
            var elements = _pool.AllocateSeparated<TupleTypeElementSyntax>();
            while (true)
            {
                elements.Add(ParseTupleTypeElement());
                if (CurrentKind != XsSyntaxKind.COMMA)
                {
                    if (tupleKeyword == null && elements.Count == 1)
                    {
                        // the form without the keyword: Elements+=tupleTypeElement COMMA Elements+=tupleTypeElement
                        elements.AddSeparator(XsGreenToken.Missing(XsSyntaxKind.COMMA));
                        elements.Add(XsSyntaxFactory.TupleTypeElement(null, null, CreateMissingIdentifierName()));
                    }
                    break;
                }
                elements.AddSeparator(EatToken());
            }
            var close = EatToken(closeKind);
            return XsSyntaxFactory.TupleType(tupleKeyword, open, _pool.ToListAndFree(elements), close);
        }

        /// <summary>XSharp.g4 1125 tupleTypeElement: [identifierName AS] datatype.</summary>
        private TupleTypeElementSyntax ParseTupleTypeElement()
        {
            if ((IsIdentifierLike(CurrentKind) || IsTypeKeyword(CurrentKind)) && PeekKind(1) == XsSyntaxKind.AS)
            {
                var identifier = EatToken();
                var asKeyword = EatToken();
                return XsSyntaxFactory.TupleTypeElement(identifier, asKeyword, ParseType());
            }
            return XsSyntaxFactory.TupleTypeElement(null, null, ParseType());
        }

        /// <summary>Speculative scan of a tuple type (<see cref="ParseTupleType"/> without errors) at <paramref name="i"/>; true and past it, or false.</summary>
        private bool ScanTupleType(ref int i)
        {
            // as ParseTupleType (MaxNestingDepth); without the keyword the '(' is mostly a parenthesized expression, which is asked at
            // every '(' of ((((x)))) for a cast: no more levels than the parse of the expression takes
            int levels = PeekKind(i) == XsSyntaxKind.TUPLE ? TupleTypeLevels : ExpressionLevels;
            EnterLevel(levels, i);
            try
            {
                return ScanTupleTypeCore(ref i);
            }
            finally
            {
                LeaveLevel(levels);
            }
        }

        private bool ScanTupleTypeCore(ref int i)
        {
            bool keyword = PeekKind(i) == XsSyntaxKind.TUPLE;
            if (keyword)
            {
                i++;
            }
            var closeKind = PeekKind(i) == XsSyntaxKind.LCURLY ? XsSyntaxKind.RCURLY : XsSyntaxKind.RPAREN;
            i++;
            int count = 0;
            while (true)
            {
                if ((IsIdentifierLike(PeekKind(i)) || IsTypeKeyword(PeekKind(i))) && PeekKind(i + 1) == XsSyntaxKind.AS)
                {
                    i += 2;
                }
                if (!ScanType(ref i))
                {
                    return false;
                }
                count++;
                if (PeekKind(i) != XsSyntaxKind.COMMA)
                {
                    break;
                }
                i++;
            }
            if (PeekKind(i) != closeKind || (!keyword && count < 2))
            {
                return false;
            }
            i++;
            return true;
        }

        /// <summary>
        /// '[' followed by ',' or ']', or a VO bracketed string that is a rank (<see cref="IsBracketedStringRank"/>). Anything else
        /// after '[' is not a rank (for example the accessor attributes in PROPERTY P AS LOGIC [NODEBUG] GET ...), so it is left
        /// for the caller.
        /// </summary>
        private bool IsAtArrayRank()
            => CurrentKind == XsSyntaxKind.LBRKT ? PeekKind(1) is XsSyntaxKind.COMMA or XsSyntaxKind.RBRKT : IsBracketedStringRank(CurrentToken);

        /// <summary>
        /// XSharp.g4 1089 arrayRank: String=BRACKETED_STRING_CONST. In VO the lexer makes '[' behind most tokens other than a name,
        /// ')', '}' and ']' the start of a bracketed string, so the ranks of List&lt;INT&gt;[] are one token "[]". Only a string of
        /// commas and white space is taken as a rank (the compiler rejects any other character in it); a bracketed string with other
        /// text after a type (accessor attributes [NODEBUG]) is left for the caller.
        /// </summary>
        private static bool IsBracketedStringRank(XsGreenToken token)
        {
            if (token.Kind != XsSyntaxKind.BRACKETED_STRING_CONST)
            {
                return false;
            }
            var text = token.Text;
            if (text.Length < 2 || text[0] != '[' || text[text.Length - 1] != ']')
            {
                return false;
            }
            for (int i = 1; i < text.Length - 1; i++)
            {
                if (text[i] != ',' && !char.IsWhiteSpace(text[i]))
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>Speculative scan of one array rank (see <see cref="IsAtArrayRank"/>) at <paramref name="i"/>; true and past it, or false.</summary>
        private bool ScanArrayRank(ref int i)
        {
            if (IsBracketedStringRank(PeekToken(i)))
            {
                i++;
                return true;
            }
            if (PeekKind(i) != XsSyntaxKind.LBRKT || PeekKind(i + 1) is not (XsSyntaxKind.COMMA or XsSyntaxKind.RBRKT))
            {
                return false;
            }
            int j = i + 1;
            while (PeekKind(j) == XsSyntaxKind.COMMA)
            {
                j++;
            }
            if (PeekKind(j) != XsSyntaxKind.RBRKT)
            {
                return false;
            }
            i = j + 1;
            return true;
        }

        /// <summary>XSharp.g4 1087 arrayRank: '[' {','} ']' | BRACKETED_STRING_CONST (VO, <see cref="IsBracketedStringRank"/>).</summary>
        private ArrayRankSpecifierSyntax ParseArrayRankSpecifier()
        {
            if (CurrentKind == XsSyntaxKind.BRACKETED_STRING_CONST)
            {
                return XsSyntaxFactory.ArrayRankSpecifier(EatToken(), default, null);
            }
            var open = EatToken();
            var commas = _pool.Allocate<XsGreenToken>();
            while (CurrentKind == XsSyntaxKind.COMMA)
            {
                commas.Add(EatToken());
            }
            var close = EatToken(XsSyntaxKind.RBRKT);
            return XsSyntaxFactory.ArrayRankSpecifier(open, _pool.ToListAndFree(commas), close);
        }

        /// <summary>XSharp.g4 1091 typeName: nativeType | xbaseType | name.</summary>
        private TypeSyntax ParseTypeName()
        {
            EnsureStack();
            var kind = CurrentKind;
            if (IsTypeKeyword(kind) && !IsDottedNameAfterKeyword())
            {
                return XsSyntaxFactory.PredefinedType(EatToken());
            }
            if (IsIdentifierLike(kind) || IsTypeKeyword(kind))
            {
                return ParseName();
            }
            return CreateMissingIdentifierName();
        }

        /// <summary>
        /// XSharp.g4 1215 identifier also accepts a type keyword ({!AllowTypeAsNumber}?), so a type keyword followed by
        /// '.' and a name is the start of a dotted name rather than a predefined type.
        /// </summary>
        private bool IsDottedNameAfterKeyword()
            => PeekKind(1) == XsSyntaxKind.DOT && (IsIdentifierLike(PeekKind(2)) || IsKeyword(PeekKind(2)));

        /// <summary>
        /// XSharp.g4 1052 name: name '.' simpleName | aliasedName; 1056 aliasedName: (GLOBAL | identifierName) '::' simpleName.
        /// The alias takes one simple name and is the leftmost part of the dotted name: GLOBAL::System.String is
        /// QualifiedName(AliasQualifiedName(GLOBAL, System), String), as in Roslyn.
        /// </summary>
        private NameSyntax ParseName()
        {
            NameSyntax name;
            if (PeekKind(1) == XsSyntaxKind.COLONCOLON)
            {
                var alias = EatToken();
                var colonColon = EatToken();
                var target = IsIdentifierLike(CurrentKind) || IsTypeKeyword(CurrentKind) ? ParseSimpleName() : CreateMissingIdentifierName();
                name = XsSyntaxFactory.AliasQualifiedName(alias, colonColon, target);
            }
            else
            {
                name = ParseSimpleName();
            }
            while (CurrentKind == XsSyntaxKind.DOT && (IsIdentifierLike(PeekKind(1)) || IsKeyword(PeekKind(1))))
            {
                var dot = EatToken();
                name = XsSyntaxFactory.QualifiedName(name, dot, ParseSimpleName());
            }
            return name;
        }

        /// <summary>XSharp.g4 1052 name, or a missing name when no name starts here (NAMESPACE and USING at the end of the line).</summary>
        private NameSyntax ParseNameOrMissing()
            => IsIdentifierLike(CurrentKind) || IsTypeKeyword(CurrentKind) ? ParseName() : CreateMissingIdentifierName();

        /// <summary>XSharp.g4 1060 simpleName: identifier [genericArgumentList]. In a type '&lt;' always opens generic arguments.</summary>
        private NameSyntax ParseSimpleName()
        {
            var identifier = EatToken();
            return CurrentKind == XsSyntaxKind.LT
                ? XsSyntaxFactory.GenericName(identifier, ParseTypeArgumentList())
                : XsSyntaxFactory.IdentifierName(identifier);
        }

        /// <summary>
        /// XSharp.g4 1064 genericArgumentList: '&lt;' datatype {',' datatype} '&gt;' (or only commas for an unbound generic
        /// type, <see cref="OmittedTypeArgumentSyntax"/>; an argument left out next to a given one is a missing name). The list closes on one GT: the lexer gives two GT tokens
        /// for '&gt;&gt;', and they are never merged here.
        /// </summary>
        private TypeArgumentListSyntax ParseTypeArgumentList()
        {
            EnterLevel(TypeArgumentLevels);       // for each generic argument list (MaxNestingDepth)
            try
            {
                return ParseTypeArgumentListCore();
            }
            finally
            {
                LeaveLevel(TypeArgumentLevels);
            }
        }

        private TypeArgumentListSyntax ParseTypeArgumentListCore()
        {
            var lessThan = EatToken();
            var arguments = _pool.AllocateSeparated<TypeSyntax>();
            if (ScanOmittedTypeArguments(0, out _))
            {
                arguments.Add(XsSyntaxFactory.OmittedTypeArgument(s_omittedExpressionToken));
                while (CurrentKind == XsSyntaxKind.COMMA)
                {
                    arguments.AddSeparator(EatToken());
                    arguments.Add(XsSyntaxFactory.OmittedTypeArgument(s_omittedExpressionToken));
                }
            }
            else if (CurrentKind != XsSyntaxKind.GT)
            {
                while (true)
                {
                    arguments.Add(CurrentKind == XsSyntaxKind.COMMA ? CreateMissingIdentifierName() : ParseType());
                    if (CurrentKind != XsSyntaxKind.COMMA)
                    {
                        break;
                    }
                    arguments.AddSeparator(EatToken());
                    if (CurrentKind == XsSyntaxKind.GT)
                    {
                        arguments.Add(CreateMissingIdentifierName());
                        break;
                    }
                }
            }
            var greaterThan = EatToken(XsSyntaxKind.GT);
            return XsSyntaxFactory.TypeArgumentList(lessThan, _pool.ToListAndFree(arguments), greaterThan);
        }

        /// <summary>
        /// The commas of an unbound generic type (Dictionary&lt;,&gt;) start at <paramref name="offset"/>: one or more, up to the '&gt;',
        /// whose offset is <paramref name="end"/>. Nothing is consumed.
        /// </summary>
        private bool ScanOmittedTypeArguments(int offset, out int end)
        {
            end = offset;
            while (PeekKind(end) == XsSyntaxKind.COMMA)
            {
                end++;
            }
            return end > offset && PeekKind(end) == XsSyntaxKind.GT;
        }

        /// <summary>
        /// Speculative scan (nothing is consumed) of a generic argument list that starts with the '&lt;' at
        /// <paramref name="offset"/> (relative to the current token). True when the scan reaches the matching '&gt;';
        /// <paramref name="end"/> is then the offset of the token after it.
        /// By design (the same rule as C#), F(a &lt; b, c &gt; (d)) is read as a call of the generic method a&lt;b, c&gt; with
        /// argument (d): the scan reaches '&gt;' and '(' may follow a generic name. F(a &lt; b, c &gt; d) stays two comparisons, and so does
        /// F(a &lt; b, c &gt; (INT) d) (<see cref="IsGenericNameEndAt"/>).
        /// </summary>
        internal bool ScanTypeArgumentList(int offset, out int end)
        {
            end = offset;
            if (PeekKind(offset) != XsSyntaxKind.LT)
            {
                return false;
            }
            int i = offset + 1;
            if (ScanOmittedTypeArguments(i, out int close))
            {
                i = close;
            }
            else if (PeekKind(i) != XsSyntaxKind.GT)
            {
                EnterLevel(TypeArgumentLevels, offset);       // as ParseTypeArgumentList (MaxNestingDepth)
                try
                {
                    while (true)
                    {
                        if (!ScanType(ref i))
                        {
                            return false;
                        }
                        if (PeekKind(i) != XsSyntaxKind.COMMA)
                        {
                            break;
                        }
                        i++;
                    }
                }
                finally
                {
                    LeaveLevel(TypeArgumentLevels);
                }
                if (PeekKind(i) != XsSyntaxKind.GT)
                {
                    return false;
                }
            }
            end = i + 1;
            return true;
        }

        /// <summary>Speculative scan of a datatype (the forms <see cref="ParseType"/> accepts without errors).</summary>
        private bool ScanType(ref int i)
        {
            EnsureStack();
            if (IsTupleTypeStart(i))
            {
                return ScanTupleType(ref i);
            }
            if (PeekKind(i) == XsSyntaxKind.ARRAY && PeekKind(i + 1) == XsSyntaxKind.OF)
            {
                i += 2;
                return ScanTypeName(ref i);
            }
            if (!ScanTypeName(ref i))
            {
                return false;
            }
            switch (PeekKind(i))
            {
                case XsSyntaxKind.PTR:
                case XsSyntaxKind.QMARK:
                    i++;
                    break;
                case XsSyntaxKind.LBRKT:
                case XsSyntaxKind.BRACKETED_STRING_CONST:
                    while (ScanArrayRank(ref i))
                    {
                    }
                    break;
            }
            return true;
        }

        private bool ScanTypeName(ref int i)
        {
            var kind = PeekKind(i);
            bool dotted = PeekKind(i + 1) == XsSyntaxKind.DOT && (IsIdentifierLike(PeekKind(i + 2)) || IsKeyword(PeekKind(i + 2)));
            if (IsTypeKeyword(kind) && !dotted)
            {
                i++;
                return true;
            }
            if (!IsIdentifierLike(kind) && !IsTypeKeyword(kind))
            {
                return false;
            }
            if (PeekKind(i + 1) == XsSyntaxKind.COLONCOLON)
            {
                i += 2;
                if (!IsIdentifierLike(PeekKind(i)) && !IsTypeKeyword(PeekKind(i)))
                {
                    return false;
                }
            }
            while (true)
            {
                i++;                                                                        // the identifier
                if (PeekKind(i) == XsSyntaxKind.LT)
                {
                    if (!ScanTypeArgumentList(i, out int end))
                    {
                        return false;
                    }
                    i = end;
                }
                if (PeekKind(i) != XsSyntaxKind.DOT || !(IsIdentifierLike(PeekKind(i + 1)) || IsKeyword(PeekKind(i + 1))))
                {
                    return true;
                }
                i++;                                                                        // the dot
            }
        }

        /// <summary>
        /// The tokens after a generic argument list that make a name in an expression a generic name (XSharp.g4 950
        /// simpleName with genericArgumentList): Type{...}, Method&lt;T&gt;(...), Type&lt;T&gt;.Member, and the end of an argument
        /// or statement; also AS (C623 <c>LOCAL list := List&lt;STRING&gt; AS List&lt;STRING&gt;</c>, the generic name as
        /// a declarator's value in front of its AS clause: AS cannot start an operand, so the comparison reading has no right side).
        /// Anything else keeps '&lt;' a comparison.
        /// </summary>
        private static bool IsGenericNameFollower(XsSyntaxKind kind)
            => kind is XsSyntaxKind.LCURLY or XsSyntaxKind.LPAREN or XsSyntaxKind.DOT or XsSyntaxKind.COLON or XsSyntaxKind.RPAREN
                or XsSyntaxKind.COMMA or XsSyntaxKind.EOS or XsSyntaxKind.EndOfFileToken or XsSyntaxKind.AS;

        /// <summary>
        /// The token at <paramref name="offset"/>, behind a generic argument list, makes the name in front of the list a generic name
        /// (<see cref="IsGenericNameFollower"/>). A '(' does not when it starts a cast, whose operand no argument list can have behind it:
        /// IIF(a &lt; b, c &gt; (INT) d, x) has two comparisons.
        /// </summary>
        private bool IsGenericNameEndAt(int offset)
        {
            if (!IsGenericNameFollower(PeekKind(offset)))
            {
                return false;
            }
            int end = offset + 1;
            if (PeekKind(offset) != XsSyntaxKind.LPAREN || !ScanType(ref end) || PeekKind(end) != XsSyntaxKind.RPAREN)
            {
                return true;
            }
            var operand = PeekKind(end + 1);
            if (IsIdentifierLike(operand) && operand != XsSyntaxKind.ID)
            {
                // a soft keyword can continue the clause (FOR i := a<b, c>(d) TO 10) unless the brackets end behind it (c > (T) record)
                bool isOperand = PeekKind(end + 2) is XsSyntaxKind.RPAREN or XsSyntaxKind.RBRKT or XsSyntaxKind.RCURLY or XsSyntaxKind.COMMA
                    || (end == offset + 2 && IsTypeKeyword(PeekKind(offset + 1)));
                return !isOperand || !IsCastOperandAt(end + 1);
            }
            return CanFollowOperand(operand) && operand != XsSyntaxKind.LCURLY;
        }

        /// <summary>True when the current token is '&lt;' and starts generic arguments of the name before it (see <see cref="ScanTypeArgumentList"/>).</summary>
        private bool IsAtGenericArgumentsInExpression()
            => CurrentKind == XsSyntaxKind.LT && ScanTypeArgumentList(0, out int end)
                && (IsGenericNameEndAt(end) || IsArrayRanksBeforeBraceAt(end));       // List<INT>[]{2}: an array creation

        /// <summary>The name form of a type-like expression (Name, a.b, a.b&lt;T&gt;), or null when it is not one.</summary>
        private static NameSyntax? AsName(ExpressionSyntax expression)
        {
            // The dotted members are collected in a loop down the left side and the qualified name is built from the inside
            // out, not by a recursion (a dotted name of thousands of parts adds no nesting level)
            System.Collections.Generic.Stack<MemberAccessExpressionSyntax>? members = null;
            while (expression is MemberAccessExpressionSyntax member)
            {
                if (member.Kind != XsSyntaxKind.DotMemberAccessExpression || member.OperatorToken.Kind != XsSyntaxKind.DOT)
                {
                    return null;
                }
                (members ??= new System.Collections.Generic.Stack<MemberAccessExpressionSyntax>()).Push(member);
                expression = member.Expression;
            }
            NameSyntax? result = expression switch
            {
                NameSyntax name => name,
                NameExpressionSyntax nameExpression when IsIdentifierLike(nameExpression.Identifier.Kind) => XsSyntaxFactory.IdentifierName(nameExpression.Identifier),
                _ => null,
            };
            while (result != null && members?.Count > 0)
            {
                var member = members.Pop();
                // the member is a plain name or a generic name (a late-bound .&Name is no name, nor a static member Type.:Member)
                NameSyntax? right = member.Name switch
                {
                    NameExpressionSyntax nameExpression => XsSyntaxFactory.IdentifierName(nameExpression.Identifier),
                    GenericNameSyntax genericName => genericName,
                    _ => null,
                };
                result = right == null ? null : XsSyntaxFactory.QualifiedName(result, member.OperatorToken, right);
            }
            return result;
        }

        private static IdentifierNameSyntax CreateMissingIdentifierName() => XsSyntaxFactory.IdentifierName(XsGreenToken.Missing(XsSyntaxKind.ID));
    }
}
