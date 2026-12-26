//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using Microsoft.CodeAnalysis;
using Microsoft.CodeAnalysis.CSharp;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Antlr4.Runtime;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Bridge
{
    using XSharp.Syntax.InternalSyntax;
    using CoreSyntax = Microsoft.CodeAnalysis.Syntax.InternalSyntax;

    /// <summary>The bridge for expressions (XSharp.g4 expression, primary, boundExpression, aliasExpression, argument lists, codeblocks).</summary>
    internal sealed partial class ContextBridge
    {
        // XSharp.g4 literalValue
        private static readonly HashSet<int> s_literal = new HashSet<int>
        {
            XSharpLexer.TRUE_CONST, XSharpLexer.FALSE_CONST, XSharpLexer.CHAR_CONST, XSharpLexer.STRING_CONST, XSharpLexer.ESCAPED_STRING_CONST,
            XSharpLexer.INTERPOLATED_STRING_CONST, XSharpLexer.INCOMPLETE_STRING_CONST, XSharpLexer.BRACKETED_STRING_CONST, XSharpLexer.SYMBOL_CONST,
            XSharpLexer.HEX_CONST, XSharpLexer.BIN_CONST, XSharpLexer.BINARY_CONST, XSharpLexer.REAL_CONST, XSharpLexer.INT_CONST, XSharpLexer.INVALID_NUMBER,
            XSharpLexer.DATE_CONST, XSharpLexer.DATETIME_CONST, XSharpLexer.NIL, XSharpLexer.NULL, XSharpLexer.NULL_ARRAY, XSharpLexer.NULL_CODEBLOCK,
            XSharpLexer.NULL_DATE, XSharpLexer.NULL_OBJECT, XSharpLexer.NULL_PSZ, XSharpLexer.NULL_PTR, XSharpLexer.NULL_STRING, XSharpLexer.NULL_SYMBOL,
            XSharpLexer.NULL_FOX,
        };

        /// <summary>A <c>primary</c> alternative inside a <c>primaryExpression</c>.</summary>
        private (XP.PrimaryExpressionContext Outer, T Inner) Primary<T>(ParserRuleContext parent) where T : XP.PrimaryContext
        {
            var outer = Enter<XP.PrimaryExpressionContext>(parent);
            var inner = Enter<T>(outer);
            outer.Expr = inner;
            return (outer, inner);
        }

        private XP.ExpressionContext Done<T>(XP.PrimaryExpressionContext outer, T inner) where T : ParserRuleContext
        {
            Exit(inner);
            PlainWrapper(outer);
            return Exit(outer);
        }

        /// <summary>
        /// XSharp.g4 #binaryExpression with the binary expressions on its left side: a + b + c + ... is as deep as it has operators, so it
        /// is built by a loop, as the parser, ANTLR and the binder handle it (thousands of operators in generated code are no nesting).
        /// </summary>
        private XP.ExpressionContext Binary(ParserRuleContext parent, BinaryExpressionSyntax outermost)
        {
            int at = _pos;      // all of them start at the leftmost operand
            var open = new Stack<(XP.BinaryExpressionContext Context, BinaryExpressionSyntax Node)>();
            for (var node = outermost; ; node = (BinaryExpressionSyntax)node.Left)
            {
                var ctx = Origin(Enter<XP.BinaryExpressionContext>(parent), node, at);
                open.Push((ctx, node));
                parent = ctx;
                if (node.Left is not BinaryExpressionSyntax left || TypeOf(left.OperatorToken) == XSharpLexer.ALIAS)
                {
                    ctx.Left = ChildExpr(ctx, node.Left);
                    break;
                }
            }
            while (true)
            {
                var (ctx, b) = open.Pop();
                if ((XsSyntaxKind)b.OperatorToken.RawKind == XsSyntaxKind.RSHIFT)
                {
                    // '>' '>' (one RSHIFT token in the new tree): Op=GT Gt=GT
                    ctx.Op = MatchPairFirst(ctx, b.OperatorToken);
                    ctx.Gt = MatchPairSecond(ctx);
                }
                else
                {
                    ctx.Op = Match(ctx, b.OperatorToken);
                }
                ctx.Right = ChildExpr(ctx, b.Right);
                var done = Exit(ctx);
                if (open.Count == 0)
                {
                    return done;
                }
                open.Peek().Context.Left = Child(done, b, at);
            }
        }

        /// <summary>XSharp.g4 <c>expression</c>.</summary>
        private XP.ExpressionContext Expr(ParserRuleContext parent, ExpressionSyntax expr)
        {
            // deep input: InsufficientExecutionStackException, an error in the compiler (CompilerBridge.TryParse)
            System.Runtime.CompilerServices.RuntimeHelpers.EnsureSufficientExecutionStack();
            switch (expr)
            {
                case BinaryExpressionSyntax b when TypeOf(b.OperatorToken) == XSharpLexer.ALIAS:
                    return Aliased(parent, b);
                case BinaryExpressionSyntax b:
                    return Binary(parent, b);
                case AssignmentExpressionSyntax a:
                    {
                        var ctx = Origin(Enter<XP.AssignmentExpressionContext>(parent), a, _pos);
                        ctx.Left = ChildExpr(ctx, a.Left);
                        ctx.Op = Match(ctx, a.OperatorToken);
                        ctx.Right = ChildExpr(ctx, a.Right);
                        return Exit(ctx);
                    }
                case UnaryExpressionSyntax u when TypeOf(u.OperatorToken) == XSharpLexer.AMP:
                    return Macro(parent, u);
                case UnaryExpressionSyntax u:
                    {
                        var ctx = Origin(Enter<XP.PrefixExpressionContext>(parent), u, _pos);
                        ctx.Op = Match(ctx, u.OperatorToken);
                        ctx.Expr = ChildExpr(ctx, u.Operand);
                        return Exit(ctx);
                    }
                case PostfixUnaryExpressionSyntax p:
                    {
                        var ctx = Origin(Enter<XP.PostfixExpressionContext>(parent), p, _pos);
                        ctx.Expr = ChildExpr(ctx, p.Operand);
                        ctx.Op = Match(ctx, p.OperatorToken);
                        return Exit(ctx);
                    }
                case AwaitExpressionSyntax aw:
                    {
                        var ctx = Origin(Enter<XP.AwaitExpressionContext>(parent), aw, _pos);
                        ctx.Op = Match(ctx, aw.AwaitKeyword);
                        ctx.Expr = ChildExpr(ctx, aw.Expression);
                        return Exit(ctx);
                    }
                case InvocationExpressionSyntax inv:
                    return Invocation(parent, inv);
                case MemberAccessExpressionSyntax m when m.Name is UnaryExpressionSyntax late && TypeOf(late.OperatorToken) == XSharpLexer.AMP:
                    {
                        // Left=expression Op=(DOT|COLON|DOTCOLON) AMP (Name=identifierName | LPAREN Right=expression RPAREN) #accessMemberLate
                        var ctx = Origin(Enter<XP.AccessMemberLateContext>(parent), m, _pos);
                        ctx.Left = ChildExpr(ctx, m.Expression);
                        ctx.Op = Match(ctx, m.OperatorToken);
                        LateMember(ctx, late);
                        return Exit(ctx);
                    }
                case MemberAccessExpressionSyntax m when m.Name is ParenthesizedExpressionSyntax with:
                    {
                        // Left=expression Op=(DOT|COLON|DOTCOLON) LPAREN Right=expression RPAREN #accessMemberWith
                        if (with.Expressions.Count != 1)
                        {
                            throw Gap("accessMemberWith", "expression list");
                        }
                        var ctx = Origin(Enter<XP.AccessMemberWithContext>(parent), m, _pos);
                        ctx.Left = ChildExpr(ctx, m.Expression);
                        ctx.Op = Match(ctx, m.OperatorToken);
                        Match(ctx, with.OpenParenToken);
                        ctx.Right = ChildExpr(ctx, with.Expressions[0]!);
                        Match(ctx, with.CloseParenToken);
                        return Exit(ctx);
                    }
                case MemberAccessExpressionSyntax m when TypeOf(m.OperatorToken) == XSharpLexer.DOT && HasAliasQualifiedBase(m):
                    {
                        // GLOBAL::A.B.C: ANTLR's nameExpression cannot start with GLOBAL::, so the whole dotted name is a #typeExpression
                        int at = _pos;
                        var (outer, inner) = Primary<XP.TypeExpressionContext>(parent);
                        Origin(inner, m, at);
                        var tn = Child(Origin(Enter<XP.TypeNameContext>(inner), m, at), m, at, XsRole.TypeName);
                        tn.Name = NameFromExpr(tn, m);
                        inner.Type = Exit(tn);
                        return Done(outer, inner);
                    }
                case MemberAccessExpressionSyntax m:
                    {
                        var ctx = Origin(Enter<XP.AccessMemberContext>(parent), m, _pos);
                        ctx.Expr = ChildExpr(ctx, m.Expression);
                        ctx.Op = Match(ctx, m.OperatorToken);
                        int nameAt = _pos;
                        ctx.Name = Child(SimpleName(ctx, m.Name), m.Name, nameAt);
                        return Exit(ctx);
                    }
                case ImplicitMemberAccessExpressionSyntax im when im.Name is UnaryExpressionSyntax late && TypeOf(late.OperatorToken) == XSharpLexer.AMP:
                    {
                        // Op=(DOT|COLON|COLONCOLON) AMP (Name=identifierName | LPAREN Right=expression RPAREN) #accessMemberLate
                        var ctx = Origin(Enter<XP.AccessMemberLateContext>(parent), im, _pos);
                        ctx.Op = Match(ctx, im.OperatorToken);
                        LateMember(ctx, late);
                        return Exit(ctx);
                    }
                case ImplicitMemberAccessExpressionSyntax im:
                    {
                        var ctx = Origin(Enter<XP.AccessMemberContext>(parent), im, _pos);
                        ctx.Op = Match(ctx, im.OperatorToken);
                        int nameAt = _pos;
                        ctx.Name = Child(SimpleName(ctx, im.Name), im.Name, nameAt);
                        return Exit(ctx);
                    }
                case ElementAccessExpressionSyntax ea:
                    {
                        var ctx = Origin(Enter<XP.ArrayAccessContext>(parent), ea, _pos);
                        ctx.Expr = ChildExpr(ctx, ea.Expression);
                        Match(ctx, ea.OpenBracketToken);
                        int argsAt = _pos;
                        ctx.ArgList = BracketedArgumentList(ctx, ea.Arguments);
                        if (ea.Arguments.Count > 0)
                        {
                            Child(ctx.ArgList, ea.Arguments[0]!, argsAt, XsRole.Arguments);
                        }
                        Match(ctx, ea.CloseBracketToken);
                        return Exit(ctx);
                    }
                case ConditionalAccessExpressionSyntax ca:
                    {
                        var ctx = Origin(Enter<XP.CondAccessExprContext>(parent), ca, _pos);
                        ctx.Left = ChildExpr(ctx, ca.Expression);
                        ctx.Op = Match(ctx, ca.QuestionToken);
                        ctx.Right = ChildBound(ctx, ca.WhenNotNull);
                        return Exit(ctx);
                    }
                case CastExpressionSyntax c:
                    {
                        var ctx = Origin(Enter<XP.TypeCastContext>(parent), c, _pos);
                        Match(ctx, c.OpenParenToken);
                        ctx.Type = ChildDatatype(ctx, c.Type);
                        Match(ctx, c.CloseParenToken);
                        ctx.Expr = ChildExpr(ctx, c.Expression);
                        return Exit(ctx);
                    }
                case IsPatternExpressionSyntax ip:
                    {
                        var ctx = Origin(Enter<XP.TypeCheckExpressionContext>(parent), ip, _pos);
                        ctx.Expr = ChildExpr(ctx, ip.Expression);
                        ctx.Op = Match(ctx, ip.IsKeyword);
                        ctx.Not = MatchOpt(ctx, ip.NotKeyword);
                        if (Present(ip.NullKeyword))
                        {
                            ctx.Null = Match(ctx, ip.NullKeyword);
                        }
                        else
                        {
                            ctx.Type = ChildDatatype(ctx, ip.Type!);
                            if (Present(ip.VarKeyword))
                            {
                                Match(ctx, ip.VarKeyword);
                                int idAt = _pos;
                                ctx.Id = Child(Varidentifier(ctx, default, default, ip.Designation), ip.Designation!, idAt);
                            }
                        }
                        return Exit(ctx);
                    }
                case AsTypeExpressionSyntax at:
                    {
                        var ctx = Origin(Enter<XP.TypeCheckExpressionContext>(parent), at, _pos);
                        ctx.Expr = ChildExpr(ctx, at.Expression);
                        ctx.Op = Match(ctx, at.AsTypeKeyword);
                        ctx.Type = ChildDatatype(ctx, at.Type);
                        return Exit(ctx);
                    }
                case StackAllocExpressionSyntax sa:
                    {
                        var ctx = Origin(Enter<XP.StackAllocExpressionContext>(parent), sa, _pos);
                        ctx.Op = Match(ctx, sa.StackAllocKeyword);
                        ctx.Expr = ChildExpr(ctx, sa.Expression);
                        return Exit(ctx);
                    }
                default:
                    return PrimaryOf(parent, expr);
            }
        }

        /// <summary>The <c>primary</c> alternatives that are not a call form.</summary>
        private XP.ExpressionContext PrimaryOf(ParserRuleContext parent, ExpressionSyntax expr)
        {
            switch (expr)
            {
                case LiteralExpressionSyntax lit when s_literal.Contains(TypeOf(lit.Token)):
                    {
                        // the literalExpression and its literalValue are both built from the literal node
                        int at = _pos;
                        var (outer, inner) = Primary<XP.LiteralExpressionContext>(parent);
                        var lv = Child(Origin(Enter<XP.LiteralValueContext>(inner), lit, at), lit, at, XsRole.Value);
                        Origin(inner, lv.XsOrigin!);
                        lv.Token = Match(lv, lit.Token);
                        inner.Literal = Exit(lv);
                        return Done(outer, inner);
                    }
                case ParserLiteralExpressionSyntax pl:
                    {
                        // parserLiteralValue: Year=INT_CONST DOT Month=INT_CONST DOT Day=INT_CONST
                        //   | LCURLY EXP Year MINUS Month MINUS Day (Hours (COLON Minutes (COLON Seconds)?)?)? .*? RCURLY
                        int at = _pos;
                        var (outer, inner) = Primary<XP.ParserLiteralExpressionContext>(parent);
                        var lv = Child(Origin(Enter<XP.ParserLiteralValueContext>(inner), pl, at), pl, at, XsRole.Value);
                        Origin(inner, lv.XsOrigin!);
                        var t = pl.Tokens;
                        var m = new List<IToken>();
                        foreach (var token in t)
                        {
                            m.Add(Match(lv, token));
                        }
                        if (TypeOf(t[0]) == XSharpLexer.INT_CONST)
                        {
                            (lv.Year, lv.Month, lv.Day) = (m[0], m[2], m[4]);
                        }
                        else
                        {
                            (lv.Year, lv.Month, lv.Day) = (m[2], m[4], m[6]);
                            if (m.Count > 8 && m[7].Type == XSharpLexer.INT_CONST)
                            {
                                lv.Hours = m[7];
                                if (m.Count > 10 && m[8].Type == XSharpLexer.COLON && m[9].Type == XSharpLexer.INT_CONST)
                                {
                                    lv.Minutes = m[9];
                                    if (m.Count > 12 && m[10].Type == XSharpLexer.COLON && m[11].Type == XSharpLexer.INT_CONST)
                                    {
                                        lv.Seconds = m[11];
                                    }
                                }
                            }
                        }
                        inner.Literal = Exit(lv);
                        return Done(outer, inner);
                    }
                case NameExpressionSyntax n:
                    return NamePrimary(parent, n.Identifier, n);
                case GenericNameSyntax g:
                    {
                        var (outer, inner) = Primary<XP.NameExpressionContext>(parent);
                        Origin(inner, g, _pos);
                        inner.Name = SimpleName(inner, g);
                        return Done(outer, inner);
                    }
                case PredefinedTypeSyntax p:
                    return NamePrimary(parent, p.Keyword, p);
                case QualifiedNameSyntax q:
                    {
                        // A.B<T> as an expression: ANTLR reads an accessMember chain over a nameExpression
                        var ctx = Enter<XP.AccessMemberContext>(parent);
                        ctx.Expr = Expr(ctx, q.Left);
                        ctx.Op = Match(ctx, q.DotToken);
                        ctx.Name = SimpleName(ctx, q.Right);
                        BareParent(ctx, XsBareParent.AccessMember);
                        return Exit(ctx);
                    }
                case IdentifierNameSyntax idn:
                    return NamePrimary(parent, idn.Identifier, idn);
                case AliasQualifiedNameSyntax aq:
                    {
                        int at = _pos;
                        var (outer, inner) = Primary<XP.TypeExpressionContext>(parent);
                        Origin(inner, aq, at);
                        var tn = Child(Origin(Enter<XP.TypeNameContext>(inner), aq, at), aq, at, XsRole.TypeName);
                        tn.Name = Name(tn, aq);
                        inner.Type = Exit(tn);
                        return Done(outer, inner);
                    }
                case AnonymousObjectCreationExpressionSyntax ao:
                    {
                        // CLASS LCURLY (Members+=anonMember (COMMA Members+=anonMember)*)? RCURLY; anonMember: Name=identifierName Op=assignoperator Expr=expression | Expr=expression
                        // the anonTypeExpression and its anonType are both built from the node
                        int aoAt = _pos;
                        var (outer, inner) = Primary<XP.AnonTypeExpressionContext>(parent);
                        var at = Child(Origin(Enter<XP.AnonTypeContext>(inner), ao, aoAt), ao, aoAt, XsRole.Value);
                        Origin(inner, at.XsOrigin!);
                        Match(at, ao.ClassKeyword);
                        Match(at, ao.OpenBraceToken);
                        var ms = ao.Members;
                        for (int i = 0; i < ms.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(at, ms.GetSeparator(i - 1));
                            }
                            int amAt = _pos;
                            var am = Child(Origin(Enter<XP.AnonMemberContext>(at), ms[i]!, amAt), ms[i]!, amAt);
                            if (ms[i]!.Name != null)
                            {
                                int nameAt = _pos;
                                am.Name = Child(IdentifierName(am, ms[i]!.Name!), ms[i]!.Name!, nameAt);
                                am.Op = AssignOperator(am, ms[i]!.AssignToken);
                            }
                            am.Expr = ChildExpr(am, ms[i]!.Expression);
                            Exit(am);
                            at._anonMember = am;
                            at._Members.Add(am);
                        }
                        Match(at, ao.CloseBraceToken);
                        inner.AnonType = Exit(at);
                        return Done(outer, inner);
                    }
                case TupleExpressionSyntax te:
                    {
                        // tupleExpr: T=TUPLE (LCURLY|LPAREN) Args+=tupleExprArgument (COMMA ...)* (RCURLY|RPAREN); tupleExprArgument: Name Op Expr | Expr
                        // the tupleExpression and its tupleExpr are both built from the node
                        int teAt = _pos;
                        var (outer, inner) = Primary<XP.TupleExpressionContext>(parent);
                        var tx = Child(Origin(Enter<XP.TupleExprContext>(inner), te, teAt), te, teAt, XsRole.Value);
                        Origin(inner, tx.XsOrigin!);
                        tx.T = Match(tx, te.TupleKeyword);
                        Match(tx, te.OpenBraceToken);
                        var args = te.Arguments;
                        for (int i = 0; i < args.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(tx, args.GetSeparator(i - 1));
                            }
                            int taAt = _pos;
                            var ta = Child(Origin(Enter<XP.TupleExprArgumentContext>(tx), args[i]!, taAt), args[i]!, taAt);
                            if (args[i]!.Name != null)
                            {
                                int nameAt = _pos;
                                ta.Name = Child(IdentifierName(ta, args[i]!.Name!), args[i]!.Name!, nameAt);
                                ta.Op = AssignOperator(ta, args[i]!.AssignToken);
                            }
                            ta.Expr = ChildExpr(ta, args[i]!.Expression);
                            Exit(ta);
                            tx._tupleExprArgument = ta;
                            tx._Args.Add(ta);
                        }
                        Match(tx, te.CloseBraceToken);
                        inner.TupleExpr = Exit(tx);
                        return Done(outer, inner);
                    }
                case FoxCastExpressionSyntax fc:
                    {
                        // foxCastExpression: FOX_CAST LPAREN Value=expression AS (Type=(ID|CHAR|...) (LPAREN Width=expression (COMMA Decimals=expression)? RPAREN)?
                        //   | LPAREN Target=expression RPAREN) (FOX_NOT? NULL)? RPAREN
                        int at = _pos;
                        var (outer, inner) = Primary<XP.FoxCastExpressionContext>(parent);
                        Origin(inner, fc, at);
                        Match(inner, fc.CastKeyword);
                        Match(inner, fc.OpenParenToken);
                        inner.Value = ChildExpr(inner, fc.Expression);
                        Match(inner, fc.AsKeyword);
                        inner.Type = MatchOpt(inner, fc.TypeToken);
                        MatchOpt(inner, fc.TypeOpenParenToken);
                        if (fc.Target != null)
                        {
                            inner.Target = ChildExpr(inner, fc.Target);
                        }
                        if (fc.TypeWidth != null)
                        {
                            inner.Width = ChildExpr(inner, fc.TypeWidth);
                        }
                        MatchOpt(inner, fc.CommaToken);
                        if (fc.Decimals != null)
                        {
                            inner.Decimals = ChildExpr(inner, fc.Decimals);
                        }
                        MatchOpt(inner, fc.TypeCloseParenToken);
                        MatchOpt(inner, fc.NotKeyword);
                        MatchOpt(inner, fc.NullKeyword);
                        Match(inner, fc.CloseParenToken);
                        return Done(outer, inner);
                    }
                case AnonymousMethodExpressionSyntax am:
                    {
                        // anonymousMethodExpression: (Async=ASYNC)? Delegate=DELEGATE (LPAREN ParamList=explicitAnonymousFunctionParamList? RPAREN)?
                        //   LCURLY Code=codeblockCode RCURLY, as primary #codeblockExpression (AnoExpr=...)
                        int at = _pos;
                        var (outer, inner) = Primary<XP.CodeblockExpressionContext>(parent);
                        Origin(inner, am, at);
                        var ax = Child(Origin(Enter<XP.AnonymousMethodExpressionContext>(inner), am, at), am, at, XsRole.Value);
                        ax.Async = MatchOpt(ax, am.AsyncKeyword);
                        ax.Delegate = Match(ax, am.DelegateKeyword);
                        if (Present(am.OpenParenToken))
                        {
                            Match(ax, am.OpenParenToken);
                            if (am.Parameters.Count > 0)
                            {
                                ax.ParamList = ExplicitParamList(ax, am.Parameters, am, at);
                            }
                            Match(ax, am.CloseParenToken);
                        }
                        Match(ax, am.OpenBraceToken);
                        ax.Code = CodeblockCode(ax, am, at, am.Expressions, am.Eos, am.Block);
                        Match(ax, am.CloseBraceToken);
                        inner.AnoExpr = Exit(ax);
                        return Done(outer, inner);
                    }
                case ParenthesizedExpressionSyntax pe:
                    {
                        int at = _pos;
                        var (outer, inner) = Primary<XP.ParenExpressionContext>(parent);
                        Origin(inner, pe, at);
                        Match(inner, pe.OpenParenToken);
                        var exprs = pe.Expressions;
                        for (int i = 0; i < exprs.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(inner, exprs.GetSeparator(i - 1));
                            }
                            var e = ChildExpr(inner, exprs[i]!);
                            inner._expression = e;
                            inner._Exprs.Add(e);
                        }
                        Match(inner, pe.CloseParenToken);
                        return Done(outer, inner);
                    }
                case LiteralArrayExpressionSyntax la:
                    {
                        // the literalArrayExpression and its literalArray are both built from the node
                        int at = _pos;
                        var (outer, inner) = Primary<XP.LiteralArrayExpressionContext>(parent);
                        inner.LiteralArray = Child(LiteralArray(inner, la, at), la, at, XsRole.Value);
                        Origin(inner, inner.LiteralArray.XsOrigin!);
                        return Done(outer, inner);
                    }
                case ObjectCreationExpressionSyntax oc when IsDelegateCtor(oc, out var func):
                    {
                        // Type=datatype LCURLY Obj=expression COMMA ADDROF Func=name LPAREN RPAREN RCURLY #delegateCtorCall
                        int at = _pos;
                        var (outer, inner) = Primary<XP.DelegateCtorCallContext>(parent);
                        Origin(inner, oc, at);
                        inner.Type = ChildTypeFromExpr(inner, oc.Type);
                        Match(inner, oc.OpenBraceToken);
                        inner.Obj = ChildExpr(inner, oc.Arguments[0]!.Expression!);
                        Match(inner, oc.Arguments.GetSeparator(0));
                        var addr = (UnaryExpressionSyntax)oc.Arguments[1]!.Expression!;
                        Match(inner, addr.OperatorToken);
                        int funcAt = _pos;
                        inner.Func = Child(NameFromExpr(inner, func.Expression), func.Expression, funcAt);
                        Match(inner, func.OpenParenToken);
                        Match(inner, func.CloseParenToken);
                        Match(inner, oc.CloseBraceToken);
                        return Done(outer, inner);
                    }
                case ObjectCreationExpressionSyntax oc:
                    {
                        int at = _pos;
                        var (outer, inner) = Primary<XP.CtorCallContext>(parent);
                        Origin(inner, oc, at);
                        inner.Type = ChildTypeFromExpr(inner, oc.Type);
                        Match(inner, oc.OpenBraceToken);
                        inner.ArgList = Child(ArgumentList(inner, oc.Arguments), oc, at, XsRole.CallArguments);
                        Match(inner, oc.CloseBraceToken);
                        if (oc.Initializer != null)
                        {
                            int initAt = _pos;
                            inner.Init = Child(ObjectOrCollectionInitializer(inner, oc.Initializer, initAt), oc.Initializer, initAt);
                        }
                        return Done(outer, inner);
                    }
                case QueryExpressionSyntax q:
                    {
                        int at = _pos;
                        var (outer, inner) = Primary<XP.QueryExpressionContext>(parent);
                        Origin(inner, q, at);
                        inner.Query = Child(LinqQuery(inner, q), q, at, XsRole.Value);
                        return Done(outer, inner);
                    }
                case CodeblockExpressionSyntax or LambdaExpressionSyntax:
                    {
                        int at = _pos;
                        var (outer, inner) = Primary<XP.CodeblockExpressionContext>(parent);
                        Origin(inner, expr, at);
                        inner.CbExpr = Child(Codeblock(inner, expr, at), expr, at, XsRole.Value);
                        return Done(outer, inner);
                    }
                default:
                    throw Gap(expr, "expression");
            }
        }

        /// <summary>A name token as a primary: SELF, SUPER, ARGLIST, an identifier (nameExpression) or a type keyword (usualTypeNameExpression).</summary>
        private XP.ExpressionContext NamePrimary(ParserRuleContext parent, XsGreenToken? token, GreenNode node)
        {
            int type = TypeOf(token);
            switch (type)
            {
                case XSharpLexer.SELF:
                    {
                        var (outer, inner) = Primary<XP.SelfExpressionContext>(parent);
                        inner.Key = Match(inner, token);
                        return Done(outer, inner);
                    }
                case XSharpLexer.SUPER:
                    {
                        var (outer, inner) = Primary<XP.SuperExpressionContext>(parent);
                        inner.Key = Match(inner, token);
                        return Done(outer, inner);
                    }
                case XSharpLexer.ARGLIST:
                    {
                        var (outer, inner) = Primary<XP.ArgListExpressionContext>(parent);
                        inner.Key = Match(inner, token);
                        return Done(outer, inner);
                    }
            }
            if (IsNameToken(type, _options.Dialect))
            {
                int at = _pos;
                var (outer, inner) = Primary<XP.NameExpressionContext>(parent);
                Origin(inner, node, at);
                var sn = Child(Origin(Enter<XP.SimpleNameContext>(inner), node, at), node, at, XsRole.SimpleName);
                sn.Id = Identifier(sn, token);
                inner.Name = Exit(sn);
                return Done(outer, inner);
            }
            if (s_nativeType.Contains(type) || s_xbaseType.Contains(type))
            {
                // the usualTypeNameExpression and its usualTypeName are both built from the type keyword's node
                int at = _pos;
                var (outer, inner) = Primary<XP.UsualTypeNameExpressionContext>(parent);
                var utn = Child(Origin(Enter<XP.UsualTypeNameContext>(inner), node, at), node, at, XsRole.Value);
                Origin(inner, utn.XsOrigin!);
                if (s_nativeType.Contains(type))
                {
                    utn.NativeType = NativeType(utn, token);
                }
                else
                {
                    utn.XType = XbaseType(utn, token);
                }
                inner.Name = Exit(utn);
                return Done(outer, inner);
            }
            throw Gap(node, "name token " + type + " '" + token?.Text + "'");
        }

        /// <summary>Does <see cref="NamePrimary"/> build a <c>nameExpression</c> for a name token (not SELF, SUPER, ARGLIST or a type keyword)?</summary>
        private static bool IsNameToken(int type, XSharpDialect dialect)
            => type != XSharpLexer.SELF && type != XSharpLexer.SUPER && type != XSharpLexer.ARGLIST && IsIdentifierToken(type, dialect);

        /// <summary>
        /// Does <see cref="Expr"/> build a <c>nameExpression</c> for <paramref name="expr"/> (a name, a generic name)? The same decisions
        /// as Expr and <see cref="NamePrimary"/>.
        /// </summary>
        internal static bool IsNameExpression(ExpressionSyntax expr, XSharpDialect dialect) => expr switch
        {
            NameExpressionSyntax n => IsNameToken(TypeOf(n.Identifier), dialect),
            IdentifierNameSyntax idn => IsNameToken(TypeOf(idn.Identifier), dialect),
            PredefinedTypeSyntax p => IsNameToken(TypeOf(p.Keyword), dialect),
            GenericNameSyntax => true,
            _ => false,
        };

        // ---------------------------------------------------------------- calls

        /// <summary>XSharp.g4 <c>Key=(DEFAULT|NULL) LPAREN Type=datatype? RPAREN #defaultExpression</c>.</summary>
        private XP.ExpressionContext DefaultExpression(ParserRuleContext parent, InvocationExpressionSyntax inv, XsGreenToken key)
        {
            int at = _pos;
            var (outer, inner) = Primary<XP.DefaultExpressionContext>(parent);
            Origin(inner, inv, at);
            inner.Key = Match(inner, key);
            Match(inner, inv.OpenParenToken);
            var args = inv.Arguments;
            if (args.Count > 1)
            {
                throw Gap("default", "argument count");
            }
            if (args.Count == 1 && args[0]!.Expression != null)
            {
                inner.Type = ChildTypeFromExpr(inner, args[0]!.Expression!);
            }
            Match(inner, inv.CloseParenToken);
            return Done(outer, inner);
        }

        /// <summary>
        /// Does <see cref="Invocation"/> build a <c>methodCall</c> for <paramref name="inv"/>, not a rule of its own (DEFAULT, TYPEOF,
        /// SIZEOF, IIF, CHECKED, a VO cast or conversion, an intrinsic, an xBase function)? The same decisions as Invocation.
        /// </summary>
        internal static bool IsMethodCall(InvocationExpressionSyntax inv, XSharpDialect dialect)
        {
            if (inv.Expression is LiteralExpressionSyntax literal && TypeOf(literal.Token) == XSharpLexer.NULL)
            {
                return false;
            }
            if (inv.Expression is NameExpressionSyntax callee)
            {
                int type = TypeOf(callee.Identifier);
                var args = inv.Arguments;
                switch (type)
                {
                    case XSharpLexer.TYPEOF:
                    case XSharpLexer.SIZEOF:
                    case XSharpLexer.DEFAULT:
                    case XSharpLexer.IIF:
                    case XSharpLexer.IF:
                    case XSharpLexer.BIT_AND:
                    case XSharpLexer.BIT_OR:
                    case XSharpLexer.BIT_XOR:
                    case XSharpLexer.BIT_NOT:
                    case XSharpLexer.ARRAY:
                    case XSharpLexer.DATE:
                    case XSharpLexer.DATETIME:
                        return false;
                    case XSharpLexer.CHECKED:
                    case XSharpLexer.UNCHECKED:
                        if (args.Count == 1 && args[0]!.Expression != null && !Present(args[0]!.RefKindKeyword))
                        {
                            return false;
                        }
                        break;
                    case XSharpLexer.CASTCLASS:
                        if (args.Count == 2 && args[0]!.Expression is NameExpressionSyntax ct &&
                            (s_nativeType.Contains(TypeOf(ct.Identifier)) || s_xbaseType.Contains(TypeOf(ct.Identifier))) && args[1]!.Expression != null)
                        {
                            return false;
                        }
                        break;
                    case XSharpLexer.PTR:
                        if (IsPtrCastArgs(args, dialect))
                        {
                            return false;
                        }
                        break;
                }
                if ((s_nativeType.Contains(type) || s_xbaseType.Contains(type)) && IsConversionCall(args, dialect, out _))
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>
        /// The VO cast form <see cref="Invocation"/> builds for <paramref name="inv"/>: a <c>voCastExpression</c> (<c>TYPE(_CAST, x)</c>,
        /// <c>__CASTCLASS(TYPE, x)</c>, <c>DATE(_CAST, x)</c>), a <c>voConversionExpression</c> (<c>TYPE(x)</c>) or none (a method call or
        /// another rule of its own). The same decisions as Invocation.
        /// </summary>
        internal static XCastForm CastFormOf(InvocationExpressionSyntax inv, XSharpDialect dialect)
        {
            if (inv.Expression is not NameExpressionSyntax callee || IsMethodCall(inv, dialect))
            {
                return XCastForm.None;
            }
            int type = TypeOf(callee.Identifier);
            var args = inv.Arguments;
            bool cast;
            switch (type)
            {
                case XSharpLexer.TYPEOF:
                case XSharpLexer.SIZEOF:
                case XSharpLexer.DEFAULT:
                case XSharpLexer.IIF:
                case XSharpLexer.IF:
                case XSharpLexer.BIT_AND:
                case XSharpLexer.BIT_OR:
                case XSharpLexer.BIT_XOR:
                case XSharpLexer.BIT_NOT:
                    return XCastForm.None;
                case XSharpLexer.CHECKED:
                case XSharpLexer.UNCHECKED:
                    if (args.Count == 1 && args[0]!.Expression != null && !Present(args[0]!.RefKindKeyword))
                    {
                        // checkedExpression
                        return XCastForm.None;
                    }
                    break;
                case XSharpLexer.CASTCLASS:
                    if (args.Count == 2 && args[0]!.Expression is NameExpressionSyntax ct &&
                        (s_nativeType.Contains(TypeOf(ct.Identifier)) || s_xbaseType.Contains(TypeOf(ct.Identifier))) && args[1]!.Expression != null)
                    {
                        return XCastForm.VoCast;
                    }
                    break;
                case XSharpLexer.PTR:
                    if (IsPtrCastArgs(args, dialect))
                    {
                        // voCastPtrExpression
                        return XCastForm.None;
                    }
                    break;
                case XSharpLexer.ARRAY:
                case XSharpLexer.DATE:
                case XSharpLexer.DATETIME:
                    // TYPE(_CAST, x) or an xFunctionExpression
                    return IsConversionArgs(args, out cast) && cast ? XCastForm.VoCast : XCastForm.None;
            }
            if ((s_nativeType.Contains(type) || s_xbaseType.Contains(type)) && IsConversionCall(args, dialect, out cast))
            {
                return cast ? XCastForm.VoCast : XCastForm.VoConversion;
            }
            return XCastForm.None;
        }

        /// <summary>
        /// Does <see cref="Expr"/> build an <c>accessMember</c> for <paramref name="m"/>, not an <c>accessMemberLate</c> (<c>a:&amp;b</c>), an
        /// <c>accessMemberWith</c> (<c>a:(b)</c>) or a <c>typeExpression</c> (<c>GLOBAL::A.B</c>)? The same decisions as Expr.
        /// </summary>
        internal static bool IsAccessMember(MemberAccessExpressionSyntax m)
            => !(m.Name is UnaryExpressionSyntax late && TypeOf(late.OperatorToken) == XSharpLexer.AMP)
            && m.Name is not ParenthesizedExpressionSyntax
            && !(TypeOf(m.OperatorToken) == XSharpLexer.DOT && HasAliasQualifiedBase(m));

        /// <summary>Does <see cref="Expr"/> build an <c>accessMember</c> for <paramref name="im"/>, not an <c>accessMemberLate</c>?</summary>
        internal static bool IsAccessMember(ImplicitMemberAccessExpressionSyntax im)
            => !(im.Name is UnaryExpressionSyntax late && TypeOf(late.OperatorToken) == XSharpLexer.AMP);

        private XP.ExpressionContext Invocation(ParserRuleContext parent, InvocationExpressionSyntax inv)
        {
            if (inv.Expression is LiteralExpressionSyntax literal && TypeOf(literal.Token) == XSharpLexer.NULL)
            {
                return DefaultExpression(parent, inv, literal.Token);
            }
            if (inv.Expression is NameExpressionSyntax callee)
            {
                int type = TypeOf(callee.Identifier);
                var args = inv.Arguments;
                switch (type)
                {
                    case XSharpLexer.TYPEOF:
                    case XSharpLexer.SIZEOF:
                        {
                            if (args.Count != 1 || args[0]!.Expression == null)
                            {
                                throw Gap("typeof", "argument count");
                            }
                            XP.PrimaryExpressionContext outer;
                            ParserRuleContext inner;
                            int at = _pos;
                            if (type == XSharpLexer.TYPEOF)
                            {
                                var p = Primary<XP.TypeOfExpressionContext>(parent);
                                outer = p.Outer;
                                inner = Origin(p.Inner, inv, at);
                                Match(inner, callee.Identifier);
                                Match(inner, inv.OpenParenToken);
                                p.Inner.Type = ChildTypeFromExpr(inner, args[0]!.Expression!);
                            }
                            else
                            {
                                var p = Primary<XP.SizeOfExpressionContext>(parent);
                                outer = p.Outer;
                                inner = Origin(p.Inner, inv, at);
                                Match(inner, callee.Identifier);
                                Match(inner, inv.OpenParenToken);
                                p.Inner.Type = ChildTypeFromExpr(inner, args[0]!.Expression!);
                            }
                            Match(inner, inv.CloseParenToken);
                            return Done(outer, inner);
                        }
                    case XSharpLexer.DEFAULT:
                        return DefaultExpression(parent, inv, callee.Identifier);
                    case XSharpLexer.IIF:
                    case XSharpLexer.IF:
                        return Iif(parent, inv, callee);
                    case XSharpLexer.CHECKED:
                    case XSharpLexer.UNCHECKED:
                        if (args.Count == 1 && args[0]!.Expression != null && !Present(args[0]!.RefKindKeyword))
                        {
                            // ch=(CHECKED|UNCHECKED) LPAREN Expr=expression RPAREN #checkedExpression
                            int at = _pos;
                            var (outer, inner) = Primary<XP.CheckedExpressionContext>(parent);
                            Origin(inner, inv, at);
                            inner.ch = Match(inner, callee.Identifier);
                            Match(inner, inv.OpenParenToken);
                            inner.Expr = ChildExpr(inner, args[0]!.Expression!);
                            Match(inner, inv.CloseParenToken);
                            return Done(outer, inner);
                        }
                        break;
                    case XSharpLexer.CASTCLASS:
                        if (args.Count == 2 && args[0]!.Expression is NameExpressionSyntax ct &&
                            (s_nativeType.Contains(TypeOf(ct.Identifier)) || s_xbaseType.Contains(TypeOf(ct.Identifier))) && args[1]!.Expression != null)
                        {
                            // CASTCLASS LPAREN Type=nativeType COMMA Expr=expression RPAREN #voCastExpression (XType likewise)
                            int at = _pos;
                            var (outer, inner) = Primary<XP.VoCastExpressionContext>(parent);
                            Origin(inner, inv, at);
                            Match(inner, callee.Identifier);
                            Match(inner, inv.OpenParenToken);
                            int typeAt = _pos;
                            if (s_nativeType.Contains(TypeOf(ct.Identifier)))
                            {
                                inner.Type = Child(NativeType(inner, ct.Identifier), ct.Identifier, typeAt);
                            }
                            else
                            {
                                inner.XType = Child(XbaseType(inner, ct.Identifier), ct.Identifier, typeAt);
                            }
                            Match(inner, args.GetSeparator(0));
                            inner.Expr = ChildExpr(inner, args[1]!.Expression!);
                            Match(inner, inv.CloseParenToken);
                            return Done(outer, inner);
                        }
                        break;
                    case XSharpLexer.PTR:
                        if (IsPtrCastArgs(args, _options.Dialect))
                        {
                            // PTR LPAREN Type=datatype COMMA Expr=expression RPAREN #voCastPtrExpression
                            int at = _pos;
                            var (outer, inner) = Primary<XP.VoCastPtrExpressionContext>(parent);
                            Origin(inner, inv, at);
                            Match(inner, callee.Identifier);
                            Match(inner, inv.OpenParenToken);
                            inner.Type = ChildTypeFromExpr(inner, args[0]!.Expression!);
                            Match(inner, args.GetSeparator(0));
                            inner.Expr = ChildExpr(inner, args[1]!.Expression!);
                            Match(inner, inv.CloseParenToken);
                            return Done(outer, inner);
                        }
                        break;
                    case XSharpLexer.BIT_AND:
                    case XSharpLexer.BIT_OR:
                    case XSharpLexer.BIT_XOR:
                    case XSharpLexer.BIT_NOT:
                        {
                            int at = _pos;
                            var (outer, inner) = Primary<XP.IntrinsicExpressionContext>(parent);
                            Origin(inner, inv, at);
                            inner.Op = Match(inner, callee.Identifier);
                            Match(inner, inv.OpenParenToken);
                            for (int i = 0; i < args.Count; i++)
                            {
                                if (i > 0)
                                {
                                    Match(inner, args.GetSeparator(i - 1));
                                }
                                if (args[i]!.Expression == null || Present(args[i]!.RefKindKeyword))
                                {
                                    throw Gap("intrinsic", "argument form");
                                }
                                var e = ChildExpr(inner, args[i]!.Expression!);
                                inner._expression = e;
                                inner._Exprs.Add(e);
                            }
                            Match(inner, inv.CloseParenToken);
                            return Done(outer, inner);
                        }
                    case XSharpLexer.ARRAY:
                    case XSharpLexer.DATE:
                    case XSharpLexer.DATETIME:
                        if (IsConversionArgs(args, out bool castForm) && castForm)
                        {
                            // DATE(_CAST, x): no expression list for xFunctionExpression, so #voCastExpression
                            return VoConversion(parent, inv, callee.Identifier, type, cast: true);
                        }
                        {
                            // xFunctionExpression comes before primaryExpression (voConversion) in the expression rule
                            int xfAt = _pos;
                            var ctx = Origin(Enter<XP.XFunctionExpressionContext>(parent), inv, xfAt);
                            var xf = Enter<XP.XbaseFuncContext>(ctx);
                            xf.Token = Match(xf, callee.Identifier);
                            ctx.XFunc = Exit(xf);
                            Match(ctx, inv.OpenParenToken);
                            ctx.ArgList = Child(ArgumentList(ctx, args), inv, xfAt, XsRole.CallArguments);
                            Match(ctx, inv.CloseParenToken);
                            return Exit(ctx);
                        }
                }
                if ((s_nativeType.Contains(type) || s_xbaseType.Contains(type)) && IsConversionCall(args, _options.Dialect, out bool cast))
                {
                    return VoConversion(parent, inv, callee.Identifier, type, cast);
                }
            }
            int callAt = _pos;
            var call = Origin(Enter<XP.MethodCallContext>(parent), inv, callAt);
            call.Expr = ChildExpr(call, inv.Expression);
            Match(call, inv.OpenParenToken);
            call.ArgList = Child(ArgumentList(call, inv.Arguments), inv, callAt, XsRole.CallArguments);
            Match(call, inv.CloseParenToken);
            return Exit(call);
        }

        /// <summary>
        /// <c>Type{obj, @func()}</c>: two plain arguments, the second the address of a parameterless call of a name. Builds a
        /// <c>delegateCtorCall</c>, else the node is a <c>ctorCall</c>.
        /// </summary>
        internal static bool IsDelegateCtor(ObjectCreationExpressionSyntax oc, out InvocationExpressionSyntax func)
        {
            func = null!;
            var args = oc.Arguments;
            if (oc.Initializer != null || args.Count != 2 || args[0]!.Expression == null || Present(args[0]!.RefKindKeyword) ||
                args[1]!.Expression is not UnaryExpressionSyntax u || TypeOf(u.OperatorToken) != XSharpLexer.ADDROF ||
                u.Operand is not InvocationExpressionSyntax inv || inv.Arguments.Count != 0 ||
                inv.Expression is not (NameExpressionSyntax or GenericNameSyntax or MemberAccessExpressionSyntax))
            {
                return false;
            }
            func = inv;
            return true;
        }

        /// <summary><c>AMP (Name=identifierName | LPAREN Right=expression RPAREN)</c> of #accessMemberLate.</summary>
        private void LateMember(XP.AccessMemberLateContext ctx, UnaryExpressionSyntax late)
        {
            Match(ctx, late.OperatorToken);
            if (late.Operand is ParenthesizedExpressionSyntax pe && pe.Expressions.Count == 1)
            {
                Match(ctx, pe.OpenParenToken);
                ctx.Right = ChildExpr(ctx, pe.Expressions[0]!);
                Match(ctx, pe.CloseParenToken);
            }
            else if (late.Operand is NameExpressionSyntax n)
            {
                int nameAt = _pos;
                ctx.Name = Child(IdentifierName(ctx, n.Identifier), n.Identifier!, nameAt);
            }
            else
            {
                throw Gap("accessMemberLate", "operand");
            }
        }

        /// <summary>An element access whose arguments are all omitted (<c>[]</c>, <c>[,]</c>): array ranks.</summary>
        internal static bool IsRankAccess(ElementAccessExpressionSyntax ea)
        {
            var args = ea.Arguments;
            for (int i = 0; i < args.Count; i++)
            {
                var a = args[i]!;
                if (a.Expression != null && a.Expression is not OmittedExpressionSyntax)
                {
                    return false;
                }
            }
            return true;
        }

        /// <summary>A dot chain whose leftmost part is GLOBAL::x or alias::x.</summary>
        private static bool HasAliasQualifiedBase(MemberAccessExpressionSyntax m)
        {
            ExpressionSyntax e = m;
            while (e is MemberAccessExpressionSyntax ma && TypeOf(ma.OperatorToken) == XSharpLexer.DOT && ma.Name is NameExpressionSyntax or GenericNameSyntax)
            {
                e = ma.Expression;
            }
            return e is AliasQualifiedNameSyntax;
        }

        /// <summary>nativeType(expr) or nativeType(_CAST, expr): one plain argument, or _CAST and one plain argument.</summary>
        private static bool IsConversionArgs(CoreSyntax.SeparatedSyntaxList<ArgumentSyntax> args, out bool cast)
        {
            cast = false;
            static bool Plain(ArgumentSyntax a) => a.Expression != null && !Present(a.RefKindKeyword) && !Present(a.Identifier);
            if (args.Count == 1 && Plain(args[0]!))
            {
                return true;
            }
            if (args.Count == 2 && args[0]!.Expression is NameExpressionSyntax n && TypeOf(n.Identifier) == XSharpLexer.CAST && Plain(args[1]!))
            {
                cast = true;
                return true;
            }
            return false;
        }

        /// <summary>
        /// Is TYPE(...) a cast or conversion in <paramref name="dialect"/>? Where a type keyword is a name (<see cref="TypeAsNumber"/>)
        /// TYPE(expr) is a call: ANTLR takes <c>nameExpression</c>, which comes before <c>voConversionExpression</c>. TYPE(_CAST, expr)
        /// is a cast everywhere (_CAST is no name).
        /// </summary>
        private static bool IsConversionCall(CoreSyntax.SeparatedSyntaxList<ArgumentSyntax> args, XSharpDialect dialect, out bool cast)
            => IsConversionArgs(args, out cast) && (cast || TypeAsNumber(dialect));

        /// <summary>
        /// Is PTR(...) with these arguments a <c>voCastPtrExpression</c> (<c>PTR LPAREN Type=datatype COMMA Expr=expression RPAREN</c>)?
        /// Where PTR is a name (<see cref="TypeAsNumber"/>) it is a call. ANTLR takes the <c>voCastPtrExpression</c> there too when the
        /// first argument is a type and no expression (<c>PTR(INT PTR, x)</c>, <c>PTR(INT[], x)</c>); the new parser gives an error for it.
        /// </summary>
        private static bool IsPtrCastArgs(CoreSyntax.SeparatedSyntaxList<ArgumentSyntax> args, XSharpDialect dialect)
            => TypeAsNumber(dialect) && args.Count == 2 && args[0]!.Expression != null && args[1]!.Expression != null &&
                !(args[0]!.Expression is NameExpressionSyntax first && TypeOf(first.Identifier) == XSharpLexer.CAST);

        private XP.ExpressionContext VoConversion(ParserRuleContext parent, InvocationExpressionSyntax inv, XsGreenToken? typeToken, int type, bool cast)
        {
            var args = inv.Arguments;
            XP.PrimaryExpressionContext outer;
            ParserRuleContext inner;
            // the type keyword is the first token of the invocation
            int at = _pos;
            if (cast)
            {
                var p = Primary<XP.VoCastExpressionContext>(parent);
                (outer, inner) = (p.Outer, Origin(p.Inner, inv, at));
                if (s_nativeType.Contains(type))
                {
                    p.Inner.Type = Child(NativeType(inner, typeToken), typeToken!, at);
                }
                else
                {
                    p.Inner.XType = Child(XbaseType(inner, typeToken), typeToken!, at);
                }
                Match(inner, inv.OpenParenToken);
                Match(inner, ((NameExpressionSyntax)args[0]!.Expression!).Identifier);
                Match(inner, args.GetSeparator(0));
                p.Inner.Expr = ChildExpr(inner, args[1]!.Expression!);
            }
            else
            {
                var p = Primary<XP.VoConversionExpressionContext>(parent);
                (outer, inner) = (p.Outer, Origin(p.Inner, inv, at));
                if (s_nativeType.Contains(type))
                {
                    p.Inner.Type = Child(NativeType(inner, typeToken), typeToken!, at);
                }
                else
                {
                    p.Inner.XType = Child(XbaseType(inner, typeToken), typeToken!, at);
                }
                Match(inner, inv.OpenParenToken);
                p.Inner.Expr = ChildExpr(inner, args[0]!.Expression!);
            }
            Match(inner, inv.CloseParenToken);
            return Done(outer, inner);
        }

        /// <summary>XSharp.g4 <c>iif: (IIF|IF) LPAREN Cond=expression COMMA TrueExpr=expression? COMMA FalseExpr=expression? RPAREN</c>.</summary>
        private XP.ExpressionContext Iif(ParserRuleContext parent, InvocationExpressionSyntax inv, NameExpressionSyntax callee)
        {
            var args = inv.Arguments;
            if (args.Count != 3 || args[0]!.Expression == null)
            {
                throw Gap("iif", "argument count " + args.Count);
            }
            // the iifExpression and its iif are both built from the invocation node
            int at = _pos;
            var (outer, inner) = Primary<XP.IifExpressionContext>(parent);
            var iif = Child(Origin(Enter<XP.IifContext>(inner), inv, at), inv, at, XsRole.Value);
            Origin(inner, iif.XsOrigin!);
            Match(iif, callee.Identifier);
            Match(iif, inv.OpenParenToken);
            iif.Cond = ChildExpr(iif, args[0]!.Expression!);
            Match(iif, args.GetSeparator(0));
            if (args[1]!.Expression != null)
            {
                iif.TrueExpr = ChildExpr(iif, args[1]!.Expression!);
            }
            Match(iif, args.GetSeparator(1));
            if (args[2]!.Expression != null)
            {
                iif.FalseExpr = ChildExpr(iif, args[2]!.Expression!);
            }
            Match(iif, inv.CloseParenToken);
            inner.Expr = Exit(iif);
            return Done(outer, inner);
        }

        /// <summary>
        /// XSharp.g4 <c>argumentList: Args+=namedArgument (COMMA Args+=namedArgument)*</c>; an empty list is one empty namedArgument
        /// (the rule always matches one argument).
        /// </summary>
        private XP.ArgumentListContext ArgumentList(ParserRuleContext parent, CoreSyntax.SeparatedSyntaxList<ArgumentSyntax> args)
        {
            int at = _pos;
            var ctx = Enter<XP.ArgumentListContext>(parent);
            if (args.Count == 0)
            {
                var empty = Enter<XP.NamedArgumentContext>(ctx);
                ctx._namedArgument = Exit(empty);
                ctx._Args.Add(empty);
                return Exit(ctx);
            }
            for (int i = 0; i < args.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, args.GetSeparator(i - 1));
                }
                int argAt = _pos;
                var na = Child(NamedArgument(ctx, args[i]!), args[i]!, argAt);
                ctx._namedArgument = na;
                ctx._Args.Add(na);
            }
            Origin(ctx, args.Node!, at);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>namedArgument</c>.</summary>
        private XP.NamedArgumentContext NamedArgument(ParserRuleContext parent, ArgumentSyntax arg)
        {
            var ctx = Origin(Enter<XP.NamedArgumentContext>(parent), arg, _pos);
            if (Present(arg.Identifier) || Present(arg.VarKeyword) || arg.Type != null)
            {
                // OUT VAR id / OUT id AS type
                ctx.RefOut = Match(ctx, arg.RefKindKeyword);
                if (Present(arg.VarKeyword))
                {
                    ctx.Var = Match(ctx, arg.VarKeyword);
                    int idAt = _pos;
                    ctx.Id = Child(Varidentifier(ctx, arg.MKeyword, arg.MDotToken, arg.Identifier), arg.Identifier!, idAt);
                }
                else
                {
                    int idAt = _pos;
                    ctx.Id = Child(Varidentifier(ctx, arg.MKeyword, arg.MDotToken, arg.Identifier), arg.Identifier!, idAt);
                    Match(ctx, arg.AsKeyword);
                    int typeAt = _pos;
                    ctx.Type = Child(Datatype(ctx, arg.Type!), arg.Type!, typeAt);
                }
                return Exit(ctx);
            }
            var expr = arg.Expression;
            if (_options.AllowNamedArguments && expr is AssignmentExpressionSyntax asg && TypeOf(asg.OperatorToken) == XSharpLexer.ASSIGN_OP &&
                asg.Left is NameExpressionSyntax nameLeft && IsIdentifierToken(TypeOf(nameLeft.Identifier)) && !Present(arg.RefKindKeyword))
            {
                throw Gap("namedArgument", "named argument (AllowNamedArgs)");
            }
            if (Present(arg.RefKindKeyword) && TypeOf(arg.RefKindKeyword) == XSharpLexer.OUT && expr is LiteralExpressionSyntax nl && TypeOf(nl.Token) == XSharpLexer.NULL)
            {
                ctx.RefOut = Match(ctx, arg.RefKindKeyword);
                ctx.Null = Match(ctx, nl.Token);
                return Exit(ctx);
            }
            ctx.RefOut = MatchOpt(ctx, arg.RefKindKeyword);
            if (expr != null)
            {
                ctx.Expr = ChildExpr(ctx, expr);
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>bracketedArgumentList: Args+=unnamedArgument (COMMA Args+=unnamedArgument)*</c>.</summary>
        private XP.BracketedArgumentListContext BracketedArgumentList(ParserRuleContext parent, CoreSyntax.SeparatedSyntaxList<ArgumentSyntax> args)
        {
            int at = _pos;
            var ctx = Enter<XP.BracketedArgumentListContext>(parent);
            for (int i = 0; i < args.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, args.GetSeparator(i - 1));
                }
                var a = args[i];
                if (a!.Expression == null || Present(a.RefKindKeyword) || Present(a.Identifier))
                {
                    throw Gap("bracketedArgumentList", "empty or ref argument");
                }
                var ua = Child(Origin(Enter<XP.UnnamedArgumentContext>(ctx), a, _pos), a, _pos);
                ua.Expr = ChildExpr(ua, a.Expression!);
                Exit(ua);
                ctx._unnamedArgument = ua;
                ctx._Args.Add(ua);
            }
            if (args.Count > 0)
            {
                Origin(ctx, args.Node!, at);
            }
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- bound expressions (?:)

        /// <summary>XSharp.g4 <c>boundExpression</c> (the part after <c>?</c>).</summary>
        private XP.BoundExpressionContext Bound(ParserRuleContext parent, ExpressionSyntax expr)
        {
            switch (expr)
            {
                case MemberBindingExpressionSyntax mb:
                    {
                        var ctx = Origin(Enter<XP.BindMemberAccessContext>(parent), mb, _pos);
                        ctx.Op = Match(ctx, mb.OperatorToken);
                        int nameAt = _pos;
                        ctx.Name = Child(SimpleName(ctx, mb.Name), mb.Name, nameAt);
                        return Exit(ctx);
                    }
                case ElementBindingExpressionSyntax eb:
                    {
                        var ctx = Origin(Enter<XP.BindArrayAccessContext>(parent), eb, _pos);
                        Match(ctx, eb.OpenBracketToken);
                        int argsAt = _pos;
                        ctx.ArgList = BracketedArgumentList(ctx, eb.Arguments);
                        if (eb.Arguments.Count > 0)
                        {
                            Child(ctx.ArgList, eb.Arguments[0]!, argsAt, XsRole.Arguments);
                        }
                        Match(ctx, eb.CloseBracketToken);
                        return Exit(ctx);
                    }
                case MemberAccessExpressionSyntax m:
                    {
                        var ctx = Origin(Enter<XP.BoundAccessMemberContext>(parent), m, _pos);
                        ctx.Expr = ChildBound(ctx, m.Expression);
                        ctx.Op = Match(ctx, m.OperatorToken);
                        int nameAt = _pos;
                        ctx.Name = Child(SimpleName(ctx, m.Name), m.Name, nameAt);
                        return Exit(ctx);
                    }
                case InvocationExpressionSyntax inv:
                    {
                        int callAt = _pos;
                        var ctx = Origin(Enter<XP.BoundMethodCallContext>(parent), inv, callAt);
                        ctx.Expr = ChildBound(ctx, inv.Expression);
                        Match(ctx, inv.OpenParenToken);
                        ctx.ArgList = Child(ArgumentList(ctx, inv.Arguments), inv, callAt, XsRole.CallArguments);
                        Match(ctx, inv.CloseParenToken);
                        return Exit(ctx);
                    }
                case ElementAccessExpressionSyntax ea:
                    {
                        var ctx = Origin(Enter<XP.BoundArrayAccessContext>(parent), ea, _pos);
                        ctx.Expr = ChildBound(ctx, ea.Expression);
                        Match(ctx, ea.OpenBracketToken);
                        int argsAt = _pos;
                        ctx.ArgList = BracketedArgumentList(ctx, ea.Arguments);
                        if (ea.Arguments.Count > 0)
                        {
                            Child(ctx.ArgList, ea.Arguments[0]!, argsAt, XsRole.Arguments);
                        }
                        Match(ctx, ea.CloseBracketToken);
                        return Exit(ctx);
                    }
                case ConditionalAccessExpressionSyntax ca:
                    {
                        var ctx = Origin(Enter<XP.BoundCondAccessExprContext>(parent), ca, _pos);
                        ctx.Left = ChildBound(ctx, ca.Expression);
                        ctx.Op = Match(ctx, ca.QuestionToken);
                        ctx.Right = ChildBound(ctx, ca.WhenNotNull);
                        return Exit(ctx);
                    }
                default:
                    throw Gap(expr, "bound expression");
            }
        }

        /// <summary>A bound expression child of a lowered family.</summary>
        private XP.BoundExpressionContext ChildBound(ParserRuleContext parent, ExpressionSyntax expr)
        {
            int at = _pos;
            return Child(Bound(parent, expr), expr, at);
        }

        /// <summary>A datatype child of a lowered family that the new tree writes as an expression (the type argument of TYPEOF).</summary>
        private XP.DatatypeContext ChildTypeFromExpr(ParserRuleContext parent, ExpressionSyntax expr)
        {
            int at = _pos;
            return Child(TypeFromExpr(parent, expr), expr, at);
        }

        // ---------------------------------------------------------------- alias and macro

        /// <summary>
        /// XSharp.g4 <c>aliasExpression</c> for a binary ALIAS node of the new tree. <c>MEMVAR->name</c> is an <c>aliasedField</c> with the
        /// alias MEMVAR here, not an <c>aliasedMemvar</c>: that one registers the name in the member, so that a second use of it is an
        /// error (XS9075) and a local with the same name is read as the memvar.
        /// </summary>
        private XP.ExpressionContext Aliased(ParserRuleContext parent, BinaryExpressionSyntax b)
        {
            int at = _pos;
            var (outer, inner) = Primary<XP.AliasedExpressionContext>(parent);
            if (b.Left is NameExpressionSyntax fl && TypeOf(fl.Identifier) == XSharpLexer.FIELD)
            {
                // FIELD ALIAS (Alias=identifier ALIAS)? Field=identifier #aliasedField
                // FIELD ALIAS Alias=identifier ALIAS AMP Field=expression #aliasedFieldLate (without the Alias below: ANTLR takes the
                // alternative Alias=identifier ALIAS AMP Field=expression, with FIELD as the Alias)
                var fb = b.Right as BinaryExpressionSyntax;
                var fa = fb != null && TypeOf(fb.OperatorToken) == XSharpLexer.ALIAS ? fb.Left as NameExpressionSyntax : null;
                var right = fa != null ? fb!.Right : b.Right;
                if (right is NameExpressionSyntax fr && IsIdentifierToken(TypeOf(fr.Identifier)))
                {
                    var ctx = AliasForm<XP.AliasedFieldContext>(inner, b, at);
                    Match(ctx, fl.Identifier);
                    Match(ctx, b.OperatorToken);
                    if (fa != null)
                    {
                        ctx.Alias = Identifier(ctx, fa.Identifier);
                        Match(ctx, fb!.OperatorToken);
                    }
                    ctx.Field = Identifier(ctx, fr.Identifier);
                    inner.Expr = Exit(ctx);
                    return Done(outer, inner);
                }
                if (fa != null && right is UnaryExpressionSyntax fm && TypeOf(fm.OperatorToken) == XSharpLexer.AMP)
                {
                    var ctx = AliasForm<XP.AliasedFieldLateContext>(inner, b, at);
                    Match(ctx, fl.Identifier);
                    Match(ctx, b.OperatorToken);
                    ctx.Alias = Identifier(ctx, fa.Identifier);
                    Match(ctx, fb!.OperatorToken);
                    Match(ctx, fm.OperatorToken);
                    ctx.Field = ChildExpr(ctx, fm.Operand);
                    inner.Expr = Exit(ctx);
                    return Done(outer, inner);
                }
                // FIELD->name(...), FIELD->a->(...): FIELD is the alias of an aliasedExpr
            }
            if (b.Left is ParenthesizedExpressionSyntax pa && pa.Expressions.Count == 1 && pa.Expressions[0] is NameExpressionSyntax area &&
                IsIdentifierToken(TypeOf(area.Identifier)) && b.Right is NameExpressionSyntax af && IsIdentifierToken(TypeOf(af.Identifier)))
            {
                // {La(6) != LPAREN}? LPAREN Area=identifier RPAREN ALIAS Field=identifier #aliasedField
                var ctx = AliasForm<XP.AliasedFieldContext>(inner, b, at);
                Match(ctx, pa.OpenParenToken);
                ctx.Area = Identifier(ctx, area.Identifier);
                Match(ctx, pa.CloseParenToken);
                Match(ctx, b.OperatorToken);
                ctx.Field = Identifier(ctx, af.Identifier);
                inner.Expr = Exit(ctx);
                return Done(outer, inner);
            }
            if (b.Right is UnaryExpressionSyntax late && TypeOf(late.OperatorToken) == XSharpLexer.AMP &&
                (b.Left is NameExpressionSyntax || b.Left is ParenthesizedExpressionSyntax { Expressions.Count: 1 } pl2 && pl2.Expressions[0] is NameExpressionSyntax))
            {
                // Alias=identifier ALIAS AMP Field=expression | LPAREN Area=identifier RPAREN ALIAS AMP Field=expression #aliasedFieldLate
                var ctx = AliasForm<XP.AliasedFieldLateContext>(inner, b, at);
                if (b.Left is NameExpressionSyntax ln)
                {
                    ctx.Alias = Identifier(ctx, ln.Identifier);
                }
                else
                {
                    var pa2 = (ParenthesizedExpressionSyntax)b.Left;
                    Match(ctx, pa2.OpenParenToken);
                    ctx.Area = Identifier(ctx, ((NameExpressionSyntax)pa2!.Expressions[0]!).Identifier);
                    Match(ctx, pa2.CloseParenToken);
                }
                Match(ctx, b.OperatorToken);
                Match(ctx, late.OperatorToken);
                ctx.Field = ChildExpr(ctx, late.Operand);
                inner.Expr = Exit(ctx);
                return Done(outer, inner);
            }
            // id->id (not id->id( ... )): aliasedField
            if (b.Left is NameExpressionSyntax l && IsIdentifierToken(TypeOf(l.Identifier)) && b.Right is NameExpressionSyntax r && IsIdentifierToken(TypeOf(r.Identifier)))
            {
                var ctx = AliasForm<XP.AliasedFieldContext>(inner, b, at);
                ctx.Alias = Identifier(ctx, l.Identifier);
                Match(ctx, b.OperatorToken);
                ctx.Field = Identifier(ctx, r.Identifier);
                inner.Expr = Exit(ctx);
                return Done(outer, inner);
            }
            if (b.Left is ParenthesizedExpressionSyntax pl && pl.Expressions.Count == 1)
            {
                var ctx = AliasForm<XP.AliasedExprContext>(inner, b, at);
                Match(ctx, pl.OpenParenToken);
                ctx.Alias = ChildExpr(ctx, pl.Expressions[0]!);
                Match(ctx, pl.CloseParenToken);
                Match(ctx, b.OperatorToken);
                AliasRight(ctx, b.Right);
                inner.Expr = Exit(ctx);
                return Done(outer, inner);
            }
            if (b.Left is NameExpressionSyntax li && IsIdentifierToken(TypeOf(li.Identifier)))
            {
                var ctx = AliasForm<XP.AliasedExprContext>(inner, b, at);
                ctx.Id = Identifier(ctx, li.Identifier);
                Match(ctx, b.OperatorToken);
                AliasRight(ctx, b.Right);
                inner.Expr = Exit(ctx);
                return Done(outer, inner);
            }
            throw Gap("alias", "alias form");
        }

        /// <summary>The <c>aliasExpression</c> inside an <c>aliasedExpression</c>: both are built from the binary node.</summary>
        private T AliasForm<T>(XP.AliasedExpressionContext inner, BinaryExpressionSyntax b, int at) where T : XP.AliasExpressionContext
        {
            var ctx = Child(Origin(Enter<T>(inner), b, at), b, at, XsRole.Value);
            Origin(inner, ctx.XsOrigin!);
            return ctx;
        }

        /// <summary><c>ALIAS ( (LPAREN Expr=expression RPAREN) | Expr=expression )</c>: the parenthesized form takes the parentheses itself.</summary>
        private void AliasRight(XP.AliasedExprContext ctx, ExpressionSyntax right)
        {
            if (right is ParenthesizedExpressionSyntax pr && pr.Expressions.Count == 1)
            {
                Match(ctx, pr.OpenParenToken);
                ctx.Expr = ChildExpr(ctx, pr.Expressions[0]!);
                Match(ctx, pr.CloseParenToken);
                return;
            }
            ctx.Expr = ChildExpr(ctx, right);
        }

        /// <summary>XSharp.g4 <c>AMP LPAREN Expr=expression RPAREN #macro | AMP Name=identifierName #macroName</c>.</summary>
        private XP.ExpressionContext Macro(ParserRuleContext parent, UnaryExpressionSyntax u)
        {
            if (u.Operand is ParenthesizedExpressionSyntax pe && pe.Expressions.Count == 1)
            {
                int at = _pos;
                var (outer, inner) = Primary<XP.MacroContext>(parent);
                Origin(inner, u, at);
                Match(inner, u.OperatorToken);
                Match(inner, pe.OpenParenToken);
                inner.Expr = ChildExpr(inner, pe.Expressions[0]!);
                Match(inner, pe.CloseParenToken);
                return Done(outer, inner);
            }
            if (u.Operand is NameExpressionSyntax n && IsIdentifierToken(TypeOf(n.Identifier)))
            {
                int at = _pos;
                var (outer, inner) = Primary<XP.MacroNameContext>(parent);
                Origin(inner, u, at);
                Match(inner, u.OperatorToken);
                inner.Name = IdentifierName(inner, n.Identifier);
                return Done(outer, inner);
            }
            throw Gap("macro", "macro operand " + u.Operand.Kind);
        }

        // ---------------------------------------------------------------- literal arrays, codeblocks

        /// <summary>XSharp.g4 <c>literalArray: (LT Type=datatype GT)? LCURLY (Elements+=arrayElement (COMMA Elements+=arrayElement)*)? RCURLY</c>.</summary>
        private XP.LiteralArrayContext LiteralArray(ParserRuleContext parent, LiteralArrayExpressionSyntax la, int at)
        {
            var ctx = Origin(Enter<XP.LiteralArrayContext>(parent), la, at);
            if (Present(la.LessThanToken))
            {
                Match(ctx, la.LessThanToken);
                ctx.Type = ChildDatatype(ctx, la.ElementType!);
                Match(ctx, la.GreaterThanToken);
            }
            Match(ctx, la.OpenBraceToken);
            var elements = la.Elements;
            for (int i = 0; i < elements.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, elements.GetSeparator(i - 1));
                }
                int elAt = _pos;
                var el = Child(Origin(Enter<XP.ArrayElementContext>(ctx), elements[i]!, elAt), elements[i]!, elAt);
                var e = elements[i]!.Expression;
                if (e != null && e is not OmittedExpressionSyntax)
                {
                    el.Expr = ChildExpr(el, e);
                }
                Exit(el);
                ctx._arrayElement = el;
                ctx._Elements.Add(el);
            }
            Match(ctx, la.CloseBraceToken);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>codeblock</c>: <c>{ || code }</c> (OR), <c>{ |params| code }</c>, <c>{ params => code }</c>;
        /// <c>codeblockCode: Expr=expression? | eos StmtBlk=statementBlock | ExprList=codeblockExprList</c>.
        /// </summary>
        private XP.CodeblockContext Codeblock(ParserRuleContext parent, ExpressionSyntax node, int at)
        {
            var ctx = Origin(Enter<XP.CodeblockContext>(parent), node, at);
            CoreSyntax.SeparatedSyntaxList<ExpressionSyntax> exprs;
            XsGreenToken? eos;
            StatementBlockSyntax? block;
            XsGreenToken? closeBrace;
            if (node is CodeblockExpressionSyntax cb)
            {
                Match(ctx, cb.OpenBraceToken);
                if (TypeOf(cb.OpenPipeToken) == XSharpLexer.OR)
                {
                    ctx.Or = Match(ctx, cb.OpenPipeToken);
                }
                else
                {
                    ctx.P1 = Match(ctx, cb.OpenPipeToken);
                    if (cb.Parameters.Count > 0)
                    {
                        ctx.LambdaParamList = LambdaParameterList(ctx, cb.Parameters, node, at);
                    }
                    ctx.P2 = Match(ctx, cb.ClosePipeToken);
                }
                if (Present(cb.ArrowToken))
                {
                    ctx.lambda = Match(ctx, cb.ArrowToken);
                }
                (exprs, eos, block, closeBrace) = (cb.Expressions, cb.Eos, cb.Block, cb.CloseBraceToken);
            }
            else
            {
                var lam = (LambdaExpressionSyntax)node;
                Match(ctx, lam.OpenBraceToken);
                if (lam.Parameters.Count > 0)
                {
                    ctx.LambdaParamList = LambdaParameterList(ctx, lam.Parameters, node, at);
                }
                ctx.lambda = Match(ctx, lam.ArrowToken);
                (exprs, eos, block, closeBrace) = (lam.Expressions, lam.Eos, lam.Block, lam.CloseBraceToken);
            }
            ctx.Code = CodeblockCode(ctx, node, at, exprs, eos, block);
            Match(ctx, closeBrace);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>codeblockCode: Expr=expression? | eos StmtBlk=statementBlock | ExprList=codeblockExprList</c>.</summary>
        private XP.CodeblockCodeContext CodeblockCode(ParserRuleContext ctx, GreenNode node, int at,
            CoreSyntax.SeparatedSyntaxList<ExpressionSyntax> exprs, XsGreenToken? eos, StatementBlockSyntax? block)
        {
            var code = Child(Origin(Enter<XP.CodeblockCodeContext>(ctx), node, at), node, at, XsRole.Code);
            if (block != null || Present(eos))
            {
                Eos(code, eos);
                code.StmtBlk = ChildBlock(code, block!);
            }
            else if (exprs.Count == 1 && exprs.SeparatorCount == 0)
            {
                code.Expr = ChildExpr(code, exprs[0]!);
            }
            else if (exprs.Count > 1)
            {
                // codeblockExprList: (Exprs+=expression? COMMA)+ ReturnExpr=expression
                var list = Child(Origin(Enter<XP.CodeblockExprListContext>(code), node, at), node, at, XsRole.ExpressionList);
                for (int i = 0; i < exprs.Count; i++)
                {
                    bool last = i == exprs.Count - 1;
                    var e = exprs[i];
                    if (last)
                    {
                        if (e is OmittedExpressionSyntax)
                        {
                            throw Gap("codeblockExprList", "empty last expression");
                        }
                        list.ReturnExpr = ChildExpr(list, e!);
                    }
                    else
                    {
                        if (e is not OmittedExpressionSyntax)
                        {
                            var x = ChildExpr(list, e!);
                            list._expression = x;
                            list._Exprs.Add(x);
                        }
                        Match(list, exprs.GetSeparator(i));
                    }
                }
                code.ExprList = Exit(list);
            }
            return Exit(code);
        }

        /// <summary>XSharp.g4 <c>lambdaParameterList: ImplicitParams=codeblockParamList | ExplicitParams=explicitAnonymousFunctionParamList</c>.</summary>
        private XP.LambdaParameterListContext LambdaParameterList(ParserRuleContext parent, CoreSyntax.SeparatedSyntaxList<LambdaParameterSyntax> parameters,
            ExpressionSyntax node, int at)
        {
            var ctx = Child(Origin(Enter<XP.LambdaParameterListContext>(parent), node, at), node, at, XsRole.LambdaParameters);
            bool typed = false;
            for (int i = 0; i < parameters.Count; i++)
            {
                typed |= parameters[i]!.Type != null;
            }
            if (!typed)
            {
                var list = Child(Origin(Enter<XP.CodeblockParamListContext>(ctx), node, at), node, at, XsRole.ParameterList);
                for (int i = 0; i < parameters.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(list, parameters.GetSeparator(i - 1));
                    }
                    var id = ChildIdentifier(list, parameters[i]!.Identifier);
                    list._identifier = id;
                    list._Ids.Add(id);
                }
                ctx.ImplicitParams = Exit(list);
            }
            else
            {
                ctx.ExplicitParams = ExplicitParamList(ctx, parameters, node, at);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>explicitAnonymousFunctionParamList: Params+=explicitAnonymousFunctionParameter (COMMA ...)*</c>,
        /// <c>explicitAnonymousFunctionParameter: Id=identifier Mod=parameterDeclMods Type=datatype</c>.
        /// </summary>
        private XP.ExplicitAnonymousFunctionParamListContext ExplicitParamList(ParserRuleContext parent,
            CoreSyntax.SeparatedSyntaxList<LambdaParameterSyntax> parameters, ExpressionSyntax node, int at)
        {
            var list = Child(Origin(Enter<XP.ExplicitAnonymousFunctionParamListContext>(parent), node, at), node, at, XsRole.ParameterList);
            for (int i = 0; i < parameters.Count; i++)
            {
                if (i > 0)
                {
                    Match(list, parameters.GetSeparator(i - 1));
                }
                var p = parameters[i]!;
                int pAt = _pos;
                var ep = Child(Origin(Enter<XP.ExplicitAnonymousFunctionParameterContext>(list), p, pAt), p, pAt);
                ep.Id = ChildIdentifier(ep, p.Identifier);
                // the modifiers have no node: keyed by their token, lowered from the parameter
                var mod = Present(p.AsKeyword) ? p.AsKeyword : p.Modifier;
                int modAt = _pos;
                ep.Mod = Child(Origin(ParameterDeclMods(ep, mod, p.ConstKeyword), p, pAt), mod!, modAt);
                ep.Type = ChildDatatype(ep, p.Type!);
                Exit(ep);
                list._explicitAnonymousFunctionParameter = ep;
                list._Params.Add(ep);
            }
            return Exit(list);
        }

        // ---------------------------------------------------------------- expressions as types

        /// <summary>A type written as an expression in the new tree (a type argument of TYPEOF, the type of a constructor call).</summary>
        private XP.DatatypeContext TypeFromExpr(ParserRuleContext parent, ExpressionSyntax expr)
        {
            if (expr is TypeSyntax type)
            {
                return Datatype(parent, type);
            }
            int at = _pos;
            if (expr is NameExpressionSyntax n && (s_nativeType.Contains(TypeOf(n.Identifier)) || s_xbaseType.Contains(TypeOf(n.Identifier))))
            {
                var ctx = DatatypeOrigin(Enter<XP.SimpleDatatypeContext>(parent), expr, at);
                var tn = Child(Origin(Enter<XP.TypeNameContext>(ctx), expr, at), expr, at, XsRole.TypeName);
                if (s_nativeType.Contains(TypeOf(n.Identifier)))
                {
                    tn.NativeType = Child(NativeType(tn, n.Identifier), n.Identifier, at);
                }
                else
                {
                    tn.XType = Child(XbaseType(tn, n.Identifier), n.Identifier, at);
                }
                ctx.TypeName = Exit(tn);
                return Exit(ctx);
            }
            if (expr is ElementAccessExpressionSyntax ea && IsRankAccess(ea))
            {
                // T[] / T[,] written as an element access with omitted arguments: #arrayDatatype
                var ranks = new List<ElementAccessExpressionSyntax>();
                ExpressionSyntax e = ea;
                while (e is ElementAccessExpressionSyntax r && IsRankAccess(r))
                {
                    ranks.Insert(0, r);
                    e = r.Expression;
                }
                var ctx = DatatypeOrigin(Enter<XP.ArrayDatatypeContext>(parent), expr, at);
                var inner = TypeFromExpr(ctx, e);
                if (inner is not XP.SimpleDatatypeContext simple)
                {
                    throw Gap("arrayDatatype", "element type");
                }
                // the element type is a typeName directly under arrayDatatype: unwrap the simpleDatatype built above
                ctx.RemoveLastChild();
                var tn = simple.TypeName;
                tn.parent = ctx;
                ctx.AddChild(tn);
                ctx.TypeName = tn;
                foreach (var r in ranks)
                {
                    // the rank has no node of its own: keyed by its bracket, lowered from the element access
                    var rank = Child(Origin(Enter<XP.ArrayRankContext>(ctx), r, at), r.OpenBracketToken, _pos);
                    Match(rank, r.OpenBracketToken);
                    for (int i = 0; i < r.Arguments.SeparatorCount; i++)
                    {
                        var c = Match(rank, r.Arguments.GetSeparator(i));
                        rank._COMMA = c;
                        rank._Commas.Add(c);
                    }
                    Match(rank, r.CloseBracketToken);
                    Exit(rank);
                    ctx._arrayRank = rank;
                    ctx._Ranks.Add(rank);
                }
                return Exit(ctx);
            }
            if (expr is NameExpressionSyntax or MemberAccessExpressionSyntax)
            {
                var ctx = DatatypeOrigin(Enter<XP.SimpleDatatypeContext>(parent), expr, at);
                var tn = Child(Origin(Enter<XP.TypeNameContext>(ctx), expr, at), expr, at, XsRole.TypeName);
                tn.Name = NameFromExpr(tn, expr);
                ctx.TypeName = Exit(tn);
                return Exit(ctx);
            }
            throw Gap(expr, "expression as type");
        }

        /// <summary>A dotted name written as a member access chain, as the <c>name</c> rule.</summary>
        private XP.NameContext NameFromExpr(ParserRuleContext parent, ExpressionSyntax expr)
        {
            int at = _pos;
            if (expr is MemberAccessExpressionSyntax m && TypeOf(m.OperatorToken) == XSharpLexer.DOT)
            {
                var ctx = Child(Origin(Enter<XP.QualifiedNameContext>(parent), m, at), m, at, XsRole.Name);
                ctx.Left = NameFromExpr(ctx, m.Expression);
                ctx.Op = Match(ctx, m.OperatorToken);
                ctx.Right = SimpleName(ctx, m.Name);
                return Exit(ctx);
            }
            if (expr is NameExpressionSyntax or GenericNameSyntax)
            {
                var simple = Child(Origin(Enter<XP.SimpleOrAliasedNameContext>(parent), expr, at), expr, at, XsRole.Name);
                var ign = Child(Origin(Enter<XP.IdentifierOrGenericNameContext>(simple), expr, at), expr, at, XsRole.AliasedName);
                ign.Name = SimpleName(ign, expr);
                simple.Name = Exit(ign);
                return Exit(simple);
            }
            if (expr is NameSyntax name)
            {
                return Name(parent, name);
            }
            throw Gap(expr, "expression as name");
        }
    }
}
