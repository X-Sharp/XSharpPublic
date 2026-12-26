//
// Copyright (c) XSharp B.V.  All Rights Reserved.
// Licensed under the Apache License, Version 2.0.
// See License.txt in the project root for license information.
//
#nullable enable
using System;
using System.Collections.Generic;
using Microsoft.CodeAnalysis;
using LanguageService.CodeAnalysis.XSharp.SyntaxParser;
using Antlr4.Runtime;
using XP = LanguageService.CodeAnalysis.XSharp.SyntaxParser.XSharpParser;

namespace XSharp.Syntax.Bridge
{
    using XSharp.Syntax.InternalSyntax;
    using CoreSyntax = Microsoft.CodeAnalysis.Syntax.InternalSyntax;

    /// <summary>
    /// The bridge for the less common entities and members (operators, delegates, enums, events, global attributes), generics, name
    /// prefixes (nameDot), initializers and the remaining statements (SWITCH, local functions, YIELD).
    /// </summary>
    internal sealed partial class ContextBridge
    {
        // ---------------------------------------------------------------- nameDot

        /// <summary>
        /// XSharp.g4 <c>nameDot: Left=nameDot Right=simpleName DOT #qualifiedNameDot | Name=aliasedName DOT #simpleOrAliasedNameDot</c>:
        /// a name prefix (<c>CLASS A.B.C</c>, an explicit interface) with its closing dot.
        /// </summary>
        private XP.NameDotContext NameDot(ParserRuleContext parent, NameSyntax prefix, XsGreenToken? dot)
        {
            int at = _pos;
            if (prefix is QualifiedNameSyntax q)
            {
                var ctx = Child(SideRole(Origin(Enter<XP.QualifiedNameDotContext>(parent), prefix, at), XsRole.NameDot), prefix, at, XsRole.Name);
                ctx.Left = NameDot(ctx, q.Left, q.DotToken);
                ctx.Right = SimpleName(ctx, q.Right);
                Match(ctx, dot);
                return Exit(ctx);
            }
            var simple = Child(SideRole(Origin(Enter<XP.SimpleOrAliasedNameDotContext>(parent), prefix, at), XsRole.NameDot), prefix, at, XsRole.Name);
            simple.Name = AliasedName(simple, prefix);
            Match(simple, dot);
            return Exit(simple);
        }

        private XP.NameDotContext? ExplicitIface(ParserRuleContext parent, ExplicitInterfaceSpecifierSyntax? spec)
            => spec == null ? null : NameDot(parent, spec.Name, spec.DotToken);

        // ---------------------------------------------------------------- generics

        /// <summary>XSharp.g4 <c>typeparameters: LT TypeParams+=typeparameter (COMMA attributes? TypeParams+=typeparameter)* GT</c>.</summary>
        private XP.TypeparametersContext TypeParameters(ParserRuleContext parent, TypeParameterListSyntax list)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.TypeparametersContext>(parent), list, at), list, at);
            Match(ctx, list.LessThanToken);
            var ps = list.Parameters;
            for (int i = 0; i < ps.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, ps.GetSeparator(i - 1));
                    if (ps[i]!.AttributeLists.Count > 0)
                    {
                        // the attributes after the comma belong to typeparameters, not to the typeparameter
                        throw Gap("typeparameters", "attributes on a later type parameter");
                    }
                }
                int tpAt = _pos;
                var tp = Child(Origin(Enter<XP.TypeparameterContext>(ctx), ps[i]!, tpAt), ps[i]!, tpAt);
                tp.Attributes = Attributes(tp, ps[i]!.AttributeLists);
                tp.VarianceKeyword = MatchOpt(tp, ps[i]!.VarianceKeyword);
                int idAt = _pos;
                tp.Id = Child(Identifier(tp, ps[i]!.Identifier), ps[i]!.Identifier, idAt);
                Exit(tp);
                ctx._typeparameter = tp;
                ctx._TypeParams.Add(tp);
            }
            if ((XsSyntaxKind)list.GreaterThanToken.RawKind == XsSyntaxKind.RSHIFT)
            {
                throw Gap("typeparameters", "'>>'");
            }
            Match(ctx, list.GreaterThanToken);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>typeparameterconstraintsclause: WHERE Name=identifierName IS Constraints+=typeparameterconstraint (COMMA ...)*</c>;
        /// <c>typeparameterconstraint: Key=(CLASS|STRUCTURE) #classOrStructConstraint | Type=typeName #typeConstraint | NEW LPAREN RPAREN #constructorConstraint</c>.
        /// </summary>
        private void ConstraintClauses(ParserRuleContext parent, CoreSyntax.SyntaxList<TypeParameterConstraintClauseSyntax> clauses,
            IList<XP.TypeparameterconstraintsclauseContext> list, Action<XP.TypeparameterconstraintsclauseContext> last)
        {
            foreach (var clause in clauses)
            {
                int at = _pos;
                var ctx = Child(Origin(Enter<XP.TypeparameterconstraintsclauseContext>(parent), clause, at), clause, at);
                Match(ctx, clause.WhereKeyword);
                int nameAt = _pos;
                ctx.Name = Child(IdentifierName(ctx, clause.Name), clause.Name, nameAt);
                Match(ctx, clause.IsKeyword);
                var cs = clause.Constraints;
                for (int i = 0; i < cs.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(ctx, cs.GetSeparator(i - 1));
                    }
                    XP.TypeparameterconstraintContext c;
                    int cAt = _pos;
                    switch (cs[i])
                    {
                        case ClassOrStructConstraintSyntax k:
                            {
                                var x = Child(Origin(Enter<XP.ClassOrStructConstraintContext>(ctx), k, cAt), k, cAt);
                                x.Key = Match(x, k.Keyword);
                                c = Exit(x);
                                break;
                            }
                        case ConstructorConstraintSyntax n:
                            {
                                var x = Child(Origin(Enter<XP.ConstructorConstraintContext>(ctx), n, cAt), n, cAt);
                                Match(x, n.NewKeyword);
                                Match(x, n.OpenParenToken);
                                Match(x, n.CloseParenToken);
                                c = Exit(x);
                                break;
                            }
                        case TypeConstraintSyntax t:
                            {
                                var x = Child(Origin(Enter<XP.TypeConstraintContext>(ctx), t, cAt), t, cAt);
                                x.Type = Child(TypeName(x, t.Type), t.Type, cAt);
                                c = Exit(x);
                                break;
                            }
                        default:
                            throw Gap(cs[i]!, "constraint");
                    }
                    ctx._typeparameterconstraint = c;
                    ctx._Constraints.Add(c);
                }
                Exit(ctx);
                list.Add(ctx);
                last(ctx);
            }
        }

        // ---------------------------------------------------------------- global attributes, delegates, enums

        /// <summary>XSharp.g4 <c>globalAttributes: LBRKT Target=globalAttributeTarget Attributes+=attribute (COMMA Attributes+=attribute)* RBRKT EOS</c>.</summary>
        private void GlobalAttributes(ParserRuleContext parent, GlobalAttributeDeclarationSyntax g)
        {
            int at = _pos;
            var ctx = Origin(Enter<XP.GlobalAttributesContext>(parent), g, at);
            var list = g.AttributeList;
            Match(ctx, list.OpenBracketToken);
            if (list.Target == null)
            {
                throw Gap("globalAttributes", "no target");
            }
            int targetAt = _pos;
            var target = Child(Origin(Enter<XP.GlobalAttributeTargetContext>(ctx), list.Target, targetAt), list.Target, targetAt);
            target.Token = Match(target, list.Target.Identifier);
            Match(target, list.Target.ColonToken);
            ctx.Target = Exit(target);
            var attrs = list.Attributes;
            for (int i = 0; i < attrs.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, attrs.GetSeparator(i - 1));
                }
                var a = Attribute(ctx, attrs[i]!);
                ctx._attribute = a;
                ctx._Attributes.Add(a);
            }
            Match(ctx, list.CloseBracketToken);
            Match(ctx, g.Eos);
            Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>delegate_: (Attributes)? (Modifiers=classModifiers)? D=DELEGATE (Namespace=nameDot)? Id=identifier TypeParameters=typeparameters?
        /// ParamList=parameterList? (AS Type=datatype)? (ConstraintsClauses+=typeparameterconstraintsclause)* (CallingConvention=callingconvention)? e=EOS</c>.
        /// </summary>
        private XP.Delegate_Context Delegate(ParserRuleContext parent, DelegateDeclarationSyntax d)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.Delegate_Context>(parent), d, at), d, at);
            ctx.Attributes = Attributes(ctx, d.AttributeLists);
            ctx.Modifiers = TypeModifiers(ctx, d, d.Modifiers, at);
            ctx.D = Match(ctx, d.DelegateKeyword);
            ctx.Namespace = TypeNamePrefix(ctx, d.NamePrefix, d.NamePrefixDot);
            ctx.Id = ChildIdentifier(ctx, d.Identifier);
            if (d.TypeParameterList != null)
            {
                ctx.TypeParameters = TypeParameters(ctx, d.TypeParameterList);
            }
            if (d.ParameterList != null)
            {
                ctx.ParamList = ParameterList(ctx, d.ParameterList);
            }
            if (Present(d.AsKeyword))
            {
                Match(ctx, d.AsKeyword);
                ctx.Type = ChildDatatype(ctx, d.ReturnType!);
            }
            ConstraintClauses(ctx, d.ConstraintClauses, ctx._ConstraintsClauses, c => ctx._typeparameterconstraintsclause = c);
            if (Present(d.CallingConvention))
            {
                int ccAt = _pos;
                var cc = Origin(Enter<XP.CallingconventionContext>(ctx), d, at);
                cc.Convention = Match(cc, d.CallingConvention);
                ctx.CallingConvention = Child(Exit(cc), d.CallingConvention!, ccAt);
            }
            ctx.e = Match(ctx, d.Eos);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>enum_: (Attributes)? (Modifiers=classModifiers)? E=ENUM (Namespace=nameDot)? Id=identifier ((AS|INHERIT) Type=datatype)? e=eos
        /// (Members+=enummember)+ END ENUM? End=EOS</c>; <c>enummember: (Attributes)? MEMBER? Id=identifier (Op=assignoperator Expr=expression)? eos</c>.
        /// </summary>
        private XP.Enum_Context Enum(ParserRuleContext parent, EnumDeclarationSyntax e)
        {
            if (e.End == null)
            {
                throw Gap("enum_", "no END");
            }
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.Enum_Context>(parent), e, at), e, at);
            ctx.Attributes = Attributes(ctx, e.AttributeLists);
            ctx.Modifiers = TypeModifiers(ctx, e, e.Modifiers, at);
            ctx.E = Match(ctx, e.EnumKeyword);
            ctx.Namespace = TypeNamePrefix(ctx, e.NamePrefix, e.NamePrefixDot);
            ctx.Id = ChildIdentifier(ctx, e.Identifier);
            if (Present(e.BaseKeyword))
            {
                Match(ctx, e.BaseKeyword);
                ctx.Type = ChildDatatype(ctx, e.BaseType!);
            }
            ctx.e = ChildEos(ctx, e.Eos);
            foreach (var m in e.Members)
            {
                int memberAt = _pos;
                var em = Child(Origin(Enter<XP.EnummemberContext>(ctx), m, memberAt), m, memberAt);
                em.Attributes = Attributes(em, m.AttributeLists);
                MatchOpt(em, m.MemberKeyword);
                em.Id = ChildIdentifier(em, m.Identifier);
                if (Present(m.AssignToken))
                {
                    em.Op = AssignOperator(em, m.AssignToken);
                    em.Expr = ChildExpr(em, m.Value!);
                }
                Eos(em, m.Eos);
                Exit(em);
                ctx._enummember = em;
                ctx._Members.Add(em);
            }
            Match(ctx, e.End.EndKeyword);
            MatchOpt(ctx, e.End.TrailingToken);
            ctx.End = Match(ctx, e.End.Eos);
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- operators, events

        /// <summary>
        /// XSharp.g4 <c>operator_: Attributes=attributes? Modifiers=operatorModifiers? o1=OPERATOR (Operation=overloadedOps | Conversion=conversionOps)
        /// Gt=GT? ParamList=parameterList (AS Type=datatype)? (UDCSEP ExpressionBody=expression)? end=eos StmtBlk=statementBlock (END o1=OPERATOR End=EOS)?</c>.
        /// </summary>
        private XP.Operator_Context Operator(ParserRuleContext parent, OperatorDeclarationSyntax o)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.Operator_Context>(parent), o, at), o, at);
            ctx.Attributes = Attributes(ctx, o.AttributeLists);
            if (o.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.OperatorModifiersContext>(ctx, o.Modifiers), o, at), o, at, XsRole.Modifiers);
            }
            ctx.o1 = Match(ctx, o.OperatorKeyword);
            int op = TypeOf(o.OperatorToken);
            // the operator's token context, registered by the operator token (>> is one token of the new tree, two of ANTLR)
            int opAt = _pos;
            if (op == XSharpLexer.IMPLICIT || op == XSharpLexer.EXPLICIT)
            {
                var c = Enter<XP.ConversionOpsContext>(ctx);
                c.Token = Match(c, o.OperatorToken);
                ctx.Conversion = Child(Exit(c), o.OperatorToken, opAt);
            }
            else if ((XsSyntaxKind)o.OperatorToken.RawKind == XsSyntaxKind.RSHIFT)
            {
                var c = Enter<XP.OverloadedOpsContext>(ctx);
                c.Token = MatchPairFirst(c, o.OperatorToken);
                ctx.Operation = Child(Exit(c), o.OperatorToken, opAt);
                ctx.Gt = MatchPairSecond(ctx);
            }
            else
            {
                var c = Enter<XP.OverloadedOpsContext>(ctx);
                c.Token = Match(c, o.OperatorToken);
                ctx.Operation = Child(Exit(c), o.OperatorToken, opAt);
            }
            if (Present(o.SecondGreaterThanToken))
            {
                ctx.Gt = Match(ctx, o.SecondGreaterThanToken);
            }
            ctx.ParamList = ParameterList(ctx, o.ParameterList);
            if (Present(o.AsKeyword))
            {
                Match(ctx, o.AsKeyword);
                ctx.Type = ChildDatatype(ctx, o.ReturnType!);
            }
            if (o.ExpressionBody != null)
            {
                Match(ctx, o.ExpressionBody.ArrowToken);
                ctx.ExpressionBody = ChildExpr(ctx, o.ExpressionBody.Expression);
            }
            ctx.end = ChildEos(ctx, o.Eos);
            ctx.StmtBlk = ChildBlock(ctx, o.Body);
            if (o.End != null)
            {
                Match(ctx, o.End.EndKeyword);
                ctx.o1 = Match(ctx, o.End.TrailingToken);
                ctx.End = Match(ctx, o.End.Eos);
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>event_: (Attributes)? (Modifiers=memberModifiers)? E=EVENT (ExplicitIface=nameDot)? Id=identifier (AS Type=datatype)?
        /// ( end=EOS | (LineAccessors+=eventLineAccessor)+ end=EOS | Multi=eos (Accessors+=eventAccessor)+ END EVENT? EOS )</c>.
        /// </summary>
        private XP.Event_Context Event(ParserRuleContext parent, EventDeclarationSyntax e)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.Event_Context>(parent), e, at), e, at);
            ctx.Attributes = Attributes(ctx, e.AttributeLists);
            if (e.Modifiers.Count > 0)
            {
                ctx.Modifiers = Child(Origin(TokenSet<XP.MemberModifiersContext>(ctx, e.Modifiers), e, at), e, at, XsRole.Modifiers);
            }
            ctx.E = Match(ctx, e.EventKeyword);
            if (e.ExplicitInterface != null)
            {
                int ifaceAt = _pos;
                ctx.ExplicitIface = Child(ExplicitIface(ctx, e.ExplicitInterface)!, e.ExplicitInterface, ifaceAt);
            }
            ctx.Id = ChildIdentifier(ctx, e.Identifier);
            if (Present(e.AsKeyword))
            {
                Match(ctx, e.AsKeyword);
                ctx.Type = ChildDatatype(ctx, e.Type!);
            }
            if (e.Accessors.Count == 0)
            {
                foreach (var acc in e.LineAccessors)
                {
                    // eventLineAccessor: Attributes? Modifiers=accessorModifiers? Key=(ADD|REMOVE) ExprList=expressionList?
                    int accAt = _pos;
                    var a = Child(Origin(Enter<XP.EventLineAccessorContext>(ctx), acc, accAt), acc, accAt);
                    a.Attributes = Attributes(a, acc.AttributeLists);
                    if (acc.Modifiers.Count > 0)
                    {
                        a.Modifiers = Child(Origin(TokenSet<XP.AccessorModifiersContext>(a, acc.Modifiers), acc, accAt), acc, accAt, XsRole.Modifiers);
                    }
                    a.Key = Match(a, acc.Keyword);
                    var exprs = acc.Expressions;
                    if (acc.ExpressionBody != null)
                    {
                        throw Gap("eventLineAccessor", "expression body");
                    }
                    if (exprs.Count > 0)
                    {
                        var el = Enter<XP.ExpressionListContext>(a);
                        for (int i = 0; i < exprs.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(el, exprs.GetSeparator(i - 1));
                            }
                            var x = Expr(el, exprs[i]!);
                            el._expression = x;
                            el._Exprs.Add(x);
                        }
                        a.ExprList = Child(Exit(el), acc, accAt, XsRole.ExpressionList);
                    }
                    Exit(a);
                    ctx._eventLineAccessor = a;
                    ctx._LineAccessors.Add(a);
                }
                ctx.end = Match(ctx, e.Eos);
                return Exit(ctx);
            }
            ctx.Multi = ChildEos(ctx, e.Eos);
            foreach (var acc in e.Accessors)
            {
                // eventAccessor: Attributes? Modifiers? ( Key end=eos StmtBlk=statementBlock END (ADD|REMOVE)? | Key UDCSEP ExpressionBody=expression ) end=eos
                int accAt = _pos;
                var a = Child(Origin(Enter<XP.EventAccessorContext>(ctx), acc, accAt), acc, accAt);
                a.Attributes = Attributes(a, acc.AttributeLists);
                if (acc.Modifiers.Count > 0)
                {
                    a.Modifiers = Child(Origin(TokenSet<XP.AccessorModifiersContext>(a, acc.Modifiers), acc, accAt), acc, accAt, XsRole.Modifiers);
                }
                a.Key = Match(a, acc.Keyword);
                if (acc.ExpressionBody != null)
                {
                    Match(a, acc.ExpressionBody.ArrowToken);
                    a.ExpressionBody = ChildExpr(a, acc.ExpressionBody.Expression);
                    a.end = Eos(a, acc.Eos);
                }
                else
                {
                    a.end = Eos(a, acc.Eos);
                    a.StmtBlk = ChildBlock(a, acc.Body!);
                    if (acc.End == null)
                    {
                        throw Gap("eventAccessor", "no END");
                    }
                    Match(a, acc.End.EndKeyword);
                    MatchOpt(a, acc.End.TrailingToken);
                    a.end = Eos(a, acc.End.Eos);
                }
                Exit(a);
                ctx._eventAccessor = a;
                ctx._Accessors.Add(a);
            }
            if (e.End == null)
            {
                throw Gap("event_", "no END");
            }
            Match(ctx, e.End.EndKeyword);
            MatchOpt(ctx, e.End.TrailingToken);
            Match(ctx, e.End.Eos);
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- initializers

        /// <summary>
        /// XSharp.g4 <c>objectOrCollectioninitializer: ObjInit=objectinitializer | CollInit=collectioninitializer</c>;
        /// <c>objectinitializer: LCURLY (Members+=memberinitializer (COMMA Members+=memberinitializer)*)? RCURLY</c>;
        /// <c>collectioninitializer: LCURLY Members+=initializerMember (COMMA Members+=initializerMember)* RCURLY</c>.
        /// </summary>
        private XP.ObjectOrCollectioninitializerContext ObjectOrCollectionInitializer(ParserRuleContext parent, InitializerExpressionSyntax init, int at)
        {
            // the objectOrCollectioninitializer and the objectinitializer or collectioninitializer in it are both built from the node
            var ctx = Origin(Enter<XP.ObjectOrCollectioninitializerContext>(parent), init, at);
            switch (init)
            {
                case ObjectInitializerExpressionSyntax oi:
                    {
                        var o = Child(Origin(Enter<XP.ObjectinitializerContext>(ctx), init, at), init, at, XsRole.Value);
                        Match(o, oi.OpenBraceToken);
                        var ms = oi.Members;
                        for (int i = 0; i < ms.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(o, ms.GetSeparator(i - 1));
                            }
                            int miAt = _pos;
                            var mi = Child(Origin(Enter<XP.MemberinitializerContext>(o), ms[i]!, miAt), ms[i]!, miAt);
                            int nameAt = _pos;
                            mi.Name = Child(IdentifierName(mi, ms[i]!.Name), ms[i]!.Name, nameAt);
                            mi.Op = AssignOperator(mi, ms[i]!.AssignToken);
                            // the initializervalue and the expression or initializer in it are both built from the value node
                            var value = ms[i]!.Value;
                            int ivAt = _pos;
                            var iv = Child(Origin(Enter<XP.InitializervalueContext>(mi), value, ivAt), value, ivAt, XsRole.Initializer);
                            if (value is InitializerExpressionSyntax nested)
                            {
                                iv.Init = Child(ObjectOrCollectionInitializer(iv, nested, ivAt), nested, ivAt);
                            }
                            else
                            {
                                iv.Expr = ChildExpr(iv, value);
                            }
                            mi.Expr = Exit(iv);
                            Exit(mi);
                            o._memberinitializer = mi;
                            o._Members.Add(mi);
                        }
                        Match(o, oi.CloseBraceToken);
                        ctx.ObjInit = Exit(o);
                        break;
                    }
                case CollectionInitializerExpressionSyntax ci:
                    {
                        var c = Child(Origin(Enter<XP.CollectioninitializerContext>(ctx), init, at), init, at, XsRole.Value);
                        Match(c, ci.OpenBraceToken);
                        var es = ci.Elements;
                        for (int i = 0; i < es.Count; i++)
                        {
                            if (i > 0)
                            {
                                Match(c, es.GetSeparator(i - 1));
                            }
                            var im = InitializerMember(c, es[i]!);
                            c._initializerMember = im;
                            c._Members.Add(im);
                        }
                        Match(c, ci.CloseBraceToken);
                        ctx.CollInit = Exit(c);
                        break;
                    }
                default:
                    throw Gap(init, "initializer");
            }
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>initializerMember: Init=complexInitExpr | Expr=expression</c>; <c>complexInitExpr: LCURLY Members+=initializerMember
        /// (COMMA Members+=initializerMember)* RCURLY</c> (a nested brace list is a complexInitExpr, which comes first; with an omitted
        /// element, {1, , 2}, it is a literal array).
        /// </summary>
        private XP.InitializerMemberContext InitializerMember(ParserRuleContext parent, ExpressionSyntax e)
        {
            // the initializerMember and the complexInitExpr or expression in it are both built from the element node
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.InitializerMemberContext>(parent), e, at), e, at, XsRole.Initializer);
            XsGreenToken? open = default, close = default;
            CoreSyntax.SeparatedSyntaxList<ExpressionSyntax> nested = default;
            bool complex = false;
            if (e is CollectionInitializerExpressionSyntax ci)
            {
                (open, close, nested, complex) = (ci.OpenBraceToken, ci.CloseBraceToken, ci.Elements, true);
            }
            else if (e is LiteralArrayExpressionSyntax la && !Present(la.LessThanToken) && la.Elements.Count > 0 && !HasOmittedElement(la))
            {
                throw Gap("initializerMember", "literal array as complexInitExpr");
            }
            if (complex)
            {
                var cx = Child(Origin(Enter<XP.ComplexInitExprContext>(ctx), e, at), e, at);
                Match(cx, open);
                for (int i = 0; i < nested.Count; i++)
                {
                    if (i > 0)
                    {
                        Match(cx, nested.GetSeparator(i - 1));
                    }
                    var im = InitializerMember(cx, nested[i]!);
                    cx._initializerMember = im;
                    cx._Members.Add(im);
                }
                Match(cx, close);
                ctx.Init = Exit(cx);
            }
            else
            {
                ctx.Expr = ChildExpr(ctx, e);
            }
            return Exit(ctx);
        }

        private static bool HasOmittedElement(LiteralArrayExpressionSyntax array)
        {
            for (int i = 0; i < array.Elements.Count; i++)
            {
                if (array.Elements[i]!.Expression is null or OmittedExpressionSyntax)
                {
                    return true;
                }
            }
            return false;
        }

        // ---------------------------------------------------------------- statements: SWITCH, local functions, YIELD

        /// <summary>
        /// XSharp.g4 <c>switchStmt: (BEGIN|DO)? S=SWITCH Expr=expression end=eos (SwitchBlock+=switchBlock)+ e=END SWITCH? eos</c>; <c>switchBlock:
        /// (Key=CASE Const=expression (W=WHEN whenexpr=expression)? | Key=CASE Id=varidentifier AS DataType=datatype (W=WHEN whenexpr=expression)? | Key=OTHERWISE)
        /// end=eos StmtBlk=statementBlock</c>.
        /// </summary>
        private XP.StatementContext Switch(ParserRuleContext parent, SwitchStatementSyntax sw)
        {
            var ctx = Origin(Enter<XP.SwitchStmtContext>(parent), sw, _pos);
            MatchOpt(ctx, sw.BeginKeyword);
            ctx.S = Match(ctx, sw.SwitchKeyword);
            ctx.Expr = ChildExpr(ctx, sw.Expression);
            ctx.end = ChildEos(ctx, sw.Eos);
            foreach (var s in sw.Sections)
            {
                int sAt = _pos;
                var sb = Child(Origin(Enter<XP.SwitchBlockContext>(ctx), s, sAt), s, sAt);
                if (Present(s.OtherwiseKeyword))
                {
                    sb.Key = Match(sb, s.OtherwiseKeyword);
                }
                else
                {
                    sb.Key = Match(sb, s.CaseKeyword);
                    if (Present(s.AsKeyword))
                    {
                        int idAt = _pos;
                        sb.Id = Child(Varidentifier(sb, default, default, s.Identifier), s.Identifier!, idAt);
                        Match(sb, s.AsKeyword);
                        int typeAt = _pos;
                        sb.DataType = Child(Datatype(sb, s.Type!), s.Type!, typeAt);
                    }
                    else
                    {
                        sb.Const = ChildExpr(sb, s.Value!);
                    }
                    if (Present(s.WhenKeyword))
                    {
                        sb.W = Match(sb, s.WhenKeyword);
                        sb.whenexpr = ChildExpr(sb, s.Filter!);
                    }
                }
                sb.end = ChildEos(sb, s.Eos);
                sb.StmtBlk = ChildBlock(sb, s.Block);
                Exit(sb);
                ctx._switchBlock = sb;
                ctx._SwitchBlock.Add(sb);
            }
            ctx.e = Match(ctx, sw.End.EndKeyword);
            MatchOpt(ctx, sw.End.TrailingToken);
            Eos(ctx, sw.End.Eos);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>localfuncproc: (Modifiers=localfuncprocModifiers)? LOCAL T=funcproctype Sig=signature end=eos StmtBlk=statementBlock
        /// (T1=(ENDFUNC|ENDPROC) | (END T2=funcproctype)) EOS</c>.
        /// </summary>
        private XP.StatementContext LocalFunction(ParserRuleContext parent, LocalFunctionStatementSyntax lf)
        {
            // the statement and the declaration are both built from the local function node
            int at = _pos;
            var ctx = Origin(Enter<XP.LocalFunctionStmtContext>(parent), lf, at);
            var decl = Child(Origin(Enter<XP.LocalfuncprocContext>(ctx), lf, at), lf, at, XsRole.Declaration);
            if (lf.Modifiers.Count > 0)
            {
                decl.Modifiers = Child(Origin(TokenSet<XP.LocalfuncprocModifiersContext>(decl, lf.Modifiers), lf, at), lf, at, XsRole.Modifiers);
            }
            Match(decl, lf.LocalKeyword);
            var ft = Enter<XP.FuncproctypeContext>(decl);
            ft.Token = Match(ft, lf.Keyword);
            decl.T = Exit(ft);
            decl.Sig = Child(Origin(Signature(decl, lf.Identifier, lf.TypeParameterList, lf.ParameterList, lf.AsKeyword, lf.ReturnType, lf.ConstraintClauses, lf.CallingConvention, lf.ExpressionBody),
                lf, at), lf, at, XsRole.Signature);
            if (decl.Sig.CallingConvention != null)
            {
                Origin(decl.Sig.CallingConvention, lf, at);
            }
            decl.end = ChildEos(decl, lf.Eos);
            decl.StmtBlk = ChildBlock(decl, lf.Body);
            if (Present(lf.End.TrailingToken))
            {
                Match(decl, lf.End.EndKeyword);
                var t2 = Enter<XP.FuncproctypeContext>(decl);
                t2.Token = Match(t2, lf.End.TrailingToken);
                decl.T2 = Exit(t2);
            }
            else
            {
                decl.T1 = Match(decl, lf.End.EndKeyword);
            }
            Match(decl, lf.End.Eos);
            ctx.Decl = Exit(decl);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>Y=YIELD R=RETURN (VOID | Expr=expression)? end=eos | Y=YIELD Break=(BREAK|EXIT) end=eos #yieldStmt</c>.</summary>
        private XP.StatementContext Yield(ParserRuleContext parent, YieldStatementSyntax y)
        {
            var ctx = Origin(Enter<XP.YieldStmtContext>(parent), y, _pos);
            ctx.Y = Match(ctx, y.YieldKeyword);
            if (Present(y.ReturnKeyword))
            {
                ctx.R = Match(ctx, y.ReturnKeyword);
                MatchOpt(ctx, y.VoidKeyword);
                if (y.Expression != null)
                {
                    ctx.Expr = ChildExpr(ctx, y.Expression);
                }
            }
            else
            {
                ctx.Break = Match(ctx, y.BreakKeyword);
            }
            ctx.end = ChildEos(ctx, y.Eos);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>variableDeclaration: (LOCAL? Var=IMPLIED | Var=VAR) Decl+=variableDeclarator (COMMA Decl+=variableDeclarator)*
        /// | LOCAL Decl+=variableDeclarator (COMMA Decl+=variableDeclarator)* (AS Type=datatype)?</c>; <c>variableDeclarator: Id=varidentifier
        /// Op=assignoperator Expr=expression</c>.
        /// </summary>
        private XP.VariableDeclarationContext VariableDeclaration(ParserRuleContext parent, VariableDeclarationSyntax v)
        {
            var ctx = Origin(Enter<XP.VariableDeclarationContext>(parent), v, _pos);
            MatchOpt(ctx, v.LocalKeyword);
            if (Present(v.VarKeyword))
            {
                ctx.Var = Match(ctx, v.VarKeyword);
            }
            var ds = v.Declarators;
            for (int i = 0; i < ds.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, ds.GetSeparator(i - 1));
                }
                var d = ds[i];
                if (d!.Modifiers.Count > 0 || Present(d.OpenBracketToken) || Present(d.AsKeyword) || !Present(d.AssignToken))
                {
                    throw Gap("variableDeclarator", "form");
                }
                int vdAt = _pos;
                var vd = Child(Origin(Enter<XP.VariableDeclaratorContext>(ctx), d, vdAt), d, vdAt);
                vd.Id = Child(Varidentifier(vd, d.MKeyword, d.MDotToken, d.Identifier), d.Identifier, vdAt);
                vd.Op = AssignOperator(vd, d.AssignToken);
                vd.Expr = ChildExpr(vd, d.Initializer!);
                Exit(vd);
                ctx._variableDeclarator = vd;
                ctx._Decl.Add(vd);
            }
            if (Present(v.AsKeyword))
            {
                Match(ctx, v.AsKeyword);
                int typeAt = _pos;
                ctx.Type = Child(Datatype(ctx, v.Type!), v.Type!, typeAt);
            }
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>WITH Expr=expression (As=AS DataType=datatype foxclasslib?)? end=eos StmtBlk=statementBlock (e=END WITH? | e=ENDWITH) eos #withBlock</c>.</summary>
        private XP.StatementContext With(ParserRuleContext parent, WithStatementSyntax w)
        {
            var ctx = Origin(Enter<XP.WithBlockContext>(parent), w, _pos);
            Match(ctx, w.WithKeyword);
            ctx.Expr = ChildExpr(ctx, w.Expression);
            if (Present(w.AsKeyword))
            {
                ctx.As = Match(ctx, w.AsKeyword);
                int typeAt = _pos;
                ctx.DataType = Child(Datatype(ctx, w.Type!), w.Type!, typeAt);
            }
            ctx.end = ChildEos(ctx, w.Eos);
            ctx.StmtBlk = ChildBlock(ctx, w.Block);
            ctx.e = Match(ctx, w.End.EndKeyword);
            MatchOpt(ctx, w.End.TrailingToken);
            Eos(ctx, w.End.Eos);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>D=DO Amp=AMP? Id=varidentifierName (WITH ArgList=argumentList)? end=eos #doStmt</c>.</summary>
        private XP.StatementContext Do(ParserRuleContext parent, DoStatementSyntax d)
        {
            int at = _pos;
            var ctx = Origin(Enter<XP.DoStmtContext>(parent), d, at);
            ctx.D = Match(ctx, d.DoKeyword);
            ctx.Amp = MatchOpt(ctx, d.AmpToken);
            // varidentifierName: keyed by its identifier and its first token (the M of M.x, else the identifier)
            int idAt = _pos;
            ctx.Id = Child(VaridentifierName(ctx, d.MKeyword, d.MDotToken, d.Identifier), d.Identifier, idAt);
            if (Present(d.WithKeyword))
            {
                Match(ctx, d.WithKeyword);
                // the argument list may be empty (no green node): keyed by the DO statement
                ctx.ArgList = Child(ArgumentList(ctx, d.Arguments), d, at, XsRole.DoArguments);
            }
            ctx.end = ChildEos(ctx, d.Eos);
            return Exit(ctx);
        }

        /// <summary>
        /// XSharp.g4 <c>filewidevar: Token=MEMVAR Vars+=identifierName (COMMA Vars+=identifierName)* end=eos | Token=FIELD Fields+=identifierName
        /// (COMMA Fields+=identifierName)* (IN Alias=identifierName)? end=eos</c>.
        /// </summary>
        private XP.FilewidevarContext FileWideVar(ParserRuleContext parent, FileWideVariableDeclarationSyntax f)
        {
            var ctx = Origin(Enter<XP.FilewidevarContext>(parent), f, _pos);
            ctx.Token = Match(ctx, f.Keyword);
            bool field = TypeOf(f.Keyword) == XSharpLexer.FIELD;
            var vars = f.Variables;
            for (int i = 0; i < vars.Count; i++)
            {
                if (i > 0)
                {
                    Match(ctx, vars.GetSeparator(i - 1));
                }
                var v = vars[i];
                if (TypeOf(f.Keyword) == XSharpLexer.PUBLIC)
                {
                    // {!IsFox}? Token=PUBLIC XVars+=memvar[$Token] (COMMA XVars+=memvar[$Token])* end=eos
                    var mv = Memvar(ctx, v!, ctx.Token);
                    ctx._memvar = mv;
                    ctx._XVars.Add(mv);
                    continue;
                }
                if (Present(v!.AmpToken) || Present(v.OpenBracketToken) || Present(v.AssignToken))
                {
                    throw Gap("filewidevar", "memvar form");
                }
                var id = IdentifierName(ctx, v.Identifier);
                ctx._identifierName = id;
                (field ? ctx._Fields : ctx._Vars).Add(id);
            }
            if (Present(f.InKeyword))
            {
                Match(ctx, f.InKeyword);
                ctx.Alias = IdentifierName(ctx, f.Alias);
            }
            ctx.end = Eos(ctx, f.Eos);
            return Exit(ctx);
        }

        // ---------------------------------------------------------------- LINQ

        /// <summary>XSharp.g4 <c>linqQuery: From=fromClause Body=queryBody</c>.</summary>
        private XP.LinqQueryContext LinqQuery(ParserRuleContext parent, QueryExpressionSyntax q)
        {
            var ctx = Origin(Enter<XP.LinqQueryContext>(parent), q, _pos);
            ctx.From = FromClause(ctx, q.FromClause);
            ctx.Body = QueryBody(ctx, q.Body);
            return Exit(ctx);
        }

        /// <summary>XSharp.g4 <c>fromClause: FROM Id=identifier (AS Type=typeName)? IN Expr=expression</c>.</summary>
        private XP.FromClauseContext FromClause(ParserRuleContext parent, FromClauseSyntax f)
        {
            int at = _pos;
            var ctx = Child(Origin(Enter<XP.FromClauseContext>(parent), f, at), f, at);
            Match(ctx, f.FromKeyword);
            ctx.Id = ChildIdentifier(ctx, f.Identifier);
            if (Present(f.AsKeyword))
            {
                Match(ctx, f.AsKeyword);
                ctx.Type = ChildTypeName(ctx, f.Type!);
            }
            Match(ctx, f.InKeyword);
            ctx.Expr = ChildExpr(ctx, f.Expression);
            return Exit(ctx);
        }

        /// <summary>A type name child (<c>AS type</c>) of a FROM or JOIN clause.</summary>
        private XP.TypeNameContext ChildTypeName(ParserRuleContext parent, TypeSyntax type)
        {
            int at = _pos;
            return Child(TypeName(parent, type), type, at);
        }

        /// <summary>XSharp.g4 <c>queryBody: (Bodyclauses+=queryBodyClause)* SorG=selectOrGroupclause (Continuation=queryContinuation)?</c>.</summary>
        private XP.QueryBodyContext QueryBody(ParserRuleContext parent, QueryBodySyntax b)
        {
            int bodyAt = _pos;
            var ctx = Child(Origin(Enter<XP.QueryBodyContext>(parent), b, bodyAt), b, bodyAt);
            foreach (var clause in b.Clauses)
            {
                int at = _pos;
                XP.QueryBodyClauseContext c;
                switch (clause)
                {
                    case FromClauseSyntax f:
                        {
                            // the same node as the fromClause inside
                            var x = Child(Origin(Enter<XP.FromBodyClauseContext>(ctx), f, at), f, at, XsRole.Member);
                            x.From = FromClause(x, f);
                            c = Exit(x);
                            break;
                        }
                    case LetClauseSyntax l:
                        {
                            var x = Child(Origin(Enter<XP.LetClauseContext>(ctx), l, at), l, at);
                            x.L = Match(x, l.LetKeyword);
                            x.Id = ChildIdentifier(x, l.Identifier);
                            x.Op = AssignOperator(x, l.AssignToken);
                            x.Expr = ChildExpr(x, l.Expression);
                            c = Exit(x);
                            break;
                        }
                    case WhereClauseSyntax w:
                        {
                            var x = Child(Origin(Enter<XP.WhereClauseContext>(ctx), w, at), w, at);
                            x.W = Match(x, w.WhereKeyword);
                            x.Expr = ChildExpr(x, w.Condition);
                            c = Exit(x);
                            break;
                        }
                    case JoinClauseSyntax j:
                        {
                            var x = Child(Origin(Enter<XP.JoinClauseContext>(ctx), j, at), j, at);
                            x.J = Match(x, j.JoinKeyword);
                            x.Id = ChildIdentifier(x, j.Identifier);
                            if (Present(j.AsKeyword))
                            {
                                Match(x, j.AsKeyword);
                                x.Type = ChildTypeName(x, j.Type!);
                            }
                            x.I = Match(x, j.InKeyword);
                            x.Expr = ChildExpr(x, j.InExpression);
                            x.O = Match(x, j.OnKeyword);
                            x.OnExpr = ChildExpr(x, j.LeftExpression);
                            x.E = Match(x, j.EqualsKeyword);
                            x.EqExpr = ChildExpr(x, j.RightExpression);
                            if (Present(j.IntoKeyword))
                            {
                                // no node of its own: keyed by INTO, lowered from the join
                                int intoAt = _pos;
                                var into = Child(Origin(Enter<XP.JoinIntoClauseContext>(x), j, at), j.IntoKeyword!, intoAt);
                                into.I = Match(into, j.IntoKeyword);
                                into.Id = ChildIdentifier(into, j.IntoIdentifier);
                                x.Into = Exit(into);
                            }
                            c = Exit(x);
                            break;
                        }
                    case OrderByClauseSyntax o:
                        {
                            var x = Child(Origin(Enter<XP.OrderbyClauseContext>(ctx), o, at), o, at);
                            x.O = Match(x, o.OrderByKeyword);
                            var os = o.Orderings;
                            for (int i = 0; i < os.Count; i++)
                            {
                                if (i > 0)
                                {
                                    Match(x, os.GetSeparator(i - 1));
                                }
                                int ordAt = _pos;
                                var ord = Child(Origin(Enter<XP.OrderingContext>(x), os[i]!, ordAt), os[i]!, ordAt);
                                ord.Expr = ChildExpr(ord, os[i]!.Expression);
                                ord.Direction = MatchOpt(ord, os[i]!.AscendingOrDescendingKeyword);
                                Exit(ord);
                                x._ordering = ord;
                                x._Orders.Add(ord);
                            }
                            c = Exit(x);
                            break;
                        }
                    default:
                        throw Gap(clause, "query clause");
                }
                ctx._queryBodyClause = c;
                ctx._Bodyclauses.Add(c);
            }
            int finalAt = _pos;
            switch (b.SelectOrGroup)
            {
                case SelectClauseSyntax s:
                    {
                        var x = Child(Origin(Enter<XP.SelectClauseContext>(ctx), s, finalAt), s, finalAt);
                        x.S = Match(x, s.SelectKeyword);
                        x.Expr = ChildExpr(x, s.Expression);
                        ctx.SorG = Exit(x);
                        break;
                    }
                case GroupClauseSyntax g:
                    {
                        var x = Child(Origin(Enter<XP.GroupClauseContext>(ctx), g, finalAt), g, finalAt);
                        x.G = Match(x, g.GroupKeyword);
                        x.Expr = ChildExpr(x, g.GroupExpression);
                        x.B = Match(x, g.ByKeyword);
                        x.ByExpr = ChildExpr(x, g.ByExpression);
                        ctx.SorG = Exit(x);
                        break;
                    }
                default:
                    throw Gap(b.SelectOrGroup, "select or group");
            }
            if (b.Continuation != null)
            {
                int contAt = _pos;
                var cont = Child(Origin(Enter<XP.QueryContinuationContext>(ctx), b.Continuation, contAt), b.Continuation, contAt);
                cont.I = Match(cont, b.Continuation.IntoKeyword);
                cont.Id = ChildIdentifier(cont, b.Continuation.Identifier);
                cont.Body = QueryBody(cont, b.Continuation.Body);
                ctx.Continuation = Exit(cont);
            }
            return Exit(ctx);
        }
    }
}
